# Round 83: long analyses run in a separate R process, so the app stays usable while they run.
#
# Before, a study's run (every pair, every kind of study), the sensitivity, tie and outlier reanalyses, mediation, bidirectional
# MR-cML, LD score regression and the publication package ran inside the engine. The engine handles one message at a time, so for
# the minutes a pair took it answered nothing: the Studies screen did not list or open other studies, and the running study could not
# be opened again (reported by the user on 2026-11-21). Now each such action is started as a job: a background R process loads the
# engine, opens the study itself and runs the same code; the messages it would have sent to the screen are written, one JSON line
# each, to the job's events file, which the engine reads every half second and passes on, tagged with the study they belong to. The
# engine is free meanwhile. A job belongs to its study folder, so opening another study during a run no longer moves the run's
# remaining pairs into the study that was opened (the queue used whichever study was open).
#
# Two processes now share a study's database: each connection waits up to 15 s for the other's write (busy timeout), and opening a
# study whose job is running does not reset that job's running task to pending (the crash recovery of contracts C8 is for tasks
# left running by a process that is gone).

`%||%` <- function(a, b) if (is.null(a)) b else a

BG_ACTIONS <- list()          # name -> function(h, a, ev); filled in app.R next to the screen messages they answer
BG_POLL_S <- 0.5
#' Round 134 (A-056): run f once after some seconds, on Shiny's own timer. A waiting later::later() timer kept the engine busy (11 to 17% of
#' a processor core while nobody used it): shiny 1.14.0 reads later::next_op_secs(), which is in seconds, as milliseconds, so its event loop
#' turned every 1 to 2 ms. For timers that always wait; a single short delay can stay with later::later().
engine_after <- function(f, secs) {
  waiting <- TRUE
  o <- shiny::observe({
    if (waiting) { waiting <<- FALSE; shiny::invalidateLater(secs * 1000, NULL); return(invisible()) }
    o$destroy(); tryCatch(shiny::isolate(f()), error = function(e) message("A timed task of the engine failed: ", conditionMessage(e))); invisible()
  }, domain = NULL)
  invisible(o)
}
# Round 119 (I-272): the smallest job, for Run diagnostics: it proves that a job starts through the same launcher, loads the engine and reports
BG_ACTIONS$diag_ping <- function(h, a, ev) ev("pong", pid = Sys.getpid())
#' Run diagnostics (I-272): start diag_ping exactly as every background job starts (bg_start, rscript_background, the bundle's R) and wait for
#' its status to reach done. Build 80 found Rscript but every job died at start (I-224); finding the file proved nothing.
diag_job_check <- function(timeout = 30, engine = getOption("mrgui.engine_dir", "")) {
  if (!nzchar(engine) || !file.exists(file.path(engine, "bg_core.R"))) return(list(ok = FALSE, detail = "the engine folder is not known to this process, so no job could be started"))
  d <- tempfile("mrstudio-diag-"); dir.create(d, recursive = TRUE); t0 <- Sys.time()
  job <- tryCatch(bg_start(d, "diag_ping", list(), engine = engine, attach = FALSE), error = function(e) e)
  if (inherits(job, "condition")) return(list(ok = FALSE, detail = paste("the job could not be started:", conditionMessage(job))))
  log <- file.path(job, "job.log"); st <- ""
  repeat {
    st <- .bg_status(job)$state %||% ""; el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (st %in% c("done", "error") || el > timeout) break
    if (any(grepl(JOB_FATAL, job_log_tail(log, 20L)))) { st <- "error"; break }
    if (el > 5 && is.null(.bg_status(job)$pid) && length(job_log_tail(log, 1L))) { st <- "error"; break }   # no R process, and the launcher wrote why
    Sys.sleep(0.25)
  }
  el <- as.numeric(difftime(Sys.time(), t0, units = "secs")); ok <- identical(st, "done") && any(grepl('"t":\\[?"pong', readLines(file.path(job, "events.jsonl"), warn = FALSE)))
  tl <- job_log_tail(log, 6L)
  if (ok) { unlink(d, recursive = TRUE); return(list(ok = TRUE, detail = sprintf("a test job started, loaded the engine and finished in %.1f s", el))) }
  list(ok = FALSE, detail = paste0(if (identical(st, "error")) "the test job failed" else if (identical(st, "done")) "the test job ended without its result" else sprintf("the test job did not finish within %d s", as.integer(timeout)),
    "; background tasks (Run, downloads, checks) will not work. ", if (length(tl)) paste("Its log:", paste(tl, collapse = " | ")) else "Its log is empty.", " Folder: ", job))
}

.bg_jobs_dir <- function(study_dir) file.path(study_dir, ".engine", "jobs")
# Round 119 (I-345, Windows tester 21 Dec): a laptop shut down during a run; after the restart its job still counted as running, because
# another program had been given the same process number, so Run stayed blocked ("still finishing in the background") with nothing running.
# A job's process now counts only if it is an R process and the computer has not restarted since the job started.
.bg_alive <- function(pid, started = NULL) {
  if (is.null(pid)) return(TRUE)   # starting
  pid <- as.integer(pid)
  alive <- if (.Platform$OS.type == "windows") {
    x <- suppressWarnings(tryCatch(system2("tasklist", c("/FI", shQuote(paste("PID eq", pid)), "/FO", "CSV", "/NH"), stdout = TRUE, stderr = FALSE), error = function(e) character()))
    x <- x[grepl(sprintf('^"[^"]*","%d"', pid), x)]
    length(x) > 0L && grepl('^"(r|rterm|rscript)[.]exe"', tolower(x[1]))
  } else {   # Round 136 (A-448): here too only an R process counts
    x <- suppressWarnings(tryCatch(system2("ps", c("-o", "comm=", "-p", pid), stdout = TRUE, stderr = FALSE), error = function(e) character())); x <- trimws(x[nzchar(trimws(x))])
    if (length(x)) grepl("^[(]?(R|Rscript)([.]bin)?[)]?$", basename(x[1]))
    else identical(suppressWarnings(system2("kill", c("-0", pid), stdout = FALSE, stderr = FALSE)), 0L)   # no answer of ps (not installed on a small Linux server)
  }
  if (!alive || is.null(started)) return(alive)
  st <- as.POSIXct(as.character(started), format = "%Y-%m-%d %H:%M:%S"); bt <- .bg_boot_time()
  !(length(st) == 1L && !is.na(st) && !is.na(bt) && bt > st)   # started before the last restart: that process is gone
}
#' When this computer last started (POSIXct, NA if unknown); read once per session.
.bg_boot_time <- local({ cache <- NULL; function() {
  if (!is.null(cache)) return(cache)
  bt <- tryCatch({
    if (.Platform$OS.type == "windows") { x <- suppressWarnings(system2("powershell", c("-NoProfile", "-NonInteractive", "-Command", shQuote("(Get-CimInstance Win32_OperatingSystem).LastBootUpTime.ToString('yyyy-MM-dd HH:mm:ss')")), stdout = TRUE, stderr = FALSE))
      as.POSIXct(utils::tail(trimws(x[nzchar(trimws(x))]), 1L), format = "%Y-%m-%d %H:%M:%S") }
    else if (file.exists("/proc/stat")) { b <- grep("^btime ", readLines("/proc/stat", warn = FALSE), value = TRUE); as.POSIXct(as.numeric(sub("^btime ", "", b[1])), origin = "1970-01-01") }
    else { x <- suppressWarnings(system2("sysctl", c("-n", "kern.boottime"), stdout = TRUE, stderr = FALSE)); as.POSIXct(as.numeric(sub("^[^0-9]*([0-9]+).*$", "\\1", x[1])), origin = "1970-01-01") }
  }, error = function(e) NA)
  if (length(bt) != 1L) bt <- NA; cache <<- as.POSIXct(bt); cache } })
# Round 119 (I-225): a job whose R process never started (build 80: a broken launcher) wrote no pid and no event, and its status stayed
# "running" for ever, so the screen waited for ever ("Checking..."). A job without a pid after BG_START_S seconds, or whose log shows that
# R could not start, has failed; so has one whose process ended without a result. Its status is then written as error, with the log tail.
BG_START_S <- 120
.bg_log_tail <- function(job, n = 8L) { f <- file.path(job, "job.log"); if (!file.exists(f)) return(character())
  x <- log_read(f); utils::tail(x[nzchar(trimws(x))], n) }
.bg_dead <- function(job, s = .bg_status(job), now = Sys.time()) {
  if (!identical(s$state, "running")) return(FALSE)
  if (!is.null(s$pid)) return(!.bg_alive(s$pid, s$started))
  age <- as.numeric(difftime(now, as.POSIXct(s$started %||% "", format = "%Y-%m-%d %H:%M:%S"), units = "secs"))
  if (!(length(age) == 1L && is.finite(age) && age >= 0)) return(FALSE)   # a clock set back: wait for the pid
  # Round 119 (I-236): only messages that mean R could not start, and only after a short grace time; "ignoring environment value of
  # R_HOME" is a warning printed by a launcher that then starts normally, so it no longer counts (JOB_FATAL is in resource_core.R)
  age > BG_START_S || (age > BG_GRACE_S && any(grepl(JOB_FATAL, .bg_log_tail(job, 20L))))
}
BG_GRACE_S <- 10
#' Round 119 (I-236): write the error status of a dead job only if the job itself has not written a result meanwhile (it is a second writer
#' of status.json: a job that wrote done and ended between the two reads was recorded as failed). TRUE when it was written.
.bg_mark_dead <- function(job, s) {
  s2 <- .bg_status(job); if (!identical(s2$state, "running") || !identical(s2$pid, s$pid)) return(FALSE)
  .bg_write_status(job, state = "error", finished = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), reason = .bg_fail_msg(job, s), interrupted = TRUE); TRUE }
.bg_fail_msg <- function(job, s = .bg_status(job)) {
  sprintf("The background task (%s) stopped before it finished: its R process %s. What was saved is kept. %s",
          gsub("_", " ", s$t %||% "analysis"), if (is.null(s$pid)) "did not start" else "ended without a result",
          if (identical(s$t, "run_pair")) "Run the study again to finish it." else if (.bg_can_retry(job, s)) "Use Retry to start it again." else "Start it again from its own button.") }
#' Round 119 (I-236): Retry is offered only for a job of a study (bg_retry accepts no other); a check of another person's package
#' (verify_run) keeps its job folder in the settings, so it is started again from its own button.
.bg_can_retry <- function(job, s = .bg_status(job)) !identical(s$t, "run_pair") && nzchar(tryCatch(as.character(.bg_args(job)$study %||% ""), error = function(e) ""))
#' Round 119 (I-225): start a failed job of the open study again with the same action and arguments. Only a job folder of that study.
bg_retry <- function(study_dir, job) {
  d <- normalizePath(.bg_jobs_dir(study_dir), winslash = "/", mustWork = FALSE); job <- normalizePath(as.character(job %||% ""), winslash = "/", mustWork = FALSE)
  if (!nzchar(job) || !identical(dirname(job), d) || !file.exists(file.path(job, "args.rds"))) stop("That task cannot be started again from here; start it from its own button.", call. = FALSE)
  x <- .bg_args(job); if (identical(x$t, "run_pair")) stop("Run the study again to finish it.", call. = FALSE)
  list(t = x$t, a = x$a)
}
.bg_status <- function(job) { f <- file.path(job, "status.json"); if (!file.exists(f)) return(list()); tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) }
.bg_write_status <- function(job, ...) { s <- .bg_status(job); s[names(list(...))] <- list(...); f <- file.path(job, "status.json"); tmp <- paste0(f, ".", Sys.getpid(), ".tmp")   # Round 119 (I-236): one temp name per writer
  .status_swap(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null"), tmp, f); invisible(s) }
#' Round 136 (A-456): a status text replaces the earlier one only when it was written whole; on a full disk the earlier one stays readable.
.status_swap <- function(txt, tmp, f) { x <- charToRaw(paste0(enc2utf8(as.character(txt)), "\n"))
  ok <- suppressWarnings(tryCatch({ writeBin(x, tmp); identical(as.numeric(file.size(tmp)), as.numeric(length(x))) }, error = function(e) FALSE))
  if (!ok) { unlink(tmp); return(invisible(FALSE)) }
  invisible(isTRUE(suppressWarnings(file.rename(tmp, f)))) }

#' The jobs of a study that are still running (their process is alive).
bg_running <- function(study_dir) {
  d <- .bg_jobs_dir(study_dir); if (!dir.exists(d)) return(character())
  j <- list.dirs(d, recursive = FALSE)
  j[vapply(j, function(x) { s <- .bg_status(x); if (!identical(s$state, "running")) return(FALSE)
    if (.bg_dead(x, s)) return(!.bg_mark_dead(x, s) && identical(.bg_status(x)$state, "running"))   # Round 119 (I-225, I-236)
    TRUE }, TRUE)]
}

#' Round 119 (I-345): the pair runs of a study that were cut off (the computer shut down or restarted, or MR Studio was stopped) and not yet
#' reported: when they started and the pair. Each is reported once, the next time the study is opened.
bg_interrupted_runs <- function(study_dir) {
  d <- .bg_jobs_dir(study_dir); if (!dir.exists(d)) return(list())
  Filter(Negate(is.null), lapply(list.dirs(d, recursive = FALSE), function(x) { s <- .bg_status(x)
    if (!identical(s$t, "run_pair") || !identical(s$state, "error") || !isTRUE(s$interrupted) || isTRUE(s$told)) return(NULL)
    .bg_write_status(x, told = TRUE); a <- tryCatch(readRDS(file.path(x, "args.rds"))$a, error = function(e) list()); nm <- function(v) sub("^lib:", "", paste(unlist(v), collapse = " + "))
    list(started = substr(s$started %||% "", 12, 16), day = substr(s$started %||% "", 1, 10), pair = if (length(a$ex)) sprintf("%s -> %s", nm(a$ex), nm(a$out)) else "", ex = a$ex, out = a$out) }))
}
#' Round 107: the pair-run jobs of a study still running but not started by this window (for example from before MR Studio was closed):
#' the job folder, when it started and the pair it runs.
bg_orphan_runs <- function(study_dir, watched = character()) {
  j <- setdiff(bg_running(study_dir), watched)
  Filter(Negate(is.null), lapply(j, function(x) { s <- .bg_status(x); if (!identical(s$t, "run_pair")) return(NULL)
    a <- tryCatch(readRDS(file.path(x, "args.rds"))$a, error = function(e) list()); nm <- function(v) sub("^lib:", "", paste(unlist(v), collapse = " + "))
    list(job = x, started = substr(s$started %||% "", 12, 16), pair = if (length(a$ex)) sprintf("%s -> %s", nm(a$ex), nm(a$out)) else "") }))
}
#' Open a study for a job, or for the screen while a job of it runs: like studio_open, without the crash recovery.
studio_attach <- function(dir) {
  study <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  list(dir = study, con = db_open(file.path(study, ".engine")))
}

#' Start action `t` with arguments `a` for the study in `study_dir`. Returns the job folder.
# Round 119 (I-321): vars = environment variables for this job's R only (the OpenGWAS token of the session for the screen); never a file
bg_start <- function(study_dir, t, a, act = "", engine = getOption("mrgui.engine_dir", ""), attach = TRUE, vars = list()) {   # Round 119 (I-149): attach = FALSE for a job without a study (study_dir only holds the job folder)
  if (is.null(BG_ACTIONS[[t]])) stop("Not a background action: ", t)
  job <- file.path(.bg_jobs_dir(study_dir), sprintf("%s_%s_%04d", t, format(Sys.time(), "%Y%m%d-%H%M%S"), sample.int(9999, 1)))
  dir.create(job, recursive = TRUE, showWarnings = FALSE)
  st <- if (attach) normalizePath(study_dir, winslash = "/") else ""; if (nzchar(st) && identical(st, .bg_study_of(job))) st <- "."
  saveRDS(list(t = t, a = a, act = act, study = st), file.path(job, "args.rds"))
  file.create(file.path(job, "events.jsonl"))
  .bg_write_status(job, state = "running", t = t, started = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  code <- sprintf("source(file.path(%s, 'bg_core.R')); bg_job_run(%s, %s)", deparse(engine), deparse(engine), deparse(normalizePath(job, winslash = "/")))
  rscript_background(c("--vanilla", "-e", shQuote(code)), log = file.path(job, "job.log"), vars = c(vars, list(MRGUI_STUDIES_DIR = studies_root())))
  job
}

# Round 145 (I-555): the files of a job do not hold the full path of the study folder (it names the user when a study folder is passed on). "." stands for
# the study the job folder lies in, and the mark in the events is replaced by the real folder when they are read.
.BG_HERE <- "\"@study folder@\""
.bg_study_of <- function(job) normalizePath(dirname(dirname(dirname(job))), winslash = "/", mustWork = FALSE)
.bg_here_json <- function(dir) as.character(jsonlite::toJSON(dir, auto_unbox = TRUE))
.bg_args <- function(job) { x <- readRDS(file.path(job, "args.rds")); if (identical(x$study, ".")) x$study <- .bg_study_of(job); x }

#' The job itself, in the background process: loads the engine as main.R does, runs the action, writes its messages.
.bg_token_take <- function() { tk <- Sys.getenv("MRGUI_OGW_JWT", ""); Sys.unsetenv("MRGUI_OGW_JWT"); tk }
#' Round 134 (A-360): the set of pairs a preparation was asked for, so a late failure of an earlier one is told apart from the newest.
.bg_sid <- function(x) { s <- if (is.list(x) && is.list(x$a)) x$a$sid else NULL; if (is.character(s) && length(s) == 1L && !is.na(s)) s else NULL }
.bg_job_sid <- function(job) .bg_sid(tryCatch(suppressWarnings(readRDS(file.path(job, "args.rds"))), error = function(e) NULL)) %||% NA
bg_job_run <- function(engine, job) {
  # Round 119 (I-236): a job already marked failed (it took too long to start) does not run after all: the screen offered Retry instead
  # Round 119 (I-321): the session's OpenGWAS token arrives in the environment of this process only; it is taken into memory and removed
  # from the environment at once, so scripts this job starts do not inherit it
  tk <- .bg_token_take(); lk <- Sys.getenv("MRGUI_LDLINK_TOKEN", ""); Sys.unsetenv("MRGUI_LDLINK_TOKEN")   # Round 138 (A-585)
  if (!identical(.bg_status(job)$state, "running")) return(invisible(FALSE))
  .bg_write_status(job, pid = Sys.getpid())
  # Round 90: a UTF-8 locale before the engine is read, so its texts (arrows, Greek letters) reach the screen as written; a process started
  # without one (no LANG) sent "LDL <e2><86><92> CHD" (Windows R uses UTF-8 already)
  if (.Platform$OS.type == "unix" && !isTRUE(l10n_info()[["UTF-8"]])) for (lc in c("en_US.UTF-8", "C.UTF-8", "UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", lc)))) break
  x <- .bg_args(job); if (length(x$studies_root)) Sys.setenv(MRGUI_STUDIES_DIR = x$studies_root)   # a job written by an earlier version names the folder itself
  ev <- function(t, ...) { line <- as.character(shiny:::toJSON(c(list(t = t), list(...))))   # as Shiny would send it
    if (nzchar(x$study %||% "")) line <- gsub(.bg_here_json(x$study), .BG_HERE, line, fixed = TRUE)
    cat(gsub("\n", " ", line), "\n", sep = "", file = file.path(job, "events.jsonl"), append = TRUE) }
  ok <- tryCatch({
    args_dir <- engine
    mf <- readLines(file.path(engine, "main.R"), warn = FALSE)
    files <- regmatches(mf, regexpr("(?<=source\\(file\\.path\\(args_dir, \")[^\"]+", mf, perl = TRUE))
    for (f in files) { source(file.path(engine, f), local = globalenv()); if (identical(f, "studio_core.R")) load_contracts(find_contracts_dir(engine)) }
    options(mrgui.engine_dir = engine, mrstudio.act = x$act %||% "",
            mrstudio.say = function(msg, why = "") ev("live", msg = msg, why = why, act = getOption("mrstudio.act", "")),
            mrstudio.script_progress = function(dir, console_name) live_scripts(dir, console_name))
    if (nzchar(tk)) ogw_token_set(tk) else tryCatch(ogw_token_restore(), error = function(e) NULL)
    if (nzchar(lk)) ldlink_token_set(lk)
    h <- if (nzchar(x$study %||% "")) studio_attach(x$study) else NULL; if (!is.null(h)) on.exit(try(DBI::dbDisconnect(h$con), silent = TRUE), add = TRUE)
    check_opts_use(check_opts_for(h, x$a))   # Round 121 (I-428, I-430): the study's instrument settings, or those the saved pair was run with
    io_watch(get("BG_ACTIONS", globalenv())[[x$t]](h, x$a, ev))   # Round 146 (A-751)
    TRUE
  }, error = function(e) { ev("error", msg = msg_clean(conditionMessage(e)), job_t = x$t %||% "", sid = .bg_sid(x)); FALSE })   # Round 119 (I-389): which task failed, so the screen ends only its own wait
  if (nzchar(x$act %||% "")) ev("live_end", act = x$act)
  .bg_write_status(job, state = if (isTRUE(ok)) "done" else "error", finished = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  invisible(ok)
}

#' New messages of a job since byte `from`: list(lines, at, done). Only complete lines are taken; a job whose process is gone without
#' saying so is done (with an error message for the screen).
bg_poll <- function(job, from = 0) {
  f <- file.path(job, "events.jsonl"); n <- if (file.exists(f)) file.size(f) else 0
  lines <- character(); at <- from
  if (n > from) { con <- file(f, "rb"); on.exit(close(con)); seek(con, from); raw <- readBin(con, "raw", n - from)
    cut <- max(c(0L, which(raw == as.raw(10L)))); if (cut > 0) { lines <- strsplit(rawToChar(raw[seq_len(cut)]), "\n", fixed = TRUE)[[1]]; Encoding(lines) <- "UTF-8"; at <- from + cut } }   # Round 90: the job writes UTF-8; marked so, whatever this process's locale
  s <- .bg_status(job); gone <- .bg_dead(job, s) && .bg_mark_dead(job, s)   # Round 119 (I-225, I-236): also a job whose process never started
  if (!gone && !identical(s$state, .bg_status(job)$state)) return(bg_poll(job, from))   # the job wrote its result meanwhile: read it all
  if (gone) { msg <- .bg_fail_msg(job, s)
    if (file.exists(f) && file.size(f) > at) { con2 <- file(f, "rb"); raw <- readBin(con2, "raw", file.size(f)); close(con2); raw <- raw[-seq_len(at)]   # lines written before it ended
      cut <- max(c(0L, which(raw == as.raw(10L)))); if (cut > 0) { more <- strsplit(rawToChar(raw[seq_len(cut)]), "\n", fixed = TRUE)[[1]]; Encoding(more) <- "UTF-8"; lines <- c(lines, more); at <- at + cut } }
    lines <- c(lines, as.character(jsonlite::toJSON(list(t = "error", msg = msg, job = normalizePath(job, winslash = "/", mustWork = FALSE), job_t = s$t %||% "", log = .bg_log_tail(job),
                                                          retry = .bg_can_retry(job, s), sid = .bg_job_sid(job)), auto_unbox = TRUE)),
               if (nzchar(s$t %||% "")) as.character(jsonlite::toJSON(list(t = "live_end", act = s$t), auto_unbox = TRUE))) }
  lines <- gsub(.BG_HERE, .bg_here_json(.bg_study_of(job)), lines, fixed = TRUE)
  list(lines = lines[nzchar(lines)], at = at, done = s$state %in% c("done", "error") || gone, ok = identical(s$state, "done"))
}

# Round 136 (A-510): which study each engine has open, one small file per engine in the settings folder. A run, a sensitivity analysis and a
# package look for running tasks on disk, so two windows cannot mix results; but choices and notes of one window replaced those of the other.
.open_dir <- function() file.path(settings_dir(), "open_studies")
open_study_mark <- function(dir, pid = Sys.getpid()) {
  d <- .open_dir(); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines(c(normalizePath(dir, "/", mustWork = FALSE), format(Sys.time(), "%Y-%m-%d %H:%M:%S")), file.path(d, paste0(pid, ".txt")), useBytes = TRUE); invisible(TRUE)
}
open_study_drop <- function(pid = Sys.getpid()) invisible(unlink(file.path(.open_dir(), paste0(pid, ".txt"))))
#' TRUE when another running engine has this study open; the files of engines that are gone are removed.
open_study_elsewhere <- function(dir, alive = .bg_alive) {
  me <- normalizePath(dir, "/", mustWork = FALSE); hit <- FALSE
  for (f in list.files(.open_dir(), "^[0-9]+[.]txt$", full.names = TRUE)) { pid <- as.integer(sub("[.]txt$", "", basename(f))); if (identical(pid, Sys.getpid())) next
    x <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
    if (!isTRUE(tryCatch(alive(pid, if (length(x) > 1L) x[2]), error = function(e) TRUE))) { unlink(f); next }
    if (length(x) && identical(enc2utf8(x[1]), enc2utf8(me))) hit <- TRUE }
  hit
}
