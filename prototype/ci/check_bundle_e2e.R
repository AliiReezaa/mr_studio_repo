# Round 119 (I-234): end-to-end test of a built app copied to another folder (the build folder no longer exists for the app, as on a
# user's computer). From the copy, with the bundle's own R, it runs what the installed app runs in the background:
#   1. the sample study's data check (validate) and its full Run (run_pair, all sample methods), as background jobs;
#   2. the installation check against the TwoSampleMR reference, and the replay check (the saved scripts rerun, every number compared);
#   2b. one of each kind the Results screens start: nearest genes (offline), outlier analysis, a run without chosen variants, the grid's
#       choices, the list of runs to compare and the reviewer self-check;
#   3. a package build in the background with the figures as PNG and PDF, and no font errors in its log;
#   4. PLINK from the bundle.
# Build 80 passed every build test and still could not start a single background job once installed.
# Usage:  R_HOME=<copy>/runtime/lib/R <R_HOME>/bin/exec/R --vanilla --no-echo --file=check_bundle_e2e.R --args <copy's resources folder>
# (on Windows: <copy>\runtime\Lib\R\bin\x64\Rterm.exe with R_HOME set the same way)
res <- normalizePath(commandArgs(TRUE)[1], winslash = "/", mustWork = TRUE)
engine <- file.path(res, "engine"); if (!dir.exists(engine)) stop("no engine folder in ", res)
base <- tempfile("e2e moved "); dir.create(base)
Sys.setenv(MRGUI_STUDIES_DIR = file.path(base, "MR Studio"), MRGUI_CONFIG_DIR = file.path(base, "config"), MRGUI_PUBMED = "off")
dir.create(Sys.getenv("MRGUI_STUDIES_DIR")); dir.create(Sys.getenv("MRGUI_CONFIG_DIR"))
t_all <- Sys.time(); n_pass <- 0L
fail <- function(...) { cat("FAIL ", ..., "\n", sep = ""); quit(status = 1L, save = "no") }
pass <- function(...) { n_pass <<- n_pass + 1L; cat("PASS ", ..., "\n", sep = "") }

# the engine, loaded as a background job loads it (bg_job_run)
args_dir <- engine
mf <- readLines(file.path(engine, "main.R"), warn = FALSE)
files <- regmatches(mf, regexpr("(?<=source\\(file\\.path\\(args_dir, \")[^\"]+", mf, perl = TRUE))
for (f in files) { source(file.path(engine, f), local = globalenv()); if (identical(f, "studio_core.R")) load_contracts(find_contracts_dir(engine)) }
options(mrgui.engine_dir = engine)
if (!identical(normalizePath(R.home(), winslash = "/"), normalizePath(file.path(res, "runtime", if (.Platform$OS.type == "windows") "Lib" else "lib", "R"), winslash = "/", mustWork = FALSE)))
  fail("this test must run with the copied bundle's own R, not ", R.home())

# a background job, followed to its end as the app follows it; the job's log is printed on failure
job_wait <- function(job, limit = 1800) { at <- 0; lines <- character(); t0 <- Sys.time()
  repeat { p <- bg_poll(job, at); at <- p$at; lines <- c(lines, p$lines)
    if (isTRUE(p$done)) break
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > limit) { cat(.bg_log_tail(job, 40L), sep = "\n"); fail("the background job did not finish in ", limit, " s: ", job) }
    Sys.sleep(1) }
  ev <- lapply(lines, function(l) tryCatch(jsonlite::parse_json(l), error = function(e) list(t = "")))
  err <- Filter(function(e) identical(e$t, "error"), ev)
  if (length(err) || !isTRUE(p$ok)) { cat(.bg_log_tail(job, 40L), sep = "\n"); fail("background job ", basename(job), " failed: ", paste(vapply(err, function(e) as.character(e$msg %||% ""), ""), collapse = " | ")) }
  list(ev = ev, log = if (file.exists(file.path(job, "job.log"))) readLines(file.path(job, "job.log"), warn = FALSE) else character()) }

h <- sample_study_create(src = file.path(engine, "sample")); on.exit(try(DBI::dbDisconnect(h$con), silent = TRUE), add = TRUE)
ex <- paste0("lib:", SAMPLE_SETS[["exposure"]]); out <- paste0("lib:", SAMPLE_SETS[["outcome"]])
pass("the sample study was created in ", h$dir)

v <- job_wait(bg_start(h$dir, "validate", list(pairs = list(list(ex = ex, out = out))), act = "valid"))
vl <- Filter(function(e) identical(e$t, "validation"), v$ev)
if (!length(vl) || nzchar(vl[[1]]$msg %||% "") || !length(vl[[1]]$rows)) fail("the data check (validate) gave no result: ", vl[[1]]$msg %||% "no validation event")
pass("the data check ran as a background job (", length(vl[[1]]$rows), " findings)")

# the outcome is binary, so the Steiger test needs its prevalence, which the analyst enters (the sample notes ask for it); 0.07 here
a <- list(ex = ex, out = out, methods = as.list(SAMPLE_METHODS), params = list(ci_level = 0.95, min_f = 0, ivw_model = "mre_floor"), prev = list(y = 0.07), i = 0L)
r <- job_wait(bg_start(h$dir, "run_pair", a, act = "run_all"))
pd <- Filter(function(e) identical(e$t, "pair_done"), r$ev)
if (!length(pd) || !isTRUE(pd[[1]]$ok) || !nzchar(pd[[1]]$folder %||% "")) fail("the sample Run did not finish: ", if (length(pd)) pd[[1]]$msg %||% "" else "no pair_done event")
folder <- pd[[1]]$folder
pass("the full sample Run finished as a background job (", length(SAMPLE_METHODS), " methods, ", pd[[1]]$secs %||% NA, " s)")

ui_state_set(h$con, "pairs", list(list(ex = ex, out = out, exName = SAMPLE_SETS[["exposure"]], outName = SAMPLE_SETS[["outcome"]], folder = folder, rev = FALSE,
                                       methods = as.list(SAMPLE_METHODS), params = a$params)))
sc <- sample_check(h)
if (!identical(sc$state, "passed")) fail("the installation check against the TwoSampleMR reference did not pass: ", sc$state)
pass("the installation check matches the TwoSampleMR reference")
# Round 119 (I-272): Run diagnostics' own job check and font check, from the bundle (build 80 said OK while every job died at start)
dj <- diag_job_check(timeout = 60); if (!isTRUE(dj$ok)) fail("Run diagnostics' background-task check failed: ", dj$detail)
df <- diag_font_check(); if (!isTRUE(df$ok)) fail("Run diagnostics' font check failed: ", df$detail)
pass("Run diagnostics proves a background task starts (", dj$detail, ") and draws a test PDF")

vp <- verify_pair(file.path(h$dir, "03_pairs", folder))
if (!nrow(vp) || !all(startsWith(vp$status, "verified"))) { print(vp[!startsWith(vp$status, "verified"), c("method", "estimand", "status", "note")]); fail("the replay check did not reproduce every saved number") }
pass("the replay check reran the saved scripts and reproduced all ", nrow(vp), " numbers")

# Round 119 (I-261): one of each kind of background task the Results and Instrument review screens start (build 80 lost them all)
evt <- function(j, kind) { e <- Filter(function(x) identical(x$t, kind), j$ev); if (!length(e)) fail("no ", kind, " event from the background job"); e[[1]] }
settings_set("offline", TRUE)
g <- evt(job_wait(bg_start(h$dir, "genes_lookup", list(), act = "genes_lookup")), "genes")
pass("the nearest-gene lookup ran as a background job (offline: ", if (isTRUE(g$ok)) "answered from the cache" else g$msg %||% "nothing sent", ")")
o <- evt(job_wait(bg_start(h$dir, "run_outliers", list(ex = ex, out = out, folder = folder, methods = as.list(SAMPLE_METHODS), params = a$params, prev = a$prev), act = "run_outliers")), "outliers_done")
if (!isTRUE(o$ok)) fail("the outlier analysis did not finish: ", o$msg %||% "")
pass("the outlier analysis ran as a background job")
vids <- vapply(pair_payload(h$dir, folder)$variants, function(x) as.character(x$id), "")[1:2]
s <- evt(job_wait(bg_start(h$dir, "run_sens", list(ex = ex, out = out, folder = folder, remove = as.list(vids), methods = list("ivw_mre", "egger"), params = a$params), act = "run_sens")), "sens_done")
if (!isTRUE(s$ok)) fail("the run without two variants did not finish: ", s$msg %||% "")
pass("a run without chosen variants ran as a background job")
go <- evt(job_wait(bg_start(h$dir, "grid_options", list(folder = folder, sel = list(), seq = 1L), act = "grid_options")), "grid_options")
if (!isTRUE(go$ok)) fail("the robustness grid choices were not read: ", go$msg %||% "")
rl <- evt(job_wait(bg_start(h$dir, "compare_list", list(), act = "compare_list")), "runs_list")
if (!isTRUE(rl$ok) || length(rl$runs) < 2L) fail("the list of runs to compare has fewer than 2 runs: ", rl$msg %||% "")
rc <- evt(job_wait(bg_start(h$dir, "reviewer_check", list(key = "e2e"), act = "reviewer_check")), "reviewer")
if (!isTRUE(rc$ok) || !length(rc$rows)) fail("the reviewer self-check gave no result: ", rc$msg %||% "")
pass("the grid choices, the list of runs (", length(rl$runs), ") and the reviewer self-check ran as background jobs")

k <- job_wait(bg_start(h$dir, "build_package", list(items = list("figs", "tables", "capsule"), width_mm = 180), act = "pkg"))
pk <- Filter(function(e) identical(e$t, "package_done"), k$ev)
if (!length(pk) || !isTRUE(pk[[1]]$ok)) fail("the package was not built: ", if (length(pk)) pk[[1]]$msg %||% "" else "no package_done event")
pkd <- list.dirs(h$dir, recursive = TRUE); pkd <- pkd[basename(pkd) == pk[[1]]$folder][1]   # the event names the folder; it is in the study
if (is.na(pkd)) fail("the package folder ", pk[[1]]$folder, " was not found in the study")
fl <- list.files(pkd, recursive = TRUE, full.names = TRUE)
png <- fl[grepl("\\.png$", fl)]; pdf <- fl[grepl("\\.pdf$", fl)]
if (!length(png) || !length(pdf) || any(file.size(c(png, pdf)) < 2000)) fail("the figures were not written as PNG and PDF: ", length(png), " PNG, ", length(pdf), " PDF")
if (any(grepl("Fontconfig (error|warning)|font family .* not found|invalid font|no font could be found", c(k$log, v$log, r$log), ignore.case = TRUE)))
  fail("the figure fonts failed: ", paste(grep("[Ff]ont", c(k$log, r$log), value = TRUE), collapse = " | "))
if (!isTRUE(pk[[1]]$fonts %||% TRUE) && .Platform$OS.type != "windows") fail("the figures were drawn without the bundled fonts (Cairo not available)")
pass("the package was built in the background: ", length(png), " PNG and ", length(pdf), " PDF figures, no font errors")

pl <- plink_bin(); if (is.na(pl) || !nzchar(pl) || !file.exists(pl)) fail("PLINK was not found in the bundle")
o <- suppressWarnings(system2(pl, "--version", stdout = TRUE, stderr = TRUE))
if (!identical(as.integer(attr(o, "status") %||% 0L), 0L) || !any(grepl("PLINK", o))) fail("PLINK from the bundle did not run: ", paste(o, collapse = " | "))
if (!startsWith(normalizePath(pl, winslash = "/"), res)) fail("PLINK was not the bundle's own: ", pl)
pass("PLINK from the bundle runs (", o[grepl("PLINK", o)][1], ")")

cat(sprintf("check_bundle_e2e: %d checks passed in %.0f s, from %s\n", n_pass, as.numeric(difftime(Sys.time(), t_all, units = "secs")), res))
