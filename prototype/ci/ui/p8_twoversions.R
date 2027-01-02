# Phase 8, H6: an older and the new version of MR Studio at the same time, each on its own copy of one studies folder. Linux, macOS, Windows.
#   Rscript --vanilla p8_twoversions.R OLD_ENGINE_DIR NEW_ENGINE_DIR WORK          (WORK = a new folder; P8FILES = the folder that holds p8common.R; each engine has its contracts folder in the usual place beside it)
# Expected number of comparisons: 9. Time about three minutes.
me <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])); source(file.path(Sys.getenv("P8FILES", "."), "p8common.R")); a <- commandArgs(TRUE); `%||%` <- function(a, b) if (is.null(a)) b else a
if (length(a) == 5L && a[1] == "child") {          # child MODE ENGINE PLACE OUT: one version works on PLACE/studies and PLACE/config and writes what it reads to OUT
  E <- p8_engine(a[3], tempfile("engine_")); Sys.setenv(MRGUI_STUDIES_DIR = file.path(a[4], "studies"), MRGUI_CONFIG_DIR = file.path(a[4], "config")); p <- pair_input("expA", "outA"); out <- list(ready = format(Sys.time(), "%H:%M:%OS3"))
  run <- function(h, m) { r <- studio_run(h, p$exposure_label, p$outcome_label, p$input, m, idx = 1L); stopifnot(!length(Filter(function(x) !identical(x$status, "ok"), r$results))) }
  if (a[2] == "make") { h <- studio_new("Shared"); run(h, c("ivw_mre", "egger")); settings_set("setup_done", TRUE) } else h <- tryCatch(studio_open("Shared"), error = function(e) { out$refused <<- conditionMessage(e); NULL })
  if (!is.null(h)) { if (a[2] == "more") run(h, c("ivw_mre", "egger", "wm")); f <- list.files(file.path(h$dir, "03_pairs"), "^P"); e <- pair_payload(h$dir, f[1])$estimates; out$ivw <- NULL
    for (x in if (is.data.frame(e)) split(e, seq_len(nrow(e))) else e) if (identical(as.character(x$method), "ivw_mre") && identical(as.character(x$estimand), "causal_effect")) out$ivw <- as.numeric(x$estimate)
    out$tables <- sort(list.files(file.path(h$dir, "03_pairs", f[1], "04_tables"), "_estimates[.]csv$")); DBI::dbDisconnect(h$con) }
  d <- p$input$data; w <- d$beta_x^2 / d$se_y^2; out$hand <- sum(d$beta_x * d$beta_y / d$se_y^2) / sum(w); saveRDS(out, a[5]); quit(save = "no", status = 0L) }
if (length(a) < 3L) p8_stop("usage: p8_twoversions.R OLD_ENGINE_DIR NEW_ENGINE_DIR WORK")
if (dir.exists(a[3])) p8_stop("already there, nothing was changed: ", a[3]); p8_guard(a[3]); dir.create(a[3], recursive = TRUE); W <- normalizePath(a[3], winslash = "/"); old <- file.path(W, "old"); new <- file.path(W, "new"); for (d in c("studies", "config")) dir.create(file.path(old, d), recursive = TRUE)
child <- function(mode, engine, place, out, wait = TRUE) system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(me), "child", mode, shQuote(engine), shQuote(place), shQuote(out)), wait = wait, stdout = paste0(out, ".log"), stderr = paste0(out, ".log"))
get <- function(out, s = 300) { for (i in seq_len(s)) if (file.exists(out)) break else Sys.sleep(1); Sys.sleep(1); if (!file.exists(out)) { cat(readLines(paste0(out, ".log"), warn = FALSE), sep = "\n"); p8_stop("this child gave no answer: ", basename(out)) }; readRDS(out) }
sums <- function(d) { f <- sort(list.files(d, recursive = TRUE, all.files = TRUE)); f <- f[!grepl("[.]sqlite(-wal|-shm)?$", f)]; stats::setNames(p8_sha(file.path(d, f)), f) }      # the project file itself may change its bytes when it is opened; its content is read below
o <- function(n) file.path(W, paste0(n, ".rds")); child("make", a[1], old, o("made")); m <- get(o("made")); near("the study of the old version: IVW", m$ivw, m$hand, 1e-8)
dir.create(new); stopifnot(all(file.copy(list.files(old, full.names = TRUE), new, recursive = TRUE))); before <- sums(old)
child("more", a[2], new, o("new"), wait = FALSE); child("read", a[1], old, o("old"), wait = FALSE); n <- get(o("new")); r <- get(o("old"))      # both at the same time
near("the new version opens the study of the old one and gives the same number", n$ivw %||% NA_real_, m$ivw, 1e-10); ok("and adds the weighted median", length(n$tables) == 3L, paste(n$tables, collapse = ", "))
near("the old version reads its own folder as before", r$ivw %||% NA_real_, m$ivw, 1e-12); ok("with the same tables", identical(r$tables, m$tables), paste(r$tables, collapse = ", "))
now <- sums(old); ok("the new version changed no file of the old folder", length(before) > 5L && identical(now[names(before)], before), paste(names(before)[is.na(now[names(before)]) | now[names(before)] != before], collapse = ", "))
child("read", a[1], new, o("back")); b <- get(o("back")); ok("the old version on the folder of the new one: it reads the same number, or says that the study is of a newer version", if (is.null(b$refused)) abs(b$ivw - m$ivw) < 1e-10 else grepl("This study was saved by a newer MR Studio", b$refused), b$refused %||% b$ivw)
ok("no study was lost or doubled", identical(list.files(file.path(new, "studies"), "^Shared"), "Shared") && identical(list.files(file.path(old, "studies"), "^Shared"), "Shared"))
s <- jsonlite::fromJSON(file.path(new, "config", "settings.json")); ok("the settings can still be read", isTRUE(s$setup_done))
p8_end(9L)
