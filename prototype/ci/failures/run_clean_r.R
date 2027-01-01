# UNTESTED draft, never run. Group M: the exported code in an R that has never seen the app. Base R only; do not source p8common.R here.
#   Rscript --vanilla run_clean_r.R PAIR_DIR LIBRARY [--install]
#     PAIR_DIR = the folder "pair" of make_clean_pair.R; LIBRARY = a new, empty folder for R packages
#     --install = really run the install lines that the exported script prints. Only on a temporary machine, or with permission.
# Expected number of comparisons: 6 with --install, 3 without.
a <- commandArgs(TRUE); if (length(a) < 2L) { cat("usage: run_clean_r.R PAIR_DIR LIBRARY [--install]\n"); quit(save = "no", status = 2L) }
pd <- normalizePath(a[1], winslash = "/", mustWork = TRUE); lib <- a[2]; inst <- "--install" %in% a; n <- k <- 0L
if (dir.exists(lib)) { cat("STOPPED, NOT RUN: the library folder exists already\n"); quit(save = "no", status = 2L) }; dir.create(lib, recursive = TRUE); lib <- normalizePath(lib, winslash = "/")
ok <- function(what, cond, seen = "") { n <<- n + 1L; if (!isTRUE(cond)) k <<- k + 1L; cat(if (isTRUE(cond)) "PASS " else "FAIL ", what, if (!isTRUE(cond) && nzchar(seen)) paste0("  [seen: ", substr(seen, 1, 400), "]"), "\n", sep = "") }
run <- function() suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(file.path(pd, "VERIFY_IN_R.R"))), stdout = TRUE, stderr = TRUE, env = c(paste0("R_LIBS=", lib), "R_LIBS_USER=-", "R_LIBS_SITE=-")))
o <- run(); need <- sub(".*: ", "", grep("^These R packages are not installed in your R yet: ", o, value = TRUE)); L <- trimws(grep("^  (install[.]packages|remotes::install_)", o, value = TRUE)); pk <- if (length(need)) strsplit(need, ", ")[[1]] else character()
ok("the missing packages are listed, readxl too", length(pk) > 1L && "readxl" %in% pk, paste(utils::tail(o, 5), collapse = " | "))
ok("there is one install line for each missing package", length(pk) > 0 && all(vapply(pk, function(p) any(grepl(paste0("[\"/]", p, "[\"@]"), L)) || p %in% c("MRPRESSO", "MRAPSS") && any(grepl(sub("^MR", "MR-", p), L, fixed = TRUE)), TRUE)), paste(L, collapse = " | "))
f <- list.files(pd, pattern = "[.](R|csv|txt|md|json)$", recursive = TRUE, full.names = TRUE); home <- unique(c(path.expand("~"), Sys.info()[["user"]])); home <- home[nchar(home) > 3L]
hit <- f[vapply(f, function(x) { t <- readLines(x, warn = FALSE); any(vapply(home, function(z) any(grepl(z, t, fixed = TRUE, useBytes = TRUE)), TRUE)) || any(grepl("/Users/|/home/|[A-Z]:[/\\\\]Users", t, useBytes = TRUE)) }, TRUE)]
ok("no user name or home folder in a text file of the pair", !length(hit), paste(basename(hit), collapse = ", "))
if (inst) { .libPaths(lib); options(repos = Sys.getenv("CLEAN_REPOS", "https://cloud.r-project.org")); bad <- character(); for (l in L) { e <- tryCatch({ eval(parse(text = l)); "" }, error = function(e) conditionMessage(e)); if (nzchar(e)) bad <- c(bad, paste(l, e)) }
  ok("every install line works", !length(bad), paste(bad, collapse = " | ")); ok("every package can be loaded", all(vapply(pk, requireNamespace, TRUE, quietly = TRUE, lib.loc = lib))); o <- run()
  ok("all numbers equal the saved ones (1e-8, the limit of the exported script)", any(grepl("^RESULT: ALL [0-9]+ NUMBERS MATCH", o)), paste(grep("^RESULT|^  - ", o, value = TRUE), collapse = " | ")) }
want <- if (inst) 6L else 3L; if (n != want) cat(sprintf("FAIL the number of comparisons must be %d\n", want))
cat(sprintf("expected %d, run %d, passed %d, failed %d, skipped %d\n", want, n, n - k, k, max(0L, want - n))); cat(sprintf("%d compared, %d failed\n", n, k)); quit(save = "no", status = if (k > 0L || n != want) 1L else 0L)
