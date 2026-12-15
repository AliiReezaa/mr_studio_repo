# Round 119 (I-224): start a background job from an installed (moved) bundle exactly as the app does, and fail if it does not run.
# Build 80 shipped an R launcher (lib/R/bin/R) that still named the build folder, so every job started through Rscript (Run, downloads,
# earlier-studies check, replay check) died at once, while the engine itself (started as bin/exec/R) worked. Usage, with the bundle's own R:
#   R_HOME=<bundle>/runtime/lib/R <R_HOME>/bin/exec/R --vanilla --no-echo --file=check_bundle_jobs.R --args <bundle resources folder>
res <- normalizePath(commandArgs(TRUE)[1], mustWork = TRUE)
pick <- function(f, keep) { for (e in parse(f, keep.source = FALSE)) if (is.call(e) && identical(as.character(e[[1]]), "<-") && as.character(e[[2]]) %in% keep) eval(e, globalenv()) }
pick(file.path(res, "contracts", "r", "script.R"), "default_rscript")
pick(file.path(res, "engine", "resource_core.R"), "rscript_background")
stopifnot(is.function(default_rscript), is.function(rscript_background))
d <- tempfile("bundle job "); dir.create(d); out <- file.path(d, "result.txt"); log <- file.path(d, "job.log")
code <- sprintf("writeLines(c(R.home(), as.character(packageVersion('jsonlite'))), %s)", deparse(out))
rscript_background(c("--vanilla", "-e", shQuote(code)), log = log)
for (i in seq_len(120)) { if (file.exists(out)) break; Sys.sleep(1) }
Sys.sleep(1); lg <- if (file.exists(log)) readLines(log, warn = FALSE) else character()
fail <- function(why) { cat("FAIL", why, "\n--- job.log ---\n", paste(lg, collapse = "\n"), "\n", sep = ""); quit(status = 1L) }
if (!file.exists(out)) fail("a background job started from the bundle did not run")
r <- readLines(out, warn = FALSE)
if (!identical(normalizePath(r[1]), normalizePath(R.home()))) fail(paste("the job ran with another R:", r[1]))
if (any(grepl("ignoring environment value of R_HOME|No such file|cannot open", lg))) fail("the job log shows a broken launcher")
cat("PASS a background job started from the bundle at", res, "ran with its own R (", r[1], ")\n")
