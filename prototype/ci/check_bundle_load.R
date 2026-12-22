# Round 119 (I-341): the packages with compiled code load in R from the installed app, started with the PATH the shell gives the
# engine on Windows (the runtime's DLL folders, then the folders of a clean PC). build-88 passed CI while R could not start on a
# tester's PC: "libgcc_s_seh-1.dll was not found". A failure prints the error and stops with status 1.
# Usage:  Rterm.exe --vanilla --no-echo --file=check_bundle_load.R
pk <- c("httpuv", "jsonlite", "RSQLite", "nanoparquet", "data.table", "Rcpp", "mvtnorm", "MendelianRandomization", "TwoSampleMR")
cat("PATH:", Sys.getenv("PATH"), "\n")
bad <- character()
for (p in pk) {
  e <- tryCatch({ loadNamespace(p); "" }, error = function(e) conditionMessage(e))
  cat(if (nzchar(e)) "FAIL" else "PASS", p, e, "\n")
  if (nzchar(e)) bad <- c(bad, p)
}
if (length(bad)) { cat("I-341: these packages do not load with the PATH of a clean PC:", bad, "\n"); quit(status = 1) }
cat("I-341: all", length(pk), "packages load\n")
