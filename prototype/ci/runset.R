# runs single tests with the setup lines of the suite, from the root of a code copy: runset.R <tests.R> <expected number>
RUNARG <- commandArgs(TRUE); for (x in parse(text = readLines("prototype/engine/test_studio.R", encoding = "UTF-8")[3:10])) eval(x, globalenv())
n0 <- c(0L, 0L); expect <- function(w, e) { ok <- isTRUE(suppressWarnings(tryCatch(local(e), error = function(z) { cat("   stop:", conditionMessage(z), "\n"); FALSE }))); n0[2L - ok] <<- n0[2L - ok] + 1L; cat(if (ok) "PASS " else "FAIL ", w, "\n") }
for (x in parse(RUNARG[1], encoding = "UTF-8")) eval(x, globalenv()); ok0 <- n0[2] == 0L && sum(n0) == as.integer(RUNARG[2]); cat(sprintf("EXPECTED %s, run %d, passed %d, failed %d\n", RUNARG[2], sum(n0), n0[1], n0[2]))
if (!ok0) quit(status = 1)
