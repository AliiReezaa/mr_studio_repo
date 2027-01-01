# writes test_studio_timed.R: the same tests in the same order, with the time of every top-level expression written to SUITE_TIMES
f <- "prototype/engine/test_studio.R"; L <- readLines(f, encoding = "UTF-8", warn = FALSE); e <- parse(f, encoding = "UTF-8", keep.source = TRUE)
r <- t(vapply(attr(e, "srcref"), function(x) as.integer(x)[c(1, 3)], integer(2))); n <- nrow(r)
end <- r[, 2]; free <- c(r[-1, 1] > end[-n], TRUE)
out <- character(); last <- 0L
for (i in which(free)) { out <- c(out, L[(last + 1L):end[i]], sprintf(".tm(%dL)", end[i])); last <- end[i] }
if (last < length(L)) out <- c(out, L[(last + 1L):length(L)])
k <- max(which(grepl("^\\.tm\\(", out))); out <- out[-k]
head <- c(".t0 <- proc.time()[[3]]; cat('line,seconds\\n', file = Sys.getenv('SUITE_TIMES'))",
  ".tm <- function(l) { t <- proc.time()[[3]]; cat(l, ',', round(t - .t0, 2), '\\n', sep = '', file = Sys.getenv('SUITE_TIMES'), append = TRUE); .t0 <<- t }")
writeLines(c(head, out), "prototype/engine/test_studio_timed.R", useBytes = TRUE); invisible(parse("prototype/engine/test_studio_timed.R", encoding = "UTF-8")); cat(sum(free), "marks for", n, "expressions\n")
