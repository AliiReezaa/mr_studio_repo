# splits prototype/engine/test_studio.R into parts that run side by side, and puts their logs together again
#   split_suite.R split <times.csv> <parts> <folder>      split_suite.R merge <folder> <log of the whole run>
# A group is one or more complete top-level expressions. A group goes into one part only when it is a closed block, local({...}), that changes no common state;
# all other groups are common and run in every part, in the order of the file. Nothing is left out: the merge compares every test line.
a <- commandArgs(TRUE); f <- "prototype/engine/test_studio.R"
if (a[1] == "split") {
  L <- readLines(f, encoding = "UTF-8", warn = FALSE); e <- parse(f, encoding = "UTF-8", keep.source = TRUE); tm <- read.csv(a[2]); K <- as.integer(a[3]); dir.create(a[4], showWarnings = FALSE, recursive = TRUE)
  r <- t(vapply(attr(e, "srcref"), function(x) as.integer(x)[c(1, 3)], integer(2))); n <- nrow(r); end <- r[, 2]; free <- which(c(r[-1, 1] > end[-n], TRUE)); g <- findInterval(seq_len(n), free, left.open = TRUE) + 1L; G <- length(free)
  target <- function(x) { while (is.call(x)) x <- x[[2]]; as.character(x)[1] }
  assigned <- function(x) { if (!is.call(x)) { if (is.pairlist(x) || is.expression(x)) return(unlist(lapply(as.list(x), function(z) if (missing(z)) NULL else assigned(z)))); return(NULL) }
    h <- if (is.symbol(x[[1]])) as.character(x[[1]]) else ""
    own <- if (h %in% c("<-", "<<-", "=") && length(x) == 3L) target(x[[2]]) else if (h %in% c("for")) as.character(x[[2]]) else if (h %in% c("assign", "delayedAssign") && is.character(x[[2]])) x[[2]] else NULL
    c(own, unlist(lapply(as.list(x), function(z) if (missing(z)) NULL else assigned(z)))) }
  wide <- c("source", "load_contracts", "Sys.setenv", "Sys.unsetenv", "options", "setwd", "sys.source", "library", "attachNamespace", "Sys.setlocale", "RNGkind", "rm", "quit", "q", "attach", "assignInNamespace", "trace", "untrace", "unlockBinding")
  A <- N <- vector("list", G); W <- logical(G)
  for (i in seq_len(G)) { ex <- e[g == i]; A[[i]] <- setdiff(unique(unlist(lapply(as.list(ex), assigned))), c("n_pass", "n_fail", "n_skip")); N[[i]] <- unique(c(all.names(ex), unlist(lapply(as.list(ex), function(z) { s <- character(); w <- function(y) if (is.character(y)) s <<- c(s, y) else if (is.call(y) || is.pairlist(y)) for (q in as.list(y)) if (!missing(q)) w(q); w(z); s })))); W[i] <- any(wide %in% N[[i]]) }
  cnt <- table(unlist(N)); sec <- tm$seconds[match(end[free], tm$line)]; len <- diff(c(0L, end[free])); known <- !is.na(sec); rate <- sum(sec[known]) / sum(len[known]); sec[!known] <- len[!known] * rate; cat(sum(!known), "groups without a measured time: estimated from their number of lines\n")
  # only closed blocks, local({...}), may stand in one part: other lines can hand files to a later line. What a block assigns stays inside it, except <<- and assign()
  out_of <- function(x) { if (!is.call(x)) return(NULL); h <- if (is.symbol(x[[1]])) as.character(x[[1]]) else ""; c(if (h == "<<-") target(x[[2]]) else if (h %in% c("assign", "delayedAssign") && is.character(x[[2]])) x[[2]], unlist(lapply(as.list(x), function(z) if (missing(z)) NULL else out_of(z)))) }
  closed <- vapply(seq_len(G), function(i) all(vapply(as.list(e[g == i]), function(x) is.call(x) && identical(x[[1]], quote(local)), TRUE)), TRUE)
  own <- vapply(seq_len(G), function(i) closed[i] && !W[i] && !any(vapply(setdiff(unique(unlist(lapply(as.list(e[g == i]), out_of))), c("n_pass", "n_fail", "n_skip")), function(v) isTRUE(cnt[v] > 1L), TRUE)), TRUE); own[G] <- FALSE
  part <- integer(G); load <- rep(0, K); for (i in order(-sec)) if (own[i]) { k <- which.min(load); part[i] <- k; load[k] <- load[k] + sec[i] }
  first <- c(1L, end[free][-G] + 1L)
  for (k in seq_len(K)) { out <- character(); for (i in seq_len(G)) if (part[i] %in% c(0L, k)) out <- c(out, sprintf("cat('@@ %d %s', proc.time()[[3]], '\\n')", end[free][i], if (part[i]) "own" else "common"), L[first[i]:end[free][i]]); p <- file.path(a[4], sprintf("part%d.R", k)); writeLines(out, p, useBytes = TRUE); invisible(parse(p, encoding = "UTF-8")) }
  write.csv(data.frame(line = end[free], part = part, seconds = sec, wide = W), file.path(a[4], "plan.csv"), row.names = FALSE)
  cat(sprintf("%d groups: %d in one part only, %d common; common %.0f s, parts %s s, whole %.0f s\n", G, sum(part > 0), sum(part == 0), sum(sec[part == 0]), paste(round(load), collapse = ", "), sum(sec)))
  o <- order(-sec * (part == 0))[1:15]; cat("longest common groups (line: seconds):", paste0(end[free][o], ": ", round(sec[o])), sep = "\n  "); cat("\n")
} else {
  P <- read.csv(file.path(a[2], "plan.csv")); K <- max(P$part); rd <- function(p) sub("\r$", "", readLines(p, warn = FALSE, encoding = "UTF-8")); keep <- function(x) x[grepl("^(PASS|FAIL) |^SKIP", x, useBytes = TRUE)]
  by <- lapply(seq_len(K), function(k) { x <- rd(file.path(a[2], sprintf("part%d.log", k))); m <- grep("^@@ ", x, useBytes = TRUE); id <- as.integer(sub("^@@ ([0-9]+) .*", "\\1", x[m])); z <- rep(NA_integer_, length(x)); z <- c(NA, id)[findInterval(seq_along(x), m) + 1L]; split(x, factor(z, levels = P$line)) })
  ord <- unlist(lapply(seq_len(nrow(P)), function(i) keep(by[[max(1L, P$part[i])]][[as.character(P$line[i])]]))); whole <- keep(rd(a[3])); bad <- 0L
  done <- vapply(seq_len(K), function(k) any(grepl("^[0-9]+ passed, [0-9]+ failed$", rd(file.path(a[2], sprintf("part%d.log", k))), useBytes = TRUE)), TRUE); if (!all(done)) { cat("parts without a summary:", which(!done), "\n"); bad <- bad + 1L }
  for (i in which(P$part == 0)) for (k in seq_len(K)[-1]) if (!identical(keep(by[[1]][[as.character(P$line[i])]]), keep(by[[k]][[as.character(P$line[i])]]))) { bad <- bad + 1L; cat("common group ending at line", P$line[i], "differs between part 1 and part", k, "\n") }
  n <- max(length(ord), length(whole)); length(ord) <- length(whole) <- n; d <- which(is.na(ord) | is.na(whole) | ord != whole); for (i in head(d, 20)) cat("whole:", whole[i], "\nparts:", ord[i], "\n")
  bad <- bad + length(d); cat(sprintf("%d compared, %d failed\n", n, bad)); if (bad || !n) quit(status = 1)
}
