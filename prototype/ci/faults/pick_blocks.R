# Runs chosen tests of prototype/engine/test_studio.R (and of a file with new tests) without the rest of the suite.
# Usage, from the repository root:
#   Rscript --vanilla pick_blocks.R <test file> <file with test names, one per line> <closure|prefix> [<file with new tests>]
# closure: the set-up, the blocks with the named tests, and the earlier blocks that make the objects those blocks use
# prefix:  the set-up and every block up to the last one with a named test
# The last lines say how many of the named tests were found in the chosen blocks. Exit code 1 when a name is not found, or when nothing ran.
# A name may be a part of the test name. Each block that stops is reported as "ERROR  line n: message"; the run goes on.
a <- commandArgs(TRUE)
.pk <- new.env()
.pk$file <- a[1]; .pk$names <- readLines(a[2], encoding = "UTF-8", warn = FALSE); .pk$names <- .pk$names[nzchar(.pk$names)]
.pk$mode <- a[3]; .pk$extra <- if (length(a) > 3) a[4] else ""
rm(a)

# the names a block assigns in the global environment (also with <<- and assign() inside functions and local())
.pk$targets <- function(e, top = TRUE) {
  out <- character(); if (!is.call(e)) return(out)
  f <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
  if (f %in% c("<-", "=", "<<-") && length(e) == 3L && (top || f == "<<-")) { t <- e[[2]]; while (is.call(t) && length(t) > 1L) t <- t[[2]]; if (is.name(t) || is.character(t)) out <- as.character(t) }
  if (f == "assign" && length(e) >= 3L && is.character(e[[2]])) out <- c(out, e[[2]])
  if (f == "for" && top) out <- c(out, as.character(e[[2]]))
  inner <- top && !(f %in% c("function", "local"))
  for (k in seq_along(e)) if (is.call(e[[k]])) out <- c(out, .pk$targets(e[[k]], inner))
  unique(out)
}
# the names a block needs from outside
.pk$needs <- function(e) {
  f <- function() NULL; body(f) <- e; g <- tryCatch(codetools::findGlobals(f), error = function(err) all.names(e))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && length(e) == 3L) { own <- .pk$left(e[[2]]); if (is.call(e[[2]]) || own %in% all.names(e[[3]])) g <- c(g, own) }
  unique(g)
}
.pk$left <- function(t) { while (is.call(t) && length(t) > 1L) t <- t[[2]]; as.character(t) }
.pk$fresh <- function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && length(e) == 3L && is.name(e[[2]])) as.character(e[[2]]) else character()
.pk$is_expect <- function(e) is.call(e) && identical(e[[1]], as.name("expect"))
.pk$always <- function(s) grepl("^(Sys\\.setenv|options|source|suppressPackageStartupMessages|library)\\(", s)

.pk$lines <- readLines(.pk$file, encoding = "UTF-8", warn = FALSE)
.pk$first <- grep("^err_of <- ", .pk$lines)[1]
if (is.na(.pk$first)) stop("the set-up of the test file was not found")
eval(parse(text = .pk$lines[seq_len(.pk$first)], encoding = "UTF-8"), globalenv())

.pk$read <- function(f) { e <- parse(f, encoding = "UTF-8", keep.source = TRUE); r <- attr(e, "srcref")
  list(e = e, text = vapply(r, function(x) paste(as.character(x), collapse = "\n"), ""), line = vapply(r, function(x) as.integer(x)[1], 0L), file = f) }
.pk$has <- function(text) Reduce(`|`, lapply(.pk$names, function(n) grepl(n, text, fixed = TRUE) | grepl(gsub("%", "%%", n, fixed = TRUE), text, fixed = TRUE)), rep(FALSE, length(text)))
.pk$run <- function(z, k) for (i in k) { cat("BLOCK  line", z$line[i], "\n")
  tryCatch(eval(z$e[[i]], globalenv()), error = function(err) cat("ERROR  line ", z$line[i], ": ", gsub("\n", " ", conditionMessage(err)), "\n", sep = "")) }

# the numbers of the blocks to run, in the order of the file
.pk$choose <- function(z) {
  after <- which(z$line > .pk$first); hit <- intersect(which(.pk$has(z$text)), after); if (!length(hit)) return(integer())
  if (.pk$mode == "prefix" || !requireNamespace("codetools", quietly = TRUE)) return(after[after <= max(hit)])
  tg <- lapply(z$e, .pk$targets); made <- unique(unlist(tg[after])); keep <- hit
  for (h in hit) { need <- intersect(.pk$needs(z$e[[h]]), made)
    for (j in rev(after[after < h])) { ex <- z$e[[j]]; nd <- NULL
      use <- length(intersect(tg[[j]], need)) > 0L || .pk$always(z$text[j])
      if (!use && !.pk$is_expect(ex) && !length(.pk$fresh(ex))) { nd <- .pk$needs(ex); use <- length(intersect(nd, need)) > 0L }
      if (use) { keep <- c(keep, j); need <- union(setdiff(need, .pk$fresh(ex)), intersect(if (is.null(nd)) .pk$needs(ex) else nd, made)) } } }
  sort(unique(keep))
}
.pk$main <- .pk$read(.pk$file); .pk$keep <- .pk$choose(.pk$main); .pk$run(.pk$main, .pk$keep)
if (nzchar(.pk$extra)) { .pk$new <- .pk$read(.pk$extra); .pk$run(.pk$new, which(.pk$has(.pk$new$text))) }
.pk$all <- c(.pk$main$text[.pk$keep], if (nzchar(.pk$extra)) .pk$new$text)
.pk$found <- vapply(.pk$names, function(n) any(grepl(n, .pk$all, fixed = TRUE) | grepl(gsub("%", "%%", n, fixed = TRUE), .pk$all, fixed = TRUE)), TRUE)
if (!all(.pk$found)) cat(paste0("ERROR  name not found: ", .pk$names[!.pk$found]), sep = "\n")
cat(sprintf("\n%d blocks of the suite; names expected %d, found %d\n", length(.pk$keep), length(.pk$names), sum(.pk$found)))
cat(sprintf("expected %d, run %d, passed %d, failed %d, skipped %d\n", n_pass + n_fail + n_skip, n_pass + n_fail, n_pass, n_fail, n_skip))
quit(save = "no", status = if (!all(.pk$found) || n_pass + n_fail == 0L) 1L else 0L)
