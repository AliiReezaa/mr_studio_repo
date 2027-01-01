# how far the letters of the redrawn figures (5, 6, 7, 8) stay from the edges of the image on this system, and which font draws them
T <- readLines("prototype/engine/test_studio.R", encoding = "UTF-8"); for (x in parse(text = T[3:10])) eval(x, globalenv())
i <- grep("^  cut131 <- function", T); j <- grep("^  far131 <- function", T); for (x in parse(text = T[i:(j - 2L)])) eval(x, globalenv())
cat("device font:", if (nzchar(Sys.which("fc-match"))) system2("fc-match", "sans", stdout = TRUE) else "fc-match not there", "|", R.version$platform, "\n")
H <- list(fig5 = function(w) round(w * 0.85) + 8 + (if (w < 120) 30 else 0), fig6 = function(w) 25 + 4 * (n131 + 4), fig7 = function(w) round(w * 0.75) + (if (w < 120) 30 else 0), fig8 = function(w) round(w * 0.75) + (if (w < 120) 30 else 0)); tt <- c("Simulated outcome B ~ Simulated exposure B", t131); n <- 0L
for (f in names(H)) for (w in c(75, 120, 180)) for (z in tt) { hh <- H[[f]](w); g <- .fig_wrap_labs(suppressMessages(knigge_figures(k131, z, w)[[f]]), w, hh); d <- -1; for (m in seq(0, 8, .5)) { q <- cut131(w, hh, function() suppressWarnings(print(g)), m); if (q[["cut"]] == 0) d <- m else break }
  n <- n + 1L; cat(sprintf("%s %3d mm: nearest letter at least %.1f points inside (%d letters)%s | %s\n", f, w, d, q[["all"]], if (d < 0) "  CUT" else "", substr(z, 1, 40))) }
cat(sprintf("expected 36, run %d\n", n))
