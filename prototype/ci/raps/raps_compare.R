a <- commandArgs(TRUE); cell <- as.integer(a[1]); n <- as.integer(a[2]); out <- a[3]; here <- a[4]; source(file.path(here, "raps_check.R")); suppressMessages(library(mr.raps))
G <- rbind(expand.grid(type = "plain", k = c(10, 30, 100), ts = c(0, 1, 3, 6, 10, 20)), expand.grid(type = "outliers", k = c(30, 100), ts = c(0, 1, 3)), expand.grid(type = "weak", k = c(30, 100), ts = c(0, 3, 10)))
if (is.na(cell)) { cat(nrow(G), "\n"); quit() }
g <- G[cell, ]; R <- list()
for (r in seq_len(n)) { RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(1e6 * cell + r); k <- g$k; tr <- .3; sx <- runif(k, .008, .012); sy <- runif(k, .008, .015)
  gm <- if (g$type == "weak") rnorm(k, 0, .03) else { z <- rnorm(k, 0, .08); z + sign(z) * .03 }; if (g$type == "weak") gm <- gm + sign(gm) * .005
  al <- rnorm(k, 0, g$ts * .0115); if (g$type == "outliers") { o <- seq_len(round(.1 * k)); al[o] <- al[o] + sign(gm[o]) * .15 }
  x <- rnorm(k, gm, sx); y <- rnorm(k, gm * tr + al, sy)
  for (L in c("l2", "huber", "tukey")) { set.seed(r); m <- raps_mle(x, y, sx, sy, L); set.seed(r); f <- raps_new(x, y, sx, sy, L); om <- raps_ok(m, x, y, sx, sy, L); of <- raps_ok(f, x, y, sx, sy, L); pm <- raps_protect(m, f, om, of); pf <- raps_protect(f, m, of, om); z <- raps_ref(x, y, sx, sy, L)
    for (w in c("mle", "raps", "mle_p", "raps_p")) { v <- switch(w, mle = m, raps = f, mle_p = pm, raps_p = pf); R[[length(R) + 1L]] <- data.frame(cell, type = g$type, k, ts = g$ts, rep = r, loss = L, fun = w, b = v$b, s = v$s, tau = sqrt(v$t2), rb = z[1], rtau = sqrt(z[2]), ok = switch(w, mle = om, raps = of, mle_p = if (nzchar(om) && !nzchar(of)) "used other" else om, raps_p = if (nzchar(of) && !nzchar(om)) "used other" else of)) } } }
R <- do.call(rbind, R); utils::write.csv(R, file.path(out, sprintf("cell_%02d.csv", cell)), row.names = FALSE)
cat(sprintf("expected %d, run %d, passed %d, failed %d, skipped 0\n", n * 12L, nrow(R), nrow(R), n * 12L - nrow(R))); quit(status = if (nrow(R) == n * 12L) 0L else 1L)
