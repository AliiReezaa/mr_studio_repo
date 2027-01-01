# MR-RAPS with balanced pleiotropy: the app, the script from the paper and mr.raps.mle, beside every solution of the two equations
args_dir <- normalizePath("prototype/engine"); h <- "prototype/ci/raps"; source(file.path(h, "lib.R")); source(file.path(h, "data.R")); source(file.path(h, "paper_raps.R"), local = (pp <- new.env()))
n <- 0L; bad <- 0L; near <- function(a, b, s) is.finite(a) && is.finite(b) && abs(a - b) < .05 * s
eqs <- function(bx, sx, by, sy, loss) { k <- c(l2 = Inf, huber = 1.345, tukey = 4.685)[[loss]]
  rho <- switch(loss, l2 = function(r) r^2 / 2, huber = function(r) ifelse(abs(r) <= k, r^2 / 2, k * (abs(r) - k / 2)), tukey = function(r) ifelse(abs(r) <= k, 1 - (1 - (r / k)^2)^3, 1))
  r1 <- switch(loss, l2 = function(r) r, huber = function(r) pmax(pmin(r, k), -k), tukey = function(r) ifelse(abs(r) <= k, 6 * r / k^2 * (1 - (r / k)^2)^2, 0))
  del <- if (loss == "l2") 1 else 2 * (integrate(function(r) r * r1(r) * dnorm(r), 0, k, rel.tol = 1e-10)$value + integrate(function(r) r * r1(r) * dnorm(r), k, k + 10, rel.tol = 1e-10)$value)
  v <- function(b, t) sx^2 * b^2 + sy^2 + t; z <- function(b, t) (by - b * bx) / sqrt(v(b, t))
  list(p1 = function(b, t) sum(r1(z(b, t)) * (by * sx^2 * b + bx * (sy^2 + t)) / v(b, t)^1.5), p2 = function(b, t) { q <- z(b, t); sum(sx^2 * (q * r1(q) - del) / v(b, t)) }, obj = function(b, t) sum(rho(z(b, t)))) }
# all solutions: for each overdispersion all zeros of the first equation in beta, then changes of sign of the second along each of them
roots <- function(bx, sx, by, sy, loss) { E <- eqs(bx, sx, by, sy, loss); r <- by / bx; s <- abs(bx / sx) > median(abs(bx / sx)); g <- range(r[s]); w <- diff(g); G <- seq(g[1] - w, g[2] + w, length.out = 1500)
  zb <- function(t) { f <- vapply(G, E$p1, 0, t = t); i <- which(f[-1] * f[-length(f)] < 0); vapply(i, function(j) uniroot(E$p1, G[j + 0:1], t = t, tol = 1e-13)$root, 0) }
  T <- c(0, exp(seq(log(median(sy^2) * 1e-5), log(median(sy^2) * 300), length.out = 140))); B <- lapply(T, zb); out <- NULL
  for (b in B[[1]]) if (E$p2(b, 0) < 0) out <- rbind(out, data.frame(beta = b, tau2 = 0, loss = E$obj(b, 0)))
  for (j in seq_along(T)[-1]) for (b0 in B[[j - 1]]) { if (!length(B[[j]])) next; b1 <- B[[j]][which.min(abs(B[[j]] - b0))]; if (abs(b1 - b0) > w / 40) next; a <- E$p2(b0, T[j - 1]); c <- E$p2(b1, T[j]); if (a * c >= 0) next
    at <- function(t) { l <- min(b0, b1) - w / 200; u <- max(b0, b1) + w / 200; if (E$p1(l, t) * E$p1(u, t) > 0) return(NA); uniroot(E$p1, c(l, u), t = t, tol = 1e-13)$root }; lo <- T[j - 1]; hi <- T[j]
    for (q in 1:60) { m <- (lo + hi) / 2; bm <- at(m); if (is.na(bm)) break; if (E$p2(bm, m) * a > 0) lo <- m else hi <- m }; if (is.na(bm)) bm <- (b0 + b1) / 2; out <- rbind(out, data.frame(beta = bm, tau2 = m, loss = E$obj(bm, m))) }
  out }
for (d in names(P)) { z <- P[[d]]; I <- pair_in(z[[1]], z[[2]], z[[3]], z[[4]], nx = z[[5]], ny = z[[5]]); for (l in c("l2", "huber", "tukey")) {
  e <- tryCatch(app("raps", I, list(loss = l, raps_dispersion = "balanced")), error = function(x) { cat("STOP", conditionMessage(x), "\n"); NULL }); if (is.null(e)) { bad <- bad + 1L; next }; q <- e$estimates[1, ]
  b <- tryCatch(pp$mr_raps(z[[1]], z[[2]], z[[3]], z[[4]], TRUE, l), error = function(x) list(estimate = NA, se = NA)); warn <- character()
  m <- tryCatch(withCallingHandlers(mr.raps::mr.raps.mle(z[[1]], z[[3]], z[[2]], z[[4]], over.dispersion = TRUE, loss.function = l), warning = function(x) { warn <<- c(warn, conditionMessage(x)); invokeRestart("muffleWarning") }), error = function(x) list(beta.hat = NA, beta.se = NA, tau2.hat = NA))
  cat(sprintf("\n%s %s | app %.5f (%.5f) tau2 %s | paper script %.5f (%.5f) | mr.raps.mle %.5f (%.5f) tau2 %.4g\n", d, l, q$estimate, q$se, paste(signif(dgv(e, "raps_overdispersion"), 4)), b$estimate, b$se, m$beta.hat, m$beta.se, m$tau2.hat))
  nt <- unique(c(e$diagnostics$note[grepl("raps", e$diagnostics$name)], warn)); if (length(nt)) cat("  note:", substr(paste(nt, collapse = " | "), 1, 400), "\n")
  R <- roots(z[[1]], z[[2]], z[[3]], z[[4]], l); for (i in seq_len(NROW(R))) cat(sprintf("  solution %d: beta %.5f tau2 %.4g, sum of the loss %.4f\n", i, R$beta[i], R$tau2[i], R$loss[i]))
  n <- n + 1L; if (!any(vapply(seq_len(NROW(R)), function(i) near(q$estimate, R$beta[i], q$se), TRUE))) { bad <- bad + 1L; cat("  <<< the estimate of the app is none of the solutions\n") } else if (!near(q$estimate, b$estimate, q$se)) cat("  <<< the app and the paper script chose different solutions or differ\n") } }
cat(sprintf("%d compared, %d failed\n", n, bad)); quit(save = "no", status = if (bad || n != 15L) 1L else 0L)
