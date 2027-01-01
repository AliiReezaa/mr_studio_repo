# The estimating equations of the 2020 paper (robust profile score with overdispersion), written here without the package.
raps_rho <- function(t, L) switch(L, l2 = t^2 / 2, huber = ifelse(abs(t) <= 1.345, t^2 / 2, 1.345 * (abs(t) - 1.345 / 2)), tukey = ifelse(abs(t) <= 4.685, 1 - (1 - (t / 4.685)^2)^3, 1) * 4.685^2 / 6)
raps_psi <- function(t, L) switch(L, l2 = t, huber = pmax(-1.345, pmin(1.345, t)), tukey = ifelse(abs(t) <= 4.685, t * (1 - (t / 4.685)^2)^2, 0))
.raps_delta <- vapply(c(l2 = "l2", huber = "huber", tukey = "tukey"), function(L) stats::integrate(function(x) x * raps_psi(x, L) * stats::dnorm(x), -Inf, Inf)$value, 0)
raps_E <- function(b, tau2, x, y, sx, sy, L) { v <- tau2 + sy^2 + sx^2 * b^2; t <- (y - b * x) / sqrt(v); sum(sx^2 * (t * raps_psi(t, L) - .raps_delta[[L]]) / v) }
raps_l <- function(b, tau2, x, y, sx, sy, L) -sum(raps_rho((y - b * x) / sqrt(tau2 + sy^2 + sx^2 * b^2), L))
# the largest variance that solves the second equation at b; 0 when there is none above 0
raps_tau <- function(b, x, y, sx, sy, L) { top <- 4 * max((y - b * x)^2) + 100 * max(sy)^2; g <- c(0, exp(seq(log(1e-4 * min(sy)^2), log(top), length.out = 200L)))
  e <- vapply(g, function(a) raps_E(b, a, x, y, sx, sy, L), 0); i <- which(e > 0); if (!length(i)) return(0); i <- max(i); if (i == length(g)) return(NA_real_)
  stats::uniroot(function(a) raps_E(b, a, x, y, sx, sy, L), g[c(i, i + 1L)], tol = 1e-10 * g[i + 1L])$root }
# the effect with the largest robust likelihood at a given variance, over the whole range
raps_beta <- function(tau2, x, y, sx, sy, L) { r <- stats::quantile(y / x, c(0, 1)); w <- diff(r); g <- seq(r[1] - w, r[2] + w, length.out = 400L); g <- sort(c(g, y / x)); f <- vapply(g, function(b) raps_l(b, tau2, x, y, sx, sy, L), 0)
  i <- which.max(f); stats::optimize(function(b) raps_l(b, tau2, x, y, sx, sy, L), g[c(max(1L, i - 1L), min(length(g), i + 1L))], maximum = TRUE, tol = 1e-10)$maximum }
# is a result a solution: the variance is the largest root at its effect, and the effect is the best one at its variance
raps_ok <- function(f, x, y, sx, sy, L) { if (!isTRUE(is.finite(f$b) && is.finite(f$s) && f$s > 0 && is.finite(f$t2))) return("no result")
  a <- raps_tau(f$b, x, y, sx, sy, L); if (!isTRUE(abs(sqrt(a) - sqrt(f$t2)) <= 0.25 * sqrt(a) + 0.5 * stats::median(sy))) return("variance")
  if (abs(raps_beta(f$t2, x, y, sx, sy, L) - f$b) > 0.5 * f$s) return("effect"); "" }
# reference solution: from the median of the ratios with the Huber loss, then the chosen loss; the two equations in turn
raps_ref <- function(x, y, sx, sy, L) { b <- stats::median(y / x); for (M in unique(c("huber", L))) for (i in 1:200) { a <- raps_tau(b, x, y, sx, sy, M); if (is.na(a)) return(c(NA, NA)); n <- raps_beta(a, x, y, sx, sy, M); d <- abs(n - b); b <- n; if (d < 1e-7 * (1 + abs(b))) break }; c(b, a) }
.q2 <- function(e) { w <- character(); invisible(utils::capture.output(r <- tryCatch(withCallingHandlers(e, warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }), error = function(z) NULL)))
  if (is.null(r)) list(b = NA_real_, s = NA_real_, t2 = NA_real_, w = w) else list(b = r$beta.hat, s = r$beta.se, t2 = if (is.null(r$tau2.hat)) 0 else r$tau2.hat, w = w) }
raps_mle <- function(x, y, sx, sy, L) .q2(mr.raps::mr.raps.mle(x, y, sx, sy, over.dispersion = TRUE, loss.function = L, pruning = FALSE))
raps_new <- function(x, y, sx, sy, L) .q2(mr.raps::mr.raps(data.frame(beta.exposure = x, beta.outcome = y, se.exposure = sx, se.outcome = sy), diagnostics = FALSE, over.dispersion = TRUE, loss.function = L, shrinkage = FALSE))
# protection: the function itself when its result solves the equations, else the other function when that one does, else the function itself with a warning
raps_protect <- function(a, b, ok_a, ok_b) if (!nzchar(ok_a) || nzchar(ok_b)) a else b
