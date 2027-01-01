# MR-RAPS
# Paper: Zhao, Wang, Hemani, Bowden, Small (2020) Ann Stat 48:1742-1769, doi 10.1214/19-AOS1866
# Read as arXiv 1801.09652.
#
# overdispersion = FALSE, loss = "l2"    : profile score, eq 3.2, 3.5; SE eq 3.8-3.9 (Theorem 3.3)
# overdispersion = TRUE,  loss = "l2"    : adjusted profile score, eq 4.2-4.3; SE Theorem 4.2
# overdispersion = TRUE,  loss = "huber" : robust adjusted profile score, eq 5.2-5.3; SE Theorem 5.2, k = 1.345
# overdispersion = TRUE,  loss = "tukey" : same with the biweight loss, k = 4.685
# overdispersion = FALSE with a robust loss: eq 5.1; the paper states no SE for it. Here the (1,1) part of
#   Theorem 5.2 with tau2 = 0 is used (flagged in se_from_paper).
#
# Unknown gamma_j^2 and Gamma_j^2 in V1, V2 are replaced by bx^2 - sx^2 and by^2 - sy^2 - tau2 (after Theorem 4.2),
# without truncation at zero (the paper truncates nothing).
#
# Choices the paper leaves open
# - Solution: for every tau2, beta(tau2) is the finite minimiser of sum rho(t_j) (its derivative is -psi1).
#   Then psi2(beta(tau2), tau2) = 0 is solved for tau2 from 0 upwards; the first change of sign from + to - is taken
#   (the equations also vanish at infinity, which the paper calls the trivial solution). n_roots_tau2 reports how
#   many such changes were seen.
# - If psi2 < 0 already at tau2 = 0 (less dispersion than expected) tau2 = 0. SE then uses the same matrix with tau2 = 0.
# - Search range for beta: range of the ratios with |bx/sx| above the median, widened by its own width.
# - P value: normal, two-sided.

mr_raps <- function(bx, sx, by, sy, overdispersion = TRUE, loss = c("l2", "huber", "tukey"), k = NULL) {
  loss <- match.arg(loss)
  if (is.null(k)) k <- switch(loss, l2 = Inf, huber = 1.345, tukey = 4.685)
  vx <- sx^2
  vy <- sy^2

  rho <- switch(loss,
    l2 = function(r) r^2 / 2,
    huber = function(r) ifelse(abs(r) <= k, r^2 / 2, k * (abs(r) - k / 2)),
    tukey = function(r) ifelse(abs(r) <= k, 1 - (1 - (r / k)^2)^3, 1))
  rho1 <- switch(loss,
    l2 = function(r) r,
    huber = function(r) pmax(pmin(r, k), -k),
    tukey = function(r) ifelse(abs(r) <= k, 6 * r / k^2 * (1 - (r / k)^2)^2, 0))
  rho2 <- switch(loss,
    l2 = function(r) rep(1, length(r)),
    huber = function(r) as.numeric(abs(r) <= k),
    tukey = function(r) ifelse(abs(r) <= k, 6 / k^2 * (1 - (r / k)^2) * (1 - 5 * (r / k)^2), 0))

  # Gaussian expectations for symmetric integrands, split at k where the loss changes form
  ex <- function(f) {
    g <- function(r) f(r) * stats::dnorm(r)
    cut <- if (is.finite(k)) k else 5
    2 * (stats::integrate(g, 0, cut, rel.tol = 1e-10)$value +
         stats::integrate(g, cut, cut + 10, rel.tol = 1e-10, stop.on.error = FALSE)$value)
  }
  if (loss == "l2") {
    delta <- 1
    c1 <- 1
    c2 <- 1
    c3 <- 1
  } else {
    delta <- ex(function(r) r * rho1(r))
    c1 <- ex(function(r) rho1(r)^2)
    c2 <- (ex(function(r) (r * rho1(r))^2) - delta^2) / 2
    c3 <- ex(function(r) r^2 * rho2(r))
  }

  s2 <- function(b, tau2) vx * b^2 + vy + tau2
  tj <- function(b, tau2) (by - b * bx) / sqrt(s2(b, tau2))
  psi1 <- function(b, tau2) {
    v <- s2(b, tau2)
    u <- (by * vx * b + bx * (vy + tau2)) / v^1.5
    sum(rho1(tj(b, tau2)) * u)
  }
  psi2 <- function(b, tau2) {
    t <- tj(b, tau2)
    sum(vx * (t * rho1(t) - delta) / s2(b, tau2))
  }

  strong <- abs(bx / sx) >= stats::median(abs(bx / sx))
  rg <- range(by[strong] / bx[strong])
  wd <- max(diff(rg), 1e-6)
  bgrid <- seq(rg[1] - wd, rg[2] + wd, length.out = 4001)
  beta_of <- function(tau2) {
    obj <- vapply(bgrid, function(b) sum(rho(tj(b, tau2))), numeric(1))
    n <- length(obj)
    loc <- which(obj[2:(n - 1)] <= obj[1:(n - 2)] & obj[2:(n - 1)] <= obj[3:n]) + 1
    if (length(loc) == 0) return(NA_real_)
    i <- loc[which.min(obj[loc])]
    f1 <- psi1(bgrid[i - 1], tau2)
    f2 <- psi1(bgrid[i + 1], tau2)
    if (f1 * f2 < 0) {
      stats::uniroot(psi1, c(bgrid[i - 1], bgrid[i + 1]), tau2 = tau2, tol = 1e-14)$root
    } else {
      stats::optimize(function(b) sum(rho(tj(b, tau2))), c(bgrid[i - 1], bgrid[i + 1]), tol = 1e-12)$minimum
    }
  }

  tau2 <- 0
  n_roots <- 0
  beta <- beta_of(0)
  if (overdispersion) {
    h <- function(t2) psi2(beta_of(t2), t2)
    r0 <- by - beta * bx
    top <- 10 * max(r0^2) + 10 * max(vy)
    tg <- c(0, exp(seq(log(min(vy) * 1e-6), log(top), length.out = 60)))
    hv <- vapply(tg, h, numeric(1))
    ch <- which(hv[-length(hv)] > 0 & hv[-1] <= 0)
    n_roots <- length(ch)
    if (hv[1] > 0 && n_roots > 0) {
      i <- ch[1]
      tau2 <- stats::uniroot(h, c(tg[i], tg[i + 1]), tol = 1e-12 * tg[i + 1])$root
      beta <- beta_of(tau2)
    } else if (hv[1] > 0) {
      tau2 <- NA_real_
      beta <- NA_real_
    }
  }

  if (is.na(beta)) {
    return(list(estimate = NA_real_, se = NA_real_, tau2 = NA_real_, p = NA_real_, n_roots_tau2 = n_roots))
  }

  den <- s2(beta, tau2)^2
  g2 <- bx^2 - vx
  G2 <- by^2 - vy - tau2
  v1_11 <- sum((g2 * (vy + tau2) + G2 * vx + vx * (vy + tau2)) / den)
  v2_11 <- sum((g2 * (vy + tau2) + G2 * vx) / den)
  if (overdispersion) {
    v1_22 <- sum(2 * vx^2 / den)
    v2_12 <- sum(vx * beta / den)
    v2_22 <- sum(vx / den)
    V1 <- matrix(c(c1 * v1_11, 0, 0, c2 * v1_22), 2, 2)
    # V2 is upper triangular; matrix() fills by column
    V2 <- matrix(c(delta * v2_11, 0, delta * v2_12, (delta + c3) / 2 * v2_22), 2, 2)
    V <- solve(V2) %*% V1 %*% t(solve(V2))
    se <- sqrt(V[1, 1])
    se_tau2 <- sqrt(V[2, 2])
  } else {
    se <- sqrt(c1 * v1_11) / abs(delta * v2_11)
    se_tau2 <- NA_real_
  }
  z <- beta / se
  list(estimate = beta, se = se, p = 2 * stats::pnorm(-abs(z)),
       ci_lower = beta - stats::qnorm(0.975) * se, ci_upper = beta + stats::qnorm(0.975) * se,
       tau2 = tau2, se_tau2 = se_tau2, n_roots_tau2 = n_roots,
       psi1_at_solution = psi1(beta, tau2), psi2_at_solution = psi2(beta, tau2),
       delta = delta, c1 = c1, c2 = c2, c3 = c3,
       se_from_paper = overdispersion || loss == "l2")
}
