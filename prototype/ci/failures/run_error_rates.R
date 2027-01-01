# UNTESTED draft, never run. False alarms, coverage and bias of the methods with sample overlap, weak instruments and winner's curse.
#   Rscript --vanilla run_error_rates.R ENGINE_DIR WORK SCENARIO      SCENARIO = clean, overlap, weak, weak_overlap, curse, curse_overlap
# Data: K variants in units of the standard error. True effect on the exposure u ~ N(0, tau^2); zx = u + e1; zy = theta * u + e2; cor(e1, e2) = c is
# the overlap. Winner's curse: only variants with P < 5e-8 in the exposure GWAS are kept, and the same numbers are then analysed.
#   scenario        K    tau  c    chosen by P   mean F
#   clean           50   20   0    no            401
#   overlap         50   20   0.5  no            401
#   weak            100  3    0    no            10
#   weak_overlap    100  3    0.5  no            10
#   curse           50   3    0    yes
#   curse_overlap   50   3    0.5  yes
# Each scenario runs with theta = 0 (false alarms, 5% level) and theta = 0.2 (share of the 95% intervals that hold 0.2). 1,000 data sets for each
# method.
# Expected values, all fixed before the run:
#   IVW mean         theta * S + c * (1 - S) with S = tau^2 / (1 + tau^2); exact, also after a choice by P. So IVW is biased under weak + overlap
#                    and under winner's curse, and the app must show exactly this bias, not hide it and not correct it silently.
#   IVW and maximum likelihood (with psi = c): the rates in RATE, calculated in another language with own formulas (at least 100,000 and 40,000 data
#                    sets); limit 3 binomial standard errors, two-sided.
#   other methods    only where theory promises it, three limits, each from both sides:
#                    false alarms 0.4% to 5% + 3 binomial standard errors (7.1%); coverage 95% - 3 standard errors (92.9%) to 99.6%
#                    (for the mode 0.1% and 99.9%: calculated before, it has 1.5% and 98.8%, so 99.6% would be too near);
#                    median stated standard error against the real spread of the estimates (median absolute deviation): 0.88 to 1.30, for the medians
#                    and the mode, whose bootstrap is known to be careful, 0.88 to 1.50. So intervals that are much too wide fail as well.
#                    Calculated before in another language with own formulas: egger 1.01 to 1.04, divw 1.02 to 1.12, raps 0.99 to 1.11, wm 1.10 to 1.28, smed
#                    1.15, mode 1.23 to 1.32. For pivw, robust_ivw and grapple this was not calculated; they have the limits of the others.
# What this test cannot see: with 1,000 data sets a true false-alarm rate of 8% still passes in about 1 of 7 runs, one of 9% almost never.
# A data set without a result counts as a false alarm and as an interval that misses. Every method of the app is either judged here or stands
# in NOT_JUDGED with the reason; a method in neither list is a failure. A miss is first repeated with the package alone; no limit is widened.
# Expected number of comparisons: clean 45, overlap 29, weak 29, weak_overlap 13, curse 15, curse_overlap 9 (together 140).
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
SC <- list(clean = list(50L, 20, 0, FALSE), overlap = list(50L, 20, .5, FALSE), weak = list(100L, 3, 0, FALSE), weak_overlap = list(100L, 3, .5, FALSE), curse = list(50L, 3, 0, TRUE), curse_overlap = list(50L, 3, .5, TRUE))
EXPECTED <- c(clean = 45L, overlap = 29L, weak = 29L, weak_overlap = 13L, curse = 15L, curse_overlap = 9L)
# false alarms at theta = 0, coverage at theta = 0.2
RATE <- list(ivw_mre = list(clean = c(.0432, .9538), overlap = c(.0463, .9669), weak = c(.0447, .9096), weak_overlap = c(.3350, .8664), curse = c(.0428, .8549), curse_overlap = c(.6547, .7172)),
             maxlik = list(clean = c(.0454, .9557), overlap = c(.0435, .9564), weak = c(.0567, .9426), weak_overlap = c(.0534, .9449), curse = c(.0432, .8898), curse_overlap = c(.4684, .7701)))
# judged against 5% and 95%: first vector at theta = 0, second at theta = 0.2
JUDGED <- list(clean = list(c("egger", "wm", "smed", "raps", "divw", "pivw", "robust_ivw", "grapple", "mode"), c("egger", "wm", "smed", "raps", "divw", "pivw", "robust_ivw", "grapple", "mode")),
  overlap = list(c("wm", "raps", "divw", "pivw", "grapple"), c("wm", "raps", "divw", "pivw", "grapple")), weak = list(c("egger", "wm", "raps", "divw", "pivw", "grapple"), c("raps", "divw", "pivw", "grapple")),
  weak_overlap = list("grapple", "grapple"), curse = list(c("egger", "wm", "raps"), character()), curse_overlap = list(character(), character()))
NOT_JUDGED <- c(ppmr = "gives no interval; needs LD, see run_correlated.R", gsmr = "needs LD, see run_correlated.R", mrclust = "groups of variants, no single interval", cook = "finds influential variants, no estimate of its own", studres = "finds influential variants, no estimate of its own",
  loo = "the same IVW without one variant", steiger = "a test of the direction", sign = "a test of agreement in sign, no interval", mvgrapple = "several exposures", mvivwme = "several exposures", mvgmm = "several exposures", mvivw = "several exposures", mvegger = "several exposures",
  mvmedian = "several exposures", mvlasso = "several exposures", mvqhet = "several exposures", mvcml = "several exposures", conmix = "coverage about 89% with valid variants, the same in an own script written from the paper", rucker = "the model is chosen before the interval: about 91%",
  lasso = "the variants are chosen before the interval", bwmr = "interval from a variational approximation", grip = "another model of pleiotropy", cml = "about 30 s a data set", presso = "about 60 s a data set", clr = "about 35 s a data set", mrmix = "5 to 12 s a data set; needs many variants",
  hetpen = "only up to 16 variants", mbe = "4 to 5 s a data set, the same idea as mode", smode = "as mode, unweighted", smode_nome = "as mode, other weights", wmode_nome = "as mode, other weights", pwm = "as wm, with a penalty", radial = "the same estimate as IVW", radegger = "the same model as egger",
  egger_boot = "the same model as egger", egger_rob = "the same model as egger", egger_simex = "the same model as egger, corrected", ivw_steiger = "IVW after a filter")
a <- p8_args(3L, "run_error_rates.R ENGINE_DIR WORK SCENARIO"); sc <- a[3]; if (!(sc %in% names(SC))) p8_stop("unknown scenario ", sc); E <- p8_engine(a[1], a[2]); source(file.path(here, "p8pairs.R"))
known <- c(names(RATE), unique(unlist(JUDGED)), names(NOT_JUDGED)); ok("every method of the app is judged or named with a reason", setequal(known, names(AD)) && !anyDuplicated(known), paste(c(setdiff(names(AD), known), setdiff(known, names(AD)), known[duplicated(known)]), collapse = " "))
K <- SC[[sc]][[1]]; tau <- SC[[sc]][[2]]; cc <- SC[[sc]][[3]]; sel <- SC[[sc]][[4]]; cut <- -stats::qnorm(2.5e-8); S <- tau^2 / (1 + tau^2); UNIT <- 0.005
draw <- function(theta) { x <- y <- numeric(); while (length(x) < K) { m <- if (sel) 20L * K else K; u <- stats::rnorm(m, 0, tau); e1 <- stats::rnorm(m); e2 <- cc * e1 + sqrt(1 - cc^2) * stats::rnorm(m); zx <- u + e1; k <- if (sel) abs(zx) > cut else rep(TRUE, m); x <- c(x, zx[k]); y <- c(y, (theta * u + e2)[k]) }; list(x = x[seq_len(K)] * UNIT, y = y[seq_len(K)] * UNIT) }
WIDE <- c("wm", "smed", "mode"); par <- function(id) switch(id, maxlik = list(ml_psi = cc), grapple = list(gr_rho_xy = cc), list())
for (i in 1:2) { theta <- c(0, .2)[i]; ids <- c("ivw_mre", "maxlik", JUDGED[[sc]][[i]]); R <- lapply(stats::setNames(ids, ids), function(z) NULL); own <- matrix(NA_real_, 1000L, 3L); t0 <- Sys.time()
  for (r in 1:1000) { set.seed(20270101L + 10000L * i + r); D <- draw(theta); I <- p8_pair(D$x, UNIT, D$y, UNIT); own[r, ] <- p8_ivw(D$x, D$y, rep(UNIT, K)); for (id in ids) R[[id]] <- rbind(R[[id]], p8_row(id, I, par(id), r))
    if (r %% 100L == 0L) cat(sprintf("theta %.1f: %d data sets, %.1f minutes\n", theta, r, as.numeric(difftime(Sys.time(), t0, units = "mins")))) }
  m <- R$ivw_mre; ok(sprintf("theta %.1f: IVW of the app equals the formula in all 1,000 data sets (1e-8)", theta), nrow(m) == 1000L && !anyNA(m[, 1:3]) && max(abs(m[, 1:3] - own)) < 1e-8, format(max(abs(m[, 1:3] - own)), digits = 3))
  near(sprintf("theta %.1f: mean of IVW", theta), mean(m[, 1]), theta * S + cc * (1 - S), 3 * stats::sd(m[, 1]) / sqrt(nrow(m)))
  for (id in ids) { m <- R[[id]]; n <- nrow(m); none <- sum(!is.finite(m[, 1])); hit <- if (i == 1L) m[, 3] < .05 else m[, 4] <= theta & m[, 5] >= theta; hit[is.na(hit)] <- i == 1L; q <- mean(hit); what <- sprintf("theta %.1f, %s: %s %.3f in %d data sets (%d without a result; mean %.4f, stated SE %.4f, real SD %.4f)", theta, id, if (i == 1L) "false alarms" else "coverage", q, n, none, mean(m[, 1], na.rm = TRUE), mean(m[, 2], na.rm = TRUE), stats::sd(m[, 1], na.rm = TRUE))
    if (!is.null(RATE[[id]])) { w <- RATE[[id]][[sc]][i]; near(what, q, w, 3 * sqrt(w * (1 - w) / n)) } else { z <- 3 * sqrt(.05 * .95 / n); few <- if (id == "mode") .001 else .004; L <- if (i == 1L) c(few, .05 + z) else c(.95 - z, 1 - few); ok(sprintf("%s, limits %.3f and %.3f", what, L[1], L[2]), q >= L[1] && q <= L[2], format(q))
      v <- stats::median(m[, 2], na.rm = TRUE) / stats::mad(m[, 1], na.rm = TRUE); top <- if (id %in% WIDE) 1.5 else 1.3; ok(sprintf("theta %.1f, %s: stated standard error against the real spread %.3f, limits 0.88 and %.2f", theta, id, v, top), is.finite(v) && v >= .88 && v <= top, format(v)) } } }
p8_end(EXPECTED[[sc]])
