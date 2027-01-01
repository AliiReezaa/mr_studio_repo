# UNTESTED draft, never run. Instruments that are not independent: duplicates and variants in LD.
#   Rscript --vanilla run_correlated.R ENGINE_DIR WORK
# IVW, MR-Egger and the medians need independent variants. The app cannot see LD in a list that was declared independent, so here the size of
# the error is fixed: this is why the import asks the question and why the app clumps. GSMR and PPMR take the LD matrix and must stay right.
# Data, in units of the standard error, true effect 0 (false alarms at the 5% level) or 0.2; 1,000 data sets each:
#   duplicates  20 independent variants (true effect on X 10 to 30, either sign), each entered 5 times
#   blocks      20 blocks of 5 variants with correlation 0.2 (r2 0.04, below the limit of GSMR for removing a variant) and one signal a block
# Expected: IVW 0.358 false alarms with duplicates and 0.136 with blocks, calculated in another language with own formulas (200,000 data sets); a right
# method on the blocks gives 0.05. Limits: 3 binomial standard errors. MR-Egger and the weighted median with duplicates: clearly above 5%.
# Expected number of comparisons: 11
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(2L, "run_correlated.R ENGINE_DIR WORK"); E <- p8_engine(a[1], a[2]); source(file.path(here, "p8pairs.R")); N <- 1000L; U <- 0.005; lim <- function(q) 3 * sqrt(q * (1 - q) / N)
B <- matrix(.2, 5, 5); diag(B) <- 1; R <- kronecker(diag(20), B); L <- t(chol(R)); eff <- function() stats::runif(20, 10, 30) * sample(c(-1, 1), 20, TRUE)
far <- function(m) { h <- m[, 3] < .05; h[is.na(h)] <- TRUE; mean(h) }
X <- list(); own <- numeric(); for (r in seq_len(N)) { set.seed(20270101L + r); u <- eff(); x <- rep(u + stats::rnorm(20), each = 5) * U; y <- rep(stats::rnorm(20), each = 5) * U; I <- p8_pair(x, U, y, U); for (id in c("ivw_mre", "egger", "wm")) X[[id]] <- rbind(X[[id]], p8_row(id, I, seed = r)); own[r] <- max(abs(X$ivw_mre[r, 1:3] - p8_ivw(x, y, rep(U, 100)))) }
ok("duplicates: IVW equals the formula in all data sets (1e-8)", !anyNA(own) && max(own) < 1e-8, format(max(own))); near("duplicates: false alarms of IVW", far(X$ivw_mre), .358, lim(.358))
ok("duplicates: false alarms of MR-Egger are clearly above 5%", far(X$egger) > .05 + lim(.05), format(far(X$egger))); ok("duplicates: false alarms of the weighted median are clearly above 5%", far(X$wm) > .05 + lim(.05), format(far(X$wm)))
Z <- list(); for (th in c(0, .2)) { k <- as.character(th); Z[[k]] <- list(); for (r in seq_len(N)) { set.seed(20280101L + r); u <- rep(eff(), each = 5); x <- as.vector(u + L %*% stats::rnorm(100)) * U; y <- as.vector(th * u + L %*% stats::rnorm(100)) * U; I <- p8_pair(x, U, y, U, ld = R)
  for (id in if (th == 0) c("ivw_mre", "gsmr", "ppmr") else "gsmr") Z[[k]][[id]] <- rbind(Z[[k]][[id]], p8_row(id, I, seed = r)) } }
near("blocks: false alarms of IVW, which does not know the LD", far(Z[["0"]]$ivw_mre), .136, lim(.136)); ok("blocks: false alarms of GSMR with the right LD matrix are not above 5%", far(Z[["0"]]$gsmr) <= .05 + lim(.05), format(far(Z[["0"]]$gsmr)))
ok("blocks: false alarms of PPMR with the right LD matrix are not above 5%", far(Z[["0"]]$ppmr) <= .05 + lim(.05), format(far(Z[["0"]]$ppmr))); g <- Z[["0.2"]]$gsmr; h <- g[, 4] <= .2 & g[, 5] >= .2; h[is.na(h)] <- FALSE; ok("blocks: the intervals of GSMR hold the true effect in at least 95%", mean(h) >= .95 - lim(.05), format(mean(h)))
# the other allele for every second variant: the signs of both effects and of the matrix turn, the answer must not
set.seed(20280102L); u <- rep(eff(), each = 5); x <- as.vector(u + L %*% stats::rnorm(100)) * U; y <- as.vector(.2 * u + L %*% stats::rnorm(100)) * U; s <- rep(c(1, -1), 50); g1 <- p8_row("gsmr", p8_pair(x, U, y, U, ld = R)); g2 <- p8_row("gsmr", p8_pair(x * s, U, y * s, U, ld = R * outer(s, s))); g3 <- p8_row("gsmr", p8_pair(x * s, U, y * s, U, ld = R))
ok("GSMR gives a result for this data set", !anyNA(g1), paste(g1, collapse = " ")); ok("other allele for half of the variants, matrix turned too: same answer (1e-8)", max(abs(g1[1:2] - g2[1:2])) < 1e-8, paste(g2, collapse = " ")); ok("control: with a matrix that is not turned the answer changes, so the test can see a wrong sign", max(abs(g1[1:2] - g3[1:2])) > 1e-6, paste(g3, collapse = " "))
p8_end(11L)
