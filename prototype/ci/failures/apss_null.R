# apss_null.R ENGINE SIM WORK SEED : why MR-APSS gave -0.0121 (limit 0.0085) on data without an effect, with sample overlap (seed 20270101).
# Written before any result. For two cases without an effect (null_clean: no overlap; null_overlap: overlap, noise correlation 0.408):
#   app      = MR Studio; alone = the package by itself, same steps and seed; true_c = alone with the true noise correlation (diagonal 1);
#   no_sel   = alone without the correction for selection; ivw = plain IVW of the same instruments.
# Judged later over all seeds: (1) app = alone to 1e-8 in every data set, otherwise the app is wrong;
# (2) the 11 new seeds without 20270101: mean / its standard error beyond 3 = the method is biased on these data; false positives are counted for each arm.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(4L, "apss_null.R ENGINE SIM WORK SEED"); SD0 <- a[4]; M <- "mrapss"; L <- readLines(file.path(here, "run_genomewide.R"))
a[2] <- normalizePath(a[2], winslash = "/", mustWork = TRUE); sim <- file.path(a[2], "genomewide"); E <- p8_engine(a[1], a[3], more = "bg_core.R"); REF <- ldsc_ref_dir(); a[3] <- normalizePath(a[3], winslash = "/"); setwd(a[3])
if (!isTRUE(ldsc_ref_status(REF)$official)) p8_stop("the LD scores are not there")
i <- grep("^rd <- ", L); j <- grep("^load_case <- ", L); stopifnot(length(i) == 1L, length(j) == 1L, j > i); eval(parse(text = L[i:j]))
suppressPackageStartupMessages(library(MRAPSS)); invisible(loadNamespace("ieugwasr")); bed <- file.path(ld_panel_dir(), "EUR"); res <- list()
add <- function(case, arm, b, se, p, n, c12) res[[length(res) + 1L]] <<- data.frame(seed = SD0, case = case, arm = arm, estimate = b, se = se, p = p, instruments = n, c12 = c12)
for (case in c("null_clean", "null_overlap")) { r <- run(load_case(case)); add(case, "app", r$estimate, r$se, r$p, r$instruments, r$c12)
  z <- grep("^seed <- [0-9]+L", readLines(file.path(SD, paste0("P01_", case, ".R"))), value = TRUE); stopifnot(length(z) == 1L); seed <- as.integer(sub("^seed <- ([0-9]+)L.*$", "\\1", z))
  f <- function(d) data.frame(SNP = d$snp, A1 = d$ea, A2 = d$oa, b = d$beta, se = d$se, n = d$n, freq = d$eaf); set.seed(seed)
  utils::capture.output({ q <- MRAPSS::est_paras(dat1 = MRAPSS::format_data(f(rd(case, "X"))), dat2 = MRAPSS::format_data(f(rd(case, "Y"))), trait1.name = "exposure", trait2.name = "outcome", ldscore.dir = paste0(file.path(REF, "eur_w_ld_chr"), "/"))
    iv <- MRAPSS::clump(q$dat, IV.Threshold = 5e-5, SNP_col = "SNP", pval_col = "pval.exp", clump_kb = 1000, clump_r2 = 0.001, bfile = bed, plink_bin = plink_bin()) })
  one <- function(arm, C, sel) { set.seed(seed); u <- tryCatch({ utils::capture.output(u <- MRAPSS::MRAPSS(iv, exposure = "exposure", outcome = "outcome", C = C, Omega = q$Omega, Cor.SelectionBias = sel)); u }, error = function(e) { cat("STOPPED", case, arm, conditionMessage(e), "\n"); NULL })
    if (is.null(u)) add(case, arm, NA, NA, NA, nrow(iv), C[1, 2]) else add(case, arm, u$beta, u$beta.se, as.numeric(u$pvalue), nrow(iv), C[1, 2]) }
  t12 <- truth(case)$cross_trait_intercept; one("alone", q$C, TRUE); one("true_c", matrix(c(1, t12, t12, 1), 2), TRUE); one("no_sel", q$C, FALSE)
  w <- 1 / iv$se.out^2; b <- sum(w * iv$b.exp * iv$b.out) / sum(w * iv$b.exp^2); s <- sqrt(1 / sum(w * iv$b.exp^2)); add(case, "ivw", b, s, 2 * pnorm(-abs(b / s)), nrow(iv), NA)
  cat("Omega", case, format(as.numeric(q$Omega), digits = 5), "C", format(as.numeric(q$C), digits = 5), "\n") }
R <- do.call(rbind, res); utils::write.csv(R, file.path(Sys.getenv("RUNNER_TEMP"), "out", paste0("apss_", SD0, ".csv")), row.names = FALSE); print(R, digits = 6)
for (case in unique(R$case)) { g <- R[R$case == case, ]; x <- g[g$arm == "app", ]; y <- g[g$arm == "alone", ]; ok(paste(case, "seed", SD0, "app = package alone (1e-8)"), isTRUE(abs(x$estimate - y$estimate) <= 1e-8 * max(abs(x$estimate), abs(y$estimate)) && abs(x$se - y$se) <= 1e-8 * y$se)) }
p8_end(2L)
