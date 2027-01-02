# UNTESTED draft, never run. Section Q: hard tests of the genome-wide methods on simulated data with a known answer.
#   Rscript --vanilla run_genomewide.R ENGINE_DIR SIM_DIR WORK METHOD [CASE]
#     SIM_DIR = OUT of sim_genomewide.py; WORK = a new folder; METHOD = ldsc, mrlap, cause, lhcmr or mrapss
#     CASE only for lhcmr: known, null_overlap, package or refusals (one start for each, because a run takes hours)
# Reference files (named by the usual variables of the app): MRGUI_LDSC_DIR (w_hm3.snplist, eur_w_ld_chr; lhcmr/ for LHC-MR), MRGUI_LD_DIR (1000 Genomes
# EUR .bed .bim .fam), MRGUI_PLINK. The script downloads nothing.
# LHC-MR: the cases known, null_overlap and package read the two files of the LHC-MR authors. These files may be used only on the computer that
# already holds them: they are never uploaded, so the script stops on a build machine (variable CI or GITHUB_ACTIONS). The case refusals
# makes its own small stand-in files and runs anywhere.
# Expected number of comparisons: ldsc 64, mrlap 27, cause 19, mrapss 14, lhcmr known 6, lhcmr null_overlap 3, lhcmr package 4, lhcmr refusals 6.
# LDSC and MRlap: the package alone runs first, on files that this script writes itself. When the package alone misses the known answer, the
# expected value is wrong and the numbers of the app say nothing yet. The LDSC answers are the ones after the chi-square cut-off of the
# package ("after_cut" in truth.json), not the heritability that went into the simulation.
# Tolerance for a known answer: 3 standard errors of the estimate (a correct method misses it in 0.3% of the draws; the seed is fixed, so a pass
# stays a pass). CAUSE: the 95% interval of gamma must hold the true value. A miss of a known answer is first repeated with the package
# alone: when it gives the same number, the reason is the method or the simulation, not the app. The tolerance is never widened to pass.
# Tolerance for "same numbers": 1e-10 (values read back from a CSV table).
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(4L, "run_genomewide.R ENGINE_DIR SIM_DIR WORK METHOD [CASE]"); M <- a[4]; CASE <- if (length(a) > 4L) a[5] else ""
if (!(M %in% c("ldsc", "mrlap", "cause", "lhcmr", "mrapss"))) p8_stop("unknown method ", M); if (M == "lhcmr" && !(CASE %in% c("known", "null_overlap", "package", "refusals"))) p8_stop("LHC-MR needs a case")
AUTHORS <- M == "lhcmr" && CASE != "refusals"; if (AUTHORS && any(nzchar(Sys.getenv(c("CI", "GITHUB_ACTIONS"))))) p8_stop("the files of the LHC-MR authors may not be used on a build machine; run this case on the computer that holds them")
a[2] <- normalizePath(a[2], winslash = "/", mustWork = TRUE); if (nzchar(Sys.getenv("MRGUI_PLINK"))) Sys.setenv(MRGUI_PLINK = normalizePath(Sys.getenv("MRGUI_PLINK"), winslash = "/"))
sim <- file.path(a[2], "genomewide"); E <- p8_engine(a[1], a[3], more = "bg_core.R"); REF <- ldsc_ref_dir(); a[3] <- normalizePath(a[3], winslash = "/"); setwd(a[3])   # MRlap writes its log files into the working folder
if (M != "cause" && !isTRUE(ldsc_ref_status(REF)$official)) p8_stop("the LD scores are not there: set MRGUI_LDSC_DIR")
if ((M %in% c("cause", "mrapss") || AUTHORS) && (is.na(plink_bin()) || !file.exists(file.path(ld_panel_dir(), "EUR.bed")))) p8_stop("PLINK or the 1000 Genomes EUR panel is not there")
if (AUTHORS) for (r in LHCMR_REF) if (!identical(unname(tools::md5sum(file.path(lhcmr_ref_dir(), r$file))), r$md5)) p8_stop(r$file, " of the LHC-MR authors is missing or not complete")
rd <- function(case, t) { x <- as.data.frame(data.table::fread(file.path(sim, case, paste0(t, ".tsv.gz")))); data.frame(snp = x$SNP, chr = as.character(x$chr), pos = x$pos, ea = x$effect_allele, oa = x$other_allele, eaf = x$eaf, beta = x$beta, se = x$se, p = x$p, n = x$N, stringsAsFactors = FALSE) }
put <- function(d, name, anc = "EUR", build = "37") { dd <- file.path(library_dir(E$root), name); dir.create(dd, recursive = TRUE); lib_table_write(d, dd, "standardised")
  atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = name, role = "either", facts = list(name = name, ancestry = anc, kind = "continuous", build = build, scope = "genomewide"), original = list(file = paste0(name, ".tsv"), sha256 = p8_sha(file.path(dd, "standardised.parquet"))),
    rows_kept = nrow(d), usable_as_exposure = FALSE, usable_as_outcome = TRUE, usable_in_runs = TRUE), auto_unbox = TRUE)) }
pair <- function(x, y, folder) list(folder = folder, ex = paste0("lib:", x), out = paste0("lib:", y), exName = x, outName = y)
h <- studio_new(paste("Genome-wide", M)); SD <- file.path(h$dir, "04_across_pairs", M)
prep <- switch(M, mrlap = mrlap_pair_prepare, cause = cause_pair_prepare, mrapss = mrapss_pair_prepare, NULL)
run <- function(p) { if (M == "ldsc") { ldsc_pair_run(h, p, root = E$root); return(utils::read.csv(file.path(SD, paste0(p$folder, "_results.csv")), stringsAsFactors = FALSE)) }
  sf <- prep(h, p, E$root); old <- setwd(h$dir); on.exit(setwd(old)); utils::capture.output(sys.source(sf, envir = new.env(parent = globalenv()))); utils::read.csv(file.path(SD, paste0(p$folder, "_results.csv")), stringsAsFactors = FALSE) }
same <- function(x, y) { n <- names(x)[vapply(x, is.numeric, TRUE)]; identical(dim(x), dim(y)) && max(abs(as.matrix(x[n]) - as.matrix(y[n])), 0, na.rm = TRUE) < 1e-10 && identical(is.na(x), is.na(y)) }
truth <- function(case) jsonlite::fromJSON(file.path(sim, case, "truth.json"))
load_case <- function(case) { put(rd(case, "X"), paste0("X_", case)); put(rd(case, "Y"), paste0("Y_", case)); pair(paste0("X_", case), paste0("Y_", case), paste0("P01_", case)) }

# LDSC by the package alone, on files written here: h2 of X and Y, rg, the two intercepts, the cross-trait intercept, each with its standard error
ALONE <- file.path(a[3], "alone"); dir.create(ALONE)
ldsc_alone <- function(case) { f <- file.path(ALONE, paste0(case, c("_X", "_Y"), ".sumstats.gz")); for (k in 1:2) { x <- rd(case, c("X", "Y")[k]); data.table::fwrite(data.frame(SNP = x$snp, A1 = x$ea, A2 = x$oa, N = x$n, Z = x$beta / x$se), f[k], sep = "\t") }
  lg <- file.path(ALONE, case); utils::capture.output(r <- GenomicSEM::ldsc(traits = f, sample.prev = c(NA, NA), population.prev = c(NA, NA), ld = ldsc_ld_folder("official"), wld = ldsc_ld_folder("official"), trait.names = c("X", "Y"), stand = TRUE, ldsc.log = lg))
  L <- readLines(paste0(lg, "_ldsc.log")); par <- function(p) as.numeric(sub(".*[(]([-0-9.e]+)[)].*", "\\1", grep(p, L, value = TRUE))); se <- sqrt(diag(r$V)); i <- par("^Intercept: "); cx <- par("^Cross trait Intercept: ")
  list(log = L, tab = data.frame(quantity = c("h2", "h2", "rg", "intercept", "intercept", "cross_trait_intercept"), estimate = c(r$S[1, 1], r$S[2, 2], r$S_Stand[2, 1], r$I[1, 1], r$I[2, 2], r$I[2, 1]), se = c(se[1], se[3], sqrt(diag(r$V_Stand))[2], i[1], i[2], cx[1]))) }
mrlap_alone <- function(case) { f <- file.path(ALONE, paste0(case, c("_X", "_Y"), ".tsv.gz")); for (k in 1:2) { x <- rd(case, c("X", "Y")[k]); data.table::fwrite(data.frame(rsid = x$snp, chr = as.integer(x$chr), pos = x$pos, a1 = x$ea, a2 = x$oa, beta = x$beta, se = x$se, N = x$n), f[k], sep = "\t") }
  invisible(loadNamespace("ieugwasr")); set.seed(20270101); invisible(utils::capture.output(q <- MRlap::MRlap(exposure = f[1], exposure_name = "exposure", outcome = f[2], outcome_name = "outcome", ld = ldsc_ld_folder("official"), hm3 = file.path(REF, "w_hm3.snplist"), MR_threshold = 5e-8, verbose = FALSE))); q$MRcorrection }

# five refusals for each method: too few variants, two ancestries, an ancestry without a reference, no rsIDs, reference files missing
refusals <- function() { go <- function(p) err_of(if (M == "ldsc") ldsc_pair_run(h, p, root = E$root) else if (M == "lhcmr") lhcmr_pair_run(h, p, root = E$root) else prep(h, p, E$root)); x <- rd("known", "X"); y <- rd("known", "Y"); s <- seq_len(nrow(x)) <= 150000
  put(x[s, ], "X_few"); put(y[s, ], "Y_few"); put(x, "X_eur"); put(y, "Y_eur"); put(y, "Y_eas", anc = "EAS"); put(y, "Y_mixed", anc = "Mixed"); nr <- y; nr$snp <- NULL; put(nr, "Y_norsid")
  m <- go(pair("X_few", "Y_few", "R1")); ok("150,000 variants are refused", grepl("needs genome-wide summary statistics", m), m)
  m <- go(pair("X_eur", "Y_eas", "R2")); ok("two ancestries are refused", grepl("different ancestries \\(EUR and EAS\\)", m), m)
  m <- go(pair("X_eur", "Y_mixed", "R3")); ok("a mixed ancestry is refused until the user accepts a panel (LHC-MR: always)", grepl(if (M == "lhcmr") "needs two GWAS of European ancestry" else "there is no LD reference for", m), m)
  m <- go(pair("X_eur", "Y_norsid", "R4")); ok("a dataset without rsIDs is refused", grepl("needs rsIDs", m), m)
  v <- if (M == "cause") "MRGUI_LD_DIR" else "MRGUI_LDSC_DIR"; old <- Sys.getenv(v); e <- file.path(a[3], "empty"); dir.create(e); do.call(Sys.setenv, stats::setNames(list(e), v)); m <- go(pair("X_eur", "Y_eur", "R5")); do.call(Sys.setenv, stats::setNames(list(old), v))
  ok("missing reference files are named", grepl("have not been computed yet|not installed|install that panel first|install them first", m), m) }

# positions of another build (all shifted by 1 million): CAUSE and MR-APSS match by rsID, so the prepared table must be the same
build_same <- function() { x <- rd("known", "X"); x$pos <- x$pos + 1000000; put(x, "X_build38", build = "38"); prep(h, pair("X_build38", "Y_known", "P02_build38"), E$root)
  g <- function(n) as.data.frame(data.table::fread(file.path(h$dir, "02_datasets", M, paste0(.ldsc_slug(n), ".tsv.gz")))); u <- g("X_known"); v <- g("X_build38")
  ok("positions of another build do not change the prepared table", nrow(u) > 200000L && identical(u, v), paste(names(u), collapse = " ")) }

# CAUSE and MR-APSS: the steps of the package, called here on tables made straight from the simulated files, with the seed of the app's script.
# Limit 1e-8, relative to the larger of the two numbers
by_package <- function(app) { x <- rd("known", "X"); y <- rd("known", "Y"); z <- grep("^seed <- [0-9]+L", readLines(file.path(SD, "P01_known.R")), value = TRUE); if (length(z) != 1L) p8_stop("the script of the app has no seed where this test looks for it")
  seed <- as.integer(sub("^seed <- ([0-9]+)L.*$", "\\1", z)); bed <- file.path(ld_panel_dir(), "EUR"); invisible(loadNamespace("ieugwasr"))
  own <- if (M == "cause") { suppressPackageStartupMessages(library(cause)); RcppParallel::setThreadOptions(numThreads = CAUSE_THREADS); f <- function(d) d[c("snp", "beta", "se", "ea", "oa")]
    m <- cause::gwas_merge(f(x), f(y), snp_name_cols = c("snp", "snp"), beta_hat_cols = c("beta", "beta"), se_cols = c("se", "se"), A1_cols = c("ea", "ea"), A2_cols = c("oa", "oa"))
    set.seed(seed); v <- sample(m$snp, size = min(1e6, nrow(m)), replace = FALSE); q <- cause::est_cause_params(m, v); top <- suppressWarnings(ieugwasr::ld_clump(dat = data.frame(rsid = m$snp, pval = m$p1), clump_r2 = 0.01, clump_p = 1e-3, plink_bin = plink_bin(), bfile = bed))$rsid
    set.seed(seed); u <- cause::cause(X = m, variants = top, param_ests = q); g <- summary(u, ci_size = 0.95); c(gamma = g$quants[[2]][1, "gamma"], gamma_lower = g$quants[[2]][2, "gamma"], gamma_upper = g$quants[[2]][3, "gamma"], p = g$p, instruments = length(top), rho = q$rho)
  } else { suppressPackageStartupMessages(library(MRAPSS)); f <- function(d) data.frame(SNP = d$snp, A1 = d$ea, A2 = d$oa, b = d$beta, se = d$se, n = d$n, freq = d$eaf); set.seed(seed)
    utils::capture.output({ q <- MRAPSS::est_paras(dat1 = MRAPSS::format_data(f(x)), dat2 = MRAPSS::format_data(f(y)), trait1.name = "exposure", trait2.name = "outcome", ldscore.dir = paste0(file.path(REF, "eur_w_ld_chr"), "/"))
      iv <- MRAPSS::clump(q$dat, IV.Threshold = 5e-5, SNP_col = "SNP", pval_col = "pval.exp", clump_kb = 1000, clump_r2 = 0.001, bfile = bed, plink_bin = plink_bin()); u <- MRAPSS::MRAPSS(iv, exposure = "exposure", outcome = "outcome", C = q$C, Omega = q$Omega, Cor.SelectionBias = TRUE) })
    c(estimate = u$beta, se = u$beta.se, p = as.numeric(u$pvalue), instruments = nrow(iv), pi0 = u$pi0, c12 = q$C[1, 2]) }
  names(own) <- sub("^(gamma|gamma_lower|gamma_upper|p|instruments|rho|estimate|se|pi0|c12)[.].*$", "\\1", names(own)); got <- as.numeric(unlist(app[1, names(own)])); own <- as.numeric(own); ok("known: the app gives the numbers of the package alone (1e-8)", length(own) == 6L && all(is.finite(c(got, own))) && all(abs(got - own) <= 1e-8 * pmax(abs(got), abs(own))), paste(format(got, digits = 8), format(own, digits = 8), collapse = "; ")) }

# a background run is stopped in the middle (only the process that this test started), then started again
stopped <- function(p, full) { st <- switch(M, mrlap = mrlap_pair_start, cause = cause_pair_start, mrapss = mrapss_pair_start); rdj <- switch(M, mrlap = mrlap_job_read, cause = cause_job_read, mrapss = mrapss_job_read)
  rf <- file.path(SD, paste0(p$folder, "_results.csv")); unlink(rf); st(h, p, E$root); pid <- NULL; for (i in 1:600) { pid <- rdj(h, p)$pid; if (!is.null(pid)) break; Sys.sleep(0.1) }
  if (is.null(pid)) { for (w in c("state", "no result", "same numbers")) ok(paste("stopped run:", w), FALSE, "the run never started"); return(invisible()) }
  for (w in c(20, 8, 3, 1)) { Sys.sleep(w); if (identical(rdj(h, p)$state, "running")) break   # a run that ended before the kill says nothing: started again, with a shorter wait
    cat("the run ended within", w, "s, started again\n"); unlink(rf); st(h, p, E$root); pid <- NULL; for (i in 1:600) { pid <- rdj(h, p)$pid; if (!is.null(pid)) break; Sys.sleep(0.1) } }
  if (is.null(pid) || !identical(rdj(h, p)$state, "running")) { for (w in c("state", "no result", "same numbers")) ok(paste("stopped run:", w), FALSE, "the run was never caught while it ran"); return(invisible()) }
  tools::pskill(as.integer(pid), tools::SIGKILL); Sys.sleep(3); j <- rdj(h, p); ok("stopped run: the state says stopped", identical(j$state, "stopped"), paste(j$state, j$msg)); ok("stopped run: no result table", !file.exists(rf))
  st(h, p, E$root); for (i in 1:1440) { j <- rdj(h, p); if (!identical(j$state, "running")) break; Sys.sleep(5) }; ok("stopped run: the second run gives the numbers of the whole run", identical(j$state, "done") && file.exists(rf) && same(full, utils::read.csv(rf, stringsAsFactors = FALSE)), j$msg) }

if (M == "ldsc") { R <- list(); P <- list(); WHAT <- c("h2 of X", "h2 of Y", "genetic correlation", "intercept of X", "intercept of Y", "cross-trait intercept")   # 4 x 7 + 5 + 4 x 7 + 3 = 64
  CASES <- c("known", "overlap", "null_overlap", "null_pleio"); WANT <- function(case) { t <- truth(case)$after_cut; c(t$h2_x, t$h2_y, t$rg, t$intercept_x, t$intercept_y, t$cross_trait_intercept) }
  for (case in CASES) { z <- P[[case]] <- ldsc_alone(case); t <- truth(case)$after_cut; cut <- as.numeric(sub(".*Chi\\^2 > ([0-9.]+);.*", "\\1", grep("SNPs with Chi\\^2 > ", z$log, value = TRUE)))
    ok(paste(case, "package alone: the cut-off is the one of the expected values"), identical(cut, as.numeric(c(t$cut_x, t$cut_y))), paste(cut, collapse = " "))
    for (i in 1:6) near(paste(case, "package alone:", WHAT[i]), z$tab$estimate[i], WANT(case)[i], 3 * z$tab$se[i]) }
  if (p8$k > 0L) cat("NOTE: the package alone missed a known answer. Correct the expected value first; the app is not judged by it.\n")
  refusals()
  for (case in CASES) { r <- R[[case]] <- run(load_case(case)); u <- r[r$quantity != "genetic_covariance", c("quantity", "estimate", "se")]; rownames(u) <- NULL
    ok(paste(case, "the app gives the numbers of the package alone"), same(u, P[[case]]$tab) && identical(u$quantity, P[[case]]$tab$quantity), paste(format(u$estimate, digits = 8), collapse = " "))
    for (i in 1:6) near(paste(case, "app:", WHAT[i]), u$estimate[i], WANT(case)[i], 3 * u$se[i]) }
  ok("a second run gives the same numbers", same(R$known, run(pair("X_known", "Y_known", "P01_known"))))
  x <- rd("known", "X"); s <- seq_len(nrow(x)) %% 2L == 0L; t <- x$ea[s]; x$ea[s] <- x$oa[s]; x$oa[s] <- t; x$beta[s] <- -x$beta[s]; x$eaf[s] <- 1 - x$eaf[s]; put(x, "X_swapped"); r <- run(pair("X_swapped", "Y_known", "P02_swapped"))
  ok("alleles exchanged in half of the rows: same numbers", same(R$known[c("estimate", "se")], r[c("estimate", "se")]))
  x <- rd("known", "X"); x$pos <- x$pos + 1000000; put(x, "X_build38", build = "38"); r <- run(pair("X_build38", "Y_known", "P03_build38")); ok("positions of another build: same numbers, because LDSC matches by rsID", same(R$known[c("estimate", "se")], r[c("estimate", "se")])); p8_end(64L) }

if (M == "mrlap") { R <- list(); CASES <- c("mrlap_known", "mrlap_overlap", "mrlap_null_overlap")      # 3 x 2 + 5 + 3 x 4 + 1 + 3 = 27
  for (case in CASES) { q <- mrlap_alone(case); t <- truth(case); near(paste(case, "package alone: effect before the correction"), q$observed_effect, t$observed_effect, 3 * q$observed_effect_se); near(paste(case, "package alone: corrected effect"), q$corrected_effect, t$alpha, 3 * q$corrected_effect_se) }
  if (p8$k > 0L) cat("NOTE: the package alone missed a known answer. Correct the expected value first; the app is not judged by it.\n")
  refusals()
  for (case in CASES) { p <- load_case(case); r <- R[[case]] <- run(p); t <- truth(case); k <- r[r$quantity == "corrected_effect", ]; b <- r[r$quantity == "observed_effect", ]
    near(paste(case, "app: effect before the correction"), b$estimate, t$observed_effect, 3 * b$se)
    near(paste(case, "app: corrected effect"), k$estimate, t$alpha, 3 * k$se); near(paste(case, "app: cross-trait intercept"), k$int_crosstrait, t$cross_trait_intercept, 3 * k$int_crosstrait_se)
    L <- readLines(file.path(SD, paste0(p$folder, ".R"))); sd <- as.integer(sub("^seed <- ([0-9]+)L.*", "\\1", grep("^seed <- ", L, value = TRUE)[1])); f <- file.path(h$dir, "02_datasets", "mrlap", paste0(.ldsc_slug(c(p$exName)), ".tsv.gz")); g <- file.path(h$dir, "02_datasets", "mrlap", paste0(.ldsc_slug(p$outName), ".tsv.gz"))
    invisible(loadNamespace("ieugwasr")); set.seed(sd); invisible(utils::capture.output(q <- MRlap::MRlap(exposure = f, exposure_name = "exposure", outcome = g, outcome_name = "outcome", ld = ldsc_ld_folder("official"), hm3 = file.path(REF, "w_hm3.snplist"), MR_threshold = 5e-8, verbose = FALSE)))
    ok(paste(case, "the app gives the numbers of the package"), max(abs(c(r$estimate[1:2] - c(q$MRcorrection$observed_effect, q$MRcorrection$corrected_effect), r$se[1:2] - c(q$MRcorrection$observed_effect_se, q$MRcorrection$corrected_effect_se)))) < 1e-10) }
  x <- rd("mrlap_known", "X"); x$pos <- x$pos + 1000000; put(x, "X_build38", build = "38"); m <- err_of(r <- run(pair("X_build38", "Y_mrlap_known", "P02_build38"))); k0 <- R$mrlap_known[2, ]   # positions must come from the panel by rsID
  ok("positions of another build: refused, or within 1 standard error of the right build", if (nzchar(m)) grepl("needs GRCh37 positions", m) else abs(r$estimate[2] - k0$estimate) < k0$se, m)
  stopped(pair("X_mrlap_known", "Y_mrlap_known", "P01_mrlap_known"), R$mrlap_known); p8_end(27L) }

if (M == "cause") { refusals(); R <- list()                                                   # 5 + 2 + 3 + 2 + 1 + 1 + 1 + 3 + 1 = 19
  for (case in c("known", "overlap", "null_overlap", "null_pleio")) { r <- R[[case]] <- run(load_case(case)); t <- truth(case); inside <- r$gamma_lower <= t$alpha && r$gamma_upper >= t$alpha; see <- sprintf("gamma %.3f (%.3f to %.3f), P %.3g, rho %.3f", r$gamma, r$gamma_lower, r$gamma_upper, r$p, r$rho)
    if (case != "null_pleio") ok(paste(case, "interval of gamma holds the true effect"), inside, see)
    ok(paste(case, if (t$alpha != 0) "the causal model fits better" else "the causal model is not preferred"), if (t$alpha != 0) r$p < 0.05 else r$p >= 0.05, see)
    if (case == "overlap") near("overlap rho", r$rho, t$cross_trait_intercept, 0.05) }        # 0.05: a wide first limit, the package gives no standard error for rho
  ok("a second run gives the same numbers", same(R$known, run(pair("X_known", "Y_known", "P01_known")))); build_same(); stopped(pair("X_known", "Y_known", "P01_known"), R$known); by_package(R$known); p8_end(19L) }

if (M == "mrapss") { refusals(); R <- list()                                                  # 5 + 3 + 1 + 1 + 3 + 1 = 14
  for (case in c("known", "overlap", "null_overlap")) { r <- R[[case]] <- run(load_case(case)); near(paste(case, "effect"), r$estimate, truth(case)$alpha, 3 * r$se) }
  ok("a second run gives the same numbers", same(R$known, run(pair("X_known", "Y_known", "P01_known")))); build_same(); stopped(pair("X_known", "Y_known", "P01_known"), R$known); by_package(R$known); p8_end(14L) }

if (M == "lhcmr") { if (CASE == "refusals") { x <- rd("known", "X"); q <- data.frame(CHR = as.integer(x$chr), POS = x$pos, RSID = x$snp); d <- file.path(a[3], "ldsc_standin"); dir.create(file.path(d, "lhcmr"), recursive = TRUE)   # 5 + 1 = 6
    invisible(file.copy(file.path(REF, c("w_hm3.snplist", "eur_w_ld_chr")), d, recursive = TRUE)); data.table::fwrite(data.frame(chr = q$CHR, pos = q$POS, rs = q$RSID), file.path(d, "lhcmr", LHCMR_REF$ld$file)); writeLines("invented stand-in, never read by a refusal", file.path(d, "lhcmr", LHCMR_REF$rho$file))
    for (w in c("ld", "rho")) { q0 <- file.path(d, "lhcmr", LHCMR_REF[[w]]$file); LHCMR_REF[[w]]$bytes <- file.size(q0); LHCMR_REF[[w]]$md5 <- unname(tools::md5sum(q0)) }   # build-122 asks for the size and the MD5: here those of the stand-in
    Sys.setenv(MRGUI_LDSC_DIR = d); if (!isTRUE(ldsc_ref_status()$official)) p8_stop("the LD scores could not be copied"); refusals()
    y <- x; y$pos <- y$pos + 1000000; ok("positions of another build do not change the prepared table", isTRUE(all.equal(lhcmr_prepare(x, q), lhcmr_prepare(y, q), check.attributes = FALSE, tolerance = 0))); p8_end(6L) }
  if (CASE == "package") { p <- load_case("known"); r <- lhcmr_pair_run(h, p, root = E$root, cores = 1L, sp_pair = 10L, nblock = 20L)   # a short run: 10 starting points, 20 blocks; 4 comparisons
    L <- readLines(file.path(SD, paste0(p$folder, ".R"))); i <- grep("^# Adaptive, resumable runner", L); j <- grep("^lhcmr_adaptive\\(sp, ", L); if (length(i) != 1L || length(j) != 1L || j <= i) p8_stop("the script of the app no longer has the runner where this test looks for it")
    L <- c(L[seq_len(i - 1L)], "lhcMR::lhc_mr(sp, c(\"X\", \"Y\"), paral_method = \"lapply\", nCores = 1, nBlock = N_BLOCK)", L[(j + 1L):length(L)]); k <- grep("^PAIR <- ", L); L[k] <- "PAIR <- \"P01_package\""; sf <- file.path(SD, "P01_package.R"); writeLines(L, sf)
    old <- setwd(h$dir); utils::capture.output(sys.source(sf, envir = new.env(parent = globalenv()))); setwd(old); u <- utils::read.csv(file.path(SD, "P01_package_results.csv"), stringsAsFactors = FALSE)
    ok("app and package give a full table", nrow(u) > 5L && all(c("axy", "ayx", "iXY") %in% u$parameter) && all(is.finite(u$estimate)), paste(u$parameter, collapse = " ")); ok("the same parameters in the same order", identical(r$parameter, u$parameter))
    ok("the same estimates (1e-10)", max(abs(r$estimate - u$estimate)) < 1e-10, paste(format(u$estimate - r$estimate, digits = 3), collapse = " ")); ok("the same standard errors (1e-10)", max(abs(r$se - u$se)) < 1e-10, paste(format(u$se - r$se, digits = 3), collapse = " ")); p8_end(4L) }
  p <- load_case(CASE); od <- file.path(SD, p$folder); units <- function() sort(list.files(od, pattern = "^stage[0-9]+_[0-9]+[.]rds$", recursive = TRUE, full.names = TRUE)); wait <- function(go) repeat { j <- lhcmr_job_read(h, p); if (go(j)) return(j); Sys.sleep(20) }
  over <- function(j) !(j$state %in% c("running", "paused")); invisible(lhcmr_pair_start(h, p, E$root))
  if (CASE == "known") { j <- wait(function(j) over(j) || length(units()) >= 5L); if (!over(j) && !is.null(j$pid)) tools::pskill(as.integer(j$pid), tools::SIGKILL); Sys.sleep(5); j <- lhcmr_job_read(h, p); u <- units(); s <- p8_sha(u)   # 3 more
    ok("stopped run: the state says stopped and the fits can be continued", identical(j$state, "stopped") && grepl("continue from the fits already saved", j$msg), paste(j$state, j$msg)); ok("stopped run: no result table", length(u) >= 5L && !file.exists(file.path(SD, paste0(p$folder, "_results.csv"))))
    invisible(lhcmr_pair_start(h, p, E$root)); j <- wait(over); ok("second run: ends, and the saved fits were not calculated again", identical(j$state, "done") && identical(s, p8_sha(u)), j$msg) } else j <- wait(over)
  r <- if (identical(j$state, "done")) lhcmr_pair_read(h, p) else NULL; t <- truth(CASE); g <- function(k) if (is.null(r)) list(estimate = NA_real_, se = NA_real_) else r[r$parameter == k, ][1, ]   # 3
  near("effect of X on Y", g("axy")$estimate, t$alpha, 3 * g("axy")$se); near("effect of Y on X", g("ayx")$estimate, 0, 3 * g("ayx")$se); near("cross-trait intercept", g("iXY")$estimate, t$cross_trait_intercept, 3 * g("iXY")$se)
  p8_end(if (CASE == "known") 6L else 3L) }
