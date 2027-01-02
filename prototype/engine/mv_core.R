# Round 50: data for multivariable MR (contracts input kind multi_iv). One table with a beta_x_<k> / se_x_<k> / n_x_<k> column set per
# exposure, plus the outcome. Instruments are the union of every exposure's own instruments, clumped jointly, and every exposure's effect
# is looked up at every one of them, aligned to the same effect allele (TwoSampleMR::harmonise_data, as for outcomes). Losses are counted.

#' The simulated traits: K exposures, 30 instruments each. Every variant also affects the other exposures (correlated exposures), and the
#' outcome depends on the exposures through their direct effects (DEMO_EFFECT), so MVMR can recover them where univariable MR cannot.
demo_mv_input <- function(exp_ids, out_id) {
  ei <- match(exp_ids, DEMO_EXPOSURES$id); oi <- match(out_id, DEMO_OUTCOMES$id)
  if (anyNA(ei) || is.na(oi)) stop("Unknown demo trait.")
  K <- length(ei); m <- 30L; n <- K * m
  set.seed(.seed_of(paste(c("mv", exp_ids), collapse = "|")))
  own <- runif(n, 0.03, 0.10) * sample(c(-1, 1), n, replace = TRUE); grp <- rep(seq_len(K), each = m)
  bx <- sapply(seq_len(K), function(k) ifelse(grp == k, own, 0.35 * own + rnorm(n, 0, 0.01)))
  sx <- matrix(runif(n * K, 0.004, 0.009), n, K)
  set.seed(.seed_of(paste(c("mv", exp_ids, out_id), collapse = "|")))
  sy <- runif(n, 0.008, 0.02); by <- as.vector(bx %*% DEMO_EFFECT[ei, oi]) + rnorm(n, 0, 0.002) + rnorm(n, 0, sy)
  d <- data.frame(variant_id = sprintf("demo:%d:G:A", 200000L + seq_len(n)), ea = "G", oa = "A", stringsAsFactors = FALSE)
  for (k in seq_len(K)) { d[[sprintf("beta_x_%d", k)]] <- round(bx[, k], 6); d[[sprintf("se_x_%d", k)]] <- round(sx[, k], 6); d[[sprintf("n_x_%d", k)]] <- DEMO_EXPOSURES$n[ei[k]] }
  d$beta_y <- round(by, 6); d$se_y <- round(sy, 6); d$n_y <- DEMO_OUTCOMES$n[oi]; d$mr_keep <- TRUE
  list(exposure_label = paste(DEMO_EXPOSURES$name[ei], collapse = " + "), outcome_label = DEMO_OUTCOMES$name[oi], simulated = TRUE, anc_x = "EUR", anc_y = "EUR",
       exposure_labels = DEMO_EXPOSURES$name[ei], ledger = list(mv = list(exposures = DEMO_EXPOSURES$name[ei], own = rep(m, K), union = n, clumped = n, final = n)),
       input = list(kind = "multi_iv", data = d, exposure_id = paste(paste0("demo:", exp_ids), collapse = "|"), outcome_id = paste0("demo:", out_id), outcome_scale = "beta", exposure_scale = "beta"))
}

.lib_fmt <- function(D, type) {
  D2 <- data.frame(SNP = D$key, beta = D$beta, se = D$se, effect_allele = D$ea, other_allele = D$oa, stringsAsFactors = FALSE)
  if ("eaf" %in% names(D) && any(is.finite(D$eaf))) D2$eaf <- D$eaf
  if ("p" %in% names(D)) D2$pval <- D$p
  if ("n" %in% names(D)) D2$samplesize <- D$n
  .no_eaf_warning(TwoSampleMR::format_data(D2, type = type, snp_col = "SNP", beta_col = "beta", se_col = "se", effect_allele_col = "effect_allele", other_allele_col = "other_allele",
    eaf_col = "eaf", pval_col = "pval", samplesize_col = "samplesize"))
}

#' Imported or downloaded datasets. Every exposure must hold full summary statistics (it is looked up at the other exposures' instruments),
#' like an outcome. The union is clumped on this computer (PLINK + 1000 Genomes) by the smallest P over the exposures,
#' with the r2 and window chosen at Check (Round 121, I-428; 0.001 and 10,000 kb by default).
library_mv_input <- function(exp_ids, out_id, pthr = 5e-8, root = studies_root(), clump = function(snp, p, pop) ld_clump_here(snp, p, r2, kb, pop), r2 = check_opt("mv_r2"), kb = check_opt("mv_kb"), main = mv_main_k(exp_ids)) {
  ds <- lapply(exp_ids, function(e) library_dataset(sub("^lib:", "", e), root)); K <- length(exp_ids)
  for (k in seq_len(K)) if (!isTRUE(ds[[k]]$recipe$usable_as_outcome) || !is.null(ds[[k]]$recipe$source$for_exposure))   # checked first: it decides whether MVMR is possible at all
    stop("\"", ds[[k]]$recipe$trait, "\" holds only its own instruments, so its effects at the other exposures' instruments cannot be looked up. For MVMR every exposure must be imported or downloaded with full summary statistics (as an outcome).")
  ps <- lapply(exp_ids, function(e) library_pair_input(e, out_id, pthr, root))   # each exposure's own instruments, harmonised with the outcome
  labs <- vapply(ps, `[[`, "", "exposure_label")
  own <- lapply(ps, function(p) { d <- p$input$data; d[d$mr_keep, , drop = FALSE] })
  U <- do.call(rbind, lapply(if (main) main else seq_len(K), function(k) data.frame(key = own[[k]]$variant_id, ea = own[[k]]$ea, oa = own[[k]]$oa, eaf = own[[k]]$eaf_x, p = own[[k]]$p_x,
         beta_y = own[[k]]$beta_y, se_y = own[[k]]$se_y, n_y = own[[k]]$n_y %||% NA_real_, from = k, stringsAsFactors = FALSE)))
  U <- U[order(U$p), , drop = FALSE]; U <- U[!duplicated(U$key), , drop = FALSE]; led <- list(exposures = labs, own = vapply(own, nrow, 1L), union = nrow(U), clump_r2 = r2, clump_kb = kb, maf_min = ps[[1]]$ledger$maf$min)
  if (main) { led$clump_r2 <- led$clump_kb <- NULL; led$main <- labs[main]; led$main_id <- as.character(unlist(exp_ids))[main] }   # Round 122 (I-439)
  if (!main) {   # one exposure's instruments are already independent: they were clumped on their own
  if (!all(grepl("^rs[0-9]+$", U$key))) stop("The joint instruments must be clumped together, which needs rsIDs; at least one dataset identifies variants by position only.")
  pop <- ld_pop_for(ds[[1]]$recipe$facts$ancestry)
  if (is.na(pop)) stop("The joint instruments are clumped with a 1000 Genomes panel, which needs a European, East Asian, African, Admixed American or South Asian ancestry for the first exposure.")
  cl <- tryCatch(clump(U$key, U$p, pop), error = function(e) stop("The joint instruments of the exposures must be clumped together, and that needs the 1000 Genomes reference panel on this computer (Settings). ", conditionMessage(e), call. = FALSE))
  U <- U[U$key %in% cl$variant_id[cl$status == "index"], , drop = FALSE]; led$clumped <- nrow(U)
  }
  d <- data.frame(variant_id = U$key, ea = U$ea, oa = U$oa, stringsAsFactors = FALSE); found <- integer(K)
  ref <- .lib_fmt(data.frame(key = U$key, beta = 1, se = 1, ea = U$ea, oa = U$oa, eaf = U$eaf), "exposure")
  # Palindromic variants are kept (action 1) only when every exposure was declared to be on the forward strand, as library_pair_input
  # does for a pair (Round 26); otherwise they are aligned by allele frequency or dropped (action 2). Found in the Rees 2017 validation.
  fwd <- all(vapply(ds, function(x) identical(x$recipe$facts$strand, "forward"), TRUE)); led$palindromic_kept <- fwd
  for (k in seq_len(K)) {
    X <- ds[[k]]$data; X$key <- .vkey(X)$key; X <- match_repeated(X[X$key %in% U$key, , drop = FALSE], U, ds[[k]]$dir)$d   # Round 128 (A-011)
    H <- if (nrow(X)) suppressWarnings(suppressMessages(TwoSampleMR::harmonise_data(ref, .lib_fmt(X, "outcome"), action = if (fwd) 1 else 2))) else NULL
    H <- if (is.null(H)) data.frame(SNP = character(), beta.outcome = numeric(), se.outcome = numeric(), mr_keep = logical()) else H[H$mr_keep, , drop = FALSE]
    m <- match(d$variant_id, H$SNP); found[k] <- sum(!is.na(m))
    d[[sprintf("beta_x_%d", k)]] <- H$beta.outcome[m]; d[[sprintf("se_x_%d", k)]] <- H$se.outcome[m]
    nn <- if ("samplesize.outcome" %in% names(H)) H$samplesize.outcome[m] else rep(NA_real_, nrow(d))
    d[[sprintf("n_x_%d", k)]] <- ifelse(is.finite(nn), nn, suppressWarnings(as.numeric(ds[[k]]$recipe$facts$n %||% NA)))
  }
  d$beta_y <- U$beta_y; d$se_y <- U$se_y; d$n_y <- U$n_y
  d$mr_keep <- stats::complete.cases(d[, c(sprintf("beta_x_%d", seq_len(K)), sprintf("se_x_%d", seq_len(K)), "beta_y", "se_y")])
  led$found <- found; led$final <- sum(d$mr_keep)
  led$pal_tables <- lapply(seq_along(ps), function(i) list(exposure = labs[i] %||% exp_ids[i], table = ps[[i]]$ledger$pal_table %||% list()))   # Round 119 (I-127G): each exposure's palindromic variants
  led$threshold <- unique(vapply(ps, function(p) as.numeric(p$ledger$threshold %||% NA_real_), 1))   # Round 113: each exposure keeps its own threshold
  list(exposure_label = paste(labs, collapse = " + "), outcome_label = ps[[1]]$outcome_label, simulated = FALSE, anc_x = ps[[1]]$anc_x, anc_y = ps[[1]]$anc_y, gpop_x = ps[[1]]$gpop_x, gpop_y = ps[[1]]$gpop_y,
       exposure_labels = labs, ledger = list(mv = led),
       input = list(kind = "multi_iv", data = d, exposure_id = paste(exp_ids, collapse = "|"), outcome_id = ps[[1]]$input$outcome_id, outcome_scale = ps[[1]]$input$outcome_scale, exposure_scale = "beta"))
}

#' How the joint instruments were chosen on the Check step, in words for the head of the scripts; nothing for a set that does not say it.
.mv_noted <- function(p) {
  m <- p$ledger$mv; w <- if (!is.null(m$main)) sprintf("those of %s only", if (length(m$main_id)) ds_identity(m$main_id)$trait else m$main) else if (!is.null(m$clump_r2)) sprintf("of all exposures, pooled and clumped together (%s)", mv_clump_words(m))
  if (length(w)) p$input$instruments_note <- gsub("[\r\n]+", " ", w[1])
  p
}
mv_pair_input <- function(exp_ids, out_id, pthr = 5e-8) {
  exp_ids <- unlist(exp_ids); lib <- startsWith(exp_ids, "lib:")
  if (length(exp_ids) < 2) stop("Multivariable MR needs at least two exposures.")
  if (length(exp_ids) > 6) stop("Multivariable MR in MR Studio takes at most six exposures.")
  if (length(unique(c(lib, startsWith(out_id, "lib:")))) > 1) stop("Simulated traits cannot be mixed with imported ones. Choose only simulated or only imported datasets.")
  if (all(lib)) {   # Round 72c: OpenGWAS instrument downloads use their prepared multivariable set
    rs <- lapply(exp_ids, function(e) tryCatch(library_recipe(sub("^lib:", "", e)), error = function(z) NULL))
    if (all(vapply(rs, function(r) !is.null(r) && .is_ogw_instruments(r), TRUE))) return(.mv_noted(ogw_mv_input(exp_ids, out_id)))
    .mv_noted(library_mv_input(exp_ids, out_id, pthr)) } else demo_mv_input(exp_ids, out_id)
}

#' What the Check and Methods screens need before an MVMR run (the same fields as pair_facts where they apply).
mv_pair_facts <- function(exp_ids, out_id, pthr = 5e-8, p = NULL) {
  if (is.null(p)) p <- mv_pair_input(exp_ids, out_id, pthr); d <- p$input$data; d <- d[d$mr_keep, , drop = FALSE]; K <- length(p$exposure_labels)
  fk <- vapply(seq_len(K), function(k) mean((d[[sprintf("beta_x_%d", k)]] / d[[sprintf("se_x_%d", k)]])^2), 0)
  # Round 122 (I-434): counted from the data. Before, n_weak and palindromic were constants (0), and the Check screen stated them as facts.
  Fk <- vapply(seq_len(K), function(k) (d[[sprintf("beta_x_%d", k)]] / d[[sprintf("se_x_%d", k)]])^2, numeric(nrow(d))); dim(Fk) <- c(nrow(d), K)
  weak_all <- sum(apply(Fk, 1, max) < 10)
  nc <- c(sprintf("n_x_%d", seq_len(K)), "n_y"); has_n <- nrow(d) > 0 && all(nc %in% names(d)) && all(is.finite(unlist(d[, nc[nc %in% names(d)]])))   # Round 129 (A-004): was always FALSE; MVMR-cML and MVMR GMM need it
  npal <- if (all(c("ea", "oa") %in% names(d))) sum(paste0(toupper(d$ea), toupper(d$oa)) %in% c("AT", "TA", "CG", "GC")) else NA_integer_
  list(ex_id = paste(unlist(exp_ids), collapse = "|"), out_id = out_id, exposure = p$exposure_label, outcome = p$outcome_label, instruments = nrow(d), mean_f = round(min(fk), 1), min_f = round(min(fk), 1),
       n_weak = weak_all, palindromic = npal, scale = p$input$outcome_scale, has_n = has_n, simulated = isTRUE(p$simulated), anc_x = p$anc_x, anc_y = p$anc_y, gpop_x = p$gpop_x, gpop_y = p$gpop_y, ledger = p$ledger,
       ukb_both = FALSE, og_x = isTRUE(p$from_opengwas), og_y = isTRUE(p$from_opengwas), scale_x = "beta", bin_names = as.list(unlist(p$exposure_labels)[vapply(unlist(exp_ids), function(e) isTRUE(tryCatch(identical(.eff_scale(library_recipe(sub("^lib:", "", e))), "log_or"), error = function(z) FALSE)), TRUE)]), steiger = list(ok = FALSE), i2gx = NA_real_, mv = TRUE, exposures = p$exposure_labels, mean_f_each = round(fk, 1),
       anc_each = lapply(unlist(exp_ids), function(e) tryCatch({ r <- library_recipe(sub("^lib:", "", e)); list(anc = r$facts$ancestry %||% "?", gpop = .gwas_pop(r) %||% r$facts$ancestry %||% "?") }, error = function(z) NULL)),   # Round 123 (I-505)
       flow = tryCatch(snp_flow(p$ledger), error = function(e) NULL), flow_svg = tryCatch(fig_svg(flow_fig(snp_flow(p$ledger))), error = function(e) NULL), popm_each = lapply(unlist(exp_ids), function(e) tryCatch(pop_match(ds_identity(e), ds_identity(out_id)), error = function(err) NULL)))
}

# ---- report (Round 50) -------------------------------------------------------------------------------------------------------
# Round 53: how the covariance of the variant-exposure associations was set for the conditional F and Q_A.
# Round 123 (I-502): the exposure pairs that share participants without an estimated correlation, named when they are not all the pairs
.mv_shared <- function(st, labels) { m <- regmatches(s <- st$mv_r_source %||% "", gregexpr("[0-9]+-[0-9]+(?=: [^;]*not estimated)", s, perl = TRUE))[[1]]; K <- length(labels)
  k <- lapply(strsplit(m, "-", fixed = TRUE), as.integer); if (!length(k) || length(k) == choose(K, 2) || any(unlist(k) > K)) return(NULL)
  paste(vapply(k, function(z) paste(labels[z], collapse = " and "), ""), collapse = "; of ") }
#' Round 123 (I-501): the trait of the exposure whose instruments were used, as in the rest of the text (not the Data library label).
.mv_main_lab <- function(cx) { L <- cx$ledger$mv; if (is.null(L$main)) return(NULL); ids <- unlist(cx$p$ex); lb <- as.character(unlist(cx$labels)); k <- if (is.null(L$main_id)) 0L else tryCatch(mv_main_k(ids, L$main_id), error = function(e) 0L)
  if (length(k) == 1L && k > 0L && length(lb) == length(ids)) lb[k] else L$main }
.mv_cov_text <- function(st, labels, src = NULL) {
  K <- length(labels); if (K < 2) return("")
  if (identical(src, "individual-level data")) return("both allowed for covariance between the variant-exposure associations, computed from individual-level data in which the exposures were measured in the same participants (the covariance of each pair of single-variant regression slopes, from their residuals)")
  pr <- do.call(rbind, lapply(seq_len(K - 1), function(i) do.call(rbind, lapply((i + 1):K, function(j) data.frame(i = i, j = j, r = as.numeric(st[[sprintf("mv_r_%d_%d", i, j)]] %||% 0))))))
  if (all(pr$r == 0) && grepl("not estimated", st$mv_r_source %||% "")) return(paste0("both used a correlation of 0 between the variant-exposure associations, as in the standard MVMR, although the ", if (is.null(sh <- .mv_shared(st, labels))) "exposure GWAS" else paste("GWAS of", sh), " share participants; their correlation was not estimated"))
  if (all(pr$r == 0)) return("both assumed zero covariance between the variant-exposure associations, as for exposures from non-overlapping samples")
  ms <- st$mv_r_source %||% ""; how <- if (grepl("intercept|null-variant", ms)) "; correlations calculated from the complete summary statistics of the exposures whose GWAS share participants, by the LD score regression cross-trait intercept [Bulik-Sullivan 2015a] or, where LDSC could not run, the correlation of the z-scores of variants with P > 0.5 in both GWAS, corrected for that selection; exposures from different cohorts were given 0" else if (grepl("entered by hand|known value", ms)) "; correlations entered by the analyst" else ""
  sprintf("both allowed for covariance between the variant-exposure associations, taken as the correlation between the association estimates of the exposures times the product of their standard errors (%s%s)",
          paste(sprintf("%s and %s r = %s", labels[pr$i], labels[pr$j], format(pr$r)), collapse = "; "), how)
}
#' Round 116 (I-8): the limitation about the covariance between the exposures, saying what was actually used.
.mv_cov_limit <- function(mvx) {
  cx <- mvx[[1]]; st <- cx$settings %||% list(); K <- length(cx$labels); if (K < 2) return(character())
  if (identical(cx$cov_source, "individual-level data")) return("The conditional F statistics and Q_A used covariances computed from individual-level data; they are valid for the participants of that data set.")
  r <- unlist(lapply(seq_len(K - 1), function(i) vapply((i + 1):K, function(j) as.numeric(st[[sprintf("mv_r_%d_%d", i, j)]] %||% 0), 0)))
  src <- st$mv_r_source %||% ""
  if (any(r == 0) && grepl("not estimated", src)) paste0("The ", if (is.null(sh <- .mv_shared(st, cx$labels))) "exposure GWAS" else paste("GWAS of", sh), " share participants, but their correlation was not estimated and was set to 0, as in the standard MVMR; the conditional F statistics and Q_A may therefore be biased.")
  else if (all(r == 0)) "The conditional F statistics and Q_A assumed no covariance between the variant-exposure associations, which holds only if the exposure GWAS do not share participants."
  else sprintf("The conditional F statistics and Q_A allowed for the covariance between the variant-exposure associations through the correlations between the exposures%s; they are only as accurate as those correlations.", if (nzchar(src)) sprintf(" (%s)", src) else " (entered by the analyst)")
}
# Round 116 (I-8): the settings with where the correlations between the exposures came from (written next to the pair at its run)
.mv_settings_src <- function(h, p, pay) { st <- pay$settings %||% list(); f <- file.path(h$dir, "03_pairs", p$folder %||% "", "mv_correlation_source.txt")
  st$mv_r_source <- if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = " ") else ""; st }
MV_INTRO_TEXT <- "We performed a two-sample multivariable Mendelian randomization (MVMR) analysis using summary-level genetic associations, run in MR Studio, an application that writes every analysis step and setting into R scripts that can be re-run [Burgess 2023]."
#' The context of an MVMR pair for the report: its estimates (one direct effect per exposure and method), settings, ledger and data.
.mv_med_n <- function(h, p, side) tryCatch({ d <- read_analysis_data(file.path(h$dir, "03_pairs", p$folder))   # Round 119 (I-397)
  if (identical(side, "y")) stats::median(suppressWarnings(as.numeric(d$n_y)), na.rm = TRUE) else { k <- grep("^n_x_[0-9]+$", names(d), value = TRUE); vapply(k, function(z) stats::median(suppressWarnings(as.numeric(d[[z]])), na.rm = TRUE), 0) } },
  error = function(e) if (identical(side, "y")) NA_real_ else numeric())
mv_context <- function(h, p) {
  pay <- pair_payload(h$dir, p$folder); est <- .est_df(pay)
  ce <- est[est$estimand == "direct_effect", , drop = FALSE]; ids <- unique(as.character(ce$exposure_id))   # in the order of the model
  labs <- as.character(unlist(p$exNames)); if (length(labs) != length(ids)) labs <- ids
  ce$exposure_label <- labs[match(as.character(ce$exposure_id), ids)]
  g <- function(m, n) Filter(function(d) identical(d$method, m) && identical(d$name, n), pay$diagnostics)
  # Round 96: the overlap answered at Check (keyed by the exposures joined with |) and the data sources, as for a two-sample pair
  ovk <- overlap_key(paste(unlist(p$ex), collapse = "|"), p$out %||% "")
  ogid <- function(id) { r <- tryCatch(library_recipe(sub("^lib:", "", id)), error = function(e) NULL); if (!is.null(r) && identical(r$source$type, "opengwas")) paste0("OpenGWAS:", r$source$id) else if (!is.null(r$original$file)) r$original$file else NULL }
  srcs <- if (isTRUE(p$simulated)) character(0) else unique(unlist(lapply(c(unlist(p$ex), p$out), function(i) if (startsWith(i %||% "", "lib:")) ogid(i) else NULL)))
  list(mv = TRUE, p = p, pay = pay, est = est, ce = ce, methods = .ran_methods(p, pay), simulated = isTRUE(p$simulated), settings = .mv_settings_src(h, p, pay), ledger = p$ledger,
       overlap = tryCatch(overlap_get(h)[[ovk]], error = function(e) NULL), sources = srcs,
       cond_f = vapply(g("mvivw", "mv_cond_f"), function(d) as.numeric(d$value), 0), q = g("mvivw", "mv_q"), qa = g("mvivw", "mv_q_a"), labels = labs, cov_source = { n <- g("mvivw", "mv_pheno_cor"); if (!length(n)) n <- g("mvqhet", "mv_pheno_cor"); if (length(n)) n[[1]]$note else NULL }, vars = data.frame(), pthr = p$pthr %||% 5e-8,
       mvdat = tryCatch(.mv_fig_data(h, p), error = function(e) NULL),   # Round 110: the variants as the MV methods used them, for the multivariable mr_plot
       nx_mv = .mv_med_n(h, p, "x"), ny = .mv_med_n(h, p, "y"))   # Round 118 (I-108): median N per exposure and of the outcome, for STROBE item 4b
}
# Round 116 (I-7): how the joint instruments were really built. OpenGWAS downloads: each exposure clumped on its own at download, the
# instruments pooled and clumped again jointly, every exposure and the outcome looked up at the joint instruments (as
# TwoSampleMR::mv_extract_exposures). Imported complete summary statistics: the variants below the threshold for any exposure, pooled and
# clumped once. Counts come from the pair's ledger.
.mv_inst_text <- function(cx) {
  ids <- unlist(cx$p$ex); recs <- lapply(ids, function(i) tryCatch(library_recipe(sub("^lib:", "", i)), error = function(e) NULL))
  og <- length(recs) && all(vapply(recs, function(r) !is.null(r) && identical(r$source$type, "opengwas"), TRUE))
  L <- cx$ledger$mv %||% list(); thr <- paste(format(unique(unlist(cx$pthr)), scientific = TRUE), collapse = " or ")
  where <- if (!is.null(L$clumped_where)) sprintf(", on %s", L$clumped_where) else ""
  mnm <- .mv_main_lab(cx)   # Round 123 (I-483): the trait, as in the rest of the text
  ld_say <- character(); cnt <- ""   # the counts are given once, in the results text
  if (og) {
    mk <- if (is.null(L$main_id)) 1L else max(1L, mv_main_k(ids, L$main_id))   # Round 122 (I-439)
    # Round 123 (I-485): exposures whose instruments are a list given by the analyst
    lst <- vapply(recs, function(r) identical(r$source$params$where, "list"), TRUE); lbl <- as.character(unlist(cx$labels)); if (length(lbl) != length(ids)) lbl <- vapply(recs, function(r) as.character(r$trait), "")
    lsay <- function(k) { p <- recs[[k]]$source$params; sprintf("The instruments of %s were %d variants listed by the analyst%s, with their associations read from OpenGWAS; no P-value threshold and no clumping was applied to them on their own.", lbl[k], as.integer(p$n_listed), .ogw_list_from(p)) }
    if (is.null(L$main) && any(lst) && !all(lst)) mk <- which(!lst)[1]
    pr <- recs[[mk]]$source$params %||% list(); pop <- pr$pop %||% "EUR"
    cl1 <- if (identical(pr$where, "local")) "on this computer with PLINK" else "on the OpenGWAS server"
    prx <- if (isTRUE(L$exposure_proxies)) sprintf("; a missing variant was replaced by a proxy (r2 of at least %s), for the exposures as for the outcome", format(L$proxy_rsq %||% 0.8)) else ""
    for (nm_ in names(L$proxy_strand)) { t_ <- proxy_ld_text(L$proxy_strand[[nm_]]); if (nzchar(t_)) ld_say <- c(ld_say, sprintf(" For %s:%s", nm_, t_)) }   # Round 134 (A-171)
    pu <- Filter(function(o) isTRUE(o$unchecked > 0), L$proxy_strand); L$proxy_strand <- Filter(function(o) isTRUE(o$n > 0), L$proxy_strand)
    if (length(pu)) prx <- sprintf("%s; it was not checked whether the proxies of %s are themselves palindromic, because %s", prx, paste(sprintf("%s in %s", vapply(pu, function(o) paste(unlist(o$unchecked_ids), collapse = ", "), ""), names(pu)), collapse = "; "), if (isTRUE(pu[[1]]$checked)) "they are not in the LD reference panel" else "the LD reference panel was not installed")
    if (length(L$proxy_strand)) prx <- sprintf("%s; %s left out because the proxy is itself palindromic and allele frequencies did not confirm which allele its effect belongs to", prx, paste(sprintf("%s in %s", vapply(L$proxy_strand, function(o) paste(unlist(o$ids), collapse = ", "), ""), names(L$proxy_strand)), collapse = "; "))   # Round 128 (A-014)
    if (!is.null(L$main) && lst[mk]) return(sprintf("The instruments of the multivariable model were those of %s only. %s The instruments of the other exposures were not added. Every exposure and the outcome were then looked up on OpenGWAS at these instruments%s and aligned to the same effect allele with TwoSampleMR::harmonise_data. ", mnm, lsay(mk), prx))
    if (is.null(L$main) && all(lst)) return(sprintf("%s The instruments of all exposures were pooled, keeping each variant once with its smallest P over the exposures, and clumped jointly (%s, 1000 Genomes %s panel%s). Every exposure and the outcome were then looked up on OpenGWAS at the joint instruments%s and aligned to the same effect allele with TwoSampleMR::harmonise_data. ", paste(vapply(seq_along(ids), lsay, ""), collapse = " "), mv_clump_words(L), pop, where, prx))
    if (is.null(L$main) && any(lst)) cnt <- paste0(" ", paste(vapply(which(lst), lsay, ""), collapse = " "))
    if (length(ld_say)) cnt <- paste0(cnt, paste(ld_say, collapse = ""))
    if (isTRUE(L$clump_fallback)) cnt <- paste0(cnt, " The ancestry of the first exposure has no 1000 Genomes panel of its own, so the joint clumping used the European panel, which may not fit it.")   # Round 134 (A-168)
    if (!is.null(L$main)) sprintf("The instruments of the multivariable model were those of %s only, selected at P < %s and clumped when it was downloaded from OpenGWAS (r2 < %s within %s kb, 1000 Genomes %s panel, %s). The instruments of the other exposures were not added. Every exposure and the outcome were then looked up on OpenGWAS at these instruments%s and aligned to the same effect allele with TwoSampleMR::harmonise_data.%s ",
      mnm, format(as.numeric(pr$pval %||% 5e-8), scientific = TRUE), format(pr$r2 %||% 0.001), format(as.numeric(pr$kb %||% 10000), big.mark = ","), pop, cl1, prx, cnt)
    else sprintf("%s instruments were selected at P < %s and clumped on their own when the exposure was downloaded from OpenGWAS (r2 < %s within %s kb, 1000 Genomes %s panel, %s). The instruments of all exposures were pooled, keeping each variant once with its smallest P over the exposures, and clumped again jointly (%s, 1000 Genomes %s panel%s). Every exposure and the outcome were then looked up on OpenGWAS at the joint instruments%s, as in TwoSampleMR::mv_extract_exposures [Hemani 2018], and aligned to the same effect allele with TwoSampleMR::harmonise_data.%s ",
      if (any(lst)) sprintf("The %s", paste(lbl[!lst], collapse = " and ")) else "Each exposure's", format(as.numeric(pr$pval %||% 5e-8), scientific = TRUE), format(pr$r2 %||% 0.001), format(as.numeric(pr$kb %||% 10000), big.mark = ","), pop, cl1, mv_clump_words(L), pop, where, prx, cnt)
  } else if (!is.null(L$main)) sprintf("The instruments of the multivariable model were those of %s only: the variants associated with it at P < %s in its complete summary statistics, made independent on their own. The instruments of the other exposures were not added. The effects of every exposure at these instruments were taken from its complete summary statistics and aligned to the same effect allele with TwoSampleMR::harmonise_data.%s ", mnm, thr, if (is.null(L$maf_min)) cnt else if (L$maf_min > 0) sprintf(" Instruments with a minor allele frequency below %s were left out.%s", format(L$maf_min), cnt) else sprintf(" No filter on the minor allele frequency was applied.%s", cnt))
  else sprintf("Instruments were the variants associated with any exposure at P < %s in its complete summary statistics, pooled and clumped together (%s, 1000 Genomes reference panel%s) using the smallest P over the exposures; the effects of every exposure at every instrument were taken from its complete summary statistics and aligned to the same effect allele with TwoSampleMR::harmonise_data.%s ", thr, mv_clump_words(L), where, if (is.null(L$maf_min)) cnt else if (L$maf_min > 0) sprintf(" Instruments with a minor allele frequency below %s were left out.%s", format(L$maf_min), cnt) else sprintf(" No filter on the minor allele frequency was applied.%s", cnt))
}
.mv_model_text <- function(m) switch(m %||% "default", random = "multiplicative random effects", fixed = "fixed effects",
  "the MendelianRandomization default: multiplicative random effects, or fixed effects with three or fewer variants")
mv_add_text <- function(txt, mvx) {
  st <- mvx[[1]]$settings; used <- unique(unlist(lapply(mvx, `[[`, "methods")))
  lib <- any(!vapply(mvx, `[[`, TRUE, "simulated"))
  for (cx in Filter(function(cx) !isTRUE(cx$simulated), mvx)) { ex <- as.character(unlist(cx$p$ex))   # Round 119 (I-122): every exposure and the outcome with all their facts
    txt$methods <- c(txt$methods, paste(c(vapply(seq_along(ex), function(i) ds_spec_sentence(sprintf("Exposure %d dataset", i), ex[i]), ""), ds_spec_sentence("Outcome dataset", cx$p$out %||% "")), collapse = " ")) }
  txt$methods <- c(txt$methods, paste0("Multivariable MR (MVMR) estimated the direct effect of each exposure on the outcome, conditional on the other exposures in the model [Sanderson 2019]. ",
    if (lib) .mv_inst_text(mvx[[1]]) else "",
    "Methods: ", paste(c(if ("mvivw" %in% used) sprintf("MVMR-IVW (%s)", .mv_model_text(st$mv_model)), if ("mvegger" %in% used) sprintf("MVMR-Egger, oriented to %s, which assumes that the pleiotropic effects are independent of the exposure effects (InSIDE) [Rees 2017]", { o <- as.integer(st$mv_orient %||% 1); lb <- mvx[[1]]$labels; if (!is.na(o) && o >= 1L && o <= length(lb)) sprintf("%s (exposure %d)", lb[o], o) else sprintf("exposure %s", format(st$mv_orient %||% 1)) }),
      if ("mvmedian" %in% used) sprintf("the MVMR median with %s bootstrap iterations, meant for data in which the valid instruments carry more than half of the weight [Grant 2021]", format(st$mv_iter %||% 10000)), if ("mvlasso" %in% used) "MVMR-Lasso, valid when more than half of the variants are valid or the valid ones form the largest consistent group [Grant 2021], with an interval that does not allow for the choice of the variants and can be too narrow",
      if ("mvcml" %in% used) sprintf("MVMR-cML, constrained maximum likelihood with BIC selection of invalid variants%s, valid when the valid variants form the largest group, %s and assuming no overlap between the samples of the GWAS [Lin 2023]", .cml_dp_txt(st$mv_cml_dp, st$mv_cml_pert), .cml_starts_txt(st$mv_cml_starts)),
      if ("mvivwme" %in% used) sprintf("MVMR-IVW allowing for measurement error in the variant-exposure associations (%s) [Zhu 2022]", .mv_model_text(st$mv_model)),
      if ("mvgrapple" %in% used) sprintf("multivariable GRAPPLE, robust to weak instruments, with %s loss%s [Wang 2021]", st$gr_loss %||% "tukey", if (isTRUE((st$gr_rho_xy %||% 0) != 0)) sprintf(" and an exposure-outcome error correlation of %s for every exposure, which allows for sample overlap", format(st$gr_rho_xy)) else ", assuming no overlap between the exposure and outcome samples (error correlation 0)"),
      if ("mvgmm" %in% used) sprintf("the multivariable generalised method of moments (GMM) estimator, robust to weak instruments; it allows for overlap between the exposure samples through their correlation and assumes that the outcome sample is separate%s [Patel 2023] (the function that mr_mvgmm of the MendelianRandomization package minimises was minimised with its complete gradient, so the results can differ a little from those of that function)", if (identical(st$mv_gmm_robust, "plain")) ", assuming no pleiotropy" else ", allowing for balanced pleiotropy"),
      if ("mvqhet" %in% used) sprintf("Q-statistic minimisation (MR Studio's implementation of MVMR::qhet_mvmr 0.4.9), which estimates the direct effects by minimising Q_A and so is robust to weak instruments, with an additive heterogeneity variance when the minimum exceeds its degrees of freedom and %s [Sanderson 2021]",
        if (identical(st$mv_qhet_ci, "bootstrap")) sprintf("bias-corrected and accelerated bootstrap intervals (%s iterations, boot %s)", format(st$mv_qhet_iter %||% 1000), PIN_BOOT) else "jackknife standard errors (leaving out one variant at a time)")), collapse = "; "),
    ". Instrument strength was assessed with the conditional F statistic of each exposure (values below 10 indicate weak instruments), and heterogeneity with Cochran's Q of the MVMR-IVW fit and with Q_A, which also allows for the uncertainty of the variant-exposure associations [Sanderson 2021]; ", .mv_cov_text(st, mvx[[1]]$labels, mvx[[1]]$cov_source), "."))
  txt$methods <- c(txt$methods, failed_text_report(mvx), changed_settings_text(mvx))   # Round 131 (A-030, A-039)
  # Round 104: the packages, R version and replay check of the multivariable pairs (an MVMR-only report named none of them)
  hasuni <- any(grepl("the replay check was", txt$methods, fixed = TRUE)); sw <- software_sentence(used)
  rp <- paste(unique(vapply(mvx, function(x) x$pay$replay$status %||% "not run", "")), collapse = " / ")
  txt$methods <- c(txt$methods, if (hasuni) sprintf("%s; the replay check of the multivariable pairs was %s.%s", sub("^The estimates", "The multivariable estimates", sw), rp, if (!any(grepl("use a fixed seed recorded in their scripts", txt$methods, fixed = TRUE)) && !identical(.seed_txt(mvx), "Every")) " Methods that draw random numbers use a fixed seed recorded in their scripts." else "") else
    sprintf("Confidence intervals are %s intervals. %s in %s. Options of the package functions that are not named here were left at the defaults of the packages or are given in the scripts. %s pair was re-run from its saved scripts in a fresh R session; the replay check was %s.", .pct(mvx[[1]]$ce$ci_level[1] %||% 0.95), sw, R.version.string, .seed_txt(mvx), rp))
  mvk <- sum(grepl("^Figure [0-9]+\\.", txt$legends))   # Round 98: numbering continues after the univariable figures
  for (cx in mvx) {
    mvk <- mvk + 1L; ce <- cx$ce; ex <- unique(ce$exposure_label); iv <- ce[ce$method == "mvivw", , drop = FALSE]
    line <- vapply(ex, function(x) { r <- ce[ce$exposure_label == x, , drop = FALSE]
      sprintf("%s: %s", x, paste(sprintf("%s %s", .short_mv(r$method), vapply(seq_len(nrow(r)), function(i) .ci_phrase(r[i, ], r$scale[i]), "")), collapse = "; ")) }, "")
    cf <- if (length(cx$cond_f)) paste(sprintf("%s %s", cx$labels[seq_along(cx$cond_f)], format(round(cx$cond_f, 1), nsmall = 1, trim = TRUE)), collapse = ", ") else ""
    q <- if (length(cx$q)) sprintf(" Cochran's Q of the MVMR-IVW fit was %.1f (P = %s)%s.", as.numeric(cx$q[[1]]$value), .fp(as.numeric(cx$q[[1]]$p)),
      if (length(cx$qa)) sprintf(" and Q_A was %.1f (P = %s)", as.numeric(cx$qa[[1]]$value), .fp(as.numeric(cx$qa[[1]]$p))) else "") else ""
    ic <- cx$est[cx$est$method == "mvegger" & cx$est$estimand == "pleiotropy_intercept", , drop = FALSE]
    led <- cx$ledger$mv
    txt$results <- c(txt$results, paste0(sprintf("MVMR of %s on %s (%s instruments). Direct effects: %s.", paste(ex, collapse = ", "), cx$p$outName, if (nrow(iv)) as.integer(iv$n_ivs[1]) else as.integer(led$final %||% NA), paste(line, collapse = ". ")),
      if (nzchar(cf)) sprintf(" Conditional F statistics: %s%s.", cf, if (any(cx$cond_f < 10, na.rm = TRUE)) "; at least one is below 10, so the estimates may be biased by weak instruments" else "") else "",
      { ag <- mv_agree(ce); if (length(ag$text)) paste0(" ", paste(ag$text, collapse = " ")) else "" }, .method_notes_txt(cx$pay), q, if (nrow(ic)) sprintf(" The MVMR-Egger intercept was %s (P = %s).", .fnum(ic$estimate[1], 4), .fp(ic$p[1])) else "",
      if (!is.null(led$main) && !isTRUE(cx$simulated)) sprintf(" Of the %d instruments of %s, %d had every exposure and the outcome.", as.integer(led$union), .mv_main_lab(cx), as.integer(led$final)) else if (!is.null(led$union) && !isTRUE(cx$simulated)) sprintf(" Of %d candidate instruments (%s), %d remained after joint clumping and %d had every exposure and the outcome.", as.integer(led$union), paste(sprintf("%s %d", if (length(cx$labels) == length(led$exposures)) cx$labels else led$exposures, as.integer(led$own)), collapse = ", "), as.integer(led$clumped), as.integer(led$final)) else ""))
    txt$legends <- c(txt$legends, sprintf("Figure %d. Direct effects of %s on %s from multivariable MR: for each exposure, the estimate and %s confidence interval of each method, conditional on the other exposures. The usual exposure-outcome scatter plot does not apply, because each variant has an effect on every exposure; the multivariable scatter plot of outcome associations against their fitted values is in the supplementary figures.%s", mvk, paste(ex, collapse = ", "), cx$p$outName, .pct((cx$ce$ci_level %||% 0.95)[1]), .no_ci_txt(cx$ce)), "")
  }
  sim <- "SIMULATED DATA: at least one pair uses simulated demonstration traits. These results illustrate the software and must not be presented as scientific findings."
  if (any(vapply(mvx, `[[`, TRUE, "simulated")) && !(sim %in% txt$limitations)) txt$limitations <- c(txt$limitations, sim)
  # Round 96: the overlap the analyst stated, and where the summary statistics came from (both were missing from MVMR reports)
  ov <- Filter(function(x) !is.null(x$overlap), mvx); if (length(ov) && exists("overlap_limitations")) { o <- lapply(ov, function(x) { x$p$exName <- paste(x$labels, collapse = ", "); x }); ol <- overlap_limitations(o); ut <- "Sample overlap between the exposure and outcome studies was not tested. "
    if (any(grepl(ut, txt$limitations, fixed = TRUE))) ol <- sub(ut, "", ol, fixed = TRUE)   # Round 118 (I-108): said once
    txt$limitations <- unique(c(txt$limitations, ol)) }
  src <- unique(c(txt$src, unlist(lapply(mvx, `[[`, "sources"))))   # Round 98: one sentence for the univariable and multivariable sources
  txt$availability <- txt$availability[!startsWith(txt$availability, "Summary statistics were")]
  if (length(src)) txt$availability <- unique(c(.avail_sentence(src), txt$availability))   # Round 99: the same sentence as two-sample reports
  if (!length(src) && !any(startsWith(txt$availability, "No external data"))) txt$availability <- c(AVAIL_SIM, txt$availability)   # Round 104: was empty in an MVMR-only report
  txt$availability <- unique(c(txt$availability, AVAIL_SCRIPTS))
  txt$limitations <- c(txt$limitations, "Multivariable MR estimates are direct effects conditional on the exposures included in the model; they change if exposures are added or removed, and they assume that each variant affects the outcome only through the exposures in the model.", vapply(unique(unlist(lapply(mvx, .mv_main_lab))), function(z) sprintf(MV_MAIN_LIMIT, z), "", USE.NAMES = FALSE), .mv_cov_limit(mvx),
    unlist(lapply(mvx, function(cx) { q <- cx$q; if (length(q) && is.numeric(q[[1]]$p) && isTRUE(q[[1]]$p < 0.05)) sprintf("In the multivariable model of %s on %s, Cochran's Q showed more heterogeneity than chance allows (P = %s), which usually reflects pleiotropy not explained by the exposures in the model; %s.", paste(cx$labels, collapse = ", "), cx$p$outName, .fp(q[[1]]$p), if (length(setdiff(cx$methods, "mvivw"))) "the other multivariable methods that were run estimate the direct effects under different assumptions and should be compared" else "no pleiotropy-robust multivariable method (such as MVMR-Egger or the multivariable median) was run") })))   # Round 116 (I-8): follows what was used
  txt
}
#' Round 134 (A-240): for each exposure, the multivariable methods that lead to another conclusion than MVMR-IVW (one interval includes no effect and the other
#' does not, or both exclude it in opposite directions). NULL when there is nothing to compare.
mv_agree <- function(ce) { if (is.null(ce) || !nrow(ce)) return(NULL); lb <- if (is.null(ce$exposure_label)) ce$exposure_id else ce$exposure_label; if (!is.null(ce$estimand)) { k <- ce$estimand %in% c("direct_effect", "causal_effect"); ce <- ce[k, , drop = FALSE]; lb <- lb[k] }
  sg <- ifelse(is.finite(ce$ci_lower) & is.finite(ce$ci_upper), ifelse(ce$ci_lower > 0, 1, ifelse(ce$ci_upper < 0, -1, 0)), NA); tx <- nm <- character()
  for (x in unique(lb)) { i <- which(lb == x & ce$method == "mvivw" & !is.na(sg))[1]; o <- which(lb == x & ce$method != "mvivw" & !is.na(sg)); if (is.na(i) || !length(o)) next
    d <- o[sg[o] != sg[i]]; f <- function(j) .and_join(.short_mv(ce$method[j])); s <- function(j) if (length(j) == 1L) "" else "s"
    nm <- c(nm, sprintf("%s: %d of %d other method%s agree%s with MVMR-IVW", x, length(o) - length(d), length(o), if (length(o) == 1L) "" else "s", if (length(o) == 1L || length(o) - length(d) == 1L) "s" else "")); if (!length(d)) next
    z <- d[sg[d] == 0]; w <- d[sg[d] != 0]
    tx <- c(tx, if (sg[i] == 0) sprintf("The methods do not agree for %s: the confidence interval of MVMR-IVW includes no effect, but %s of %s %s not.", x, if (length(w) == 1L) "that" else "those", f(w), if (length(w) == 1L) "does" else "do") else
      sprintf("The methods do not agree for %s: MVMR-IVW gave a clear direct effect, but %s.", x, paste(c(if (length(z)) sprintf("the confidence interval%s of %s include%s no effect", s(z), f(z), if (length(z) == 1L) "s" else ""), if (length(w)) sprintf("%s gave a clear effect in the other direction", f(w))), collapse = ", and "))) }
  if (!length(nm)) return(NULL)
  list(nums = paste(nm, collapse = "; "), text = if (length(tx)) c(tx, "This conclusion depends on the method and should be interpreted with caution.") else character()) }
.short_mv <- function(m) unname(c(mvivw = "MVMR-IVW", mvegger = "MVMR-Egger", mvmedian = "MVMR median", mvlasso = "MVMR-Lasso", mvqhet = "MVMR Q-min", mvcml = "MVMR-cML", mvivwme = "MVMR-IVW (ME)", mvgmm = "MVMR GMM", mvgrapple = "MVMR GRAPPLE")[m])

# ---- Round 55: covariances of the variant-exposure associations from individual-level data (as MVMR::snpcov_mvmr, corrected) ----
#' For every variant j and pair of exposures (i, k), the covariance of the two single-variant regression slopes estimated in the same
#' people: cov(b_ij, b_kj) = sum(e_ij * e_kj) / ((n - 2) * sum((g_j - mean g_j)^2)), with e the residuals of exposure i (or k) on g_j and an
#' intercept. Its diagonal is exactly the squared standard error lm() reports. MVMR::snpcov_mvmr 0.4.9 uses the uncentred sum(g^2) * n
#' instead of (n - 2) * sum((g - mean)^2), which equals this only for centred genotypes; for 0/1/2 dosages it makes the variances too small.
#' Rows with a missing genotype or exposure are left out for that variant. Returns one row per variant with n and cov_x_i_j (i <= j).
mv_snpcov <- function(G, X) {
  G <- as.matrix(G); X <- as.matrix(X); K <- ncol(X); pr <- which(upper.tri(diag(K), diag = TRUE), arr.ind = TRUE); pr <- pr[order(pr[, 1], pr[, 2]), , drop = FALSE]
  rows <- lapply(seq_len(ncol(G)), function(j) {
    ok <- is.finite(G[, j]) & stats::complete.cases(X); g <- G[ok, j]; x <- X[ok, , drop = FALSE]; n <- length(g); gc <- g - mean(g); ssg <- sum(gc^2)
    if (n < 3 || ssg <= 0) return(c(n, rep(NA_real_, nrow(pr))))
    xc <- sweep(x, 2, colMeans(x)); e <- xc - outer(gc, as.vector(crossprod(gc, xc)) / ssg); V <- crossprod(e) / ((n - 2) * ssg)
    c(n, V[pr]) })
  out <- as.data.frame(do.call(rbind, rows)); names(out) <- c("n_cov", sprintf("cov_x_%d_%d", pr[, 1], pr[, 2]))
  cbind(data.frame(variant_id = colnames(G), stringsAsFactors = FALSE), out)
}

#' Read an individual-level file (one row per person): genotype dosage columns named by variant and one column per exposure. The
#' exposure columns are given in the order of the model; every other numeric column with values from 0 to 2 is taken as a genotype. Only the covariance
#' table is kept; the individual-level file is not copied into the study. A PLINK --recode A file (.raw) can be used as it is, with
#' the exposures added as columns.
mv_cov_from_file <- function(path, exposure_cols) {
  d <- withCallingHandlers(data.table::fread(path, data.table = FALSE, showProgress = FALSE), warning = function(w) if (grepl("Stopped early|Discarded", conditionMessage(w)))
    stop("Some rows of the file do not have the same number of cells as the heading, so not everyone would be read. Correct the file and choose it again.", call. = FALSE))   # Round 132 (A-045)
  miss <- setdiff(exposure_cols, names(d)); if (length(miss)) stop(sprintf("Exposure column%s not in the file: %s.", if (length(miss) > 1) "s" else "", paste(miss, collapse = ", ")), call. = FALSE)
  num <- setdiff(names(d)[vapply(d, is.numeric, TRUE)], c(exposure_cols, "FID", "IID", "PAT", "MAT", "SEX", "PHENOTYPE"))   # PLINK --recode A header columns are not genotypes
  dose <- vapply(num, function(k) { v <- d[[k]][is.finite(d[[k]])]; length(v) > 0 && min(v) >= 0 && max(v) <= 2 }, TRUE)
  gcols <- num[dose]   # genotype dosages lie in 0 to 2; other numeric columns (an ID, age) are ignored and reported
  if (!length(gcols)) stop("No genotype columns found: besides the exposures, the file needs one numeric column per variant (dosage 0 to 2), named by the variant ID.", call. = FALSE)
  out <- mv_snpcov(d[, gcols, drop = FALSE], d[, exposure_cols, drop = FALSE])
  # PLINK --recode A names a dosage column <variant>_<counted allele> (rs123_A); the variant ID is the part before it. The covariances
  # do not depend on which allele is counted (both slopes change sign together), so the allele is not needed.
  id <- sub("_[ACGTacgt]+$", "", out$variant_id); if (!anyDuplicated(id)) out$variant_id <- id
  attr(out, "meta") <- list(people = nrow(d), variants = length(gcols), exposures = exposure_cols, ignored = c(num[!dose], setdiff(names(d), c(num, exposure_cols)))); out
}

#' Add the covariance columns to an MVMR input by variant ID. Every variant of the model must have them; otherwise stop with the count.
mv_attach_cov <- function(input, cov) {
  d <- input$data; K <- sum(grepl("^beta_x_[0-9]+$", names(d))); need <- sprintf("cov_x_%d_%d", row(diag(K))[upper.tri(diag(K), diag = TRUE)], col(diag(K))[upper.tri(diag(K), diag = TRUE)])
  if (!all(need %in% names(cov))) stop(sprintf("The covariance table is for %s exposures but the model has %d.", format(round((sqrt(8 * sum(grepl("^cov_x_", names(cov))) + 1) - 1) / 2)), K), call. = FALSE)
  m <- match(d$variant_id, cov$variant_id); bad <- is.na(m) | !stats::complete.cases(cov[m, need, drop = FALSE])
  if (any(bad & d$mr_keep)) stop(sprintf("%d of the %d instruments have no covariance in the individual-level data (for example %s). Add them to the file or use the phenotypic correlations instead.",
                                         sum(bad & d$mr_keep), sum(d$mr_keep), paste(utils::head(d$variant_id[bad & d$mr_keep], 3), collapse = ", ")), call. = FALSE)
  for (k in need) d[[k]] <- cov[[k]][m]
  input$data <- d; input
}

#' Save a covariance table for a set of exposures in the study (02_datasets; summary-level only) and remember it in the study state.
mv_cov_save <- function(h, ex, cov, source_name) {
  key <- paste(unlist(ex), collapse = "|"); rel <- file.path("02_datasets", sprintf("mv_covariance_%s.csv", slugify(gsub("\\|", "_", key), 60L)))
  dir.create(dirname(file.path(h$dir, rel)), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(cov, file.path(h$dir, rel), row.names = FALSE); manifest_register(h$dir, rel, role = "mv_covariance")
  mt <- attr(cov, "meta") %||% list(); st <- Filter(function(x) !identical(x$key, key), ui_state_get(h$con, "mv_cov") %||% list())
  st[[length(st) + 1L]] <- list(key = key, ex = as.list(unlist(ex)), file = rel, source = source_name, people = mt$people, variants = mt$variants, exposure_cols = as.list(mt$exposures), ignored = as.list(mt$ignored))
  ui_state_set(h$con, "mv_cov", st); st
}
mv_cov_get <- function(h, ex) { key <- paste(unlist(ex), collapse = "|"); Filter(function(x) identical(x$key, key), ui_state_get(h$con, "mv_cov") %||% list()) }
mv_cov_clear <- function(h, ex) { key <- paste(unlist(ex), collapse = "|"); st <- Filter(function(x) !identical(x$key, key), ui_state_get(h$con, "mv_cov") %||% list()); ui_state_set(h$con, "mv_cov", st); st }
#' The MVMR input with the study's covariance table for these exposures merged in, if there is one.
mv_with_cov <- function(h, ex, input) {
  e <- mv_cov_get(h, ex); if (!length(e)) return(input)
  mv_attach_cov(input, utils::read.csv(file.path(h$dir, e[[1]]$file), stringsAsFactors = FALSE))
}

# ---- Round 72c: multivariable data from OpenGWAS downloads ---------------------------------------------------------------------------
# The exposures are OpenGWAS instrument downloads (each holds only its own instruments), as in TwoSampleMR::mv_extract_exposures: the
# union of their instruments is clumped jointly (r2 0.001 and 10,000 kb unless changed at Check, by the smallest P over the exposures; on this computer when
# the 1000 Genomes panel is installed, otherwise on the OpenGWAS server), every exposure's effect at the joint instruments is looked up
# on OpenGWAS (no proxies), and so is the outcome (with the proxy settings of the outcome download the user chose). Everything is
# aligned to the alleles of the exposure that contributed each instrument (TwoSampleMR::harmonise_data, action 2). The result is kept in
# the Data library as one dataset and reused while its exposures and outcome are unchanged.
.ogw_std <- function(o) {
  col <- function(k) if (k %in% names(o)) o[[k]] else rep(NA, nrow(o))
  tgt <- as.character(col("target_snp.outcome")); key <- ifelse(!is.na(tgt) & nzchar(tgt), tgt, as.character(col("SNP")))
  data.frame(key = key, ea = col("effect_allele.outcome"), oa = col("other_allele.outcome"), eaf = suppressWarnings(as.numeric(col("eaf.outcome"))),
             beta = suppressWarnings(as.numeric(col("beta.outcome"))), se = suppressWarnings(as.numeric(col("se.outcome"))),
             p = suppressWarnings(as.numeric(col("pval.outcome"))), n = suppressWarnings(as.numeric(col("samplesize.outcome"))),
             proxy_snp = ifelse(as.logical(col("proxy.outcome")) %in% TRUE, as.character(col("proxy_snp.outcome")), rep("", nrow(o))), stringsAsFactors = FALSE)
}
.is_ogw_instruments <- function(r) identical(r$source$type, "opengwas") && isTRUE(r$usable_as_exposure) && !isTRUE(r$usable_as_outcome)
#' The library name of the multivariable set for these exposures and outcome (NULL when none is prepared yet).
# Round 116 (I-37): a set is matched by content, so the same exposure data under another library name, or the exposures in another
# order, reuse it. attr "perm" gives, for each requested exposure, its column in the stored set.
.mv_key <- function(e, root) { h <- tryCatch(ds_key(library_recipe(e, root)), error = function(z) "?")   # Round 119 (I-291): a converted dataset makes a new joint set
  # Round 122 (I-436): an outcome whose frequencies come from the panel makes a new joint set (its palindromic variants are kept)
  if (nzchar(h) && tryCatch({ r <- library_recipe(e, root); identical(r$source$role, "outcome") && identical(r$facts$eaf_fill, "panel") }, error = function(z) FALSE)) h <- paste0(h, ";eaf panel")
  if (nzchar(h)) h else paste0("name:", e) }
# Round 123 (I-496): so are the proxy settings of the outcome download, which every lookup of the set uses: two downloads of one GWAS,
# with and without proxies, are the same data when no proxy was needed for their own exposure, but not at the joint instruments
.mv_prx <- function(op) if (identical(op$proxies, FALSE)) "none" else sprintf("r2 %s maf %s", format(as.numeric(op$rsq %||% 0.8)), format(as.numeric(op$maf_threshold %||% 0.3)))
# Round 121 (I-428): the joint clumping settings are part of what identifies a set; sets saved before had r2 0.001 and 10,000 kb
#' Did a saved set use a proxy? The exposures are counted in its ledger; the outcome is not, so a set whose outcome was looked up with proxies counts as using them.
prx_used <- function(r) isTRUE(any(suppressWarnings(as.numeric(unlist(r$ledger$found_by_proxy))) > 0)) || !identical(r$source$params$proxies, FALSE)
ogw_mv_find <- function(exp_ids, out_id, root = studies_root(), r2 = check_opt("mv_r2"), kb = check_opt("mv_kb"), main = mv_main_k(exp_ids)) {
  ex <- sub("^lib:", "", unlist(exp_ids)); ou <- sub("^lib:", "", out_id)
  want <- unname(vapply(ex, .mv_key, "", root = root)); osha <- .mv_key(ou, root)
  if (any(want == "?")) return(NULL)
  wp <- .mv_prx(tryCatch(library_recipe(ou, root)$source$params, error = function(z) NULL))   # Round 123 (I-496)
  mk <- if (main) want[main] else ""   # Round 122 (I-439): a set made from one exposure's instruments is another set, whatever the joint clumping
  for (nm in grep("^[.]", list.dirs(library_dir(root), recursive = FALSE, full.names = FALSE), value = TRUE, invert = TRUE)) {
    r <- tryCatch(jsonlite::fromJSON(file.path(library_dir(root), nm, "recipe.json"), simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(r) || !identical(r$source$type, "opengwas_mv") || is.null(r$source$exposure_proxies)) next   # Round 116 (I-18): a set built before exposures were looked up through proxies is built again
    # Round 128 (A-014): a set that used proxies before they were checked is built again, also once the panel that was missing is installed
    if (prx_used(r) && is.null(r$source$proxy_ld) && !all(vapply(c(ex, ou), function(n_) identical(ld_pop_for(tryCatch(library_recipe(n_, root)$facts$ancestry, error = function(e) NA)), "EUR"), TRUE))) next   # Round 134 (A-171): proxies of a non-European dataset were not checked in its own panel
    if (prx_used(r) && (is.null(r$source$proxy_strand) || (length(r$source$proxy_no_panel) && all(vapply(unlist(r$source$proxy_no_panel), .panel_ready, TRUE))))) next
    if (!isTRUE(r$source$exposure_scale_key) && any(vapply(ex, function(n_) { q <- tryCatch(library_recipe(n_, root), error = function(e) NULL); length(q$scale_history) > 0L || !is.null(q$scale_conversion) }, TRUE))) next   # Round 134 (A-194): a set of an earlier build does not say on which scale a converted exposure was
    if (!identical(r$source$main_key %||% "", mk)) next
    if (!identical(.mv_prx(r$source$params), wp)) next
    jc <- r$source$joint_clump; if (!main && !isTRUE(all.equal(as.numeric(c(jc$r2 %||% 0.001, jc$kb %||% 10000)), as.numeric(c(r2, kb))))) next
    hn <- unname(unlist(r$source$exposure_names)); hs <- unname(unlist(r$source$exposure_sha)); if (length(hs) != length(hn)) next
    have <- ifelse(nzchar(hs), hs, paste0("name:", hn))
    same_out <- if (!is.null(r$source$outcome_sha)) identical(r$source$outcome_sha, osha) else identical(r$source$outcome_name, ou)
    if (same_out && length(have) == length(want) && !anyDuplicated(want) && identical(sort(have), sort(want))) return(structure(nm, perm = match(want, have)))
  }
  NULL
}
ogw_mv_build <- function(exp_ids, out_id, jwt, offline = FALSE, root = studies_root(), backend = ogw_backend(), panel = NULL, r2 = check_opt("mv_r2"), kb = check_opt("mv_kb"), main = mv_main_k(exp_ids)) {
  .ogw_need(jwt, offline)
  ex <- sub("^lib:", "", unlist(exp_ids)); ou <- sub("^lib:", "", out_id); K <- length(ex)
  have <- ogw_mv_find(exp_ids, out_id, root, r2, kb, main)
  if (!is.null(have)) { .say(sprintf("\"%s\" is already in the Data library with the same exposure and outcome data, so it is reused", have), "A joint set is matched by the data it was made from, not by names or the order of the exposures."); return(list(name = as.character(have), reused = TRUE)) }   # Round 116 (I-37)
  ds <- lapply(ex, function(e) library_dataset(e, root)); od <- library_dataset(ou, root)
  for (k in seq_len(K)) if (!.is_ogw_instruments(ds[[k]]$recipe)) stop("\"", ex[k], "\" is not an OpenGWAS exposure download.", call. = FALSE)
  if (!identical(od$recipe$source$type, "opengwas") || is.null(od$recipe$source$id)) stop("The outcome \"", ou, "\" must come from OpenGWAS too, so that it can be looked up at the joint instruments.", call. = FALSE)
  ids <- vapply(ds, function(x) x$recipe$source$id, ""); oid <- od$recipe$source$id; op <- od$recipe$source$params %||% list()
  # 1. joint instruments
  .say(sprintf("Multivariable set %s on %s: collecting the instruments of each exposure", paste(ex, collapse = " + "), ou), if (main) sprintf("As chosen on the Check screen, the model uses the instruments of %s only.", ex[main]) else "MVMR uses the variants that are instruments for any of the exposures, so each exposure's direct effect can be separated from the others.")
  U <- do.call(rbind, lapply(if (main) main else seq_len(K), function(k) { x <- ds[[k]]$data; data.frame(key = x$snp, ea = x$ea, oa = x$oa, eaf = if ("eaf" %in% names(x)) x$eaf else NA_real_, p = x$p, from = k, stringsAsFactors = FALSE) }))
  U <- U[order(U$p), , drop = FALSE]; U <- U[!duplicated(U$key) & grepl("^rs[0-9]+$", U$key), , drop = FALSE]; led <- list(exposures = ex, own = vapply(ds, function(x) nrow(x$data), 1L), union = nrow(U), clump_r2 = r2, clump_kb = kb)
  if (main) { led$clump_r2 <- led$clump_kb <- NULL; led$main <- ex[main]; led$main_id <- paste0("lib:", ex[main]) } else {
  pop <- ld_pop_for(ds[[1]]$recipe$facts$ancestry); led$clump_fallback <- is.na(pop); if (is.na(pop)) pop <- "EUR"   # Round 134 (A-168): said in the log
  local <- if (is.null(panel)) !is.na(plink_bin()) && file.exists(file.path(ld_panel_dir(), paste0(pop, ".bed"))) else isTRUE(panel)
  .say(sprintf("Clumping %s candidate variants jointly (r\u00b2 < %s within %s kb, %s panel) on %s", format(nrow(U), big.mark = ","), format(r2, scientific = FALSE), format(kb, big.mark = ",", scientific = FALSE), pop, if (local) "this computer with PLINK" else "the OpenGWAS server"), paste0("Variants close together on a chromosome are inherited together; keeping one per region makes the instruments independent.", if (isTRUE(led$clump_fallback)) " The ancestry of the first exposure has no 1000 Genomes panel of its own, so the European panel is used, which may not fit it." else ""))
  keep <- if (local) { cl <- ld_clump_here(U$key, U$p, r2, kb, pop); cl$variant_id[cl$status == "index"] } else .ogw_do(backend$clump(U$key, U$p, r2, kb, pop, jwt))
  U <- U[U$key %in% keep, , drop = FALSE]; led$clumped <- nrow(U); led$clumped_where <- if (local) "this computer" else "OpenGWAS server"
  }
  if (nrow(U) < 3) stop("Only ", nrow(U), if (main) sprintf(" instruments of %s are available; MVMR needs more.", ex[main]) else " joint instruments remain after clumping; MVMR needs more.", call. = FALSE)
  ref <- .lib_fmt(data.frame(key = U$key, beta = 1, se = 1, ea = U$ea, oa = U$oa, eaf = U$eaf), "exposure")
  al <- function(tbl) { if (!nrow(tbl)) return(NULL); r <- match(tbl$key, U$key); tbl <- tbl[order(!same_alleles(tbl$ea, tbl$oa, U$ea[r], U$oa[r])), , drop = FALSE]; H <- suppressWarnings(suppressMessages(TwoSampleMR::harmonise_data(ref, .lib_fmt(tbl, "outcome"), action = 2))); H[H$mr_keep, , drop = FALSE] }
  d <- data.frame(variant_id = U$key, ea = U$ea, oa = U$oa, stringsAsFactors = FALSE); found <- absent <- integer(K)
  # 2. every exposure at the joint instruments
  prx_on <- !identical(op$proxies, FALSE); prx_rsq <- as.numeric(op$rsq %||% 0.8); prx_maf <- as.numeric(op$maf_threshold %||% 0.3); np <- integer(K); ps <- vector("list", K + 1L)   # Round 128 (A-014): proxies left out, per exposure and for the outcome
  for (k in seq_len(K)) {
    .say(sprintf("Looking up %s at the %d joint instruments on OpenGWAS (exposure %d of %d)", ex[k], nrow(U), k, K), "Each instrument needs its effect on every exposure, including the exposures it was not chosen for.")
    # Round 116 (I-18): a joint instrument missing from an exposure is looked up through a proxy, with the proxy settings of the outcome
    # download (before, exposures were looked up without proxies, which lost e.g. 117 of 227 joint instruments for a HapMap-imputed BMI GWAS)
    raw <- .ogw_do(backend$outcome(U$key, ids[k], prx_on, prx_rsq, prx_maf, jwt))
    np[k] <- if (is.data.frame(raw) && all(c("target_snp.outcome", "SNP") %in% names(raw))) sum(!is.na(raw$target_snp.outcome) & nzchar(raw$target_snp.outcome) & raw$target_snp.outcome != raw$SNP) else 0L
    tx <- .ogw_std(raw); pc <- pal_proxy_check(tx, ds[[k]]$dir, ds[[k]]$recipe$facts$ancestry, rsq = prx_rsq); tx <- pc$d; if (!is.null(pc$out)) { ps[[k]] <- pc$out; np[k] <- np[k] - pc$out$n - as.integer(pc$out$ld$n %||% 0L) }
    absent[k] <- sum(!(d$variant_id %in% tx$key))   # Round 122 (I-437): not found is told apart from left out at alignment
    H <- al(tx); m <- if (is.null(H)) rep(NA_integer_, nrow(d)) else match(d$variant_id, H$SNP); found[k] <- sum(!is.na(m))
    d[[sprintf("beta_x_%d", k)]] <- if (is.null(H)) NA_real_ else H$beta.outcome[m]; d[[sprintf("se_x_%d", k)]] <- if (is.null(H)) NA_real_ else H$se.outcome[m]
    cvx <- ds[[k]]$recipe$scale_conversion; if (!is.null(cvx)) { cv <- scale_to_logodds(d[[sprintf("beta_x_%d", k)]], d[[sprintf("se_x_%d", k)]], as.numeric(cvx$k)); d[[sprintf("beta_x_%d", k)]] <- cv$beta; d[[sprintf("se_x_%d", k)]] <- cv$se }   # Round 119 (I-291): as the library copy was converted
    nn <- if (!is.null(H) && "samplesize.outcome" %in% names(H)) H$samplesize.outcome[m] else rep(NA_real_, nrow(d))
    d[[sprintf("n_x_%d", k)]] <- ifelse(is.finite(nn), nn, suppressWarnings(as.numeric(ds[[k]]$recipe$facts$n %||% NA)))
  }
  # 3. the outcome at the joint instruments
  .say(sprintf("Looking up the outcome %s at the joint instruments%s", ou, if (prx_on) ", with proxies where a variant is missing" else ""), "The outcome is looked up again at all joint instruments, so the exposure an outcome download was made for does not matter.")
  ty <- .ogw_std(.ogw_do(backend$outcome(U$key, oid, !identical(op$proxies, FALSE), as.numeric(op$rsq %||% 0.8), as.numeric(op$maf_threshold %||% 0.3), jwt)))
  if (identical(od$recipe$facts$eaf_fill, "panel") && nrow(ty) && !any(is.finite(ty$eaf))) {   # Round 122 (I-436)
    fq <- ld_panel_freq_cached(od$dir, ty$key, ld_pop_for(od$recipe$facts$ancestry)); i <- match(ty$key, fq$SNP); ea <- toupper(ty$ea); oa <- toupper(ty$oa)
    ty$eaf <- ifelse(!is.na(i) & ea == fq$A1[i] & oa == fq$A2[i], fq$MAF[i], ifelse(!is.na(i) & ea == fq$A2[i] & oa == fq$A1[i], 1 - fq$MAF[i], NA_real_)) }
  pc <- pal_proxy_check(ty, od$dir, od$recipe$facts$ancestry, identical(od$recipe$facts$eaf_fill, "panel"), rsq = prx_rsq); ty <- pc$d; if (!is.null(pc$out)) ps[[K + 1L]] <- pc$out
  H <- al(ty); m <- if (is.null(H)) rep(NA_integer_, nrow(d)) else match(d$variant_id, H$SNP)
  d$beta_y <- if (is.null(H)) NA_real_ else H$beta.outcome[m]; d$se_y <- if (is.null(H)) NA_real_ else H$se.outcome[m]
  cvy <- od$recipe$scale_conversion; if (!is.null(cvy)) { cv <- scale_to_logodds(d$beta_y, d$se_y, as.numeric(cvy$k)); d$beta_y <- cv$beta; d$se_y <- cv$se }   # Round 119 (I-291)
  ny <- if (!is.null(H) && "samplesize.outcome" %in% names(H)) H$samplesize.outcome[m] else rep(NA_real_, nrow(d))
  d$n_y <- ifelse(is.finite(ny), ny, suppressWarnings(as.numeric(od$recipe$facts$n %||% NA)))   # Round 134 (A-199): as for the exposures
  d$mr_keep <- stats::complete.cases(d[, c(sprintf("beta_x_%d", seq_len(K)), sprintf("se_x_%d", seq_len(K)), "beta_y", "se_y")])
  led$found <- found; led$found_outcome <- sum(!is.na(m)); led$final <- sum(d$mr_keep); led$exposure_proxies <- prx_on; led$proxy_rsq <- prx_rsq; led$found_by_proxy <- np
  names(ps) <- c(ex, ou); led$proxy_strand <- Filter(function(o) isTRUE(o$n > 0) || isTRUE(o$unchecked > 0) || !is.null(o$ld), ps)
  led$left_out_by_exposure <- as.list(stats::setNames(nrow(d) - absent - found, ex)); led$missing_outcome <- sum(!(d$variant_id %in% ty$key)); led$left_out_outcome <- nrow(d) - led$missing_outcome - led$found_outcome   # Round 122 (I-437)
  led$missing_by_exposure <- as.list(stats::setNames(absent, ex))   # Round 116 (I-18/I-20): what each exposure lacked, for the Check screen
  # 4. keep it in the Data library
  .say(sprintf("Aligned the alleles of every exposure and the outcome: %d of %d joint instruments have all of them; saved in the Data library", sum(d$mr_keep), nrow(d)), "Effects are aligned to the same allele before they are compared; ambiguous palindromic variants are aligned by allele frequency or dropped.")
  suf <- if (main) substr(sprintf(" with instruments of %s", ex[main]), 1, 45) else if (isTRUE(all.equal(c(r2, kb), c(CHECK_OPTS$mv_r2, CHECK_OPTS$mv_kb)))) "" else sprintf(" r2 %s %s kb", format(r2, scientific = FALSE), format(kb, scientific = FALSE))
  have <- ogw_mv_find(exp_ids, out_id, root, r2, kb, main); if (!is.null(have)) return(list(name = as.character(have), reused = TRUE))   # Round 134 (A-349): another job saved it meanwhile
  nm <- clean_study_name(paste0(substr(sprintf("MV %s on %s", paste(ex, collapse = " + "), ou), 1, 90 - nchar(suf)), suf)); base <- nm; i <- 2L
  while (dir.exists(file.path(library_dir(root), nm))) { nm <- sprintf("%s %d", base, i); i <- i + 1L }
  vc <- values_check(data.frame(beta = d$beta_y, se = d$se_y), identical(od$recipe$facts$kind, "binary"))   # Round 116 (I-21)
  if (length(vc$block)) stop("OpenGWAS returned outcome values at the joint instruments that cannot be right, so the multivariable set was not saved. ", paste(vc$block, collapse = " "), " Choose another copy of the outcome GWAS.", call. = FALSE)
  dest <- lib_partial(file.path(library_dir(root), nm)); on.exit(unlink(dest, recursive = TRUE), add = TRUE)   # Round 134 (A-354): saved in one step
  lib_table_write(d, dest, "standardised")
  rec <- list(trait = nm, role = "multivariable", usable_as_exposure = FALSE, usable_as_outcome = FALSE, usable_in_runs = FALSE,
              facts = list(name = nm, kind = od$recipe$facts$kind %||% "continuous", ancestry = ds[[1]]$recipe$facts$ancestry, n = od$recipe$facts$n),
              original = list(sha256 = digest::digest(d, algo = "sha256")), rows_kept = nrow(d), ledger = led,
              source = list(type = "opengwas_mv", exposure_proxies = prx_on, proxy_strand = TRUE, proxy_ld = TRUE, proxy_no_panel = as.list(unique(unlist(lapply(ps, function(o) c(if (identical(o$checked, FALSE)) o$pop, if (identical(o$ld$checked, FALSE)) o$ld$pop))))), exposures = as.list(ids), exposure_names = as.list(ex), exposure_sha = as.list(unname(vapply(ex, .mv_key, "", root = root))), exposure_scale_key = TRUE,
                            outcome = oid, outcome_name = ou, outcome_sha = .mv_key(ou, root), params = op, clumping = led$clumped_where, joint_clump = if (main) NULL else list(r2 = r2, kb = kb, pop = pop, fallback = isTRUE(led$clump_fallback)), main_key = if (main) .mv_key(ex[main], root) else "", downloaded_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), packages = .ogw_versions()))
  atomic_write_text(file.path(dest, "recipe.json"), jsonlite::toJSON(rec, auto_unbox = TRUE, pretty = TRUE, null = "null"))
  lib_dataset_place(dest, file.path(library_dir(root), nm))
  list(name = nm, reused = FALSE, ledger = led)
}
#' The multivariable input from a prepared OpenGWAS set (the same structure as library_mv_input()).
ogw_mv_input <- function(exp_ids, out_id, root = studies_root()) {
  nm <- ogw_mv_find(exp_ids, out_id, root)
  if (is.null(nm)) stop("The multivariable data for these OpenGWAS downloads is not prepared yet. Open the Check step again to prepare it.", call. = FALSE)
  s <- library_dataset(nm, root); d <- s$data; ex <- sub("^lib:", "", unlist(exp_ids)); od <- library_dataset(sub("^lib:", "", out_id), root)
  pm <- attr(nm, "perm"); if (!is.null(pm) && !identical(pm, seq_along(pm))) { cols <- c("beta_x_%d", "se_x_%d", "n_x_%d"); o <- d   # Round 116 (I-37): the stored set in the requested exposure order
    for (k in seq_along(pm)) for (cc in cols) if (sprintf(cc, pm[k]) %in% names(o)) d[[sprintf(cc, k)]] <- o[[sprintf(cc, pm[k])]] }
  ds <- lapply(ex, function(e) library_dataset(e, root))
  list(exposure_label = paste(ex, collapse = " + "), outcome_label = od$recipe$trait, simulated = FALSE, gpop_x = .gwas_pop(ds[[1]]$recipe), gpop_y = .gwas_pop(od$recipe), anc_x = ds[[1]]$recipe$facts$ancestry %||% "?", anc_y = od$recipe$facts$ancestry %||% "?",
       exposure_labels = ex, ledger = list(mv = s$recipe$ledger), from_opengwas = TRUE,
       input = list(kind = "multi_iv", data = d, exposure_id = paste(unlist(exp_ids), collapse = "|"), outcome_id = out_id,
                    outcome_scale = .eff_scale(od$recipe, sub("^lib:", "", out_id), root), exposure_scale = "beta"))   # Round 120 (I-421)
}

# ---- Round 72e: which variants drive the heterogeneity of an MVMR pair -------------------------------------------------------------
#' Each variant's contribution to Cochran's Q of MVMR-IVW, (by - sum_k b_k bx_k)^2 / se_y^2 with the fitted direct effects, and whether
#' MVMR-Lasso left it out as pleiotropic. Read from the pair's own analysis data and result tables.
mv_review <- function(h, folder) {
  pd <- file.path(h$dir, "03_pairs", folder)
  d <- read_analysis_data(pd, "mvivw"); if (is.null(d)) stop("The analysis data of MVMR-IVW is missing."); d <- d[d$mr_keep %in% c(TRUE, "TRUE"), , drop = FALSE]
  e <- utils::read.csv(file.path(pd, "04_tables", "mvivw_estimates.csv"), stringsAsFactors = FALSE); b <- as.numeric(e$estimate[e$estimand == "direct_effect"])
  K <- length(b); fit <- as.numeric(as.matrix(d[, sprintf("beta_x_%d", seq_len(K)), drop = FALSE]) %*% b)
  q <- (d$beta_y - fit)^2 / d$se_y^2
  lf <- file.path(pd, "04_tables", "mvlasso_diagnostics.csv"); flag <- character()
  if (file.exists(lf)) { g <- utils::read.csv(lf, stringsAsFactors = FALSE); x <- g$note[g$name == "mv_lasso_excluded"]; if (length(x) && !is.na(x[1]) && nzchar(x[1])) flag <- strsplit(x[1], ";", fixed = TRUE)[[1]] }
  o <- order(-q)
  list(q_total = sum(q), df = nrow(d) - K, n = nrow(d),
       rows = data.frame(variant_id = d$variant_id[o], q = q[o], share = q[o] / sum(q), lasso = d$variant_id[o] %in% flag, stringsAsFactors = FALSE),
       lasso = flag)
}

# ---- Round 116 (I-1, I-2): sample overlap between the exposure GWAS of a multivariable model ------------------------------------
# The Check screen asks, for every pair of exposures, whether their GWAS share participants: "none" (different cohorts) or "some".
# "none" means a correlation of 0. "some" means the correlation between the variant-exposure association estimates is calculated
# from the complete summary statistics of both exposures: the LD score regression cross-trait intercept [Bulik-Sullivan 2015a] when
# LDSC can run (GenomicSEM and LD scores installed), otherwise the correlation of the z-scores of null variants (P > 0.5 in both).
# Both are reported when both are available. The value enters MVMR as mv_r_i_j (covariance = r x SE_i x SE_j, as phenocov_mvmr).
MV_OVL_ANSWERS <- c("none", "some", "zero", "known")   # Round 118 (I-98): shared but not estimated (0), or a known value
#' Round 120 (I-413): the two exposures of a pair in byte order (method "radix", the order of the app's own sort), whatever the locale of
#' the R process: the app, a background job and another system could put two names in a different order, so an answer was saved under a
#' key that the validation did not find. Answers saved under a locale's order are found again by mv_overlap_get.
.mvo_key <- function(a, b) paste(sort(as.character(c(a, b)), method = "radix"), collapse = " & ")
mv_overlap_get <- function(h) { x <- tryCatch(ui_state_get(h$con, "mv_overlap"), error = function(e) NULL); if (!is.list(x) || !length(x)) return(list())
  out <- list()
  for (k in names(x)) { e <- x[[k]]; if (!is.list(e) || is.null(e$a) || is.null(e$b)) { if (is.null(out[[k]])) out[[k]] <- e; next }
    ab <- sort(as.character(c(e$a, e$b)), method = "radix"); e$a <- ab[1]; e$b <- ab[2]; kk <- .mvo_key(ab[1], ab[2]); o <- out[[kk]]
    if (is.null(o) || as.character(e$saved_at %||% "") >= as.character(o$saved_at %||% "")) out[[kk]] <- e }
  out }
.mvo_write <- function(h, ov) {
  rel <- "01_study_plan/exposure_overlap.json"; dir.create(file.path(h$dir, "01_study_plan"), recursive = TRUE, showWarnings = FALSE)
  atomic_write_text(file.path(h$dir, rel), jsonlite::toJSON(unname(ov), auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA))
  manifest_register(h$dir, rel, role = "exposure_overlap"); ui_state_set(h$con, "mv_overlap", ov); invisible(ov)
}
mv_overlap_set <- function(h, a, b, answer, r = NULL, r_note = NULL, note = NULL) {
  a <- as.character(a %||% ""); b <- as.character(b %||% "")
  if (!nzchar(a) || !nzchar(b) || identical(a, b)) stop("The pair of exposures is missing.")
  if (!(answer %in% MV_OVL_ANSWERS)) stop("Choose one of: No, different cohorts; Yes, some people are in both; Yes, but do not estimate it; or I know the correlation.")
  if (answer == "known") { r <- suppressWarnings(as.numeric(r)); if (length(r) != 1L || !is.finite(r) || abs(r) >= 1) stop("Type the correlation as a number between -1 and 1.") }
  ov <- mv_overlap_get(h); k <- .mvo_key(a, b); old <- ov[[k]] %||% list(); ab <- sort(c(a, b), method = "radix")
  e <- list(a = ab[1], b = ab[2], answer = answer, saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  if (answer == "some" && identical(old$answer, "some")) e <- utils::modifyList(old, e)   # a correlation already calculated is kept
  pr <- mv_overlap_prior(h, a, b); if (.ovl_conflict(pr, answer)) { nt <- trimws(substr(gsub("[[:cntrl:]]+", " ", as.character(note %||% "")), 1, 500))   # Round 118 (I-106)
    if (!nzchar(nt)) stop(sprintf("This differs from your answer on the Check step (%s). Say why in the note, or keep the same answer.", .ovl_say(pr)))
    e$note <- nt; e$differs_from <- pr }
  if (answer == "known") { dr <- suppressWarnings(as.numeric(if (identical(old$answer, "some")) old$r else old$r_data)); if (length(dr) == 1L && is.finite(dr)) { e$r_data <- dr; if (abs(dr) >= 0.05 && abs(r) >= 0.05 && sign(dr) != sign(r)) e$r_warn <- sprintf("The sign differs from the correlation calculated from the two datasets (%.2f). The sign must follow the coding of both traits as in the datasets.", dr) } }   # Round 134 (A-246)
  if (answer == "known") { e$r <- r; e$r_source <- sprintf("known value entered by the analyst%s", if (nzchar(trimws(r_note %||% ""))) paste0(" (", trimws(substr(r_note, 1, 300)), ")") else "") }
  ov[[k]] <- e; .mvo_write(h, ov)
}
#' Round 118 (I-106): the sample-overlap answer already given on the Check step for the same two GWAS (as an exposure-outcome pair,
#' either direction), so the multivariable question starts from it; and every place where the two kinds of answer disagree.
mv_overlap_prior <- function(h, a, b) { ov <- tryCatch(overlap_get(h), error = function(e) list()); x <- ov[[overlap_key(a, b)]] %||% ov[[overlap_key(b, a)]]
  if (is.null(x)) NULL else as.character(x$answer) }
mv_overlap_priors <- function(h, pairs) { out <- list(); for (pr in pairs %||% list()) { pr <- unlist(pr); if (length(pr) < 2) next; v <- mv_overlap_prior(h, pr[1], pr[2]); if (!is.null(v)) out[[.mvo_key(pr[1], pr[2])]] <- v }; out }
.ovl_conflict <- function(prior, answer) !is.null(prior) && ((identical(prior, "some") && identical(answer, "none")) || (identical(prior, "none") && answer %in% c("some", "zero", "known")))
.ovl_say <- function(a) switch(a %||% "", some = "some people are in both", none = "different cohorts", unknown = "not known", a %||% "")
overlap_conflicts <- function(h, name = function(id) sub("^lib:", "", id)) {
  mv <- tryCatch(mv_overlap_get(h), error = function(e) list()); out <- character()
  for (e in mv) { pr <- mv_overlap_prior(h, e$a, e$b); if (.ovl_conflict(pr, e$answer)) out <- c(out, sprintf("The sample-overlap answers for %s and %s disagree: \"%s\" on the Check step, \"%s\" for the multivariable model%s.",
    name(e$a), name(e$b), .ovl_say(pr), switch(e$answer, none = "different cohorts", some = "some people are in both", zero = "shared, correlation not estimated (0)", known = "known correlation", e$answer), if (nzchar(e$note %||% "")) sprintf(" (note: %s)", e$note) else "")) }
  out
}
#' The pairs of exposures a model needs answers for, and what is missing.
mv_overlap_pairs <- function(ids) { ids <- unique(unlist(ids)); if (length(ids) < 2) return(list())
  unlist(lapply(seq_len(length(ids) - 1), function(i) lapply((i + 1):length(ids), function(j) c(ids[i], ids[j]))), recursive = FALSE) }

# Correlation of z-scores in a bivariate normal truncated to |z1| < c and |z2| < c (selection on P > 0.5 in both), by quadrature.
.trunc_cor <- function(rho, cc = stats::qnorm(0.75), n = 241L) {
  g <- seq(-cc, cc, length.out = n); X <- matrix(g, n, n); Y <- t(X)
  d <- exp(-(X^2 - 2 * rho * X * Y + Y^2) / (2 * (1 - rho^2))); d <- d / sum(d)
  mx <- sum(d * X); my <- sum(d * Y); (sum(d * X * Y) - mx * my) / sqrt((sum(d * X^2) - mx^2) * (sum(d * Y^2) - my^2))
}
.untrunc <- function(r, cc = stats::qnorm(0.75)) { if (!is.finite(r)) return(NA_real_); r <- max(min(r, 0.97), -0.97)
  lo <- -0.995; hi <- 0.995; f <- function(x) .trunc_cor(x, cc) - r; if (f(lo) >= 0) return(lo); if (f(hi) <= 0) return(hi); stats::uniroot(f, c(lo, hi), tol = 1e-6)$root }

#' Null-variant correlation of two complete GWAS: variants matched by rsID with the same two alleles (strand-ambiguous ones left out),
#' z = beta / SE signed for the same allele, kept when P > 0.5 in both; the sample correlation is corrected for that selection
#' (truncated bivariate normal) and its standard error comes from a block jackknife over 200 blocks of adjacent variants (which
#' allows for linkage disequilibrium between neighbouring variants).
mv_corr_nullz <- function(d1, d2, pmin = 0.5, blocks = 200L) {
  if (!all(c("snp", "ea", "oa", "beta", "se") %in% names(d1)) || !all(c("snp", "ea", "oa", "beta", "se") %in% names(d2))) stop("Both datasets need rsIDs, alleles, effects and standard errors.")
  i <- match(d1$snp, d2$snp); k <- !is.na(i); a <- d1[k, , drop = FALSE]; b <- d2[i[k], , drop = FALSE]
  up <- function(x) toupper(as.character(x)); same <- up(a$ea) == up(b$ea) & up(a$oa) == up(b$oa); swap <- up(a$ea) == up(b$oa) & up(a$oa) == up(b$ea)
  pal <- paste0(up(a$ea), up(a$oa)) %in% c("AT", "TA", "CG", "GC"); k <- (same | swap) & !pal
  z1 <- a$beta[k] / a$se[k]; z2 <- ifelse(swap[k], -1, 1) * b$beta[k] / b$se[k]; a <- a[k, , drop = FALSE]
  cc <- stats::qnorm(1 - pmin / 2); keep <- is.finite(z1) & is.finite(z2) & abs(z1) < cc & abs(z2) < cc
  z1 <- z1[keep]; z2 <- z2[keep]; a <- a[keep, , drop = FALSE]; n <- length(z1)
  if (n < 10000L) stop(sprintf("Only %s variants with P > %s in both datasets; the correlation needs complete summary statistics (at least 10,000 such variants).", format(n, big.mark = ","), pmin))
  if (all(c("chr", "pos") %in% names(a))) { o <- order(suppressWarnings(as.integer(sub("^chr", "", a$chr))), suppressWarnings(as.numeric(a$pos)), na.last = TRUE); z1 <- z1[o]; z2 <- z2[o] }
  est <- function(x, y) .untrunc(stats::cor(x, y), cc); r <- est(z1, z2)
  bl <- cut(seq_len(n), blocks, labels = FALSE); rb <- vapply(seq_len(blocks), function(j) est(z1[bl != j], z2[bl != j]), 0)
  list(r = r, se = sqrt((blocks - 1) / blocks * sum((rb - mean(rb))^2)), n = n, r_raw = stats::cor(z1, z2), pmin = pmin)
}

#' Calculate the correlation for one pair of exposures (both with complete summary statistics in the Data library) and save it.
mv_corr_compute <- function(h, a, b, root = studies_root(), ldsc_dir = ldsc_ref_dir(), accept = NULL) {
  ov <- mv_overlap_get(h); k <- .mvo_key(a, b); e <- ov[[k]]
  if (is.null(e) || !identical(e$answer, "some")) stop("Answer Yes, some people are in both, first.")
  ids <- full_gwas_ids(c(e$a, e$b), root); st <- full_gwas_status(e$a, e$b, root)
  if (!isTRUE(st$ok)) stop("The complete summary statistics of both exposures are needed; download or import them first.")
  ds <- lapply(ids, function(i) library_dataset(sub("^lib:", "", i), root))
  rows <- vapply(ds, function(x) as.numeric(x$recipe$rows_kept %||% nrow(x$data)), 0)
  if (exists("mem_check")) { mc <- mem_check(FULLGWAS_MEM(sum(rows)), "the correlation between the exposures"); if (!isTRUE(mc$ok)) stop(mc$msg, call. = FALSE) }
  nz <- mv_corr_nullz(ds[[1]]$data, ds[[2]]$data)
  out <- list(nullz_r = nz$r, nullz_se = nz$se, nullz_n = nz$n, nullz_r_raw = nz$r_raw)
  lw <- tryCatch({
    if (!requireNamespace("GenomicSEM", quietly = TRUE)) stop("GenomicSEM is not installed in this runtime")
    nm <- vapply(ds, function(x) x$recipe$trait %||% "", "")
    p <- list(ex = e$a, out = e$b, exName = nm[1], outName = nm[2], folder = sprintf("XX_%s__%s", slugify(nm[1], 25L), slugify(nm[2], 25L)))
    res <- ldsc_pair_run(h, p, NULL, root = root, dir = ldsc_dir, accept = accept)   # Round 116 (I-41): the panel and tick from the overlap window
    ci <- res[res$quantity == "cross_trait_intercept", , drop = FALSE][1, ]
    list(ldsc_r = ci$estimate, ldsc_se = ci$se, ldsc_snps = res$snps[1], ldsc_folder = p$folder)
  }, error = function(err) list(ldsc_why = conditionMessage(err)))
  out <- c(out, lw)
  use_ldsc <- is.finite(out$ldsc_r %||% NA_real_)
  out$r <- round(max(min(if (use_ldsc) out$ldsc_r else out$nullz_r, 0.99), -0.99), 4)
  out$r_source <- if (use_ldsc) "LD score regression cross-trait intercept" else "correlation of null-variant z-scores (P > 0.5 in both)"
  out$computed_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); out$datasets <- as.list(sub("^lib:", "", ids))
  ov[[k]] <- utils::modifyList(e, out); .mvo_write(h, ov); ov[[k]]
}

#' The correlations a multivariable model runs with: answered "none" -> 0; "some" -> the calculated value; not answered (studies
#' from before Round 116) -> the value typed in the method settings, marked as entered by hand. Stops when the matrix is not valid.
mv_corr_params <- function(h, ids, prm) {
  ids <- unlist(ids); K <- length(ids); if (K < 2) return(prm); ov <- mv_overlap_get(h); src <- character(); R <- diag(K)
  for (i in seq_len(K - 1)) for (j in (i + 1):K) { key <- sprintf("mv_r_%d_%d", i, j); e <- ov[[.mvo_key(ids[i], ids[j])]]
    hand <- suppressWarnings(as.numeric(prm[[key]] %||% 0)); if (!is.finite(hand)) hand <- 0
    v <- if (is.null(e)) hand else if (e$answer %in% c("none", "zero")) 0 else if (is.finite(as.numeric(e$r %||% NA))) as.numeric(e$r) else hand
    s <- if (is.null(e)) (if (hand != 0) "entered by hand" else "not answered, taken as 0") else if (identical(e$answer, "none")) "different cohorts, 0" else if (identical(e$answer, "zero")) "shared participants, not estimated, set to 0" else if (is.finite(as.numeric(e$r %||% NA))) e$r_source else if (hand != 0) "entered by hand" else "not calculated, taken as 0"
    prm[[key]] <- v; R[i, j] <- R[j, i] <- v; src <- c(src, sprintf("%d-%d: %s", i, j, s)) }
  if (min(eigen(R, symmetric = TRUE, only.values = TRUE)$values) <= 1e-8) stop("The correlations between the exposures do not form a valid correlation matrix (it is not positive definite). Check the sample overlap answers on the Check screen.", call. = FALSE)
  attr(prm, "mv_r_source") <- paste(src, collapse = "; "); prm
}
#' Text of where each correlation came from, for the report (exposure order of the model).
mv_corr_source <- function(h, ids) { ids <- unlist(ids); if (length(ids) < 2 || is.null(h)) return(""); r <- tryCatch(mv_corr_params(h, ids, list()), error = function(e) NULL); if (is.null(r)) "" else attr(r, "mv_r_source") %||% "" }
