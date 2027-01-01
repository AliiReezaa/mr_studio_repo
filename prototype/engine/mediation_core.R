# ---- Round 57: Mendelian randomization for mediation (Carter et al. 2021, Eur J Epidemiol 36:465-478, PMID 33961203) ----------------
# A mediation study is a set of ordinary pairs, each run, saved and replayed like any other:
#   total   exposure X on outcome Y (univariable)                        -> total effect
#   xm      X on mediator M_j (univariable, X's instruments)             -> a_j
#   direct  MVMR of X and M_j on Y                                       -> direct effect of X (d_j) and effect of M_j given X (b_j)
#   joint   MVMR of X and all mediators on Y (only with 2+ mediators)    -> direct effect of X not through any of them
# The mediation script (04_across_pairs/mediation/mediation.R) reads their estimate tables and computes the indirect effect by the
# product of coefficients (two-step MR: a_j x b_j) and by the difference in coefficients (total - direct), and the proportion
# mediated, with delta-method standard errors, as for summary data (Carter et al. 2019 BMJ 365:l1855; Carter et al. 2021).

#' Simulated mediation world: X and every mediator have 50 instruments each; each mediator depends on X (DEMO_MED_A), and Y depends on
#' X directly (DEMO_EFFECT[X, Y]) and on each mediator (DEMO_EFFECT[M, Y]). So the total effect is d + sum_j a b_j, and the demo shows a
#' known proportion mediated. Mediators are taken from the simulated exposures.
DEMO_MED_A <- 0.4
demo_mediation_world <- function(x, ms, y) {
  tr <- c(x, sort(unique(ms))); ei <- match(tr, DEMO_EXPOSURES$id); oi <- match(y, DEMO_OUTCOMES$id)
  if (anyNA(ei) || is.na(oi)) stop("Unknown demo trait.", call. = FALSE)
  if (anyDuplicated(tr)) stop("The mediator must differ from the exposure.", call. = FALSE)
  K <- length(tr); m <- 50L; n <- K * m; grp <- rep(seq_len(K), each = m)
  set.seed(.seed_of(paste(c("med", tr, y), collapse = "|")))
  own <- runif(n, 0.05, 0.15) * sample(c(-1, 1), n, replace = TRUE)   # strong instruments and a precise outcome, so the demo sits near its truth
  B <- matrix(0, n, K); B[, 1] <- ifelse(grp == 1L, own, 0)
  if (K > 1) for (j in 2:K) B[, j] <- ifelse(grp == j, own, 0) + DEMO_MED_A * B[, 1]
  S <- matrix(runif(n * K, 0.004, 0.009), n, K); Bo <- B + matrix(rnorm(n * K, 0, S), n, K)
  sy <- runif(n, 0.005, 0.012); eff <- DEMO_EFFECT[cbind(tr, rep(y, K))]
  by <- as.vector(B %*% eff) + rnorm(n, 0, 0.002) + rnorm(n, 0, sy)
  list(traits = tr, names = DEMO_EXPOSURES$name[ei], n_x = DEMO_EXPOSURES$n[ei], n_y = DEMO_OUTCOMES$n[oi], y_name = DEMO_OUTCOMES$name[oi],
       B = round(Bo, 6), S = round(S, 6), by = round(by, 6), sy = round(sy, 6), grp = grp, ids = sprintf("demo:%d:T:C", 300000L + seq_len(n)),
       truth = list(direct = eff[1], a = DEMO_MED_A, b = eff[-1], total = eff[1] + DEMO_MED_A * sum(eff[-1])))
}
.demo_uni <- function(w, rows, bx, sx, by, sy, nx, ny, xl, yl, xid, yid) {
  d <- data.frame(variant_id = w$ids[rows], ea = "T", oa = "C", beta_x = bx, se_x = sx, eaf_x = 0.3, beta_y = by, se_y = sy, eaf_y = 0.3,
                  p_x = signif(2 * pnorm(-abs(bx / sx)), 6), p_y = signif(2 * pnorm(-abs(by / sy)), 6), n_x = nx, n_y = ny, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  list(exposure_label = xl, outcome_label = yl, simulated = TRUE, anc_x = "EUR", anc_y = "EUR", ledger = NULL,
       input = list(kind = "pair_iv", data = d, exposure_id = paste0("demo:", xid), outcome_id = paste0("demo:", yid), outcome_scale = "beta", exposure_scale = "beta"))
}
#' The input of one pair of a mediation study. med = list(role, x, ms (all mediators), y, m (this pair's mediator)).
mediation_pair_input <- function(med, pthr = 5e-8) {
  role <- med$role; x <- med$x; y <- med$y; ms <- unlist(med$ms); m <- med$m
  if (!role %in% c("total", "xm", "direct", "joint")) stop("Unknown mediation step.", call. = FALSE)
  lib <- startsWith(c(x, ms, y), "lib:")
  if (length(unique(lib)) > 1) stop("Simulated traits cannot be mixed with imported ones. Choose only simulated or only imported datasets.", call. = FALSE)
  # Round 72c: with OpenGWAS downloads a mediator is used in two forms, prepared by mediation_prepare(): looked up at the exposure's
  # instruments (exposure -> mediator) and as its own instruments (the multivariable steps). m and ms stay the labels the steps are matched by.
  m_out <- med$m_out %||% m; m_inst <- med$m_inst %||% m; ms_inst <- unlist(med$ms_inst) %||% ms
  if (all(lib)) return(switch(role, total = pair_input(x, med$y_tot %||% y, pthr), xm = pair_input(x, m_out, pthr),
                              direct = mv_pair_input(c(x, m_inst), y, pthr), joint = mv_pair_input(c(x, ms_inst), y, pthr)))
  w <- demo_mediation_world(x, ms, y); K <- length(w$traits); j <- match(m, w$traits)
  if (role == "total") return(.demo_uni(w, w$grp == 1L, w$B[w$grp == 1L, 1], w$S[w$grp == 1L, 1], w$by[w$grp == 1L], w$sy[w$grp == 1L], w$n_x[1], w$n_y, w$names[1], w$y_name, x, y))
  if (role == "xm") { r <- w$grp == 1L; return(.demo_uni(w, r, w$B[r, 1], w$S[r, 1], w$B[r, j], w$S[r, j], w$n_x[1], w$n_x[j], w$names[1], w$names[j], x, m)) }
  ks <- if (role == "direct") c(1L, j) else seq_len(K); r <- w$grp %in% ks
  d <- data.frame(variant_id = w$ids[r], ea = "T", oa = "C", stringsAsFactors = FALSE)
  for (i in seq_along(ks)) { d[[sprintf("beta_x_%d", i)]] <- w$B[r, ks[i]]; d[[sprintf("se_x_%d", i)]] <- w$S[r, ks[i]]; d[[sprintf("n_x_%d", i)]] <- w$n_x[ks[i]] }
  d$beta_y <- w$by[r]; d$se_y <- w$sy[r]; d$n_y <- w$n_y; d$mr_keep <- TRUE
  list(exposure_label = paste(w$names[ks], collapse = " + "), outcome_label = w$y_name, simulated = TRUE, anc_x = "EUR", anc_y = "EUR", exposure_labels = w$names[ks],
       ledger = list(mv = list(exposures = w$names[ks], own = rep(50L, length(ks)), union = sum(r), clumped = sum(r), final = sum(r))),
       input = list(kind = "multi_iv", data = d, exposure_id = paste(paste0("demo:", w$traits[ks]), collapse = "|"), outcome_id = paste0("demo:", y), outcome_scale = "beta", exposure_scale = "beta"))
}

#' Lines of the mediation script. spec: x_id, y_id, x_label, y_label, scale, ci_level, uni_method, total (folder), mediators = list of
#' list(id, label, xm (folder), direct (folder)), joint (folder or NULL).
mediation_script <- function(spec) {
  q <- function(s) encodeString(s, quote = "\"")
  med_rows <- vapply(spec$mediators, function(m) sprintf("  list(id = %s, label = %s, xm = %s, direct = %s)", q(m$id), q(m$label), q(m$xm), q(m$direct)), "")
  c("# MR Studio: mediation analysis by Mendelian randomization (Carter et al. 2021, Eur J Epidemiol 36:465-478; Carter et al. 2019, BMJ 365:l1855).",
    "# Reads the estimate tables of the pairs below and writes 04_across_pairs/mediation/mediation_results.csv. It finds the study folder (the one",
    "# that holds 03_pairs) itself, so it runs from the study folder, from its own folder, or with Source in RStudio.",
    "# Product of coefficients (two-step MR): indirect = a x b, with a the effect of the exposure on the mediator (univariable) and b the effect of",
    "# the mediator on the outcome given the exposure (MVMR-IVW). Difference in coefficients: indirect = total - direct, with the direct effect from",
    "# the same MVMR. Proportion mediated = indirect / total. Delta-method standard errors, treating the estimates as independent, as for summary data.",
    "here <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) getwd())",
    "for (d in c(\".\", here, file.path(here, \"..\"), file.path(here, \"..\", \"..\"))) if (dir.exists(file.path(d, \"03_pairs\"))) { setwd(d); break }",
    "if (!dir.exists(\"03_pairs\")) stop(\"The study folder (the one that holds 03_pairs) was not found. Run this script from the study folder.\")",
    "# ---- Settings ----",
    sprintf("EXPOSURE_ID <- %s   # %s", q(spec$x_id), spec$x_label), sprintf("OUTCOME_ID <- %s   # %s", q(spec$y_id), spec$y_label), sprintf("SCALE <- %s", q(spec$scale)),
    sprintf("CI_LEVEL <- %s", format(spec$ci_level)), sprintf("UNI_METHOD <- %s   # univariable method for the total effect and the exposure-mediator effect", q(spec$uni_method)),
    sprintf("TOTAL <- %s   # pair folder: exposure on outcome", q(spec$total)), "MEDIATORS <- list(", paste(med_rows, collapse = ",\n"), ")",
    sprintf("JOINT <- %s   # pair folder: MVMR of the exposure and all mediators (NULL with one mediator)", if (is.null(spec$joint)) "NULL" else q(spec$joint)),
    "# ---- Analysis ----",
    "one <- function(folder, method, estimand, exposure = NULL) {",
    "  e <- utils::read.csv(file.path(\"03_pairs\", folder, \"04_tables\", paste0(method, \"_estimates.csv\")), stringsAsFactors = FALSE)",
    "  e <- e[e$estimand == estimand, , drop = FALSE]; if (!is.null(exposure)) e <- e[e$exposure_id == exposure, , drop = FALSE]",
    "  if (nrow(e) != 1L) stop(sprintf(\"Expected one %s estimate of %s in %s.\", estimand, method, folder), call. = FALSE)",
    "  r <- c(b = e$estimate, se = e$se); attr(r, \"scale\") <- e$scale; r }",
    "z <- stats::qnorm(1 - (1 - CI_LEVEL) / 2)",
    "row <- function(mediator, method, quantity, est, se, scale = SCALE) data.frame(mediator = mediator, method = method, quantity = quantity, estimate = est, se = se,",
    "  ci_lower = est - z * se, ci_upper = est + z * se, p = 2 * stats::pnorm(-abs(est / se)), scale = scale, stringsAsFactors = FALSE)",
    "tt <- one(TOTAL, UNI_METHOD, \"causal_effect\")",
    "out <- row(\"(none)\", \"univariable\", \"total\", tt[[\"b\"]], tt[[\"se\"]])",
    "for (m in MEDIATORS) {",
    "  a <- one(m$xm, UNI_METHOD, \"causal_effect\"); dd <- one(m$direct, \"mvivw\", \"direct_effect\", EXPOSURE_ID); b <- one(m$direct, \"mvivw\", \"direct_effect\", m$id)",
    "  ip <- a[[\"b\"]] * b[[\"b\"]]; sp <- sqrt(a[[\"b\"]]^2 * b[[\"se\"]]^2 + b[[\"b\"]]^2 * a[[\"se\"]]^2)   # product of coefficients (Sobel)",
    "  id <- tt[[\"b\"]] - dd[[\"b\"]]; sd <- sqrt(tt[[\"se\"]]^2 + dd[[\"se\"]]^2)                       # difference in coefficients",
    "  pp <- ip / tt[[\"b\"]]; spp <- abs(pp) * sqrt((a[[\"se\"]] / a[[\"b\"]])^2 + (b[[\"se\"]] / b[[\"b\"]])^2 + (tt[[\"se\"]] / tt[[\"b\"]])^2)",
    "  pd <- 1 - dd[[\"b\"]] / tt[[\"b\"]]; spd <- abs(dd[[\"b\"]] / tt[[\"b\"]]) * sqrt((dd[[\"se\"]] / dd[[\"b\"]])^2 + (tt[[\"se\"]] / tt[[\"b\"]])^2)",
    "  out <- rbind(out, row(m$label, \"two-step\", \"exposure on mediator\", a[[\"b\"]], a[[\"se\"]], if (length(attr(a, \"scale\"))) attr(a, \"scale\") else \"beta\"), row(m$label, \"two-step\", \"mediator on outcome given exposure\", b[[\"b\"]], b[[\"se\"]]),",
    "    row(m$label, \"MVMR\", \"direct\", dd[[\"b\"]], dd[[\"se\"]]), row(m$label, \"product\", \"indirect\", ip, sp), row(m$label, \"difference\", \"indirect\", id, sd),",
    "    row(m$label, \"product\", \"proportion mediated\", pp, spp, \"proportion\"), row(m$label, \"difference\", \"proportion mediated\", pd, spd, \"proportion\"))",
    "  # sensitivity: exposure on mediator by the weighted median, robust to invalid instruments (only when that leg ran the weighted median)",
    "  aw <- if (file.exists(file.path(\"03_pairs\", m$xm, \"04_tables\", \"wm_estimates.csv\"))) tryCatch(one(m$xm, \"wm\", \"causal_effect\"), error = function(e) NULL) else NULL",
    "  if (!is.null(aw)) { iw <- aw[[\"b\"]] * b[[\"b\"]]; sw <- sqrt(aw[[\"b\"]]^2 * b[[\"se\"]]^2 + b[[\"b\"]]^2 * aw[[\"se\"]]^2)",
    "    out <- rbind(out, row(m$label, \"two-step (weighted median)\", \"exposure on mediator\", aw[[\"b\"]], aw[[\"se\"]], if (length(attr(aw, \"scale\"))) attr(aw, \"scale\") else \"beta\"), row(m$label, \"product (weighted median)\", \"indirect\", iw, sw)) }",
    "}",
    "if (!is.null(JOINT)) {   # all mediators together: difference in coefficients only (the product method does not combine mediators that affect each other)",
    "  dj <- one(JOINT, \"mvivw\", \"direct_effect\", EXPOSURE_ID); ij <- tt[[\"b\"]] - dj[[\"b\"]]; sj <- sqrt(tt[[\"se\"]]^2 + dj[[\"se\"]]^2)",
    "  pj <- 1 - dj[[\"b\"]] / tt[[\"b\"]]; spj <- abs(dj[[\"b\"]] / tt[[\"b\"]]) * sqrt((dj[[\"se\"]] / dj[[\"b\"]])^2 + (tt[[\"se\"]] / tt[[\"b\"]])^2)",
    "  out <- rbind(out, row(\"(all together)\", \"MVMR\", \"direct\", dj[[\"b\"]], dj[[\"se\"]]), row(\"(all together)\", \"difference\", \"indirect\", ij, sj),",
    "    row(\"(all together)\", \"difference\", \"proportion mediated\", pj, spj, \"proportion\"))",
    "}",
    "dir.create(file.path(\"04_across_pairs\", \"mediation\"), recursive = TRUE, showWarnings = FALSE)",
    "utils::write.csv(out, file.path(\"04_across_pairs\", \"mediation\", \"mediation_results.csv\"), row.names = FALSE)",
    "out")
}

#' Write and run the mediation script for a study. pairs: the study's pair records (with med and folder). Returns the results table, or
#' NULL when a step has not run yet. The table is what the script writes, so the app shows exactly what the script reproduces.
mediation_run <- function(h, pairs, ci_level = NULL, uni_method = "ivw_mre") {
  med <- Filter(function(p) !is.null(p$med) && !is.null(p$folder), pairs); if (!length(med)) return(NULL)
  role <- function(r, m = NULL) Filter(function(p) identical(p$med$role, r) && (is.null(m) || identical(p$med$m, m)), med)
  tot <- role("total"); if (!length(tot)) return(NULL); f0 <- tot[[1]]$med; ms <- unlist(f0$ms)
  mm <- lapply(ms, function(m) { a <- role("xm", m); d <- role("direct", m); if (!length(a) || !length(d)) return(NULL)
    xs <- strsplit(.mv_ids(h, d[[1]]$folder), "|", fixed = TRUE)[[1]]
    lb <- if (startsWith(m, "lib:")) m else ds_lib_id(xs[2])   # Round 136 (A-490): the dataset that was used; two datasets made from files of the same name have the same source ID
    list(id = xs[2], lib = lb, label = ds_label(lb, (unlist(d[[1]]$exNames) %||% xs)[2]), xm = a[[1]]$folder, direct = d[[1]]$folder) })   # Round 119 (I-121): dataset trait and ID
  if (any(vapply(mm, is.null, TRUE))) return(NULL)
  jt <- role("joint"); x_id <- strsplit(.mv_ids(h, mm[[1]]$direct), "|", fixed = TRUE)[[1]][1]
  te <- tryCatch(.est_df(pair_payload(h$dir, tot[[1]]$folder)), error = function(e) NULL); sc <- te$scale[1] %||% "beta"
  # Round 131 (A-027): the level the steps ran with (that of the total effect), so reopening the study or building the package keeps it
  if (is.null(ci_level)) { ci_level <- suppressWarnings(as.numeric(te$ci_level[1] %||% 0.95)); if (!length(ci_level) || !is.finite(ci_level)) ci_level <- 0.95 }
  # Round 119 (I-296): every step must have run on the same scale of each dataset; a conversion to log odds ratios between runs would
  # combine two scales, so the analysis stops and says which pairs to run again. Results from a scale changed since are marked.
  fo <- unique(c(vapply(c(tot, med), `[[`, "", "folder"))); st <- pairs_scale_state(h$dir, fo)
  if (length(st$mixed)) stop(sprintf("The pairs of this mediation ran on different scales of %s: it was converted to log odds ratios (or the conversion was undone) between their runs. Run all the pairs of the mediation again, then combine them.", paste(st$mixed, collapse = " and ")), call. = FALSE)
  spec <- list(x_id = x_id, y_id = ds_run_side("", f0$y)$id, x_lib = as.character(unlist(tot[[1]]$ex))[1], y_lib = as.character(unlist(tot[[1]]$out))[1], x_label = ds_label(tot[[1]]$ex, tot[[1]]$exName), y_label = ds_label(tot[[1]]$out, tot[[1]]$outName), scale = sc %||% "beta", ci_level = ci_level, uni_method = uni_method,
               total = tot[[1]]$folder, mediators = mm, joint = if (length(jt) && length(ms) > 1) jt[[1]]$folder else NULL, scale_stale = st$stale,
               bin_med = Filter(nzchar, vapply(mm, function(m) { r <- tryCatch(library_recipe(sub("^lib:", "", m$lib %||% ds_lib_id(m$id) %||% "")), error = function(e) NULL); if (identical(r$facts$kind, "binary")) m$label else "" }, "")))   # Round 119 (I-296)
  rel <- file.path("04_across_pairs", "mediation"); dir.create(file.path(h$dir, rel), recursive = TRUE, showWarnings = FALSE)
  sf <- file.path(h$dir, rel, "mediation.R"); writeLines(mediation_script(spec), sf)
  old <- setwd(h$dir); on.exit(setwd(old), add = TRUE)
  res <- sys.source(sf, envir = new.env(parent = globalenv()), keep.source = FALSE); res <- utils::read.csv(file.path(rel, "mediation_results.csv"), stringsAsFactors = FALSE)
  manifest_register(h$dir, file.path(rel, c("mediation.R", "mediation_results.csv")), role = "mediation")
  attr(res, "spec") <- spec; res
}
#' The exposure IDs of an MVMR pair, in model order, from its MVMR-IVW estimate table.
.mv_ids <- function(h, folder) { e <- utils::read.csv(file.path(h$dir, "03_pairs", folder, "04_tables", "mvivw_estimates.csv"), stringsAsFactors = FALSE)
  paste(unique(e$exposure_id[e$estimand == "direct_effect"]), collapse = "|") }

#' Round 98: the rows of the mediation figure: total effect, then per mediator the direct and indirect effects, on the outcome scale.
mediation_forest_df <- function(res) {
  if (is.null(res) || !nrow(res)) return(data.frame())
  sp <- attr(res, "spec"); r <- as.data.frame(res); attr(r, "spec") <- NULL; sc <- r$scale[r$quantity == "total"][1] %||% "beta"
  pick <- function(m, me, q, lab) { x <- r[r$mediator == m & r$method == me & r$quantity == q, , drop = FALSE]; if (!nrow(x)) NULL else data.frame(label = lab, estimate = x$estimate[1], ci_lower = x$ci_lower[1], ci_upper = x$ci_upper[1], stringsAsFactors = FALSE) }
  ms <- setdiff(unique(r$mediator), c("(none)", "(all together)"))
  rows <- c(list(pick("(none)", "univariable", "total", "Total effect")), unlist(lapply(ms, function(m) list(pick(m, "MVMR", "direct", paste0(m, ": direct")), pick(m, "product", "indirect", paste0(m, ": indirect (product)")), pick(m, "difference", "indirect", paste0(m, ": indirect (difference)")))), recursive = FALSE),
    list(pick("(all together)", "MVMR", "direct", "All mediators: direct"), pick("(all together)", "difference", "indirect", "All mediators: indirect (difference)")))
  d <- do.call(rbind, Filter(Negate(is.null), rows)); if (is.null(d)) return(data.frame())
  d$col <- ifelse(d$label == "Total effect", "#1b1b1b", ifelse(grepl("direct$", d$label) & !grepl("indirect", d$label), "#2b3fc7", "#b5552b"))
  if (identical(sc, "log_or")) { for (k in c("estimate", "ci_lower", "ci_upper")) d[[k]] <- exp(d[[k]]); d$unit <- if (nzchar(sp$y_label %||% "") && nzchar(sp$x_label %||% "")) sprintf("odds ratio of %s per unit of %s (log scale)", sp$y_label, sp$x_label) else "odds ratio (log scale)"; d$ratio <- TRUE }   # Round 118 (I-108): the same scale as the other figures
  else { d$unit <- if (nzchar(sp$y_label %||% "") && nzchar(sp$x_label %||% "")) sprintf("effect on %s per unit of %s", sp$y_label, sp$x_label) else "effect on outcome per unit of exposure"; d$ratio <- FALSE }   # Round 134 (A-123): the traits are named, as in the other figures
  d
}
mediation_legend <- function(spec, n, md = NULL) paste0(sprintf("Figure %d. Mediation of the effect of %s on %s: the total effect (univariable IVW), and for each mediator the direct effect (MVMR-IVW) and the indirect effect by the product and by the difference of coefficients, with %s confidence intervals (delta method).%s", as.integer(n), spec$x_label, spec$y_label, .pct(spec$ci_level %||% 0.95), if (length(spec$joint)) " The rows 'All mediators' come from one model with every mediator: the direct effect that remains, and the total effect minus it." else ""),
  " Black: total effect; blue: direct effects; orange: indirect effects.",
  if (!is.null(md) && nrow(md) && { ax <- .forest_axis(md); any(ax$cut_lo | ax$cut_hi) }) " An interval that runs past the end of the axis ends in an arrow; its limits are in the table of mediation estimates." else "")   # Round 134 (A-264)

# ---- report text ----
MEDIATION_METHODS_TEXT <- "Mediation was assessed with Mendelian randomization [Carter 2021]. The total effect of the exposure on the outcome was estimated by univariable MR, the effect of the exposure on each mediator by univariable MR with the exposure's instruments, and the direct effect of the exposure and the effect of each mediator given the exposure by multivariable MR (MVMR-IVW) with the instruments of both [Sanderson 2019]. The indirect effect was estimated by the product of coefficients (two-step MR: the effect of the exposure on the mediator times the effect of the mediator on the outcome given the exposure) and by the difference in coefficients (total minus direct effect), and the proportion mediated as the indirect effect divided by the total effect; standard errors were obtained with the delta method, treating the estimates as independent, as is usual with summary data [Carter 2019]."
MEDIATION_LIMITS_TEXT <- "The mediation estimates assume no interaction between the exposure and the mediator, linear effects, valid instruments for both the exposure and the mediator, and no overlap between the samples of the exposure, mediator and outcome GWAS; the delta-method intervals ignore the correlation between the estimates. The total and the direct effect come from the same outcome data and are usually positively correlated, so the interval of the difference in coefficients is probably too wide. A proportion mediated is hard to interpret when the total effect is small or its confidence interval includes zero, or when the direct and indirect effects have opposite signs."
MED_SHARE_TXT <- "A proportion mediated below 0% or above 100% is not a share of the total effect: either the direct and the indirect effect have opposite signs, or, with the product of coefficients, the two do not add up to the total effect. Report the effects instead."   # Round 134 (A-238)
mediation_results_text <- function(res, spec) {
  if (is.null(res) || !nrow(res)) return(character())
  lvl <- .pct(spec$ci_level %||% 0.95)   # Round 131 (A-027)
  log_or <- identical(spec$scale, "log_or"); f <- function(r) if (log_or) sprintf("OR %s (%s CI %s to %s)", .fnum(exp(r$estimate), 2), lvl, .fnum(exp(r$ci_lower), 2), .fnum(exp(r$ci_upper), 2)) else sprintf("%s (%s CI %s to %s)", .fnum(r$estimate), lvl, .fnum(r$ci_lower), .fnum(r$ci_upper))   # Round 117 (I-62)
  tt0 <- res[res$quantity == "total", ][1, ]; weak <- isTRUE(tt0$ci_lower <= 0 && tt0$ci_upper >= 0)   # Round 116 (I-29)
  pc <- function(r) if (weak) "not estimable" else gsub("-0%", "0%", sprintf("%.0f%% (%s CI %.0f%% to %.0f%%)", 100 * r$estimate, lvl, 100 * r$ci_lower, 100 * r$ci_upper), fixed = TRUE)
  g <- function(m, me, q) res[res$mediator == m & res$method == me & res$quantity == q, , drop = FALSE]
  out <- sprintf("Mediation of the effect of %s on %s. Total effect: %s.", spec$x_label, spec$y_label, f(res[res$quantity == "total", ][1, ]))
  for (m in setdiff(unique(res$mediator), c("(none)", "(all together)"))) {
    out <- c(out, sprintf("Through %s: effect of the exposure on the mediator %s; effect of the mediator on the outcome given the exposure %s; direct effect %s; indirect effect %s by the product of coefficients and %s by the difference in coefficients; proportion mediated %s (product) and %s (difference).",
      m, sprintf("%s (%s CI %s to %s%s)", .fnum(g(m, "two-step", "exposure on mediator")$estimate), lvl, .fnum(g(m, "two-step", "exposure on mediator")$ci_lower), .fnum(g(m, "two-step", "exposure on mediator")$ci_upper), .med_unit(spec, m)),
      f(g(m, "two-step", "mediator on outcome given exposure")), f(g(m, "MVMR", "direct")), f(g(m, "product", "indirect")), f(g(m, "difference", "indirect")),
      pc(g(m, "product", "proportion mediated")), pc(g(m, "difference", "proportion mediated"))))
    sens <- med_robust_flag(res, m)   # Round 118 (I-103): the exposure-on-mediator estimate by the weighted median, as a sensitivity row
    if (!is.null(sens)) out <- c(out, sprintf("With the exposure-on-mediator effect from the weighted median (%s) instead of IVW (%s), the indirect effect through %s was %s.%s", .fnum(sens$a_wm), .fnum(sens$a_ivw), m, f(g(m, "product (weighted median)", "indirect")),
      if (sens$differs) " The exposure-on-mediator estimate differs strongly between methods, so the indirect effect is sensitive to it." else ""))
  }
  if (any(res$mediator == "(all together)")) out <- c(out, sprintf("All mediators together: direct effect %s; proportion mediated %s (difference in coefficients).", f(g("(all together)", "MVMR", "direct")), pc(g("(all together)", "difference", "proportion mediated"))))
  tt <- res[res$quantity == "total", ][1, ]
  if (tt$ci_lower <= 0 && tt$ci_upper >= 0) out <- c(out, "The total effect's confidence interval includes no effect, so a proportion mediated is not estimable.")
  pv <- res$estimate[res$quantity == "proportion mediated" & res$method %in% c("product", "difference")]; if (!weak && any(is.finite(pv) & (pv < 0 | pv > 1))) out <- c(out, MED_SHARE_TXT)
  if (log_or) out <- c(out, "For this binary outcome the total and direct effects are the main results; the indirect effects and proportions mediated are approximate, because odds ratios are not collapsible across paths [Carter 2021].")   # Round 116 (I-22)
  # Round 119 (I-296): a binary mediator (also one converted from the 0/1 scale) and results whose dataset scale changed after the steps ran
  bm <- unlist(spec$bin_med); if (length(bm)) out <- c(out, sprintf("%s %s binary: the effect of the exposure on %s is on the log odds scale, so the indirect effect is approximate and can be biased; compare the product with the difference in coefficients [Carter 2021].", paste(bm, collapse = " and "), if (length(bm) == 1L) "is" else "are", if (length(bm) == 1L) "it" else "each"))
  sl <- unlist(spec$scale_stale); if (length(sl)) out <- c(out, sprintf("The scale of %s changed after the pairs of this mediation ran (a conversion to log odds ratios or its undoing), so these results use the earlier values; run the pairs again before publishing.", paste(sl, collapse = " and ")))
  out
}

# ---- Round 72c: mediation from OpenGWAS downloads ------------------------------------------------------------------------------------
#' For exposure x, mediators ms and outcome y (library ids): each mediator in both forms (outcome at x's instruments; own instruments, with
#' x's instrument settings), then the multivariable sets of x with each mediator, and with all of them, on y. Imported full summary
#' statistics serve both forms as they are. Returns list(m_out, m_inst, notes).
mediation_prepare <- function(x, ms, y, jwt = NULL, offline = FALSE, root = studies_root(), get_exposure = ogw_get_exposure, get_outcome = ogw_get_outcome, backend = ogw_backend(), panel = NULL) {
  ms <- unlist(ms); rx <- library_dataset(sub("^lib:", "", x), root)$recipe; ry <- library_dataset(sub("^lib:", "", y), root)$recipe
  if (!.is_ogw_instruments(rx)) return(list(m_out = as.list(ms), m_inst = as.list(ms), y_tot = y, notes = character()))   # full summary statistics: nothing to prepare
  notes <- character(); m_out <- m_inst <- character(length(ms))
  # Round 97: the total effect needs the outcome looked up at the exposure's instruments; an outcome download made for another exposure
  # (for example "CHD for LDL") is looked up again for this exposure, as a two-sample study does before Check (Round 88)
  yt <- if (exists("pair_outcome_for")) pair_outcome_for(x, y, jwt, offline, root, get_outcome) else list(out = y, note = ""); if (nzchar(yt$note %||% "")) notes <- c(notes, yt$note)
  for (i in seq_along(ms)) { rm <- library_dataset(sub("^lib:", "", ms[i]), root)$recipe; src <- rm$source
    .say(sprintf("Mediator %d of %d, %s: preparing it as an outcome of %s and as its own instruments", i, length(ms), rm$trait, rx$trait), "Mediation needs the effect of the exposure on the mediator (the mediator as an outcome) and the mediator's effect on the outcome given the exposure (multivariable MR).")
    if (!identical(src$type, "opengwas")) { m_out[i] <- m_inst[i] <- ms[i]; next }
    if (isTRUE(rm$usable_as_exposure)) { m_inst[i] <- ms[i]
      r <- ogw_ensure_outcome(src, rm$trait, rx$trait, ry$source$params %||% list(proxies = TRUE, rsq = 0.8, maf_threshold = 0.42), jwt, offline, root, get_outcome); m_out[i] <- paste0("lib:", r$name); notes <- c(notes, r$note)
    } else { m_out[i] <- ms[i]
      r <- ogw_ensure_exposure(src, rm$trait, rx$source$params, jwt, offline, root, get_exposure); m_inst[i] <- paste0("lib:", r$name); notes <- c(notes, r$note) } }
  for (i in seq_along(ms)) { r <- ogw_mv_build(c(x, m_inst[i]), y, jwt, offline, root, backend, panel); notes <- c(notes, sprintf(if (isTRUE(r$reused)) "reused \"%s\"" else "prepared \"%s\"", r$name)) }
  if (length(ms) > 1) { r <- ogw_mv_build(c(x, m_inst), y, jwt, offline, root, backend, panel); notes <- c(notes, sprintf(if (isTRUE(r$reused)) "reused \"%s\"" else "prepared \"%s\"", r$name)) }
  list(m_out = as.list(m_out), m_inst = as.list(m_inst), y_tot = yt$out, notes = notes[nzchar(notes)])
}

#' Round 118 (I-103): whether the exposure-on-mediator effect differs strongly between IVW and the weighted median (|difference| above
#' 1.96 times the standard error of the difference, or opposite signs). NULL when the weighted median was not run for that step.
med_robust_flag <- function(res, m) {
  a <- res[res$mediator == m & res$method == "two-step" & res$quantity == "exposure on mediator", , drop = FALSE]
  w <- res[res$mediator == m & res$method == "two-step (weighted median)" & res$quantity == "exposure on mediator", , drop = FALSE]
  if (!nrow(a) || !nrow(w)) return(NULL)
  z <- abs(a$estimate[1] - w$estimate[1]) / sqrt(a$se[1]^2 + w$se[1]^2)
  list(a_ivw = a$estimate[1], a_wm = w$estimate[1], z = z, differs = isTRUE(z > stats::qnorm(0.975)) || sign(a$estimate[1]) != sign(w$estimate[1]))
}

#' Round 118 (I-108): the unit of the exposure-on-mediator effect ("; SD of Body mass index (kg/m2) per year of Age at menarche").
.med_unit <- function(spec, m) tryCatch({ k <- Filter(function(z) identical(z$label, m) || identical(.disp_id(z$id %||% "", z$label %||% ""), m), spec$mediators %||% list())
  if (!length(k)) return(""); sprintf("; %s %s of %s", .out_units(k[[1]]$lib %||% k[[1]]$id, m), .ex_unit(spec$x_lib %||% spec$x_id), spec$x_label) }, error = function(e) "")
