# Feasibility engine (Round 21, FR-10): the rules of feasibility_rules.csv (ids from mr_feasibility_rules.csv) applied to the
# facts of every pair. Each method gets a state per study: "ok" (Available), "check" (allowed, with warnings) or "locked",
# with every rule that fired, its message and its source. Rules that need results (stage "result") are evaluated on a saved pair.
# The adapters' own check() is the final guard: studio_run() calls it for every chosen method (Round 129); a test keeps the two from disagreeing on a block.

FEAS_METHODS <- c("ivw_mre", "divw", "raps", "conmix", "lasso", "egger_simex", "egger", "wm", "smed", "mode", "smode", "presso", "radial", "radegger", "steiger", "loo")
FEAS_CAUSAL <- setdiff(FEAS_METHODS, c("steiger", "loo"))

#' The rule table (read once).
feas_rules <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      f <- file.path(getOption("mrgui.engine_dir", file.path("prototype", "engine")), "feasibility_rules.csv")
      cache <<- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
    }
    cache
  }
})

.feas_targets <- function(applies) {
  a <- trimws(strsplit(applies, ",")[[1]])
  unique(unlist(lapply(a, function(x) switch(x, all = FEAS_METHODS, causal = FEAS_CAUSAL, if (x %in% FEAS_METHODS) x else character()))))
}
.fill <- function(msg, v) { for (k in names(v)) msg <- gsub(paste0("{", k, "}"), as.character(v[[k]]), msg, fixed = TRUE); msg <- gsub("= < 1e-300", "< 1e-300", msg, fixed = TRUE); gsub("I2GX", "I\u00b2GX", msg, fixed = TRUE) }   # Round 117 (I-50): I\u00b2GX

#' Round 117 (I-50): one sentence for the direction of the MR-Egger bias when I2GX is low, by the sample overlap answer (Check screen, method
#' cards, report). Without overlap the uncertainty in the variant-exposure associations dilutes MR-Egger toward the null [Bowden 2016]; with
#' shared participants the bias also goes toward the observational association, in proportion to the share of participants in both GWAS
#' [Burgess 2016, Genet Epidemiol]; a few shared cohorts are close to no overlap.
i2gx_bias_text <- function(answer = NULL) {
  a <- if (is.null(answer) || !length(answer)) "" else as.character(answer)[1]
  if (a %in% c("some", "unknown")) "the MR-Egger estimate is diluted toward the null by the uncertainty in the variant-exposure associations and, because the GWAS may share participants, also pulled toward the observational association between exposure and outcome, in proportion to the share of participants in both (a few shared cohorts are close to no overlap)"
  else if (a %in% c("all", "full", "one_sample")) "the GWAS share their participants, so the MR-Egger estimate is pulled toward the observational association between exposure and outcome by the uncertainty in the variant-exposure associations"
  else "the MR-Egger estimate is diluted toward the null by the uncertainty in the variant-exposure associations"
}
#' I2GX of a set of instruments (Bowden 2016), with TwoSampleMR::Isq on the absolute exposure effects.
feas_i2gx <- function(bx, sx) { ok <- is.finite(bx) & is.finite(sx) & sx > 0; if (sum(ok) < 2) NA_real_ else TwoSampleMR::Isq(abs(bx[ok]), sx[ok]) }

#' Round 129 (A-004): the variants a method would use, the instruments left after the minimum F of the settings, as its check() counts them.
.feas_n <- function(f, ctx) { mf <- suppressWarnings(as.numeric(ctx$params$min_f %||% 0)); if (length(mf) == 1L && is.finite(mf) && mf > 0 && length(f$f_stats)) sum(unlist(f$f_stats) >= mf) else f$instruments }
#' One test: does rule `r` fire for method `m` on pair facts `f`? Returns NULL or a list of message values.
.feas_test <- function(test, r, m, f, ctx) {
  thr <- suppressWarnings(as.numeric(r$threshold))
  switch(test,
    several_pairs = if (ctx$n_pairs > 1) list(n = ctx$n_pairs, bonf = format(signif(0.05 / ctx$n_pairs, 3))),
    ancestry_differs = { ax <- f$gpop_x %||% f$anc_x %||% "?"; ay <- f$gpop_y %||% f$anc_y %||% "?";   # Round 80: the GWAS populations (OpenGWAS) where known, not the clumping panel
      if (!(ax %in% c("?", "")) && !(ay %in% c("?", "")) && !identical(ax, ay)) list(ax = ax, ay = ay) },
    steiger_data = { w <- f$steiger$why %||% ""; if (nzchar(w)) list(why = w) },
    iv_below_min = { mi <- ctx$min_ivs[[m]]; n <- .feas_n(f, ctx); if (n < mi) list(min = mi, n = n) },
    iv_below_recommended = if (f$instruments < thr && f$instruments >= ctx$min_ivs[[m]]) list(n = f$instruments, thr = thr,
      median_note = if (m %in% c("wm", "smed") && f$instruments <= 4) " With 3 or 4 instruments the weighted and simple median gave false positives about twice as often as intended in the MR Studio calibration (about 10% instead of 5%)." else ""),   # Round 35
    mean_f_below = if (!(m %in% c("divw", "raps")) && is.finite(f$mean_f) && f$mean_f < thr) list(f = format(round(f$mean_f, 1), nsmall = 1), thr = thr),   # dIVW and MR-RAPS correct this bias (Round 37, 38)
    divw_condition_below = { k <- f$instruments; cn <- if (is.finite(f$mean_f %||% NA_real_) && k > 0) (f$mean_f - 1) * sqrt(k) else NA_real_   # Round 37, Ye 2021
      if (is.finite(cn) && cn < thr) list(c = format(round(cn, 1), nsmall = 1), thr = thr) },
    i2gx_below = if (is.finite(f$i2gx %||% NA_real_) && f$i2gx < thr) {   # Round 35: with overlapping samples the bias goes toward the observational association
      o <- if (isTRUE(f$simulated)) NULL else ctx$overlap[[paste0(f$ex_id, " | ", f$out_id)]]
      list(i2 = format(round(f$i2gx, 2), nsmall = 2), thr = thr, bias = i2gx_bias_text(o$answer)) },   # Round 117 (I-50)
    i2gx_near = { lo <- suppressWarnings(as.numeric(feas_rules()$threshold[feas_rules()$rule_id == "R24"]))   # Round 32: just above the R24 threshold
      if (is.finite(f$i2gx %||% NA_real_) && length(lo) == 1L && f$i2gx >= lo && f$i2gx < thr) list(i2 = format(round(f$i2gx, 2), nsmall = 2), lo = lo, thr = thr) },
    overlap = {
      if (isTRUE(f$simulated)) NULL else {
        o <- ctx$overlap[[paste0(f$ex_id, " | ", f$out_id)]]
        why <- if (is.null(o)) (if (isTRUE(f$ukb_both)) "Both datasets include UK Biobank and the overlap question is not answered yet." else "The sample overlap question is not answered yet (Check screen).")
               else if (identical(o$answer, "some")) sprintf("You stated that the studies share participants%s.", if (!is.null(o$pct)) sprintf(" (about %s%%)", o$pct) else "")
               else if (identical(o$answer, "unknown")) "You do not know whether the studies share participants."
               else if (isTRUE(f$ukb_both)) "You stated no shared participants, but both datasets include UK Biobank." else NULL
        if (!is.null(why)) list(why = why)
      }
    },
    palindromic_dropped = { n <- f$ledger$dropped_palindromic %||% 0; if (n > 0) list(n = n) },
    palindromic_kept = { n <- if (identical(f$ledger$strand, "forward")) f$ledger$kept_palindromic %||% 0 else 0; if (n > 0) list(n = n) },   # Round 26
    binary_exposure = if (identical(f$scale_x, "log_or")) list(),
    presso_nbdist = { nb <- suppressWarnings(as.numeric(ctx$params$nbdist %||% 1000)); n <- .feas_n(f, ctx); if (nb <= n) list(nb = nb, n = n) },
    presso_precision = { nb <- suppressWarnings(as.numeric(ctx$params$nbdist %||% 1000)); s <- suppressWarnings(as.numeric(ctx$params$signif %||% 0.05)); n <- .feas_n(f, ctx)   # Round 131 (A-040)
      if (isTRUE(nb > n && n / nb > s)) list(nb = nb, n = n, p = format(signif(n / nb, 3)), s = format(s), need = as.integer(ceiling(n / s))) },
    heavy_runtime = list(),
    NULL)
}

#' Feasibility of every method for the selected pairs. facts = list of pair_facts(); params = the Customise settings;
#' overlap = overlap answers of the study (named by "exposure | outcome"). Returns list(methods = list(id = list(state, reasons))).
feasibility <- function(facts, params = list(), overlap = list(), methods = FEAS_METHODS, kind = NULL) {
  rules <- feas_rules(); rules <- rules[rules$active_v1 == "yes" & rules$stage %in% c("selection", "data", "runtime"), , drop = FALSE]
  ad <- param_adapters(); min_ivs <- lapply(ad, function(a) a$requires$min_ivs)
  # Round 97: the steps of one mediation analysis are not separate hypotheses, so no multiple-testing note for them
  ctx <- list(n_pairs = if (identical(kind, "mediation")) 1L else length(facts), min_ivs = min_ivs, params = params, overlap = overlap)
  out <- list()
  for (m in methods) {
    reasons <- list()
    for (i in seq_len(nrow(rules))) {
      r <- as.list(rules[i, ]); if (!(m %in% .feas_targets(r$applies_to))) next
      for (f in facts) {
        v <- .feas_test(r$test, r, m, f, ctx); if (is.null(v)) next
        pre <- if (length(facts) > 1 && r$test != "several_pairs") sprintf("%s -> %s: ", f$exposure, f$outcome) else ""
        reasons[[length(reasons) + 1L]] <- list(rule = r$rule_id, level = r$level, msg = paste0(pre, .fill(r$message, v)), recommend = r$recommend, source = r$source)
        if (r$test == "several_pairs" || r$test == "heavy_runtime") break   # study-level rules: once
      }
    }
    lv <- vapply(reasons, `[[`, "", "level")
    out[[m]] <- list(state = if (any(lv == "BLOCK")) "locked" else if (any(lv == "WARN")) "check" else "ok", reasons = reasons)
  }
  # A method whose package is not in this runtime (for example a compiled package that could not be built on this system) is locked with the reason,
  # instead of failing the pair at run time. Checked for every adapter, not only the methods with feasibility rules.
  for (m in names(ad)) { pk <- names(ad[[m]]$packages %||% list()); miss <- .pkg_missing(pk)
    if (!length(miss)) next
    e <- out[[m]] %||% list(state = "ok", reasons = list())
    e$reasons <- c(list(list(rule = "PKG", level = "BLOCK", msg = sprintf("Package %s is not installed in this copy of MR Studio, so this method cannot run.", paste(miss, collapse = ", ")),
                             recommend = "Leave this method out of the study.", source = "THIRD_PARTY_LICENSES.md")), e$reasons)
    e$state <- "locked"; out[[m]] <- e }
  list(methods = out, rules_active = sum(feas_rules()$active_v1 == "yes"), rules_total = nrow(feas_rules()))
}

#' Rules that need results, evaluated on a saved pair (payload from pair_payload()).
feasibility_results <- function(pay) {
  rules <- feas_rules(); rules <- rules[rules$active_v1 == "yes" & rules$stage == "result", , drop = FALSE]
  dg <- pay$diagnostics %||% list(); g <- function(m, n) { x <- Filter(function(d) identical(d$method, m) && identical(d$name, n), dg); if (length(x)) x[[1]] else NULL }
  est <- pay$estimates %||% list(); ic <- Filter(function(e) identical(e$method, "egger") && identical(e$estimand, "pleiotropy_intercept"), est)
  out <- list()
  for (i in seq_len(nrow(rules))) {
    r <- as.list(rules[i, ]); thr <- suppressWarnings(as.numeric(r$threshold)); v <- NULL
    if (r$test == "q_significant") { q <- g("ivw_mre", "cochran_q"); if (!is.null(q) && is.finite(as.numeric(q$p)) && as.numeric(q$p) < thr) v <- list(p = .feas_p(q$p)) }
    if (r$test == "egger_intercept" && length(ic)) { p <- as.numeric(ic[[1]]$p); if (is.finite(p) && p < thr) v <- list(p = .feas_p(p)) }
    if (r$test == "steiger_reversed") { d <- g("steiger", "steiger_direction")
      if (!is.null(d) && !(isTRUE(as.numeric(d$value) == 1) && is.finite(as.numeric(d$p)) && as.numeric(d$p) < 0.05))
        v <- list(detail = if (!is.finite(as.numeric(d$p))) " (the test could not be done: its P value could not be computed)" else sprintf(" (direction %s%s)", if (isTRUE(as.numeric(d$value) == 1)) "as assumed but not clearly" else "reversed", if (is.finite(as.numeric(d$p))) paste0(", P = ", .feas_p(d$p)) else ", its P could not be computed")) }   # Round 119 (I-238): never "P = NA"
    if (!is.null(v)) out[[length(out) + 1L]] <- list(rule = r$rule_id, level = r$level, msg = .fill(r$message, v), recommend = r$recommend, source = r$source)
  }
  out
}
.feas_p <- function(p) { p <- as.numeric(p); if (!is.finite(p)) "NA" else if (p < 1e-300) "< 1e-300" else if (p < 1e-3) fixed_dec(p, 2, "e") else fixed_dec(p, 3) }   # Round 91: as on the screen (scientific below 0.001; an underflowed P is "< 1e-300", not "0.00e+00")
