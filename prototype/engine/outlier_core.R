# Round 42: outlier module (requirements_spec.md, Part H, FR-90 to FR-103).
# The detectors are the packaged methods (MR-PRESSO, radial IVW, radial MR-Egger, MR-Lasso) run as part of the pair; this file only
# reads what they flagged, builds the candidate sets, applies the safeguards and the pre-specified selection rule, and writes the
# flag ledger and the comparison table. Every re-analysis is an ordinary pair run with its own scripts (studio_run_without), so no
# statistical step lives here beyond arithmetic on the packages' own results (Q minus df, I squared, excess reduction).
# The primary analysis is never changed: the selected set drives a labelled, data-driven sensitivity analysis (FR-100).

OUTLIER_DETECTORS <- c(presso = "MR-PRESSO", radial = "Radial IVW", radegger = "Radial MR-Egger", cook = "Cook's distance", studres = "Studentized residuals")   # Round 109: cook, studres
OUTLIER_FLAG_ROW <- c(presso = "presso_outliers", radial = "radial_outliers", radegger = "radial_outliers", cook = "cook_outliers", studres = "studres_outliers")
OUTLIER_CAP <- 0.20      # FR-95a; kept by the Round 32 calibration
OUTLIER_FLOOR <- 5L      # FR-95b
OUTLIER_TRIGGER <- 0.05  # FR-90; kept by the Round 32 calibration
OUTLIER_REANALYSIS <- c("ivw_mre", "egger", "wm")   # FR-96; MR-PRESSO is added when its global test triggered the module
# Round 109: the outlier detectors and the methods that give no causal estimate are not rerun on the reduced sets; every other method of the study is.
OUTLIER_NOT_RERUN <- c("presso", "radial", "radegger", "lasso", "cook", "studres", "mrclust", "steiger", "loo", "sign", "clr", "rucker", "ivw_steiger")
outlier_methods <- function(pay) { m <- unique(vapply(Filter(function(e) identical(e$estimand, "causal_effect"), pay$estimates %||% list()), function(e) as.character(e$method), ""))
  union(OUTLIER_REANALYSIS, setdiff(m, OUTLIER_NOT_RERUN)) }

.o_num <- function(x) { x <- suppressWarnings(as.numeric(x)); if (length(x)) x[[1]] else NA_real_ }
.o_dg <- function(pay, m, n) { for (g in pay$diagnostics) if (identical(g$method, m) && identical(g$name, n)) return(g); NULL }
.o_est <- function(pay, m, estimand = "causal_effect") { for (e in pay$estimates) if (identical(e$method, m) && identical(e$estimand, estimand)) return(e); NULL }
.o_ids <- function(note) { note <- as.character(note %||% ""); if (!length(note) || is.na(note[1]) || !nzchar(note[1]) || identical(note[1], "NA")) character() else strsplit(note[1], ";", fixed = TRUE)[[1]] }

#' The instruments a pair used (mr_keep), in the order of the analysis data.
outlier_instruments <- function(pay) vapply(Filter(function(v) isTRUE(v$keep), pay$variants), function(v) as.character(v$id), "")

#' FR-90: the signals that start the module. Each is TRUE, FALSE or NA (method not run).
outlier_signals <- function(pay) {
  q <- .o_dg(pay, "ivw_mre", "cochran_q"); it <- .o_est(pay, "egger", "pleiotropy_intercept"); g <- .o_dg(pay, "presso", "presso_global_test")
  f <- function(x) if (is.null(x) || !is.finite(.o_num(x$p))) NA else .o_num(x$p) < OUTLIER_TRIGGER
  list(q = f(q), intercept = f(it), presso = f(g))
}
outlier_triggered <- function(sig) names(Filter(isTRUE, sig))

#' FR-92, FR-94, FR-95: one candidate set per detector that ran, plus the consensus set (flagged by at least two detectors).
#' Returns a data frame with one row per set; ids is a list column. The union of all detectors is not offered (it over-removes).
outlier_sets <- function(pay) {
  ids_all <- outlier_instruments(pay); k <- length(ids_all); cap <- floor(OUTLIER_CAP * k)
  ran <- names(OUTLIER_DETECTORS)[vapply(names(OUTLIER_DETECTORS), function(m) !is.null(.o_dg(pay, m, OUTLIER_FLAG_ROW[[m]])), TRUE)]
  flags <- lapply(stats::setNames(ran, ran), function(m) intersect(.o_ids(.o_dg(pay, m, OUTLIER_FLAG_ROW[[m]])$note), ids_all))
  votes <- if (length(flags)) table(unlist(flags)) else table(character())
  rows <- lapply(ran, function(m) list(set = m, label = unname(OUTLIER_DETECTORS[[m]]), ids = flags[[m]]))
  cons <- names(votes)[votes >= 2]
  if (length(ran) >= 2 && length(cons)) rows[[length(rows) + 1L]] <- list(set = "consensus", label = "Consensus (two or more detectors)", ids = ids_all[ids_all %in% cons])
  if (!length(rows)) return(data.frame(set = character(), label = character(), n_removed = integer(), agreement = numeric(), eligible = logical(), why = character(), stringsAsFactors = FALSE))
  out <- data.frame(set = vapply(rows, `[[`, "", "set"), label = vapply(rows, `[[`, "", "label"), stringsAsFactors = FALSE)
  out$ids <- lapply(rows, `[[`, "ids"); out$n_removed <- lengths(out$ids)
  out$agreement <- vapply(out$ids, function(x) if (length(x)) mean(as.numeric(votes[x])) else NA_real_, 0)
  out$why <- ifelse(out$n_removed == 0L, "nothing flagged",
             ifelse(out$n_removed > cap, sprintf("over the cap (removes %d of %d; at most %d, 20%%)", out$n_removed, k, cap),
             ifelse(k - out$n_removed < OUTLIER_FLOOR, sprintf("fewer than %d instruments would remain", OUTLIER_FLOOR), "")))
  out$eligible <- !nzchar(out$why); out$why[out$eligible] <- "eligible"
  attr(out, "k") <- k; attr(out, "detectors_run") <- ran; attr(out, "flags") <- flags
  out
}

#' FR-96: the comparison statistics of one analysed set, read from its pair payload.
outlier_stats <- function(pay, methods = character()) {   # Round 109: methods: every other estimator of the study, for the comparison table
  q <- .o_dg(pay, "ivw_mre", "cochran_q"); rq <- .o_dg(pay, "egger", "rucker_q"); it <- .o_est(pay, "egger", "pleiotropy_intercept"); g <- .o_dg(pay, "presso", "presso_global_test")
  e <- function(m, f) { x <- .o_est(pay, m); if (is.null(x)) NA_real_ else .o_num(x[[f]]) }
  Q <- .o_num(q$value); df <- .o_num(q$df)
  out <- data.frame(n = e("ivw_mre", "n_ivs_used"), q = Q, q_df = df, q_p = .o_num(q$p), i2 = if (is.finite(Q) && Q > 0) max(0, (Q - df) / Q) else NA_real_,
             excess = Q - df, q_rucker = .o_num(rq$value), q_diff = Q - .o_num(rq$value),
             int = if (is.null(it)) NA_real_ else .o_num(it$estimate), int_lo = if (is.null(it)) NA_real_ else .o_num(it$ci_lower),
             int_hi = if (is.null(it)) NA_real_ else .o_num(it$ci_upper), int_p = if (is.null(it)) NA_real_ else .o_num(it$p),
             presso_p = .o_num(g$p),
             ivw = e("ivw_mre", "estimate"), ivw_lo = e("ivw_mre", "ci_lower"), ivw_hi = e("ivw_mre", "ci_upper"),
             egger = e("egger", "estimate"), egger_lo = e("egger", "ci_lower"), egger_hi = e("egger", "ci_upper"),
             wm = e("wm", "estimate"), wm_lo = e("wm", "ci_lower"), wm_hi = e("wm", "ci_upper"), stringsAsFactors = FALSE)
  for (m in setdiff(methods, c("ivw_mre", "egger", "wm"))) { out[[paste0("m_", m)]] <- e(m, "estimate"); out[[paste0("m_", m, "_lo")]] <- e(m, "ci_lower"); out[[paste0("m_", m, "_hi")]] <- e(m, "ci_upper") }
  out
}

#' FR-99: the pre-specified selection rule. It never looks at the causal estimates or their P values.
#' scen: one row per scenario with set, eligible, n_removed, agreement and the outlier_stats columns; the first row is "all".
#' Step 1 keeps eligible sets after which every signal that started the module is gone (descriptively); step 2 takes the one that
#' removes the fewest variants, ties to higher detector agreement, then to larger excess reduction; step 3 otherwise takes the
#' eligible set with the largest positive excess reduction; else all instruments are kept.
outlier_select <- function(scen, triggered) {
  if (!length(triggered)) return(list(set = "all", step = 0L, reason = "No heterogeneity or pleiotropy signal (Cochran's Q, MR-Egger intercept and MR-PRESSO global test all P of 0.05 or above, or not run), so all instruments are kept and nothing is removed."))
  s0 <- scen[scen$set == "all", , drop = FALSE]
  c1 <- scen[scen$set != "all" & scen$eligible, , drop = FALSE]
  if (!nrow(c1)) return(list(set = "all", step = 3L, reason = "No candidate set is eligible (each removes nothing, more than 20% of the instruments, or leaves fewer than 5), so all instruments are kept."))
  cleared <- function(r) all(vapply(triggered, function(s) switch(s, q = isTRUE(r$q_p >= OUTLIER_TRIGGER), intercept = isTRUE(r$int_p >= OUTLIER_TRIGGER), presso = isTRUE(r$presso_p >= OUTLIER_TRIGGER), FALSE), TRUE))
  ok <- c1[vapply(seq_len(nrow(c1)), function(i) cleared(c1[i, , drop = FALSE]), TRUE), , drop = FALSE]
  sig <- paste(c(q = "Cochran's Q", intercept = "the MR-Egger intercept", presso = "the MR-PRESSO global test")[triggered], collapse = " and ")
  if (nrow(ok)) {
    o <- ok[order(ok$n_removed, -ok$agreement, -ok$excess_reduction), , drop = FALSE][1, ]
    tie <- sum(ok$n_removed == o$n_removed) > 1
    return(list(set = o$set, step = 2L, reason = sprintf("%s is the eligible set that removes the fewest variants (%d) after which %s no longer %s P below 0.05%s.",
      o$label, o$n_removed, sig, if (length(triggered) > 1) "give" else "gives", if (tie) "; equal counts were decided by detector agreement, then by excess reduction" else "")))
  }
  pos <- c1[is.finite(c1$excess_reduction) & c1$excess_reduction > 0, , drop = FALSE]
  if (nrow(pos)) { o <- pos[order(-pos$excess_reduction), , drop = FALSE][1, ]
    return(list(set = o$set, step = 3L, reason = sprintf("No eligible set removes the signal from %s. %s gives the largest excess reduction (Q falls by %s more than the %d variants removed would explain).", sig, o$label, format(round(o$excess_reduction, 1), nsmall = 1), o$n_removed))) }
  list(set = "all", step = 3L, reason = sprintf("No eligible set removes the signal from %s or lowers Q by more than the number of variants it removes, so all instruments are kept (no eligible improvement).", sig))
}

#' Builds the scenario table from the primary payload and the payloads of the analysed sets (a named list by set id; NULL if not run).
outlier_scenarios <- function(pay, sets, pays) {
  ms <- outlier_methods(pay)
  base <- cbind(data.frame(set = "all", label = "All instruments", n_removed = 0L, agreement = NA_real_, eligible = TRUE, why = "primary analysis", stringsAsFactors = FALSE), outlier_stats(pay, ms))
  base$ids <- list(character())
  rows <- lapply(seq_len(nrow(sets)), function(i) {
    p <- pays[[sets$set[i]]]; st <- if (is.null(p)) outlier_stats(list(), ms) else outlier_stats(p, ms)
    r <- cbind(sets[i, c("set", "label", "n_removed", "agreement", "eligible", "why"), drop = FALSE], st); r$ids <- sets$ids[i]; r })
  sc <- do.call(rbind, c(list(base), rows)); attr(sc, "methods") <- ms
  sc$q_change <- base$q - sc$q; sc$excess_reduction <- sc$q_change - sc$n_removed
  outlier_strength(sc, pay)
}

#' Round 48 (FR-95c): instrument strength of every set, recomputed from the remaining variants: mean F ((beta_x / se_x)^2) and I2GX
#' (Bowden 2016, TwoSampleMR::Isq on |beta_x|). A set below the R23 (mean F) or R24 (I2GX) threshold is flagged amber; it stays eligible.
outlier_strength <- function(sc, pay) {
  v <- Filter(function(x) isTRUE(x$keep), pay$variants); id <- vapply(v, function(x) as.character(x$id), ""); bx <- vapply(v, function(x) .o_num(x$bx), 0); sx <- vapply(v, function(x) .o_num(x$sx), 0)
  thr <- function(r, d) { x <- tryCatch(suppressWarnings(as.numeric(feas_rules()$threshold[feas_rules()$rule_id == r])), error = function(e) NA_real_); if (length(x) && is.finite(x[1])) x[1] else d }
  tf <- thr("R23", 10); ti <- thr("R24", 0.9)
  st <- lapply(seq_len(nrow(sc)), function(i) { k <- !(id %in% unlist(sc$ids[[i]])); b <- bx[k]; s <- sx[k]
    c(mean_f = mean((b / s)^2), i2gx = if (sum(k) >= 2) TwoSampleMR::Isq(abs(b), s) else NA_real_) })
  sc$mean_f <- vapply(st, `[[`, 0, "mean_f"); sc$i2gx <- vapply(st, `[[`, 0, "i2gx")
  sc$strength_flag <- ifelse(is.finite(sc$mean_f) & sc$mean_f < tf, sprintf("mean F below %s", format(tf)), ifelse(is.finite(sc$i2gx) & sc$i2gx < ti, sprintf("I2GX below %s", format(ti)), ""))
  sc
}

#' FR-93 and FR-97: writes the flag ledger and the comparison table into the pair folder (08_outlier_analysis) and registers them.
outlier_write <- function(study_dir, pair_folder, pay, sets, scen, sel, user_set = NULL, folders = NULL) {
  rel <- file.path("03_pairs", pair_folder, "08_outlier_analysis"); for (d in c("01_flagged", "02_scenarios", "03_tables")) dir.create(file.path(study_dir, rel, d), recursive = TRUE, showWarnings = FALSE)   # FR-101
  ids <- outlier_instruments(pay); flags <- attr(sets, "flags") %||% list(); chosen <- user_set %||% sel$set
  rm_ids <- if (identical(chosen, "all")) character() else unlist(scen$ids[scen$set == chosen])
  vv <- Filter(function(v) isTRUE(v$keep), pay$variants)
  led <- data.frame(variant_id = ids, beta_x = vapply(vv, function(v) .o_num(v$bx), 0), se_x = vapply(vv, function(v) .o_num(v$sx), 0), stringsAsFactors = FALSE)
  led$f_stat <- (led$beta_x / led$se_x)^2
  for (m in names(flags)) led[[paste0("flagged_", m)]] <- ifelse(led$variant_id %in% flags[[m]], "yes", "no")
  led$n_detectors <- if (length(flags)) rowSums(vapply(flags, function(f) led$variant_id %in% f, logical(nrow(led))) * 1) else 0
  led$removed_in_selected_set <- ifelse(led$variant_id %in% rm_ids, "yes", "no")
  led$not_removed_because <- ifelse(led$variant_id %in% rm_ids | led$n_detectors == 0, "", if (identical(chosen, "all")) "all instruments kept" else "not in the selected set")
  utils::write.csv(led, file.path(study_dir, rel, "01_flagged", "outliers_flagged.csv"), row.names = FALSE, na = "")
  cmp <- scen; cmp$removed_ids <- vapply(cmp$ids, function(x) paste(x, collapse = ";"), ""); cmp$ids <- NULL
  cmp$decision <- ifelse(cmp$set == chosen, if (is.null(user_set) || identical(user_set, sel$set)) "selected by the rule" else "chosen by the analyst", ifelse(cmp$set == sel$set, "selected by the rule, not adopted", ""))
  cmp$note <- "Q and MR-Egger intercept P values after removal are descriptive only: choosing which variants to remove makes them optimistic. Causal estimates are shown, not used for the selection."
  utils::write.csv(cmp, file.path(study_dir, rel, "03_tables", "outlier_comparison.csv"), row.names = FALSE, na = "")
  if (exists("xlsx_write")) tryCatch(xlsx_write(file.path(study_dir, rel, "03_tables", "outlier_comparison.xlsx"), list(Comparison = cmp, `Flag ledger` = led)), error = function(e) NULL)
  sc <- data.frame(set = scen$set, label = scen$label, n_removed = scen$n_removed, eligible = scen$eligible, removed_ids = vapply(scen$ids, function(x) paste(x, collapse = ";"), ""),
                   pair_folder = vapply(scen$set, function(k) if (identical(k, "all")) pair_folder else as.character(folders[[k]] %||% ""), ""), stringsAsFactors = FALSE)
  utils::write.csv(sc, file.path(study_dir, rel, "02_scenarios", "scenarios.csv"), row.names = FALSE, na = "")
  writeLines(c("Outlier analysis of this pair (MR Studio).", "",
               "01_flagged/   flag ledger: one row per instrument with each detector's flag, strength and the removal decision; nearest genes and other-trait associations when looked up",
               "02_scenarios/ scenarios.csv: each candidate set and the pair folder (in 03_pairs) that holds its analysis data, scripts, console log and replay check",
               "03_tables/    comparison of all sets (CSV and Excel); P values after removal are descriptive only",
               "", "Figures (comparison, detector agreement, radial plot, leave-one-out before and after) are written into the publication package."),
             file.path(study_dir, rel, "README.txt"))
  outlier_register(study_dir, rel)
  invisible(rel)
}

#' The record kept in the study state and sent to the screen: signals, scenarios (one list per row), the rule's choice and its reason.
#' review is "awaiting review" until the analyst confirms or changes the choice (FR-102).
outlier_record <- function(parent, sig, trig, scen, sel, chosen) {
  cols <- setdiff(names(scen), "ids"); fin <- function(v) if (is.numeric(v) && !is.finite(v)) NULL else v
  rows <- lapply(seq_len(nrow(scen)), function(i) c(lapply(stats::setNames(cols, cols), function(k) fin(scen[[k]][i])), list(ids = as.list(scen$ids[[i]]))))
  list(parent = parent, signals = lapply(sig, function(x) if (is.na(x)) NULL else x), triggered = as.list(trig), scenarios = rows,
       selected = sel$set, step = sel$step, reason = sel$reason, chosen = chosen %||% sel$set, review = "awaiting review",
       cap = OUTLIER_CAP, floor = OUTLIER_FLOOR, trigger = OUTLIER_TRIGGER)
}

#' FR-102: records the analyst's choice in the two files written by outlier_write.
outlier_write_choice <- function(study_dir, rec) {
  rel <- file.path("03_pairs", rec$parent, "08_outlier_analysis"); fc <- file.path(study_dir, rel, "03_tables", "outlier_comparison.csv"); fl <- file.path(study_dir, rel, "01_flagged", "outliers_flagged.csv")
  if (!file.exists(fc) || !file.exists(fl)) return(invisible(NULL))
  cmp <- utils::read.csv(fc, stringsAsFactors = FALSE, colClasses = c(removed_ids = "character")); led <- utils::read.csv(fl, stringsAsFactors = FALSE)
  own <- !identical(rec$chosen, rec$selected)
  cmp$decision <- ifelse(cmp$set == rec$chosen, if (own) "chosen by the analyst" else "selected by the rule, confirmed by the analyst", ifelse(cmp$set == rec$selected, "selected by the rule, not adopted", ""))
  rm_ids <- if (identical(rec$chosen, "all")) character() else strsplit(cmp$removed_ids[cmp$set == rec$chosen][1] %||% "", ";", fixed = TRUE)[[1]]
  led$removed_in_selected_set <- ifelse(led$variant_id %in% rm_ids, "yes", "no")
  led$not_removed_because <- ifelse(led$variant_id %in% rm_ids | led$n_detectors == 0, "", if (identical(rec$chosen, "all")) "all instruments kept" else "not in the chosen set")
  utils::write.csv(cmp, fc, row.names = FALSE, na = ""); utils::write.csv(led, fl, row.names = FALSE, na = "")
  if (exists("xlsx_write")) tryCatch(xlsx_write(file.path(study_dir, rel, "03_tables", "outlier_comparison.xlsx"), list(Comparison = cmp, `Flag ledger` = led)), error = function(e) NULL)
  outlier_register(study_dir, rel)
  invisible(rel)
}

#' Report text (FR-103). Methods: the module as pre-specified; Results: per pair, the rule's choice, the adopted set and the IVW estimates.
OUTLIER_METHODS_TEXT <- paste(
  "Where Cochran's Q, the MR-Egger intercept or the MR-PRESSO global test gave P below 0.05, an outlier analysis was run as a data-driven sensitivity analysis.",
  "Each outlier detector that was run (MR-PRESSO, radial IVW and radial MR-Egger with each variant tested at 0.05 divided by the number of variants unless stated otherwise, and MR-Lasso) proposed a set of variants to remove, and variants flagged by at least two detectors formed a consensus set.",
  "A set was eligible if it removed at most 20% of the instruments and left at least 5. Each eligible set was analysed again with IVW, MR-Egger and the weighted median (and MR-PRESSO when its global test had started the analysis).",
  "A rule fixed before the results were seen chose among them without using the causal estimates: the eligible set that removed the fewest variants after which every starting signal had P of 0.05 or above (ties broken by agreement between detectors, then by the fall in Q beyond the number of variants removed); otherwise the set with the largest such fall; otherwise all instruments were kept.",
  "The analyst reviewed the choice before it was adopted. The primary analysis used all instruments [Burgess 2023].")
#' Round 134 (A-108): the text said "reviewed" also while the choice was still awaiting review, against the Results. ols: the outlier analyses of the pairs.
outlier_methods_text <- function(ols) {
  w <- vapply(ols, function(o) identical(o$review, "awaiting review"), TRUE); if (!any(w)) return(OUTLIER_METHODS_TEXT)
  sub("The analyst reviewed the choice before it was adopted.", if (all(w)) "The choice of the rule was not yet reviewed by the analyst." else sprintf("The analyst reviewed the choice in %d of %d pairs; in the others the choice of the rule was not yet reviewed.", sum(!w), length(w)), OUTLIER_METHODS_TEXT, fixed = TRUE)
}

outlier_results_text <- function(ol, ce, sc) {
  lab <- function(set) { r <- Filter(function(x) identical(x$set, set), ol$scenarios); if (length(r)) r[[1]]$label else "All instruments" }
  trig <- unlist(ol$triggered); sig <- if (length(trig)) paste(c(q = "Cochran's Q", intercept = "the MR-Egger intercept", presso = "the MR-PRESSO global test")[trig], collapse = " and ") else "no signal"
  ne <- sum(vapply(ol$scenarios, function(x) isTRUE(x$eligible) && !identical(x$set, "all"), TRUE))
  ch <- ol$chosen_row; base <- ce[ce$method == "ivw_mre", , drop = FALSE]
  what <- if (is.null(ch) || identical(ol$chosen, "all")) "all instruments were kept" else sprintf("the %s set was adopted (%d variant%s removed: %s; excess reduction in Q %s; Q P = %s after removal, descriptive), with an IVW estimate of %s%s",
    ch$label, as.integer(ch$n_removed), if (ch$n_removed == 1) "" else "s", paste(unlist(ch$ids), collapse = ", "), format(round(ch$excess_reduction %||% NA_real_, 1), nsmall = 1), .fp(ch$q_p %||% NA_real_),
    if (NROW(ol$chosen_ivw)) .ci_phrase(ol$chosen_ivw[1, ], ol$chosen_ivw$scale[1]) else if (!is.null(ch$ivw)) sprintf("%s (%s to %s)", .fnum(ch$ivw, 3), .fnum(ch$ivw_lo, 3), .fnum(ch$ivw_hi, 3)) else "not available",
    if (nrow(base)) sprintf(", compared with %s in the primary analysis", .ci_phrase(base[1, ], sc)) else "")
  rule <- if (identical(ol$selected, "all")) "to keep all instruments" else sprintf("the %s set", lab(ol$selected))
  sprintf("Outlier analysis (started by %s): %d eligible set%s analysed. The pre-specified rule chose %s. %s%s.%s%s%s",
    sig, ne, if (ne == 1) " was" else "s were", rule, toupper(substr(what, 1, 1)), substring(what, 2),
    if (!is.null(ch) && !identical(ol$chosen, "all") && nzchar(ch$strength_flag %||% "")) sprintf(" After removal the instruments were weaker (mean F %s, I2GX %s: %s).", format(round(ch$mean_f, 1), nsmall = 1), format(round(ch$i2gx %||% NA_real_, 2), nsmall = 2), ch$strength_flag) else "",
    outlier_lookup_text(ol),
    if (!identical(ol$chosen, ol$selected)) (if (identical(ol$chosen, "all")) " The analyst kept all instruments instead of the rule's choice." else sprintf(" The analyst adopted the %s set instead of the rule's choice.", lab(ol$chosen))) else if (identical(ol$review, "awaiting review")) " The choice was not yet reviewed by the analyst." else "")
}


# ---- Round 44: comparison figures (FR-98), drawn from the saved record. Base graphics, written by the package's .fig_write. ----
.outl_rows <- function(ol) Filter(function(x) identical(x$set, "all") || isTRUE(x$eligible), ol$scenarios)
.outl_num <- function(x) if (is.null(x)) NA_real_ else suppressWarnings(as.numeric(x))

#' Rows: all instruments and every analysed set. Panels: IVW estimate with CI; I squared; MR-Egger intercept with CI and null line;
#' MR-PRESSO global P when any set has it. The adopted set is drawn in the accent colour, the rule's choice with an open marker.
#' Round 134 (A-090): two rows of panels below 170 mm (one row cut the titles at 140 mm); the height follows.
.outl_two_rows <- function(w_mm) isTRUE(w_mm < 170)
outlier_comparison_h <- function(ol, w_mm) { h <- max(50, 25 + 7 * length(.outl_rows(ol))); if (w_mm < 110) h <- max(60, 34 + 11 * length(.outl_rows(ol))); if (.outl_two_rows(w_mm)) 2 * h else h }
draw_outlier_comparison <- function(ol, unit, ratio = FALSE) {   # Round 134 (A-089): ratio = TRUE draws odds ratios on a log axis (the axis said odds ratio but showed log odds ratios)
  r <- .outl_rows(ol); k <- length(r); lab <- vapply(r, function(x) sprintf("%s (%d out)", if (identical(x$set, "consensus")) "Consensus" else x$label, as.integer(x$n_removed)), "")
  g <- function(f) vapply(r, function(x) .outl_num(x[[f]]), 0); pr <- g("presso_p"); np <- if (any(is.finite(pr))) 4L else 3L; tr <- if (ratio) exp else identity
  col <- ifelse(vapply(r, function(x) identical(x$set, ol$chosen), TRUE), "#2b3fc7", "grey25"); rule <- vapply(r, function(x) identical(x$set, ol$selected), TRUE)
  op <- graphics::par(no.readonly = TRUE); on.exit(graphics::par(op)); W <- graphics::par("din")[1]; two <- .outl_two_rows(W * 25.4); cl <- if (two) 2L else np
  graphics::par(cex = 0.7); nar <- W * 25.4 < 110; if (nar) lab <- paste0(.wrap_in(sub(" [(][0-9]+ out[)]$", "", lab), W * 0.25, 2L, cex = 0.9), sub("^.* ([(][0-9]+ out[)])$", "\n\\1", lab)); lw <- max(graphics::strwidth(lab, units = "inches", cex = 0.9)) + 0.2; pw <- (W - lw) / cl
  graphics::layout(if (two) matrix(c(1, 2, 3, if (np == 4L) 4 else 0), 2, byrow = TRUE) else matrix(seq_len(np), 1), widths = c(lw + pw, rep(pw, cl - 1L)))
  # the same margins in every panel, so that the rows of neighbouring panels stay level
  mains <- .wrap_in(c("Causal estimate (not used for the choice)", "Heterogeneity", "Directional pleiotropy", "MR-PRESSO global test")[seq_len(np)], pw - 0.08, 3L, cex = 0.85)
  xlabs <- .wrap_in(c(if (ratio) "IVW odds ratio (log scale)" else if (nchar(unit) <= 20L) paste("IVW,", unit) else "IVW estimate", "I squared (%)", "MR-Egger intercept", "-log10 P")[seq_len(np)], pw - 0.08, 3L)
  nl <- function(z) max(lengths(strsplit(z, "\n", fixed = TRUE))); nt <- nl(mains); nx <- nl(xlabs); i <- 0L
  panel <- function(b, lo, hi, ref = NA, ylabs = FALSE, xlim = NULL, log = FALSE) {
    graphics::par(cex = 0.7, las = 1, mar = rep(1, 4)); ln <- graphics::par("mai")[1]; i <<- i + 1L; n1 <- nl(xlabs[i])
    graphics::par(mai = c((2.4 + nx) * ln, if (ylabs) lw else 0.08, (0.6 + 0.95 * nt) * ln, 0.12), mgp = c(0.9 + n1, 0.6, 0))
    xl <- xlim %||% { v <- c(b, lo, hi, ref); v <- v[is.finite(v)]; if (log) v <- log(v); z <- if (length(v)) range(v) + c(-1, 1) * max(diff(range(v)) * 0.08, 1e-6) else c(0, 1); if (log) exp(z) else z }
    graphics::plot(NA, xlim = xl, ylim = c(k + 0.5, 0.5), yaxt = "n", xaxt = if (log) "n" else "s", xlab = xlabs[i], ylab = "", bty = "n", log = if (log) "x" else ""); if (log) .ratio_axis(); .axis_full(); graphics::title(mains[i], cex.main = 0.85, font.main = 1, line = 0.3)
    if (ylabs) for (z in seq_len(k)) graphics::axis(2, at = z, labels = lab[z], tick = FALSE, cex.axis = 0.9)   # one by one: axis() leaves out labels it finds too close
    if (is.finite(ref)) graphics::abline(v = ref, lty = 2, col = "grey55")
    ok <- is.finite(lo) & is.finite(hi); graphics::segments(lo[ok], which(ok), hi[ok], which(ok), col = col[ok], lwd = 1.3)
    graphics::points(b, seq_len(k), pch = ifelse(vapply(r, function(x) identical(x$set, ol$chosen), TRUE), ifelse(rule, 0, 15), ifelse(rule, 1, 16)), cex = 1.1, col = col, xpd = NA)
  }
  panel(tr(g("ivw")), tr(g("ivw_lo")), tr(g("ivw_hi")), ref = if (ratio) 1 else 0, ylabs = TRUE, log = ratio)
  panel(100 * g("i2"), NA, NA, xlim = c(0, 100))
  panel(g("int"), g("int_lo"), g("int_hi"), ref = 0, ylabs = two)
  if (np == 4L) panel(-log10(pr), NA, NA, ref = -log10(0.05))
}

#' Which detector flagged which variant (variants flagged by at least one detector; at most 40, most agreed first), with the variants
#' removed in the adopted set marked.
OUTLIER_AGREE_MAX <- 40L
outlier_agreement <- function(ol) {
  det <- Filter(function(x) x$set %in% names(OUTLIER_DETECTORS), ol$scenarios); if (!length(det)) return(NULL)
  ids <- unique(unlist(lapply(det, function(x) unlist(x$ids)))); if (!length(ids)) return(NULL)
  m <- vapply(det, function(x) ids %in% unlist(x$ids), logical(length(ids))); m <- matrix(m, nrow = length(ids), dimnames = list(ids, vapply(det, `[[`, "", "label")))
  ch <- Filter(function(x) identical(x$set, ol$chosen), ol$scenarios); rm <- if (length(ch)) unlist(ch[[1]]$ids) else character()
  o <- order(-rowSums(m), rownames(m)); m <- m[o, , drop = FALSE]; shown <- min(nrow(m), OUTLIER_AGREE_MAX)
  list(m = m[seq_len(shown), , drop = FALSE], removed = rownames(m)[seq_len(shown)] %in% rm, total = nrow(m))
}
draw_outlier_agreement <- function(ag) {
  m <- ag$m; k <- nrow(m); d <- ncol(m)
  op <- graphics::par(mar = c(1, 8.6, 9, 1), cex = 0.72, las = 1); on.exit(graphics::par(op))
  rw <- 1.05 * max(graphics::strwidth(rownames(m), units = "inches", cex = 0.85)) / .mar_line() + 1.5; if (rw > 8.6) graphics::par(mar = c(1, min(rw, 0.6 * graphics::par("din")[1] / .mar_line()), 9, 1))   # Round 134 (A-178): long variant names (position and alleles)
  graphics::plot(NA, xlim = c(0.5, d + 1.5), ylim = c(k + 0.5, 0.5), xaxt = "n", yaxt = "n", xlab = "", ylab = "", bty = "n")
  for (i in seq_len(k)) graphics::axis(2, at = i, labels = rownames(m)[i], tick = FALSE, cex.axis = 0.85); graphics::axis(3, at = c(seq_len(d), d + 1), labels = c(colnames(m), "Removed"), tick = FALSE, las = 2, cex.axis = 0.85)
  for (j in seq_len(d)) graphics::points(rep(j, k), seq_len(k), pch = ifelse(m[, j], 15, 0), cex = 1.3, col = ifelse(m[, j], "grey20", "grey50"))
  graphics::points(rep(d + 1, k), seq_len(k), pch = ifelse(ag$removed, 16, 1), cex = 1.2, col = ifelse(ag$removed, "#2b3fc7", "grey50"))
}

#' Round 47: radial plot (Bowden et al. 2018): x = |beta_x| / se_y, y = the variant's ratio estimate times x, so the IVW estimate (first-order
#' weights) is the slope of a line through the origin. Variants flagged by any detector are filled orange; those removed in the adopted set
#' are ringed. This is a drawing of the saved data, not a new estimate.
outlier_radial_mm <- function(w_mm) round(w_mm * 0.75) + (if (w_mm < 120) 20 else 0)   # Round 134 (A-128): room for a title on more lines in a narrow figure
draw_outlier_radial <- function(pay, ol, unit) {   # Round 96: ol may be NULL (radial MR without an outlier analysis)
  v <- Filter(function(x) isTRUE(x$keep), pay$variants); bx <- vapply(v, function(x) .outl_num(x$bx), 0); by <- vapply(v, function(x) .outl_num(x$by), 0); sy <- vapply(v, function(x) .outl_num(x$sy), 0)
  id <- vapply(v, function(x) as.character(x$id), ""); xr <- abs(bx) / sy; yr <- (by / bx) * xr
  rk <- radial_marks(pay)   # Round 118 (I-82): without an outlier analysis, the variants radial IVW flagged and the radial MR-Egger line
  fl <- if (is.null(ol)) rk$ids else unique(unlist(lapply(Filter(function(x) x$set %in% names(OUTLIER_DETECTORS), ol$scenarios), function(x) unlist(x$ids))))
  ch <- if (is.null(ol)) list() else Filter(function(x) identical(x$set, ol$chosen), ol$scenarios); rm <- if (length(ch)) unlist(ch[[1]]$ids) else character()
  iv <- Filter(function(e) identical(e$method, "ivw_mre") && identical(e$estimand, "causal_effect"), pay$estimates); b <- if (length(iv)) .outl_num(iv[[1]]$estimate) else sum(bx * by / sy^2) / sum(bx^2 / sy^2)
  op <- graphics::par(mar = c(3.7, 4.9, 0.8, 0.8), mgp = c(2.3, 0.6, 0), cex = 0.78, las = 1); on.exit(graphics::par(op))
  # Round 134 (A-128): both axis titles ran past the edges of the image at 85 mm
  .tick_room(c(0, max(xr) * 1.05)); xy <- .xy_fit("Square root of weight (absolute exposure effect / SE of the outcome effect)", "Ratio estimate x square root of weight"); xt <- xy$x; yt <- xy$y; eg <- is.null(ol) && !is.null(rk$egger)
  lg <- .leg_fit(if (is.null(ol)) c(sprintf("IVW slope (%s)", .fnum(b)), if (eg) sprintf("Radial MR-Egger (slope %s)", .fnum(rk$egger[["b"]])), if (any(id %in% fl)) "flagged by radial IVW") else c(sprintf("IVW slope (%s)", .fnum(b)), if (any(id %in% fl)) "flagged by a detector", if (any(id %in% rm)) "removed in the adopted set"), graphics::par("pin")[1])   # Round 134 (A-253): only the symbols that are drawn
  # Round 122 (I-455): room below the points for the legend, so it covers none of them
  nl <- if (is.null(ol)) 1L + (!is.null(rk$egger)) + any(id %in% fl) else 1L + any(id %in% fl) + any(id %in% rm); yr0 <- range(c(yr, 0, b * max(xr)), na.rm = TRUE); hl <- min(0.45, nl * lg$rows * graphics::par("cin")[2] * 0.78 * lg$cex * 1.15 / graphics::par("pin")[2] + 0.03)
  graphics::plot(xr, yr, type = "n", xlim = c(0, max(xr) * 1.05), ylim = c(yr0[1] - diff(yr0) * hl / (1 - hl), yr0[2]), xlab = xt, ylab = "", bty = "l"); graphics::title(ylab = yt$text, line = 3.6)
  # Round 134 (A-347): smaller and lighter points above 100 variants, and the lines over them; 1,000 points covered the line
  dz <- .dense_scale(length(xr)); graphics::abline(h = 0, col = "grey75")
  f <- id %in% fl; graphics::points(xr[!f], yr[!f], pch = 16, cex = 1.1 * dz, col = if (dz < 1) "grey55" else "grey30"); graphics::points(xr[f], yr[f], pch = 16, cex = max(0.8, 1.3 * dz), col = "#c97a40")
  graphics::abline(a = 0, b = b, col = "#2b3fc7", lwd = 2); if (eg) graphics::abline(a = rk$egger[["a"]], b = rk$egger[["b"]], col = "#c2703a", lwd = 2, lty = 2)
    # Round 113: larger points
  r <- id %in% rm; if (any(r)) graphics::points(xr[r], yr[r], pch = 1, cex = 1.7, lwd = 1.3, col = "#2b3fc7")
  if (is.null(ol)) { k <- c(TRUE, eg, any(f))
    graphics::legend("bottomright", legend = lg$nm,
                     col = c("#2b3fc7", "#c2703a", "#c97a40")[k], lty = c(1, 2, NA)[k], pch = c(NA, NA, 16)[k], lwd = c(2, 2, NA)[k], bty = "n", cex = lg$cex) } else
  graphics::legend("bottomright", legend = lg$nm, col = c("#2b3fc7", "#c97a40", "#2b3fc7")[c(TRUE, any(f), any(r))],
                   lty = c(1, NA, NA)[c(TRUE, any(f), any(r))], pch = c(NA, 16, 1)[c(TRUE, any(f), any(r))], lwd = c(2, NA, 1.3)[c(TRUE, any(f), any(r))], bty = "n", cex = lg$cex)
}

#' Round 47: leave-one-out before and after removal. Each row is one IVW estimate with one variant left out (from the leave-one-out task of
#' the primary pair and of the adopted set); vertical lines are the estimates with all variants of each set.
draw_outlier_loo <- function(lb, la, fb, fa, unit, ratio = FALSE) {   # Round 134 (A-089): odds ratios on a log axis, as in the leave-one-out plot
  if (ratio) { lb$loo_b <- exp(lb$loo_b); la$loo_b <- exp(la$loo_b); fb <- exp(fb); fa <- exp(fa) }
  op <- graphics::par(mar = c(3.4, 9, 0.8, 1), mgp = c(1.9, 0.6, 0), cex = 0.75, las = 1); on.exit(graphics::par(op)); xlb <- .xlab_fit(unit)
  xl <- range(c(lb$loo_b, la$loo_b, fb, fa), na.rm = TRUE); if (ratio) xl <- log(xl); xl <- xl + c(-1, 1) * max(diff(xl) * 0.08, 1e-6); if (ratio) xl <- exp(xl)
  graphics::plot(NA, xlim = xl, ylim = c(2.6, 0.4), yaxt = "n", xaxt = if (ratio) "n" else "s", xlab = xlb, ylab = "", bty = "n", log = if (ratio) "x" else ""); if (ratio) .ratio_axis(); .axis_full()
  graphics::axis(2, at = 1:2, labels = c(sprintf("All instruments (%d)", nrow(lb)), sprintf("Adopted set (%d)", nrow(la))), tick = FALSE)
  set.seed(1); jb <- 1 + stats::runif(nrow(lb), -0.22, 0.22); ja <- 2 + stats::runif(nrow(la), -0.22, 0.22)   # fixed jitter, for display only
  graphics::points(lb$loo_b, jb, pch = 16, cex = 0.6, col = "grey35"); graphics::points(la$loo_b, ja, pch = 16, cex = 0.6, col = "grey35")
  graphics::segments(fb, 0.65, fb, 1.35, col = "#2b3fc7", lwd = 2); graphics::segments(fa, 1.65, fa, 2.35, col = "#2b3fc7", lwd = 2)
}

#' The legends (FR-98), numbered from s, named by figure: comparison, agreement, radial, loo (only those drawn).
outlier_legends <- function(ol, cx, s, ag, loo = FALSE) {
  for (v in c("exName", "outName")) cx$p[[v]] <- gsub("%", "%%", as.character(cx$p[[v]] %||% ""), fixed = TRUE)   # Round 134 (A-136): the texts are formats until the figure numbers are filled in
  out <- c(comparison = sprintf("Supplementary Figure S%%d. Outlier analysis of %s on %s: one row per analysed set of instruments (all instruments and every set that removed at most 20%%%% of them and left at least 5). Panels show the IVW estimate with its confidence interval, which the selection rule did not use; I squared; and the MR-Egger intercept with its confidence interval%s. The adopted set is in blue with square markers; an open marker shows the rule's choice. Heterogeneity and intercept values after removal are descriptive only.",
            cx$p$exName, cx$p$outName, if (any(vapply(ol$scenarios, function(x) is.finite(.outl_num(x$presso_p)), TRUE))) ", and the MR-PRESSO global test (-log10 P; dashed line at P = 0.05)" else ""))
  if (!is.null(ag)) out["agreement"] <- sprintf("Supplementary Figure S%%d. Variants flagged by each outlier detector for %s on %s (filled square: flagged). The last column marks the variants removed in the adopted set.%s", cx$p$exName, cx$p$outName,
            if (ag$total > nrow(ag$m)) sprintf(" The %d variants flagged most often are shown; all %d are in outliers_flagged.csv.", nrow(ag$m), ag$total) else "")
  out["radial"] <- sprintf("Supplementary Figure S%%d. Radial plot of %s on %s [Bowden 2018a]: each point is one variant, with the square root of its first-order weight on the x axis and its ratio estimate multiplied by that on the y axis, so the IVW estimate is the slope of the line through the origin. Orange points were flagged by at least one outlier detector; ringed points were removed in the adopted set.", cx$p$exName, cx$p$outName)
  if (loo) out["loo"] <- sprintf("Supplementary Figure S%%d. Leave-one-out analysis of %s on %s before and after outlier removal: each point is the IVW estimate with one variant left out, for all instruments and for the adopted set; vertical lines are the estimates using every variant of each set. Points are spread vertically for legibility only.", cx$p$exName, cx$p$outName)
  stats::setNames(sprintf(out, s + seq_along(out) - 1L), names(out))
}

#' Round 47: whether both the primary pair and the adopted set have a leave-one-out analysis (for the before-and-after figure).
outlier_has_loo <- function(cx) { ol <- cx$outl; !is.null(ol) && !identical(ol$chosen, "all") && !is.null(ol$chosen_pay) && !is.null(loo_facts(cx)) && !is.null(loo_facts(list(pay = ol$chosen_pay))) }

# ---- Round 49: nearest gene and other-trait associations of the flagged variants (FR-93, FR-106, FR-112) -------------------------
# Only the rsIDs of flagged variants are sent: to Ensembl VEP (GRCh37) for the nearest gene and to OpenGWAS (ieugwasr::phewas, with the
# analyst's token) for associations at P < 5e-8. The app does not decide whether a variant is horizontally or vertically pleiotropic:
# it lists the associations so that the analyst can judge (FR-106).
OUTLIER_PHEWAS_P <- 5e-8
outlier_flagged_ids <- function(ol) unique(unlist(lapply(Filter(function(x) x$set %in% names(OUTLIER_DETECTORS), ol$scenarios), function(x) unlist(x$ids))))
outlier_lookup <- function(ol, jwt, backend = ogw_backend(), exclude = character(), offline = FALSE) {
  ids <- outlier_flagged_ids(ol); rs <- ids[grepl("^rs[0-9]+$", ids)]
  if (!length(ids)) stop("No variant was flagged, so there is nothing to look up.")
  # Round 119 (full speed check, watcher): offline mode sends nothing; an earlier lookup stays as saved
  if (isTRUE(offline)) stop("Offline mode is on in Settings, so the genes and other traits were not looked up. Turn it off to look them up; an earlier lookup stays as saved.", call. = FALSE)
  if (!length(rs)) stop("The flagged variants have no rsIDs (for example simulated traits), so genes and other-trait associations cannot be looked up.")
  out <- data.frame(variant_id = rs, nearest_gene = NA_character_, chr = NA_character_, pos = NA_real_, n_other_traits = NA_integer_, top_other_traits = NA_character_, stringsAsFactors = FALSE)
  notes <- character()
  g <- tryCatch(backend$genes(rs), error = function(e) { notes <<- c(notes, paste("Nearest genes could not be looked up (Ensembl):", substr(conditionMessage(e), 1, 160))); NULL })
  if (!is.null(g) && nrow(g)) { m <- match(out$variant_id, g$rsid); out$nearest_gene <- g$gene[m]; out$chr <- g$chr[m]; out$pos <- g$pos[m] }
  if (is.null(jwt)) notes <- c(notes, "Other-trait associations need an OpenGWAS token (Settings); they were not looked up.") else {
    ph <- tryCatch(backend$phewas(rs, OUTLIER_PHEWAS_P, jwt), error = function(e) { notes <<- c(notes, ogw_friendly(e)); NULL })
    if (!is.null(ph)) {
      ph <- ph[is.finite(suppressWarnings(as.numeric(ph$p))) & as.numeric(ph$p) < OUTLIER_PHEWAS_P & !(ph$id %in% exclude), , drop = FALSE]
      for (i in seq_len(nrow(out))) { x <- ph[ph$rsid == out$variant_id[i], , drop = FALSE]; x <- x[order(as.numeric(x$p)), , drop = FALSE]; x <- x[!duplicated(x$trait), , drop = FALSE]
        out$n_other_traits[i] <- nrow(x); out$top_other_traits[i] <- if (nrow(x)) paste(sprintf("%s (P %s)", x$trait[seq_len(min(5, nrow(x)))], .peq(x$p[seq_len(min(5, nrow(x)))], function(z) formatC(z, digits = 2, format = "e"))), collapse = "; ") else "" } } }
  list(rows = out, notes = notes, date = format(Sys.Date()), skipped = setdiff(ids, rs), sources = c(genes = "Ensembl VEP REST, GRCh37", traits = sprintf("OpenGWAS PheWAS (ieugwasr::phewas), P < %s", format(OUTLIER_PHEWAS_P))))
}

#' Registers every file of the module folder in the study manifest (so the integrity check covers them).
outlier_register <- function(study_dir, rel) { f <- list.files(file.path(study_dir, rel), recursive = TRUE); if (length(f)) manifest_register(study_dir, file.path(rel, f), role = "outlier_analysis"); invisible(f) }

#' Round 49: adds the lookup to the flag ledger (nearest gene, number and top other-trait associations) and saves it on its own.
outlier_write_lookup <- function(study_dir, parent, lk) {
  rel <- file.path("03_pairs", parent, "08_outlier_analysis"); fl <- file.path(study_dir, rel, "01_flagged", "outliers_flagged.csv"); if (!file.exists(fl)) return(invisible(NULL))
  led <- utils::read.csv(fl, stringsAsFactors = FALSE); m <- match(led$variant_id, lk$rows$variant_id)
  led$nearest_gene <- lk$rows$nearest_gene[m]; led$n_other_traits <- lk$rows$n_other_traits[m]; led$top_other_traits <- lk$rows$top_other_traits[m]
  utils::write.csv(led, fl, row.names = FALSE, na = "")
  utils::write.csv(cbind(lk$rows, looked_up = lk$date, genes_from = lk$sources[["genes"]], traits_from = lk$sources[["traits"]]), file.path(study_dir, rel, "01_flagged", "flagged_annotations.csv"), row.names = FALSE, na = "")
  outlier_register(study_dir, rel)
}

#' Round 49: report sentences for the lookup (Methods once; Results per pair).
OUTLIER_LOOKUP_METHODS <- "For the flagged variants, the nearest gene was taken from the Ensembl Variant Effect Predictor (GRCh37) and associations with other traits at P < 5e-8 from the OpenGWAS PheWAS (ieugwasr::phewas), excluding the exposure and outcome datasets, so that the analyst could judge whether a variant was more likely horizontally or vertically pleiotropic; this judgement was not automated."
outlier_lookup_text <- function(ol) {
  L <- ol$lookup; if (is.null(L) || !length(L$rows)) return("")
  it <- vapply(L$rows, function(r) sprintf("%s (%s; %s)", r$variant_id, if (is.null(r$nearest_gene) || is.na(r$nearest_gene)) "gene not found" else r$nearest_gene,
               if (is.null(r$n_other_traits) || is.na(r$n_other_traits)) "other traits not looked up" else sprintf("%d other trait%s", as.integer(r$n_other_traits), if (identical(as.integer(r$n_other_traits), 1L)) "" else "s")), "")
  sprintf(" Flagged variants, with nearest gene and number of other traits at P < 5e-8 (looked up on %s): %s.", L$date, paste(it, collapse = ", "))
}

#' Round 118 (I-82): what radial MR left in the payload: the variants radial IVW flagged (its diagnostic note) and the radial
#' MR-Egger line (intercept and slope, on the radial scale), when those methods ran.
radial_marks <- function(pay) {
  dg <- pay$diagnostics %||% list(); g <- function(m, n) Filter(function(x) identical(x$method, m) && identical(x$name, n), dg)
  o <- g("radial", "radial_outliers"); if (!length(o)) o <- g("radegger", "radial_outliers")
  ids <- if (length(o) && !is.null(o[[1]]$note) && !is.na(o[[1]]$note[1])) strsplit(as.character(o[[1]]$note[1]), ";", fixed = TRUE)[[1]] else character()
  ic <- g("radegger", "radial_intercept"); sl <- Filter(function(e) identical(e$method, "radegger") && identical(e$estimand, "causal_effect"), pay$estimates %||% list())
  eg <- if (length(ic) && length(sl)) c(a = .outl_num(ic[[1]]$value), b = .outl_num(sl[[1]]$estimate)) else NULL
  if (!is.null(eg) && !all(is.finite(eg))) eg <- NULL
  list(ids = trimws(ids[nzchar(trimws(ids))]), egger = eg) }

# ---- Round 119 (I-118): instrument screen for other traits (PheWAS) with PhenoScanner's options and today's sources ----
# PhenoScanner (Staley 2016, Kamat 2019) is offline. Its query types (variants, gene, region), catalogues, P threshold, proxies and build are
# offered here with OpenGWAS PheWAS (GWAS, eQTL, pQTL and metabolite batches; token), the GWAS Catalog REST API v2 (no token), LDlink LDproxy
# (proxies; free LDlink token kept in memory for this session only, never in a file), Ensembl REST (annotation, positions, frequencies) and
# OLS (EFO categories). Every answer is cached in the study (L4) with its access date. Only rsIDs, positions, gene names or regions leave
# the computer. The analyst decides which traits count; nothing is dropped automatically.
SCREEN_CATS <- c(GWAS = "GWAS diseases and traits", eQTL = "gene expression (eQTL)", pQTL = "proteins (pQTL)", mQTL = "metabolites (mQTL)", methQTL = "DNA methylation (methQTL)", None = "variant annotation only")
SCREEN_POPS <- c("AFR", "AMR", "EAS", "EUR", "SAS")
SCREEN_METHQTL_NOTE <- "DNA methylation QTL (methQTL): no public methQTL source answers queries by variant today (GoDMC offers downloads only), so this catalogue was not searched."
.ld_mem <- new.env()
ldlink_token_set <- function(tok) { if (is.null(tok) || !nzchar(tok)) rm(list = intersect("tok", ls(.ld_mem)), envir = .ld_mem) else { if (!grepl("^[A-Za-z0-9]+$", tok)) stop("The LDlink token has characters a token cannot have."); assign("tok", tok, envir = .ld_mem) }; invisible(TRUE) }
# Round 138 (A-585): the screen runs in a background process, which has its own memory: the token given on the screen was never used there, and
# the result said that none was given. It now goes the way of the OpenGWAS token: in the environment of that one process, and out of it at once.
ldlink_token_vars <- function() { tk <- ldlink_token_get(); if (is.null(tk)) list() else list(MRGUI_LDLINK_TOKEN = tk) }
ldlink_token_get <- function() if (exists("tok", envir = .ld_mem, inherits = FALSE)) get("tok", envir = .ld_mem) else NULL
screen_catalogue_of <- function(id) ifelse(grepl("^eqtl-", id), "eQTL", ifelse(grepl("^prot-", id), "pQTL", ifelse(grepl("^met-", id), "mQTL", "GWAS")))

screen_settings_clean <- function(s) {
  q <- s$query %||% "instruments"; if (!q %in% c("instruments", "list", "gene", "region")) stop("Unknown query type.")
  cats <- intersect(unlist(s$catalogues %||% "GWAS"), names(SCREEN_CATS)); if (!length(cats)) stop("Choose at least one catalogue (or None for the variant annotation only).")
  pm <- s$p_mode %||% "1e-5"; if (!pm %in% c("1e-5", "5e-8", "bonferroni", "custom")) stop("Unknown P-value option.")
  p <- switch(pm, "1e-5" = 1e-5, "5e-8" = 5e-8, bonferroni = NA_real_, custom = suppressWarnings(as.numeric(s$p)))
  if (pm == "custom" && !(is.finite(p) && p > 0 && p <= 1)) stop("The P-value threshold must be above 0 and at most 1.")
  pr <- s$proxies %||% list(); on <- isTRUE(pr$on); pop <- pr$pop %||% "EUR"; r2 <- suppressWarnings(as.numeric(pr$r2 %||% 0.8))
  if (on && !pop %in% SCREEN_POPS) stop("Choose a 1000 Genomes ancestry: AFR, AMR, EAS, EUR or SAS."); if (on && !(is.finite(r2) && r2 >= 0.5 && r2 <= 1)) stop("The proxy r2 must be between 0.5 and 1.")
  items <- trimws(unlist(strsplit(as.character(unlist(s$items %||% "")), "[,;[:space:]]+"))); items <- unique(items[nzchar(items)])
  if (q != "instruments" && !length(items)) stop("Give the variants, gene or region to look up.")
  if (q == "list" && any(!grepl("^rs[0-9]+$|^(chr)?[0-9XY]{1,2}:[0-9]+$", items))) stop("Variants must be rsIDs (rs1421085) or chr:pos (16:53800954).")
  if (q == "region") { ok <- grepl("^(chr)?[0-9XY]{1,2}:[0-9]+-[0-9]+$", items); if (!all(ok)) stop("A region must be chr:start-end, for example 16:53700000-54200000.")
    w <- vapply(items, function(x) { a <- as.numeric(strsplit(sub("^.*:", "", x), "-")[[1]]); a[2] - a[1] }, 0); if (any(w <= 0 | w > 1e6)) stop("A region must be at most 1 Mb, as PhenoScanner.") }
  src <- intersect(unlist(s$sources %||% c("opengwas", "gwascatalog")), c("opengwas", "gwascatalog")); if (!length(src) && !identical(cats, "None")) stop("Choose at least one source.")
  list(query = q, items = items, catalogues = cats, p_mode = pm, p = p, proxies = list(on = on, pop = pop, r2 = r2), build = if (grepl("38", s$build %||% "37")) "GRCh38" else "GRCh37", sources = src, refresh = isTRUE(s$refresh))
}
.ens_base <- function(build) if (identical(build, "GRCh38")) "https://rest.ensembl.org" else "https://grch37.rest.ensembl.org"
# I-403: requests wait NET_CONNECT_S (studio_core.R) for a connection; httr's default of 10 s failed on a weak connection
.jget <- function(url, query = list(), timeout = 60) { r <- httr::GET(url, query = query, httr::add_headers(Accept = "application/json"), httr::timeout(timeout), httr::config(connecttimeout = NET_CONNECT_S)); httr::stop_for_status(r); httr::content(r, as = "parsed", simplifyVector = FALSE) }
.num1_ol <- function(x) { x <- suppressWarnings(as.numeric(x)); if (length(x)) x[1] else NA_real_ }
# Round 144 (A-615): R writes 500000 as 5e+05 and 54000000 as 5.4e+07 into an address, and the services refuse that; positions are written in full
.whole_txt <- function(x) if (is.numeric(x)) sprintf("%.0f", x) else as.character(x)
# Round 144 (A-616): only variants whose own position lies in the region asked for; the GWAS Catalog answers with its whole list when it cannot read a position
.in_region <- function(loc, chr, s, e) any(vapply(loc %||% list(), function(l) identical(as.character(l$chromosome_name %||% ""), as.character(chr)) && isTRUE(as.numeric(l$chromosome_position %||% NA) >= as.numeric(s)) && isTRUE(as.numeric(l$chromosome_position) <= as.numeric(e)), TRUE))
screen_backend <- function() list(
  gc_assoc = function(rs) { out <- list(); pg <- 0; repeat { d <- .jget("https://www.ebi.ac.uk/gwas/rest/api/v2/associations", list(rs_id = rs, size = 200, page = pg)); a <- d$`_embedded`$associations %||% list()
      out <- c(out, lapply(a, function(x) { b <- as.character(x$beta %||% ""); bn <- .num1_ol(sub("^\\s*([0-9.eE+-]+).*$", "\\1", b)); if (grepl("decrease", b)) bn <- -bn
        ea <- sub("^.*-", "", unlist(x$snp_effect_allele %||% list(NA_character_))[1]); ef <- x$efo_traits %||% list()
        list(query_snp = rs, trait = paste(unlist(x$reported_trait %||% list()), collapse = "; "), efo = paste(vapply(ef, function(e) e$efo_trait %||% "", ""), collapse = "; "), efo_id = paste(vapply(ef, function(e) e$efo_id %||% "", ""), collapse = ";"),
             study = x$accession_id %||% NA_character_, pmid = x$pubmed_id %||% NA_character_, author = x$first_author %||% NA_character_, ea = if (is.na(ea) || ea == "?") NA_character_ else ea, beta = bn, se = NA_real_, p = .num1_ol(x$p_value), dataset_id = x$accession_id %||% NA_character_, gene = paste(unlist(x$mapped_genes %||% list()), collapse = ";"), catalogue = "GWAS", source = "GWAS Catalog") }))
      pg <- pg + 1; if (pg >= (d$page$totalPages %||% 1) || pg >= 25) break; Sys.sleep(0.1) }; out },
  gc_region = function(chr, s, e) { out <- character(); pg <- 0; repeat { d <- .jget("https://www.ebi.ac.uk/gwas/rest/api/v2/single-nucleotide-polymorphisms", list(chromosome = chr, bp_start = .whole_txt(s), bp_end = .whole_txt(e), size = 500, page = pg), timeout = 180)   # Round 145 (A-618): one region took up to 51 seconds on a busy day
      out <- c(out, vapply(Filter(function(x) .in_region(x$locations, chr, s, e), d$`_embedded`$snps %||% list()), function(x) as.character(x$rs_id %||% ""), "")); pg <- pg + 1; if (pg >= (d$page$totalPages %||% 1) || pg >= 20) break }; unique(out[grepl("^rs[0-9]+$", out)]) },
  phewas = function(variants, p, jwt) as.data.frame(ieugwasr::phewas(variants, pval = p, opengwas_jwt = jwt), stringsAsFactors = FALSE),
  ens_rsid = function(chr, pos, build) { g <- .jget(sprintf("%s/overlap/region/human/%s:%s-%s", .ens_base(build), chr, .whole_txt(pos), .whole_txt(pos)), list(feature = "variation")); ids <- vapply(g, function(x) as.character(x$id %||% ""), ""); ids <- ids[grepl("^rs[0-9]+$", ids)]; if (length(ids)) ids[1] else NA_character_ },
  ens_gene = function(g, build) { x <- if (grepl("^ENSG", g)) .jget(sprintf("%s/lookup/id/%s", .ens_base(build), g)) else .jget(sprintf("%s/lookup/symbol/homo_sapiens/%s", .ens_base(build), g)); list(chr = as.character(x$seq_region_name), start = as.numeric(x$start), end = as.numeric(x$end), symbol = x$display_name %||% g, id = x$id %||% g) },
  # Round 144 (A-616): the same region in the other genome build (Ensembl assembly map); pieces of a split region are put together
  ens_map = function(region, from, to) { a <- strsplit(sub("^.*:", "", region), "-")[[1]]; chr <- sub(":.*$", "", region); d <- .jget(sprintf("%s/map/human/%s/%s:%s..%s:1/%s", .ens_base(from), from, chr, a[1], a[2], to))
    m <- Filter(function(z) identical(as.character(z$seq_region_name), chr), lapply(d$mappings %||% list(), function(z) z$mapped)); if (!length(m)) stop(sprintf("the region %s has no counterpart in %s", region, to))
    lo <- min(vapply(m, function(z) as.numeric(z$start), 0)); hi <- max(vapply(m, function(z) as.numeric(z$end), 0)); w <- diff(as.numeric(a)); if (hi - lo > 2 * w + 1e5) stop(sprintf("the region %s lies in several places in %s", region, to)); sprintf("%s:%.0f-%.0f", chr, lo, hi) },
  ens_var = function(ids, build) { r <- httr::POST(sprintf("%s/variation/homo_sapiens", .ens_base(build)), body = list(ids = as.list(ids)), encode = "json", query = list(pops = 1), httr::add_headers(Accept = "application/json"), httr::timeout(90), httr::config(connecttimeout = NET_CONNECT_S)); httr::stop_for_status(r)
      x <- httr::content(r, as = "parsed", simplifyVector = FALSE)
      lapply(x, function(v) { m <- Filter(function(z) grepl("^([0-9]{1,2}|X|Y)$", z$seq_region_name %||% ""), v$mappings %||% list()); m1 <- if (length(m)) m[[1]] else list(); fr <- list()
        for (pp in SCREEN_POPS) { z <- Filter(function(y) identical(y$population, paste0("1000GENOMES:phase_3:", pp)), v$populations %||% list()); fr[[pp]] <- if (length(z)) paste(vapply(z, function(y) sprintf("%s=%.3f", y$allele, as.numeric(y$frequency)), ""), collapse = ",") else NA_character_ }
        c(list(chr = m1$seq_region_name %||% NA_character_, pos = .num1_ol(m1$start), alleles = m1$allele_string %||% NA_character_, consequence = v$most_severe_consequence %||% NA_character_, maf = .num1_ol(v$MAF), minor = v$minor_allele %||% NA_character_), fr) }) },
  ldproxy = function(rs, pop, r2, tok, build) { r <- httr::GET("https://ldlink.nih.gov/LDlinkRest/ldproxy", query = list(var = rs, pop = pop, r2_d = "r2", window = "500000", genome_build = if (identical(build, "GRCh38")) "grch38" else "grch37", token = tok), httr::timeout(120), httr::config(connecttimeout = NET_CONNECT_S)); httr::stop_for_status(r)
      tx <- httr::content(r, as = "text", encoding = "UTF-8"); if (grepl("\"error\"", tx)) stop(sub('.*"error"\\s*:\\s*"([^"]*)".*', "\\1", tx)); d <- utils::read.delim(text = tx, stringsAsFactors = FALSE)
      d <- d[is.finite(d$R2) & d$R2 >= r2 & d$RS_Number != rs & grepl("^rs", d$RS_Number), , drop = FALSE]; lapply(seq_len(nrow(d)), function(i) list(proxy = d$RS_Number[i], r2 = d$R2[i], alleles = d$Correlated_Alleles[i])) },
  ols_anc = function(efo) { pre <- sub("_.*$", "", efo); iri <- if (pre == "EFO") paste0("http://www.ebi.ac.uk/efo/", efo) else paste0("http://purl.obolibrary.org/obo/", efo)
      d <- .jget(sprintf("https://www.ebi.ac.uk/ols4/api/ontologies/efo/terms/%s/hierarchicalAncestors", gsub("%", "%25", utils::URLencode(iri, reserved = TRUE), fixed = TRUE)), list(size = 200)); vapply(d$`_embedded`$terms %||% list(), function(t) as.character(t$label %||% ""), "") })
SCREEN_CAT_RULES <- c("neoplasm|cancer" = "Cancer", "cardiovascular disease|heart disease|vascular disease" = "Cardiovascular disease", "psychiatric|mental or behavioural" = "Mental and behavioural disorders",
  "nervous system" = "Nervous system disorders", "metabolic disease|nutritional or metabolic" = "Metabolic disorders", "immune system|autoimmune" = "Immune disorders", "respiratory" = "Respiratory disorders",
  "digestive system" = "Digestive disorders", "musculoskeletal|skeletal system" = "Musculoskeletal disorders", "urinary system|kidney" = "Kidney and urinary disorders", "endocrine system" = "Endocrine disorders",
  "infectious disease" = "Infections", "integumentary|skin disease" = "Skin disorders", "eye disease|visual system" = "Eye disorders", "reproductive system|pregnancy" = "Reproductive and pregnancy", "hematologic disease" = "Blood disorders",
  "lipid or lipoprotein measurement|lipid measurement" = "Lipids", "body weights and measures|body composition|anthropometric" = "Body size and composition", "cardiovascular measurement|blood pressure" = "Cardiovascular measurements",
  "hematological measurement|blood cell" = "Blood cell measurements", "inflammatory biomarker|inflammatory marker" = "Inflammation", "protein measurement" = "Protein measurements", "metabolite measurement|metabolite" = "Metabolite measurements",
  "cognit" = "Cognition", "behavio|lifestyle|smoking|alcohol" = "Behaviour and lifestyle", "sleep" = "Sleep", "measurement" = "Other measurements", "disease|disorder" = "Other disorders")
# Round 119 (full speed check): the OpenGWAS answers of one queried variant as association records, each column converted once (the
# records are the same as when each row was converted on its own: 45,000 hits took 109 s, mostly per-row work).
.screen_ogw_assoc <- function(dd, x) { n <- nrow(dd); if (!n) return(list())
  chr <- function(v) if (is.null(v)) rep(NA_character_, n) else as.character(v); num <- function(v) if (is.null(v)) rep(NA_real_, n) else suppressWarnings(as.numeric(v))
  qs <- if (grepl("^rs", x)) rep(x, n) else as.character(dd$rsid); tr <- as.character(dd$trait); id <- as.character(dd$id); ea <- chr(dd$ea); oa <- chr(dd$nea)
  be <- num(dd$beta); se <- num(dd$se); p <- num(dd$p); nn <- num(dd$n); ct <- screen_catalogue_of(id)
  lapply(seq_len(n), function(i) list(query_snp = qs[i], trait = tr[i], efo = NA_character_, efo_id = NA_character_, study = id[i], pmid = NA_character_, author = NA_character_,
    ea = ea[i], oa = oa[i], beta = be[i], se = se[i], p = p[i], n = nn[i], dataset_id = id[i], gene = NA_character_, catalogue = ct[i], source = "OpenGWAS PheWAS")) }
# One table row per association record, built a column at a time (same columns and types as one data.frame per record bound with rbind).
.screen_hits_df <- function(H) { one <- function(h, k) { v <- h[[k]]; if (is.null(v) || !length(v)) NA else v[[1]] }
  # text columns stay text when every value is missing (records read back from the lookup cache lose their missing fields)
  g <- function(k) as.character(unlist(lapply(H, one, k), use.names = FALSE)); gn <- function(k) vapply(H, function(h) as.numeric(one(h, k)), 0)
  data.frame(found_snp = g("query_snp"), trait = g("trait"), efo = g("efo"), efo_id = g("efo_id"), study = g("study"), pmid = as.character(g("pmid")), author = g("author"), ea = g("ea"), oa = g("oa"), beta = gn("beta"), se = gn("se"), p = gn("p"),
             n = gn("n"), dataset_id = g("dataset_id"), gene = g("gene"), catalogue = g("catalogue"), source = g("source"), stringsAsFactors = FALSE) }
# f(i) evaluated once per distinct combination of the given columns, then copied to every row with that combination.
.screen_by_key <- function(cols, f, value) { n <- length(cols[[1]]); if (!n) return(vector(mode(value), 0L))
  k <- do.call(paste, c(lapply(cols, function(v) ifelse(is.na(v), "\001NA", as.character(v))), sep = "\002")); u <- !duplicated(k); r <- vapply(which(u), f, value); r[match(k, k[u])] }
screen_category <- function(labels) { l <- tolower(paste(labels, collapse = " | ")); ms <- c("Lipids", "Body size and composition", "Cardiovascular measurements", "Blood cell measurements", "Inflammation", "Protein measurements", "Metabolite measurements", "Cognition", "Behaviour and lifestyle", "Sleep", "Other measurements")
  ord <- if ("measurement" %in% tolower(trimws(labels))) c(names(SCREEN_CAT_RULES)[SCREEN_CAT_RULES %in% ms], names(SCREEN_CAT_RULES)[!SCREEN_CAT_RULES %in% ms]) else names(SCREEN_CAT_RULES)   # an EFO measurement term is grouped as a measurement first
  for (k in ord) if (grepl(k, l)) return(SCREEN_CAT_RULES[[k]]); "Other" }
.screen_words <- function(x) { w <- unique(unlist(strsplit(tolower(gsub("[^A-Za-z0-9 ]", " ", paste(x, collapse = " "))), " +"))); setdiff(w[nchar(w) >= 5], c("disease", "disorder", "level", "levels", "measurement", "trait", "other", "unspecified", "diagnosis", "self", "reported", "number", "count", "total")) }
# I-398: asks f for each key in turn; a key that fails is tried once more after a pause, and one that still fails is left out of the answers
# (attribute "failed", so lookup_map does not store it as not found and the next run asks only for it). After stop_after keys in a row
# fail, the source is taken to be unreachable and the rest are not asked (each would wait for its own timeout).
.screen_each <- function(keys, f, label, say, stop_after = 4L, pause = 2) {
  o <- list(); failed <- character(); err <- NULL; run_err <- 0L
  for (i in seq_along(keys)) { if (run_err >= stop_after) { failed <- c(failed, keys[i]); next }
    say(label, i, length(keys)); r <- tryCatch(f(keys[i]), error = function(e) e)
    if (inherits(r, "error")) { Sys.sleep(pause); r <- tryCatch(f(keys[i]), error = function(e) e) }
    if (inherits(r, "error")) { failed <- c(failed, keys[i]); err <- err %||% .net_err_text(conditionMessage(r)); run_err <- run_err + 1L } else { o[[keys[i]]] <- r; run_err <- 0L } }
  structure(o, failed = failed, err = err) }
#' Runs the screen for the variants of one pair (or a typed list, gene or region). own: the pair's own dataset IDs (left out); qtraits: the
#' exposure and outcome traits (hits on them or close relatives are shown apart and never counted). say(msg, done, total) reports progress.
screen_run <- function(study_dir, settings, variants = character(), jwt = NULL, backend = screen_backend(), gene_backend = ogw_backend(), own = character(), qtraits = character(), say = function(...) NULL, offline = FALSE, gc_pause = 5) {
  if (!offline) try(httr::set_config(httr::config(connecttimeout = NET_CONNECT_S)), silent = TRUE)   # I-403: also for ieugwasr::phewas
  s <- screen_settings_clean(settings); notes <- character(); src_used <- list(); cover <- list(); day <- format(Sys.Date()); rf <- isTRUE(s$refresh)
  note_err <- function(r, what) if (!is.null(r$error)) { er <- as.character(r$error); lt <- ldlink_token_get(); if (!is.null(lt)) er <- gsub(lt, "(token)", er, fixed = TRUE)   # Round 138 (A-585): it is part of the address of LDlink
    notes <<- c(notes, paste0(what, ": ", er)) }
  # A. what to query
  q <- switch(s$query, instruments = variants[grepl("^rs[0-9]+$", variants)], list = s$items, gene = character(), region = character()); regions <- character()
  if (s$query == "list" && any(!grepl("^rs", q))) { cp <- q[!grepl("^rs", q)]
    r <- lookup_map(study_dir, paste0("screen_rsid_", s$build), cp, function(k) stats::setNames(lapply(k, function(x) { a <- strsplit(sub("^chr", "", x), ":")[[1]]; list(rsid = backend$ens_rsid(a[1], a[2], s$build)) }), k), version = paste("Ensembl REST overlap", s$build), offline = offline, refresh = rf); note_err(r, "Positions to rsIDs (Ensembl)")
    q <- c(q[grepl("^rs", q)], unlist(lapply(r$items, function(z) z$rsid))); q <- q[!is.na(q)] }
  # Round 144 (A-616): the GWAS Catalog holds GRCh38 positions and OpenGWAS GRCh37 positions, so each is asked in its own build, whatever build was chosen
  rb <- list(GRCh37 = character(), GRCh38 = character()); ot <- setdiff(names(rb), s$build)
  if (s$query == "gene") { for (b in names(rb)) { r <- lookup_map(study_dir, paste0("screen_gene_", b), s$items, function(k) stats::setNames(lapply(k, function(g) backend$ens_gene(g, b)), k), version = paste("Ensembl REST lookup", b), offline = offline, refresh = rf); note_err(r, sprintf("Gene positions in %s (Ensembl)", b))
      rb[[b]] <- unlist(lapply(unname(r$items), function(z) if (length(z$chr) == 1L && isTRUE(is.finite(z$start)) && isTRUE(is.finite(z$end))) sprintf("%s:%.0f-%.0f", z$chr, z$start, z$end))) }
    regions <- rb[[s$build]] %||% character() }
  if (s$query == "region") { regions <- sub("^chr", "", s$items); rb[[s$build]] <- regions
    r <- lookup_map(study_dir, paste0("screen_region_to_", ot), regions, function(k) .screen_each(k, function(x) list(region = backend$ens_map(x, s$build, ot)), sprintf("Converting the region to %s (Ensembl)", ot), say, pause = gc_pause), version = "Ensembl REST assembly map", offline = offline, refresh = rf); note_err(r, sprintf("The region in %s (Ensembl)", ot))
    rb[[ot]] <- unlist(lapply(unname(r$items), function(z) z$region)) }
  if (length(regions) && !length(rb$GRCh38)) notes <- c(notes, "The position in GRCh38 is not known, so the GWAS Catalog could not be asked for the variants of the region.")
  if (length(rb$GRCh38)) { r <- lookup_map(study_dir, "screen_region_gwascatalog_GRCh38", rb$GRCh38, function(k) .screen_each(k, function(x) { a <- as.numeric(strsplit(sub("^.*:", "", x), "-")[[1]]); list(rsids = as.list(backend$gc_region(sub(":.*$", "", x), a[1], a[2]))) }, "Asking the GWAS Catalog for the variants of the region; this can take a few minutes", say, pause = gc_pause), version = "GWAS Catalog REST API v2", offline = offline, refresh = rf)
    note_err(r, "Variants in the region (GWAS Catalog)"); q <- unique(c(q, unlist(lapply(r$items, function(z) unlist(z$rsids))))); src_used$region <- sprintf("GWAS Catalog REST API v2 (variants with a reported association in the region; GRCh38 %s)", paste(rb$GRCh38, collapse = ", ")) }
  # Round 145 (A-618): the reason was lost here, so a source that did not answer looked like a gene without variants
  q <- unique(q); if (!length(q)) stop(if (length(notes)) paste(c("No variant could be looked up.", unique(notes)), collapse = " ") else if (s$query %in% c("gene", "region")) sprintf("The GWAS Catalog lists no variant with a reported association in %s (GRCh38).", paste(rb$GRCh38, collapse = ", ")) else "No variant with an rsID to look up.", call. = FALSE)
  thr <- if (s$p_mode == "bonferroni") 0.05 / length(q) else s$p
  # D. proxies (LDlink LDproxy)
  prx <- data.frame(query_snp = character(), proxy_snp = character(), r2 = numeric(), alleles = character(), stringsAsFactors = FALSE)
  if (s$proxies$on) { tok <- ldlink_token_get(); if (is.null(tok)) notes <- c(notes, "Proxies need a free LDlink token (ldlink.nih.gov); none was given, so no proxies were used.") else {
    r <- lookup_map(study_dir, sprintf("screen_ldproxy_%s_%s_%s", s$proxies$pop, s$proxies$r2, s$build), q, function(k) { o <- list(); for (i in seq_along(k)) { say("Finding proxies (LDlink)", i, length(k)); o[[k[i]]] <- list(proxies = backend$ldproxy(k[i], s$proxies$pop, s$proxies$r2, tok, s$build)) }; o }, version = paste("LDlink LDproxy, 1000 Genomes", s$proxies$pop, s$build), offline = offline, refresh = rf)
    note_err(r, "Proxies (LDlink)"); for (k in names(r$items)) for (z in r$items[[k]]$proxies %||% list()) prx[nrow(prx) + 1L, ] <- list(k, z$proxy, as.numeric(z$r2), as.character(z$alleles %||% ""))
    src_used$proxies <- sprintf("LDlink LDproxy, 1000 Genomes %s, r2 at least %s, %s", s$proxies$pop, s$proxies$r2, s$build) } }
  allq <- unique(c(q, prx$proxy_snp)); H <- list()
  # J. sources
  if ("GWAS" %in% s$catalogues && "gwascatalog" %in% s$sources) {
    r <- lookup_map(study_dir, "screen_gwascatalog", allq, function(k) .screen_each(k, function(x) list(assoc = backend$gc_assoc(x)), "Searching the GWAS Catalog", say, pause = gc_pause), version = "GWAS Catalog REST API v2", offline = offline, refresh = rf)
    note_err(r, "GWAS Catalog"); H <- c(H, unlist(lapply(r$items, function(z) z$assoc), recursive = FALSE)); cover$gwascatalog <- list(source = "GWAS Catalog", asked = length(allq), answered = length(r$items), stale = rf && !offline && !is.null(r$error))
    if (length(r$items) < length(allq)) say(sprintf("GWAS Catalog did not finish: %d of %d variants not answered; Screen again asks only for them", length(allq) - length(r$items), length(allq)))
    if (length(r$items)) src_used$gwascatalog <- sprintf("GWAS Catalog REST API v2 (accessed %s)", paste(sort(unique(vapply(r$items, function(z) z$accessed %||% day, ""))), collapse = ", ")) }
  ogc <- intersect(s$catalogues, c("GWAS", "eQTL", "pQTL", "mQTL"))
  if (length(ogc) && "opengwas" %in% s$sources) { if (is.null(jwt)) notes <- c(notes, "OpenGWAS PheWAS needs an OpenGWAS token (Settings); it was not searched.") else {
    keys <- c(allq, rb$GRCh37); pq <- format(thr, scientific = TRUE)   # OpenGWAS holds GRCh37 positions
    # I-398: batches of 50 (100 timed out on a slow connection); a batch that fails is split (10, then one by one), and after 3 failures
    # in a row the rest is left for the next run; what arrived is kept
    r <- lookup_map(study_dir, paste0("screen_opengwas_p", pq), keys, function(k) { o <- list()
      B <- ens_batched(k, function(x) list(keys = x, d = tryCatch(backend$phewas(x, thr, jwt), error = function(e) stop(.net_err_text(conditionMessage(e)), call. = FALSE))), sizes = c(50L, 10L, 1L), say = function(j, n) say("Searching OpenGWAS PheWAS", j, n), stop_after = 3L)
      for (part in B$parts) { d <- part$d
        for (x in part$keys) { dd <- if (is.null(d) || !nrow(d)) d[0, , drop = FALSE] else if (grepl("^rs", x)) d[d$rsid == x, , drop = FALSE] else { a <- as.numeric(strsplit(sub("^.*:", "", x), "-")[[1]]); d[as.character(d$chr) == sub(":.*$", "", x) & as.numeric(d$position) >= a[1] & as.numeric(d$position) <= a[2], , drop = FALSE] }
          o[[x]] <- list(assoc = .screen_ogw_assoc(dd, x)) } }; structure(o, failed = B$failed, err = B$err) },
      version = sprintf("OpenGWAS PheWAS (ieugwasr %s), P < %s", tryCatch(as.character(utils::packageVersion("ieugwasr")), error = function(e) "?"), pq), offline = offline, refresh = rf)
    note_err(r, "OpenGWAS PheWAS"); oh <- unlist(lapply(r$items, function(z) z$assoc), recursive = FALSE); oh <- Filter(function(h) h$catalogue %in% ogc, oh %||% list()); H <- c(H, oh)
    cover$opengwas <- list(source = "OpenGWAS PheWAS", asked = length(keys), answered = length(r$items), stale = rf && !offline && !is.null(r$error))
    if (length(r$items) < length(keys)) say(sprintf("OpenGWAS PheWAS did not finish: %d of %d variants not answered; Screen again asks only for them", length(keys) - length(r$items), length(keys)))
    if (length(r$items)) src_used$opengwas <- sprintf("OpenGWAS PheWAS (ieugwasr::phewas; accessed %s)", paste(sort(unique(vapply(r$items, function(z) z$accessed %||% day, ""))), collapse = ", ")) } }
  if ("methQTL" %in% s$catalogues) notes <- c(notes, SCREEN_METHQTL_NOTE)
  # G. one row per association, proxies mapped back to the queried variant with their alleles aligned
  cat_meta <- tryCatch(ogw_catalogue_read(), error = function(e) NULL)
  hits <- if (!length(H)) data.frame() else .screen_hits_df(H)
  if (nrow(hits)) { hits <- hits[is.finite(hits$p) & hits$p <= thr & !(hits$dataset_id %in% own), , drop = FALSE]
    m <- match(hits$found_snp, prx$proxy_snp); isp <- !is.na(m) & !(hits$found_snp %in% q)
    hits$query_snp <- ifelse(isp, prx$query_snp[m], hits$found_snp); hits$proxy_snp <- ifelse(isp, hits$found_snp, NA_character_); hits$r2 <- ifelse(isp, prx$r2[m], NA_real_)
    al <- function(ea, cor) { if (is.na(ea) || !nzchar(cor %||% "")) return(NA_character_); pr <- strsplit(strsplit(cor, ",")[[1]], "="); for (z in pr) if (length(z) == 2 && identical(z[2], ea)) return(z[1]); NA_character_ }
    hits$ea_aligned <- ifelse(isp, mapply(al, hits$ea, prx$alleles[m]), hits$ea); hits$direction <- ifelse(is.finite(hits$beta), ifelse(hits$beta > 0, "+", ifelse(hits$beta < 0, "-", "0")), NA_character_)
    if (!is.null(cat_meta) && nrow(cat_meta)) { mm <- match(hits$dataset_id, cat_meta$id); for (k in intersect(c("pmid", "year", "population", "ncase", "ncontrol", "unit", "consortium", "category", "subcategory"), names(cat_meta))) { v <- cat_meta[[k]][mm]; if (k %in% names(hits)) hits[[k]] <- ifelse(is.na(hits[[k]]) | !nzchar(hits[[k]]), as.character(v), hits[[k]]) else hits[[k]] <- v } }
    # K. categories: EFO ancestors (OLS) for GWAS Catalog hits; the OpenGWAS category or the trait words otherwise
    efo <- unique(unlist(strsplit(stats::na.omit(hits$efo_id), ";"))); efo <- efo[nzchar(efo)]; anc <- list()
    if (length(efo)) { r <- lookup_map(study_dir, "ols_efo_ancestors", efo, function(k) { o <- list(); for (i in seq_along(k)) { say("Grouping traits (EFO, OLS)", i, length(k)); o[[k[i]]] <- list(labels = as.list(backend$ols_anc(k[i]))) }; o }, version = "OLS4 EFO hierarchical ancestors", offline = offline, refresh = rf); note_err(r, "Trait categories (OLS)"); anc <- r$items }
    hits$category <- .screen_by_key(list(hits$efo_id, hits$efo, hits$subcategory %||% "", hits$category %||% "", hits$trait), function(i) { e <- strsplit(hits$efo_id[i] %||% "", ";")[[1]]; lab <- unlist(lapply(e, function(z) unlist(anc[[z]]$labels))); if (length(lab)) screen_category(c(lab, hits$efo[i])) else screen_category(c(hits$subcategory[i] %||% "", hits$category[i] %||% "", hits$trait[i])) }, "")
    qw <- .screen_words(qtraits); hits$related <- .screen_by_key(list(hits$trait, hits$efo), function(i) length(intersect(.screen_words(c(hits$trait[i], hits$efo[i])), qw)) > 0, TRUE)
    hits <- hits[order(hits$query_snp, hits$p), c("query_snp", "proxy_snp", "r2", "trait", "efo", "efo_id", "category", "related", "study", "dataset_id", "pmid", "author", intersect(c("year", "population", "consortium"), names(hits)), "ea_aligned", "oa", "beta", "se", "p", "direction", "n", intersect(c("ncase", "ncontrol", "unit"), names(hits)), "gene", "catalogue", "source"), drop = FALSE]; rownames(hits) <- NULL }
  # F. annotation of every queried variant: positions in GRCh37 and GRCh38, alleles, 1000 Genomes frequencies, consequence, gene, protein change
  an <- list(); for (b in c("GRCh37", "GRCh38")) { r <- lookup_map(study_dir, paste0("screen_variation_", b), q, function(k) { o <- list(); B <- ens_batched(k, function(x) backend$ens_var(x, b), say = function(j, n) say(paste("Annotating variants (Ensembl", b, ")"), j, n))   # Round 119 (I-320)
      if (!length(B$parts) && length(B$failed)) stop(B$err %||% "no answer"); for (v in B$parts) for (x in names(v)) o[[x]] <- v[[x]]; attr(o, "failed") <- B$failed; attr(o, "err") <- B$err; o }, version = paste("Ensembl REST variation", b), offline = offline, refresh = rf); note_err(r, paste("Variant annotation (Ensembl", b, ")")); an[[b]] <- r$items }
  gl <- tryCatch(genes_lookup(study_dir, q, s$build, gene_backend, offline = offline, refresh = rf), error = function(e) list(items = list(), error = conditionMessage(e))); note_err(gl, "Genes (Ensembl VEP)")
  f1 <- function(L, x, k) { v <- L[[x]][[k]]; if (is.null(v)) NA else v }
  annot <- data.frame(variant = q, pos_grch37 = vapply(q, function(x) paste0(f1(an$GRCh37, x, "chr"), ":", .whole_txt(f1(an$GRCh37, x, "pos"))), "", USE.NAMES = FALSE), pos_grch38 = vapply(q, function(x) paste0(f1(an$GRCh38, x, "chr"), ":", .whole_txt(f1(an$GRCh38, x, "pos"))), "", USE.NAMES = FALSE),
    alleles = vapply(q, function(x) as.character(f1(an$GRCh37, x, "alleles")), "", USE.NAMES = FALSE), maf = vapply(q, function(x) as.numeric(f1(an$GRCh37, x, "maf")), 0, USE.NAMES = FALSE),
    stats::setNames(as.data.frame(lapply(SCREEN_POPS, function(pp) vapply(q, function(x) as.character(f1(an$GRCh37, x, pp)), "", USE.NAMES = FALSE)), stringsAsFactors = FALSE), paste0("freq_", SCREEN_POPS)),
    consequence = vapply(q, function(x) as.character(f1(an$GRCh37, x, "consequence")), "", USE.NAMES = FALSE), gene = vapply(q, function(x) as.character(gl$items[[x]]$gene %||% NA), "", USE.NAMES = FALSE),
    gene_distance_kb = vapply(q, function(x) as.numeric(gl$items[[x]]$distance_kb %||% NA), 0, USE.NAMES = FALSE), protein_change = vapply(q, function(x) as.character(gl$items[[x]]$protein_change %||% NA), "", USE.NAMES = FALSE), stringsAsFactors = FALSE)
  annot$pos_grch37[grepl("^NA", annot$pos_grch37)] <- NA; annot$pos_grch38[grepl("^NA", annot$pos_grch38)] <- NA
  if (!length(src_used) && !identical(s$catalogues, "None")) notes <- c(notes, "No association source could be searched.")
  # I-398: per source, how many of the variants asked were answered; the result says the screen is incomplete when one fell short
  cat_by <- paste(c(if (length(src_used$gwascatalog)) "EFO ancestors from OLS4 for GWAS Catalog traits", if (length(src_used$opengwas)) "OpenGWAS category or trait words"), collapse = "; ")
  list(settings = s, p_used = thr, date = day, variants = q, regions = regions, regions_by_build = rb, proxies = prx, hits = hits, annot = annot, notes = unique(notes), coverage = unname(cover),
       sources = c(src_used, list(annotation = "Ensembl REST (variation, GRCh37 and GRCh38; VEP for genes)"), if (nzchar(cat_by)) list(categories = paste("trait categories:", cat_by))))
}
#' K, N. A saved choice: drop every variant with a hit on a ticked trait or category (in the chosen catalogues, at or below its P, proxies
#' counted or not), plus variants ticked one by one; never a hit on the exposure or outcome or a close relative.
screen_choice_drop <- function(res, ch) {
  h <- res$hits; ids <- character(); why <- list()
  if (is.data.frame(h) && nrow(h)) { p <- suppressWarnings(as.numeric(ch$p %||% res$p_used)); if (!is.finite(p)) p <- res$p_used
    px <- if (is.null(h$proxy_snp)) rep(NA_character_, nrow(h)) else h$proxy_snp   # a missing column means no proxies (see screen_state_df)
    k <- !h$related & (h$trait %in% unlist(ch$traits) | h$category %in% unlist(ch$categories)) & h$catalogue %in% (unlist(ch$catalogues) %||% unique(h$catalogue)) & h$p <= p & (isTRUE(ch$proxies %||% TRUE) | is.na(px))
    # Round 119 (full speed check): grouped per variant instead of growing the lists hit by hit (a category of 130,000 hits took minutes); same ids, order and reasons
    w <- which(k); qs <- h$query_snp[w]; ids <- qs; if (length(w)) why <- lapply(split(h$trait[w], factor(qs, levels = unique(qs))), unique) }
  for (v in unlist(ch$variants)) { ids <- c(ids, v); why[[v]] <- unique(c(why[[v]], "chosen one by one")) }
  ids <- unique(intersect(ids, res$variants)); list(ids = ids, why = why[ids])
}
#' P. Files of the screen in the pair folder (so the capsule and the replay check carry them) and the decisions table.
#' Round 144 (A-616): a region or gene screened before the builds were kept apart may list variants of another region; "" otherwise
screen_region_old <- function(r) if (isTRUE(r$settings$query %in% c("gene", "region")) && is.null(r$regions_by_build)) "This gene or region was looked up with an earlier version of MR Studio, which did not convert positions between the genome builds GRCh37 and GRCh38, so variants of another region may be listed. Screen it again before you use the result. " else ""
# I-398: NULL when every source answered every variant it was asked; otherwise one sentence naming each source that fell short
# I-409: a source whose "Query the sources again" did not get through (stale) is said too: the answers saved before are shown
screen_coverage_text <- function(r) { st <- Filter(function(z) isTRUE(z$stale), r$coverage %||% list())
  stl <- if (length(st)) sprintf("Querying again did not get through for %s; the answers saved before are shown. Press \"Query the sources again\" to retry.", paste(vapply(st, function(z) z$source, ""), collapse = " and ")) else NULL
  cv <- Filter(function(z) as.numeric(z$answered %||% 0) < as.numeric(z$asked %||% 0), r$coverage %||% list()); if (!length(cv)) return(stl)
  none <- all(vapply(cv, function(z) as.numeric(z$answered %||% 0) == 0, TRUE)) && length(cv) == length(r$coverage)
  sprintf("%s: %s. %s", if (none) "Not screened" else "Incomplete screen", paste(vapply(cv, function(z) sprintf("%s answered %d of %d variants", z$source, as.integer(z$answered %||% 0), as.integer(z$asked)), ""), collapse = "; "),
    paste(c(if (none) "No source could be searched, so finding no association does not mean there is none." else "Associations of the variants not answered are missing; screening again asks only for those.", stl), collapse = " ")) }
screen_write <- function(study_dir, folder, res, choices = list()) {
  rel <- file.path("03_pairs", folder, "09_instrument_screen"); d <- file.path(study_dir, rel); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(list(settings = res$settings, p_used = res$p_used, date = res$date, sources = res$sources, notes = res$notes, coverage = res$coverage %||% list(), choices = choices), file.path(d, "screen_settings.json"), auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
  if (is.data.frame(res$hits) && nrow(res$hits)) utils::write.csv(res$hits, file.path(d, "screen_hits.csv"), row.names = FALSE, na = "")
  utils::write.csv(res$annot, file.path(d, "variant_annotation.csv"), row.names = FALSE, na = "")
  dec <- screen_decisions(res, choices); if (nrow(dec)) utils::write.csv(dec, file.path(d, "screen_decisions.csv"), row.names = FALSE, na = "")
  f <- list.files(d); tryCatch(manifest_register(study_dir, file.path(rel, f), role = "instrument_screen"), error = function(e) NULL); invisible(f)
}
# Round 119 (full speed check): after a choice or the filters only the settings file and the decisions change; the hits and the
# annotation files written by the screen itself stay (rewriting them read the whole screen again). Without them, everything is written.
screen_write_choices <- function(study_dir, folder, res, choices = list(), full = NULL) {
  rel <- file.path("03_pairs", folder, "09_instrument_screen"); d <- file.path(study_dir, rel)
  if (!file.exists(file.path(d, "variant_annotation.csv")) || (is.data.frame(res$hits) && nrow(res$hits) && !file.exists(file.path(d, "screen_hits.csv")))) { if (is.function(full)) { X <- full(); return(screen_write(study_dir, folder, X$res, choices)) } }
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(list(settings = res$settings, p_used = res$p_used, date = res$date, sources = res$sources, notes = res$notes, coverage = res$coverage %||% list(), choices = choices), file.path(d, "screen_settings.json"), auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
  dec <- screen_decisions(res, choices); if (nrow(dec)) utils::write.csv(dec, file.path(d, "screen_decisions.csv"), row.names = FALSE, na = "")
  f <- list.files(d); tryCatch(.screen_register(study_dir, rel, f), error = function(e) NULL); invisible(f) }
# Round 119 (I-166): files of the screen folder unchanged (size and time) since this process registered them are not hashed again
# (manifest_register skips unchanged files anyway; the 150,000-row screen_hits.csv took a quarter of a second each time).
.SCREEN_REG <- new.env()
.screen_register <- function(study_dir, rel, f) {
  p <- file.path(study_dir, rel, f); i <- file.info(p, extra_cols = FALSE); st <- paste(i$size, format(as.numeric(i$mtime), digits = 17)); id <- normalizePath(p, winslash = "/", mustWork = FALSE)
  same <- vapply(seq_along(id), function(j) identical(.SCREEN_REG[[id[j]]], st[j]), logical(1))
  if (any(!same)) manifest_register(study_dir, file.path(rel, f[!same]), role = "instrument_screen")
  for (j in which(!same)) assign(id[j], st[j], envir = .SCREEN_REG); invisible(f) }
screen_decisions <- function(res, choices) do.call(rbind, c(list(data.frame(choice = character(), variant = character(), decision = character(), reason = character(), stringsAsFactors = FALSE)),
  lapply(choices, function(ch) { dd <- screen_choice_drop(res, ch); data.frame(choice = ch$name %||% "", variant = res$variants, decision = ifelse(res$variants %in% dd$ids, "drop", "keep"),
    reason = vapply(res$variants, function(v) if (v %in% dd$ids) paste("hit on:", paste(dd$why[[v]], collapse = "; ")) else "no hit on a ticked trait", "", USE.NAMES = FALSE), stringsAsFactors = FALSE) })))

# ---- Round 119 (I-131): PheWAS-based instrument filters of Sutton et al. (Genet Epidemiol 2026), as options of the screen ----
# PheWAS-PVE: drop a variant if it explains more variance in any screened trait than in the exposure; PVE = 2 b^2 f(1-f) / (2 b^2 f(1-f) + se^2 2 N f(1-f)) (Shim 2015).
# PheWAS-TT: drop a variant if any screened trait is associated with it significantly more strongly (variance explained) than the exposure,
# one-sided, Bonferroni over the traits compared (Darrous 2024, "trait-wide Steiger filtering"). Neither paper writes the per-variant statistic; MR Studio
# uses Steiger's test of two independent correlations, as MR Steiger (Hemani 2017): r = sqrt(PVE), z = (atanh r_trait - atanh r_exposure) / sqrt(1/(N_trait - 3) + 1/(N_exposure - 3)).
# Only associations the screen returned with beta, SE and N are compared (the GWAS Catalog gives no SE, so its hits are not used here).
PHEWAS_FILTER_NOTE <- "PheWAS filtering reduced heterogeneity in Sutton et al. (PheWAS-TT more than PheWAS-PVE) but did not recover the answer of the functional alcohol variant, so it is a sensitivity analysis and cannot by itself isolate the direct effect."
pve_shim <- function(b, se, n, maf) { v <- 2 * b^2 * maf * (1 - maf); v / (v + se^2 * 2 * n * maf * (1 - maf)) }
phewas_filters <- function(vars, hits, alpha = 0.05, batches = NULL) {
  if (is.data.frame(hits) && nrow(hits) && is.null(hits$proxy_snp)) hits$proxy_snp <- NA_character_   # a missing column means no proxies
  h <- if (is.data.frame(hits) && nrow(hits)) hits[!hits$related & is.finite(hits$beta) & is.finite(hits$se) & is.finite(hits$n) & hits$n > 3 & is.na(hits$proxy_snp), , drop = FALSE] else data.frame()
  if (nrow(h) && length(batches)) h <- h[sub("^((ukb|ieu|ebi|finn|bbj|met|prot|eqtl|ubm)-[a-z]).*$", "\\1", h$dataset_id) %in% batches, , drop = FALSE]
  nt <- if (nrow(h)) length(unique(h$dataset_id)) else 0L; thr <- if (nt) alpha / nt else NA_real_
  # Round 119 (I-166): the same table built from columns (the per-variant data frames took most of the time on 150,000 hits)
  ids <- lapply(vars, function(v) v$id)
  if (length(vars) && all(vapply(ids, function(x) is.character(x) && length(x) == 1L, logical(1)))) {
    ix <- if (nrow(h)) split(seq_len(nrow(h)), as.character(h$query_snp)) else list(); m <- length(vars)
    px_ <- numeric(m); nc <- integer(m); ttd <- pvd <- logical(m); ttt <- pvt <- note <- character(m)
    for (i in seq_len(m)) { v <- vars[[i]]; f <- suppressWarnings(as.numeric(v$eafx %||% NA)); maf <- if (is.finite(f)) min(f, 1 - f) else NA_real_; nx <- suppressWarnings(as.numeric(v$nx %||% NA))
      r <- ix[[ids[[i]]]] %||% integer(); px <- if (is.finite(maf) && is.finite(nx)) pve_shim(v$bx, v$sx, nx, maf) else NA_real_; px_[i] <- px; nc[i] <- length(r)
      if (!length(r) || !is.finite(px)) { note[i] <- if (!is.finite(px)) "exposure frequency or N missing" else ""; next }
      hn <- h$n[r]; pt <- pve_shim(h$beta[r], h$se[r], hn, maf); z <- (atanh(sqrt(pt)) - atanh(sqrt(px))) / sqrt(1 / (hn - 3) + 1 / (nx - 3)); pz <- stats::pnorm(z, lower.tail = FALSE)
      tt <- is.finite(pz) & pz < thr; pv <- is.finite(pt) & pt > px; tr <- h$trait[r]
      ttd[i] <- any(tt); ttt[i] <- paste(unique(tr[tt]), collapse = "; "); pvd[i] <- any(pv); pvt[i] <- paste(unique(tr[pv]), collapse = "; ") }
    d <- data.frame(variant = unname(unlist(ids)), pve_exposure = px_, traits_compared = nc, tt_drop = ttd, tt_traits = ttt, pve_drop = pvd, pve_traits = pvt, note = note, stringsAsFactors = FALSE)
    return(list(table = d, n_traits = nt, threshold = thr, tt = d$variant[d$tt_drop], pve = d$variant[d$pve_drop])) }
  hs <- if (nrow(h)) split(h, as.character(h$query_snp)) else list()   # Phase C speed: the hits of each variant found once, not by scanning the whole table per variant
  rows <- lapply(vars, function(v) { f <- suppressWarnings(as.numeric(v$eafx %||% NA)); maf <- if (is.finite(f)) min(f, 1 - f) else NA_real_; nx <- suppressWarnings(as.numeric(v$nx %||% NA))
    hv <- hs[[as.character(v$id %||% "")]] %||% h[0, , drop = FALSE]; px <- if (is.finite(maf) && is.finite(nx)) pve_shim(v$bx, v$sx, nx, maf) else NA_real_
    if (!nrow(hv) || !is.finite(px)) return(data.frame(variant = v$id, pve_exposure = px, traits_compared = nrow(hv), tt_drop = FALSE, tt_traits = "", pve_drop = FALSE, pve_traits = "", note = if (!is.finite(px)) "exposure frequency or N missing" else "", stringsAsFactors = FALSE))
    pt <- pve_shim(hv$beta, hv$se, hv$n, maf); z <- (atanh(sqrt(pt)) - atanh(sqrt(px))) / sqrt(1 / (hv$n - 3) + 1 / (nx - 3)); pz <- stats::pnorm(z, lower.tail = FALSE)
    tt <- is.finite(pz) & pz < thr; pv <- is.finite(pt) & pt > px
    data.frame(variant = v$id, pve_exposure = px, traits_compared = nrow(hv), tt_drop = any(tt), tt_traits = paste(unique(hv$trait[tt]), collapse = "; "), pve_drop = any(pv), pve_traits = paste(unique(hv$trait[pv]), collapse = "; "), note = "", stringsAsFactors = FALSE) })
  d <- do.call(rbind, rows); list(table = d, n_traits = nt, threshold = thr, tt = d$variant[d$tt_drop], pve = d$variant[d$pve_drop])
}
#' Round 119 (I-118): the saved screen comes back from ui_state as lists of rows; turn its tables into data frames again.
rows_df <- function(x) { if (is.data.frame(x) || is.null(x)) return(x); if (!length(x)) return(data.frame()); nm <- unique(unlist(lapply(x, names)))
  as.data.frame(stats::setNames(lapply(nm, function(k) { v <- lapply(x, function(r) { z <- r[[k]]; if (is.null(z) || !length(z)) NA else z[[1]] }); u <- unlist(v); if (length(u) == length(v)) u else vapply(v, function(z) paste(z, collapse = ";"), "") }), nm), stringsAsFactors = FALSE) }
# Round 119 (full speed check, bug found): a screen saved before Round 119's fix lost every column that was empty in all rows (the
# saved rows left out NA fields), so a screen without proxies had no proxy_snp: saved choices then dropped nothing and the PheWAS
# filters found no trait. The columns of screen_run are put back (empty) and in its order.
SCREEN_HIT_ORDER <- c("query_snp", "proxy_snp", "r2", "trait", "efo", "efo_id", "category", "related", "study", "dataset_id", "pmid", "author", "year", "population", "consortium", "ea_aligned", "oa", "beta", "se", "p", "direction", "n", "ncase", "ncontrol", "unit", "gene", "catalogue", "source")
SCREEN_HIT_CORE <- setdiff(SCREEN_HIT_ORDER, c("year", "population", "consortium", "ncase", "ncontrol", "unit"))
SCREEN_ANNOT_COLS <- c("variant", "pos_grch37", "pos_grch38", "alleles", "maf", paste0("freq_", SCREEN_POPS), "consequence", "gene", "gene_distance_kb", "protein_change")
.screen_fill <- function(d, cols, num = character(), lgl = character(), order = cols) { if (!is.data.frame(d) || !nrow(d)) return(d)
  for (k in setdiff(cols, names(d))) d[[k]] <- if (k %in% num) NA_real_ else if (k %in% lgl) NA else NA_character_
  d[, c(intersect(order, names(d)), setdiff(names(d), order)), drop = FALSE] }
screen_state_df <- function(X) { if (is.null(X) || is.null(X$res)) return(X); r <- X$res
  r$hits <- rows_df(r$hits); if (is.data.frame(r$hits) && nrow(r$hits)) { r$hits <- .screen_fill(r$hits, SCREEN_HIT_CORE, c("r2", "beta", "se", "p", "n"), "related", SCREEN_HIT_ORDER); r$hits$related <- as.logical(r$hits$related); for (k in c("beta", "se", "p", "n", "r2")) if (k %in% names(r$hits)) r$hits[[k]] <- suppressWarnings(as.numeric(r$hits[[k]])) }
  r$annot <- .screen_fill(rows_df(r$annot), SCREEN_ANNOT_COLS, c("maf", "gene_distance_kb")); r$proxies <- rows_df(r$proxies); r$variants <- as.character(unlist(r$variants)); r$p_used <- as.numeric(r$p_used); X$res <- r
  if (!is.null(X$filters)) X$filters$table <- rows_df(X$filters$table); X }
