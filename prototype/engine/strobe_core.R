# STROBE-MR checklist (Round 20): Skrivankova et al. 2021, JAMA 326:1614 (PMID 34698778) and the explanation and elaboration,
# BMJ 375:n2233 (PMID 34702754, item list read from PMC8546498). 20 items with 30 sub-items (10d has parts i and ii).
# The "asks" column is MR Studio's own short paraphrase, not the checklist wording; the official checklist is cited in the file.
# Status: FILLED = MR Studio wrote it from the saved study; PARTLY = MR Studio wrote part of it and the authors complete it;
# AUTHOR = only the authors can report it. Nothing is marked FILLED unless the text or file it points to exists in the package.

STROBE_ITEMS <- data.frame(stringsAsFactors = FALSE, matrix(ncol = 3, byrow = TRUE, c(
  "Title and abstract", "1", "Name Mendelian randomization as the design when it is a main aim",
  "Introduction", "2", "Background: rationale, the exposure, why a causal effect is plausible, why MR suits the question",
  "Introduction", "3", "Objectives: aims and prespecified causal hypotheses",
  "Methods", "4a", "Design, population, setting and dates of each data source",
  "Methods", "4b", "Eligibility, selection, sample size and any power calculation",
  "Methods", "4c", "Measurement, quality control and selection of the genetic variants",
  "Methods", "4d", "How exposure, outcome and other variables were defined and measured",
  "Methods", "4e", "Ethics approval and consent",
  "Methods", "5", "The instrumental variable assumptions used",
  "Methods", "6a", "Scale, units and model for quantitative variables",
  "Methods", "6b", "How the variants were combined and weighted",
  "Methods", "6c", "The MR estimator and its statistics",
  "Methods", "6d", "How missing data were handled",
  "Methods", "6e", "How multiple testing was handled",
  "Methods", "7", "Methods or knowledge used to assess the assumptions",
  "Methods", "8", "Sensitivity and additional analyses",
  "Methods", "9a", "Software, packages, versions and settings",
  "Methods", "9b", "Pre-registration of the protocol",
  "Results", "10a", "Numbers at each stage and reasons for exclusion",
  "Results", "10b", "Summary of the exposure, outcome and other data",
  "Results", "10c", "Heterogeneity between studies in meta-analysed data sources",
  "Results", "10d-i", "Two-sample MR: why the variant-exposure associations apply to the outcome sample",
  "Results", "10d-ii", "Two-sample MR: overlap of people between the exposure and outcome studies",
  "Results", "11a", "Variant-exposure and variant-outcome associations",
  "Results", "11b", "MR estimates with their uncertainty on an interpretable scale",
  "Results", "11c", "Relative effects converted to absolute risk, if useful",
  "Results", "11d", "Plots of the results",
  "Results", "12a", "How valid the assumptions appear",
  "Results", "12b", "Further statistics such as heterogeneity between variants",
  "Results", "13a", "Sensitivity analyses for violations of the assumptions",
  "Results", "13b", "Other sensitivity or additional analyses",
  "Results", "13c", "Assessment of the direction of the effect",
  "Results", "13d", "Comparison with non-MR estimates, where relevant",
  "Results", "13e", "Further plots, such as leave-one-out",
  "Discussion", "14", "Key results in relation to the objectives",
  "Discussion", "15", "Limitations, including the assumptions and the direction and size of bias",
  "Discussion", "16a", "Meaning: cautious interpretation in the light of other evidence",
  "Discussion", "16b", "Mechanism and careful causal wording",
  "Discussion", "16c", "Clinical or policy relevance",
  "Discussion", "17", "Generalisability to other populations, timings and exposure levels",
  "Other information", "18", "Funding, including of the source studies",
  "Other information", "19", "Where the data and the analysis code can be obtained",
  "Other information", "20", "Conflicts of interest")))
names(STROBE_ITEMS) <- c("section", "item", "asks")

#' The checklist for a study, as a table: item, what it asks, status, what MR Studio provides and where.
#' ctxs = pair contexts (report_core), txt = report_text(), plan = the study plan, items = package items being built.
#' Round 119 (I-122): each dataset of a pair by its trait and source ID with every fact the source gives (STROBE-MR 4a).
.strobe_ds <- function(cx, src) {
  if (isTRUE(cx$simulated)) return(sprintf("exposure %s; outcome %s (simulated by MR Studio)", cx$p$exName, cx$p$outName))
  one <- function(role, id) { d <- tryCatch(ds_identity(id), error = function(e) NULL); if (is.null(d)) return(role); sprintf("%s %s (%s)", role, .trait_txt_in(d$label), ds_spec_text(d)) }
  ex <- as.character(unlist(cx$p$ex)); paste(c(vapply(seq_along(ex), function(i) one(if (length(ex) > 1) sprintf("exposure %d", i) else "exposure", ex[i]), ""), one("outcome", cx$out_id %||% cx$p$out %||% "")), collapse = "; ")
}
#' Round 119 (I-291, option 3): item 6a names a conversion from the 0/1 scale, as the pairs ran it.
scale_strobe_text <- function(ctxs) { u <- tryCatch(scale_used(ctxs), error = function(e) list()); if (!length(u)) return("")
  sprintf("The effects of %s were converted from the 0/1 (linear) scale to log odds ratios before the analysis (log OR = beta / (k (1 - k)), SE = se / (k (1 - k)), k the share of cases; Lloyd-Jones et al. 2018, PMID 29429966), an approximation best when k is small and the effects are modest. ",
    paste(vapply(u, function(x) sprintf("%s (k = %s%s%s)", x$name, format(signif(x$k, 3)), if (nzchar(x$src %||% "")) paste0("; counts ", x$src) else "",
      if (nzchar(x$confirmed %||% "")) paste0("; counts confirmed against the original study on ", x$confirmed) else ""), ""), collapse = " and ")) }   # Round 119 (I-294, I-295): source and confirmation date
strobe_rows <- function(ctxs, txt, plan = list(), items = character()) {
  used <- unique(unlist(lapply(ctxs, `[[`, "methods"))); np <- length(ctxs); sim <- any(vapply(ctxs, `[[`, TRUE, "simulated"))
  pn <- function(cx) sprintf("%s -> %s", cx$p$exName, cx$p$outName)
  each <- function(f) paste(Filter(nzchar, vapply(ctxs, function(cx) { v <- f(cx); if (length(v) && nzchar(v)) paste0(if (np > 1) paste0(pn(cx), ": ") else "", v) else "" }, "")), collapse = " | ")   # Round 118 (I-108): pairs kept apart; Round 122: a pair with nothing to say leaves no stray separator
  has <- function(m) any(m %in% used)
  st <- steiger_any <- any(vapply(ctxs, function(cx) !is.null(steiger_facts(cx)), TRUE))
  ovl <- vapply(ctxs, function(cx) { o <- cx$overlap; if (is.null(o)) if (isTRUE(cx$simulated)) "none (the simulated samples were generated independently)" else "not answered" else switch(o$answer, none = "no shared participants (analyst's statement)", some = sprintf("some shared participants%s (analyst's statement)", if (!is.null(o$pct)) sprintf(", about %s%%", o$pct) else ""), "not known") }, "")
  src <- function(s) if (!is.null(s$mv)) sprintf("OpenGWAS %s, each looked up at the joint instruments", paste(unlist(s$mv$exposures), collapse = ", ")) else if (!is.null(s$og)) sprintf("OpenGWAS %s (%s%s)", s$og$id, s$ancestry, if (nzchar(src_n(s))) sprintf(", N %s", src_n(s)) else "") else if (length(s$file) && !is.na(s$file)) sprintf("file %s (%s)", s$file, s$ancestry) else if (is.null(s$file)) "Data library dataset" else "simulated demonstration trait"
  inst <- function(cx) { L <- cx$ledger
    if (isTRUE(cx$mv)) return(.strobe_mv_inst(cx))   # Round 118 (I-108): a multivariable pair has joint instruments and conditional F statistics
    sel <- if (!is.null(L$clump)) sprintf("P < %s, clumped on the analyst's computer with PLINK (r2 < %s within %s kb, 1000 Genomes %s)", .fmt_or(L$threshold), .fmt_or(L$clump$r2), .fmt_or(L$clump$kb, big.mark = ","), .fmt_or(L$clump$pop))
           else if (identical(cx$src_x$og$params$where, "list")) sprintf("%d variants listed by the analyst%s, not clumped by MR Studio", as.integer(cx$src_x$og$params$n_listed), .ogw_list_from(cx$src_x$og$params))   # Round 123 (I-485)
           else if (!is.null(cx$src_x$og)) sprintf("P < %s, %s (r2 < %s within %s kb, %s panel)", .fmt_or(cx$src_x$og$params$pval), if (identical(cx$src_x$og$params$where, "server_live")) "clumped live on the OpenGWAS server" else if (ogw_stored_clumps(cx$src_x$og$params)) "from the stored, pre-computed clumps of OpenGWAS" else "clumped on the OpenGWAS server", cx$src_x$og$params$r2, .fmt_or(cx$src_x$og$params$kb, big.mark = ","), cx$src_x$og$params$pop)
           else if (!is.null(L)) sprintf("P < %s from a file declared independent by the analyst", .fmt_or(L$threshold)) else "simulated instruments"
    paste0(    sprintf("%s; %d instruments used, mean F %.1f (minimum %.1f, %d below 10)", sel, nrow(cx$kept), cx$mean_f, cx$min_f, cx$n_weak), { fx <- tryCatch(f_stats_text(L$fstats %||% cx$fstats), error = function(e) ""); if (nzchar(fx)) paste0(". ", sub("[.]$", "", fx)) else "" },
      if (!is.null(L$maf)) paste0(". ", sub("[.]$", "", maf_text(L$maf))) else "") }   # Round 109
  r <- function(item, status, provides, where = "") list(item = item, status = status, provides = provides, where = where)
  M <- "Draft text, Methods"; R <- "Draft text, Results"; Lm <- "Draft text, Limitations"
  ests <- c(ivw_mre = "IVW", divw = "debiased IVW", raps = "MR-RAPS", conmix = "contamination mixture", lasso = "MR-Lasso", egger_simex = "MR-Egger (SIMEX)", egger = "MR-Egger", wm = "weighted median", smed = "simple median", mode = "weighted mode", smode = "simple mode", presso = "MR-PRESSO", radial = "radial IVW", radegger = "radial MR-Egger")
  detect <- intersect(c("presso", "radial", "radegger", "cook", "studres"), used)   # Round 118 (I-79): every outlier detector, none of them a robust estimator
  # Round 116 (I-9): every method other than the primary estimators counts as a sensitivity analysis, univariable and multivariable alike,
  # named as in the report (the short list above covered only some univariable methods)
  nm1 <- function(m) { v <- ests[m]; if (!is.na(v)) return(unname(v)); v <- tryCatch(.short[[m]], error = function(e) NULL); if (is.null(v) && exists(".short_mv", mode = "function")) v <- tryCatch(.short_mv(m), error = function(e) NULL); if (is.null(v) || is.na(v) || !nzchar(v)) m else v }
  ests <- c(ests, stats::setNames(vapply(setdiff(used, names(ests)), nm1, ""), setdiff(used, names(ests))))
  no_est <- intersect(c("cook", "studres", "sign", "mrclust", "clr"), names(ests))   # Round 136 (A-542): diagnostics, clusters and an interval without an estimate
  ests[intersect(names(ests), c("cook", "studres", "radegger", "radial"))] <- c(cook = "Cook's distance", studres = "studentized residuals", radegger = "radial MR-Egger", radial = "radial IVW")[intersect(names(ests), c("cook", "studres", "radegger", "radial"))]
  robust <- setdiff(used, c("ivw_mre", "mvivw", "steiger", "loo", detect))
  mvs <- any(vapply(ctxs, function(cx) isTRUE(cx$mv), TRUE)); medi <- any(vapply(ctxs, function(cx) !is.null(cx$p$med), TRUE))
  uvp <- any(vapply(ctxs, function(cx) !isTRUE(cx$mv), TRUE)); mvi <- any(c("mvegger") %in% used)   # Round 134 (A-092): the rows follow the kind of study and every analysis across pairs
  AX <- c(cml = "bidirectional MR-cML (BiDirMRcML and BiDirCDcML)", lhcmr = "LHC-MR", mrlap = "MRlap", mrapss = "MR-APSS", cause = "CAUSE"); ax <- unname(AX[intersect(names(AX), plan$across %||% character())])
  AP <- c(cml = "BiDirectCausal (commit b463ff1062)", lhcmr = "lhcMR", mrlap = "MRlap", mrapss = "MRAPSS", cause = "cause", ldsc = "GenomicSEM"); ap <- unname(AP[intersect(names(AP), plan$across %||% character())])
  bid <- length(bidir_pairs(ctxs)) > 0L || identical(as.character(plan$kind %||% "")[1], "bidir")
  design <- if (medi) "two-sample mediation (univariable and multivariable)" else if (mvs && !uvp) "two-sample multivariable" else if (mvs) "two-sample univariable and multivariable" else "two-sample"   # Round 117 (I-61): the design named as planned
  rows <- list(
    r("1", "AUTHOR", sprintf("Name the design, for example '%s', in the title and abstract.", if (bid) "a bidirectional two-sample Mendelian randomization study" else sprintf("a %s Mendelian randomization study", design))),
    r("2", "AUTHOR", "Rationale and why MR suits the question are the authors' to write."),
    r("3", if (nzchar(plan$aim %||% "")) "PARTLY" else "AUTHOR", if (nzchar(plan$aim %||% "")) sprintf("The aim recorded in MR Studio: \"%s\". State the prespecified causal hypothesis.", plan$aim) else "No aim was recorded in MR Studio. State the aims and the prespecified causal hypothesis."),
    r("4a", "PARTLY", sprintf("%s on summary-level data. Sources: %s.%s%s Add the setting and dates of the source studies.", if (bid) "Bidirectional two-sample MR (each pair of traits planned in both directions)" else sub("^t", "T", paste(design, "MR")), each(function(cx) .strobe_ds(cx, src)), if (length(plan$left_out_text)) paste0(" Planned but not analysed: ", paste(plan$left_out_text, collapse = "; "), ".") else "", if (length(grep("MR Studio's ready list", unlist(txt$methods), fixed = TRUE))) paste0(" ", paste(grep("MR Studio's ready list", unlist(txt$methods), fixed = TRUE, value = TRUE), collapse = " ")) else ""), M),   # Round 117 (I-61); Round 119 (I-137): ready lists
    r("4b", "PARTLY", sprintf("Sample sizes as recorded with the data (%s). %s", each(.strobe_n), if (nzchar(plan$power_text %||% "")) "The power calculation made in MR Studio is in the draft Methods." else "No power calculation was made: add one if needed (the Check screen of MR Studio has a calculator)."), M),
    r("4c", "FILLED", paste0("Instrument selection and quality control: ", each(inst), paste0(". Alleles harmonised with TwoSampleMR::harmonise_data; ", if (any(vapply(ctxs, function(cx) identical(cx$ledger$strand, "forward"), TRUE))) "palindromic variants kept where both datasets were declared forward strand (action 1), otherwise aligned by allele frequency or dropped." else "palindromic variants aligned by allele frequency or dropped.")), paste0(M, "; supplement workbook (variants of every pair)")),
    r("4d", "PARTLY", sprintf("Traits as named in the data sources (%s), effect sizes per unit of the exposure%s. Add the definitions of the traits and, for a disease, the case criteria.", each(function(cx) sprintf("%s; %s", cx$p$exName, cx$p$outName)), if (any(vapply(ctxs, function(cx) any(cx$ce$scale == "log_or"), TRUE))) ", log odds ratios for a binary outcome" else ""), M),
    r("4e", "AUTHOR", "Summary statistics only were used. State that the source studies had ethics approval and consent, citing them."),
    r("5", "AUTHOR", "State the three instrumental variable assumptions (relevance, independence, exclusion restriction) and any added for the sensitivity analyses. The draft Methods names the three with the study design figure; the justification is the authors'."),
    r("6a", "FILLED", paste0("Effects are per unit of the exposure as provided by the source GWAS", local({ s <- .out_scales(ctxs); w <- c(if (s$lor) "log odds ratios for a binary outcome", if (s$p01) "differences in probability for a binary outcome on the 0/1 scale"); if (length(w)) paste0(" (", paste(w, collapse = "; "), ")") else "" }), ". ", scale_strobe_text(ctxs), if (uvp) "Each univariable method combines the variant-level ratio estimates (outcome effect divided by exposure effect) as described in its methods sentence." else "",
      if (mvs) paste0(if (uvp) " " else "", "The multivariable models estimate the direct effect of each exposure by a weighted regression of the variant-outcome associations on the associations with all exposures together.") else "",
      if (medi) " The mediation analysis combines the steps into indirect effects by the product and by the difference of coefficients, with delta-method intervals." else ""), M),
    r("6b", "FILLED", paste0(if (uvp) "The primary univariable estimate (IVW) combines the variants by inverse-variance weighting of their ratio estimates; the other methods combine them in their own way" else "", if (mvs) paste0(if (uvp) "; m" else "M", "ultivariable estimates combine the variants by inverse-variance weighted multivariable regression (MVMR-IVW)", if (length(setdiff(grep("^mv", used, value = TRUE), "mvivw"))) " and its extensions" else "") else "", "; the weights of every method are stated in its methods sentence and in its script."), paste0(M, "; scripts (02_scripts)")),
    r("6c", "FILLED", sprintf("Estimators: %s, with their settings, confidence intervals and P values.%s", paste(ests[intersect(setdiff(names(ests), c(METHOD_OPTIONS, no_est)), used)], collapse = ", "), if (any(c(METHOD_OPTIONS, no_est) %in% used)) sprintf(" Additional analyses (not estimators): %s.", paste(c(loo = "leave-one-out analysis", steiger = "Steiger directionality test", ests[no_est])[intersect(c("loo", "steiger", no_est), used)], collapse = ", ")) else "") |> paste0(if (length(ax)) sprintf(" Across pairs: %s.", paste(ax, collapse = ", ")) else ""), M),   # Round 118 (I-108)
    r("6d", "PARTLY", { miss <- trimws(each(function(cx) { L <- cx$ledger; if (is.null(L)) "" else sprintf("%d instrument%s absent from the outcome%s", as.integer(L$missing_in_outcome), if (identical(as.integer(L$missing_in_outcome), 1L)) "" else "s", if (!is.null(L$by_proxy) && L$by_proxy > 0) sprintf(" (%d more found through proxies)", as.integer(L$by_proxy)) else "") }))
      paste0(if (nzchar(miss)) paste0("Missing variants: ", miss, ". ") else "No instrument was missing from the outcome data. ", "Effects or standard errors that are missing are never imputed; such variants are left out and counted. Add anything specific to your data.") }, if (any(vapply(ctxs, function(cx) isTRUE(suppressWarnings(as.integer(cx$ledger$missing_in_outcome %||% 0L)) > 0L), TRUE))) M else ""),
    if (any(vapply(ctxs, function(cx) !is.null(cx$p$med), TRUE))) r("6e", "FILLED", "One mediation analysis: its steps estimate parts of one effect and are not separate hypotheses, so no correction for multiple testing was applied.", M) else   # Round 98
    if (!is.null(plan$mt)) r("6e", "FILLED", plan$mt$strobe, M) else   # Round 119 (I-136)
    r("6e", if (np > 1) "PARTLY" else "FILLED", if (np > 1) sprintf("%d exposure-outcome pairs were tested. No correction was chosen for this study; a Bonferroni threshold would be P < %s. State the approach you used.", np, format(signif(0.05 / np, 3))) else "One exposure-outcome pair: no correction for multiple testing was needed."),
    r("7", "PARTLY", paste0("Instrument strength (", if (uvp) "F statistic" else "", if (uvp && mvs) ", " else "", if (mvs) "conditional F statistics" else "", "), heterogeneity (Cochran's Q)", if (has("egger")) ", MR-Egger intercept for directional pleiotropy" else "", if (mvi) ", MVMR-Egger intercept for directional pleiotropy" else "", if (st) ", Steiger directionality test" else "", if (length(detect)) sprintf(", outlier detection (%s)", paste(ests[detect], collapse = ", ")) else "", ", the analyst's statement on sample overlap and the declared ancestry. Add prior knowledge on pleiotropy of the variants."), M),
    r("8", if (length(robust) || length(detect) || length(ax)) "FILLED" else "AUTHOR", paste0(if (length(robust) || length(detect) || length(ax)) sprintf("Sensitivity analyses: %s.", paste(c(ests[c(robust, detect)], ax), collapse = ", ")) else "No sensitivity method was run. Add robust methods (for example MR-Egger, weighted median) on the Methods screen.", if (any(grepl("robustness grid, or multiverse analysis", txt$methods %||% character(), fixed = TRUE))) " A robustness grid over instrument-selection choices is in the Methods and the Robustness grid sheet." else ""), M),   # Round 119 (I-147)
    r("9a", "FILLED", sprintf("MR Studio %s; R %s; %s%s; every analysis is a generated R script with all arguments written out, re-run in a fresh R session (replay check).", if (exists("MRS_VERSION")) MRS_VERSION else "(version unknown)", paste(R.version$major, R.version$minor, sep = "."), { sp <- software_pkgs(unique(unlist(lapply(ctxs, function(x) x$methods)))); paste(c(sp$ver, if (length(sp$own)) paste("MR Studio's own implementation of", paste(vapply(sp$own, .own_name, ""), collapse = ", ")), ap), collapse = "; ") }, if (any(vapply(ctxs, function(cx) !is.null(cx$ledger$clump), TRUE))) "; PLINK 1.9 for clumping" else ""), paste0(M, "; scripts (02_scripts); reproducibility capsule")),
    if (!is.null(plan$protocol)) r("9b", "PARTLY", paste0(sprintf("Analysis plan written by MR Studio on %s %s (%s, SHA256 %s). ", plan$protocol$at, if (isTRUE(plan$protocol$post_hoc)) "after the results (post hoc; not pre-registered)" else "before any result", basename(unlist(plan$protocol$files)[1]), unlist(plan$protocol$sha256)[1]),   # Round 119 (I-148)
      if (is.null(plan$deviations) || !nrow(plan$deviations)) "No deviation from it." else sprintf("%d deviation%s from it, listed in the methods and the supplement workbook (sheet Deviations from plan).", nrow(plan$deviations), if (nrow(plan$deviations) == 1L) "" else "s"),
      " Give the registry and identifier if the plan was registered (for example on OSF)."), "Draft text, Methods; 01_study_plan/analysis_plan") else
    r("9b", "AUTHOR", if (isTRUE(plan$prereg)) "Pre-registration was switched on for this study, but no analysis plan was written in MR Studio. Give the registry, date and identifier." else "State that the analysis was not pre-registered, or give the registry and date."),
    r("10a", "FILLED", paste0("Instrument flow: ", each(function(cx) { L <- cx$ledger; if (isTRUE(cx$mv) && !is.null(L$mv)) .strobe_mv_flow(cx) else if (is.null(L)) sprintf("%d simulated instruments", nrow(cx$kept)) else sprintf("%s%d candidates, %d not in the outcome, %s, %d allele mismatches dropped, %s%d used", if (!is.null(L$clump)) sprintf("%d below P, %d removed by clumping, %d not in the LD panel; ", as.integer(L$below_threshold), as.integer(L$clump$clumped), as.integer(L$clump$not_in_panel)) else "", as.integer(L$instruments), as.integer(L$missing_in_outcome), if (identical(L$strand, "forward")) sprintf("%d palindromic kept (both datasets declared forward strand)", as.integer(L$kept_palindromic %||% 0L)) else sprintf("%d palindromic dropped", as.integer(L$dropped_palindromic)), as.integer(L$dropped_mismatch), if (!is.null(L$f_filter)) sprintf("%d left out for F below %s, ", as.integer(L$f_filter$removed), format(L$f_filter$min)) else "", as.integer(L$kept) - as.integer(L$f_filter$removed %||% 0L)) }), "."), paste0(M, "; Check screen; instrument_selection.csv where clumped here")),
    r("10b", "PARTLY", "Each dataset's resource, ancestry, sex, cases and controls or sample size, trait type and unit, number of variants and genome build are in the methods and in item 4a; the variant-level data are in the supplement workbook. Add descriptive data from the source publications.", M),
    r("10c", "AUTHOR", "Heterogeneity between the studies inside each GWAS meta-analysis is reported by the source publications; cite or summarise it."),
    r("10d-i", "PARTLY", sprintf("Declared ancestry: %s. Justify that the exposure associations apply to the outcome population.", each(function(cx) if (isTRUE(cx$mv)) sprintf("exposures %s, outcome %s", paste(sprintf("%s %s", cx$labels %||% "", .strobe_anc(cx)), collapse = ", "), .strobe_anc1(cx$p$out)) else sprintf("exposure %s, outcome %s", cx$src_x$ancestry %||% "not reported", cx$src_y$ancestry %||% "not reported")))),
    r("10d-ii", if (all(ovl != "not answered")) "PARTLY" else "AUTHOR", sprintf("Sample overlap: %s. MR Studio cannot calculate overlap from summary data; give the evidence for your statement.", paste(if (np > 1) paste0(vapply(ctxs, pn, ""), ": ", ovl) else ovl, collapse = "; ")), Lm),
    r("11a", "FILLED", paste0(if (uvp) "Variant-exposure and variant-outcome associations of every instrument (beta, standard error, ratio, F) are in the supplement workbook and shown in the scatter plot." else "", if (uvp && mvs) " " else "", if (mvs) "Multivariable models: the associations of every joint instrument with each exposure and the outcome (beta, standard error) are in the supplement workbook." else ""), if (uvp) "Supplement workbook; scatter plot" else "Supplement workbook"),
    r("11b", "FILLED", paste0("Every estimate with its confidence interval and P value", if (.out_scales(ctxs)$lor) "; odds ratios for a binary outcome", "."), paste0(R, "; report table")),
    if (any(grepl("corresponds to a risk of", txt$results %||% character(), fixed = TRUE))) r("11c", "FILLED", "The odds ratio is also given as an absolute risk at the baseline risk entered by the analyst.", R) else r("11c", "AUTHOR", "No absolute risk was calculated. It can be added by entering a baseline risk (Publication, rescaled estimates), if it helps interpretation."),
    r("11d", if (any(c("figs", "report") %in% items)) "FILLED" else "PARTLY", paste0(if (uvp) sprintf("Forest plot across methods and scatter plot with fitted lines for every %spair, with legends filled with the numbers.", if (mvs) "univariable " else "") else "", if (uvp && mvs) " " else "", if (mvs) "Multivariable models: forest plot of the direct effect of each exposure across methods, with its numbers." else ""), "Figures folder; report"),
    r("12a", "PARTLY", paste0("Reported: instrument strength", if (mvs) " (conditional F statistics for the multivariable models)" else "", ", Cochran's Q", if (has("egger")) ", the MR-Egger intercept" else "", if (mvi) ", the MVMR-Egger intercept" else "", if (st) ", the Steiger test" else "", ". Interpret how plausible the assumptions are."), R),
    r("12b", "FILLED", "Cochran's Q for heterogeneity between variants, with its P value. No E-value is calculated.", R),
    r("13a", if (length(robust) || length(ax)) "FILLED" else "AUTHOR", if (length(robust) || length(ax)) sprintf("Robust method%s: %s.", if (length(robust) + length(ax) == 1L) "" else "s", paste(c(ests[robust], ax), collapse = ", ")) else "No robust method was run.", R),
    r("13b", if (length(detect) || (mvs && uvp) || "ldsc" %in% plan$across) "FILLED" else "AUTHOR", { v <- c(if (length(detect)) sprintf("Outlier detection: %s; flagged variants are reported and were not removed from the main analysis.", paste(ests[detect], collapse = ", ")),
      if (medi) "Mediation analysis (indirect effects by the product and by the difference of coefficients)." else if (mvs && uvp) "Multivariable models of the direct effect of each exposure.", if ("ldsc" %in% plan$across) "Heritability and genetic correlation by LD score regression."); if (length(v)) paste(v, collapse = " ") else "No further analysis was run in MR Studio." }, R),
    r("13c", if (st || bid) "FILLED" else "AUTHOR", if (st || bid) paste(c(if (st) "Steiger directionality test for every pair where it could run.", if (bid) paste0("Each pair was estimated in both directions (bidirectional MR)", if (any(c("cml", "lhcmr") %in% plan$across)) sprintf(", also jointly with %s", paste(unname(AX[intersect(c("cml", "lhcmr"), plan$across)]), collapse = " and ")) else "", ".", if (!st) " The Steiger test was not run." else "")), collapse = " ") else "No direction test was run. Turn on the Steiger direction test in the IVW card, or state that direction was not tested.", if (st || bid) R else ""),
    if (length(plan$obs)) r("13d", "FILLED", paste(vapply(plan$obs, `[[`, "", "text"), collapse = " "), "Draft text, Results; supplement workbook (sheet Observational comparison); supplementary figure") else   # Round 119 (I-153)
    r("13d", "AUTHOR", "Compare with observational estimates from the literature, where relevant (they can be entered in MR Studio on the Publish step)."),
    r("13e", if ("loo" %in% used) "FILLED" else "AUTHOR", if ("loo" %in% used) "Leave-one-out and funnel plots (supplementary figures) and the leave-one-out table in the supplementary tables." else "No leave-one-out analysis was run. Turn on Leave-one-out in the IVW card, or describe other plots.", if ("loo" %in% used) R else ""),
    r("14", "PARTLY", "The results text summarises every estimate. Relate it to the objectives.", R),
    r("15", "PARTLY", "A limitations paragraph is drafted from the diagnostics (instrument strength, heterogeneity, overlap, direction, ancestry). Discuss the likely direction and size of bias.", Lm),
    r("16a", "AUTHOR", paste0("Interpret cautiously and in the light of other evidence.", if (length(txt$prior)) " The package lists earlier studies of this question under 'Earlier studies (for the Discussion)'; compare your result with them." else "")),   # Round 119 (I-146)
    r("16b", "AUTHOR", "Discuss mechanisms and keep causal wording careful."),
    r("16c", "AUTHOR", "Discuss clinical or policy relevance."),
    r("17", "AUTHOR", { an <- unique(unlist(lapply(ctxs, function(cx) c(if (isTRUE(cx$mv)) .strobe_anc(cx) else cx$src_x$ancestry, cx$src_y$ancestry)))); an <- setdiff(an, "not reported"); an <- an[!vapply(an, .is_placeholder, TRUE)]; paste0("Discuss generalisability. ", if (length(an)) sprintf("The data are of %s ancestry.", paste(an, collapse = " and ")) else "The ancestry of the datasets is not recorded.") }),
    r("18", "AUTHOR", "Report funding, including that of the source studies and consortia."),
    r("19", "FILLED", "Data availability statement names the sources; scripts, analysis data and the reproducibility capsule let others re-run every number.", "Draft text, Data availability; capsule"),
    r("20", "AUTHOR", "Declare conflicts of interest."))
  out <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  out <- merge(STROBE_ITEMS, out, by = "item", sort = FALSE)
  out <- out[match(STROBE_ITEMS$item, out$item), c("section", "item", "asks", "status", "provides", "where")]
  out$page <- ""
  attr(out, "simulated") <- sim
  out$provides <- sci_thr_text(grammar_counts(out$provides))   # Round 109
  rownames(out) <- NULL; attr(out, "simulated") <- sim; out
}

#' Write the checklist as a Word document (one table, a short guide and the citation of the official checklist).
strobe_write <- function(path, rows, study_name, jp = NULL) {   # Round 119 (I-154): jp, the journal preset, names the journal and sets the reference style
  tab <- data.frame(Item = rows$item, Section = rows$section, `What it asks (paraphrased)` = rows$asks, Status = rows$status,
                    `What MR Studio provides` = rows$provides, Where = rows$where, `Page/line` = rows$page, check.names = FALSE, stringsAsFactors = FALSE)
  n <- table(factor(rows$status, c("FILLED", "PARTLY", "AUTHOR")))
  docx_write(path, Filter(Negate(is.null), list(
    list(type = "title", text = sprintf("STROBE-MR checklist: %s", study_name)),
    list(type = "note", text = sprintf("Prepared by MR Studio on %s. %d items filled from the saved study, %d partly, %d for the authors. Check every entry and add page and line numbers before submission.", format(Sys.Date()), n[["FILLED"]], n[["PARTLY"]], n[["AUTHOR"]])),
    if (!is.null(jp)) list(type = "note", text = sprintf("Prepared for %s. Fill the Page/line column from the manuscript as you submit it to this journal; its reference style (%s) is used below.", jp$name, CITE_STYLES[[jp$style]]$name)),
    if (isTRUE(attr(rows, "simulated"))) list(type = "note", text = "SIMULATED DATA: at least one pair uses simulated demonstration traits. This checklist shows how the app fills it in; it is not for submission."),
    list(type = "p", text = "FILLED: MR Studio wrote it from the saved results and settings. PARTLY: MR Studio wrote part of it; the authors complete it. AUTHOR: only the authors can report it. The second column is a short paraphrase; use the official checklist for the exact wording."),
    list(type = "table", data = tab, widths = c(6, 10, 21, 10, 35, 11, 9)),
    list(type = "p", text = paste("Official checklist:", ref_style_text("skrivankova2021", jp$style %||% "default", NULL, cite_labels("skrivankova2021")[[1]]), ref_style_text("skrivankova2021ee", jp$style %||% "default", NULL, cite_labels("skrivankova2021ee")[[1]]))))))
  invisible(n)
}

# ---- Round 118 (I-108): sample sizes say they are medians over the instruments, one per exposure of a multivariable pair; the
# instrument flow of a multivariable pair is its joint-instrument ledger
.strobe_fmt_n <- function(n) if (length(n) == 1L && is.finite(n)) format(round(n), big.mark = ",") else "unknown"
.strobe_n <- function(cx) {
  ex <- if (isTRUE(cx$mv) && length(cx$nx_mv)) paste(sprintf("%s %s", cx$labels %||% paste("exposure", seq_along(cx$nx_mv)), vapply(cx$nx_mv, .strobe_fmt_n, "")), collapse = ", ") else .strobe_fmt_n(cx$nx)
  sprintf("median N over the instruments (not the total GWAS N): exposure%s %s, outcome %s", if (isTRUE(cx$mv)) "s" else "", ex, .strobe_fmt_n(cx$ny)) }
.strobe_mv_flow <- function(cx) { m <- cx$ledger$mv; lb <- if (length(cx$labels) == length(m$exposures)) cx$labels else m$exposures
  if (!is.null(m$main)) return(sprintf("%d instruments of %s (used alone; those of the other exposures were not added), %d with every exposure and the outcome (used)", as.integer(m$union), m$main, as.integer(m$final %||% NA)))   # Round 122 (I-439)
  sprintf("%d candidate instruments (%s), %d after joint clumping%s, %d with every exposure and the outcome (used)", as.integer(m$union), paste(sprintf("%s %d", lb, as.integer(m$own)), collapse = ", "), as.integer(m$clumped %||% NA), mv_clump_note(m), as.integer(m$final %||% NA)) }
.strobe_anc1 <- function(id) .strobe_anc(list(p = list(ex = id)))
.strobe_anc <- function(cx) vapply(as.character(unlist(cx$p$ex)), function(i) if (!startsWith(i, "lib:")) "EUR" else tryCatch({ r <- library_recipe(sub("^lib:", "", i)); a <- as.character(.gwas_pop(r) %||% r$facts$ancestry %||% "")[1]; if (.is_placeholder(a)) "not reported" else a }, error = function(e) "not reported"), "", USE.NAMES = FALSE)
.strobe_mv_inst <- function(cx) { m <- cx$ledger$mv; cf <- cx$cond_f %||% numeric(); lb <- cx$labels %||% character()
  paste0(sub("at P < 1([;,])", "with no P threshold\\1", sprintf(if (!is.null(m$main)) "the instruments of one exposure only (chosen at P < %s; flow in item 10a); %s instruments used" else "joint instruments of the exposures (each exposure's instruments at P < %s, pooled and clumped together; flow in item 10a); %s instruments used", format(cx$pthr %||% 5e-8), if (!is.null(m$final)) format(as.integer(m$final)) else "the")),   # Round 123 (I-485): a list of variants has no threshold
    if (length(cf)) sprintf(", conditional F statistics %s%s", paste(sprintf("%s %.1f", if (length(lb) == length(cf)) lb else paste("exposure", seq_along(cf)), cf), collapse = ", "), if (any(cf < 10, na.rm = TRUE)) " (at least one below 10)" else "") else "") }
