# MR Studio engine: page and bridge. The screens are drawn by ui/studio.js; R does the work and answers with messages.
# Everything is served inline (no resource paths), so the gate rule "user data is never a resource path" holds; only the bundled
# fonts are files, and the gate itself serves them by name after its checks (Round 119, I-165).
library(shiny)
options(shiny.maxRequestSize = 2 * 1024^3)   # imports up to 2 GB; the uploaded copy is only a temporary file

read_ui_file <- function(engine_dir, f) paste(readLines(file.path(engine_dir, "ui", f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
mr_ui_for <- function(engine_dir) {
  css <- read_ui_file(engine_dir, "studio.css"); js <- read_ui_file(engine_dir, "studio.js")
  # Round 119 (I-165): Inter and JetBrains Mono ship with the app (ui/fonts, SIL OFL 1.1), served by the gate (gate.R): no outside request
  options(mrstudio.fonts_dir = normalizePath(file.path(engine_dir, "ui", "fonts"), winslash = "/", mustWork = FALSE), mrstudio.plotly_js = system.file("htmlwidgets", "lib", "plotlyjs", "plotly-latest.min.js", package = "plotly"));   # Round 119 (I-346): served as /mrs-lib/plotly.min.js
  fonts <- tryCatch(read_ui_file(engine_dir, "fonts/fonts.css"), error = function(e) "")
  function(req) tags$html(lang = "en",
    tags$head(tags$meta(charset = "utf-8"), tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"), tags$title("MR Studio"),
      # the bundled fonts never hold up the first screen (font-display: swap; the system font is used until they are read)
      tags$style(HTML(fonts)), tags$style(HTML(css))),
    tags$body(
      div(id = "root"),
      div(style = "position:absolute;left:-9999px;width:1px;height:1px;overflow:hidden", fileInput("impfile", "Choose a GWAS file", accept = NULL), fileInput("mvcovfile", "Choose an individual-level file", accept = NULL), fileInput("verifyfile", "Upload a capsule", accept = ".zip")),
      div(style = "position:fixed;right:10px;bottom:6px;font-size:10px;color:#8a97a6;opacity:0;pointer-events:none", "MR GUI engine prototype. Engine: ", textOutput("hello", inline = TRUE)),   # Round 91: kept for the engine checks, no longer drawn over the content
      tags$script(HTML(js))))
}

# The Customise panel is generated from the adapters' own parameter schemas (FR-62), so a label or hint is written once.
#' Settings sent by the screen, checked against the adapters before anything runs (unknown names are dropped, bad values are refused later by the adapter).
#' Round 81: what an LD-based method needs for a pair (panel, LD scores, the analyst's acceptance for Mixed data); NULL without full GWAS.
.pair_ldref <- function(p, method) tryCatch({ ids <- full_gwas_ids(c(p$ex, p$out)); if (!all(startsWith(ids, "lib:"))) return(NULL)
  recs <- lapply(ids, function(i) .lib_recipe(sub("^lib:", "", i))); if (any(vapply(recs, is.null, TRUE))) NULL else ldref_info(recs, method) }, error = function(e) NULL)
run_params <- function(x) {
  out <- list(ci_level = 0.95)
  x <- as.list(x)   # Round 123 (I-487): settings are read by their exact names; x$alpha also matched alpha_correction when only that was changed
  if (!is.null(x[["ci_level"]])) out$ci_level <- as.numeric(x[["ci_level"]])
  if (!is.null(x[["min_f"]])) out$min_f <- as.numeric(x[["min_f"]])
  if (!is.null(x[["ivw_model"]])) out$ivw_model <- as.character(x[["ivw_model"]])
  if (!is.null(x[["nboot"]])) out$nboot <- as.integer(round(as.numeric(x[["nboot"]])))
  if (!is.null(x[["phi"]])) out$phi <- as.numeric(x[["phi"]])
  if (!is.null(x[["nbdist"]])) out$nbdist <- as.integer(round(as.numeric(x[["nbdist"]])))
  if (!is.null(x[["signif"]])) out$signif <- as.numeric(x[["signif"]])
  if (!is.null(x[["alpha"]])) out$alpha <- as.numeric(x[["alpha"]])
  if (!is.null(x[["weights"]])) out$weights <- as.character(x[["weights"]])
  if (!is.null(x[["tol"]])) out$tol <- as.numeric(x[["tol"]])
  if (!is.null(x[["psi"]])) out$psi <- as.numeric(x[["psi"]])   # Round 40
  if (!is.null(x[["ci_step"]])) out$ci_step <- as.numeric(x[["ci_step"]])
  if (!is.null(x[["simex_b"]])) out$simex_b <- as.integer(round(as.numeric(x[["simex_b"]])))   # Round 41
  if (!is.null(x[["mv_orient"]])) out$mv_orient <- as.integer(round(as.numeric(x[["mv_orient"]])))   # Round 50
  if (!is.null(x[["mv_iter"]])) out$mv_iter <- as.integer(round(as.numeric(x[["mv_iter"]])))
  for (k in intersect(c("pwm_penk", "smn_phi", "wmn_phi"), names(x))) out[[k]] <- as.numeric(x[[k]])   # Round 59
  for (k in intersect(c("eb_nboot", "pwm_nboot", "smn_nboot", "wmn_nboot", "rk_nboot"), names(x))) out[[k]] <- as.integer(round(as.numeric(x[[k]])))
  for (k in intersect(c("ml_psi", "mbe_phi", "piv_lambda", "hp_prior", "gr_rho_xy", "ppmr_eps", "gsmr_gwas_p", "gsmr_heidi_single", "gsmr_heidi_multi", "gsmr_ld_fdr", "gsmr_ld_r2"), names(x))) out[[k]] <- as.numeric(x[[k]])   # Round 58
  for (k in intersect(c("mbe_iter", "cml_pert", "cml_starts", "cml_pert_starts", "mv_cml_pert", "mv_cml_starts", "hp_grid", "clr_grid", "gsmr_nsnps", "gsmr_n_ref", "ppmr_max_iter"), names(x))) out[[k]] <- as.integer(round(as.numeric(x[[k]])))
  if (!is.null(x[["mv_qhet_iter"]])) out$mv_qhet_iter <- as.integer(round(as.numeric(x[["mv_qhet_iter"]])))   # Round 54
  for (k in grep("^mv_r_[1-5]_[2-6]$", names(x), value = TRUE)) out[[k]] <- as.numeric(x[[k]])   # Round 53: phenotypic correlations of the exposures
  if (!is.null(x[["lso_fraction"]])) out$lso_fraction <- as.numeric(x[["lso_fraction"]])   # Round 43
  if (!is.null(x[["lso_repeats"]])) out$lso_repeats <- as.integer(round(as.numeric(x[["lso_repeats"]])))
  if (!is.null(x[["r_xxo"]])) out$r_xxo <- as.numeric(x[["r_xxo"]])
  if (!is.null(x[["r_yyo"]])) out$r_yyo <- as.numeric(x[["r_yyo"]])
  # Round 38: every enum setting a method's schema declares is passed on, so a new method's choices are never dropped.
  # Round 123 (I-488): and every number it declares; the MR-Clust and Cook's distance settings were dropped, so the defaults were used.
  for (a in param_adapters()) for (k in names(a$params)) if (is.null(out[[k]]) && !is.null(x[[k]])) { ty <- a$params[[k]]$type
    if (identical(ty, "enum")) { if (as.character(x[[k]]) %in% a$params[[k]]$values) out[[k]] <- as.character(x[[k]]) }
    else if (identical(ty, "integer")) out[[k]] <- as.integer(round(as.numeric(x[[k]])))
    else if (identical(ty, "double")) out[[k]] <- as.numeric(x[[k]])
    else if (identical(ty, "logical")) out[[k]] <- as.logical(x[[k]]) }
  out
}

param_schemas <- function() {
  one <- function(ad) lapply(ad$params, function(p) list(label = p$label, hint = p$hint, min = p$min, max = p$max, default = p$default, type = p$type,
                                                         values = if (!is.null(p$values)) as.list(p$values), value_labels = if (!is.null(p$value_labels)) as.list(p$value_labels), value_hints = if (!is.null(p$value_hints)) as.list(p$value_hints)))
  # Round 72e: every method the engine knows (the six MVMR methods were missing, so their Customise panels were empty)
  ad <- param_adapters(); s <- lapply(ad, one); names(s) <- names(ad); s
}

# Round 83: the long analyses, as functions of the study (h), the screen's arguments (a) and the message sender (ev). The engine runs
# them in a background process (bg_core.R), so it stays free for the screen; the code is what the handlers ran before.
pair_inp_h <- function(h, a) {   # Round 75g: the input of a saved mediation step, rebuilt from its own record
  rec <- if (!is.null(h) && !is.null(a$folder)) Filter(function(p) identical(p$folder, a$folder), ui_state_get(h$con, "pairs") %||% list()) else list()
  med <- if (length(rec)) rec[[1]]$med else NULL
  if (is.null(med)) return(NULL)
  mediation_pair_input(med, .ui_pthr(a$pthr %||% rec[[1]]$pthr))
}
#' Round 129 (A-016): the population prevalence saved with a pair, for IVW after Steiger filtering in its sensitivity sets.
pair_prev_h <- function(h, a) { rec <- if (!is.null(h) && !is.null(a$folder)) Filter(function(p) identical(p$folder, a$folder), ui_state_get(h$con, "pairs") %||% list()) else list(); if (length(rec)) rec[[1]]$prev else NULL }
#' Round 134 (A-117): a sensitivity set uses the settings and the P threshold its pair ran with, not those now on the screen.
as_main_run <- function(h, a) { rec <- Filter(function(p) identical(p$folder, a$folder), ui_state_get(h$con, "pairs") %||% list()); if (!length(rec)) return(a); rec <- rec[[1]]
  if (length(rec$params)) a$params <- as.list(rec$params); if (!is.null(rec$pthr)) a$pthr <- rec$pthr; a }
.main_md5 <- function(h, folder) tryCatch(.run_facts(h, folder)$md5, error = function(e) NULL)   # A-116: the data of the main run a set was made beside
# Round 135 (A-437): read when a set starts; read at its end, a main run repeated meanwhile with other data made the older set look current
BG_ACTIONS$run_sens <- function(h, a, ev) { t <- "run_sens"
          req(h); a <- as_main_run(h, a)
          rem <- sort(unlist(a$remove)); parent <- a$folder; main0 <- .main_md5(h, parent)
          if (!length(rem)) stop("Choose at least one variant to leave out.")
          sens <- ui_state_get(h$con, "sens") %||% list()
          old <- Filter(function(x) identical(x$parent, parent) && identical(sort(unlist(x$remove)), rem), sens)
          idx <- if (length(old)) as.integer(sub("^P([0-9]+)_.*", "\\1", old[[1]]$folder)) else next_pair_idx(h$dir)
          r <- tryCatch(studio_run_without(h, a$ex, a$out, rem, unlist(a$methods), run_params(a$params)$ci_level, idx, params = run_params(a$params), pthr = .ui_pthr(a$pthr), inp = pair_inp_h(h, a), prev = pair_prev_h(h, a)), error = function(e) e)
          if (inherits(r, "error")) { ev("sens_done", ok = FALSE, msg = conditionMessage(r)); return() }
          bad <- if (isTRUE(r$reused)) character() else names(Filter(function(x) !identical(x$status, "ok"), r$results))
          if (length(bad) && length(bad) == length(r$results)) { ev("sens_done", ok = FALSE, msg = paste("No method finished.", .failed_text(.pair_failed(h$dir, r$pair_folder)))); return() }   # Round 113: kept when at least one method finished; the failed ones are named in its results
          same <- Filter(function(x) identical(x$parent, parent) && identical(sort(unlist(x$remove)), rem), sens)
          rec <- list(parent = parent, main_data = main0, remove = as.list(rem), folder = r$pair_folder, label = r$label, kept = r$kept, not_run = r$not_run)
          if (isTRUE(a$kind %in% c("eaf", "proxy", "screen"))) rec$kind <- a$kind   # Round 119 (L2): labelled variant sets share this path
          if (!is.null(a$choice)) rec$choice <- as.character(a$choice)[1]   # Round 119 (I-118 N): the saved screen choice behind the set
          if (!is.null(a$why)) rec$why <- .sens_why(as.character(a$why)[1], if (length(same)) same[[1]]$why else NULL)   # Round 118 (I-74): the same variants chosen again from another detector name both   # Round 72e: why these variants were left out (MVMR review)   # Round 34: without the variants flagged by the allele-frequency check
          sens_add(h$con, list(rec))
          ev("sens_done", ok = TRUE, rec = rec, sens = sens_marked(h), outliers = outliers_marked(h), payload = pair_payload(h$dir, r$pair_folder), reused = isTRUE(r$reused))
        }

#' Round 118 (I-74): why a set of variants was left out; when the same set was chosen before for another reason, both are kept.
.sens_why <- function(now, before = NULL) {
  if (is.null(before) || !nzchar(before %||% "") || identical(before, now) || grepl(now, before, fixed = TRUE)) return(now)
  paste0(before, "; also ", now)
}

BG_ACTIONS$run_outliers <- function(h, a, ev) { t <- "run_outliers"   # Round 42: outlier module (FR-90 to FR-102). Every eligible set is analysed as its own labelled pair; the primary stays as it is.
          req(h); a <- as_main_run(h, a)
          parent <- a$folder; main0 <- .main_md5(h, parent); basis0 <- .outlier_basis(h, parent); pay <- pair_payload(h$dir, parent)
          sig <- outlier_signals(pay); trig <- outlier_triggered(sig); sets <- outlier_sets(pay)
          if (!length(attr(sets, "detectors_run"))) { ev("outliers_done", ok = FALSE, parent = parent, msg = "No outlier detector was run for this pair. Add MR-PRESSO, radial IVW, radial MR-Egger, Cook's distance or Studentized residuals on the Methods screen and run again."); return() }
          prm <- run_params(a$params); sens <- ui_state_get(h$con, "sens") %||% list(); pays <- list(); done <- list()
          pin <- pair_inp_h(h, a)   # Round 75g: a mediation step's own datasets
          for (i in which(sets$eligible)) {
            rem <- sort(sets$ids[[i]]); key <- paste(rem, collapse = ";")
            if (!is.null(done[[key]])) { pays[[sets$set[i]]] <- done[[key]]$pay; next }
            old <- Filter(function(x) identical(x$parent, parent) && identical(sort(unlist(x$remove)), rem), sens)
            idx <- if (length(old)) as.integer(sub("^P([0-9]+)_.*", "\\1", old[[1]]$folder)) else next_pair_idx(h$dir)
            r <- tryCatch(studio_run_without(h, a$ex, a$out, rem, outlier_methods(pay), prm$ci_level, idx, params = prm, pthr = .ui_pthr(a$pthr), keep_presso = "presso" %in% trig, keep_loo = any(vapply(pay$diagnostics, function(d) identical(d$method, "loo"), TRUE)), inp = pin, prev = pair_prev_h(h, a)), error = function(e) e)
            if (inherits(r, "error")) { ev("outliers_done", ok = FALSE, parent = parent, msg = paste0(sets$label[i], ": ", conditionMessage(r))); return() }
            bad <- if (isTRUE(r$reused)) character() else names(Filter(function(x) !identical(x$status, "ok"), r$results))
            if (length(bad) && length(bad) == length(r$results)) { ev("outliers_done", ok = FALSE, parent = parent, msg = paste0(sets$label[i], ": no method finished. ", .failed_text(.pair_failed(h$dir, r$pair_folder)))); return() }   # Round 113
            sens <- Filter(function(x) !(identical(x$parent, parent) && identical(sort(unlist(x$remove)), rem)), sens)
            rec <- list(parent = parent, main_data = main0, remove = as.list(rem), folder = r$pair_folder, label = r$label, kept = r$kept, not_run = r$not_run, kind = "outlier", sets = as.list(sets$label[vapply(sets$ids, function(x) identical(sort(x), rem), TRUE) & sets$eligible]))
            sens[[length(sens) + 1L]] <- rec; done[[key]] <- list(pay = pair_payload(h$dir, r$pair_folder), rec = rec); pays[[sets$set[i]]] <- done[[key]]$pay
          }
          sens_add(h$con, unname(lapply(done, `[[`, "rec")))
          scen <- outlier_scenarios(pay, sets, pays); sel <- outlier_select(scen, trig)
          res <- outlier_record(parent, sig, trig, scen, sel, NULL); res$basis <- basis0
          flds <- list(); for (d in done) for (k in sets$set[vapply(sets$ids, function(x) identical(sort(x), sort(unlist(d$rec$remove))), TRUE) & sets$eligible]) flds[[k]] <- d$rec$folder
          tryCatch(outlier_write(h$dir, parent, pay, sets, scen, sel, folders = flds), error = function(e) NULL)
          ol <- Filter(function(x) !identical(x$parent, parent), ui_state_get(h$con, "outliers") %||% list()); ol[[length(ol) + 1L]] <- res; ui_state_set(h$con, "outliers", ol)
          ev("outliers_done", ok = TRUE, parent = parent, sens = sens_marked(h), outliers = outliers_marked(h), res = res, recs = unname(lapply(done, `[[`, "rec")), payloads = stats::setNames(lapply(done, `[[`, "pay"), vapply(done, function(d) d$rec$folder, "")))
        }

BG_ACTIONS$run_ties <- function(h, a, ev) { t <- "run_ties"   # Round 28: tie sensitivity analysis (the strongest |beta/SE| as lead where equal P decided it)
          req(h); a <- as_main_run(h, a); parent <- a$folder; main0 <- .main_md5(h, parent)
          sens <- ui_state_get(h$con, "sens") %||% list()
          old <- Filter(function(x) identical(x$parent, parent) && identical(x$kind, "ties"), sens)
          idx <- if (length(old)) as.integer(sub("^P([0-9]+)_.*", "\\1", old[[1]]$folder)) else next_pair_idx(h$dir)
          r <- tryCatch(studio_run_ties(h, a$ex, a$out, unlist(a$methods), run_params(a$params)$ci_level, idx, params = run_params(a$params), pthr = .ui_pthr(a$pthr), prev = pair_prev_h(h, a)), error = function(e) e)
          if (inherits(r, "error")) { ev("sens_done", ok = FALSE, msg = conditionMessage(r)); return() }
          bad <- if (isTRUE(r$reused)) character() else names(Filter(function(x) !identical(x$status, "ok"), r$results))
          if (length(bad) && length(bad) == length(r$results)) { ev("sens_done", ok = FALSE, msg = paste("No method finished.", .failed_text(.pair_failed(h$dir, r$pair_folder)))); return() }   # Round 113: kept when at least one method finished; the failed ones are named in its results
          tryCatch(save_instrument_selection(h$dir, r$pair_folder, r$selection), error = function(e) NULL)
          rec <- list(parent = parent, main_data = main0, kind = "ties", remove = list(), folder = r$pair_folder, label = r$label, kept = r$kept, not_run = r$not_run, regions = r$ties$regions, swaps = list(out = r$ties$out, `in` = r$ties[["in"]]))
          sens_add(h$con, list(rec))
          ev("sens_done", ok = TRUE, rec = rec, sens = sens_marked(h), outliers = outliers_marked(h), payload = pair_payload(h$dir, r$pair_folder), reused = isTRUE(r$reused))
        }

BG_ACTIONS$run_harm <- function(h, a, ev) {   # Round 109: the pair again with harmonisation action 1, 2 or 3, as its own labelled pair
          # Round 119 (I-127C, E): several actions in one go ("Compare with and without palindromic variants": 1 and 3), or another cut-off (kind palcut)
          req(h); a <- as_main_run(h, a); parent <- a$folder; main0 <- .main_md5(h, parent); pal <- if (!is.null(a$pal)) list(cut = as.numeric(a$pal$cut %||% PAL_CUT), nofreq = a$pal$nofreq %||% "drop") else NULL
          acts <- if (!is.null(pal)) 2L else as.integer(unlist(a$actions %||% a$action)); n_ok <- 0L
          for (act in acts) { kd <- if (!is.null(pal)) "palcut" else paste0("harm", act)
            sens <- ui_state_get(h$con, "sens") %||% list(); old <- Filter(function(x) identical(x$parent, parent) && identical(x$kind, kd), sens)
            idx <- if (length(old)) as.integer(sub("^P([0-9]+)_.*", "\\1", old[[1]]$folder)) else next_pair_idx(h$dir)
            r <- tryCatch(studio_run_harm(h, a$ex, a$out, act, unlist(a$methods), run_params(a$params)$ci_level, idx, params = run_params(a$params), pthr = .ui_pthr(a$pthr), pal = pal, prev = pair_prev_h(h, a)), error = function(e) e)
            if (inherits(r, "error")) { ev("sens_done", ok = FALSE, msg = conditionMessage(r), more = act != utils::tail(acts, 1)); next }
            bad <- if (isTRUE(r$reused)) character() else names(Filter(function(x) !identical(x$status, "ok"), r$results))
            if (length(bad) && length(bad) == length(r$results)) { ev("sens_done", ok = FALSE, msg = paste("No method finished.", .failed_text(.pair_failed(h$dir, r$pair_folder))), more = act != utils::tail(acts, 1)); next }   # Round 113: kept when at least one method finished; the failed ones are named in its results
            rec <- list(parent = parent, main_data = main0, kind = kd, action = act, remove = list(), folder = r$pair_folder, label = r$label, kept = r$kept, not_run = r$not_run, counts = r$counts, pal = pal)
            sens_add(h$con, list(rec)); n_ok <- n_ok + 1L
            ev("sens_done", ok = TRUE, rec = rec, sens = sens_marked(h), outliers = outliers_marked(h), payload = pair_payload(h$dir, r$pair_folder), reused = isTRUE(r$reused), more = act != utils::tail(acts, 1)) }
        }

BG_ACTIONS$screen_store_move <- function(h, a, ev) {   # Round 119 (I-166): saved screens of an earlier version move to their own tables, once
          ev("live", msg = "Moving the saved associations of the instrument screens to their own tables, once for this study (the study can be used meanwhile)", why = "Saving a choice and the PheWAS filters are then fast on large screens", act = "screen_store_move")
          ok <- FALSE; for (i in 1:3) { ok <- screen_store_migrate(h$con); if (isTRUE(ok) || !(screen_store_pending(h$con) > 0)) break; Sys.sleep(2) }   # a choice saved meanwhile makes a try give way
          if (!isTRUE(ok) && screen_store_pending(h$con) > 0) ev("live", msg = "The saved screens were left as they were (they are read as before); the move is tried again the next time the study is opened", why = "", act = "screen_store_move")
        }
BG_ACTIONS$genes_lookup <- function(h, a, ev) {   # Round 119 (I-140): nearest gene of every instrument of the study's pairs, cached per build in the study
          req(h); prs <- Filter(function(p) !is.null(p$folder) && (is.null(a$folder) || identical(p$folder, a$folder)), ui_state_get(h$con, "pairs") %||% list()); by <- list()
          for (p in prs) { f <- p$folder; pay <- tryCatch(pair_payload(h$dir, f), error = function(e) NULL); if (is.null(pay)) next
            b <- tryCatch(ds_identity(as.character(unlist(p$ex))[1])$build %||% "GRCh37", error = function(e) "GRCh37"); b <- if (isTRUE(grepl("38", b))) "GRCh38" else "GRCh37"
            by[[b]] <- c(by[[b]], vapply(pay$variants %||% list(), function(v) as.character(v$id %||% ""), "")) }
          msgs <- character(); n <- 0L
          for (b in names(by)) { r <- genes_lookup(h$dir, by[[b]], b, offline = isTRUE(settings_read()$offline));   # Round 119 (full speed check, bug found): offline mode sends nothing
            n <- n + length(r$items); if (!is.null(r$error)) msgs <- c(msgs, r$error); if (length(r$skipped)) msgs <- c(msgs, sprintf("%d variants have no rsID and were not looked up.", length(r$skipped))) }
          ev("genes", ok = !length(msgs) || n > 0, genes = genes_cached(h$dir), msg = paste(c(sprintf("Genes looked up for %d variants (Ensembl VEP, saved in the study).", n), msgs), collapse = " "))
        }

BG_ACTIONS$verify_run <- function(h, a, ev) {   # Round 119 (I-149): check another person's package or capsule; works without a study and without a token
          sf <- file.path(settings_dir(), "verification_reports", ".stop")
          src <- tryCatch(verify_source(a$path), error = function(e) e); if (inherits(src, "error")) return(ev("verify_done", ok = FALSE, msg = conditionMessage(src)))
          on.exit(unlink(src$tmp, recursive = TRUE), add = TRUE)
          ev("verify_progress", step = "files", i = 0L, total = 0L)
          fl <- verify_files(src$root, src$sums); if (nzchar(src$capsule_sums %||% "")) { fc <- verify_files(src$pairs_root, src$capsule_sums); if (nrow(fc)) { fc$file <- file.path("reproducibility_capsule.zip", fc$file); fl <- rbind(fl, fc) } }
          pd <- verify_pairs(src$pairs_root); if (!length(pd)) return(ev("verify_done", ok = FALSE, msg = "No pair folder with scripts and saved results was found, so nothing can be rerun. A package needs the reproducibility capsule (or Scripts and tables) to be checked."))
          est <- list(); stopped <- FALSE
          for (i in seq_along(pd)) { if (file.exists(sf)) { stopped <- TRUE; break }; ev("verify_progress", step = "pairs", i = i, total = length(pd), pair = basename(pd[i])); est[[i]] <- verify_pair(pd[i]) }
          est <- if (length(est)) do.call(rbind, est) else verify_est_empty(); vs <- verify_versions(src); sm <- verify_summary(fl, est, vs, stopped); if (stopped) sm <- c(sprintf("Stopped after %d of %d pairs; the pairs not rerun are not verified.", length(est$pair[!duplicated(est$pair)]), length(pd)), sm)
          d <- tryCatch(verify_write(src, fl, est, vs, sm), error = function(e) "")
          rows <- function(x) unname(lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE])))
          ev("verify_done", ok = TRUE, stopped = stopped, summary = as.list(sm), files = rows(fl[fl$status != "verified", , drop = FALSE]), n_files = nrow(fl), estimates = rows(est), versions = rows(vs), report = basename(d), kind = src$kind)
        }

BG_ACTIONS$compare_list <- function(h, a, ev) {   # Round 119 (I-152): the runs that can be compared (this study and the other studies)
          req(h); r <- tryCatch(compare_runs_list(h), error = function(e) e)
          ev("runs_list", ok = !inherits(r, "error"), runs = if (!inherits(r, "error")) r, msg = if (inherits(r, "error")) conditionMessage(r) else "")
        }
BG_ACTIONS$compare_run <- function(h, a, ev) {   # Round 119 (I-152): read-only comparison of two runs, written to 06_comparisons
          req(h); r <- tryCatch({ ok_run <- function(x) { l <- compare_runs_list(h); m <- Filter(function(y) identical(y$study, x$study) && identical(y$folder, x$folder) && identical(y$archive %||% "", x$archive %||% ""), l); if (!length(m)) stop("This run is not in the list of runs; choose it again.", call. = FALSE); m[[1]] }   # only runs the list offered
            cmp <- compare_runs(h, ok_run(a$a), ok_run(a$b)); w <- compare_write(h, cmp); list(cmp = cmp, w = w) }, error = function(e) e)
          if (inherits(r, "error")) return(ev("runs_compared", key = a$key %||% "", ok = FALSE, msg = conditionMessage(r)))
          rows <- function(d) unname(lapply(seq_len(nrow(d)), function(i) as.list(d[i, , drop = FALSE])))
          ev("runs_compared", key = a$key %||% "", ok = TRUE, text = compare_text(r$cmp), svg = r$w$svg, counts = r$cmp$counts, settings = rows(r$cmp$settings_diff), datasets = rows(r$cmp$datasets),
             instruments = rows(r$cmp$instruments[r$cmp$instruments$change != "in both", , drop = FALSE]), estimates = rows(r$cmp$estimates), dir = r$w$dir, files = as.list(basename(r$w$files)))
        }
BG_ACTIONS$pair_figs <- function(h, a, ev) {   # Round 109: the package's extra figures of one pair, drawn for the Results screen (same code as the package); Round 119 (I-344): a background job
          r <- tryCatch({ req(h); pr <- Filter(function(x) identical(x$folder, a$folder), ui_state_get(h$con, "pairs") %||% list()); if (!length(pr)) stop("This pair has no saved results yet.")
            od_ <- .disp_scope(c(Filter(function(x) !is.null(x$folder), ui_state_get(h$con, "pairs") %||% list()), .left_pairs(h))); on.exit(.DISP$dup <- od_, add = TRUE)   # Round 134 (A-348)
            mv <- isTRUE(pr[[1]]$mv); cx <- .ctx_display(if (mv) mv_context(h, pr[[1]]) else pair_context(h, pr[[1]]))   # Round 110: a multivariable pair too; Round 117 (I-56): trait names
            td <- tempfile("figs-"); dir.create(file.path(td, "figures"), recursive = TRUE); on.exit(unlink(td, recursive = TRUE), add = TRUE); cl <- (cx$ce$ci_level %||% 0.95)[1]
            xf <- if (mv) mv_extra_figures(cx, td, "P", 160, cl) else extra_figures(cx, td, "P", 160, cl)
            # Round 119 (I-344): on Windows some figures were missing with no word. A figure without SVG is shown from its PNG; one that could not
            # be drawn at all, or an interactive plot that failed, is listed with the reason, so Results can say so and offer to draw them again.
            fl <- attr(xf, "failed") %||% list(); fl <- c(fl, if (length(xf) == 0L && nrow(cx$kept %||% data.frame()) >= 3L) list(list(key = "all", msg = "no figure could be drawn")))
            itry <- function(key, expr) tryCatch(expr, error = function(e) { fl[[length(fl) + 1L]] <<- list(key = key, msg = conditionMessage(e)); list() })
            fg <- lapply(xf, function(x) { s <- grep("[.]svg$", x$files, value = TRUE); pn <- grep("[.]png$", x$files, value = TRUE)
              sv <- if (length(s)) tryCatch(paste(readLines(s[1], warn = FALSE, encoding = "UTF-8"), collapse = "\n"), error = function(e) "") else ""
              png <- if (!nzchar(sv) && length(pn)) tryCatch(paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(pn[1], "raw", file.info(pn[1])$size))), error = function(e) "") else ""
              if (!nzchar(sv) && !nzchar(png)) fl[[length(fl) + 1L]] <<- list(key = x$key, msg = "the figure was drawn but could not be read back")
              list(key = x$key, caption = x$caption, svg = sv, png = png) })
            it <- c(itry("interactive_variants", interactive_pair_plots(cx, cl)), itry("interactive_scatter", interactive_figures(cx)))
            for (x in fl) message(sprintf("Figure %s of %s was not drawn: %s", x$key, a$folder, x$msg))
            list(figs = fg, inter = it, failed = fl) }, error = function(e) e)   # Round 119 (I-143): the five per-variant figures   # Round 110: the interactive mr_plot
          if (inherits(r, "error")) ev("pair_figs", ok = FALSE, folder = a$folder, seq = a$seq %||% 0, msg = conditionMessage(r)) else ev("pair_figs", ok = TRUE, folder = a$folder, seq = a$seq %||% 0, figs = r$figs, inter = r$inter, failed = r$failed)
        }
BG_ACTIONS$grid_options <- function(h, a, ev) {   # Round 119 (I-147): what the robustness grid can vary for this pair, and the estimate of the time
          step <- function(k, what) ev("grid_options_step", folder = a$folder, seq = a$seq %||% 0, step = k, total = 3L, what = what)   # Round 119 (I-342): the card shows where reading the choices is
          req(h); p <- .grid_pair(h, a$folder); r <- tryCatch({ step(1L, "reading the main analysis of this pair and its saved settings"); op <- grid_options(h, p)
            step(2L, "counting the combinations and estimating the time"); g <- grid_combos(op, a$sel %||% list()); if (isTRUE(op$custom_pthr)) op$values$pthr <- unique(c(op$values$pthr, g$pthr))   # a typed threshold stays on the list
            est <- grid_estimate(h, p, g, op); step(3L, "reading the combinations saved earlier and drawing the curve")
            list(op = op, g = g, est = est, tb = grid_table(h, p, g)) }, error = function(e) e)
          if (inherits(r, "error")) return(ev("grid_options", folder = a$folder, seq = a$seq %||% 0, ok = FALSE, msg = conditionMessage(r)))
          ev("grid_options", folder = a$folder, seq = a$seq %||% 0, ok = TRUE, opt = r$op[c("main", "values", "why", "custom_pthr")], sel = lapply(stats::setNames(names(GRID_DIMS), names(GRID_DIMS)), function(k) as.list(unique(r$g[[k]]))), labels = GRID_DIMS, n = r$est$n, left = r$est$left, secs = r$est$secs, max = GRID_MAX, view = .grid_view(h, p, r$tb, r$op), stale = isTRUE(grid_read(h, p)$stale))
        }
BG_ACTIONS$grid_run <- function(h, a, ev) {   # Round 119 (I-147): the combinations one at a time in this worker; a stop file ends the run after the current one
          req(h); p <- .grid_pair(h, a$folder); op <- grid_options(h, p); sel <- a$sel %||% list(); g <- grid_combos(op, sel)
          if (nrow(g) > GRID_MAX) return(ev("grid_done", folder = a$folder, ok = FALSE, msg = sprintf("%d combinations; choose at most %d (fewer values per choice).", nrow(g), GRID_MAX)))
          if (nrow(g) < 2L) return(ev("grid_done", folder = a$folder, ok = FALSE, msg = "Choose at least two values for one of the choices, so there is something to compare."))
          sf <- file.path(grid_dir(h, p), "stop"); dir.create(grid_dir(h, p), recursive = TRUE, showWarnings = FALSE); unlink(sf)
          cx <- pair_context(h, p); op$params <- cx$settings; op$ci <- cx$settings$ci_level %||% 0.95
          done <- .grid_done(grid_read(h, p)$results %||% list()); grid_record_sel(h, p, sel); cache <- new.env(); stopped <- FALSE
          todo <- which(!g$key %in% done)
          for (j in seq_along(todo)) { if (file.exists(sf)) { stopped <- TRUE; break }
            i <- todo[j]; ev("grid_progress", folder = a$folder, i = j, total = length(todo), all = nrow(g))
            res <- tryCatch(grid_run_one(h, p, g[i, ], op, cache), error = function(e) list(key = g$key[i], code = g$code[i], main = g$main[i], status = "failed", msg = conditionMessage(e)))
            grid_record(h, p, res) }
          unlink(sf); tb <- grid_table(h, p, g)
          ev("grid_done", folder = a$folder, ok = TRUE, stopped = stopped, view = .grid_view(h, p, tb, op))
        }

BG_ACTIONS$reviewer_check <- function(h, a, ev) {   # Round 119 (I-139): the reviewer self-check of the study, by fixed rules
          req(h); r <- tryCatch(reviewer_study(h), error = function(e) e)
          ev("reviewer", key = a$key %||% "", ok = !inherits(r, "error"), rows = if (!inherits(r, "error")) unname(lapply(seq_len(nrow(r)), function(i) as.list(r[i, , drop = FALSE]))), msg = if (inherits(r, "error")) conditionMessage(r) else "")
        }

BG_ACTIONS$prior_check <- function(h, a, ev) {   # Round 119 (I-138): earlier evidence (EpiGraphDB MR-EvE, PubMed) for the chosen datasets, cached in the study
          req(h); r <- tryCatch(prior_study(h$dir, a$ex, a$out, a$med, offline = isTRUE(settings_read()$offline), refresh = isTRUE(a$refresh)), error = function(e) e)
          ev("prior", key = a$key %||% "", ok = !inherits(r, "error"), res = if (!inherits(r, "error")) r, msg = if (inherits(r, "error")) paste("Earlier studies could not be checked:", .net_err_text(conditionMessage(r)), "Press the button below to try again.") else "")
        }

BG_ACTIONS$pop_closest <- function(h, a, ev) {   # Round 119 (I-130): closest 1000 Genomes subpopulation of each dataset of the analysed pairs
          req(h); prs <- Filter(function(p) !is.null(p$folder) && (is.null(a$folder) || identical(p$folder, a$folder)), ui_state_get(h$con, "pairs") %||% list()); out <- list(); msgs <- character()
          for (p in prs) { pay <- tryCatch(pair_payload(h$dir, p$folder), error = function(e) NULL); v <- Filter(function(z) isTRUE(z$keep), pay$variants %||% list()); if (length(v) < 3) next
            k <- data.frame(variant_id = vapply(v, function(z) as.character(z$id), ""), ea = vapply(v, function(z) as.character(z$ea %||% NA), ""), eaf_x = vapply(v, function(z) as.numeric(z$eafx %||% NA), 0), eaf_y = vapply(v, function(z) as.numeric(z$eafy %||% NA), 0), stringsAsFactors = FALSE)
            r <- tryCatch(pop_closest(h$dir, k, offline = isTRUE(settings_read()$offline)), error = function(e) list(error = conditionMessage(e))); if (!is.null(r$error)) msgs <- c(msgs, r$error); if (!is.null(r$x) || !is.null(r$y)) out[[p$folder]] <- r }
          sc <- ui_state_get(h$con, "pop_closest") %||% list(); for (f in names(out)) sc[[f]] <- out[[f]]; ui_state_set(h$con, "pop_closest", sc)
          ev("popclose", ok = length(out) > 0, data = sc, msg = paste(c(if (length(out)) sprintf("Closest 1000 Genomes subpopulations found for %d pair(s) from the instruments' effect-allele frequencies (Ensembl, saved in the study).", length(out)) else if (!length(msgs)) "No pair had three or more instruments with rsIDs and frequencies on both sides.", unique(msgs)), collapse = " "))
        }

BG_ACTIONS$screen_run <- function(h, a, ev) {   # Round 119 (I-118): instrument screen for other traits of one pair (or a typed list, gene or region)
          req(h); prs <- Filter(function(p) identical(p$folder, a$folder), ui_state_get(h$con, "pairs") %||% list()); p <- if (length(prs)) prs[[1]] else list()
          pay <- if (!is.null(a$folder)) tryCatch(pair_payload(h$dir, a$folder), error = function(e) NULL) else NULL; vars <- if (length(a$ids)) as.character(unlist(a$ids)) else vapply(pay$variants %||% list(), function(v) as.character(v$id %||% ""), ""); key <- a$key %||% a$folder %||% "_free"
          if (!length(prs) && !is.null(a$ex)) p <- list(ex = a$ex, out = a$out)
          ids <- as.character(c(unlist(p$ex), unlist(p$out))); own <- unlist(lapply(ids, function(i) tryCatch(ds_identity(i)$id, error = function(e) NULL))); qt <- unlist(lapply(ids, function(i) tryCatch(ds_identity(i)$trait, error = function(e) NULL)))
          say <- function(msg, i = NULL, n = NULL) ev("live", msg = if (is.null(i)) msg else sprintf("%s (%d of %d)", msg, i, n), why = "Only rsIDs, positions, gene names or regions are sent; every answer is saved in the study.", act = "screen_run")
          r <- tryCatch(screen_run(h$dir, a$settings %||% list(), vars, ogw_token_get(), own = own, qtraits = qt, say = say, offline = isTRUE(settings_read()$offline)), error = function(e) e)   # offline mode: answers saved in the study only
          if (inherits(r, "error")) { ev("screen", ok = FALSE, folder = key, dir = h$dir, msg = conditionMessage(r)); return() }
          sc <- ui_state_get(h$con, "screen", attach = FALSE) %||% list(); old <- sc[[key]]; ch <- old$choices %||% list(); ch <- lapply(ch, function(z) { z$drop <- as.list(screen_choice_drop(r, z)$ids); z })
          sc[[key]] <- list(res = r, choices = ch, folder = a$folder); ui_state_set(h$con, "screen", sc); if (!is.null(a$folder)) tryCatch(screen_write(h$dir, a$folder, r, ch), error = function(e) NULL)
          ev("screen", ok = TRUE, folder = key, dir = h$dir, data = sc[[key]], msg = sprintf("%s: %d variants, %d associations at P at or below %s.%s", { ct <- screen_coverage_text(r); if (is.null(ct)) "Screen done" else if (grepl("^Querying again", ct)) "Screen done with the answers saved before (querying again did not get through)" else "Screen incomplete" }, length(r$variants), NROW(r$hits), format(signif(r$p_used, 3)), if (length(r$notes)) paste0(" ", paste(r$notes, collapse = " ")) else ""))
        }

BG_ACTIONS$mediation <- function(h, a, ev) { t <- "mediation"   # Round 57: write and run the mediation script over the study's mediation pairs
          req(h); .say("Mediation: combining the steps into the total, direct and indirect effects and the proportion mediated, with delta-method intervals", "The total effect comes from univariable MR, the direct effect from multivariable MR; the indirect effect is their product (exposure on mediator times mediator on outcome) and also total minus direct.")
          res <- mediation_run(h, ui_state_get(h$con, "pairs") %||% list())
          ev("mediation", rows = if (is.null(res)) list() else lapply(seq_len(nrow(res)), function(i) as.list(res[i, , drop = FALSE])), spec = attr(res, "spec"))   # Shiny sends a data frame by columns
        }

BG_ACTIONS$bidir_cml <- function(h, a, ev) { t <- "bidir_cml"   # Round 63: bidirectional constrained maximum likelihood over each forward/reverse couple
          req(h); if (!requireNamespace("BiDirectCausal", quietly = TRUE)) { ev("bidir_cml", rows = list(), msg = "BiDirectCausal is not installed in this runtime."); return() }
          .say("Bidirectional MR-cML: estimating both directions together for each pair of traits", "Fitting both directions jointly allows for the reverse effect when estimating each one.")
          res <- bidir_cml_run(h, ui_state_get(h$con, "pairs") %||% list(), reuse = TRUE, max_s = if (isTRUE(a$go)) Inf else BIDIR_CML_AUTO_S)   # Round 146 (A-733): a saved result is shown, not calculated again each time the study is opened
          ev("bidir_cml", rows = unlist(lapply(names(res), function(k) { r <- res[[k]]; if (!is.data.frame(r)) return(list())
            lapply(seq_len(nrow(r)), function(i) c(list(forward = k, scale_stale = as.list(attr(r, "scale_stale") %||% character()), was = attr(r, "was") %||% ""), as.list(r[i, , drop = FALSE]))) }), recursive = FALSE), errors = Filter(Negate(is.data.frame), res))   # Round 119 (I-296): scale_stale
        }

BG_ACTIONS$build_package <- function(h, a, ev) { t <- "build_package"
          req(h)
          r <- tryCatch(build_package(h, unlist(a$items), a$width_mm, a$pub, journal = a$journal), error = function(e) e)
          if (inherits(r, "error")) { ev("package_done", ok = FALSE, msg = conditionMessage(r)); return() }
          ev("package_done", ok = TRUE, folder = r$folder, files = as.list(r$files), notes = as.list(r$notes), simulated = r$simulated, strobe = r$strobe, dpi = r$dpi, tiff = r$tiff, fonts = .fig_cairo())   # Round 91: whether the figure fonts are embedded
        }

# Round 116 (I-1, I-2): whether both exposures of each pair have complete summary statistics, and what can be downloaded
mv_overlap_full <- function(pairs) lapply(pairs %||% list(), function(pr) { pr <- unlist(pr)
  s <- tryCatch(full_gwas_status(pr[1], pr[2]), error = function(e) list(ok = FALSE, why = "instruments"))
  cat <- tryCatch(ogw_catalogue_read(), error = function(e) NULL)   # Round 118 (I-98): size and time of each download, shown before the buttons
  need <- lapply(s$need %||% list(), function(n) { ns <- if (!is.null(cat) && !is.null(n$id)) cat$nsnp[match(n$id, cat$id)] else NA_real_; c(n, list(dl_note = fullgwas_size_note(ns))) })
  list(key = .mvo_key(pr[1], pr[2]), ok = isTRUE(s$ok), why = s$why %||% "", need = need) })
BG_ACTIONS$validate <- function(h, a, ev) {
  pairs <- lapply(a$pairs %||% list(), function(p) list(ex = unlist(p$ex), out = unlist(p$out), med = p$med, noovl = p$noovl))
  r <- tryCatch(study_validate(h, pairs), error = function(e) e)
  if (inherits(r, "error")) { ev("validation", sid = a$sid, rows = list(), msg = conditionMessage(r)); return() }
  ev("validation", sid = a$sid, rows = lapply(seq_len(nrow(r)), function(i) as.list(r[i, , drop = FALSE])), msg = "", scale = attr(r, "scale") %||% list())
}
BG_ACTIONS$scale_convert <- function(h, a, ev) {   # Round 119 (I-291, option 3): converts (or undoes) one dataset, only on the analyst's press
  tr <- sub("^lib:", "", as.character(a$id %||% "")); undo <- isTRUE(a$undo)
  r <- tryCatch(if (undo) library_scale_undo(tr) else library_scale_convert(tr, confirmed = isTRUE(a$confirmed)), error = function(e) e)
  ev("scale_done", id = a$id, undo = undo, ok = !inherits(r, "error"), msg = if (inherits(r, "error")) conditionMessage(r) else "", items = library_list(), catalogue = catalogue_all())
}
BG_ACTIONS$mv_corr <- function(h, a, ev) {
  r <- tryCatch(mv_corr_compute(h, a$a, a$b, accept = a$accept), error = function(e) e)   # Round 116 (I-41)
  ev("mv_overlap", ov = mv_overlap_get(h), full = mv_overlap_full(a$pairs), prior = mv_overlap_priors(h, a$pairs), conflicts = as.list(overlap_conflicts(h)), corr_key = .mvo_key(a$a, a$b), msg = if (inherits(r, "error")) conditionMessage(r) else "")
}
BG_ACTIONS$facts <- function(h, a, ev) {   # Round 119 (I-388): the Check step's reading and matching of every pair, in the background
          pt <- .ui_pthr(a$pthr); np <- length(a$pairs); ip <- 0L; f <- lapply(a$pairs, function(p) tryCatch({ ip <<- ip + 1L
            .say(sprintf("Pair %d of %d, %s \u2192 %s: reading both datasets, %s and matching each one in the outcome", ip, np, paste(sub("^lib:", "", unlist(p[[1]])), collapse = " + "), sub("^lib:", "", p[[2]]), pthr_words(pt, p[[1]])), "Each instrument's effect on the exposure and on the outcome must refer to the same allele, so the alleles are aligned and ambiguous variants are handled before anything is estimated.")
            mi <- if (length(p) > 2 && !is.null(p[[3]])) mediation_pair_input(p[[3]], pt) else NULL   # Round 57: mediation steps
            if (length(unlist(p[[1]])) > 1) mv_pair_facts(p[[1]], p[[2]], pt, mi) else pair_facts(p[[1]], p[[2]], pt, mi, genes = if (!is.null(h)) tryCatch(genes_cached(h$dir), error = function(e) list()) else list()) }, error = function(e) list(error = conditionMessage(e))))   # Round 50: MVMR pairs
          kept <- Filter(function(x) is.null(x$error), f); if (nzchar(a$rds %||% "")) saveRDS(kept, a$rds)
          .say("Running the checks: instrument strength (F statistics), ancestry, sample overlap, units, palindromic variants, allele frequencies and the direction of effect", "Each check is shown with what it means; items marked REVIEW do not stop the study and are written into the limitations.")
          ev("facts", sid = a$sid, facts = f, check = check_opts_for(h, a), check_auto = tryCatch(mv_ex_clump(action_mv_ex(h, a)), error = function(e) NULL), feas = feasibility(Filter(function(x) !isTRUE(x$mv), kept), run_params(a$params %||% list()), if (!is.null(h)) overlap_get(h) else list(), kind = a$kind))
}
BG_ACTIONS$med_prepare <- function(h, a, ev) {   # Round 72c: the mediators of a mediation study in both forms, and its multivariable sets, from OpenGWAS where needed; Round 119 (I-388): in the background
          r <- tryCatch(c(mediation_prepare(a$x, unlist(a$ms), a$y, ogw_token_get(), isTRUE(settings_read()$offline)), list(ok = TRUE)), error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
          ev("med_ready", sid = a$sid, r = r, items = library_list(), catalogue = catalogue_all())
}
BG_ACTIONS$mv_prepare <- function(h, a, ev) {   # Round 72c: multivariable sets from OpenGWAS downloads (no-op for imported full summary statistics); Round 119 (I-388): in the background
          rows <- lapply(a$sets, function(q) tryCatch({ ex <- unlist(q[[1]]); out <- q[[2]]
              rs <- lapply(ex, function(e) tryCatch(library_recipe(sub("^lib:", "", e)), error = function(z) NULL))
              if (all(startsWith(ex, "lib:")) && all(vapply(rs, function(r) !is.null(r) && .is_ogw_instruments(r), TRUE))) {
                r <- ogw_mv_build(ex, out, ogw_token_get(), isTRUE(settings_read()$offline)); list(ok = TRUE, note = if (isTRUE(r$reused)) sprintf("reused \"%s\" from the Data library (same exposure and outcome data)", r$name) else if (!is.null(r$ledger$main)) sprintf("prepared \"%s\": %d instruments of %s; every exposure and the outcome were looked up on OpenGWAS at all of them", r$name, r$ledger$final, r$ledger$main) else sprintf("prepared \"%s\": %d joint instruments (clumped on %s); every exposure and the outcome were looked up on OpenGWAS at all of them, so the exposure an outcome download was made for does not matter", r$name, r$ledger$final, r$ledger$clumped_where)) }
              else list(ok = TRUE, note = "") }, error = function(e) list(ok = FALSE, msg = conditionMessage(e))))
          ev("mv_ready", sid = a$sid, rows = rows, items = library_list(), catalogue = catalogue_all())
}
BG_ACTIONS$out_prepare <- function(h, a, ev) {   # Round 88: a two-sample study's outcome looked up again for each exposure it was not downloaded for (in the engine: the token stays in its memory); Round 119 (I-388): in the background
          pref <- unique(unlist(lapply(a$pairs, `[[`, 2)))   # the study's own outcomes are preferred to older lookups in the library
          rows <- lapply(a$pairs, function(q) tryCatch(c(pair_outcome_for(q[[1]], q[[2]], ogw_token_get(), isTRUE(settings_read()$offline), prefer = pref), list(ok = TRUE)),
                                                        error = function(e) list(ok = FALSE, msg = conditionMessage(e))))
          ev("out_ready", sid = a$sid, rows = rows, items = library_list(), catalogue = catalogue_all())
}
BG_ACTIONS$bidir_prepare <- function(h, a, ev) {   # Round 72c: the reverse pairs of a bidirectional study, prepared from OpenGWAS where needed; Round 119 (I-388): in the background
          rows <- lapply(a$pairs, function(q) tryCatch(c(bidir_reverse(q[[1]], q[[2]], ogw_token_get(), isTRUE(settings_read()$offline), rev_p = a$rev_p), list(ok = TRUE)),
                                                        error = function(e) list(ok = FALSE, msg = conditionMessage(e))))
          ev("bidir_ready", sid = a$sid, rows = rows, items = library_list(), catalogue = catalogue_all())
}
BG_ACTIONS$ogw_check_exposure <- function(h, a, ev) {   # Round 119 (I-388): OpenGWAS in the background (it can take minutes)
          r <- tryCatch(ogw_check_exposure(a$id, ogw_token_get(), as.numeric(a$p), as.numeric(a$r2), as.numeric(a$kb), a$pop, isTRUE(settings_read()$offline), where = if (isTRUE(a$where %in% c("local", "server_live", "list"))) a$where else "server", snps = as.character(a$snps %||% ""), list_source = as.character(a$list_source %||% "")), error = function(e) e)
          if (inherits(r, "error")) ev("ogw_checked", ok = FALSE, sig = a$sig, msg = conditionMessage(r)) else ev("ogw_checked", ok = TRUE, sig = a$sig, res = r)
}
BG_ACTIONS$ogw_check_outcome <- function(h, a, ev) {   # Round 119 (I-388): OpenGWAS in the background (it can take minutes)
          r <- tryCatch(ogw_check_outcome(a$id, a$exposure, ogw_token_get(), !identical(a$proxies, FALSE), as.numeric(a$rsq), as.numeric(a$maf), isTRUE(settings_read()$offline)), error = function(e) e)
          if (inherits(r, "error")) ev("ogw_checked", ok = FALSE, sig = a$sig, msg = conditionMessage(r)) else ev("ogw_checked", ok = TRUE, sig = a$sig, res = r)
}
BG_ACTIONS$ogw_dl_exposure <- function(h, a, ev) {   # Round 119 (I-388): OpenGWAS in the background (it can take minutes)
          r <- tryCatch(ogw_get_exposure(a$id, ogw_token_get(), as.numeric(a$p), as.numeric(a$r2), as.numeric(a$kb), a$pop, a$name, isTRUE(settings_read()$offline), where = if (isTRUE(a$where %in% c("local", "server_live", "list"))) a$where else "server", snps = as.character(a$snps %||% ""), list_source = as.character(a$list_source %||% ""), replace = as.character(a$replace %||% ""), search = ogw_search_record(a$query, a$typed, a$via)), error = function(e) e)
          if (inherits(r, "error")) { ev("ogw_dl", ok = FALSE, msg = conditionMessage(r)); return() }
          hidden_drop("library", r$trait)
          ev("ogw_dl", ok = TRUE, rec = r, reused = isTRUE(r$reused), items = library_list(), templates = template_list(), catalogue = catalogue_all())
}
BG_ACTIONS$ogw_dl_outcome <- function(h, a, ev) {   # Round 119 (I-388): OpenGWAS in the background (it can take minutes)
          r <- tryCatch(ogw_get_outcome(a$id, a$exposure, ogw_token_get(), !identical(a$proxies, FALSE), as.numeric(a$rsq), as.numeric(a$maf), a$name, isTRUE(settings_read()$offline), search = ogw_search_record(a$query, a$typed, a$via)), error = function(e) e)
          if (inherits(r, "error")) { ev("ogw_dl", ok = FALSE, msg = conditionMessage(r)); return() }
          hidden_drop("library", r$trait)
          ev("ogw_dl", ok = TRUE, rec = r, reused = isTRUE(r$reused), items = library_list(), templates = template_list(), catalogue = catalogue_all())
}
BG_ACTIONS$fullgwas_plan <- function(h, a, ev) {   # Round 119 (I-388): OpenGWAS in the background (it can take minutes)
          r <- tryCatch(fullgwas_plan(a$id, ogw_token_get(), isTRUE(settings_read()$offline)), error = function(e) e)
          if (inherits(r, "error")) ev("fullgwas_plan", ok = FALSE, id = a$id, msg = conditionMessage(r)) else ev("fullgwas_plan", ok = TRUE, id = a$id, plan = r)
}
BG_ACTIONS$outlier_lookup <- function(h, a, ev) {   # Round 49 (FR-106, FR-112): nearest gene (Ensembl) and other-trait associations (OpenGWAS) of the flagged variants; Round 119 (I-388): in the background
          req(h)
          ol <- ui_state_get(h$con, "outliers") %||% list(); j <- which(vapply(ol, function(x) identical(x$parent, a$folder), TRUE))
          if (!length(j)) return(invisible())
          own <- unlist(lapply(c(a$ex, a$out), function(id) if (startsWith(id %||% "", "lib:")) tryCatch(library_recipe(sub("^lib:", "", id))$source$id, error = function(e) NULL)))   # the pair's own GWAS are not "other" traits
          lk <- tryCatch(outlier_lookup(ol[[j[1]]], ogw_token_get(), exclude = own, offline = isTRUE(settings_read()$offline)), error = function(e) e)
          if (inherits(lk, "error")) { ev("outlier_lookup_done", ok = FALSE, parent = a$folder, msg = conditionMessage(lk)); return() }
          # Round 135 (A-436): the lookup takes long; the list is read again, so a set confirmed or an analysis repeated meanwhile is kept
          sets_of <- function(x) lapply(x$scenarios, function(z) sort(as.character(unlist(z$ids)))); was <- sets_of(ol[[j[1]]])
          ol <- ui_state_get(h$con, "outliers") %||% list(); j <- which(vapply(ol, function(x) identical(x$parent, a$folder), TRUE))
          if (!length(j) || !identical(sets_of(ol[[j[1]]]), was)) { ev("outlier_lookup_done", ok = FALSE, parent = a$folder, msg = "The outlier analysis was run again during the lookup. Look up the variants of the new result."); return() }
          ol[[j[1]]]$lookup <- list(rows = unname(lapply(seq_len(nrow(lk$rows)), function(i) as.list(lk$rows[i, , drop = FALSE]))), notes = as.list(lk$notes), date = lk$date, skipped = as.list(lk$skipped), sources = as.list(lk$sources))
          ui_state_set(h$con, "outliers", ol); tryCatch(outlier_write_lookup(h$dir, a$folder, lk), error = function(e) NULL)
          ev("outlier_lookup_done", ok = TRUE, parent = a$folder, res = ol[[j[1]]])
}
BG_ACTIONS$ogw_catalogue_update <- function(h, a, ev) {   # Round 119 (I-388): the catalogue download in the background
          r <- tryCatch(ogw_catalogue_update(ogw_token_get(), isTRUE(settings_read()$offline)), error = function(e) e)
          ev("ogw_cat", ok = !inherits(r, "error"), status = if (!inherits(r, "error")) r, msg = if (inherits(r, "error")) conditionMessage(r) else "")
}
BG_ACTIONS$ldsc <- function(h, a, ev) { t <- "ldsc"
          req(h); p <- Find(function(q) identical(q$folder, a$folder), ui_state_get(h$con, "pairs") %||% list()); if (is.null(p)) return()
          res <- if (identical(t, "ldsc_get")) ldsc_pair_read(h, p) else {
            if (!requireNamespace("GenomicSEM", quietly = TRUE)) { ev("ldsc", folder = a$folder, rows = list(), msg = "GenomicSEM is not installed in this runtime."); return() }
            prev <- vapply(1:2, function(i) suppressWarnings(as.numeric(a$prev[[i]] %||% NA)), 0)
            tryCatch(ldsc_pair_run(h, p, a$source, prev, accept = a$accept), error = function(e) e) }
          if (inherits(res, "error")) { ev("ldsc", folder = a$folder, rows = list(), msg = conditionMessage(res), anc = .pair_ldref(p, "ldsc"), ldref = ldref_read(h, p, "ldsc")); return() }
          ev("ldsc", folder = a$folder, rows = if (is.null(res)) list() else lapply(seq_len(nrow(res)), function(i) as.list(res[i, , drop = FALSE])), text = if (is.null(res)) "" else ldsc_text(res), prep = if (is.null(res)) "" else paste(prep_note(h$dir, a$folder, "ldsc"), collapse = " "), anc = .pair_ldref(p, "ldsc"), ldref = ldref_read(h, p, "ldsc"))
        }

BG_ACTIONS$run_pair <- function(h, a, ev) { t0 <- Sys.time()
  pair_done <- function(...) { t1 <- Sys.time(); v <- list(...); if (is.character(v$msg)) v$msg <- msg_clean(v$msg)   # Round 146 (A-751): the file and the reason
    do.call(ev, c(list("pair_done"), v, list( build = mrs_version_text(), started = format(t0, "%H:%M:%S"), finished = format(t1, "%H:%M:%S"), secs = round(as.numeric(difftime(t1, t0, units = "secs")))))) }
      req(h)
      pt <- .ui_pthr(a$pthr)
      mvp <- length(unlist(a$ex)) > 1   # Round 50: several exposures in one model
      inp <- tryCatch(if (!is.null(a$med)) mediation_pair_input(a$med, pt) else if (mvp) mv_pair_input(a$ex, a$out, pt) else pair_input(a$ex, a$out, pt), error = function(e) e)   # Round 57: mediation steps
      if (mvp && !inherits(inp, "error")) inp <- tryCatch({ inp$input <- mv_with_cov(h, a$ex, inp$input); inp }, error = function(e) e)   # Round 55
      if (inherits(inp, "error")) { pair_done(i = a$i, ok = FALSE, msg = conditionMessage(inp)); return() }
      meths <- unlist(a$methods); prm <- run_params(a$params); ci <- prm$ci_level
      mvids <- if (!is.null(a$med)) { m <- a$med; if (identical(m$role, "direct")) c(m$x, m$m) else if (identical(m$role, "joint")) c(m$x, unlist(m$ms)) else NULL } else if (mvp) unlist(a$ex) else NULL
      if (length(mvids) > 1) { prm <- tryCatch(mv_corr_params(h, mvids, prm), error = function(e) e); if (inherits(prm, "error")) { pair_done(i = a$i, ok = FALSE, msg = conditionMessage(prm)); return() } }   # Round 116 (I-2)
      sx_auto <- simex_auto(meths, inp$input$data, prm$min_f); meths <- sx_auto$methods   # Round 109: MR-Egger with SIMEX added for this pair when its I2GX is below 0.9
      live_reset(); .say(sprintf("Pair %s: %s \u2192 %s, %d instruments; preparing the analysis data and writing one R script per method", a$i + 1L, inp$exposure_label, inp$outcome_label, nrow(.used_data(inp$input$data, prm$min_f))), "The scripts and the data are saved in the pair folder, so every result can be rerun in R and checked.")
      # The contract slugs labels to 30 characters, so two different traits can share a folder name. The pair number keeps them apart.
      old <- Filter(function(p) identical(p$ex, a$ex) && identical(p$out, a$out), ui_state_get(h$con, "pairs") %||% list())
      idx <- if (length(old)) as.integer(sub("^P([0-9]+)_.*", "\\1", old[[1]]$folder)) else next_pair_idx(h$dir)
      sti <- if (any(c("steiger", "ivw_steiger") %in% meths)) steiger_input(inp, list(x = a$prev$x, y = a$prev$y)) else NULL   # prevalence the analyst entered for a binary trait
      r <- tryCatch(studio_run(h, inp$exposure_label, inp$outcome_label, inp$input, meths, ci, idx = idx, params = prm, steiger_in = sti), error = function(e) e)
      if (inherits(r, "error")) { pair_done(i = a$i, ok = FALSE, msg = conditionMessage(r)); return() }
      if (!is.null(attr(prm, "mv_r_source"))) tryCatch({ writeLines(attr(prm, "mv_r_source"), file.path(r$pair_dir, "mv_correlation_source.txt")); manifest_register(h$dir, file.path("03_pairs", r$pair_folder, "mv_correlation_source.txt"), role = "mv_correlation_source") }, error = function(e) NULL)
      bad <- if (isTRUE(r$reused)) character() else names(Filter(function(x) !identical(x$status, "ok"), r$results))
      # Round 70c: each method runs on its own; the pair fails only when no method finished, otherwise it is saved and the failures are named
      if (length(bad) && length(bad) == length(r$results)) { pair_done(i = a$i, ok = FALSE, msg = paste("No method finished.", .failed_text(.pair_failed(h$dir, r$pair_folder)))); return() }
      if (length(bad)) r$left_out <- c(r$left_out, stats::setNames(vapply(bad, function(m) { f <- .fail_info(file.path(h$dir, "03_pairs", r$pair_folder), m); sprintf("did not finish: %s. %s", f$reason, f$remedy) }, ""), bad))   # Round 113: the reason and what to do
      tryCatch(save_instrument_selection(h$dir, r$pair_folder, inp$selection), error = function(e) NULL)
      tryCatch(save_eaf_check(h$dir, r$pair_folder, inp$eaf_rows), error = function(e) NULL)   # Round 33
      tryCatch(pair_scale_record(h$dir, r$pair_folder, c(unlist(a$ex), unlist(a$out))), error = function(e) NULL)   # Round 119 (I-291, option 3)
      tryCatch(writeLines(setdiff(unlist(a$methods), METHOD_OPTIONS), file.path(h$dir, "03_pairs", r$pair_folder, "methods_chosen.txt")), error = function(e) NULL); tryCatch(manifest_register(h$dir, file.path("03_pairs", r$pair_folder, "methods_chosen.txt"), role = "methods_chosen"), error = function(e) NULL)   # Round 118 (I-100): what the analyst chose, for the counts
      pl <- ui_state_get(h$con, "pairs") %||% list()
      pl <- Filter(function(p) !(identical(p$ex, a$ex) && identical(p$out, a$out)), pl)
      pl[[length(pl) + 1L]] <- list(ex = a$ex, out = a$out, rev = isTRUE(a$rev), revOf = a$revOf, mv = mvp, med = a$med, exNames = if (mvp) as.list(inp$exposure_labels) else NULL, exName = inp$exposure_label, outName = inp$outcome_label, folder = r$pair_folder, methods = as.list(meths), build = mrs_version_text(), ci = ci, params = as.list(prm), prev = list(x = a$prev$x, y = a$prev$y), pthr = inp$ledger$threshold %||% inp$ledger$mv$threshold %||% pt, simulated = isTRUE(inp$simulated), ledger = inp$ledger, anc_x = inp$anc_x, anc_y = inp$anc_y)
      ui_state_set(h$con, "pairs", pl)
      tryCatch(dataset_searches_save(h$dir, lapply(pl, function(p) c(p$ex, p$out, p$med))), error = function(e) NULL)   # Round 119 (I-132): the searches behind the study's OpenGWAS datasets
      rp <- if (isTRUE(r$reused)) NULL else tryCatch(pair_replay(h$dir, r$pair_folder), error = function(e) NULL)   # Round 91: the run's last line says how the replay check ended
      .say(if (isTRUE(r$reused)) "These results were already saved with the same data and settings, so they are reused" else if (is.null(rp)) "Saved. The replay check did not run" else
           switch(as.character(rp$status %||% ""), identical = sprintf("Replay check finished: all %s numbers identical to the first run. Saved.", format(rp$n_values_compared %||% NA, big.mark = ",")),
                  failed = paste("Saved. The replay check could not finish:", rp$reason %||% paste0("the rerun of the scripts stopped (last line: ", utils::tail(c("none", trimws(rp$console_tail %||% character())), 1), "); see 07_replay_check.")),   # Round 119 (I-364)
                  sprintf("Replay check finished: %s (largest relative difference %s; see 07_replay_check). Saved.", gsub("_", " ", rp$status %||% "unknown"), format(signif(rp$max_rel_diff %||% NA, 2)))))
      pair_done(i = a$i, ok = TRUE, folder = r$pair_folder, reused = isTRUE(r$reused), payload = pair_payload(h$dir, r$pair_folder), sens = sens_marked(h), outliers = outliers_marked(h), user_note = r$user_note %||% "", left_out = if (length(r$left_out)) paste(sprintf("%s %s", vapply(names(r$left_out), .method_label, ""), sub("^left out, ([A-Z])", "left out: \\1", sub("\\.?$", ".", r$left_out))), collapse = " ") else "")
}

mr_server <- function(engine_dir) {
  # Round 123 (I-482): before the first web request of any kind, not only OpenGWAS; the bundled libcurl remembers the build machine's certificate path
  try(ogw_ca_setup(), silent = TRUE)
  function(input, output, session) {
    output$hello <- renderText("connected")
    rv <- reactiveValues(h = NULL, imp = NULL)
    ev <- function(t, ...) session$sendCustomMessage("ev", c(list(t = t), list(...)))
    options(mrstudio.say = function(msg, why = "") ev("live", msg = msg, why = why, act = getOption("mrstudio.act", "")))   # Round 75d: live narration of the background work; Round 80: each message names its action (its own box on the screen)
    options(mrstudio.script_progress = function(dir, console_name) live_scripts(dir, console_name))   # Round 75e: which method is running, on the Run screen
    # Round 75f: one pair (what the run_pair event did), and the queue the engine works through by itself. Between pairs the queue returns
    # to Shiny's event loop (later::later), so Pause and Stop from the window are handled; the run no longer needs the window to ask for
    # each pair, so it continues when the screen is locked or the window hidden. At the end the computer may sleep again and the
    # notification is shown by the engine.
    # Round 75g: the input of a saved pair, rebuilt from its own record. A mediation step uses its own datasets (for exposure -> mediator,
    # the mediator looked up at the exposure's instruments), which its plain exposure and outcome labels do not say; instrument review,
    # sensitivity reruns and the outlier analysis failed on such pairs ("TG was imported as an exposure only").
    pair_inp <- function(a) {
      rec <- if (!is.null(rv$h) && !is.null(a$folder)) Filter(function(p) identical(p$folder, a$folder), ui_state_get(rv$h$con, "pairs") %||% list()) else list()
      med <- if (length(rec)) rec[[1]]$med else NULL
      if (is.null(med)) return(NULL)
      mediation_pair_input(med, .ui_pthr(a$pthr %||% rec[[1]]$pthr))
    }
    # Round 80: a finished pair carries its start, finish and duration as the engine measured them, so the screen shows the right times
    # even when the window was asleep (a locked screen) and receives the news late
    pair_done <- function(...) { t0 <- rq$t_start %||% Sys.time(); t1 <- Sys.time()
      ev("pair_done", ..., build = mrs_version_text(), started = format(t0, "%H:%M:%S"), finished = format(t1, "%H:%M:%S"), secs = round(as.numeric(difftime(t1, t0, units = "secs")))) }
    # Round 83: one pair is run by BG_ACTIONS$run_pair in a background process (bg_core.R); the queue below starts it and passes on its messages
    rq <- new.env()
    xq <- new.env()   # Round 119 (I-137): the download queue of a ready exposure list (main process, one dataset at a time; the token never goes to a file)
    exl_step <- function() {
      if (isTRUE(xq$stop) || xq$i >= length(xq$ids)) { xq$busy <- FALSE
        fin <- tryCatch({ exposure_list_finish(xq$dir, xq$key, xq$got_ids, xq$failed, stopped = isTRUE(xq$stop) && xq$i < length(xq$ids)); "" }, error = function(e) conditionMessage(e))
        ev("exl_done", ok = TRUE, stopped = isTRUE(xq$stop) && xq$i < length(xq$ids), got = as.list(xq$got), failed = xq$failed, total = length(xq$ids), note = paste(c(if (nzchar(xq$halt %||% "")) xq$halt, if (nzchar(fin)) paste("The list record could not be updated:", fin)), collapse = " "),
           items = tryCatch(library_list(), error = function(e) NULL), catalogue = tryCatch(catalogue_all(), error = function(e) NULL)); return(invisible()) }
      xq$i <- xq$i + 1L; id <- xq$ids[xq$i]; row <- xq$mem[xq$mem$id == id, , drop = FALSE]
      ev("exl_progress", i = xq$i, total = length(xq$ids), id = id, trait = row$trait[1] %||% id)
      r <- tryCatch(ogw_get_exposure(id, ogw_token_get(), 5e-8, 0.001, 10000, ogw_pop_code(row$population[1]), NULL, isTRUE(settings_read()$offline), where = "server_live",
                                     search = list(query = NULL, via = sprintf("ready list %s, version %s", xq$key, EXPOSURE_LISTS$version), recorded_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))), error = function(e) e)
      if (inherits(r, "error")) xq$failed[[length(xq$failed) + 1L]] <- list(id = id, trait = row$trait[1] %||% id, why = conditionMessage(r)) else { xq$got <- c(xq$got, r$trait); xq$got_ids <- c(xq$got_ids, id) }
      if (inherits(r, "error")) { h <- exl_halt(conditionMessage(r), xq$run_fail); xq$run_fail <- h$run; if (nzchar(h$halt)) { xq$stop <- TRUE; xq$halt <- h$halt } } else xq$run_fail <- 0L
      later::later(exl_step, 0.05); invisible() }
    run_queue_step <- function() {
      if (is.null(rq$pairs)) return(invisible())
      if (isTRUE(rq$busy)) return(invisible())   # one pair at a time: the step after the running pair is called by its end
      if (isTRUE(rq$pause) && !isTRUE(rq$stop)) return(invisible())   # continued by run_pause(on = FALSE)
      if (isTRUE(rq$stop) || rq$k > length(rq$pairs)) {
        stopped <- isTRUE(rq$stop) && rq$k <= length(rq$pairs); rq$pairs <- NULL
        keep_awake_stop()
        if (!lab_mode() && isTRUE(settings_read()$notify)) notify_done("MR Studio", sprintf("%s %s: %d of %d pair%s saved.", if (nzchar(rq$study)) rq$study else "The analysis", if (stopped) "stopped" else "finished", rq$ok + rq$done_before, rq$total, if (rq$total == 1) "" else "s"))
        evs(rq$name, "run_queue_done", stopped = stopped); return(invisible()) }
      a <- rq$pairs[[rq$k]]; a$check <- rq$check; rq$k <- rq$k + 1L; rq$t_start <- Sys.time()
      # Round 83: the pair runs in a background process; its messages reach the screen as it sends them, and the next pair starts when it ends
      job <- tryCatch(bg_start(rq$dir, "run_pair", a, act = "run_all"), error = function(e) e)
      if (inherits(job, "error")) { evs(rq$name, "pair_done", i = a$i, ok = FALSE, msg = conditionMessage(job)); later::later(run_queue_step, 0.05); return(invisible()) }
      rq$busy <- TRUE
      bg_watch(job, rq$name, on_line = function(ln) if (startsWith(ln, '{"t":"pair_done"') && isTRUE(jsonlite::parse_json(ln)$ok)) rq$ok <- rq$ok + 1L,
               on_done = function(r) { rq$busy <- FALSE; later::later(run_queue_step, 0.05) })
      invisible()
    }
    # Round 83: background jobs. Their messages are passed on every half second, tagged with their study, so the screen files them under
    # that study even when another study is open.
    bg <- new.env(); bg$jobs <- list()
    evs <- function(study, t, ...) tryCatch(session$sendCustomMessage("ev", c(list(t = t), list(...), list(`_study` = study))), error = function(e) NULL)
    bg_tick <- function() {
      for (job in names(bg$jobs)) { j <- bg$jobs[[job]]
        # Round 119 (I-351, Windows tester 21 Dec): one failed read of a job's events (Windows can refuse it while the job writes) ended the
        # watch: the screen said "Finished" after the first step, its result never came and the button stayed on "Screening...". A failed
        # read is tried again at the next tick; only 50 failures in a row end the watch, with a message that says so.
        r <- tryCatch(bg_poll(job, j$at), error = function(e) e)
        if (inherits(r, "error")) { ne <- (j$errs %||% 0L) + 1L; bg$jobs[[job]]$errs <- ne; if (ne < 50L) next
          r <- list(lines = as.character(jsonlite::toJSON(list(t = "error", msg = paste("MR Studio could not read the progress of a background task, so it stopped waiting for it. What it saved is kept. The reason:", conditionMessage(r)), job = job, job_t = tryCatch(.bg_status(job)$t %||% "", error = function(e) ""), sid = .bg_job_sid(job)), auto_unbox = TRUE)), at = j$at, done = TRUE)
        } else if (!is.null(j$errs)) bg$jobs[[job]]$errs <- NULL
        for (ln in r$lines) { if (!isTRUE(j$quiet)) tryCatch(session$sendCustomMessage("evraw", list(s = j$study, j = ln)), error = function(e) NULL); if (is.function(j$on_line)) tryCatch(j$on_line(ln), error = function(e) NULL) }
        if (isTRUE(r$done)) { bg$jobs[[job]] <- NULL; bg_studies(); if (is.function(j$on_done)) j$on_done(r) } else bg$jobs[[job]]$at <- r$at }
      if (length(bg$jobs)) engine_after(bg_tick, BG_POLL_S); invisible()
    }
    # Round 134 (A-353, A-361): what Check read of the pairs is kept for each set of pairs (sid), so a study that was left and opened again gets its own answer;
    # only the newest reading of a set counts, a question that comes before it has ended waits, and one without a reading makes the screen ask for the reading again
    fx <- new.env(); fx$facts <- list(); fx$pend <- list(); fx$wait <- list()
    feas_ev <- function(a, f) ev("feas", sid = a$sid, feas = feasibility(Filter(function(x) !isTRUE(x$mv), f), run_params(a$params %||% list()), if (!is.null(isolate(rv$h))) overlap_get(isolate(rv$h)) else list(), kind = a$kind))
    fx_key <- function(a) paste0("s", if (is.null(a$sid)) "" else as.character(a$sid)[1])
    fx_done <- function(k, rds) { f <- tryCatch(suppressWarnings(readRDS(rds)), error = function(e) NULL); unlink(rds); if (!identical(fx$pend[[k]], rds)) return(invisible()); fx$pend[[k]] <- NULL; w <- fx$wait[[k]]; fx$wait[[k]] <- NULL
      if (is.null(f)) return(invisible()); fx$facts[[k]] <- NULL; fx$facts <- utils::tail(c(fx$facts, stats::setNames(list(f), k)), 12L); if (!is.null(w)) feas_ev(w, f) }
    facts_go <- function(a) { k <- fx_key(a); rds <- tempfile("facts-", fileext = ".rds"); a$rds <- rds; fx$facts[[k]] <- NULL; fx$wait[[k]] <- NULL; fx$pend[[k]] <- rds; made <- FALSE; on.exit(if (!made) fx$pend[[k]] <- NULL, add = TRUE)
      if (is.null(rv$h)) { BG_ACTIONS$facts(NULL, a, ev); fx_done(k, rds); ev("live_end", act = "facts") } else   # Round 119 (I-388): a background job, so the engine stays free
        bg_watch(bg_start(rv$h$dir, "facts", a, act = "facts", vars = .bg_tok_vars()), study_id(rv$h$dir), on_done = function(r) fx_done(k, rds)); made <- TRUE }
    feas_go <- function(a) { k <- fx_key(a); if (!is.null(fx$facts[[k]])) feas_ev(a, fx$facts[[k]]) else if (!is.null(fx$pend[[k]])) fx$wait[[k]] <- a else ev("feas_none", sid = a$sid) }
    bg_watch <- function(job, study, on_line = NULL, on_done = NULL, quiet = FALSE) {   # quiet: only its end is reported (Round 107)
      first <- !length(bg$jobs); bg$jobs[[job]] <- list(at = 0, study = study, on_line = on_line, on_done = on_done, quiet = quiet)
      if (first) engine_after(bg_tick, BG_POLL_S); bg_studies(); invisible(job)
    }
    bg_studies <- function() tryCatch(studies_ev(), error = function(e) NULL)   # the list shows RUNNING while a job of a study runs
    # Round 119 (I-321): jobs that query OpenGWAS get the session's token in their own environment (never in a file); before, the screen job
    # said PheWAS needs a token although the session had one
    BG_TOKEN_JOBS <- c("screen_run", "facts", "med_prepare", "mv_prepare", "out_prepare", "bidir_prepare", "outlier_lookup")   # Round 119 (I-388): the jobs moved out of the engine
    .bg_tok_vars <- function() { tok <- ogw_token_get(); if (nzchar(tok %||% "")) list(MRGUI_OGW_JWT = tok) else list() }
    # Round 119 (I-388): OpenGWAS checks and downloads for the Data library, which belong to no study, run in the background too: done in the
    # engine they held it for up to 10 minutes, so the screen, a run's progress, the queue's next pair and every other request waited
    bg_free <- function(t, a) { if (isTRUE(getOption("mrgui.bg_inline"))) { BG_ACTIONS[[t]](NULL, a, ev); return(ev("live_end", act = t)) }   # tests: an OpenGWAS stand-in lives in this process only
      jd <- file.path(settings_dir(), "background"); dir.create(jd, recursive = TRUE, showWarnings = FALSE)
      bg_watch(bg_start(jd, t, a, act = t, attach = FALSE, vars = .bg_tok_vars()), "") }
    bg_go <- function(t, a) { req(rv$h); tok <- if (t %in% BG_TOKEN_JOBS) ogw_token_get() else NULL
      bg_watch(bg_start(rv$h$dir, t, a, act = t, vars = c(if (nzchar(tok %||% "")) list(MRGUI_OGW_JWT = tok), if (identical(t, "screen_run")) ldlink_token_vars())), study_id(rv$h$dir)) }   # Round 138 (A-585)
    # Round 135 (A-438): a package reads every saved result, script and table, so it is not built while an analysis of the study writes them,
    # and no analysis starts while it is built; before, a package could hold the tables of one run and the scripts of the next
    SET_JOBS <- c("run_sens", "run_outliers", "run_ties", "run_harm")
    busy_with <- function(dir, ts, wait = 2) { t1 <- Sys.time() + wait   # a task that has just sent its result is marked as ended a moment later
      repeat { j <- vapply(bg_running(dir), function(x) as.character(.bg_status(x)$t %||% ""), ""); j <- unname(j[j %in% ts]); if (!length(j) || Sys.time() > t1) return(j); Sys.sleep(0.1) } }
    pkg_go <- function(a) { req(rv$h); d <- rv$h$dir
      # Round 136 (A-466): a paused run has pairs without a result, so a package would hold half a run
      if (!is.null(rq$pairs) && identical(rq$dir, d) && isTRUE(rq$pause)) return(ev("package_done", ok = FALSE, msg = "The run of this study is paused, so some pairs have no result yet and the package would hold only a part of the run. Nothing was built. Go to the Run step and press Resume to finish the run, or Stop and keep results to end it there; then build the package."))
      if ((!is.null(rq$pairs) && identical(rq$dir, d) && !isTRUE(rq$pause)) || length(busy_with(d, c("run_pair", SET_JOBS)))) return(ev("package_done", ok = FALSE, msg = "An analysis of this study is still running. Nothing was built; build the package when it ends, so that every table, figure and script comes from the same run."))
      if (length(busy_with(d, "bidir_cml"))) return(ev("package_done", ok = FALSE, msg = "MR-cML in both directions is still being calculated for this study. Nothing was built; build the package when it ends, so that the report contains it and it is not calculated twice."))   # Round 146 (A-733)
      if (nzchar(mc <- conv_on())) return(ev("package_done", ok = FALSE, msg = mc))
      bg_go("build_package", a) }
    # Round 135 (A-442): the datasets belong to all studies, so none is converted while an analysis of any study runs; else the pairs of one
    # run would use the dataset on two scales
    lib_in_use <- function() { st <- file.path(studies_root(), studies_list())
      on <- st[vapply(st, function(d) length(busy_with(d, c("run_pair", SET_JOBS, "build_package"), 1)) > 0, NA)]; if (!is.null(rq$pairs)) on <- union(on, rq$dir)
      if (length(on)) sprintf("An analysis of %s is still running or paused. Nothing was changed; do this when it has ended, so that all its pairs use the same values.", paste0("\"", basename(on), "\"", collapse = ", ")) else "" }
    # Round 136 (A-455): the other direction. Before, a run looked only for a conversion of its own study, and a sensitivity analysis and a package for none
    conv_on <- function() { st <- file.path(studies_root(), studies_list())
      if (any(vapply(st, function(d) length(busy_with(d, "scale_convert", 1)) > 0, NA))) "The scale of a dataset is being converted. Nothing was started; start this when the conversion has ended." else "" }
    scale_go <- function(a) { req(rv$h); msg <- lib_in_use(); if (!nzchar(msg)) return(bg_go("scale_convert", a))
      ev("scale_done", id = a$id, undo = isTRUE(a$undo), ok = FALSE, items = library_list(), catalogue = catalogue_all(), msg = msg) }
    # Round 135 (A-435): one sensitivity analysis of a study at a time; a second one is refused with the reason and nothing is changed
    set_go <- function(t, a) { req(rv$h)
      on <- busy_with(rv$h$dir, c(SET_JOBS, "build_package"))
      mc <- if (length(on)) "" else conv_on()
      if (!length(on) && !nzchar(mc)) return(bg_go(t, a))
      msg <- if (nzchar(mc)) mc else paste(if ("build_package" %in% on) "The publication package of this study is being built." else "Another sensitivity analysis of this study is still running.", "Nothing was started; start this one when it ends.")
      if (identical(t, "run_outliers")) ev("outliers_done", ok = FALSE, parent = a$folder, msg = msg) else ev("sens_done", ok = FALSE, msg = msg) }
    ogw_ev <- function() { tryCatch(ogw_token_restore(), error = function(e) NULL); ev("ogw_state", token = ogw_token_state(), catalogue = ogw_catalogue_status(), offline = isTRUE(settings_read()$offline)) }
    close_study <- function() { if (!is.null(rv$h)) { try(DBI::dbDisconnect(rv$h$con), silent = TRUE); tryCatch(open_study_drop(), error = function(e) NULL) }; rv$h <- NULL }
    onSessionEnded(function() { isolate(close_study()); remove_commit_all() })   # Round 115: a confirmed removal is finished when the window closes
    # Round 119 (I-145): on a lab server a folder or file is offered as a download instead of being shown on the server's screen
    lab_dl <- function(p) { u <- lab_offer(p); ev("lab_download", url = u, name = utils::URLdecode(basename(u))) }
    show_path <- function(p, root = studies_root()) if (lab_mode()) lab_dl(p) else open_in_file_manager(p, root)
    studies_ev <- function(t = "studies", ...) ev(t, studies = studies_overview(), root = studies_root(), projects = projects_list(), hidden = hidden_counts(), ...)
    lists_ev <- function(t, ...) ev(t, studies = studies_overview(), root = studies_root(), projects = projects_list(), hidden = hidden_counts(), items = library_list(), templates = template_list(), catalogue = catalogue_all(), ...)
    #' Move studies into a project ("" is the studies folder). A study open on screen is closed first, so its files are free on Windows.
    mv_ev <- function(ids, project, undo = FALSE) {
      if (!is.null(rv$h) && study_id(rv$h$dir) %in% ids) close_study()
      moved <- list(); err <- character()
      for (id in ids) { r <- tryCatch(study_move(id, project), error = function(e) e); if (inherits(r, "error")) err <- c(err, sprintf("\"%s\": %s", basename(id), conditionMessage(r))) else if (!identical(r, id)) moved[[length(moved) + 1L]] <- list(from = id, to = r) }
      studies_ev(info = list(project = project, moved = moved, errors = as.list(err), undo = undo))
    }
    fail <- function(e) ev("error", msg = msg_clean(conditionMessage(e)))
    # Round 134 (A-374): a background task that could not even be created names itself and its pairs, so the card that waits for it stops waiting
    act_fail <- function(t, a, msg) { msg <- msg_clean(msg); again <- identical(t, "job_retry"); jt <- if (again) .bg_status(as.character(a$job %||% ""))$t else t
      if (length(jt) == 1L && jt %in% names(BG_ACTIONS)) ev("error", msg = msg, job_t = jt, sid = if (again) .bg_job_sid(as.character(a$job)) else a$sid %||% NA) else ev("error", msg = msg) }

    study_msg <- function(t, h, to = "auto") {
      root <- studies_root(); name <- study_id(h$dir)
      plan <- ui_state_get(h$con, "plan") %||% list()
      pl <- ui_state_get(h$con, "pairs") %||% list()
      payloads <- list()
      pairs <- lapply(pl, function(p) {
        if (!is.null(p$folder) && dir.exists(file.path(h$dir, "03_pairs", p$folder)) && !is.null(pair_results(h$dir, p$folder))) payloads[[p$folder]] <<- pair_payload_json(h$dir, p$folder)
        p
      })
      pairs <- Filter(function(p) !is.null(p$folder), pairs)
      sens <- tryCatch(sens_marked(h), error = function(e) ui_state_get(h$con, "sens") %||% list())   # Round 134 (A-116)
      for (sn in sens) if (!is.null(sn$folder) && dir.exists(file.path(h$dir, "03_pairs", sn$folder)) && !is.null(pair_results(h$dir, sn$folder))) payloads[[sn$folder]] <- pair_payload_json(h$dir, sn$folder)
      # Round 107: a pair run left going when MR Studio was closed is watched quietly, and the screen says what is still finishing
      orph <- tryCatch(bg_orphan_runs(h$dir, names(bg$jobs)), error = function(e) list())
      for (o in orph) bg_watch(o$job, name, quiet = TRUE, on_done = function(r) ev("bg_finished", study = name))
      intr <- tryCatch(bg_interrupted_runs(h$dir), error = function(e) list())   # Round 119 (I-345): after bg_orphan_runs, which marks the dead ones
      orph <- lapply(orph, function(o) o[c("started", "pair")])
      ev(t, name = name, dir = h$dir, root = root, plan = plan, orphan = orph, interrupted = intr, pairs = pairs, prev = ui_state_get(h$con, "prev") %||% list(), export_opts = ui_state_get(h$con, "export_opts") %||% list(), check = check_opts_for(h, list()), check_auto = tryCatch(mv_ex_clump(study_mv_ex(h)), error = function(e) NULL), notes = tryCatch(annot_screen(h), error = function(e) NULL), pop_closest = tryCatch(ui_state_get(h$con, "pop_closest"), error = function(e) NULL), genes = tryCatch(genes_cached(h$dir), error = function(e) list()), screen = tryCatch(ui_state_screen_light(h$con), error = function(e) list()), design = ui_state_get(h$con, "design") %||% list(), sel_open = tryCatch(ui_state_get(h$con, "sel_open"), error = function(e) NULL), left_out = c(.left_pairs(h, "draft_left"), .left_pairs(h)), rev_p = tryCatch(bidir_rev_p(if (length(pairs)) pairs else ui_state_get(h$con, "design") %||% list()), error = function(e) ""), det_off = ui_state_get(h$con, "det_off"), sens = sens, mvcov = ui_state_get(h$con, "mv_cov") %||% list(), outliers = tryCatch(outliers_marked(h), error = function(e) ui_state_get(h$con, "outliers")) %||% list(), payloads = payloads, overlap = overlap_get(h), draft_step = tryCatch(ui_state_get(h$con, "draft_step"), error = function(e) NULL), to = to, jobs = length(bg_running(h$dir)), queue = !is.null(rq$pairs) && identical(rq$dir, h$dir), studies = studies_overview(root))
    }

    # Round 55: individual-level file for the MVMR covariances. Only its header is read here; the covariances are computed on request.
    observeEvent(input$mvcovfile, {
      f <- input$mvcovfile
      tryCatch({
        hd <- data.table::fread(f$datapath, nrows = 50L, data.table = FALSE, showProgress = FALSE)
        if (!any(vapply(hd, is.numeric, TRUE))) stop("No column of numbers was found in this file. Choose a table with one row per person and one column of numbers for each exposure.", call. = FALSE)
        rv$mvcov <- list(path = f$datapath, name = f$name)
        ev("mvcov_head", name = f$name, columns = as.list(names(hd)[vapply(hd, is.numeric, TRUE)]))
      }, error = function(e) { rv$mvcov <- NULL; ev("mvcov_error", msg = conditionMessage(e)) })
    })

    observeEvent(input$verifyfile, {   # Round 119 (I-145): a reproducibility capsule uploaded to a lab server, kept in the user's settings folder
      f <- input$verifyfile
      r <- tryCatch({
        if (!grepl("[.]zip$", f$name, ignore.case = TRUE)) stop("Upload a reproducibility_capsule.zip file.")
        d <- file.path(settings_dir(), "verify_uploads"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
        nm <- gsub("[^A-Za-z0-9._-]", "_", basename(f$name)); to <- file.path(d, nm)
        if (!file.copy(f$datapath, to, overwrite = TRUE)) stop("The file could not be saved.")
        normalizePath(to, winslash = "/")
      }, error = function(e) e)
      if (inherits(r, "error")) ev("folder_picked", ok = FALSE, purpose = "verify", msg = conditionMessage(r)) else ev("folder_picked", ok = TRUE, purpose = "verify", path = r)
    })
    observeEvent(input$impfile, {
      f <- input$impfile
      tryCatch({
        if (grepl("\\.vcf(\\.b?gz)?$", f$name, ignore.case = TRUE)) {   # Round 75: a GWAS-VCF is read by its own reader, no column mapping
          pk <- vcf_peek(f$datapath); rv$vcf <- list(path = f$datapath, name = f$name)
          ev("vcf_head", name = f$name, size = file.size(f$datapath), meta = pk$meta, format = as.list(pk$format), samples = as.list(pk$samples), kind = pk$kind, ncase = pk$ncase, ncontrol = pk$ncontrol, variants = pk$variants, build = pk$build)
          return()
        }
        hd <- import_read_head(f$datapath, f$name)
        rv$imp <- list(path = hd$path, orig = f$datapath, name = f$name, sep = hd$sep, columns = hd$columns, fingerprint = hd$fingerprint, notes = unlist(hd$notes))   # Round 77: hd$path may be a cleaned copy (Excel and similar)
        tm <- template_match(hd$fingerprint); sg <- import_suggest(hd$columns, hd$rows)
        ev("import_head", name = hd$name, size = hd$size, sep = hd$sep, columns = as.list(hd$columns), rows = unname(hd$rows),
           suggest = sg, hints = import_hints(hd$columns, hd$rows, sg), template = tm, notes = hd$notes, sheets = hd$sheets, sheet = hd$sheet)
      }, error = function(e) { rv$imp <- NULL; ev("import_error", msg = conditionMessage(e)) })
    })

    observeEvent(input$act, {
      a <- input$act; t <- a$t
      old_act <- options(mrstudio.act = t); on.exit({ options(old_act); if (!identical(t, "run_all") && !(t %in% names(BG_ACTIONS))) ev("live_end", act = t) }, add = TRUE)   # Round 80: the screen closes this action's box
      tryCatch(check_opts_use(check_opts_for(rv$h, a)), error = function(e) check_opts_use(NULL))   # Round 121 (I-428, I-430): the open study's instrument settings, or those of the saved pair the action names
      tryCatch(io_watch((function() switch(t,
        init = {
          s <- settings_read(); root <- studies_root()
          ev("init", version = mrs_version_text(), lab = if (lab_mode()) list(user = lab_user()) else NULL, settings = s, library = library_list(), templates = template_list(), studies = studies_overview(root), projects = projects_list(root), hidden = hidden_counts(root), problems = as.list(start_problems(root)), catalogue = catalogue_all(), schemas = param_schemas(), root = root, diag = run_diagnostics(root, fast = TRUE), ld = ld_panel_status(), fgjobs = fullgwas_jobs(), speed = tryCatch(speed_read(), error = function(e) NULL))
          ogw_ev()
        },
        study_folder = show_path(study_dir_of(a$name)),
        library = { ev("library", problems = as.list(start_problems()), items = library_list(), templates = template_list(), catalogue = catalogue_all()); ogw_ev() },
        library_folder = { d <- library_dir(); dir.create(d, recursive = TRUE, showWarnings = FALSE); show_path(d) },
        import_sheet = {   # Round 77: another sheet of the same Excel workbook
          req(rv$imp); hd <- import_read_head(rv$imp$orig, rv$imp$name, sheet = a$sheet)
          rv$imp <- modifyList(rv$imp, list(path = hd$path, sep = hd$sep, columns = hd$columns, fingerprint = hd$fingerprint, notes = unlist(hd$notes)))
          sg <- import_suggest(hd$columns, hd$rows)
          ev("import_head", name = hd$name, size = hd$size, sep = hd$sep, columns = as.list(hd$columns), rows = unname(hd$rows), suggest = sg, hints = import_hints(hd$columns, hd$rows, sg),
             template = template_match(hd$fingerprint), notes = hd$notes, sheets = hd$sheets, sheet = hd$sheet)
        },
        import_check = {
          req(rv$imp); v <- import_validate(rv$imp$path, rv$imp$sep, rv$imp$columns, a$mapping, a$facts)
          ev("import_report", ok = v$ok, errors = as.list(v$errors), warnings = as.list(v$warnings), changes = as.list(c(rv$imp$notes, unlist(v$changes))), stats = v$stats)
        },
        import_save = {
          req(rv$imp)
          rec <- import_save(rv$imp$path, rv$imp$name, rv$imp$sep, rv$imp$columns, a$mapping, a$facts, orig_path = rv$imp$orig %||% rv$imp$path, prep_notes = rv$imp$notes %||% character())
          tn <- if (nzchar(a$template %||% "")) template_save(a$template, rv$imp$fingerprint, a$mapping, a$facts) else ""
          hidden_drop("library", rec$trait)   # Round 115: a dataset saved again under the name of a removed one is listed again
          ev("import_saved", rec = rec, template = tn, items = library_list(), templates = template_list(), catalogue = catalogue_all())
        },
        template_delete = { template_delete(a$name); ev("library", problems = as.list(start_problems()), items = library_list(), templates = template_list(), catalogue = catalogue_all()) },
        studies = studies_ev(),
        # Round 115: removing studies and Data library datasets (10 seconds to undo), projects, and moving studies between them
        remove_preview = ev("remove_preview", kind = a$kind, items = remove_preview(a$kind, unlist(a$names))),
        remove_items = {
          nm <- as.character(unlist(a$names)); kind <- a$kind
          if (identical(kind, "studies") && !is.null(rv$h) && study_id(rv$h$dir) %in% nm) close_study()
          tok <- remove_start(kind, nm, isTRUE(a$delete))
          later::later(function() { r <- remove_commit(tok); if (!is.null(r)) tryCatch(lists_ev("removed_done", info = r), error = function(e) NULL) }, RM_UNDO_S + 0.5)
          lists_ev("removed", info = list(token = tok, kind = kind, names = as.list(nm), delete = isTRUE(a$delete), seconds = RM_UNDO_S))
        },
        remove_undo = { ok <- remove_undo(a$token); lists_ev("remove_undone", info = list(token = a$token, ok = ok)) },   # undone before the lists are read
        hidden_list = ev("hidden_list", studies = studies_overview(hidden = TRUE), library = library_list(hidden = TRUE)),
        unhide_items = { hidden_drop(a$kind, unlist(a$names)); lists_ev("unhidden", info = list(kind = a$kind, names = a$names)); ev("hidden_list", studies = studies_overview(hidden = TRUE), library = library_list(hidden = TRUE)) },
        project_new = { nm <- project_create(a$name); studies_ev(info = list(project = nm, moved = list())) ; if (length(a$move)) mv_ev(unlist(a$move), nm) },
        project_rename = { if (!is.null(rv$h) && startsWith(study_id(rv$h$dir), paste0(a$old, "/"))) close_study(); nm <- project_rename(a$old, a$name); studies_ev(info = list(renamed = a$old, project = nm, closed = TRUE)) },
        project_delete = { project_delete(a$name); studies_ev(info = list(deleted = a$name)) },
        study_move = mv_ev(unlist(a$ids), a$project %||% "", undo = isTRUE(a$undo)),
        set = {
          if (lab_mode() && a$key %in% c("studies_root", "notify")) stop("On the lab server this is set by the administrator.")
          s <- settings_set(a$key, a$value)
          if (a$key == "studies_root") ev("set_ok", settings = s, root = studies_root(), problems = as.list(start_problems()))
        },
        speed_save = tryCatch(speed_write(a$r, a$seen), error = function(e) NULL),
        eaf_fill_panel = { if (nzchar(mu <- lib_in_use())) stop(mu); r <- library_fill_eaf_all(a$trait);   # Round 135 (A-442)
          ev("eaf_filled", trait = a$trait, filled = r$filled, rows = r$rows, pop = r$pop, note = r$note, items = library_list(), catalogue = catalogue_all()) },   # Round 116 (I-26)
        settings_info = {
          root <- studies_root(); b <- if (dir.exists(root)) folder_size_bytes(root) else 0
          ev("settings_info", info = list(size = fmt_bytes(b))); ogw_ev()
        },
        diagnostics = ev("diagnostics", items = run_diagnostics(net = !isTRUE(settings_read()$offline), deep = TRUE)),
        study_create = {
          nm <- clean_study_name(a$name)
          if (!nzchar(nm)) { ev("name_error", msg = "Give the study a name."); return() }
          pj <- as.character(a$project %||% ""); if (!(pj %in% projects_list())) pj <- ""   # Round 115: a new study can start inside a project
          if (file.exists(file.path(studies_root(), pj, nm))) { ev("name_error", msg = paste0(if (dir.exists(file.path(studies_root(), pj, nm, ".engine"))) "A study named \"" else "A folder or file named \"", nm, "\" already exists", if (nzchar(pj)) paste0(" in the project \"", pj, "\"") else "", if (dir.exists(file.path(studies_root(), pj, nm, ".engine"))) ". Choose another name, or open it from Studies." else ", and it is not a study. Choose another name.")); return() }
          close_study(); h <- studio_new(nm, project = pj); rv$h <- h
          study_plan_save(h, list(kind = a$kind, aim = a$aim %||% "", prereg = isTRUE(a$prereg), question_kind = a$kind))
          tryCatch(open_study_mark(h$dir), error = function(e) NULL); study_msg("study_created", h)
        },
        sample_create = {   # Round 119 (I-141): the built-in sample study, its data copied into the Data library
          close_study(); h <- tryCatch(sample_study_create(), error = function(e) e)
          if (inherits(h, "error")) { ev("error", msg = conditionMessage(h)); return() }
          rv$h <- h; ev("library", problems = as.list(start_problems()), items = library_list(), templates = template_list(), catalogue = catalogue_all())   # the two sample datasets, before the study that uses them
          tryCatch(open_study_mark(h$dir), error = function(e) NULL); study_msg("study_created", h)
        },
        sample_check = { req(rv$h); ev("sample_check", r = tryCatch(sample_check(rv$h), error = function(e) list(state = "not_run", msg = conditionMessage(e)))) },
        annot_save = { req(rv$h); r <- tryCatch(annot_set(rv$h, a$what, a$key %||% "", a$value), error = function(e) e)   # Round 119 (I-136, I-148, I-150, I-153): notes for the report
          # Round 119 (I-263): a pair's notes come back with the message of each field that failed (nothing saved) or the warnings of the save
          ev("annot", notes = annot_screen(rv$h), err = if (inherits(r, "error")) conditionMessage(r) else NULL, fields = if (inherits(r, "annot_fields")) r$fields else NULL,
             warn = if (!inherits(r, "error")) as.list(attr(r, "warn") %||% character()) else NULL, what = a$what, key = a$key %||% "") },
        annot_refresh = { req(rv$h); ev("annot", notes = annot_screen(rv$h), what = "refresh") },
        protocol_write = { req(rv$h); r <- tryCatch(protocol_write(rv$h, a$pairs), error = function(e) e)   # Round 119 (I-148)
          ev("annot", notes = annot_screen(rv$h), err = if (inherits(r, "error")) conditionMessage(r) else NULL, what = "protocol") },
        overlap_save = {
          req(rv$h)
          for (it in a$items) overlap_set(rv$h, it$ex, it$out, it$answer, it$pct, it$note %||% "")
          ev("overlap", overlap = overlap_get(rv$h))
        },
        mv_overlap_save = {   # Round 116 (I-1, I-2): answers per pair of exposures of a multivariable model
          req(rv$h); err <- ""; for (it in a$items) { r <- tryCatch(mv_overlap_set(rv$h, it$a, it$b, it$answer, it$r, it$r_note, it$note), error = function(e) e); if (inherits(r, "error")) err <- conditionMessage(r) }
          ev("mv_overlap", ov = mv_overlap_get(rv$h), full = mv_overlap_full(a$pairs), prior = mv_overlap_priors(rv$h, a$pairs), conflicts = as.list(overlap_conflicts(rv$h)), msg = err, saved = TRUE)
        },
        mv_overlap_status = { req(rv$h); ev("mv_overlap", ov = mv_overlap_get(rv$h), full = mv_overlap_full(a$pairs), prior = mv_overlap_priors(rv$h, a$pairs), conflicts = as.list(overlap_conflicts(rv$h))) },
        mv_corr = bg_go("mv_corr", a),
        validate = bg_go("validate", a),   # Round 116 (I-23)
        scale_convert = scale_go(a),   # Round 119 (I-291, option 3)
        scale_counts = { r <- tryCatch(library_scale_counts_set(sub("^lib:", "", as.character(a$id %||% "")), a$ncase, a$ncontrol, a$source), error = function(e) e)   # Round 119 (I-294)
          ev("scale_counts_done", id = a$id, ok = !inherits(r, "error"), msg = if (inherits(r, "error")) conditionMessage(r) else "") },
        check_opts_save = { req(rv$h); r <- tryCatch(check_opts_set(rv$h, a$opts %||% list()), error = function(e) e)   # Round 121 (I-428, I-430)
          ev("check_opts", ok = !inherits(r, "error"), opts = if (inherits(r, "error")) check_opts_get(rv$h) else r, msg = if (inherits(r, "error")) conditionMessage(r) else "") },
        plan_update = { req(rv$h); study_plan_save(rv$h, utils::modifyList(as.list(ui_state_get(rv$h$con, "plan") %||% list()), list(kind = a$kind, aim = a$aim %||% "", prereg = isTRUE(a$prereg)))) },
        journal_presets = ev("journal_presets", data = tryCatch(journal_presets(), error = function(e) list())),   # Round 119 (I-154)
        journal_presets_save = { er <- tryCatch({ journal_presets_save(a$presets %||% list()); NULL }, error = function(e) conditionMessage(e)); ev("journal_presets", data = tryCatch(journal_presets(), error = function(e) list()), error = er) },
        newer_list = ev("newer_list", data = tryCatch(ogw_newer_read(), error = function(e) list(checked = "", rows = list()))),   # Round 119 (I-156)
        newer_dismiss = { tryCatch(ogw_newer_dismiss(a$key), error = function(e) NULL); ev("newer_list", data = tryCatch(ogw_newer_read(), error = function(e) list(checked = "", rows = list()))) },
        newer_study = { r <- tryCatch(newer_study(as.character(a$study %||% ""), as.character(a$old_lib %||% ""), as.character(a$new_lib %||% "")), error = function(e) e)
          ev("newer_created", ok = !inherits(r, "error"), name = if (!inherits(r, "error")) r$name else "", msg = if (inherits(r, "error")) conditionMessage(r) else ""); if (!inherits(r, "error")) studies_ev() },
        screen_get = { req(rv$h); ev("screen_full", folder = a$key, dir = rv$h$dir, data = tryCatch(ui_state_screen_one(rv$h$con, a$key), error = function(e) NULL)); con <- rv$h$con; k <- a$key; later::later(function() tryCatch(screen_state_light(con, k), error = function(e) NULL), 0.5) },   # Round 119 (full speed check): the saved hits of one screen, when its card is shown; the same screen is then read once more in the background (I-166) so that saving a choice finds its columns in memory
        study_open = {
          close_study()
          h <- tryCatch(studio_open(a$name, move_screens = "auto"), error = function(e) { ev("study_open_failed", name = a$name, msg = conditionMessage(e)); NULL })
          if (is.null(h)) return(invisible())
          rv$h <- h
          study_msg("study_opened", h, to = a$to %||% "auto")
          if (!lab_mode()) tryCatch({ if (open_study_elsewhere(h$dir)) ev("other_window", name = a$name); open_study_mark(h$dir) }, error = function(e) NULL)   # Round 136 (A-510)
          # Round 119 (I-166): a large move of saved screens to their own tables runs in the background; the study stays usable meanwhile
          if (isTRUE(h$screen_move)) tryCatch(bg_go("screen_store_move", list()), error = function(e) NULL)
        },
        facts = facts_go(a),
        mediation = bg_go("mediation", a),
        bidir_cml = if (length(busy_with(rv$h$dir, "bidir_cml", 0))) ev("bidir_cml", rows = list(), busy = TRUE, msg = "still being calculated. The result appears here when it ends; you can work elsewhere meanwhile.") else bg_go("bidir_cml", a),   # Round 146 (A-733): never twice at once
        ldsc_status = ev("ldsc_ref", status = ldsc_status()),   # Round 64: LD scores and LD score regression
        ldsc_fetch = { r <- tryCatch(ldsc_fetch_start(), error = function(e) e);   # Round 82: in the background
          if (inherits(r, "error")) ev("error", msg = conditionMessage(r)); ev("ldsc_ref", status = ldsc_status()) },
        ldsc_compute = { pop <- a$pop %||% tryCatch({ p <- Find(function(q) identical(q$folder, a$folder), ui_state_get(rv$h$con, "pairs") %||% list()); x <- ld_pop_for(library_recipe(sub("^lib:", "", p$ex))$facts$ancestry); if (is.na(x)) "EUR" else x }, error = function(e) "EUR")
          r <- tryCatch(ldsc_compute_start(pop), error = function(e) e); if (inherits(r, "error")) ev("error", msg = conditionMessage(r)); ev("ldsc_ref", status = ldsc_status()) },
        ldsc_get = , ldsc = { if (identical(t, "ldsc")) return(bg_go("ldsc", a))
          req(rv$h); p <- Find(function(q) identical(q$folder, a$folder), ui_state_get(rv$h$con, "pairs") %||% list()); if (is.null(p)) return()
          res <- if (identical(t, "ldsc_get")) ldsc_pair_read(rv$h, p) else {
            if (!.pkg_here("GenomicSEM")) { ev("ldsc", folder = a$folder, rows = list(), msg = "GenomicSEM is not installed in this runtime."); return() }
            prev <- vapply(1:2, function(i) suppressWarnings(as.numeric(a$prev[[i]] %||% NA)), 0)
            tryCatch(ldsc_pair_run(rv$h, p, a$source, prev, accept = a$accept), error = function(e) e) }
          if (inherits(res, "error")) { ev("ldsc", folder = a$folder, rows = list(), msg = conditionMessage(res), anc = .pair_ldref(p, "ldsc"), ldref = ldref_read(rv$h, p, "ldsc")); return() }
          ev("ldsc", folder = a$folder, rows = if (is.null(res)) list() else lapply(seq_len(nrow(res)), function(i) as.list(res[i, , drop = FALSE])), text = if (is.null(res)) "" else ldsc_text(res), prep = if (is.null(res)) "" else paste(prep_note(rv$h$dir, a$folder, "ldsc"), collapse = " "), anc = .pair_ldref(p, "ldsc"), ldref = ldref_read(rv$h, p, "ldsc"))
        },
        mrapss_get = , mrapss_start = {   # Round 69: MR-APSS, run in a separate process (minutes)
          req(rv$h); p <- Find(function(q) identical(q$folder, a$folder), ui_state_get(rv$h$con, "pairs") %||% list()); if (is.null(p)) return()
          r <- if (identical(t, "mrapss_start")) tryCatch({ if (!.pkg_here("MRAPSS")) stop("MRAPSS is not installed in this runtime.", call. = FALSE); if (!.pkg_here("mvtnorm")) stop("MR-APSS needs the package mvtnorm, which is not installed in this runtime. Install the latest MR Studio.", call. = FALSE); mrapss_pair_start(rv$h, p, accept = a$accept) }, error = function(e) e) else NULL
          res <- mrapss_pair_read(rv$h, p)
          ev("mrapss", folder = a$folder, job = mrapss_job_read(rv$h, p), anc = .pair_ldref(p, "mrapss"), ldref = ldref_read(rv$h, p, "mrapss"), ldsc_official = ldsc_ref_status()$official, panel = !is.na(plink_bin()) && file.exists(file.path(ld_panel_dir(), "EUR.bed")),
             msg = if (inherits(r, "error")) conditionMessage(r) else "", rows = if (is.null(res)) list() else lapply(seq_len(nrow(res)), function(i) as.list(res[i, , drop = FALSE])), text = if (is.null(res)) "" else mrapss_text(res), prep = if (is.null(res)) "" else paste(prep_note(rv$h$dir, a$folder, "mrapss"), collapse = " "))
        },
        cause_get = , cause_start = {   # Round 70: CAUSE, run in a separate process (minutes)
          req(rv$h); p <- Find(function(q) identical(q$folder, a$folder), ui_state_get(rv$h$con, "pairs") %||% list()); if (is.null(p)) return()
          r <- if (identical(t, "cause_start")) tryCatch({ if (!.pkg_here("cause")) stop("cause is not installed in this runtime.", call. = FALSE); cause_pair_start(rv$h, p, accept = a$accept) }, error = function(e) e) else NULL
          res <- cause_pair_read(rv$h, p)
          ev("cause", folder = a$folder, job = cause_job_read(rv$h, p), anc = .pair_ldref(p, "cause"), ldref = ldref_read(rv$h, p, "cause"), panel = !is.na(plink_bin()) && file.exists(file.path(ld_panel_dir(), "EUR.bed")),
             msg = if (inherits(r, "error")) conditionMessage(r) else "", rows = if (is.null(res)) list() else lapply(seq_len(nrow(res)), function(i) as.list(res[i, , drop = FALSE])), text = if (is.null(res)) "" else cause_text(res), prep = if (is.null(res)) "" else paste(prep_note(rv$h$dir, a$folder, "cause"), collapse = " "), ties = if (is.null(res)) "" else paste(cause_ties_text(res), collapse = " "))   # Round 87
        },
        mrlap_get = , mrlap_start = {   # Round 68: MRlap, run in a separate process (minutes)
          req(rv$h); p <- Find(function(q) identical(q$folder, a$folder), ui_state_get(rv$h$con, "pairs") %||% list()); if (is.null(p)) return()
          r <- if (identical(t, "mrlap_start")) tryCatch({ if (!.pkg_here("MRlap")) stop("MRlap is not installed in this runtime.", call. = FALSE); mrlap_pair_start(rv$h, p, accept = a$accept) }, error = function(e) e) else NULL
          res <- mrlap_pair_read(rv$h, p)
          ev("mrlap", folder = a$folder, job = mrlap_job_read(rv$h, p), anc = .pair_ldref(p, "mrlap"), ldref = ldref_read(rv$h, p, "mrlap"), ldsc_official = ldsc_ref_status()$official, msg = if (inherits(r, "error")) conditionMessage(r) else "",
             rows = if (is.null(res)) list() else lapply(seq_len(nrow(res)), function(i) as.list(res[i, , drop = FALSE])), text = if (is.null(res)) "" else mrlap_text(res), prep = if (is.null(res)) "" else paste(prep_note(rv$h$dir, a$folder, "mrlap"), collapse = " "))
        },
        lhcmr_get = , lhcmr_fetch = , lhcmr_start = {   # Round 65: LHC-MR, run in a separate process (one to two hours)
          req(rv$h); p <- Find(function(q) identical(q$folder, a$folder), ui_state_get(rv$h$con, "pairs") %||% list()); if (is.null(p)) return()
          r <- tryCatch(switch(t, lhcmr_fetch = lhcmr_fetch_start(), lhcmr_start = { if (!.pkg_here("lhcMR")) stop("lhcMR is not installed in this runtime.", call. = FALSE); w <- suppressWarnings(as.integer(a$workers %||% NA)); lhcmr_pair_start(rv$h, p, cores = if (is.na(w)) NULL else w) }, NULL), error = function(e) e)
          res <- lhcmr_pair_read(rv$h, p)
          op <- tryCatch(lhcmr_pair_options(p), error = function(e) NULL); mi <- if (is.null(op)) mem_info() else attr(op, "memory")   # Round 66: only safe settings
          ev("lhcmr", folder = a$folder, status = lhcmr_status(rv$h, p), anc = .pair_ldref(p, "lhcmr"), memory = mi, options = if (is.null(op) || !nrow(op)) list() else lapply(seq_len(nrow(op)), function(i) as.list(op[i, c("workers", "label", "memory_gb", "hours")])), msg = if (inherits(r, "error")) conditionMessage(r) else "",
             rows = if (is.null(res)) list() else lapply(seq_len(nrow(res)), function(i) as.list(res[i, , drop = FALSE])), text = if (is.null(res)) "" else lhcmr_text(res), prep = if (is.null(res)) "" else paste(prep_note(rv$h$dir, a$folder, "lhcmr"), collapse = " "))
        },
        mvcov_compute = {   # Round 55: covariances from the chosen individual-level file, for these exposures in model order
          req(rv$h); if (is.null(rv$mvcov)) stop("Choose the individual-level file first.", call. = FALSE)
          cov <- mv_cov_from_file(rv$mvcov$path, unlist(a$cols))
          st <- mv_cov_save(rv$h, a$ex, cov, rv$mvcov$name); rv$mvcov <- NULL
          ev("mvcov_saved", mvcov = st)
        },
        mvcov_clear = { req(rv$h); ev("mvcov_saved", mvcov = mv_cov_clear(rv$h, a$ex)) },
        sel_save = {   # Round 134 (A-334): a selection that has no pairs yet
          if (!is.null(rv$h) && identical(as.character(a$name %||% ""), study_id(rv$h$dir))) ui_state_set(rv$h$con, "sel_open", a$sel %||% list())
        },
        draft_save = {   # Round 125 (I-515): the design of a study that has not run yet, kept as the analyst builds it
          # Before this round the chosen datasets and methods were written only when a run started (run_all below), so a study set
          # up over half an hour and left at Methods came back empty after MR Studio was closed. The same "design" slot is written
          # here as each step is left, with the step reached, so the study reopens where it was with its choices in place.
          if (!is.null(rv$h) && length(a$design) && identical(as.character(a$name %||% study_id(rv$h$dir)), study_id(rv$h$dir))) {
            tryCatch(ui_state_set(rv$h$con, "design", a$design), error = function(e) NULL)
            tryCatch(ui_state_set(rv$h$con, "draft_step", as.integer(a$step %||% 0L)), error = function(e) NULL)
            tryCatch(ui_state_set(rv$h$con, "prev", a$prev %||% list()), error = function(e) NULL)   # Round 134 (A-245): also when the last one was deleted
            if (length(a$left_out) || isTRUE(a$left_none)) tryCatch(ui_state_set(rv$h$con, "draft_left", a$left_out %||% list()), error = function(e) NULL)   # Round 134 (A-377, A-383): apart from left_out, which belongs to the results
            if (!is.null(a$det_off) || isTRUE(a$det_none)) tryCatch(ui_state_set(rv$h$con, "det_off", as.list(as.character(unlist(a$det_off)))), error = function(e) NULL)
          }
        },
        export_save = {   # Round 125: the export choices of this study, written as they change
          if (!is.null(rv$h)) tryCatch(ui_state_set(rv$h$con, "export_opts", list(size = a$size, pub = a$pub, journal = a$journal, items = a$items)), error = function(e) NULL)
        },
        run_pair = { if (nzchar(mc <- conv_on())) stop(mc); bg_go("run_pair", a) },   # Round 83: in the background
        run_all = {   # Round 75f: the engine runs the queue of pairs itself (see run_queue_step)
          req(rv$h); if (!is.null(rq$pairs)) stop(sprintf("A run is already going on in \"%s\". Wait until it ends, or stop it there, before starting another.", rq$name))
          if (length(busy_with(rv$h$dir, "build_package"))) stop("The publication package of this study is being built from the saved results. Start the run when the package is ready.")   # Round 135 (A-438)
          if (nzchar(mc <- conv_on())) stop(mc)   # Round 135 (A-442), Round 136 (A-455)
          orph <- tryCatch(bg_orphan_runs(rv$h$dir), error = function(e) list())   # Round 107: not while a pair from before MR Studio was closed still runs
          if (length(orph)) stop(sprintf("A run is already going on in \"%s\": the pair %s, started at %s before MR Studio was closed, is still finishing in the background. Wait until it ends (a message appears), then run again: pairs already saved are reused.", basename(rv$h$dir), orph[[1]]$pair, orph[[1]]$started))
          if (is.null(protocol_get(rv$h)) && !any(vapply(ui_state_get(rv$h$con, "pairs") %||% list(), function(p) !is.null(p$folder), TRUE))) { pr0 <- tryCatch(protocol_write(rv$h, a$pairs), error = function(e) NULL)   # Round 119 (I-148): the plan before the first result
            if (!is.null(pr0)) ev("annot", notes = annot_screen(rv$h), what = "protocol_auto") }
          rq$dir <- rv$h$dir; rq$name <- study_id(rv$h$dir); rq$pairs <- a$pairs; rq$check <- check_opts_for(rv$h, a); rq$k <- 1L; rq$pause <- FALSE; rq$stop <- FALSE; rq$ok <- 0L; rq$total <- as.integer(a$total %||% length(a$pairs)); rq$study <- a$study %||% ""
          if (identical(length(a$pairs), rq$total)) tryCatch(prune_pairs(rv$h$con, a$pairs), error = function(e) NULL)   # Round 101: a full run drops pairs no longer in the design
          tryCatch(ui_state_set(rv$h$con, "sel_open", a$sel_open %||% list()), error = function(e) NULL)   # Round 134 (A-334, A-352): empty when the selection is in the design; kept when the earlier pairs run again
          if (length(a$design)) tryCatch(ui_state_set(rv$h$con, "design", a$design), error = function(e) NULL)   # Round 108: the pairs of this run, kept so a study reopened before they all finished still shows them
          if (identical(length(a$pairs), rq$total)) tryCatch({ ui_state_set(rv$h$con, "left_out", a$left_out %||% list()); ui_state_set(rv$h$con, "draft_left", list()) }, error = function(e) NULL)   # Round 117 (I-61): planned pairs left out, for the package
          rq$done_before <- rq$total - length(a$pairs); later::later(run_queue_step, 0.05) },
        run_pause = { rq$pause <- isTRUE(a$on); if (!rq$pause && !is.null(rq$pairs)) later::later(run_queue_step, 0.05) },
        run_stop = { rq$stop <- TRUE; if (isTRUE(rq$pause) || is.null(rq$pairs)) { rq$pause <- FALSE; later::later(run_queue_step, 0.05) } },
        instruments = ev("instruments", folder = a$folder, rows = { it <- instrument_table(a$ex, a$out, .ui_pthr(a$pthr), pair_inp(a), min_f = tryCatch(pair_settings(rv$h$dir, a$folder)$min_f, error = function(e) 0)); unname(lapply(seq_len(nrow(it)), function(i) as.list(it[i, , drop = FALSE]))) }),
        full_status = { r <- tryCatch(full_gwas_status(a$ex, a$out), error = function(e) list(ok = FALSE, why = "instruments")); ev("full_status", folder = a$folder, ok = isTRUE(r$ok), why = r$why, need = r$need %||% list(), linked = r$linked %||% list()) },   # Round 72e; Round 94: with the downloads it needs
        mv_review = {   # Round 72e: per-variant contributions to the MVMR-IVW heterogeneity, and MVMR-Lasso's flags
          req(rv$h); r <- tryCatch(mv_review(rv$h, a$folder), error = function(e) e)
          if (inherits(r, "error")) ev("mv_review", folder = a$folder, error = conditionMessage(r))
          else ev("mv_review", folder = a$folder, q_total = r$q_total, df = r$df, n = r$n, lasso = as.list(r$lasso), rows = lapply(seq_len(nrow(r$rows)), function(i) as.list(r$rows[i, ])))   # Round 75c: every variant, to tick any of them
 },
        run_sens = set_go("run_sens", a),
        run_outliers = set_go("run_outliers", a),
        outlier_lookup = bg_go("outlier_lookup", a),   # Round 119 (I-388): OpenGWAS PheWAS in the background
        outlier_choose = {   # FR-102: the analyst adopts another eligible set, or keeps all instruments; the choice is recorded beside the rule's
          req(rv$h)
          ol <- ui_state_get(rv$h$con, "outliers") %||% list(); j <- which(vapply(ol, function(x) identical(x$parent, a$folder), TRUE))
          if (!length(j)) return(invisible())
          ol[[j[1]]]$chosen <- a$set; ol[[j[1]]]$review <- "reviewed"; ui_state_set(rv$h$con, "outliers", ol)
          tryCatch(outlier_write_choice(rv$h$dir, ol[[j[1]]]), error = function(e) NULL)
          ev("outliers_chosen", parent = a$folder, res = ol[[j[1]]])
        },
        run_ties = set_go("run_ties", a),
        run_harm = set_go("run_harm", a),   # Round 109
        genes_lookup = bg_go("genes_lookup", a),   # Round 119 (I-140)
        prior_check = bg_go("prior_check", a),   # Round 119 (I-138)
        job_retry = { req(rv$h); x <- tryCatch(bg_retry(rv$h$dir, a$job), error = function(e) e)   # Round 119 (I-225): Retry of a job that did not start or ended
          if (inherits(x, "error")) act_fail("job_retry", a, conditionMessage(x)) else if (identical(x$t, "facts")) facts_go(x$a) else bg_go(x$t, x$a) },
        reviewer_check = bg_go("reviewer_check", a),   # Round 119 (I-139)
        grid_options = bg_go("grid_options", a), grid_run = bg_go("grid_run", a),   # Round 119 (I-147)
        compare_list = bg_go("compare_list", a), compare_run = bg_go("compare_run", a),   # Round 119 (I-152)
        verify_run = if (lab_mode() && !(file.exists(as.character(a$path %||% "")[1]) && .lab_inside(normalizePath(as.character(a$path)[1], winslash = "/", mustWork = TRUE), c(studies_root(), settings_dir())))) {   # an existing path, resolved, inside the user's folders
          ev("verify_done", ok = FALSE, msg = "On the lab server only packages in your own studies folder, or a capsule you uploaded, can be checked.") } else {
          jd <- file.path(settings_dir(), "verification_reports"); dir.create(jd, recursive = TRUE, showWarnings = FALSE); unlink(file.path(jd, ".stop")); bg_watch(bg_start(jd, "verify_run", a, act = "verify_run", attach = FALSE), "") },   # Round 119 (I-149): no study needed
        verify_stop = { jd <- file.path(settings_dir(), "verification_reports"); dir.create(jd, recursive = TRUE, showWarnings = FALSE); file.create(file.path(jd, ".stop")) },
        open_verify = { d <- file.path(settings_dir(), "verification_reports", basename(as.character(a$report %||% ""))); if (nzchar(basename(as.character(a$report %||% ""))) && dir.exists(d)) show_path(d, dirname(d)) },   # the reports are beside the settings, not in the studies folder
        open_compare = { req(rv$h); d <- normalizePath(file.path(rv$h$dir, "06_comparisons", basename(as.character(a$dir %||% ""))), mustWork = FALSE); if (dir.exists(d)) show_path(d) },
        grid_stop = { if (!is.null(rv$h)) { p <- tryCatch(.grid_pair(rv$h, a$folder), error = function(e) NULL); if (!is.null(p)) { dir.create(grid_dir(rv$h, p), recursive = TRUE, showWarnings = FALSE); file.create(file.path(grid_dir(rv$h, p), "stop")) } } },
        prior_cached = { req(rv$h); r <- tryCatch(prior_study(rv$h$dir, a$ex, a$out, a$med, cache_only = TRUE), error = function(e) NULL); if (!is.null(r)) ev("prior", key = a$key %||% "", ok = TRUE, res = r, cached = TRUE, msg = "") },
        pop_closest = bg_go("pop_closest", a),   # Round 119 (I-130)
        locus_view = {   # Round 119 (I-134): the downloaded exposure rows around one instrument; no new analysis
          req(rv$h); ex <- tryCatch(library_dataset(sub("^lib:", "", as.character(a$ex)[1]), studies_root()), error = function(e) NULL); key <- paste0(a$ex, "|", a$out)
          # Round 119 (I-319): chromosome and position from the dataset (under any usual column name) or, as the Manhattan plot does, from the pair's
          # positions; a dataset that holds only its instruments has no neighbours, which is said plainly instead of "no chromosome and position"
          X <- locus_cols(ex$data); id <- as.character(a$id %||% ""); k <- if (!is.null(X)) which(as.character(X$variant_id %||% X$rsid %||% rep("", nrow(X))) == id)[1] else NA
          cp <- locus_where(X, k, a$pos); if (is.null(cp)) { ev("locus", key = key, svg = NULL, msg = sprintf("No chromosome position is known for %s, in the exposure dataset or the instrument list.", id)); return(invisible()) }
          b <- ex$recipe$build %||% "GRCh37"; b <- if (isTRUE(grepl("38", b))) "GRCh38" else "GRCh37"; pr <- Filter(function(p) identical(as.character(unlist(p$ex))[1], as.character(a$ex)) && identical(as.character(unlist(p$out))[1], as.character(a$out)), ui_state_get(rv$h$con, "pairs") %||% list())
          pay <- if (length(pr) && !is.null(pr[[1]]$folder)) tryCatch(pair_payload(rv$h$dir, pr[[1]]$folder), error = function(e) NULL) else NULL; vv <- pay$variants %||% list(); if (!length(vv)) vv <- lapply(as.character(unlist(a$ids)), function(z) list(id = z, keep = TRUE))
          d <- locus_data(X, cp$chr, cp$pos, 500, vapply(vv, function(z) as.character(z$id), ""), vapply(Filter(function(z) isTRUE(z$keep), vv), function(z) as.character(z$id), ""))
          if (is.null(d) || !any(d$id == id)) { pv <- if (!is.null(X) && !is.na(k)) locus_p(X[k, , drop = FALSE]) else NA_real_; if (is.finite(pv)) d <- rbind(d, data.frame(id = id, pos = cp$pos, p = pv, instrument = TRUE, kept = id %in% vapply(Filter(function(z) isTRUE(z$keep), vv), function(z) as.character(z$id), ""), stringsAsFactors = FALSE)) }
          if (!is.null(d) && !any(d$instrument)) d$instrument <- d$id == id
          g <- tryCatch(genes_cached(rv$h$dir), error = function(e) list()); n <- if (is.null(d)) 0L else nrow(d)
          ev("locus", key = key, svg = if (n) fig_svg(locus_fig(d, cp$chr, cp$pos, b, g, ex$recipe$pthr %||% 5e-8)) else NULL, msg = locus_msg(n, id, cp))
        },
        screen_run = bg_go("screen_run", a),   # Round 119 (I-118)
        screen_choices = {   # Round 119 (I-118 K, N): the analyst's saved choices of variants to drop
          req(rv$h); k <- a$key %||% a$folder; x <- screen_state_light(rv$h$con, k); if (is.null(x) || is.null(x$res)) { ev("screen", ok = FALSE, folder = k, msg = "Run the screen first."); return(invisible()) }   # Round 119 (full speed check): only what a choice needs
          ch <- Filter(function(z) nzchar(z$name %||% ""), a$choices %||% list()); nm <- vapply(ch, function(z) z$name, ""); if (any(duplicated(nm))) { ev("screen", ok = FALSE, folder = k, msg = "Each choice needs its own name."); return(invisible()) }
          x$choices <- lapply(ch, function(z) { z$drop <- as.list(screen_choice_drop(x$res, z)$ids); z }); screen_state_patch(rv$h$con, k, list(choices = x$choices))
          if (!is.null(x$folder)) tryCatch(screen_write_choices(rv$h$dir, x$folder, x$res, x$choices, full = function() screen_state_df((ui_state_get(rv$h$con, "screen") %||% list())[[k]])), error = function(e) NULL)
          ev("screen", ok = TRUE, folder = k, dir = rv$h$dir, data = x[setdiff(names(x), "res")], res_kept = TRUE, msg = sprintf("%d choice%s saved.", length(ch), if (length(ch) == 1L) "" else "s"))
        },
        screen_filters = {   # Round 119 (I-131): PheWAS-TT and PheWAS-PVE as two saved choices of the screen
          req(rv$h); k <- a$key %||% a$folder; x <- screen_state_light(rv$h$con, k)
          if (is.null(x) || is.null(x$res) || is.null(x$folder)) { ev("screen", ok = FALSE, folder = k, msg = "The PheWAS filters need the analysed pair (exposure effects, frequencies and N): use them in Instrument review."); return(invisible()) }
          pay <- pair_payload(rv$h$dir, x$folder); bt <- unlist(a$batches); if (!length(bt) || identical(bt, "all")) bt <- NULL
          f <- phewas_filters(pay$variants %||% list(), x$res$hits, 0.05, bt); x$filters <- c(f, list(batches = bt %||% "all", date = format(Sys.Date())))
          keep <- Filter(function(z) !(z$name %in% c("PheWAS-TT", "PheWAS-PVE")), x$choices %||% list())
          new <- list(list(name = "PheWAS-TT", traits = list(), categories = list(), variants = as.list(f$tt), filter = "tt"), list(name = "PheWAS-PVE", traits = list(), categories = list(), variants = as.list(f$pve), filter = "pve"))
          x$choices <- lapply(c(keep, new), function(z) { z$drop <- as.list(screen_choice_drop(x$res, z)$ids); z }); screen_state_patch(rv$h$con, k, list(choices = x$choices, filters = x$filters))
          tryCatch(screen_write_choices(rv$h$dir, x$folder, x$res, x$choices, full = function() screen_state_df((ui_state_get(rv$h$con, "screen") %||% list())[[k]])), error = function(e) NULL)
          if (!is.null(f$table)) tryCatch(utils::write.csv(f$table, file.path(rv$h$dir, "03_pairs", x$folder, "09_instrument_screen", "phewas_filters.csv"), row.names = FALSE, na = ""), error = function(e) NULL)
          ev("screen", ok = TRUE, folder = k, dir = rv$h$dir, data = x[setdiff(names(x), "res")], res_kept = TRUE, msg = sprintf("PheWAS-TT drops %d and PheWAS-PVE drops %d of %d variants, over %d traits with beta, SE and N (Bonferroni P < %s). Saved as two choices.", length(f$tt), length(f$pve), length(pay$variants %||% list()), f$n_traits, if (is.finite(f$threshold)) format(signif(f$threshold, 3)) else "not applicable"))
        },
        ldlink_token = { tryCatch({ ldlink_token_set(a$token %||% ""); ev("ldlink", ok = TRUE, has = !is.null(ldlink_token_get())) }, error = function(e) ev("ldlink", ok = FALSE, has = FALSE, msg = conditionMessage(e))) },   # Round 119 (I-118 D): memory only
        build_package = pkg_go(a),
        open_package = { req(rv$h); show_path(file.path(rv$h$dir, "05_publication", basename(as.character(a$folder %||% "")))) },
        open_folder = { req(rv$h); show_path(rv$h$dir) },
        med_prepare = bg_go("med_prepare", a),   # Round 119 (I-388): OpenGWAS work in the background, so the engine stays free
        mv_prepare = bg_go("mv_prepare", a),   # Round 119 (I-388): OpenGWAS work in the background, so the engine stays free
        out_prepare = bg_go("out_prepare", a),   # Round 119 (I-388): OpenGWAS work in the background, so the engine stays free
        bidir_prepare = bg_go("bidir_prepare", a),   # Round 119 (I-388): OpenGWAS work in the background, so the engine stays free
        run_begin = { if (isTRUE(settings_read()$awake)) keep_awake_start()   # Round 72c
          if (!is.null(rv$h)) tryCatch(ui_state_set(rv$h$con, "det_off", as.list(as.character(unlist(a$det_off)))), error = function(e) NULL) },   # Round 118 (I-72): detectors the analyst turned off, for the report
        run_end = { keep_awake_stop()
          if (!lab_mode() && isTRUE(settings_read()$notify)) { d <- as.integer(a$done %||% 0); n <- as.integer(a$total %||% 0)
            notify_done("MR Studio", sprintf("%s finished: %d of %d pair%s saved.", if (nzchar(a$study %||% "")) a$study else "The analysis", d, n, if (n == 1) "" else "s")) } },
        folder_pick = { r <- tryCatch(if (lab_mode()) stop("On the lab server there is no folder picker; upload a capsule .zip instead.") else .with_user_env(pick_folder(a$start %||% "", a$purpose %||% "")), error = function(e) e)   # Round 106: the system's folder picker
          if (inherits(r, "error")) ev("folder_picked", ok = FALSE, purpose = a$purpose %||% "", msg = paste(conditionMessage(r), "You can type the path instead.")) else ev("folder_picked", ok = TRUE, purpose = a$purpose %||% "", path = r) },
        open_guide = {   # Round 72: the user guide and tutorial, in the default browser (a fixed address, never one from the page)
          st <- as.character(a$step %||% "")[1]; st <- if (length(st) && !is.na(st) && st %in% names(GUIDE_STEP_ANCHORS)) st else ""   # Round 119 (I-142): the offline copy, at the step's section; only known step names
          g <- tryCatch({ md <- find_guide_md(); if (is.null(md)) stop("the guide file is not in this installation"); guide_offline(md) }, error = function(e) e)
          url <- if (inherits(g, "error")) paste0(GUIDE_URL, if (nzchar(st)) paste0("#", GUIDE_STEP_ANCHORS[[st]]) else "") else .file_url(if (nzchar(st)) file.path(g$dir, paste0("step_", st, ".html")) else g$html)
          if (lab_mode()) {   # Round 119 (I-145): the browser of the lab user opens the guide served by the engine (or the online copy)
            if (!inherits(g, "error")) url <- paste0("/lab/guide/", if (nzchar(st)) paste0("step_", st, ".html") else basename(g$html))
            ev("guide_url", url = url); r <- TRUE
          } else r <- tryCatch({ .with_user_env(utils::browseURL(url)); TRUE }, error = function(e) e)
          ev("guide_opened", ok = !inherits(r, "error"), url = url)
          if (inherits(r, "error")) ev("error", msg = paste("The browser could not be opened.", if (inherits(g, "error")) paste("The guide is at", GUIDE_URL) else paste("The guide is at", g$html, "and online at", GUIDE_URL))) },
        open_rstudio = { req(rv$h); if (lab_mode()) lab_dl(verify_script_path(rv$h$dir, a$folder)$script) else { r <- open_in_rstudio(rv$h$dir, a$folder); ev("rstudio", opened = isTRUE(r$opened), script = r$script, pair = r$pair) } },
        open_script = { req(rv$h); sp <- verify_script_path(rv$h$dir, a$folder)$script; if (lab_mode()) lab_dl(sp) else open_in_text_editor(sp) },
        compare_default = {
          req(rv$h)
          r <- tryCatch(compare_defaults(rv$h$dir, a$folder, a$ex, a$out, unlist(a$methods), .ui_pthr(a$pthr), prev = pair_prev_h(rv$h, a)), error = function(e) e)
          if (inherits(r, "error")) { ev("compare", folder = a$folder, ok = FALSE, msg = conditionMessage(r)); return() }
          ev("compare", folder = a$folder, ok = TRUE, rows = r$rows, rerun = r$rerun, left_out = r$left_out)
        },
        feas = feas_go(a),
        ld_status = ev("ld", status = ld_panel_status()),
        ld_download = { r <- tryCatch(ld_panel_download_start(unlist(a$pops) %||% "EUR"), error = function(e) e); if (inherits(r, "error")) ev("error", msg = conditionMessage(r)); ev("ld", status = ld_panel_status()) },
        ld_find = ev("ld_found", items = if (lab_mode()) list() else ld_archive_find()),
        ld_use_file = { r <- tryCatch(if (lab_mode()) stop("On the lab server, files on the server itself are not chosen from the browser. Ask the administrator to install reference files (see LAB_SERVER.md).") else ld_panel_download_start(unlist(a$pops) %||% "EUR", local_file = a$path), error = function(e) e)
          if (inherits(r, "error")) ev("ld_file_err", msg = conditionMessage(r)); ev("ld", status = ld_panel_status()) },
        ld_find_unpacked = ev("ld_found_unpacked", items = if (lab_mode()) list() else ld_unpacked_find()),
        ld_copy = { r <- tryCatch(if (lab_mode()) stop("On the lab server, files on the server itself are not chosen from the browser. Ask the administrator to install reference files (see LAB_SERVER.md).") else ld_panel_copy_start(a$path, if (nzchar(a$pop %||% "")) a$pop else NULL), error = function(e) e)
          if (inherits(r, "error")) ev("ld_copy_err", msg = conditionMessage(r)); ev("ld", status = ld_panel_status()) },
        ld_remove = { if (lab_mode()) stop("On the lab server the reference panels are shared by all users; only the administrator removes them."); ld_panel_remove(as.character(a$pop)); ev("ld", status = ld_panel_status()) },
        ogw_state = ogw_ev(),
        ogw_token_save = {
          tok <- ogw_clean_token(a$token)
          if (is.null(tok)) { ev("ogw_token", ok = FALSE, msg = "That does not look like an OpenGWAS token. A token is one long line made of three parts separated by dots, and it starts with eyJ. Copy all of it from api.opengwas.io."); return() }
          ogw_token_set(tok); tryCatch(settings_set("ogw_entered", format(Sys.Date())), error = function(e) NULL)   # Round 118 (I-96): the date only, never the token
          rem <- isTRUE(a$remember) && tryCatch({ ogw_keychain_save(tok); settings_set("ogw_remember", TRUE); TRUE }, error = function(e) FALSE)
          ev("ogw_token", ok = TRUE, token = ogw_token_state(), msg = if (rem) sprintf("Token remembered in the %s. It is never written to a file.", if (identical(ogw_keychain_kind(), "mac")) "macOS Keychain" else "Windows Credential Manager")
             else if (isTRUE(a$remember)) "The secure store did not accept the token, so it is kept in memory until you close MR Studio." else "Token kept in memory until you close MR Studio.")
        },
        ogw_token_clear = { ogw_token_set(NULL); ogw_keychain_forget(); tryCatch(settings_set("ogw_remember", FALSE), error = function(e) NULL); ev("ogw_token", ok = TRUE, token = ogw_token_state(), msg = "Token forgotten: removed from memory and from the secure store.") },
        ogw_token_remember = { tok <- ogw_token_get(); ok <- !is.null(tok) && tryCatch({ if (isTRUE(a$on)) ogw_keychain_save(tok) else ogw_keychain_forget(); settings_set("ogw_remember", isTRUE(a$on)); TRUE }, error = function(e) FALSE)
          ev("ogw_token", ok = ok, token = ogw_token_state(), msg = if (!ok) "The secure store could not be used; the token stays in memory only." else if (isTRUE(a$on)) "Token remembered on this computer (secure store only)." else "Token no longer remembered; it stays in memory until you close MR Studio.") },
        pair_figs = bg_go("pair_figs", a),   # Round 109; Round 119 (I-344): in the background, so a graphics device that fails hard cannot stop the engine (Windows: "Connection lost" while drawing)
        power = {   # Round 109: power of a pair (mRnd formulas), kept for the report
          r <- tryCatch(pair_power(a$ex, a$out, a$effect, as.numeric(a$alpha %||% 0.05), as.numeric(a$target %||% 0.8), as.numeric(a$bols %||% NA), .ui_pthr(a$pthr)), error = function(e) e)
          if (inherits(r, "error")) { ev("power_res", ok = FALSE, msg = conditionMessage(r)); return() }
          r$ex_id <- a$ex; r$out_id <- a$out   # Round 137 (A-574): the pair this power belongs to
          if (!is.null(rv$h)) tryCatch(ui_state_set(rv$h$con, "power", r[c("exposure", "outcome", "text", "power", "n_needed", "ex_id", "out_id")]), error = function(e) NULL)
          ev("power_res", ok = TRUE, res = r)
        },
        ogw_token_test = {
          r <- tryCatch(ogw_token_test(ogw_token_get(), isTRUE(settings_read()$offline)), error = function(e) e)
          ev("ogw_token_tested", ok = !inherits(r, "error"), msg = if (inherits(r, "error")) conditionMessage(r) else "OpenGWAS accepted the token.")
        },
        ogw_catalogue_update = bg_free("ogw_catalogue_update", a),   # Round 119 (I-388)
        ogw_search = {
          cat <- ogw_catalogue_read()
          if (is.null(cat)) { ev("ogw_results", q = a$q, total = 0L, rows = list(), nocat = TRUE); return() }
          res <- ogw_search(cat, a$q %||% "", a$pop %||% "", as.numeric(a$min_n %||% 0), !identical(a$mr_only, FALSE), a$kind %||% "any")
          pl <- ogw_search_payload(res); ev("ogw_results", q = a$q, total = pl$total, rows = pl$rows, nocat = FALSE, hidden_mr = res$hidden_mr %||% 0L, suggest = ogw_suggest(cat, a$q %||% "", res$total, population = a$pop %||% "", min_n = as.numeric(a$min_n %||% 0), mr_only = !identical(a$mr_only, FALSE), kind = a$kind %||% "any"))   # Round 119 (I-132)
        },
        ogw_aka = {   # Round 119 (I-132): other names from EBI OLS, asked only after typing pauses and the search found few datasets
          q <- a$q %||% ""; off <- isTRUE(settings_read()$offline)
          send_aka <- function(r) tryCatch({ k <- ogw_aka_counts(ogw_catalogue_read(), r$terms, a$pop %||% "", as.numeric(a$min_n %||% 0), !identical(a$mr_only, FALSE), a$kind %||% "any")
            ev("ogw_aka", q = q, aka = k$aka, none = k$none, note = r$note %||% "", accessed = r$accessed %||% "") }, error = function(e) NULL)
          r0 <- ols_aka(q, off, backend = list()); key <- tolower(gsub(" +", " ", trimws(q)))
          if (off || isTRUE(r0$cached) || nchar(key) < 3 || !requireNamespace("curl", quietly = TRUE) || !is.null(getOption("mrgui.ogw_backend"))) { send_aka(if (off || isTRUE(r0$cached) || nchar(key) < 3) r0 else ols_aka(q, off)); return() }
          pool <- curl::new_pool(); hd <- curl::new_handle(timeout = 10, connecttimeout = 5); curl::handle_setheaders(hd, Accept = "application/json")   # asked without waiting, so the window stays responsive
          curl::curl_fetch_multi(ols_query_url(key), pool = pool, handle = hd,
            done = function(res) send_aka(ols_aka(q, backend = list(ols = function(k) { if (res$status_code != 200) stop("HTTP ", res$status_code); ols_docs(rawToChar(res$content)) }))),
            fail = function(msg) send_aka(ols_aka(q, backend = list(ols = function(k) stop(msg)))))
          n_tick <- 0L; tick <- function() { n_tick <<- n_tick + 1L; tryCatch(curl::multi_run(timeout = 0, poll = TRUE, pool = pool), error = function(e) NULL)
            if (length(curl::multi_list(pool)) && n_tick < 80L) later::later(tick, 0.25) else if (length(curl::multi_list(pool))) send_aka(list(terms = list(), note = "EBI OLS did not answer within 20 seconds, so only spelling suggestions from the saved catalogue are shown.")) }
          later::later(tick, 0.05)
        },
        exl_index = {   # Round 119 (I-137): the ready exposure lists and the members of one
          ix <- tryCatch(exposure_lists(), error = function(e) e); if (inherits(ix, "error")) { ev("exl", ok = FALSE, msg = conditionMessage(ix)); return() }
          mem <- if (nzchar(a$key %||% "")) tryCatch(exposure_list_members(a$key), error = function(e) NULL) else NULL
          ev("exl", ok = TRUE, version = EXPOSURE_LISTS$version, lists = unname(lapply(seq_len(nrow(ix)), function(i) as.list(ix[i, , drop = FALSE]))), key = a$key %||% "",
             members = if (!is.null(mem)) unname(lapply(seq_len(nrow(mem)), function(i) list(id = mem$id[i], trait = mem$trait[i], n = mem$sample_size[i], pop = mem$population[i]))) else NULL)
        },
        exl_dl = {   # Round 119 (I-137): download the ticked exposures' instruments, one at a time, and keep the list and version in the study
          if (is.null(rv$h)) { ev("exl_done", ok = FALSE, msg = "Open or start a study first: the list and the IDs are saved in the study."); return() }
          if (isTRUE(xq$busy)) return(); ids <- unique(as.character(unlist(a$ids)))
          if (isTRUE(settings_read()$offline)) { ev("exl_done", ok = FALSE, msg = "MR Studio is set to work offline (Settings), so nothing can be downloaded from OpenGWAS."); return() }
          if (!nzchar(ogw_token_get() %||% "")) { ev("exl_done", ok = FALSE, msg = "Downloading needs your OpenGWAS token. Paste it in Settings."); return() }
          rec <- tryCatch(exposure_list_record(rv$h$dir, a$key, ids), error = function(e) e); if (inherits(rec, "error")) { ev("exl_done", ok = FALSE, msg = conditionMessage(rec)); return() }
          xq$dir <- rv$h$dir; xq$run_fail <- 0L; xq$halt <- ""; xq$key <- a$key; xq$ids <- ids; xq$got_ids <- character(); xq$mem <- exposure_list_members(a$key); xq$i <- 0L; xq$got <- character(); xq$failed <- list(); xq$stop <- FALSE; xq$busy <- TRUE
          later::later(exl_step, 0.05)
        },
        exl_stop = { xq$stop <- TRUE },
        design_dag = {   # Round 119 (I-133): the study design diagram at step 1, from the study type and the datasets chosen so far
          sp <- design_spec(a$kind %||% "basic", unlist(a$ex), unlist(a$out), unlist(a$med))
          s <- tryCatch(fig_svg(design_fig(sp)), error = function(e) e)
          ev("design_dag", key = a$key %||% "", svg = if (inherits(s, "error")) "" else s, msg = if (inherits(s, "error")) paste("The diagram could not be drawn:", conditionMessage(s)) else "")
        },
        ogw_compare = {   # Round 119 (I-151): several catalogue datasets side by side, overlap signs with the Data library, fixed-rule suggestion
          r <- tryCatch(ogw_compare(ogw_catalogue_read(), a$ids, library_list(), as.character(unlist(a$other)), if (identical(a$other_role, "exposure")) "exposure" else "outcome"), error = function(e) e)
          ev("ogw_cmp", ok = !inherits(r, "error"), res = if (!inherits(r, "error")) r, msg = if (inherits(r, "error")) conditionMessage(r) else "")
        },
        trait_suggest = {   # Round 119 (I-132): catalogue trait names spelled like the source trait typed on import (offline)
          d <- ogw_fuzzy(ogw_catalogue_read(), a$q %||% "", limit = 5L); ev("trait_sug", q = a$q, rows = unname(lapply(seq_len(nrow(d)), function(i) as.list(d[i, , drop = FALSE]))))
        },
        # Round 111: Check instruments, before anything is saved; the download that follows uses the same result
        ogw_check_exposure = bg_free("ogw_check_exposure", a),   # Round 119 (I-388)
        ogw_check_outcome = bg_free("ogw_check_outcome", a),   # Round 119 (I-388)
        ogw_dl_exposure = bg_free("ogw_dl_exposure", a),   # Round 119 (I-388)
        fullgwas_plan = bg_free("fullgwas_plan", a),   # Round 119 (I-388)
        fullgwas_start = {
          r <- tryCatch(fullgwas_download_start(a$id, a$name, ogw_token_get(), !identical(a$keep, FALSE), isTRUE(settings_read()$offline)), error = function(e) e)
          ev("fullgwas_jobs", jobs = fullgwas_jobs(), msg = if (inherits(r, "error")) conditionMessage(r) else "", started = !inherits(r, "error"), id = a$id)
        },
        fullgwas_status = ev("fullgwas_jobs", jobs = fullgwas_jobs(), items = library_list(), catalogue = catalogue_all()),
        fullgwas_cancel = { fullgwas_cancel(a$key); ev("fullgwas_jobs", jobs = fullgwas_jobs()) },
        fullgwas_discard = { fullgwas_discard(a$key); ev("fullgwas_jobs", jobs = fullgwas_jobs()) },
        fullgwas_resume = {
          r <- tryCatch(fullgwas_resume(a$key, ogw_token_get(), isTRUE(settings_read()$offline)), error = function(e) e)
          ev("fullgwas_jobs", jobs = fullgwas_jobs(), msg = if (inherits(r, "error")) conditionMessage(r) else "")
        },
        vcf_import = {
          if (is.null(rv$vcf)) { ev("fullgwas_jobs", jobs = fullgwas_jobs(), msg = "Choose the VCF file again."); return() }
          r <- tryCatch(vcf_import_start(rv$vcf$path, a$name, list(ancestry = a$ancestry, kind = a$kind, ncase = a$ncase, ncontrol = a$ncontrol, n = a$n, file_name = rv$vcf$name)), error = function(e) e)
          ev("fullgwas_jobs", jobs = fullgwas_jobs(), msg = if (inherits(r, "error")) conditionMessage(r) else "", vcf_started = !inherits(r, "error"))
        },
        ogw_dl_outcome = bg_free("ogw_dl_outcome", a),   # Round 119 (I-388)
        NULL))()), error = function(e) {
          if (identical(t, "set") && identical(a$key, "studies_root")) ev("set_err", key = "studies_root", msg = conditionMessage(e)) else act_fail(t, a, conditionMessage(e))
        })
    })
  }
}
