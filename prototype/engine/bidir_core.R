# ---- Round 63: bidirectional MR with constrained maximum likelihood (Xue and Pan 2022, PLoS Genet 18:e1010205) ----------------------
# BiDirMRcML and BiDirCDcML from BiDirectCausal (GitHub xue-hr/BiDirectCausal, MIT), with MRcML and MRCD (same authors), pinned.
# They need the variants of both directions at once: the instruments of X with their effects on Y, and the instruments of Y with their
# effects on X. In a bidirectional study these are the forward and the reverse pair, so the analysis is an across-pairs script
# (04_across_pairs/bidirectional_cml/<forward pair>.R) that reads both pairs' analysis data and runs both methods.
PIN_BIDIRECTCAUSAL <- "b463ff10621a700ad72d28337135e1a799229812"; PIN_MRCML <- "58a3481976093175cbb82a5e6bf06c10e3c576f2"; PIN_MRCD <- "11ca09599063ac236ba66c0307aa1186aebb0cad"

bidir_cml_script <- function(fwd, rev, xl, yl, seed, pthr, min_f = c(0, 0)) {   # Round 134 (A-098): min_f, the F filter of the forward and the reverse pair
  q <- function(s) encodeString(s, quote = "\"")
  c("# MR Studio: bidirectional MR with constrained maximum likelihood (Xue and Pan 2022, PLoS Genet 18:e1010205).",
    sprintf("# Packages: BiDirectCausal commit %s; MRcML commit %s; MRCD commit %s (GitHub xue-hr).", PIN_BIDIRECTCAUSAL, PIN_MRCML, PIN_MRCD),
    "# Run from the study folder. Reads the analysis data of the forward pair (instruments of X, effects on Y) and of the reverse pair",
    "# (instruments of Y, effects on X), takes their union and estimates the effect in both directions at once.",
    sprintf("FORWARD <- %s   # %s on %s", q(fwd), xl, yl), sprintf("REVERSE <- %s   # %s on %s", q(rev), yl, xl),
    sprintf("SIG_CUTOFF <- %s   # P-value threshold that defines the instruments of %s, as in its pair", format(pthr[1]), if (length(unique(pthr)) > 1L) xl else "each trait"),
    if (length(unique(pthr)) > 1L) sprintf("SIG_CUTOFF_Y <- %s   # the same for %s", format(pthr[2]), yl), sprintf("seed <- %dL", as.integer(seed)),
    "STARTS <- 5L   # random starting points of every fit, besides 0: the likelihood can have more than one maximum",
    "PERT_STARTS <- 3L   # the same for each perturbation",
    "for (p in c(\"BiDirectCausal\", \"MRcML\", \"MRCD\")) if (!requireNamespace(p, quietly = TRUE)) stop(sprintf(\"Package %s is not installed (GitHub xue-hr/%s).\", p, p))",
    "suppressPackageStartupMessages({ library(MRcML); library(MRCD) })   # BiDirectCausal calls their functions without importing them",
    ANALYSIS_READER_LINES,   # Round 119 (I-397): a pair's data is the first sheet of its workbook; a pair saved before has a CSV
    "rd <- function(f) { wb <- file.path(\"03_pairs\", f, \"01_data\", \"analysis_data.xlsx\")",
    "  x <- if (file.exists(wb)) read_analysis_sheet(wb, readxl::excel_sheets(wb)[1]) else utils::read.csv(Sys.glob(file.path(\"03_pairs\", f, \"01_data\", \"analysis_data_*.csv\"))[1], stringsAsFactors = FALSE)",
    "  x[x$mr_keep %in% c(TRUE, \"TRUE\"), , drop = FALSE] }",
    "a <- rd(FORWARD); b <- rd(REVERSE)",
    if (any(min_f > 0)) c("# The two pairs leave out variants whose F, (beta / SE)^2 for their exposure, is below the minimum F of their settings",
      sprintf("a <- a[(a$beta_x / a$se_x)^2 >= %s, , drop = FALSE]; b <- b[(b$beta_x / b$se_x)^2 >= %s, , drop = FALSE]", format(min_f[1]), format(min_f[2]))),
    "u <- rbind(data.frame(id = a$variant_id, bX = a$beta_x, sX = a$se_x, bY = a$beta_y, sY = a$se_y, nX = a$n_x, nY = a$n_y),",
    "           data.frame(id = b$variant_id, bX = b$beta_y, sX = b$se_y, bY = b$beta_x, sY = b$se_x, nX = b$n_y, nY = b$n_x))",
    "u <- u[!duplicated(u$id) & stats::complete.cases(u[, c(\"bX\", \"sX\", \"bY\", \"sY\")]), ]",
    "nX <- stats::median(u$nX, na.rm = TRUE); nY <- stats::median(u$nY, na.rm = TRUE)",
    "RNGkind(\"Mersenne-Twister\", \"Inversion\", \"Rejection\"); set.seed(seed)",
    "# The two functions of BiDirectCausal call mr_cML_DP of MRcML with the same number of points for the data and for each perturbation; 3 are enough for a perturbation.",
    "own <- new.env(parent = globalenv()); own$PERT_STARTS <- PERT_STARTS",
    "own$mr_cML_DP <- function(...) { a <- list(...); a$random_start_pert <- min(a$random_start_pert, PERT_STARTS); do.call(MRcML::mr_cML_DP, a) }; environment(own$mr_cML_DP) <- own",
    if (length(unique(pthr)) > 1L) c("# The package has one threshold for both traits. The first two P values it calculates are those of X and of Y; P of Y is put on the scale of the threshold of X, so that",
      "# P(Y) < SIG_CUTOFF_Y selects the instruments of Y.",
      "own$pnorm <- function(...) { own$calls <- own$calls + 1L; stats::pnorm(...) * if (own$calls == 2L) SIG_CUTOFF / SIG_CUTOFF_Y else 1 }; environment(own$pnorm) <- environment()"),
    "BiDirMRcML <- BiDirectCausal::BiDirMRcML; BiDirCDcML <- BiDirectCausal::BiDirCDcML; environment(BiDirMRcML) <- environment(BiDirCDcML) <- own",
    "own$calls <- 0L; f1 <- BiDirMRcML(u$bX, u$bY, u$sX, u$sY, nX, nY, sig.cutoff = SIG_CUTOFF, num_pert = 100, random_start = STARTS, random.seed = seed)",
    "own$calls <- 0L; set.seed(seed); f2 <- BiDirCDcML(u$bX, u$bY, u$sX, u$sY, nX, nY, sig.cutoff = SIG_CUTOFF, num_pert = 100, random_start = STARTS, random.seed = seed)",
    "row <- function(m, f, v) do.call(rbind, lapply(c(\"XtoY\", \"YtoX\"), function(d) { b <- f[[sprintf(\"%s.est.%s\", d, v)]]; se <- f[[sprintf(\"%s.se.%s\", d, v)]]",
    "  data.frame(method = m, version = v, direction = d, estimate = b, se = se, ci_lower = b - 1.96 * se, ci_upper = b + 1.96 * se, p = 2 * stats::pnorm(-abs(b / se)), stringsAsFactors = FALSE) }))",
    "out <- do.call(rbind, c(lapply(c(\"S.DP\", \"S\", \"NoS.DP\", \"NoS\"), function(v) row(\"BiDirMRcML\", f1, v)), lapply(c(\"S.DP\", \"S\", \"NoS.DP\", \"NoS\"), function(v) row(\"BiDirCDcML\", f2, v))))",
    "out$variants <- nrow(u); out$instruments_x <- sum(2 * stats::pnorm(-abs(u$bX / u$sX)) < SIG_CUTOFF)   # the variants that serve as instruments of X, and of Y",
    sprintf("out$instruments_y <- sum(2 * stats::pnorm(-abs(u$bY / u$sY)) < %s)", if (length(unique(pthr)) > 1L) "SIG_CUTOFF_Y" else "SIG_CUTOFF"),
    "dir.create(file.path(\"04_across_pairs\", \"bidirectional_cml\"), recursive = TRUE, showWarnings = FALSE)",
    "utils::write.csv(out, file.path(\"04_across_pairs\", \"bidirectional_cml\", paste0(FORWARD, \"_results.csv\")), row.names = FALSE)",
    "out")
}

#' Run the script for every forward/reverse couple of a study. Returns a list of results tables (one per couple), or an empty list.
# Round 95: the trait behind a dataset id. The reverse direction of an OpenGWAS pair uses other downloads of the same two GWAS (the
# outcome's own instruments, the exposure looked up at them), so a forward pair and its reverse are matched by OpenGWAS dataset ID.
.bidir_trait <- function(id, root = studies_root()) {
  if (!is.character(id) || length(id) != 1L || !startsWith(id, "lib:")) return(id)
  r <- tryCatch(.lib_recipe0(sub("^lib:", "", id), root), error = function(e) NULL)
  if (!is.null(r) && (r$source$type %||% "") %in% c("opengwas", "opengwas_vcf") && !is.null(r$source$id)) paste0("ogw:", r$source$id) else id
}
#' Round 134 (A-182): the sentence about an earlier bidirectional result that may have been a wrong maximum; NULL when there is none or a package was built after the correction.
.bidir_was_file <- function(dir, folder) file.path(dir, "04_across_pairs", "bidirectional_cml", paste0(folder, "_before_correction.csv"))
.bidir_was <- function(dir, folder, res) tryCatch({ f <- .bidir_was_file(dir, folder); if (!file.exists(f)) return(NULL)
  k <- Sys.glob(file.path(dir, "05_publication", "package_*")); if (length(k) && any(file.mtime(k) > file.mtime(f))) return(NULL)
  o <- utils::read.csv(f, stringsAsFactors = FALSE); g <- function(d, w) { x <- d[d$method == "BiDirMRcML" & d$version == "S.DP" & d$direction == w, ]; sprintf("%s (SE %s)", .fnum(x$estimate[1]), .fnum(x$se[1])) }
  sprintf("The earlier result of this study was OUTDATED: the likelihood was searched from one starting point only, so a wrong maximum could be reported. It has been calculated again (BiDirMRcML, forward: before %s, now %s; reverse: before %s, now %s).%s", g(o, "XtoY"), g(res, "XtoY"), g(o, "YtoX"), g(res, "YtoX"),
    if (length(k)) " The packages built before still have the old numbers: build the package again and do not use the old ones." else "") }, error = function(e) NULL)
# Round 146 (A-733): how long the joint fit of one couple takes. Measured on a Mac with an Intel processor: 25 and 81 instruments 18 min,
# 67 and 198 instruments 50 min. Above BIDIR_CML_AUTO_S it starts only when the person asks for it.
BIDIR_CML_AUTO_S <- 600
bidir_cml_secs <- function(dir, folders) {
  n <- vapply(folders, function(f) { d <- file.path(dir, "03_pairs", f, "01_data"); wb <- file.path(d, "analysis_data.xlsx")
    x <- tryCatch(if (file.exists(wb)) as.data.frame(suppressMessages(readxl::read_excel(wb, sheet = 1L))) else utils::read.csv(Sys.glob(file.path(d, "analysis_data_*.csv"))[1]), error = function(e) NULL)
    if (is.null(x)) 0 else sum(x$mr_keep %in% c(TRUE, "TRUE")) }, 0)
  2.7 * sum(n^1.3)
}
bidir_cml_time <- function(s) if (s < 5400) sprintf("%d minutes", max(1L, as.integer(round(s / 60)))) else sprintf("%s hours", format(round(s / 1800) / 2))
bidir_cml_run <- function(h, pairs, pthr = 5e-8, root = studies_root(), reuse = FALSE, max_s = Inf) {
  pr <- Filter(function(p) !is.null(p$folder) && !isTRUE(p$mv), pairs); out <- list(); tk <- function(id) .bidir_trait(id, root)
  for (p in Filter(function(p) !isTRUE(p$rev), pr)) {
    r <- Filter(function(q) isTRUE(q$rev) && identical(tk(q$ex), tk(p$out)) && identical(tk(q$out), tk(p$ex)), pr)
    if (!length(r)) { out[[p$folder]] <- structure(list(error = sprintf("No reverse pair was found for %s on %s, so MR-cML in both directions was not run for it.", p$exName %||% p$ex, p$outName %||% p$out)), class = "bidir_cml_error"); next }
    rel <- file.path("04_across_pairs", "bidirectional_cml"); dir.create(file.path(h$dir, rel), recursive = TRUE, showWarnings = FALSE)
    sf <- file.path(h$dir, rel, paste0(p$folder, ".R")); code <- bidir_cml_script(p$folder, r[[1]]$folder, ds_label(p$ex, p$exName), ds_label(p$out, p$outName), .across_seed("bidircml", p$folder, sf), vapply(list(p$pthr %||% pthr, r[[1]]$pthr %||% p$pthr %||% pthr), function(x) { cu <- suppressWarnings(as.numeric(x)[1]); if (is.finite(cu) && cu < 1) cu else 5e-8 }, 0), vapply(c(p$folder, r[[1]]$folder), function(z) { v <- suppressWarnings(as.numeric(pair_settings(h$dir, z)$min_f))[1]; if (is.finite(v)) v else 0 }, 0))   # Round 123 (I-485): a list has no threshold, but this method needs one to tell the instruments of each trait
    # Round 119 (I-296): both directions must have run on the same scale of each dataset; the scales go into the script, so a saved
    # result is not reused once a dataset was converted to log odds ratios (or the conversion undone) and the pairs ran again
    st <- pairs_scale_state(h$dir, c(p$folder, r[[1]]$folder))
    if (length(st$mixed)) { out[[p$folder]] <- structure(list(error = sprintf("The two directions of %s and %s ran on different scales of %s: it was converted to log odds ratios (or the conversion was undone) between their runs. Run both pairs again.", p$exName %||% p$ex, p$outName %||% p$out, paste(st$mixed, collapse = " and "))), class = "bidir_cml_error"); next }
    if (nzchar(st$key)) code <- c(paste0("# Dataset scales the two pairs ran on: ", st$key), code)
    # Round 134 (A-118): the data of the two pairs are named in the script, so a result of earlier data is not used again
    code <- c(sprintf("# Data of the two pairs (MD5): %s", paste(vapply(c(p$folder, r[[1]]$folder), function(f) tryCatch(.run_facts(h, f)$md5 %||% "not known", error = function(e) "not known"), ""), collapse = " and ")), code)
    rf <- file.path(h$dir, rel, paste0(p$folder, "_results.csv"))
    # Round 95: the package reuses the saved result when the script is unchanged (the joint fit takes minutes on real data)
    if (reuse && file.exists(rf) && file.exists(sf) && identical(readLines(sf, warn = FALSE), unlist(strsplit(paste(code, collapse = "\n"), "\n", fixed = TRUE)))) {
      res <- utils::read.csv(rf, stringsAsFactors = FALSE); attr(res, "was") <- .bidir_was(h$dir, p$folder, res); attr(res, "labels") <- c(x = p$exName, y = p$outName); out[[p$folder]] <- res; next }
    if (is.finite(max_s) && (secs <- bidir_cml_secs(h$dir, c(p$folder, r[[1]]$folder))) > max_s) {   # Round 146 (A-733)
      out[[p$folder]] <- structure(list(error = sprintf("not calculated yet. With these instruments it takes about %s on this kind of computer.", bidir_cml_time(secs)), wait = secs), class = "bidir_cml_error"); next }
    # Round 134 (A-182): a result of the search from one starting point is calculated again here; the study says so while its last package still has the old number
    was <- if (file.exists(sf) && file.exists(rf) && !any(grepl("^STARTS <- ", readLines(sf, warn = FALSE)))) tryCatch(utils::read.csv(rf, stringsAsFactors = FALSE), error = function(e) NULL)
    # Round 134 (A-183): the script gets its name only when its result is there. Written first, it stood beside the result of the run before when a calculation was cut off, and a package took that old result for the new one
    sr <- file.path(h$dir, rel, paste0(p$folder, "_running.R")); writeLines(code, sr)
    old <- setwd(h$dir); res <- tryCatch({ sys.source(sr, envir = new.env(parent = globalenv()), keep.source = FALSE)
      utils::read.csv(file.path(rel, paste0(p$folder, "_results.csv")), stringsAsFactors = FALSE) }, error = function(e) e, finally = setwd(old))
    if (inherits(res, "error")) { out[[p$folder]] <- structure(list(error = conditionMessage(res)), class = "bidir_cml_error"); unlink(sr); next }
    file.rename(sr, sf)
    manifest_register(h$dir, file.path(rel, paste0(p$folder, c(".R", "_results.csv"))), role = "bidirectional_cml")
    if (is.data.frame(was) && nrow(was)) { nf <- .bidir_was_file(h$dir, p$folder); utils::write.csv(was, nf, row.names = FALSE); manifest_register(h$dir, file.path(rel, basename(nf)), role = "bidirectional_cml") }
    attr(res, "was") <- .bidir_was(h$dir, p$folder, res)
    attr(res, "labels") <- c(x = p$exName, y = p$outName); if (length(st$stale)) attr(res, "scale_stale") <- st$stale; out[[p$folder]] <- res
  }
  out
}

BIDIR_CML_METHODS_TEXT <- "Effects in both directions were also estimated jointly with bidirectional constrained maximum likelihood (BiDirMRcML) and with its causal-direction version on standardised effects (BiDirCDcML, per standard deviation), which use the instruments of both traits together (for each trait the variants that pass the P value threshold of its own pair; listed variants above that threshold are not used here) and are robust to correlated and uncorrelated pleiotropy when the valid variants form the largest group, assuming that the two GWAS are independent samples; the versions with instrument screening and data perturbation were the main results (100 perturbations, every fit searched from 0 and 5 random starting points, each perturbation from 0 and 3) [Xue 2022]. They were computed with the R packages BiDirectCausal (commit b463ff1062), MRcML (commit 58a3481976) and MRCD (commit 11ca095990)."
bidir_cml_text <- function(res) {
  if (!is.data.frame(res) || !nrow(res)) return(character())
  l <- attr(res, "labels"); g <- function(m, d) res[res$method == m & res$version == "S.DP" & res$direction == d, ][1, ]
  f <- function(r) sprintf("%s (95%% CI %s to %s; P %s)", .fnum(r$estimate), .fnum(r$ci_lower), .fnum(r$ci_upper), .peq(r$p))   # Round 117 (I-62)
  sprintf("Bidirectional constrained maximum likelihood (%s): %s on %s %s, and %s on %s %s (BiDirMRcML); BiDirCDcML, which works on standardised effects (per SD of one trait on SD of the other), gave %s and %s.",
          if (is.null(res$instruments_x)) sprintf("%d variants", res$variants[1]) else sprintf("%d variants, of which %d were instruments of %s and %d of %s", res$variants[1], res$instruments_x[1], l[["x"]], res$instruments_y[1], l[["y"]]), l[["x"]], l[["y"]], f(g("BiDirMRcML", "XtoY")), l[["y"]], l[["x"]], f(g("BiDirMRcML", "YtoX")), f(g("BiDirCDcML", "XtoY")), f(g("BiDirCDcML", "YtoX")))
}

# ---- Round 72c: the reverse direction of a bidirectional study from OpenGWAS downloads ----------------------------------------------
# A study picks exposure A (instruments of A) and outcome B (B looked up at A's instruments). The reverse direction needs B's own
# instruments and A looked up at them, which these two downloads do not hold. When both come from OpenGWAS, the reverse pair is
# prepared from the same datasets with the same settings: B is downloaded as an exposure (P threshold, clumping, ancestry as for A)
# and A as an outcome for it (proxy settings as for B). Matching downloads already in the Data library are reused.
.lib_recipes <- function(root = studies_root()) {
  d <- list.dirs(library_dir(root), recursive = FALSE, full.names = TRUE); d <- d[!startsWith(basename(d), ".") & file.exists(file.path(d, "recipe.json"))]
  r <- lapply(d, function(x) tryCatch(jsonlite::fromJSON(file.path(x, "recipe.json"), simplifyVector = FALSE), error = function(e) NULL)); names(r) <- basename(d); Filter(Negate(is.null), r)
}
.same_params <- function(a, b, keys) all(vapply(keys, function(k) identical(as.character(a[[k]] %||% ""), as.character(b[[k]] %||% "")), TRUE))
# Round 94: a name longer than the library allows is cut after a whole word, not inside one ("... live cl")
.word_cut <- function(x, n) { if (nchar(x) <= n) return(x); y <- substr(x, 1L, n); k <- max(gregexpr(" ", y, fixed = TRUE)[[1]]); if (k > n %/% 2L) y <- substr(y, 1L, k - 1L); sub("[ (,;:-]+$", "", y) }
.free_name <- function(nm, root) { cand <- nm; i <- 2L; while (dir.exists(file.path(library_dir(root), cand))) { cand <- sprintf("%s %d", nm, i); i <- i + 1L }; cand }

# Round 122 (I-440): the user's own name of a dataset ("B10 Ischemic stroke") also names its reverse download; a name the app made itself
# ("Ischemic stroke (ebi-a-GCST006908)", "<outcome> for <exposure>") gives the trait of the source.
.user_ds_name <- function(r) { t0 <- as.character(r$trait %||% ""); s <- as.character(r$source$trait %||% ""); fe <- as.character(r$source$for_exposure %||% ""); if (length(s) != 1L || is.na(s)) s <- ""
  if (nzchar(fe) && endsWith(t0, paste0(" for ", fe))) t0 <- substr(t0, 1L, nchar(t0) - nchar(fe) - 5L)
  if (!nzchar(t0) || (nzchar(s) && startsWith(t0, s))) s else t0 }
#' A P threshold typed for the reverse direction, checked; NULL when the field was left empty.
.rev_p <- function(x) { x <- trimws(as.character(unlist(x) %||% "")); if (!length(x) || is.na(x[1]) || !nzchar(x[1])) return(NULL)
  v <- suppressWarnings(as.numeric(x[1])); if (!is.finite(v) || v < 1e-30 || v > 1e-3) stop("The P threshold of the reverse direction must be a number between 1e-30 and 0.001, for example 5e-8.", call. = FALSE); v }
#' The reverse threshold of a saved study: that of its reverse instruments when it differs from the forward one, else empty.
bidir_rev_p <- function(pairs, root = studies_root()) {
  g <- function(id) { id <- unlist(id); if (length(id) != 1L || !startsWith(id, "lib:")) return(NA_real_); r <- tryCatch(library_recipe(sub("^lib:", "", id), root), error = function(e) NULL)
    if (is.null(r) || identical(r$source$params$where, "list")) NA_real_ else suppressWarnings(as.numeric(r$source$params$pval %||% NA)) }
  rv <- Filter(function(p) isTRUE(p$rev), pairs); fw <- Filter(function(p) !isTRUE(p$rev), pairs); if (!length(rv) || !length(fw)) return("")
  a <- g(rv[[1]]$ex); b <- g(fw[[1]]$ex); if (is.finite(a) && (!is.finite(b) || abs(log10(a) - log10(b)) > 1e-9)) sub("e-0", "e-", format(a), fixed = TRUE) else "" }
#' Library ids for the reverse direction of the pair (exposure ex_id, outcome out_id). Returns list(ex, out, exName, outName, note).
#' Round 123 (I-489): rev_p, the P threshold of the reverse instruments when it differs from the forward one (NULL: the forward settings).
bidir_reverse <- function(ex_id, out_id, jwt = NULL, offline = FALSE, root = studies_root(), get_exposure = ogw_get_exposure, get_outcome = ogw_get_outcome, rev_p = NULL) {
  plain <- list(ex = out_id, out = ex_id, note = "")
  if (!startsWith(ex_id, "lib:") || !startsWith(out_id, "lib:")) return(plain)   # simulated traits: the same datasets serve both directions
  e <- library_dataset(sub("^lib:", "", ex_id), root)$recipe; o <- library_dataset(sub("^lib:", "", out_id), root)$recipe
  if (isTRUE(o$usable_as_exposure) && is.null(e$source$for_exposure) && isTRUE(e$usable_as_outcome)) return(plain)   # full summary statistics both ways
  es <- e$source; os <- o$source; if (nzchar(.user_ds_name(e))) es$trait <- .user_ds_name(e)
  if (nzchar(.user_ds_name(o))) os$trait <- .user_ds_name(o)
  if (!identical(es$type, "opengwas") || !identical(os$type, "opengwas") || is.null(es$id) || is.null(os$id))
    stop(sprintf("The reverse direction needs \"%s\" as an exposure and \"%s\" as an outcome for it. Download both from OpenGWAS, or import the full summary statistics of both traits.", o$trait, e$trait), call. = FALSE)
  .say(sprintf("Reverse direction %s \u2192 %s: preparing %s as an exposure", o$trait, e$trait, o$trait), "Bidirectional MR tests each direction with its own instruments: the variants of the outcome trait become the instruments of the reverse direction.")
  rx <- ogw_ensure_exposure(os, o$trait, es$params, jwt, offline, root, get_exposure, pval = .rev_p(rev_p))
  ry <- ogw_ensure_outcome(es, e$trait, rx$name, os$params, jwt, offline, root, get_outcome)
  nx <- rx$name; ny <- ry$name; note <- c(rx$note, ry$note); note <- note[nzchar(note)]
  list(ex = paste0("lib:", nx), out = paste0("lib:", ny), exName = nx, outName = ny, note = paste(note, collapse = "; "))
}

#' The OpenGWAS dataset `src` (source block of a download) as an exposure with the instrument settings `px`; reused when present.
ogw_ensure_exposure <- function(src, label, px, jwt, offline, root, get_exposure = ogw_get_exposure, pval = NULL) {
  # Round 123 (I-485): a list of variants belongs to the trait it was made for; another trait gets its own instruments, with the usual settings
  if (identical(px$where, "list")) { px <- list(pval = pval %||% 5e-8, clump = 1, r2 = 0.001, kb = 10000, pop = px$pop, where = "server_live"); listed <- sprintf("; the other trait's instruments came from a list, so the usual settings were used here (P < %s, r2 < 0.001 within 10,000 kb, clumped live on OpenGWAS)", sub("e-0", "e-", format(px$pval), fixed = TRUE)) } else listed <- ""
  if (!is.null(pval)) px$pval <- pval
  kx <- c("pval", "clump", "r2", "kb", "pop", "where")
  hit <- Filter(function(r) identical(r$source$type, "opengwas") && identical(r$source$id, src$id) && isTRUE(r$usable_as_exposure) && .same_params(r$source$params, px, kx), .lib_recipes(root))
  if (length(hit)) { .say(sprintf("%s as an exposure is already in the Data library (same settings), so it is reused", src$trait %||% label)); return(list(name = names(hit)[1], note = "")) }
  .say(sprintf("Downloading the instruments of %s (%s) from OpenGWAS: P < %s, clumped", src$trait %||% label, src$id, format(as.numeric(px$pval %||% 5e-8))), "Instruments are the variants of the trait below this threshold, one per region.")
  nx <- .free_name(sprintf("%s (%s)", src$trait %||% label, src$id), root)
  nx <- get_exposure(src$id, jwt, as.numeric(px$pval %||% 5e-8), as.numeric(px$r2 %||% 0.001), as.numeric(px$kb %||% 10000), px$pop, nx, offline, root = root, where = px$where %||% "server")$trait
  list(name = nx, note = paste0(sprintf("downloaded \"%s\" as an exposure", nx), listed))
}
#' The OpenGWAS dataset `src` looked up at the instruments of the library exposure `exposure_name`, with the proxy settings `py`.
# Round 88: a two-sample study pairs every exposure with every outcome. An OpenGWAS outcome download holds only the variants looked up at
# the instruments of the exposure it was made for, so it cannot serve another exposure (the pair was refused at Check). The outcome is
# now picked once: for each other exposure that is an OpenGWAS instrument set, the same outcome trait is looked up at that exposure's
# instruments (with the same proxy settings), saved in the Data library as "<outcome> for <exposure>", and reused afterwards.
#' The outcome a basic pair should use: list(out, outName, note). Unchanged when the outcome serves this exposure already, or when it is
#' not an OpenGWAS download (the check then explains why the pair cannot run).
pair_outcome_for <- function(ex_id, out_id, jwt, offline = FALSE, root = studies_root(), get_outcome = ogw_get_outcome, prefer = character()) {
  same <- list(out = out_id, outName = NULL, note = "")
  if (!startsWith(ex_id %||% "", "lib:") || !startsWith(out_id %||% "", "lib:")) return(same)
  exn <- sub("^lib:", "", ex_id); ex <- library_recipe(exn, root); ou <- library_recipe(sub("^lib:", "", out_id), root)
  fe <- ou$source$for_exposure
  if (is.null(fe) || identical(fe, exn) || !identical(ou$source$type, "opengwas") || is.null(ou$source$id)) return(same)
  if (!.is_ogw_instruments(ex)) stop(sprintf("\"%s\" was downloaded from OpenGWAS only for the instruments of \"%s\". It can be looked up again for an exposure that is an OpenGWAS instrument download; \"%s\" is not, so choose the outcome's complete GWAS or import it.", ou$trait, fe, exn), call. = FALSE)
  # an outcome the study already has for this exposure comes first (the library may hold older lookups of the same trait)
  for (o in setdiff(prefer, out_id)) { r0 <- tryCatch(library_recipe(sub("^lib:", "", o), root), error = function(e) NULL)
    if (!is.null(r0) && identical(r0$source$type, "opengwas") && identical(r0$source$id, ou$source$id) && identical(r0$source$for_exposure, exn) &&
        .same_params(r0$source$params, ou$source$params %||% list(), c("proxies", "rsq", "maf_threshold"))) return(list(out = o, outName = sub("^lib:", "", o), note = "")) }
  r <- ogw_ensure_outcome(ou$source, ou$trait, exn, ou$source$params %||% list(), jwt, offline, root, get_outcome)
  list(out = paste0("lib:", r$name), outName = r$name, note = r$note %||% "")
}
ogw_ensure_outcome <- function(src, label, exposure_name, py, jwt, offline, root, get_outcome = ogw_get_outcome) {
  ky <- c("proxies", "rsq", "maf_threshold")
  # Round 116 (I-27): reused when the lookup has the same content, also under another exposure name (same exposure instruments by checksum)
  xsha <- tryCatch(library_recipe(exposure_name, root)$original$sha256 %||% "", error = function(e) "")
  hit <- Filter(function(r) identical(r$source$type, "opengwas") && identical(r$source$id, src$id) && .same_params(r$source$params, py, ky) &&
    (identical(r$source$for_exposure, exposure_name) || (nzchar(xsha) && identical(r$source$params$exposure_sha256 %||% "", xsha))), .lib_recipes(root))
  if (length(hit)) { .say(sprintf("%s looked up for %s is already in the Data library (\"%s\"), so it is reused", src$trait %||% label, exposure_name, names(hit)[1])); return(list(name = names(hit)[1], note = sprintf("reused \"%s\" (the same lookup)", names(hit)[1]))) }   # Round 116 (I-27): one log line per step (get_outcome says what it looks up)
  full <- sprintf("%s for %s", src$trait %||% label, exposure_name)   # Round 98: a long exposure name is shortened to its dataset tag, not cut mid-word
  if (nchar(full) > 60L) { tag <- sub("^.*\\(([^()]+)\\)", "\\1", exposure_name); if (!identical(tag, exposure_name)) { alt <- sprintf("%s (%s) for %s", src$trait %||% label, src$id, tag); full <- if (nchar(alt) <= 60L) alt else sprintf("%s for %s", src$trait %||% label, tag) } }
  ny <- .free_name(.word_cut(full, 60L), root)
  ny <- get_outcome(src$id, exposure_name, jwt, !identical(py$proxies, FALSE), as.numeric(py$rsq %||% 0.8), as.numeric(py$maf_threshold %||% 0.3), ny, offline, root = root)$trait
  if (eaf_from_panel(src$id, root)) tryCatch(library_fill_eaf_panel(ny, root), error = function(e) NULL)   # Round 122 (I-436): the choice made for this outcome GWAS holds for a new lookup too
  list(name = ny, note = sprintf("downloaded \"%s\" as an outcome for %s", ny, exposure_name))
}
