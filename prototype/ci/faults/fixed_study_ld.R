# DRAFT, not run. The methods that fixed_study.R does not run: GSMR and PPMR (they need the LD between the variants) and the bidirectional MR-cML.
# fixed_study.R runs only the adapters of the kinds "pair_iv" and "multi_iv"; these two have the kind "pair_iv_ld". The same simulated traits, the app's own path.
# Two sets for each LD method: "independent" (no LD) and "linked" (neighbours with r = 0.2 and changing sign, below the r2 limit of GSMR, so that the matrix is really used).
# The P values of the diagnostics are written too. Usage: Rscript fixed_study_ld.R <repository> <output folder>
# Writes fixed_study_ld.csv and fixed_study_ld_info.txt; compared by compare_platforms.py --study ld --expect <file with the written numbers>.
# The last line is the count: every planned run must give a result. Exit code 1 when one is missing.
a <- commandArgs(TRUE); if (length(a) != 2L) { cat("usage: fixed_study_ld.R <repository> <output folder>\n"); quit(save = "no", status = 2L) }
repo <- normalizePath(a[1], "/", mustWork = TRUE); out <- a[2]; dir.create(out, recursive = TRUE, showWarnings = FALSE); out <- normalizePath(out, "/")
for (v in c("MRGUI_CONFIG_DIR", "MRGUI_STUDIES_DIR", "MRGUI_LD_DIR", "MRGUI_LDSC_DIR")) { d <- tempfile(tolower(v)); dir.create(d); do.call(Sys.setenv, stats::setNames(list(d), v)) }
args_dir <- file.path(repo, "prototype", "engine"); commandArgs <- function(...) character(); source(file.path(args_dir, "studio_core.R")); load_contracts(find_contracts_dir(args_dir))
for (f in c("import_core.R", "liftover_core.R", "opengwas_core.R", "ld_core.R", "strobe_core.R", "feasibility_core.R", "report_core.R", "pdf_core.R", "outlier_core.R", "mv_core.R", "mediation_core.R", "bidir_core.R", "resource_core.R", "ldsc_core.R", "lhcmr_runner.R", "lhcmr_core.R", "mrlap_core.R", "mrapss_core.R", "cause_core.R", "fullgwas_core.R", "live_core.R", "verify_core.R", "bg_core.R", "lab_core.R", "app.R")) source(file.path(args_dir, f))
AD <- param_adapters(); res <- list(); log <- character(); ran <- 0L; num <- function(x) formatC(as.numeric(x), digits = 17, format = "g")
put <- function(set, id, random, item, column, value, se = NA) res[[length(res) + 1L]] <<- c(set, id, random, item, column, num(value), num(se))
one <- function(set, id, input) {
  d <- tempfile("pair"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  r <- tryCatch({ v <- AD[[id]]$check(input, lapply(AD[[id]]$params, function(z) z$default)); if (identical(v$status, "block")) stop(paste("not possible:", paste(v$messages, collapse = " ")))
    i <- materialise_pair(d, list(list(adapter = AD[[id]], input = input, params = list())), 1L)
    utils::capture.output(run_in_dir(d, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i[[id]]$script_file), envir = new.env(parent = globalenv())))))); read_method_results(d, id) }, error = function(e) e)
  if (inherits(r, "error")) { log <<- c(log, sprintf("%s %s: no result: %s", set, id, conditionMessage(r))); return(invisible()) }
  e <- r$estimates; g <- r$diagnostics; w <- isTRUE(AD[[id]]$stochastic)
  for (j in seq_len(NROW(e))) for (q in c("estimate", "se", "ci_lower", "ci_upper", "p")) put(set, id, w, paste(e$estimand[j], e$exposure_id[j], j), q, e[[q]][j], e$se[j])
  for (j in seq_len(NROW(g))) for (q in c("value", "p")) put(set, id, w, paste(g$name[j], j), if (q == "value") "value" else "diagnostic_p", g[[q]][j])
  ran <<- ran + 1L
}
p <- pair_input("expA", "outA")$input; p$data <- p$data[p$data$mr_keep, ]; k <- nrow(p$data); ids <- p$data$variant_id
ld0 <- diag(k); s <- rep(c(1, 1, -1), length.out = k); ld1 <- outer(seq_len(k), seq_len(k), function(i, j) ifelse(i == j, 1, ifelse(abs(i - j) == 1L, 0.2 * s[i] * s[j], 0)))
LD <- AD[vapply(AD, function(x) identical(x$input_kind, "pair_iv_ld"), TRUE)]; stopifnot(identical(sort(names(LD)), c("gsmr", "ppmr")))
for (set in c("independent", "linked")) { q <- p; q$ld <- if (set == "linked") ld1 else ld0; dimnames(q$ld) <- list(ids, ids); q$ld_label <- paste(set, "variants"); for (id in names(LD)) one(set, id, q) }
# bidirectional MR-cML: the forward and the reverse pair of the simulated traits B, through the app's own functions
b <- tryCatch({ h <- studio_new("Fixed bidirectional"); x <- pair_input("expB", "outB"); y <- pair_input("outB", "expB")
  f <- studio_run(h, x$exposure_label, x$outcome_label, x$input, "ivw_mre", idx = 1L)$pair_folder; g <- studio_run(h, y$exposure_label, y$outcome_label, y$input, "ivw_mre", idx = 2L)$pair_folder
  z <- bidir_cml_run(h, list(list(ex = "expB", out = "outB", folder = f, exName = "B", outName = "outcome B", rev = FALSE), list(ex = "outB", out = "expB", folder = g, exName = "outcome B", outName = "B", rev = TRUE)))[[1]]
  if (!is.data.frame(z)) stop(z$error); z }, error = function(e) e)
if (inherits(b, "error")) log <- c(log, paste0("both directions bidir_cml: no result: ", conditionMessage(b))) else {
  for (j in seq_len(nrow(b))) for (q in c("estimate", "se", "ci_lower", "ci_upper", "p", "variants", "instruments_x", "instruments_y")) put("both directions", "bidir_cml", TRUE, paste(b$method[j], b$version[j], b$direction[j]), q, b[[q]][j], b$se[j]); ran <- ran + 1L }
x <- as.data.frame(if (length(res)) do.call(rbind, res) else matrix(character(), 0, 7)); names(x) <- c("set", "method", "random", "item", "column", "value", "se"); utils::write.csv(x, file.path(out, "fixed_study_ld.csv"), row.names = FALSE)
writeLines(c(R.version.string, R.version$platform, extSoftVersion()[["BLAS"]], La_library(), log), file.path(out, "fixed_study_ld_info.txt")); if (length(log)) cat(log, sep = "\n")
n <- 2L * length(LD) + 1L; cat(nrow(x), "rows\n"); cat(sprintf("expected %d, run %d, passed %d, failed %d, skipped 0\n", n, n, ran, n - ran)); quit(save = "no", status = if (ran == n) 0L else 1L)
