# One fixed study, run by the app's own path on every operating system of the build: all methods of a pair and of a multivariable set on the simulated traits,
# with their generated scripts. Its tables are compared by compare_fixed_study.py. Usage: Rscript fixed_study.R <repository> <output folder>
a <- commandArgs(TRUE); repo <- normalizePath(a[1], "/"); out <- a[2]; dir.create(out, recursive = TRUE, showWarnings = FALSE); out <- normalizePath(out, "/")
Sys.setenv(MRGUI_CONFIG_DIR = tempfile("cfg"), MRGUI_STUDIES_DIR = tempfile("studies")); dir.create(Sys.getenv("MRGUI_STUDIES_DIR"))
args_dir <- file.path(repo, "prototype", "engine"); commandArgs <- function(...) character(); source(file.path(args_dir, "studio_core.R")); load_contracts(find_contracts_dir(args_dir))
for (f in c("import_core.R", "liftover_core.R", "opengwas_core.R", "ld_core.R", "strobe_core.R", "feasibility_core.R", "report_core.R", "pdf_core.R", "outlier_core.R", "mv_core.R", "mediation_core.R", "bidir_core.R", "resource_core.R", "ldsc_core.R", "lhcmr_runner.R", "lhcmr_core.R", "mrlap_core.R", "mrapss_core.R", "cause_core.R", "fullgwas_core.R", "live_core.R", "verify_core.R", "bg_core.R", "lab_core.R", "app.R")) source(file.path(args_dir, f))
AD <- param_adapters(); need_ld <- c("gsmr", "ppmr"); res <- list(); log <- character()
one <- function(set, id, input) { t0 <- Sys.time(); d <- tempfile("pair"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  r <- tryCatch({ v <- AD[[id]]$check(input, lapply(AD[[id]]$params, function(z) z$default)); if (identical(v$status, "block")) stop(paste("not possible:", paste(v$messages, collapse = " ")))
    i <- materialise_pair(d, list(list(adapter = AD[[id]], input = input, params = list())), 1L)
    utils::capture.output(run_in_dir(d, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i[[id]]$script_file), envir = if (id == "egger_simex") globalenv() else new.env(parent = globalenv())))))); read_method_results(d, id) }, error = function(e) e)
  s <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1); if (inherits(r, "error")) { log <<- c(log, sprintf("%s %s: %s", set, id, conditionMessage(r))); cat(set, id, "STOP", conditionMessage(r), "\n"); return(invisible()) }
  e <- r$estimates; g <- r$diagnostics; k <- c("estimate", "se", "ci_lower", "ci_upper", "p"); n <- function(x) formatC(as.numeric(x), digits = 17, format = "g")
  if (nrow(e)) for (j in seq_len(nrow(e))) for (q in k) res[[length(res) + 1L]] <<- c(set, id, isTRUE(AD[[id]]$stochastic), paste(e$estimand[j], e$exposure_id[j], j), q, n(e[[q]][j]), n(e$se[j]))
  if (nrow(g)) for (j in seq_len(nrow(g))) res[[length(res) + 1L]] <<- c(set, id, isTRUE(AD[[id]]$stochastic), paste(g$name[j], j), "value", n(g$value[j]), NA); cat(set, id, "ok", s, "s\n") }
p <- pair_input("expA", "outA")$input; p$data <- p$data[p$data$mr_keep, ]; q <- p; k <- nrow(q$data); q$ld <- diag(k); dimnames(q$ld) <- list(q$data$variant_id, q$data$variant_id); q$ld_label <- "independent variants"
m <- mv_pair_input(c("expA", "expB"), "outA")$input; kind <- vapply(AD, function(x) x$input_kind, "")
for (id in names(AD)[kind == "pair_iv"]) one("pair", id, if (id %in% need_ld) q else p)
s <- p; s$data <- p$data[1:12, ]; one("twelve variants", "hetpen", s)
for (id in names(AD)[kind == "multi_iv"]) one("multivariable", id, m)
x <- as.data.frame(do.call(rbind, res)); names(x) <- c("set", "method", "random", "item", "column", "value", "se"); utils::write.csv(x, file.path(out, "fixed_study.csv"), row.names = FALSE)
writeLines(c(R.version.string, R.version$platform, extSoftVersion()[["BLAS"]], La_library(), log), file.path(out, "fixed_study_info.txt")); cat(nrow(x), "numbers of", length(unique(x$method)), "methods;", length(log), "methods without a result\n")
