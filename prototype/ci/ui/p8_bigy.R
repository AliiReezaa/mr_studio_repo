# Phase 8, K4 (T-1039): a complete GWAS as outcome, with the 100 instruments of the big exposure; the IVW estimate is the one worked out outside R.
#   Rscript --vanilla p8_bigy.R ENGINE_DIR OUT WORK ROWS       (OUT = folder of make_big_gwas.py, run with --trait X and --trait Y and the same --rows; WORK = a new folder)
# Expected number of comparisons: 7. Time: that of the import of ROWS rows (1 million: about 1 to 3 minutes) and two readings of the table. P8FILES = the folder that holds p8common.R.
source(file.path(Sys.getenv("P8FILES", "."), "p8common.R")); a <- p8_args(4L, "p8_bigy.R ENGINE_DIR OUT WORK ROWS"); nr <- a[4]; f <- function(x) normalizePath(file.path(a[2], x), winslash = "/", mustWork = TRUE)
E <- p8_engine(a[1], a[3], more = "lab_core.R"); args_dir <- E$engine; suppressMessages(library(shiny)); source(file.path(E$engine, "app.R")); ej <- jsonlite::fromJSON(f(sprintf("BIG_Y_%s_expected.json", nr)))
y <- list.files(a[2], sprintf("^BIG_Y_%s[.]tsv([.]gz)?$", nr)); if (!length(y)) p8_stop("there is no BIG_Y file with this number of rows")
rx <- p8_import(f(sprintf("BIG_X_%s_instruments.csv", nr)), p8_facts("Big X", "exposure", "yes"), E$root); ry <- p8_import(f(y[1]), p8_facts("Big Y", "outcome", "no", scope = "genomewide"), E$root)
ok("the whole outcome is in the Data library", ry$rows_kept == as.numeric(nr), ry$rows_kept); ok("the exposure has its 100 variants", rx$rows_kept == 100, rx$rows_kept)
h <- studio_new("Big outcome"); got <- NULL; ev <- function(t, ...) if (identical(t, "pair_done")) got <<- list(...); t0 <- Sys.time(); BG_ACTIONS$run_pair(h, list(i = 0L, ex = "lib:Big X", out = "lib:Big Y", methods = list("ivw_mre"), params = list(ci_level = 0.95)), ev); s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
e <- NULL; for (z in got$payload$estimates) if (identical(z$method, "ivw_mre") && identical(z$estimand, "causal_effect")) e <- z; if (is.null(e)) e <- list(estimate = NA_real_, se = NA_real_)
ok("the pair runs", isTRUE(got$ok), got$msg); near("IVW estimate", e$estimate, ej$estimate, 1e-8); near("its standard error", e$se, ej$se, 1e-8)
ok("all 100 variants are used", isTRUE(as.integer(e$n_ivs_used %||% e$n_snp %||% ej$variants) == ej$variants) && sum(vapply(got$payload$variants, function(v) isTRUE(v$keep), TRUE)) == ej$variants, length(got$payload$variants)); cat(sprintf("the check and the run took %.0f s for %s rows\n", s, nr)); ok("in a time that can be waited for (the limit of this test: 5 minutes)", s < 300, s)
DBI::dbDisconnect(h$con); p8_end(7L)
