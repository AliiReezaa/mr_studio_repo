# UNTESTED draft, never run. Makes one finished pair folder from the simulated traits of the app, for the test in a clean R (group M).
#   Rscript --vanilla make_clean_pair.R ENGINE_DIR WORK          -> WORK/pair/ (this folder alone goes to the clean computer)
# Methods: every method for one exposure that does not need an LD matrix and is not refused for these data.
# Expected: the script prints the number of methods and of saved numbers; no fixed number is written here, because the first run must give it.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(2L, "make_clean_pair.R ENGINE_DIR WORK"); E <- p8_engine(a[1], a[2])
p <- pair_input("expA", "outA"); AD <- param_adapters(); m <- names(AD)[vapply(AD, function(x) x$input_kind, "") == "pair_iv"]; m <- setdiff(m, c("gsmr", "ppmr"))
m <- m[vapply(m, function(k) !identical(AD[[k]]$check(p$input, lapply(AD[[k]]$params, function(z) z$default))$status, "block"), TRUE)]
h <- studio_new("Clean R"); r <- studio_run(h, p$exposure_label, p$outcome_label, p$input, m, idx = 1L); v <- verify_script_path(h$dir, r$pair_folder); DBI::dbDisconnect(h$con)
dir.create(file.path(a[2], "pair")); if (!file.copy(list.files(v$pair, full.names = TRUE), file.path(a[2], "pair"), recursive = TRUE)[1]) p8_stop("copy failed")
cat(length(m), "methods;", length(list.files(file.path(a[2], "pair", "04_tables"), pattern = "_(estimates|diagnostics)[.]csv$")), "tables of results in", file.path(a[2], "pair"), "\n")
