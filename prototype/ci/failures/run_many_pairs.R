# UNTESTED draft, never run. Test K5: many pairs in one study, against results calculated outside the app.
#   Rscript --vanilla run_many_pairs.R ENGINE_DIR TRAITS_DIR WORK PAIRS
#     TRAITS_DIR = OUT of make_many_traits.py (default numbers); WORK = a new folder; PAIRS = 10, 50, 200 or 500
# Expected number of comparisons: 3 x PAIRS + 11 (each pair: estimate, standard error, variants; 10 pairs drawn by lot equal the same
# pair run alone in a new study; number of pair folders). Tolerance 1e-8: both sides are sums of 40 terms read from text with 6 decimals, so
# only rounding at about 1e-15 can differ. Also prints the time per pair and the memory (to read, not to pass or fail: no limit is known yet).
# Afterwards WORK/studies is a ready study for K6, K7 and K10 in the app. Disk: not measured (one pair folder holds scripts, tables and figures).
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(4L, "run_many_pairs.R ENGINE_DIR TRAITS_DIR WORK PAIRS"); np <- as.integer(a[4]); if (!(np %in% c(10L, 50L, 200L, 500L))) p8_stop("PAIRS must be 10, 50, 200 or 500")
src <- file.path(a[2], "many_traits"); ex <- utils::read.csv(file.path(src, "expected_ivw.csv"), stringsAsFactors = FALSE); if (nrow(ex) != 500L) p8_stop("expected_ivw.csv must have 500 rows")
E <- p8_engine(a[1], a[3]); ex <- ex[seq_len(nrow(ex)) %in% round(seq(1, 500, length.out = np)), ]
for (t in unique(c(ex$exposure, ex$outcome))) invisible(p8_import(file.path(src, paste0(t, ".csv")), p8_facts(t, if (startsWith(t, "E")) "exposure" else "outcome", if (startsWith(t, "E")) "yes" else "no"), E$root))
one <- function(h, i, idx) { p <- pair_input(paste0("lib:", ex$exposure[i]), paste0("lib:", ex$outcome[i])); r <- studio_run(h, p$exposure_label, p$outcome_label, p$input, "ivw_mre", idx = idx); list(folder = r$pair_folder, e = pair_payload(h$dir, r$pair_folder)$estimates[[1]]) }
h <- studio_new("Many pairs"); R <- vector("list", np); t0 <- Sys.time()
for (i in seq_len(np)) { R[[i]] <- one(h, i, i); if (i %% 10L == 0L) cat(sprintf("pair %d: %.1f s per pair so far, %.0f MB used by R\n", i, as.numeric(difftime(Sys.time(), t0, units = "secs")) / i, sum(gc()[, 2]))) }
for (i in seq_len(np)) { w <- paste(ex$exposure[i], ex$outcome[i]); e <- R[[i]]$e
  near(paste(w, "estimate"), e$estimate, ex$ivw_estimate[i], 1e-8); near(paste(w, "standard error"), e$se, ex$ivw_se[i], 1e-8); near(paste(w, "variants"), e$n_ivs_used, ex$variants[i], 0) }
ok("one folder for each pair", length(unique(vapply(R, `[[`, "", "folder"))) == np)
set.seed(20270101); for (i in sort(sample.int(np, 10L))) { h1 <- studio_new(paste("Alone", i)); e <- one(h1, i, 1L)$e; DBI::dbDisconnect(h1$con); ok(sprintf("pair %d alone gives the same numbers", i), identical(e$estimate, R[[i]]$e$estimate) && identical(e$se, R[[i]]$e$se)) }
DBI::dbDisconnect(h$con); p8_end(3L * np + 11L)
