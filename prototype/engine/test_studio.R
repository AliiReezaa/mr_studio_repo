# Headless tests for the screen logic and the Shiny server (no browser, no desktop shell).
# Run:  Rscript prototype/engine/test_studio.R        (from the repository root)
args_dir <- normalizePath(file.path("prototype", "engine"), winslash = "/")
source(file.path(args_dir, "studio_core.R")); load_contracts(find_contracts_dir(args_dir)); source(file.path(args_dir, "import_core.R")); source(file.path(args_dir, "liftover_core.R")); source(file.path(args_dir, "opengwas_core.R")); source(file.path(args_dir, "ld_core.R")); source(file.path(args_dir, "strobe_core.R")); source(file.path(args_dir, "feasibility_core.R")); source(file.path(args_dir, "report_core.R")); source(file.path(args_dir, "pdf_core.R")); source(file.path(args_dir, "outlier_core.R")); source(file.path(args_dir, "mv_core.R")); source(file.path(args_dir, "mediation_core.R")); source(file.path(args_dir, "bidir_core.R")); source(file.path(args_dir, "resource_core.R")); source(file.path(args_dir, "ldsc_core.R")); source(file.path(args_dir, "lhcmr_runner.R")); source(file.path(args_dir, "lhcmr_core.R")); source(file.path(args_dir, "mrlap_core.R")); source(file.path(args_dir, "mrapss_core.R")); source(file.path(args_dir, "cause_core.R")); source(file.path(args_dir, "fullgwas_core.R")); source(file.path(args_dir, "live_core.R")); source(file.path(args_dir, "verify_core.R")); source(file.path(args_dir, "bg_core.R")); source(file.path(args_dir, "lab_core.R")); source(file.path(args_dir, "app.R"))
root <- file.path(tempfile("studies-"), "MR Studio"); dir.create(root, recursive = TRUE)
Sys.setenv(MRGUI_STUDIES_DIR = root)
Sys.setenv(MRGUI_PUBMED = "off")   # Round 117 (I-63): no PubMed calls from the tests

n_pass <- 0L; n_fail <- 0L
expect <- function(desc, ok) { if (isTRUE(ok)) { n_pass <<- n_pass + 1L; cat("PASS ", desc, "\n") } else { n_fail <<- n_fail + 1L; cat("FAIL ", desc, "\n") } }
err_of <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))

expect("studies root honours MRGUI_STUDIES_DIR", identical(studies_root(), root))
expect("study names are cleaned for the file system", identical(clean_study_name("  Omega-3: TG/risk? "), "Omega-3 TG risk") && identical(clean_study_name("..."), ""))
expect("empty study name is refused", grepl("Give the study a name", err_of(studio_new("   "))))
expect("a study in a cloud folder is refused", grepl("SYS_STUDY_FOLDER_REFUSED", err_of(studio_new("S", file.path(tempdir(), "OneDrive")))))
d <- demo_pair(args_dir)
expect("demo data: 40 simulated instruments with the contract columns",
       nrow(d$input$data) == 40L && all(c("beta_x", "se_x", "beta_y", "se_y", "mr_keep") %in% names(d$input$data)) && is.logical(d$input$data$mr_keep))

h <- studio_new("Test study")
expect("new study has the folder tree and appears in the list", all(dir.exists(file.path(h$dir, STUDY_FOLDERS))) && "Test study" %in% studies_list())
expect("creating the same name twice is refused", grepl("already exists", err_of(studio_new("Test study"))))
r <- studio_run(h, "Demo exposure", "Demo outcome", d$input)
# Round 119 (I-205): the processor and BLAS of this run (the Windows replay depends on MKL's code path; I-182)
local({ cpu <- if (nzchar(Sys.getenv("PROCESSOR_IDENTIFIER"))) Sys.getenv("PROCESSOR_IDENTIFIER") else if (Sys.info()[["sysname"]] == "Darwin") tryCatch(system2("sysctl", c("-n", "machdep.cpu.brand_string"), stdout = TRUE, stderr = FALSE)[1], error = function(e) NA) else NA
  cm <- list.files(file.path(R.home(), "..", "..", "conda-meta"), "^libblas-.*[.]json$"); blas <- if (length(cm)) sub("[.]json$", "", cm[1]) else basename(La_library())
  message("cpu: ", if (is.na(cpu) || !nzchar(cpu)) "not reported" else cpu, " | BLAS: ", if (nzchar(blas)) blas else "not reported") })
if (!identical(r$replay$status, "identical")) message("replay detail: ", r$replay$status, " | max_rel_diff ", r$replay$max_rel_diff, " | ", paste(r$replay$console_tail, collapse = " / "))   # Round 118: a Windows runner failed the replays once
expect("first run finished with both methods ok and an identical replay",
       !r$reused && all(vapply(r$results, function(x) x$status, "") == "ok") && identical(r$replay$status, "identical"))
res <- pair_results(h$dir, r$pair_folder)
expect("results table has IVW and Egger rows with estimates, intervals and P values",
       !is.null(res) && all(c("Method", "estimate", "ci_lower", "ci_upper", "p") %in% names(res)) && any(grepl("IVW", res$Method)) && any(grepl("Egger", res$Method)))
fr <- format_results(res)
expect("formatted table: readable headers, interval with level, P never printed as 0",
       identical(names(fr), c("Method", "Estimate", "Std. error", "Interval", "P value", "Variants", "Estimand")) &&
       all(grepl("^-?[0-9.]+ to -?[0-9.]+ \\(95%\\)$", fr$Interval[!is.na(res$ci_lower)])) && !any(fr$`P value` %in% c("0.000", "0")) &&
       "Pleiotropy intercept" %in% fr$Estimand)
expect("size formatting", identical(fmt_bytes(c(500, 2048, 3 * 1024^2)), c("500 B", "2.0 KB", "3.0 MB")))
expect("the IVW estimate recovers the simulated effect (0.25) within 0.1", abs(res$estimate[grepl("IVW", res$Method)][1] - 0.25) < 0.1)
expect("same labels give the same pair folder and the second run is a reuse",
       identical(studio_run(h, "Demo exposure", "Demo outcome", d$input)$pair_folder, r$pair_folder) && isTRUE(studio_run(h, "Demo exposure", "Demo outcome", d$input)$reused))
r2 <- studio_run(h, "Demo exposure", "Demo outcome", d$input, ci_level = 0.9)
expect("a changed confidence level re-runs (not a reuse) in the same pair folder", !isTRUE(r2$reused) && identical(r2$pair_folder, r$pair_folder))
r3 <- studio_run(h, "Other exposure", "Demo outcome", d$input, methods = "ivw_mre")
expect("a new pair gets the next index and one method can be run alone", grepl("^P02_", r3$pair_folder) && all(vapply(r3$results, function(x) x$status, "") == "ok") && length(r3$results) == 1L)
expect("only the chosen method was run for the new pair", identical(unique(pair_results(h$dir, r3$pair_folder)$Method), "IVW (multiplicative random effects)"))
expect("no method chosen is refused", grepl("at least one method", err_of(studio_run(h, "A", "B", d$input, character()))))
expect("file list comes from the manifest and is not empty", nrow(study_files(h$dir)) >= 11L)
expect("opening only works inside the studies root", grepl("Only study folders", err_of(open_in_file_manager(tempdir(), root))))
DBI::dbDisconnect(h$con)
h2 <- studio_open("Test study")
expect("reopening shows the same pairs and results", identical(studio_pair_folders(h2$dir), c(r$pair_folder, r3$pair_folder)) && !is.null(pair_results(h2$dir, r$pair_folder)))
DBI::dbDisconnect(h2$con)

# ---- new core functions (settings, catalogue, facts, overview, payload, diagnostics) --------------------------------------
Sys.setenv(MRGUI_CONFIG_DIR = tempfile("cfg-"))
st <- settings_read()
expect("settings default: paper theme (light), setup not done", identical(st$theme, "paper") && identical(st$setup_done, FALSE))
settings_set("theme", "rose"); expect("a theme choice is saved and read back", identical(settings_read()$theme, "rose"))
settings_set("theme", "peach"); expect("the Sage and Peach themes are accepted", identical(settings_read()$theme, "peach") && "sage" %in% SETTINGS_THEMES)
expect("an unknown theme is refused", grepl("theme", err_of(settings_set("theme", "neon")), ignore.case = TRUE))
expect("a wrong value type is refused", !is.na(err_of(settings_set("offline", "yes"))))
expect("a cloud-synchronised studies folder is refused", !is.na(err_of(settings_set("studies_root", file.path(tempdir(), "Dropbox", "x")))))
cat_ <- demo_catalogue()
expect("catalogue: 4 exposures and 4 outcomes, all simulated and EUR", length(cat_$exposures) == 4L && length(cat_$outcomes) == 4L && all(vapply(c(cat_$exposures, cat_$outcomes), function(x) x$anc == "EUR" && grepl("simulated", x$src), TRUE)))
f <- pair_facts("expA", "outA")
expect("pair facts: 40 instruments and a positive mean F", f$instruments == 40L && f$mean_f > 10 && f$scale == "beta")
expect("the same pair always gives the same data, a different outcome changes only the outcome", identical(demo_input("expA", "outA")$input$data, demo_input("expA", "outA")$input$data) &&
         identical(demo_input("expA", "outA")$input$data$beta_x, demo_input("expA", "outB")$input$data$beta_x) && !identical(demo_input("expA", "outA")$input$data$beta_y, demo_input("expA", "outB")$input$data$beta_y))
expect("an unknown trait is refused", grepl("Unknown", err_of(demo_input("zzz", "outA"))))
hh <- studio_new("Overview study"); study_plan_save(hh, list(kind = "basic", aim = "x", prereg = FALSE))
expect("the plan is saved as a file and in the database", file.exists(file.path(hh$dir, "01_study_plan", "study_plan.json")) && identical(ui_state_get(hh$con, "plan")$aim, "x"))
ov <- studies_overview(); expect("overview: a study without results is a DRAFT", ov[[which(vapply(ov, function(x) x$name, "") == "Overview study")]]$status == "DRAFT")
# two different traits whose labels slug to the same folder name must not share a pair folder
ra <- studio_run(hh, "Simulated exposure A", "Simulated outcome A", demo_input("expA", "outA")$input, idx = 1L)
rb <- studio_run(hh, "Simulated exposure B", "Simulated outcome A", demo_input("expB", "outA")$input, idx = 2L)
expect("two traits with the same 30-character slug get separate pair folders", !identical(ra$pair_folder, rb$pair_folder) && grepl("^P01_", ra$pair_folder) && grepl("^P02_", rb$pair_folder))
# method settings: each choice must give exactly what the TwoSampleMR function gives, and the label must say which was run
di <- demo_input("expA", "outA"); dd <- di$input$data; dd <- dd[dd$mr_keep, ]
ref <- function(f) suppressWarnings(f(dd$beta_x, dd$beta_y, dd$se_x, dd$se_y, TwoSampleMR::default_parameters()))
for (md in c("mre", "mre_floor", "fixed")) {
  rr <- studio_run(hh, paste("Model", md), "Simulated outcome A", di$input, "ivw_mre", params = list(ivw_model = md, ci_level = 0.9), idx = 10L + match(md, c("mre", "mre_floor", "fixed")))
  fn <- c(mre = TwoSampleMR::mr_ivw_mre, mre_floor = TwoSampleMR::mr_ivw, fixed = TwoSampleMR::mr_ivw_fe)[[md]]
  pe <- pair_payload(hh$dir, rr$pair_folder)$estimates[[1]]; fr <- ref(fn)
  expect(paste("IVW model", md, "matches the TwoSampleMR function and the 90% level"), abs(pe$se - fr$se) < 1e-9 && abs(pe$estimate - fr$b) < 1e-9 && abs(pe$ci_level - 0.9) < 1e-12 && identical(pe$method_name, IVW_MODEL_NAMES[[md]]))
}
# Round 30: the default IVW model is TwoSampleMR::mr_ivw (multiplicative random effects with the SE not below the fixed-effect SE), as in the Burgess guidelines
pdef <- pair_payload(hh$dir, ra$pair_folder); edef <- Filter(function(e) identical(e$method, "ivw_mre"), pdef$estimates)[[1]]; fdef <- ref(TwoSampleMR::mr_ivw)
expect("Round 30: with no setting the IVW model is TwoSampleMR::mr_ivw, the TwoSampleMR default, and is labelled as such",
       identical(pdef$settings$ivw_model, "mre_floor") && abs(edef$se - fdef$se) < 1e-9 && abs(edef$p - fdef$pval) < 1e-12 && identical(edef$method_name, "IVW (multiplicative random effects)") &&
       identical(resolve_params(ADAPTER_IVW_MRE_V11, list())$ivw_model, "mre_floor") && identical(ADAPTER_IVW_MRE_V11$params$ivw_model$values[1], "mre_floor"))
sigl <- summary(stats::lm(beta_y ~ -1 + beta_x, data = dd, weights = 1 / dd$se_y^2))$sigma
expect("Round 30: the default SE is never below the fixed-effect SE", edef$se >= ref(TwoSampleMR::mr_ivw_fe)$se - 1e-12 && (sigl >= 1 || abs(edef$se - ref(TwoSampleMR::mr_ivw_fe)$se) < 1e-12))
pst <- pair_payload(hh$dir, rr$pair_folder)$settings
expect("the payload reports the settings the pair was run with, read from its scripts", identical(pst$ivw_model, "fixed") && abs(pst$ci_level - 0.9) < 1e-12 && pst$min_f == 0)
big <- studio_run(hh, "F filter", "Simulated outcome A", di$input, c("ivw_mre", "egger"), params = list(min_f = 30), idx = 20L)
fk <- sum((dd$beta_x / dd$se_x)^2 >= 30); ps <- pair_payload(hh$dir, big$pair_folder)
expect("minimum F leaves out weak variants in both methods", fk < nrow(dd) && all(vapply(ps$estimates, function(e) e$n_ivs_used == fk, TRUE)))
weak <- di$input; weak$data$se_x <- weak$data$se_x * 100   # every variant now has F below 10
tooHigh <- tryCatch(studio_run(hh, "F too high", "Simulated outcome A", weak, "ivw_mre", params = list(min_f = 10), idx = 21L), error = function(e) e)
expect("a minimum F that leaves too few variants stops with a clear message", inherits(tooHigh, "error") || any(vapply(tooHigh$results, function(x) !identical(x$status, "ok"), TRUE)))
expect("an unknown model value is refused", inherits(tryCatch(studio_run(hh, "Bad", "Simulated outcome A", di$input, "ivw_mre", params = list(ivw_model = "nonsense"), idx = 22L), error = function(e) e), "error"))
pl <- pair_payload(hh$dir, ra$pair_folder)
expect("payload: estimates and diagnostics are arrays, variants and replay present", is.null(names(pl$estimates)) && is.null(names(pl$diagnostics)) && length(pl$variants) == 40L && identical(pl$replay$status, "identical"))
ov <- studies_overview(); expect("overview: a study with results is COMPLETE", ov[[which(vapply(ov, function(x) x$name, "") == "Overview study")]]$status == "COMPLETE")
dg <- run_diagnostics(root); expect("diagnostics: every item has a name, ok and detail", all(vapply(dg, function(x) all(c("name", "ok", "detail") %in% names(x)), TRUE)))
expect("diagnostics: the studies folder is writable", dg[[4]]$ok)
expect("folder size is counted", folder_size_bytes(hh$dir) > 1000)
DBI::dbDisconnect(hh$con)

# ---- instrument review, sensitivity branch, RStudio lookup, compare with default --------------------------------------------
it <- instrument_table("expA", "outA")
expect("instrument table: 40 rows, weight shares add up to 1, ratio is beta_y / beta_x", nrow(it) == 40L && abs(sum(it$share) - 1) < 1e-9 && all.equal(it$ratio, it$by / it$bx))
h3 <- studio_new("Sensitivity study"); base <- studio_run(h3, "Simulated exposure A", "Simulated outcome A", demo_input("expA", "outA")$input, idx = 1L)
top <- it$id[which.max(it$share)]
sens <- studio_run_without(h3, "expA", "outA", top, idx = 2L)
pb <- pair_payload(h3$dir, base$pair_folder); ps <- pair_payload(h3$dir, sens$pair_folder)
expect("sensitivity branch: own folder, one variant fewer, primary results untouched", grepl("^P02_", sens$pair_folder) && sens$kept == 39L &&
         pb$estimates[[1]]$n_ivs_used == 40L && ps$estimates[[1]]$n_ivs_used == 39L && identical(ps$replay$status, "identical"))
expect("sensitivity branch with an unknown variant is refused", grepl("not instruments", err_of(studio_run_without(h3, "expA", "outA", "rs0", idx = 3L))))
expect("sensitivity branch must leave at least 2 instruments", grepl("At least 2", err_of(studio_run_without(h3, "expA", "outA", it$id[1:39], idx = 3L))))
cd <- ci_default_rows(pb$estimates)
expect("compare with default: the 95% interval recomputed from the saved result equals the saved 95% interval", abs(cd[[1]]$lo - pb$estimates[[1]]$ci_lower) < 1e-9 && abs(cd[[1]]$hi - pb$estimates[[1]]$ci_upper) < 1e-9)
expect("compare with default: Egger uses the t quantile", abs(cd[[2]]$lo - pb$estimates[[2]]$ci_lower) < 1e-9)
h4 <- studio_new("Egger level"); r90 <- studio_run(h4, "A", "B", demo_input("expA", "outA")$input, ci_level = 0.9, idx = 1L); p90 <- pair_payload(h4$dir, r90$pair_folder)
expect("a changed confidence level reaches both methods", all(vapply(Filter(function(e) e$estimand == "causal_effect", p90$estimates), function(e) abs(e$ci_level - 0.9) < 1e-12, TRUE)))
DBI::dbDisconnect(h4$con)
expect("RStudio lookup returns a path or NA", is.character(rstudio_path()) && length(rstudio_path()) == 1L)
expect("open in RStudio refuses a pair without scripts", grepl("no script", err_of(open_in_rstudio(h3$dir, "P99_none"))))
pd_v <- file.path(h3$dir, "03_pairs", base$pair_folder)
expect("check files: a new pair folder holds VERIFY_IN_R.R, a README and an .Rproj", all(file.exists(file.path(pd_v, c("VERIFY_IN_R.R", "README_RERUN.md", "MR_Studio_pair.Rproj")))))
expect("check script: base R only, no setwd and no reference to the studies folder", {tx <- readLines(file.path(pd_v, "VERIFY_IN_R.R")); !any(grepl("^\\s*setwd\\(", tx)) && !any(grepl("mrgui|studio_core|contracts", tx))})
tab_md5 <- function(d) unname(tools::md5sum(list.files(file.path(d, "04_tables"), full.names = TRUE)))
md5_before <- tab_md5(pd_v)
run_verify <- function(dir, from = tempdir()) {
  old <- setwd(from); on.exit(setwd(old)); lib_old <- Sys.getenv("R_LIBS", unset = NA); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)); rh_old <- Sys.getenv("RHOME", unset = NA); Sys.setenv(RHOME = R.home())
  on.exit(if (is.na(lib_old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = lib_old), add = TRUE)
  on.exit(if (is.na(rh_old)) Sys.unsetenv("RHOME") else Sys.setenv(RHOME = rh_old), add = TRUE)
  suppressWarnings(system2(default_rscript(), c("--vanilla", shQuote(file.path(dir, "VERIFY_IN_R.R"))), stdout = TRUE, stderr = TRUE))
}
vo <- run_verify(pd_v)
expect("check script: started from another folder, it finds the pair folder and reports that every number matches", any(grepl("ALL [0-9]+ NUMBERS MATCH", vo)))
expect("check script: the result is saved in a new run folder and the original results are untouched", {rf <- list.files(file.path(pd_v, "09_verification"), pattern = "^run_", full.names = TRUE); length(rf) == 1L && file.exists(file.path(rf, "verification_result.txt")) && file.exists(file.path(rf, "04_tables", "ivw_mre_estimates.csv")) && identical(tab_md5(pd_v), md5_before)})
src_old <- setwd(tempdir()); src_res <- tryCatch(suppressMessages(utils::capture.output(src_v <- source(file.path(pd_v, "VERIFY_IN_R.R"), echo = FALSE))), error = function(e) conditionMessage(e)); src_wd <- getwd(); setwd(src_old)
expect("check script: the Source button route (source()) works from another folder, matches, and leaves the working folder as it was", is.list(src_v$value) && isTRUE(src_v$value$match) && identical(normalizePath(src_wd), normalizePath(tempdir())))
expect("check script: the headline table shows the app estimate next to this run", any(grepl("MR_Studio", vo)) && any(grepl("This_run", vo)))
# a changed saved result must be reported
pd_alt <- file.path(tempfile("alt-"), "pair"); dir.create(dirname(pd_alt)); invisible(file.copy(pd_v, dirname(pd_alt), recursive = TRUE)); pd_alt <- file.path(dirname(pd_alt), basename(pd_v)); unlink(file.path(pd_alt, "09_verification"), recursive = TRUE)
ef <- file.path(pd_alt, "04_tables", "ivw_mre_estimates.csv"); et <- utils::read.csv(ef, stringsAsFactors = FALSE); et$estimate[1] <- et$estimate[1] * 1.001; utils::write.csv(et, ef, row.names = FALSE)
vo2 <- run_verify(pd_alt)
expect("check script: a changed saved number is reported as a difference and names the file", any(grepl("DIFFERENCES FOUND", vo2)) && any(grepl("ivw_mre_estimates.csv", vo2)))
# an older pair folder (made before the check files existed) is upgraded when it is opened
unlink(file.path(pd_v, c("VERIFY_IN_R.R", "README_RERUN.md", "MR_Studio_pair.Rproj")))
vp <- verify_script_path(h3$dir, base$pair_folder)
expect("check files: an older pair folder gets them when opened, and the path stays inside the pair folder", file.exists(vp$script) && startsWith(vp$script, vp$pair) && identical(basename(vp$script), "VERIFY_IN_R.R"))
expect("check script: a pair folder outside the studies folder is refused", grepl("Only scripts", err_of(verify_script_path(h3$dir, base$pair_folder, root = file.path(tempdir(), "other_root")))))
# a missing package is explained with the exact install lines
pd_np <- file.path(tempfile("np-"), basename(pd_v)); dir.create(dirname(pd_np)); invisible(file.copy(pd_v, dirname(pd_np), recursive = TRUE))
sf <- list.files(file.path(pd_np, "02_scripts"), pattern = "^01_", full.names = TRUE); sx <- readLines(sf); sx <- sub("^# Package  : TwoSampleMR", "# Package  : NoSuchPackageXyz", sx); writeLines(sx, sf)
vo3 <- run_verify(pd_np)
expect("check script: a missing package gets the install lines, not an obscure error", any(grepl("remotes::install_github", vo3)) && any(grepl("NoSuchPackageXyz", vo3)))
expect("customise panel schema comes from the adapters", all(c("label", "hint", "min", "max", "default", "type") %in% names(param_schemas()$ivw_mre$ci_level)) && identical(names(param_schemas()$ivw_mre), c("ci_level", "ivw_model", "min_f")) && identical(names(param_schemas()$egger), c("ci_level", "min_f")) && identical(unlist(param_schemas()$ivw_mre$ivw_model$values), c("mre_floor", "mre", "fixed")))
DBI::dbDisconnect(h3$con)

# ---- data import ----------------------------------------------------------------------------------------------------------------
set.seed(1); ni <- 3000
g <- data.frame(MarkerName = paste0("rs", 100000 + seq_len(ni)), Chromosome = 1, BP_pos = 1e6 + seq_len(ni) * 100, Tested_Allele = sample(c("A", "C"), ni, TRUE), Other_Allele = sample(c("G", "T"), ni, TRUE),
                Frq = runif(ni, .05, .95), Effect = rnorm(ni, 0, .05), StdErr = runif(ni, .01, .03), `P-value` = runif(ni), Neff = 1e5, check.names = FALSE)
g$Effect <- sign(g$Effect) * stats::qnorm(1 - g[["P-value"]] / 2) * g$StdErr   # Round 116: effect, SE and P agree (the import now refuses files where they do not); the P values are unchanged
fi <- tempfile(fileext = ".tsv"); utils::write.table(g, fi, sep = "\t", quote = FALSE, row.names = FALSE)
hd <- import_read_head(fi, "bolt.tsv"); sg <- import_suggest(hd$columns, hd$rows); mp <- lapply(sg, `[[`, "column")
expect("import: headings in another spelling and order are all recognised", all(c("snp", "chr", "pos", "ea", "oa", "eaf", "beta", "se", "p", "n") %in% names(mp)) && identical(mp$p, "P-value") && identical(mp$beta, "Effect"))
g2 <- g; names(g2)[names(g2) == "StdErr"] <- "Stderrr"; fz <- tempfile(fileext = ".csv"); utils::write.csv(g2[, c(5:1, 6:10)], fz, row.names = FALSE)
h2i <- import_read_head(fz); s2 <- import_suggest(h2i$columns, h2i$rows)
expect("import: a misspelled heading gets a medium-confidence suggestion, and column order does not matter", identical(s2$se$column, "Stderrr") && identical(s2$se$confidence, "medium") && identical(s2$snp$column, "MarkerName"))
expect("import: the separator is detected (tab and comma)", identical(hd$sep, "\t") && identical(h2i$sep, ","))
fl <- list(frq = "eaf", scope = "selected", scale = "beta", n = "")
v <- import_validate(fi, hd$sep, hd$columns, mp, fl)
expect("import: a clean file passes with its counts", v$ok && v$stats$rows == ni && v$stats$kept == ni)
vb1 <- import_validate(fi, hd$sep, hd$columns, mp, c(fl, list(kind = "binary", ncase = "1200", ncontrol = "")))
vb2 <- import_validate(fi, hd$sep, hd$columns, mp, c(fl, list(kind = "binary")))
vb3 <- import_validate(fi, hd$sep, hd$columns, mp, c(fl, list(kind = "binary", ncase = "1200", ncontrol = "3400")))
expect("import: a binary trait needs both case counts as whole numbers, and says what is lost without them", !vb1$ok && vb2$ok && any(grepl("cases and controls", vb2$warnings, fixed = TRUE)) && vb3$ok && !any(grepl("cases and controls", vb3$warnings, fixed = TRUE)))
mpx <- mp; mpx$se <- NULL; mpx$p <- NULL; vx <- import_validate(fi, hd$sep, hd$columns, mpx, fl)   # Round 77: with a P value the SE is derived
expect("import: a missing required column (SE, with no P value to derive it from) blocks the import and names it", !vx$ok && any(grepl("standard error", vx$errors, ignore.case = TRUE)))
fm <- tempfile(fileext = ".tsv"); gm <- g; gm$Frq <- pmin(gm$Frq, 0.5); utils::write.table(gm, fm, sep = "\t", quote = FALSE, row.names = FALSE)
vm <- import_validate(fm, hd$sep, hd$columns, mp, list(frq = "eaf", scope = "selected", scale = "beta", n = ""))
expect("import: frequencies that look like MAF are flagged when the user says they are effect allele frequencies", any(grepl("minor allele frequency", vm$warnings)))
f_or <- tempfile(fileext = ".csv"); writeLines(c("SNP,A1,A2,OR,SE,P", "rs1,A,G,1.1,0.02,0.01", "rs2,C,T,-0.2,0.02,0.2", "rs3,A,C,0.9,0.03,0.4"), f_or)
h_or <- import_read_head(f_or, "or.csv"); mp_or <- lapply(import_suggest(h_or$columns, h_or$rows), `[[`, "column")
v_or <- import_validate(f_or, h_or$sep, h_or$columns, mp_or, list(frq = "none", scope = "selected", scale = "or", n = ""))
expect("import: odds ratios that are zero or negative are refused with a hint about log odds", !v_or$ok && any(grepl("log odds", v_or$errors)))
f_pal <- tempfile(fileext = ".csv"); writeLines(c("rsid,effect_allele,other_allele,beta,se", "rs1,A,T,0.1,0.02", "rs2,C,G,0.2,0.02", "rs3,A,G,0.1,0.03"), f_pal)
h_pal <- import_read_head(f_pal, "pal.csv"); mp_pal <- lapply(import_suggest(h_pal$columns, h_pal$rows), `[[`, "column")
v_pal <- import_validate(f_pal, h_pal$sep, h_pal$columns, mp_pal, list(frq = "none", scope = "selected", scale = "beta", n = ""))
expect("import: palindromic variants without a frequency column are reported", v_pal$ok && any(grepl("2 palindromic variants", v_pal$warnings)))
set.seed(5); f_un <- tempfile(fileext = ".csv"); writeLines(c("a,b,c,d,e", paste("rs", 1000 + 1:20, ",A,G,", round(runif(20, 0.005, 0.02), 4), ",", signif(runif(20, 0.2, 0.9), 3), sep = "")), f_un)
h_un <- import_read_head(f_un, "un.csv"); sg_un <- import_suggest(h_un$columns, h_un$rows)
expect("import: a column of small standard errors is not guessed to be the P value", !identical(sg_un$p$column, "d"))
expect("import: Z scores are refused without a Z score column, the sample size and a frequency (Round 77: accepted with them)", !import_validate(fi, hd$sep, hd$columns, mp, list(frq = "eaf", scope = "selected", scale = "z", n = ""))$ok)
fx_ <- tempfile(fileext = ".txt"); utils::write.table(data.frame(FID = 1, IID = 2, PHENO = 1, rs1 = 0, rs2 = 1), fx_, quote = FALSE, row.names = FALSE)
expect("import: individual-level data is refused before anything is read", grepl("individual-level", err_of(import_read_head(fx_))))
expect("import: VCF and zip files are refused with a clear message", { m <- err_of(import_read_head(fi, "x.vcf.gz")); grepl("not supported here", m) && grepl("Excel", m) && grepl("GWAS-VCF files have their own import", m) })
rec <- import_save(fi, "bolt.tsv", hd$sep, hd$columns, mp, list(name = "Import test", role = "exposure", frq = "eaf", scale = "beta", scope = "selected", n = ""))
sd <- file.path(library_dir(), "Import test")
expect("import: standard copy and recipe are saved, with the checksum of the original", file.exists(file.path(sd, "standardised.parquet")) && !file.exists(file.path(sd, "standardised.csv")) && identical(rec$original$sha256, sha256_file(fi)) && identical(rec$usable_in_runs, TRUE) && identical(rec$usable_as_exposure, FALSE))
expect("import: the original file is unchanged", identical(sha256_file(fi), rec$original$sha256))
expect("import: saving the same name twice is refused", grepl("already exists", err_of(import_save(fi, "bolt.tsv", hd$sep, hd$columns, mp, list(name = "Import test", frq = "eaf", scale = "beta", scope = "selected", n = "")))))
expect("import: the library lists the dataset", length(library_list()) == 1L && identical(library_list()[[1]]$trait, "Import test"))
std <- lib_table_read(sd, "standardised"); expect("import: the standard copy has the standard columns", all(c("snp", "ea", "oa", "beta", "se") %in% names(std)) && nrow(std) == ni)
# Round 35: library tables are Parquet; a dataset saved before as CSV is converted on first read, exactly, and the CSV removed.
lt <- file.path(tempdir(), "r35_libtable"); dir.create(lt, showWarnings = FALSE)
d35 <- data.frame(snp = c("rs1", "rs2", "rs3"), chr = c("1", "X", "22"), ea = c("A", "G", ""), oa = c("C", "T", "A"), beta = c(0.1234567890123456, -2e-17, NA), se = c(0.01, 0.02, 0.03), n = c(1000L, 2000L, NA), stringsAsFactors = FALSE)
utils::write.csv(d35, file.path(lt, "standardised.csv"), row.names = FALSE, na = "")
c35 <- utils::read.csv(file.path(lt, "standardised.csv"), stringsAsFactors = FALSE, colClasses = c(snp = "character", chr = "character", ea = "character", oa = "character"))
r35 <- lib_table_read(lt, "standardised")
expect("library: an old CSV table is read as before and converted to Parquet", isTRUE(all.equal(r35, c35, check.attributes = FALSE)) && file.exists(file.path(lt, "standardised.parquet")) && !file.exists(file.path(lt, "standardised.csv")))
expect("library: the converted table reads back identical, with character columns kept as text", isTRUE(all.equal(lib_table_read(lt, "standardised"), r35, check.attributes = FALSE)) && is.character(r35$chr) && identical(r35$ea[3], ""))
lib_table_write(d35, lt, "exact"); e35 <- lib_table_read(lt, "exact")
expect("library: Parquet keeps every number exactly (no rounding to 15 digits)", identical(e35$beta[1], 0.1234567890123456) && identical(e35$beta[2], -2e-17) && is.na(e35$beta[3]) && is.na(e35$n[3]))
expect("library: a missing table gives a clear message", grepl("is not in the Data library any more", tryCatch(lib_table_read(lt, "none"), error = conditionMessage)))
unlink(lt, recursive = TRUE)
template_save("Lab layout", hd$fingerprint, mp, list(role = "exposure"))
expect("template: the same headings propose the template, a different layout does not", identical(template_match(hd$fingerprint)$name, "Lab layout") && is.null(template_match(c("a", "b", "c"))))
expect("template: a near-identical set of headings still matches", !is.null(template_match(c(hd$fingerprint[-1], "extra"))) == (length(hd$fingerprint) / (length(hd$fingerprint) + 1) >= 0.8))
template_delete("Lab layout"); expect("template: deleting removes it", length(template_list()) == 0L)

# ---- the page and the Shiny server ---------------------------------------------------------------------------------------
html <- as.character(mr_ui_for(args_dir)(NULL))
expect("page: has the root element, the script and the footer the smoke test looks for", grepl('id="root"', html, fixed = TRUE) && grepl("MR GUI engine prototype", html, fixed = TRUE) && grepl('id="hello"', html, fixed = TRUE))
expect("page: no external script, only the font stylesheet is remote", !grepl("<script[^>]+src=\"https?://", html))
options(mrgui.engine_dir = args_dir)   # Round 83: background jobs load the engine from here
shiny::testServer(mr_server(args_dir), {
  session$setInputs(act = list(t = "init", nonce = 1))
  session$setInputs(act = list(t = "study_create", name = "", aim = "", kind = "basic", nonce = 2))
  expect("server: a blank study name does not crash and creates nothing", is.null(rv$h))
  session$setInputs(act = list(t = "study_create", name = "Server study", aim = "a", kind = "basic", prereg = FALSE, nonce = 3))
  expect("server: creating a study sets the current study", !is.null(rv$h) && grepl("Server study$", rv$h$dir))
  # Round 83: runs and reanalyses are background jobs; the test waits for them as the app does (passing on their messages)
  bg_wait <- function(n = 3000L) for (k in seq_len(n)) { later::run_now(0.1); if (!length(bg$jobs)) break }
  session$setInputs(act = list(t = "run_pair", i = 0, ex = "expA", out = "outB", methods = list("ivw_mre", "egger"), ci = 0.9, nonce = 4)); bg_wait()
  pp <- ui_state_get(rv$h$con, "pairs")
  expect("server: a pair run is recorded in the study database with its labels and folder", length(pp) == 1L && pp[[1]]$ex == "expA" && grepl("^P01_", pp[[1]]$folder))
  session$setInputs(act = list(t = "run_pair", i = 1, ex = "expB", out = "outB", methods = list("ivw_mre"), ci = 0.95, nonce = 5)); bg_wait()
  pf <- studio_pair_folders(rv$h$dir)
  expect("server: a second pair gets its own folder", length(pf) == 2L && grepl("^P02_", pf[2]))
  session$setInputs(act = list(t = "run_pair", i = 0, ex = "expA", out = "outB", methods = list("ivw_mre", "egger"), ci = 0.9, nonce = 6)); bg_wait()
  expect("server: rerunning a pair with the same settings reuses its folder", length(studio_pair_folders(rv$h$dir)) == 2L && length(ui_state_get(rv$h$con, "pairs")) == 2L)
  # Round 75f: the engine works through the queue itself (the window used to ask for each pair, so a locked screen stopped the run)
  pump <- function(n = 3000L) for (k in seq_len(n)) { later::run_now(0.1); if (is.null(rq$pairs) && !length(bg$jobs)) break }
  q2 <- list(list(i = 2, ex = "expA", out = "outA", methods = list("ivw_mre"), ci = 0.95), list(i = 3, ex = "expB", out = "outA", methods = list("ivw_mre"), ci = 0.95))
  session$setInputs(act = list(t = "run_all", pairs = q2, total = 4L, study = "Server study", nonce = 7)); pump()
  expect("Round 75f: a queued run finishes every pair by itself, with no request from the window between pairs", is.null(rq$pairs) && length(studio_pair_folders(rv$h$dir)) == 4L && rq$ok == 2L)
  q3 <- list(list(i = 4, ex = "expA", out = "outC", methods = list("ivw_mre"), ci = 0.95), list(i = 5, ex = "expB", out = "outC", methods = list("ivw_mre"), ci = 0.95))
  session$setInputs(act = list(t = "run_all", pairs = q3, total = 6L, nonce = 8)); session$setInputs(act = list(t = "run_pause", on = TRUE, nonce = 9)); pump(20L)
  n_paused <- length(studio_pair_folders(rv$h$dir))
  session$setInputs(act = list(t = "run_pause", on = FALSE, nonce = 10)); later::run_now(0.2)
  session$setInputs(act = list(t = "run_stop", nonce = 11)); pump()
  expect("Round 75f: Pause holds the queue between pairs, Resume continues it, and Stop ends it after the pair that is running",
         n_paused == 4L && is.null(rq$pairs) && length(studio_pair_folders(rv$h$dir)) == 5L)
  # Round 75g: a mediation step (exposure -> mediator) is rebuilt from its saved record; its plain labels name the mediator as the outcome,
  # which is not an outcome dataset (test 3: "TG was imported as an exposure only" in instrument review and the outlier analysis)
  med <- list(role = "xm", m = "expC", x = "expA", ms = c("expC", "expD"), y = "outA"); mi <- mediation_pair_input(med)
  r7 <- studio_run(rv$h, mi$exposure_label, mi$outcome_label, mi$input, c("ivw_mre", "egger"), idx = 6L, params = list(ci_level = 0.95))
  ui_state_set(rv$h$con, "pairs", c(ui_state_get(rv$h$con, "pairs") %||% list(), list(list(ex = "expA", out = "expC", med = med, folder = r7$pair_folder))))
  a7 <- list(folder = r7$pair_folder, ex = "expA", out = "expC", pthr = 5e-8)
  plain <- err_of(instrument_table("expA", "expC")); it7 <- instrument_table("expA", "expC", inp = pair_inp(a7))
  n_before <- length(studio_pair_folders(rv$h$dir))
  session$setInputs(act = list(t = "run_sens", folder = r7$pair_folder, ex = "expA", out = "expC", pthr = 5e-8, remove = list(it7$id[1]), why = "chosen by you", methods = list("ivw_mre", "egger"), nonce = 12)); bg_wait()
  expect("Round 75g: instrument review and sensitivity reruns of a mediation step use its own datasets (its plain labels cannot build it)",
         !is.na(plain) && nrow(it7) == sum(mi$input$data$mr_keep) && length(studio_pair_folders(rv$h$dir)) == n_before + 1L)
})
# ---- imported datasets in a run: harmonisation, ledger, refusals ----
set.seed(1); kk <- 60; snps <- sprintf("rs%d", 1000 + 1:kk); eaa <- sample(c("A", "C", "G", "T"), kk, TRUE); cmp <- c(A = "T", T = "A", C = "G", G = "C")
oaa <- vapply(eaa, function(x) sample(setdiff(c("A", "C", "G", "T"), x), 1), ""); bxx <- runif(kk, .05, .15) * sample(c(-1, 1), kk, TRUE); sxx <- runif(kk, .01, .015)
efq <- round(runif(kk, .1, .9), 3); byy <- 0.3 * bxx + rnorm(kk, 0, .01); syy <- runif(kk, .01, .02)
exd <- data.frame(snp = snps, ea = eaa, oa = oaa, eaf = efq, beta = bxx, se = sxx, p = 2 * pnorm(-abs(bxx / sxx)), n = 100000)
oud <- data.frame(snp = snps, ea = eaa, oa = oaa, eaf = efq, beta = byy, se = syy, p = 2 * pnorm(-abs(byy / syy)), n = 200000, stringsAsFactors = FALSE)
swr <- 1:10; tt <- oud$ea[swr]; oud$ea[swr] <- oud$oa[swr]; oud$oa[swr] <- tt; oud$beta[swr] <- -oud$beta[swr]; oud$eaf[swr] <- 1 - oud$eaf[swr]
palx <- (eaa == "A" & oaa == "T") | (eaa == "T" & oaa == "A") | (eaa == "C" & oaa == "G") | (eaa == "G" & oaa == "C")
str5 <- which(!palx & seq_len(kk) > 10)[1:5]; oud$ea[str5] <- cmp[oud$ea[str5]]; oud$oa[str5] <- cmp[oud$oa[str5]]
oud <- oud[-(55:58), ][sample(kk - 4), ]
fxx <- tempfile(fileext = ".csv"); foo <- tempfile(fileext = ".csv"); utils::write.csv(exd, fxx, row.names = FALSE); utils::write.csv(oud, foo, row.names = FALSE)
mpl <- list(snp = "snp", ea = "ea", oa = "oa", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "n")
fct <- function(nm, role, ind, ea_ok = "yes") list(name = nm, role = role, kind = "continuous", scale = "beta", ea_ok = ea_ok, frq = "eaf", build = "37", ancestry = "EUR", n = "", scope = "selected", sex = "both", ukb = FALSE, independent = ind)
invisible(import_save(fxx, "ex.csv", ",", names(exd), mpl, fct("Trait X", "exposure", "yes")))
invisible(import_save(foo, "out.csv", ",", names(exd), mpl, fct("Trait Y", "outcome", "no")))
invisible(import_save(fxx, "ex2.csv", ",", names(exd), mpl, fct("Trait X2", "exposure", "no")))
expect("library catalogue lists only usable datasets by role", identical(vapply(library_catalogue()$exposures, `[[`, "", "id"), "lib:Trait X") && identical(vapply(library_catalogue()$outcomes, `[[`, "", "id"), "lib:Trait Y"))
lp <- pair_input("lib:Trait X", "lib:Trait Y", pthr = 1e-4); led <- lp$ledger; ld <- lp$input$data
expect("harmonisation ledger: 4 instruments missing in the outcome, every other one kept, flipped or dropped with a reason", led$missing_in_outcome == 4 && led$kept + led$dropped_palindromic + led$dropped_mismatch == led$in_outcome && led$flipped >= 10 && !lp$simulated)
expect("harmonised effects point the same way as the truth after allele alignment", mean(sign(ld$beta_x[ld$mr_keep]) == sign(ld$beta_y[ld$mr_keep])) > 0.9)
expect("an exposure that is not marked independent is refused with the reason", grepl("set to be clumped on this computer", tryCatch(pair_input("lib:Trait X2", "lib:Trait Y", 1e-4), error = conditionMessage)))
expect("a simulated and an imported trait cannot be paired", grepl("cannot be paired", tryCatch(pair_input("expA", "lib:Trait Y"), error = conditionMessage)))
expect("an exposure with no variant under the threshold is refused", grepl("Fewer than 2 variants", tryCatch(pair_input("lib:Trait X", "lib:Trait Y", 1e-300), error = conditionMessage)))
hl <- studio_new("Imported run"); rl <- studio_run(hl, lp$exposure_label, lp$outcome_label, lp$input, c("ivw_mre", "egger"), idx = 1L)
pll <- pair_payload(hl$dir, rl$pair_folder)
expect("an imported pair runs through both methods with an identical replay check", identical(pll$replay$status, "identical") && length(pll$estimates) == 3L && all(vapply(pll$estimates, function(e) e$n_ivs_used == led$kept, TRUE)))
ivw_l <- suppressWarnings(TwoSampleMR::mr_ivw_mre(ld$beta_x[ld$mr_keep], ld$beta_y[ld$mr_keep], ld$se_x[ld$mr_keep], ld$se_y[ld$mr_keep], TwoSampleMR::default_parameters()))
expect("the imported IVW estimate equals TwoSampleMR on the harmonised table", abs(pll$estimates[[1]]$estimate - ivw_l$b) < 1e-9)
# ---- Round 9: publication package from an imported pair ----
ui_state_set(hl$con, "pairs", list(list(ex = "lib:Trait X", out = "lib:Trait Y", exName = lp$exposure_label, outName = lp$outcome_label, folder = rl$pair_folder, methods = as.list(c("ivw_mre", "egger")), ci = 0.95, pthr = 1e-4, simulated = FALSE, ledger = lp$ledger, anc_x = "EUR", anc_y = "EUR")))
pk <- build_package(hl, c("scripts", "report", "figs", "tables", "text", "refs", "capsule"), 140)
pkd <- pk$dir; zl <- function(f) utils::unzip(file.path(pkd, f), list = TRUE)$Name
expect("package: every promised file exists", all(file.exists(file.path(pkd, c("report.docx", "report.html", "supplement_tables.xlsx", "draft_methods_results_limitations.docx", "references.bib", "references.ris", "reproducibility_capsule.zip", "README.txt", "figures/P1_forest.pdf", "figures/P1_scatter.pdf")))))
expect("package: the Word, Excel and zip files are valid archives", all(c("word/document.xml", "word/styles.xml") %in% zl("report.docx")) && "xl/worksheets/sheet1.xml" %in% zl("supplement_tables.xlsx") && "SESSION.txt" %in% zl("reproducibility_capsule.zip") && any(grepl("02_scripts/00_run_all.R$", zl("reproducibility_capsule.zip"))))
expect("package: the CRC-32 of 123456789 is the standard check value and a zip entry round-trips byte for byte", identical(crc32_raw(charToRaw("123456789")), -873187034L) && { zf <- tempfile(fileext = ".zip"); pay <- as.raw(c(0:255, 255:0)); zip_write(zf, list(`a/b.bin` = pay)); ex <- tempfile(); utils::unzip(zf, exdir = ex); identical(readBin(file.path(ex, "a", "b.bin"), "raw", 600L), pay) })
ivw1 <- Filter(function(e) e$method == "ivw_mre", pll$estimates)[[1]]; htm <- paste(readLines(file.path(pkd, "report.html"), warn = FALSE), collapse = "\n")
expect("package: the report quotes the saved IVW estimate and the harmonisation ledger", grepl(sprintf("beta = %.3f", ivw1$estimate), htm, fixed = TRUE) && grepl(sprintf("%d instruments were used", led$kept), htm, fixed = TRUE) && grepl(sprintf("%d were absent from the outcome file", led$missing_in_outcome), htm, fixed = TRUE))
expect("package: an imported pair has no simulated warning and says clumping was not done by the app", !grepl("SIMULATED DATA", htm, fixed = TRUE) && grepl("did not perform clumping", htm, fixed = TRUE))
bib <- paste(readLines(file.path(pkd, "references.bib"), warn = FALSE), collapse = "\n")
expect("package: references are complete and every citation in the text is listed", all(vapply(c("Hemani2018", "Burgess2013", "Bowden2015", "Burgess2023", "Skrivankova2021"), grepl, TRUE, x = bib, fixed = TRUE)) && !grepl("Bowden2016|Hartwig2017", bib))
expect("package: limitations name what was not tested", grepl("Sample overlap between the exposure and outcome studies was not tested", htm, fixed = TRUE) && grepl("Steiger directionality test was not run", htm, fixed = TRUE))
# ---- sample overlap: the analyst's declaration is saved with the study and used in the limitations --------------------------------------
ovh <- studio_new("Overlap study")
expect("overlap: nothing saved yet gives an empty answer list", length(overlap_get(ovh)) == 0L)
overlap_set(ovh, "lib:BMI", "lib:CHD", "some", 35, "  both use UK Biobank\n ")
ov1 <- overlap_get(ovh)[[overlap_key("lib:BMI", "lib:CHD")]]
expect("overlap: answer, percentage and note are saved, the note is cleaned", identical(ov1$answer, "some") && ov1$pct == 35 && identical(ov1$note, "both use UK Biobank"))
expect("overlap: a readable file is written and registered in the manifest", file.exists(file.path(ovh$dir, "01_study_plan", "sample_overlap.json")) && any(grepl("sample_overlap", utils::read.csv(file.path(ovh$dir, "MANIFEST.csv"), stringsAsFactors = FALSE)$role)))
expect("overlap: the answer survives closing and opening the study", {DBI::dbDisconnect(ovh$con); ovh <- studio_open(basename(ovh$dir)); identical(overlap_get(ovh)[[overlap_key("lib:BMI", "lib:CHD")]]$answer, "some")})
expect("overlap: an unknown answer value is refused", grepl("Choose one of", err_of(overlap_set(ovh, "lib:A", "lib:B", "maybe"))))
expect("overlap: a share outside 0 to 100 is refused", grepl("between 0 and 100", err_of(overlap_set(ovh, "lib:A", "lib:B", "some", 120))))
overlap_set(ovh, "lib:A", "lib:B", "none", 50, "")
expect("overlap: a share is dropped unless the answer is 'some'", is.null(overlap_get(ovh)[[overlap_key("lib:A", "lib:B")]]$pct))
mkc <- function(ex, out, ov, sim = FALSE) list(simulated = sim, p = list(ex = ex, exName = ex, out = out, outName = out), overlap = ov)
lim0 <- overlap_limitations(list(mkc("A", "B", NULL, sim = TRUE)))
expect("overlap text: simulated traits say their samples do not overlap (Round 102)", length(lim0) == 1L && grepl("do not overlap", lim0, fixed = TRUE) && !grepl("analyst stated", lim0))
lim1 <- overlap_limitations(list(mkc("X", "Y", list(answer = "none", note = "different biobanks"))))
expect("overlap text: 'none' is reported as the analyst's unverified statement", length(lim1) == 1L && grepl("analyst stated", lim1) && grepl("do not share participants", lim1) && grepl("did not verify", lim1) && grepl("different biobanks", lim1))
lim2 <- overlap_limitations(list(mkc("X", "Y", list(answer = "some", pct = 40, note = "UKB"))))
expect("overlap text: 'some' names the share, the bias and that nothing was corrected", grepl("share participants", lim2) && grepl("40%", lim2) && grepl("None of the methods run corrects for it", lim2, fixed = TRUE) && grepl("biases estimates", lim2))   # Round 116 (I-12): wording names the overlap-robust methods
lim3 <- overlap_limitations(list(mkc("X", "Y", NULL), mkc("P", "Q", list(answer = "unknown"))))
expect("overlap text: unanswered and 'I do not know' give the not-tested sentence naming the pairs", length(lim3) == 1L && grepl("was not tested", lim3) && grepl("X and Y", lim3) && grepl("P and Q", lim3))
lim4 <- overlap_limitations(list(mkc("X", "Y", list(answer = "none")), mkc("P", "Q", list(answer = "some"))))
expect("overlap text: pairs with different answers get one sentence per answer", length(lim4) == 2L)
fo <- pair_facts("expA", "outA"); expect("overlap: the pair facts carry the pair ids the answers are keyed by", is.character(fo$ex_id) && is.character(fo$out_id))
DBI::dbDisconnect(ovh$con)
pk2 <- build_package(hl, c("refs"), 140); expect("package: a second build never overwrites the first", !identical(pk2$dir, pkd) && file.exists(file.path(pkd, "report.html")))
expect("package: asking for a package before any result exists is refused", grepl("no saved results", local({ he <- studio_new("Empty report"); on.exit(DBI::dbDisconnect(he$con)); tryCatch(build_package(he, c("refs"), 140), error = conditionMessage) })))
DBI::dbDisconnect(hl$con)
# "the effect size is for the other allele" must swap the labels in the saved copy
swd <- data.frame(snp = c("rs1", "rs2", "rs3"), ea = c("A", "C", "G"), oa = c("G", "T", "A"), beta = c(.1, .2, .3), se = c(.01, .01, .01)); fsw <- tempfile(fileext = ".csv"); utils::write.csv(swd, fsw, row.names = FALSE)
invisible(import_save(fsw, "sw.csv", ",", names(swd), list(snp = "snp", ea = "ea", oa = "oa", beta = "beta", se = "se"), modifyList(fct("Swap test", "outcome", "no", ea_ok = "swap"), list(frq = "none"))))
sd2 <- library_dataset("Swap test")$data
expect("import: answering 'no, the effect is for the other allele' swaps the allele labels", identical(sd2$ea, c("G", "T", "A")) && identical(sd2$oa, c("A", "C", "G")))
# ---- Round 8: weighted median, simple median, weighted mode ----
p8 <- pair_input("expA", "outC"); d8 <- p8$input$data; d8 <- d8[d8$mr_keep, ]
h8 <- studio_new("Robust methods")
r8 <- studio_run(h8, p8$exposure_label, p8$outcome_label, p8$input, c("ivw_mre", "wm", "smed", "mode"), idx = 1L, params = list(ci_level = 0.9, nboot = 300L, phi = 0.5))
pl8 <- pair_payload(h8$dir, r8$pair_folder); by8 <- function(m) Filter(function(e) e$method == m, pl8$estimates)[[1]]
expect("robust methods: all run and the replay check is identical", all(vapply(r8$results, function(x) identical(x$status, "ok"), TRUE)) && identical(pl8$replay$status, "identical"))
tp <- TwoSampleMR::default_parameters(); tp$nboot <- 300; tp$phi <- 0.5
dm <- function(f) f(d8$beta_x, d8$beta_y, d8$se_x, d8$se_y, tp)
expect("weighted and simple median point estimates equal TwoSampleMR", abs(by8("wm")$estimate - dm(TwoSampleMR::mr_weighted_median)$b) < 1e-12 && abs(by8("smed")$estimate - dm(TwoSampleMR::mr_simple_median)$b) < 1e-12)
expect("bootstrap standard errors are close to TwoSampleMR's with another seed", abs(by8("wm")$se / dm(TwoSampleMR::mr_weighted_median)$se - 1) < 0.35)
expect("robust methods use the confidence level and write the bootstrap size", by8("wm")$ci_level == 0.9 && abs((by8("wm")$ci_upper - by8("wm")$ci_lower) / 2 / by8("wm")$se - stats::qnorm(0.95)) < 1e-9 && any(vapply(pl8$diagnostics, function(g) identical(g$name, "bootstrap_replications") && g$value == 300, TRUE)))
expect("phi is read back from the scripts and changes the mode estimate", identical(pair_settings(h8$dir, r8$pair_folder)$phi, 0.5) && identical(pair_settings(h8$dir, r8$pair_folder)$nboot, 300) &&
       abs(by8("mode")$estimate - TwoSampleMR::mr_weighted_mode(d8$beta_x, d8$beta_y, d8$se_x, d8$se_y, modifyList(tp, list(phi = 1)))$b) > 0 &&
       abs(by8("mode")$estimate - TwoSampleMR::mr_weighted_mode(d8$beta_x, d8$beta_y, d8$se_x, d8$se_y, tp)$b) < 0.05)
r8b <- studio_run(h8, p8$exposure_label, p8$outcome_label, p8$input, c("wm"), idx = 1L, params = list(ci_level = 0.9, nboot = 300L, phi = 0.5))
expect("rerunning with the same settings reuses the saved results", isTRUE(r8b$reused))
expect("the parameter schemas of the new methods are complete", identical(names(param_schemas()$wm), c("ci_level", "nboot", "min_f")) && identical(names(param_schemas()$mode), c("ci_level", "nboot", "phi", "min_f")) && identical(names(param_schemas()$smed), c("ci_level", "nboot", "min_f")))
expect("a bad bootstrap size is refused by the adapter", grepl("nboot below minimum 100", tryCatch(studio_run(h8, "A", "B", p8$input, "wm", idx = 2L, params = list(nboot = 5L)), error = conditionMessage)))
ui_state_set(h8$con, "pairs", list(list(ex = "expA", out = "outC", exName = p8$exposure_label, outName = p8$outcome_label, folder = r8$pair_folder, methods = as.list(c("ivw_mre", "wm", "smed", "mode")), ci = 0.9, pthr = 5e-8, simulated = TRUE, ledger = NULL, anc_x = "EUR", anc_y = "EUR")))
pks <- build_package(h8, c("report", "text", "refs"), 89); hs <- paste(readLines(file.path(pks$dir, "report.html"), warn = FALSE), collapse = "\n")
expect("package: simulated data carry a warning in the report and the README", grepl("SIMULATED DATA: not for publication", hs, fixed = TRUE) && pks$simulated && any(grepl("SIMULATED", readLines(file.path(pks$dir, "README.txt")))))
expect("package: the methods text uses the settings of the run (bootstrap size, bandwidth, confidence level)", grepl("300 replications", hs, fixed = TRUE) && grepl("phi = 0.5", hs, fixed = TRUE) && grepl("90% confidence intervals", hs, fixed = TRUE))
expect("package: weighted median, simple median and weighted mode are cited", grepl("Bowden2016", paste(readLines(file.path(pks$dir, "references.bib")), collapse = "\n"), fixed = TRUE) && grepl("Hartwig2017", paste(readLines(file.path(pks$dir, "references.bib")), collapse = "\n"), fixed = TRUE))
DBI::dbDisconnect(h8$con)
# ---- Round 10: simple mode and outlier detectors in the app ----
h10 <- studio_new("Detectors")
r10 <- studio_run(h10, p8$exposure_label, p8$outcome_label, p8$input, c("ivw_mre", "smode", "presso", "radial", "radegger"), idx = 1L,
                  params = list(ci_level = 0.95, nboot = 200L, phi = 0.5, nbdist = 500L, signif = 0.05, alpha = 0.01, weights = "3"))
pl10 <- pair_payload(h10$dir, r10$pair_folder); by10 <- function(m) Filter(function(e) e$method == m, pl10$estimates)[[1]]
expect("detectors: all methods run and replay identically", all(vapply(r10$results, function(x) identical(x$status, "ok"), TRUE)) && identical(pl10$replay$status, "identical"))
sm10 <- pair_settings(h10$dir, r10$pair_folder)
expect("detectors: their settings are read back from the scripts", identical(sm10$nbdist, 500) && identical(sm10$alpha, 0.01) && identical(sm10$weights, "3") && identical(sm10$signif, 0.05))
expect("simple mode equals TwoSampleMR with the same settings (within bootstrap noise of the point estimate)", abs(by10("smode")$estimate - TwoSampleMR::mr_simple_mode(d8$beta_x, d8$beta_y, d8$se_x, d8$se_y, modifyList(TwoSampleMR::default_parameters(), list(nboot = 200, phi = 0.5)))$b) < 1e-9)
rd <- RadialMR::format_radial(d8$beta_x, d8$beta_y, d8$se_x, d8$se_y, d8$variant_id); rv <- suppressWarnings(RadialMR::ivw_radial(rd, 0.01, 3, 1e-4, FALSE))
expect("radial IVW estimate equals RadialMR called directly", abs(by10("radial")$estimate - rv$coef[1, 1]) < 1e-12 && abs(by10("radial")$se - rv$coef[1, 2]) < 1e-12)
expect("detectors write the flagged variants as a list the screen can read", any(vapply(pl10$diagnostics, function(g) g$method == "presso" && g$name == "presso_outliers", TRUE)) && any(vapply(pl10$diagnostics, function(g) g$method == "radial" && g$name == "radial_outliers", TRUE)))

# ---- Round 15: Steiger directionality (diagnostic-only method) ----
h15 <- studio_new("Steiger")
r15 <- studio_run(h15, p8$exposure_label, p8$outcome_label, p8$input, c("ivw_mre", "steiger"), idx = 1L, params = list(ci_level = 0.95, r_xxo = 0.9))
pl15 <- pair_payload(h15$dir, r15$pair_folder); sg <- function(n) Filter(function(g) g$method == "steiger" && g$name == n, pl15$diagnostics)[[1]]
expect("steiger: runs next to IVW and replays identically", all(vapply(r15$results, function(x) identical(x$status, "ok"), TRUE)) && identical(pl15$replay$status, "identical"))
expect("steiger: gives diagnostics and no estimate", !any(vapply(pl15$estimates, function(e) e$method == "steiger", TRUE)) && length(Filter(function(g) g$method == "steiger", pl15$diagnostics)) == 8L)
st15 <- TwoSampleMR::mr_steiger(rep(NA_real_, nrow(d8)), rep(NA_real_, nrow(d8)), d8$n_x, d8$n_y, TwoSampleMR::get_r_from_bsen(d8$beta_x, d8$se_x, d8$n_x), TwoSampleMR::get_r_from_bsen(d8$beta_y, d8$se_y, d8$n_y), r_xxo = 0.9, r_yyo = 1)
expect("steiger: numbers equal TwoSampleMR::mr_steiger called directly", abs(sg("steiger_r2_exposure")$value - st15$r2_exp) < 1e-12 && abs(sg("steiger_r2_outcome")$value - st15$r2_out) < 1e-12 && abs(sg("steiger_direction_adjusted")$p - st15$steiger_test_adj) <= 1e-12 * max(1, st15$steiger_test_adj) + 1e-300)
expect("steiger: the setting is read back from the script", identical(pair_settings(h15$dir, r15$pair_folder)$r_xxo, 0.9))
res15 <- tryCatch(pair_results(h15$dir, r15$pair_folder), error = function(e) NULL)
expect("steiger: the results table skips it", !is.null(res15) && !any(grepl("Steiger", res15$Method)))
expect("steiger: refused for a binary outcome", inherits(tryCatch(studio_run(h15, p8$exposure_label, p8$outcome_label, modifyList(p8$input, list(outcome_scale = "log_or")), "steiger", idx = 2L), error = function(e) e), "error"))
expect("steiger: is listed as a method with a schema", "steiger" %in% METHOD_CHOICES && identical(names(param_schemas()$steiger), c("r_xxo", "r_yyo", "min_f")))
expect("steiger: pair facts say sample sizes are present", isTRUE(pair_facts("expA", "outA")$has_n))
ui_state_set(h15$con, "pairs", list(list(ex = "expA", out = "outA", exName = p8$exposure_label, outName = p8$outcome_label, folder = r15$pair_folder, methods = as.list(c("ivw_mre", "steiger")), ci = 0.95, pthr = 5e-8, simulated = TRUE)))
pk15 <- build_package(h15, c("scripts", "report", "text", "refs"), 140)
htm15 <- paste(readLines(file.path(pk15$dir, "report.html"), warn = FALSE), collapse = "\n"); bib15 <- paste(readLines(file.path(pk15$dir, "references.bib"), warn = FALSE), collapse = "\n")
expect("steiger: the report describes the test, quotes its numbers and cites Hemani 2017", grepl("Steiger directionality test, run together with the IVW analysis, compared", htm15, fixed = TRUE) && grepl(sprintf("explained %s of the variance in", .fnum(sg("steiger_r2_exposure")$value, 3)), htm15, fixed = TRUE) && grepl("Hemani2017", bib15, fixed = TRUE))
expect("steiger: the limitations no longer say directionality was not tested", !grepl("Steiger directionality test was not run", htm15, fixed = TRUE) && grepl("does not exclude confounding or reverse causation", htm15, fixed = TRUE))
# ---- Round 16: Steiger as part of IVW, with binary traits (liability scale) ----
expect("steiger16: pair facts report readiness for a continuous pair", identical(pair_facts("expA", "outA")$steiger$why, "") && !pair_facts("expA", "outA")$steiger$bin_y && identical(pair_facts("expA", "outA")$scale_x, "beta"))
pb <- p8; pb$input$outcome_scale <- "log_or"; pb$input$data$eaf_y <- 0.3; pb$binary <- list(x = NULL, y = list(ncase = 25000, ncontrol = 75000))
expect("steiger16: a continuous pair keeps its analysis file unchanged", identical(names(steiger_input(p8, list(y = 0.05))$data), names(p8$input$data)))
sib <- steiger_input(pb, list(y = 0.05))
expect("steiger16: a binary outcome gets case, control and prevalence columns", all(c("ncase_y", "ncontrol_y", "prevalence_y") %in% names(sib$data)) && all(sib$data$prevalence_y == 0.05) && !("ncase_x" %in% names(sib$data)))
rd16 <- steiger_readiness(pb)
expect("steiger16: readiness of a binary outcome does not depend on the prevalence yet", identical(rd16$why, "") && isTRUE(rd16$bin_y) && !isTRUE(rd16$bin_x))
pbn <- pb; pbn$binary$y$ncase <- NA_real_
expect("steiger16: a binary outcome without case counts is not possible, with a clear reason", grepl("cases and controls", steiger_readiness(pbn)$why, fixed = TRUE))
h16 <- studio_new("Steiger binary")
expect("steiger16: refused without a prevalence", grepl("prevalence", conditionMessage(tryCatch(studio_run(h16, p8$exposure_label, "Binary outcome", pb$input, c("ivw_mre", "steiger"), idx = 1L, steiger_in = steiger_input(pb, list())), error = function(e) e)), fixed = TRUE))
r16 <- studio_run(h16, p8$exposure_label, "Binary outcome", pb$input, c("ivw_mre", "steiger"), idx = 1L, steiger_in = sib)
pl16 <- pair_payload(h16$dir, r16$pair_folder); sg16 <- function(n) Filter(function(g) g$method == "steiger" && g$name == n, pl16$diagnostics)[[1]]
d16 <- sib$data[sib$data$mr_keep, ]
st16 <- TwoSampleMR::mr_steiger(rep(NA_real_, nrow(d16)), rep(NA_real_, nrow(d16)), d16$n_x, rep(1e5, nrow(d16)), TwoSampleMR::get_r_from_bsen(d16$beta_x, d16$se_x, d16$n_x),
          TwoSampleMR::get_r_from_lor(d16$beta_y, d16$eaf_y, 25000, 75000, 0.05, model = "logit", correction = FALSE), 1, 1)
expect("steiger16: binary run replays identically and equals TwoSampleMR called directly", identical(pl16$replay$status, "identical") && abs(sg16("steiger_r2_outcome")$value - st16$r2_out) < 1e-12 && sg16("steiger_outcome_binary")$value == 1)
expect("steiger16: IVW's own analysis file has no Steiger columns", !any(c("ncase_y", "prevalence_y") %in% names(utils::read.csv(file.path(h16$dir, "03_pairs", r16$pair_folder, "01_data", "analysis_data_ivw_mre.csv")))))
ui_state_set(h16$con, "pairs", list(list(ex = "expA", out = "outC", exName = p8$exposure_label, outName = "Binary outcome", folder = r16$pair_folder, methods = as.list(c("ivw_mre", "steiger")), ci = 0.95, pthr = 5e-8, simulated = TRUE, prev = list(y = 0.05))))
pk16 <- build_package(h16, c("report", "text", "refs"), 140)
htm16 <- paste(readLines(file.path(pk16$dir, "report.html"), warn = FALSE), collapse = "\n"); bib16 <- paste(readLines(file.path(pk16$dir, "references.bib"), warn = FALSE), collapse = "\n")
expect("steiger16: report explains the liability scale, names the prevalence and cites Lee 2012", grepl("liability scale", htm16, fixed = TRUE) && grepl("Binary outcome 0.05", htm16, fixed = TRUE) && grepl("Lee2012", bib16, fixed = TRUE) && !grepl("Lee2012", bib15, fixed = TRUE))
expect("steiger16: case counts come from the import facts or the OpenGWAS record", identical(.case_counts(list(facts = list(ncase = "1200", ncontrol = "3400")))$ncase, 1200) && identical(.case_counts(list(facts = list(), source = list(ncase = 60801, ncontrol = 123504)))$ncontrol, 123504) && is.na(.case_counts(list(facts = list()))$ncase))
expect("detector schemas are in the Customise list", identical(names(param_schemas()$presso), c("ci_level", "nbdist", "signif", "min_f")) && identical(names(param_schemas()$radial), c("ci_level", "alpha", "alpha_correction", "weights", "tol", "min_f")) && identical(names(param_schemas()$radegger), c("ci_level", "alpha", "alpha_correction", "weights", "min_f")))
ui_state_set(h10$con, "pairs", list(list(ex = "expA", out = "outC", exName = p8$exposure_label, outName = p8$outcome_label, folder = r10$pair_folder, methods = as.list(c("ivw_mre", "smode", "presso", "radial", "radegger")), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = NULL, anc_x = "EUR", anc_y = "EUR")))
pk10 <- build_package(h10, c("report", "text", "refs", "figs"), 89); hs10 <- paste(readLines(file.path(pk10$dir, "report.html"), warn = FALSE), collapse = "\n")
expect("package: detectors are described, their flagged variants reported, and nothing is said to be removed", grepl("MR-PRESSO (global test", hs10, fixed = TRUE) && grepl("flagged", hs10, fixed = TRUE) && grepl("not removed from the primary analysis", hs10, fixed = TRUE) && grepl("MRPRESSO (commit 3e3c92d7ed", hs10, fixed = TRUE))
expect("package: detector and mode references are cited", all(vapply(c("Verbanck2018", "Bowden2018", "Hartwig2017"), function(k) grepl(k, paste(readLines(file.path(pk10$dir, "references.bib")), collapse = "\n"), fixed = TRUE), TRUE)))
wi10 <- pair_input("expA", "outC"); sens10 <- studio_run_without(h10, "expA", "outC", wi10$input$data$variant_id[1], methods = c("ivw_mre", "presso", "radial", "radegger"), idx = 9L)
expect("sensitivity branches do not repeat the detectors", identical(sort(vapply(sens10$results, function(x) x$method, "")), "ivw_mre") || !any(c("presso", "radial", "radegger") %in% vapply(sens10$results, function(x) x$method, "")))
DBI::dbDisconnect(h10$con)
# ---- Round 11: Compare with default for every setting ----
h11 <- studio_new("Compare all")
r11 <- studio_run(h11, p8$exposure_label, p8$outcome_label, p8$input, c("ivw_mre", "egger", "wm", "mode", "radial"), idx = 1L,
                  params = list(ci_level = 0.9, nboot = 300L, phi = 0.5, alpha = 0.01, weights = "3"))
cp <- compare_defaults(h11$dir, r11$pair_folder, "expA", "outC", c("ivw_mre", "egger", "wm", "mode", "radial"))
cr <- function(m) Filter(function(x) x$method == m, cp$rows)[[1]]
h11b <- studio_new("Compare all defaults"); r11b <- studio_run(h11b, p8$exposure_label, p8$outcome_label, p8$input, c("ivw_mre", "egger", "wm", "mode", "radial"), idx = 1L, params = list(ci_level = 0.95))
pd11 <- pair_payload(h11b$dir, r11b$pair_folder); fd <- function(m) Filter(function(e) e$method == m, pd11$estimates)[[1]]
expect("compare all: methods with a changed setting beyond the confidence level are run again, the others are not", setequal(unlist(cp$rerun), c("wm", "mode", "radial")) && !cr("ivw_mre")$ran && !cr("egger")$ran && cr("wm")$ran)
expect("compare all: the default run equals a fresh run with default settings", all(vapply(c("wm", "mode", "radial"), function(m) abs(cr(m)$estimate - fd(m)$estimate) < 1e-12 && abs(cr(m)$lo - fd(m)$ci_lower) < 1e-12 && abs(cr(m)$hi - fd(m)$ci_upper) < 1e-12, TRUE)))
expect("compare all: a confidence-level-only difference gives the exact default interval (normal and t)", all(vapply(c("ivw_mre", "egger"), function(m) abs(cr(m)$lo - fd(m)$ci_lower) < 1e-9 && abs(cr(m)$hi - fd(m)$ci_upper) < 1e-9, TRUE)))
expect("compare all: each row says which setting differs", any(grepl("Bootstrap replications: 300 \\(default 1000\\)", unlist(cr("wm")$what))) && any(grepl("Weights: Modified second order", unlist(cr("radial")$what))) && any(grepl("Confidence level", unlist(cr("ivw_mre")$what))))
h11c <- studio_new("Compare radial"); r11c <- studio_run(h11c, p8$exposure_label, p8$outcome_label, p8$input, "radial", idx = 1L, params = list(ci_level = 0.9))
cc <- compare_defaults(h11c$dir, r11c$pair_folder, "expA", "outC", "radial")$rows[[1]]
expect("compare all: radial IVW with only the level changed gives its exact default interval (t with k - 1 degrees of freedom)", !cc$ran && abs(cc$lo - fd("radial")$ci_lower) < 1e-9 && abs(cc$hi - fd("radial")$ci_upper) < 1e-9)
DBI::dbDisconnect(h11c$con)
expect("compare all: the saved results and the scripts are untouched", identical(pair_settings(h11$dir, r11$pair_folder)$nboot, 300) && !any(grepl("compare", list.files(h11$dir, recursive = TRUE))))
expect("compare all: a pair with only default settings reports nothing to rerun", length(compare_defaults(h11b$dir, r11b$pair_folder, "expA", "outC", c("wm"))$rerun) == 0L)
DBI::dbDisconnect(h11$con); DBI::dbDisconnect(h11b$con)
# ---- Round 12: public GWAS from OpenGWAS (simulated OpenGWAS, no internet) ----
b64u <- function(x) gsub("[=\n]", "", chartr("+/", "-_", jsonlite::base64_enc(charToRaw(x))))
fake_jwt <- function(exp) paste(b64u('{"alg":"RS256","typ":"JWT"}'), b64u(sprintf('{"iss":"api.opengwas.io","sub":"someone@example.org","iat":1,"exp":%d}', as.integer(exp))), "c2lnbmF0dXJlLXNpZ25hdHVyZS1zaWduYXR1cmU", sep = ".")
tok_ok <- fake_jwt(as.numeric(Sys.time()) + 5 * 86400); tok_old <- fake_jwt(as.numeric(Sys.time()) - 86400)
expect("opengwas token: spaces, quotes and a Bearer prefix are tidied, text that is not a token is refused", identical(ogw_clean_token(paste0('  "Bearer ', tok_ok, '" ')), tok_ok) && is.null(ogw_clean_token("hello")) && is.null(ogw_clean_token("")) && is.null(ogw_clean_token(NULL)))
ti <- ogw_token_info(tok_ok)
expect("opengwas token: only the expiry is read (about 5 days left), the account is not returned", ti$set && ti$valid_shape && !ti$expired && abs(ti$days_left - 5) < 0.1 && !grepl("someone", paste(unlist(ti), collapse = " ")))
expect("opengwas token: an expired token is recognised and refused before any request", isTRUE(ogw_token_info(tok_old)$expired) && grepl("expired", err_of(ogw_catalogue_update(tok_old))))
expect("opengwas: no token gives a clear instruction, offline mode refuses before anything else", grepl("Paste your OpenGWAS access token", err_of(ogw_catalogue_update(NULL))) && grepl("Offline mode is on", err_of(ogw_catalogue_update(tok_ok, offline = TRUE))))

mk_snp <- function(i) sprintf("rs%d", 1000 + i)
set.seed(12); nx <- 15L; ex_t <- data.frame(rsid = mk_snp(1:nx), chr = rep(c("1", "2", "5"), 5), position = 1e6 * (1:nx), ea = rep(c("A", "C", "G"), 5), nea = rep(c("G", "T", "A"), 5), eaf = round(runif(nx, .15, .85), 3),
  beta = runif(nx, .06, .12) * sample(c(-1, 1), nx, TRUE), se = runif(nx, .005, .007), n = 300000, id = "sim-exp-1", trait = "Simulated body mass", stringsAsFactors = FALSE)
ex_t$p <- 2 * pnorm(-abs(ex_t$beta / ex_t$se))
ex_raw <- rbind(ex_t, transform(ex_t[1, ], rsid = "rs5000", ea = "AT", nea = "A"), transform(ex_t[2, ]), transform(ex_t[3, ], rsid = "rs5001", se = NA))
oy_beta <- 0.25 * ex_t$beta + rnorm(nx, 0, .004); oy_se <- runif(nx, .006, .01)
mk_out <- function(ix, proxy = FALSE) data.frame(SNP = if (proxy) mk_snp(ix) else mk_snp(ix), chr = ex_t$chr[ix], pos = ex_t$position[ix], beta.outcome = oy_beta[ix], se.outcome = oy_se[ix], samplesize.outcome = 230000, pval.outcome = 2 * pnorm(-abs(oy_beta[ix] / oy_se[ix])),
  eaf.outcome = ex_t$eaf[ix], effect_allele.outcome = ex_t$ea[ix], other_allele.outcome = ex_t$nea[ix], outcome = "Simulated heart disease", id.outcome = "sim-out-1", proxy.outcome = proxy,
  target_snp.outcome = if (proxy) mk_snp(ix) else NA_character_, proxy_snp.outcome = if (proxy) sprintf("rs%d", 7000 + ix) else NA_character_, stringsAsFactors = FALSE)
CATM <- data.frame(id = c("sim-exp-1", "sim-out-1", "sim-out-2", "sim-eas-1", "ukb-sim-1", "ukb-sim-2"), trait = c("Simulated body mass", "Simulated heart disease", "Simulated height", "Simulated East Asian trait", "UKB simulated A", "UKB simulated B"),
  population = c("European", "European", "European", "East Asian", "European", "European"), sex = "Males and Females", build = "HG19/GRCh37", author = c("Sim", "Sim", "Sim", "Sim", "Neale", "Neale"), consortium = c("GIANT", "", "", "BBJ", "", ""),
  category = "Risk factor", subcategory = "Anthropometric", unit = "SD", note = "", pmid = "1", ncase = c(NA, 30000, NA, NA, NA, 5000), ncontrol = c(NA, 200000, NA, NA, NA, 300000), sample_size = c(300000, 230000, 250000, 150000, 360000, 305000),
  nsnp = 1e7, year = 2020, mr = c(1, 1, 1, 0, 1, 1), stringsAsFactors = FALSE)
mock <- new.env(); mock$calls <- list(); mock$fail <- NULL
chk <- function(jwt) { if (!is.null(mock$fail)) stop(mock$fail); if (!identical(jwt, tok_ok)) stop("Status code from OpenGWAS API: 401 Message: must provide a token") }
BE <- list(
  info = function(jwt, id = NULL) { chk(jwt); mock$calls[[length(mock$calls) + 1L]] <- list("info", id); if (is.null(id)) CATM else { r <- CATM[CATM$id == id, ]; if (!nrow(r)) stop("Status code from OpenGWAS API: 404") else r } },
  tophits = function(id, p, r2, kb, pop, jwt) { chk(jwt); mock$calls[[length(mock$calls) + 1L]] <- list("tophits", id, p, r2, kb, pop); ex_raw },
  outcome = function(snps, id, proxies, rsq, maf, jwt) { chk(jwt); mock$calls[[length(mock$calls) + 1L]] <- list("outcome", id, length(snps), proxies, rsq, maf)
    direct <- setdiff(1:nx, c(4, 11, 15)); d <- mk_out(direct); if (isTRUE(proxies)) d <- rbind(d, mk_out(c(4, 11), TRUE)); d })
options(mrgui.ogw_backend = BE)
st <- ogw_catalogue_update(tok_ok)
expect("opengwas catalogue: saved on this computer with a date, and read back", st$have && st$n == 6L && nrow(ogw_catalogue_read()) == 6L && !is.null(ogw_catalogue_status()$fetched))
expect("opengwas catalogue: a wrong token gives the token message, not a technical one", grepl("did not accept the access token", err_of(ogw_catalogue_update(fake_jwt(as.numeric(Sys.time()) + 86400)))))
cat12 <- ogw_catalogue_read()
sr <- function(...) ogw_search(cat12, ...)$rows$id
expect("opengwas search: every word must match, the exact trait first, and an empty query returns nothing", identical(sr("heart"), "sim-out-1") && identical(sr("body mass"), "sim-exp-1") && length(sr("")) == 0L && length(sr("heart body")) == 0L && identical(sr("SIM-OUT-2"), "sim-out-2"))
expect("opengwas search: the MR-suitable filter, ancestry, size and binary/continuous filters work", !("sim-eas-1" %in% sr("simulated")) && identical(sr("simulated", population = "EAS", mr_only = FALSE), "sim-eas-1") &&
       !("sim-out-1" %in% sr("simulated", min_n = 240000)) && "sim-out-2" %in% sr("simulated", min_n = 240000) && setequal(sr("simulated", kind = "binary"), c("sim-out-1", "ukb-sim-2")) && "sim-exp-1" %in% sr("simulated", kind = "continuous"))
expect("opengwas search: larger studies come first among equal matches", identical(sr("simulated", kind = "continuous")[1], "sim-exp-1"))
pl <- ogw_search_payload(ogw_search(cat12, "heart")); expect("opengwas search: the payload gives the screen what it shows (binary kind, ancestry code, no empty fields)", pl$rows[[1]]$kind == "binary" && pl$rows[[1]]$pop == "EUR" && !any(vapply(pl$rows[[1]], function(v) length(v) == 1L && is.na(v), TRUE)))

lib0 <- length(library_list())
rx <- ogw_get_exposure("sim-exp-1", tok_ok)
th <- Filter(function(x) x[[1]] == "tophits", mock$calls)[[1]]
expect("opengwas exposure: clumping settings reach the server call (P 5e-8, r2 0.001, 10000 kb, European panel taken from the dataset)", th[[3]] == 5e-8 && th[[4]] == 0.001 && th[[5]] == 10000 && th[[6]] == "EUR")
expect("opengwas exposure: the 18 raw rows are cleaned to 15 (an indel, a repeat and a missing standard error dropped) and each drop is explained", rx$rows_in_file == 18L && rx$rows_kept == 15L && length(rx$warnings) >= 3L)
expect("opengwas exposure: saved as independent, with its source, settings, package versions and the catalogue facts", isTRUE(rx$usable_as_exposure) && !isTRUE(rx$usable_as_outcome) && identical(rx$facts$independent, "yes") && rx$facts$ancestry == "EUR" && identical(rx$source$id, "sim-exp-1") && rx$source$params$kb == 10000 && !is.null(rx$source$packages$TwoSampleMR) && rx$facts$kind == "continuous")
expect("opengwas exposure: it appears in the Data library and in the trait lists as OpenGWAS, as an exposure only", length(library_list()) == lib0 + 1L && any(vapply(catalogue_all()$exposures, function(r) identical(r$src, "OpenGWAS"), TRUE)) && !any(vapply(catalogue_all()$outcomes, function(r) identical(r$src, "OpenGWAS"), TRUE)))
n_calls <- length(mock$calls); rx2 <- ogw_get_exposure("sim-exp-1", tok_ok)
expect("opengwas exposure: asking again with the same settings reuses the saved copy and makes no request", isTRUE(rx2$reused) && length(mock$calls) == n_calls)
expect("opengwas exposure: the same name with other settings is refused instead of overwritten", grepl("already in the Data library", err_of(ogw_get_exposure("sim-exp-1", tok_ok, p = 5e-6))))
expect("opengwas exposure: out-of-range settings are refused with a sentence", grepl("between 1e-30 and 0.001", err_of(ogw_get_exposure("sim-exp-1", tok_ok, p = 0.5, name = "x"))) && grepl("must be above 0 and at most 0.5", err_of(ogw_get_exposure("sim-exp-1", tok_ok, r2 = 0.9, name = "x"))) && grepl("window", err_of(ogw_get_exposure("sim-exp-1", tok_ok, kb = 1, name = "x"))))
expect("opengwas exposure: a dataset with no clumping panel (mixed ancestry) needs the user to choose one", { CATM$population[1] <- "Mixed"; mock$cat <- NULL; unlink(ogw_cache_file()); ogw_catalogue_update(tok_ok); r <- grepl("no clumping reference panel", err_of(ogw_get_exposure("sim-exp-1", tok_ok, name = "Mixed test"))); CATM$population[1] <- "European"; unlink(ogw_cache_file()); ogw_catalogue_update(tok_ok); r })

ro <- ogw_get_outcome("sim-out-1", rx$trait, tok_ok)
oc <- Filter(function(x) x[[1]] == "outcome", mock$calls)[[1]]
expect("opengwas outcome: only the 15 instruments are looked up, with proxies at r2 0.8 and the MAF limit 0.42 (Round 113)", oc[[3]] == 15L && isTRUE(oc[[4]]) && oc[[5]] == 0.8 && oc[[6]] == 0.42)
expect("opengwas outcome: 14 of 15 found (12 direct, 2 through proxies), 1 lost, and the recipe and warnings say so", ro$lookup$found == 14L && ro$lookup$direct == 12L && ro$lookup$by_proxy == 2L && ro$lookup$missing == 1L && any(grepl("1 of 15 instruments are not in this outcome", unlist(ro$warnings))) && any(grepl("replaced by a proxy", unlist(ro$warnings))))
expect("opengwas outcome: binary outcome, usable as outcome only, tied to its exposure", ro$facts$kind == "binary" && isTRUE(ro$usable_as_outcome) && !isTRUE(ro$usable_as_exposure) && identical(ro$source$for_exposure, rx$trait))
od <- library_dataset(ro$trait)$data
expect("opengwas outcome: proxy variants keep the instrument's ID and record the proxy used", all(od$snp[od$proxy_snp != ""] %in% mk_snp(c(4, 11))) && setequal(od$proxy_snp[od$proxy_snp != ""], sprintf("rs%d", c(7004, 7011))))
ro_np <- ogw_get_outcome("sim-out-1", rx$trait, tok_ok, proxies = FALSE, name = "No proxies")
expect("opengwas outcome: with proxies off only the 12 direct hits are kept, and the warning says proxies were off", ro_np$lookup$found == 12L && any(grepl("proxies were off", unlist(ro_np$warnings))))

pp12 <- pair_input(paste0("lib:", rx$trait), paste0("lib:", ro$trait))
expect("opengwas pair: built by the same harmonisation as imported files; the ledger counts the proxies and what was lost", pp12$ledger$instruments == 15L && pp12$ledger$by_proxy == 2L && pp12$ledger$missing_in_outcome == 1L && pp12$ledger$kept == 14L && !isTRUE(pp12$ukb_both) && pp12$anc_x == "EUR" && pp12$anc_y == "EUR")
pf12 <- pair_facts(paste0("lib:", rx$trait), paste0("lib:", ro$trait))
expect("opengwas pair: the facts say which sides came from OpenGWAS, so the Check screen can word ancestry correctly", isTRUE(pf12$og_x) && isTRUE(pf12$og_y) && !isTRUE(pair_facts("expA", "outA")$og_x))
rhome_orig <- Sys.getenv("R_HOME"); Sys.setenv(R_HOME = "/keep/this/value"); .with_user_env(expect("programs started for the user do not inherit the bundled R settings", !nzchar(Sys.getenv("R_HOME"))))
expect("programs started for the user: the engine's own settings are put back afterwards", identical(Sys.getenv("R_HOME"), "/keep/this/value")); Sys.setenv(R_HOME = rhome_orig)
tmp_r <- tempfile(fileext = ".R"); writeLines("x", tmp_r)
expect("text editor: only scripts inside the studies folder can be opened", grepl("Only scripts", err_of(open_in_text_editor(tmp_r))))
h12 <- studio_new("OpenGWAS pair"); r12 <- studio_run(h12, pp12$exposure_label, pp12$outcome_label, pp12$input, c("ivw_mre", "egger"), idx = 1L)
expect("opengwas pair: the analysis runs from downloaded data, replay identical, IVW estimate near the planted 0.25", all(vapply(r12$results, function(x) x$status, "") == "ok") && identical(r12$replay$status, "identical") && abs(pair_results(h12$dir, r12$pair_folder)$estimate[1] - 0.25) < 0.08)
ui_state_set(h12$con, "pairs", list(list(ex = paste0("lib:", rx$trait), out = paste0("lib:", ro$trait), exName = pp12$exposure_label, outName = pp12$outcome_label, folder = r12$pair_folder, methods = as.list(c("ivw_mre", "egger")), ci = 0.95, pthr = 5e-8, simulated = FALSE, ledger = pp12$ledger, anc_x = "EUR", anc_y = "EUR")))
pk12 <- build_package(h12, c("report", "refs"), 140); htm12 <- paste(readLines(file.path(pk12$dir, "report.html"), warn = FALSE), collapse = "\n")
expect("opengwas report: the methods name the OpenGWAS datasets, the date, the clumping settings, the proxy rule and the package versions", grepl("obtained from the OpenGWAS database (dataset sim-exp-1", htm12, fixed = TRUE) && grepl("from the stored, pre-computed clumps of OpenGWAS (default settings, preclumped = 1)", htm12, fixed = TRUE) && grepl("within 10,000 kb, 1000 Genomes EUR", htm12, fixed = TRUE) && grepl("of at least 0.8", htm12, fixed = TRUE) && grepl("found only through proxy variants", htm12, fixed = TRUE) && !grepl("were were", htm12, fixed = TRUE) && grepl("sample size 300,000", htm12, fixed = TRUE))
expect("opengwas report: no wrong claim that the analyst declared independence, the limitations say the panel is a reference sample, data availability names the public source", !grepl("did not perform clumping", htm12, fixed = TRUE) && !grepl("rests on the analyst", htm12, fixed = TRUE) && grepl("reference sample", htm12, fixed = TRUE) && grepl("public OpenGWAS database (api.opengwas.io), dataset IDs: sim-exp-1", htm12, fixed = TRUE) && grepl("sim-out-1", htm12, fixed = TRUE) && !grepl("Add the public source", htm12, fixed = TRUE))
DBI::dbDisconnect(h12$con)
ex_raw0 <- ex_raw; ex_raw <- ex_raw[-1, , drop = FALSE]   # Round 116 (I-27): the second exposure has other instruments (identical ones may share an outcome lookup)
rx_b <- ogw_get_exposure("sim-exp-1", tok_ok, p = 5e-6, name = "Second exposure"); ex_raw <- ex_raw0
expect("opengwas pair: an outcome fetched for one exposure cannot be paired with another (its other variants were never downloaded)", grepl("downloaded only for the instruments of", err_of(pair_input(paste0("lib:", rx_b$trait), paste0("lib:", ro$trait)))))
expect("opengwas pair: a downloaded exposure with an imported outcome is allowed (same kind of ID)", is.null(tryCatch({ pair_input(paste0("lib:", rx$trait), paste0("lib:", ro_np$trait)); NULL }, error = function(e) e)))

ux <- ogw_get_exposure("ukb-sim-1", tok_ok, name = "UKB exposure"); uo <- ogw_get_outcome("ukb-sim-2", ux$trait, tok_ok, name = "UKB outcome")
expect("opengwas: UK Biobank datasets are flagged from the catalogue, and a pair of two of them carries the overlap flag", isTRUE(ux$facts$ukb) && isTRUE(uo$facts$ukb) && isTRUE(pair_input(paste0("lib:", ux$trait), paste0("lib:", uo$trait))$ukb_both) && isTRUE(pair_facts(paste0("lib:", ux$trait), paste0("lib:", uo$trait))$ukb_both))

BE$ping <- function() list(ok = TRUE, detail = "api.opengwas.io answered (HTTP 200)"); options(mrgui.ogw_backend = BE)
dg <- run_diagnostics(net = TRUE); dg0 <- run_diagnostics()
expect("diagnostics: the internet check is only run when asked for, and says what the server answered", length(dg) == length(dg0) + 1L && dg[[length(dg)]]$name == "Internet access to OpenGWAS" && isTRUE(dg[[length(dg)]]$ok) && grepl("HTTP 200", dg[[length(dg)]]$detail))
expect("opengwas errors: a network failure keeps the technical detail (without any token) so a failure can be diagnosed", grepl("Technical detail: .*certificate", ogw_friendly(simpleError(paste("SSL certificate problem: unable to get local issuer certificate", tok_ok)))) && !grepl("eyJ", ogw_friendly(simpleError(paste("SSL certificate problem", tok_ok)))))
fe <- function(m) ogw_friendly(simpleError(m))
expect("opengwas errors: each technical failure becomes a sentence that says what to do", grepl("access token", fe("Status code from OpenGWAS API: 401")) && grepl("limited how many requests", fe("Status code from OpenGWAS API: 429")) && grepl("Cannot reach OpenGWAS", fe("Could not resolve host: api.opengwas.io")) && grepl("server error", fe("Status code from OpenGWAS API: 503")) && grepl("does not know this dataset", fe("Status code from OpenGWAS API: 404")) && grepl("took too long to answer", fe("Timeout was reached")))   # Round 116 (I-17): a time-out has its own message
mock$fail <- paste("curl error", tok_ok, "Could not resolve host")
msg <- err_of(ogw_get_exposure("sim-eas-1", tok_ok, name = "Net down", pop = "EAS"))
expect("opengwas errors: a network failure during a download says so, saves nothing and never repeats the token", grepl("Cannot reach OpenGWAS", msg) && !grepl("eyJ", msg) && !dir.exists(file.path(library_dir(), "Net down")))
mock$fail <- paste("unexpected thing", tok_ok); msg <- err_of(ogw_catalogue_update(tok_ok))
expect("opengwas errors: an unknown error is shown shortened and with any token removed", grepl("unexpected answer", msg) && !grepl("eyJ", msg) && nchar(msg) < 400)
mock$fail <- NULL
expect("opengwas download: offline mode and a missing token are refused before anything is requested", { n0 <- length(mock$calls); r <- grepl("Offline mode", err_of(ogw_get_exposure("sim-exp-1", tok_ok, offline = TRUE, name = "z"))) && grepl("Paste your OpenGWAS", err_of(ogw_get_outcome("sim-out-1", rx$trait, NULL, name = "z"))); r && length(mock$calls) == n0 })
expect("opengwas download: asking for an unknown dataset ID gives the not-found sentence", grepl("does not know", err_of(ogw_get_exposure("nope-1", tok_ok, name = "q"))) && grepl("not a set of independent instruments|not in the Data library", err_of(ogw_get_outcome("sim-out-1", "no such dataset", tok_ok, name = "q"))))

shiny::testServer(mr_server(args_dir), {
  session$setInputs(act = list(t = "ogw_token_save", token = "not a token", nonce = 1)); expect("server: a text that is not a token is not stored", is.null(ogw_token_get()))
  session$setInputs(act = list(t = "ogw_token_save", token = paste0(" ", tok_ok, " "), nonce = 2)); expect("server: a pasted token is kept in memory only", identical(ogw_token_get(), tok_ok))
  session$setInputs(act = list(t = "ogw_search", q = "heart", pop = "", min_n = 0, mr_only = TRUE, kind = "any", nonce = 3)); expect("server: searching the saved catalogue does not crash", TRUE)
  session$setInputs(act = list(t = "ogw_dl_exposure", id = "sim-eas-1", p = 5e-8, r2 = 0.001, kb = 10000, pop = "EAS", name = "EAS exposure", nonce = 4)); expect("server: a download through the screen's action saves the dataset", dir.exists(file.path(library_dir(), "EAS exposure")))
  session$setInputs(act = list(t = "ogw_token_clear", nonce = 5)); expect("server: removing the token clears it", is.null(ogw_token_get()))
})
scan_for_token <- function(dirs) { fs <- unlist(lapply(dirs, function(d) list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE))); fs <- fs[file.info(fs)$size > 0 & !file.info(fs)$isdir]; any(vapply(fs, function(f) { x <- readBin(f, "raw", file.size(f)); length(grepRaw(charToRaw(substr(tok_ok, 1, 40)), x, fixed = TRUE)) > 0L }, TRUE)) }   # Round 119 (I-189): bytes, so binary files (sqlite, parquet) are searched too
expect("opengwas: the token is in no file at all (studies folder, Data library, recipes, scripts, settings, catalogue cache)", !scan_for_token(c(root, settings_dir())))
ca_tmp <- tempfile(fileext = ".pem"); writeLines(c("-----BEGIN CERTIFICATE-----", rep(strrep("A", 70), 20), "-----END CERTIFICATE-----"), ca_tmp)
ca_old <- Sys.getenv(c("CURL_CA_BUNDLE", "SSL_CERT_FILE"), unset = NA)
ca_path <- ogw_ca_setup(candidates = c("/no/such/runner/ssl/cacert.pem", ca_tmp), force = TRUE)
expect("certificates: a missing build-machine path is skipped and the first file that exists is used", identical(ca_path, normalizePath(ca_tmp, winslash = "/")) && identical(Sys.getenv("CURL_CA_BUNDLE"), ca_path) && identical(Sys.getenv("SSL_CERT_FILE"), ca_path))
expect("certificates: with no file found nothing is changed and no error is raised", identical(ogw_ca_setup(candidates = "/no/such/file.pem", force = TRUE), "") && identical(Sys.getenv("CURL_CA_BUNDLE"), ca_path))
pem_good <- tempfile(fileext = ".pem"); writeLines(c("-----BEGIN CERTIFICATE-----", strrep("A", 70), rep(strrep("B", 70), 20), "-----END CERTIFICATE-----"), pem_good)
pem_bad <- tempfile(fileext = ".pem"); writeLines(rep("not a certificate file at all, only text", 40), pem_bad)
expect("certificates: a file without certificates in it, a folder and an empty name are not accepted", .ogw_ca_valid(pem_good) && !.ogw_ca_valid(pem_bad) && !.ogw_ca_valid(tempdir()) && !.ogw_ca_valid("") && !.ogw_ca_valid("/no/such.pem"))
vend <- file.path(args_dir, "certs", "cacert.pem")
expect("certificates: the copy shipped with the app exists and holds the usual 100+ authorities", file.exists(vend) && .ogw_ca_valid(vend) && sum(grepl("BEGIN CERTIFICATE", readLines(vend, warn = FALSE))) > 100)
options(mrgui.engine_dir = args_dir); expect("certificates: the shipped copy is among the places searched, after the system's", tail(ogw_ca_candidates(), 1) == file.path(args_dir, "certs", "cacert.pem"))
ogw_ca_setup(candidates = c("/no/such.pem", pem_bad, pem_good, vend), force = TRUE)
expect("certificates: only valid files are kept, in order", identical(.ogw_ca_state$list, normalizePath(c(pem_good, vend), winslash = "/")))
n_try <- 0L; r <- .ogw_do({ n_try <<- n_try + 1L; if (n_try == 1L) stop("Problem with the SSL CA cert (path? access rights?)") else "worked" })
expect("certificates: after a certificate error the next file is tried and the request is repeated", identical(r, "worked") && n_try == 2L && identical(.ogw_ca_state$path, normalizePath(vend, winslash = "/")))
n_try <- 0L; msg <- tryCatch(.ogw_do({ n_try <<- n_try + 1L; stop("Problem with the SSL CA cert") }), error = function(e) conditionMessage(e))
expect("certificates: when every file fails the user gets the normal sentence with technical detail, after exactly one try per file", n_try == 1L && grepl("Technical detail", msg))
n_try <- 0L; msg <- tryCatch(.ogw_do({ n_try <<- n_try + 1L; stop("HTTP 401 unauthorised") }), error = function(e) conditionMessage(e))
expect("certificates: an error that is not about certificates is never repeated", n_try == 1L)
ogw_ca_setup(candidates = c(pem_good, vend), force = TRUE)
for (nm in c("CURL_CA_BUNDLE", "SSL_CERT_FILE")) if (is.na(ca_old[[nm]])) Sys.unsetenv(nm) else do.call(Sys.setenv, stats::setNames(list(ca_old[[nm]]), nm))
ogw_ca_setup(force = TRUE)
options(mrgui.ogw_backend = NULL); ogw_token_set(NULL)
# ---- Round 19: clumping on this computer (PLINK 1.9 + LD reference panel) ----
options(mrgui.engine_dir = args_dir)
fix_dir <- file.path(args_dir, "test_fixtures", "ld_panel")   # synthetic panel: blocks A (rs91..) and B (rs92..), independent rs93.. and rs9400001
Sys.setenv(MRGUI_LD_DIR = fix_dir)
expect("clump: PLINK is bundled and runs", !is.na(plink_bin()) && grepl("PLINK v1.9", plink_version()))
expect("clump: panel status sees the installed ancestry only", isTRUE(ld_panel_status()$installed$EUR) && !isTRUE(ld_panel_status()$installed$EAS))
cand <- data.frame(snp = c(sprintf("rs91%05d", 1:4), sprintf("rs92%05d", 1:3), sprintf("rs93%05d", 1:5), "rs9400001", "rs9999999"),
                   p = c(1e-9, 1e-12, 1e-10, 1e-8, 1e-15, 1e-9, 1e-10, rep(1e-9, 5), 1e-9, 1e-20), stringsAsFactors = FALSE)
cl <- ld_clump_here(cand$snp, cand$p, 0.001, 10000, "EUR")
st_of <- function(id) cl$status[cl$variant_id == id]
expect("clump: the strongest variant of each LD block is kept, the rest are removed with their index variant",
       identical(sort(cl$variant_id[cl$status == "index"]), sort(c("rs9100002", "rs9200001", sprintf("rs93%05d", 1:5), "rs9400001"))) &&
       all(cl$index_variant[cl$variant_id %in% c("rs9100001", "rs9100003", "rs9100004")] == "rs9100002") && all(cl$index_variant[cl$variant_id %in% c("rs9200002", "rs9200003")] == "rs9200001"))
expect("clump: a variant missing from the panel is reported as such and not kept", identical(st_of("rs9999999"), "not_in_panel"))
ie <- ieugwasr::ld_clump_local(data.frame(rsid = cand$snp, pval = cand$p), clump_kb = 10000, clump_r2 = 0.001, clump_p = 1, bfile = file.path(fix_dir, "EUR"), plink_bin = plink_bin())
expect("clump: keeps exactly the variants ieugwasr::ld_clump_local keeps", identical(sort(ie$rsid), sort(cl$variant_id[cl$status == "index"])))
expect("clump: a looser r2 (0.99) removes nothing in these blocks, 0.95 still removes the tightest pair", all(ld_clump_here(cand$snp, cand$p, 0.99, 10000, "EUR")$status[1:13] == "index") && sum(ld_clump_here(cand$snp, cand$p, 0.95, 10000, "EUR")$status == "clumped") == 1L)
expect("clump: a 0.05 kb window cannot reach variants 100 bp apart", all(ld_clump_here(cand$snp, cand$p, 0.001, 0.05, "EUR")$status[1:13] == "index"))
expect("clump: settings are recorded", identical(attr(cl, "settings")$pop, "EUR") && attr(cl, "settings")$r2 == 0.001 && grepl("PLINK", attr(cl, "settings")$plink))
expect("clump: clear messages for a missing ancestry, positions only and an unknown ancestry",
       grepl("not installed", err_of(ld_clump_here(cand$snp, cand$p, pop = "EAS"))) && grepl("rsIDs", err_of(ld_clump_here(c("1:1000", "1:2000"), c(1e-9, 1e-9)))) &&
       grepl("1000 Genomes ancestries", err_of(ld_clump_here(cand$snp, cand$p, pop = "Mixed"))))
# whole path: an imported genome-wide exposure file set to be clumped here, and an outcome file
td19 <- tempfile("clumpfiles-"); dir.create(td19)
set.seed(19); allsnp <- c(cand$snp, sprintf("rs8%06d", 1:30)); k19 <- length(allsnp)
pex <- c(cand$p, runif(30, 1e-4, 0.9)); bx19 <- runif(k19, 0.03, 0.08) * sample(c(-1, 1), k19, TRUE); sx19 <- abs(bx19) / stats::qnorm(pex / 2, lower.tail = FALSE)
utils::write.csv(data.frame(SNP = allsnp, effect_allele = "A", other_allele = "C", eaf = 0.35, beta = signif(bx19, 8), se = signif(sx19, 8), pval = pex, n = 300000), file.path(td19, "exp_full.csv"), row.names = FALSE)
by19 <- signif(0.25 * bx19 + rnorm(k19, 0, 0.005), 8)   # Round 116: the outcome P agrees with its effect and SE (the import refuses files where they do not)
utils::write.csv(data.frame(SNP = allsnp, effect_allele = "A", other_allele = "C", eaf = 0.35, beta = by19, se = 0.006, pval = signif(2 * stats::pnorm(-abs(by19 / 0.006)), 6), n = 200000), file.path(td19, "out_full.csv"), row.names = FALSE)
imp19 <- function(f, facts) { hd <- import_read_head(file.path(td19, f)); sg <- import_suggest(hd$columns, hd$rows); mp <- lapply(sg, function(x) x$column); mp <- mp[!vapply(mp, is.null, TRUE)]; import_save(file.path(td19, f), f, hd$sep, hd$columns, mp, facts) }
b19 <- list(frq = "eaf", scale = "beta", ea_ok = "yes", build = "37", ancestry = "EUR", sex = "both", ukb = FALSE, n = "", kind = "continuous", scope = "genomewide")
hd19 <- import_read_head(file.path(td19, "exp_full.csv")); mp19 <- lapply(import_suggest(hd19$columns, hd19$rows), function(x) x$column); mp19 <- mp19[!vapply(mp19, is.null, TRUE)]
expect("clump import: an invalid r2 is refused before saving", !import_validate(file.path(td19, "exp_full.csv"), hd19$sep, hd19$columns, mp19, c(b19, list(role = "exposure", independent = "clump", clump_r2 = 2, clump_kb = 10000, clump_pop = "EUR")))$ok)
rx19 <- imp19("exp_full.csv", c(b19, list(name = "Full exposure", role = "exposure", independent = "clump", clump_r2 = 0.001, clump_kb = 10000, clump_pop = "EUR")))
invisible(imp19("out_full.csv", c(b19, list(name = "Full outcome", role = "outcome", independent = "no"))))
expect("clump import: a full file set to be clumped is usable as an exposure", isTRUE(rx19$usable_as_exposure) && identical(rx19$facts$independent, "clump"))
p19 <- pair_input("lib:Full exposure", "lib:Full outcome", 5e-8)
expect("clump pair: 14 candidates below P, 5 removed for LD, 1 not in the panel, 8 instruments",
       p19$ledger$below_threshold == 14 && p19$ledger$clump$clumped == 5 && p19$ledger$clump$not_in_panel == 1 && p19$ledger$instruments == 8 && nrow(p19$input$data) == 8)
Sys.setenv(MRGUI_PLINK = file.path(tempdir(), "no-plink-here"))
p19b <- tryCatch(pair_input("lib:Full exposure", "lib:Full outcome", 5e-8), error = function(e) e)
Sys.unsetenv("MRGUI_PLINK")
expect("clump pair: the same inputs are read from the cache, without running PLINK again", !inherits(p19b, "error") && identical(p19b$selection$status, p19$selection$status))
h19 <- studio_new("Clumped here")
r19 <- studio_run(h19, p19$exposure_label, p19$outcome_label, p19$input, c("ivw_mre", "egger"), idx = 1L)
save_instrument_selection(h19$dir, r19$pair_folder, p19$selection)
sel_rel <- file.path("03_pairs", r19$pair_folder, "01_data", "instrument_selection.csv")
sel19 <- utils::read.csv(file.path(h19$dir, sel_rel), stringsAsFactors = FALSE)
expect("clump study: every candidate is saved with its status and index variant, and listed in the manifest",
       nrow(sel19) == 14 && all(c("variant_id", "status", "index_variant", "clump_r2", "clump_kb", "reference") %in% names(sel19)) && sel_rel %in% manifest_read(h19$dir)$relative_path && identical(r19$replay$status, "identical"))
ui_state_set(h19$con, "pairs", list(list(ex = "lib:Full exposure", out = "lib:Full outcome", exName = p19$exposure_label, outName = p19$outcome_label, folder = r19$pair_folder, methods = list("ivw_mre", "egger"), ci = 0.95, pthr = 5e-8, simulated = FALSE, ledger = p19$ledger, anc_x = "EUR", anc_y = "EUR")))
pk19 <- build_package(h19, c("report", "text", "refs"), 140)
htm19 <- paste(readLines(file.path(pk19$dir, "report.html"), warn = FALSE), collapse = "\n"); bib19 <- paste(readLines(file.path(pk19$dir, "references.bib"), warn = FALSE), collapse = "\n")
expect("clump report: methods say clumped here with PLINK and the 1000 Genomes panel, with counts, and cite both",
       grepl("clumped with PLINK", htm19, fixed = TRUE) && grepl("5 variants were removed as correlated", htm19, fixed = TRUE) && grepl("Chang2015", bib19, fixed = TRUE) && grepl("1000Genomes2015", bib19, fixed = TRUE))
# ---- Round 33: allele-frequency check against the panel (synthetic panel: A allele at about 0.30, 0.40 and 0.35; files report EAF 0.35) ----
e19 <- p19$ledger$eaf_check
expect("Round 33: both datasets are checked against the EUR panel; with EAF 0.35 none differs by more than 0.2, and the counts add up",
       isTRUE(e19$x$run) && isTRUE(e19$y$run) && identical(e19$x$pop, "EUR") && e19$x$judged >= 1L && e19$x$flagged == 0L && e19$y$flagged == 0L &&
       e19$x$judged + e19$x$palindromic + e19$x$not_in_panel + e19$x$near_half == e19$x$with_eaf && e19$x$with_eaf == p19$ledger$kept && e19$x$max_difference < 0.2)
d19 <- p19$input$data; ds19 <- file.path(library_dir(), "Full exposure")
fl19 <- eaf_panel_check(d19, rep(0.85, nrow(d19)), ds19, "EUR", "Flipped")
expect("Round 33: an EAF given for the other allele (0.85 instead of about 0.3) is flagged for every judged variant and listed by ID; nothing is removed",
       isTRUE(fl19$run) && fl19$judged >= 1L && fl19$flagged == fl19$judged && setequal(fl19$flagged_ids, fl19$rows$variant_id[fl19$rows$judged]) && nrow(d19) == p19$ledger$kept)
expect("Round 33: variants with a panel minor allele frequency of 0.4 or more are not judged, palindromic variants are not judged",
       all(abs(pmin(fl19$rows$panel_eaf, 1 - fl19$rows$panel_eaf)[fl19$rows$judged]) < 0.4) && !any(fl19$rows$judged & ((fl19$rows$ea %in% c("A", "T") & fl19$rows$oa %in% c("A", "T")) | (fl19$rows$ea %in% c("C", "G") & fl19$rows$oa %in% c("C", "G")))))
expect("Round 33: the check is skipped with a reason for a mixed ancestry, a panel that is not installed, a dataset without EAF and a missing PLINK",
       grepl("not one of the five", eaf_panel_check(d19, d19$eaf_x, ds19, "Mixed", "T")$why) && grepl("East Asian (EAS) reference panel is not installed", eaf_panel_check(d19, d19$eaf_x, ds19, "EAS", "T")$why, fixed = TRUE) &&
       grepl("reports no effect-allele frequency", eaf_panel_check(d19, rep(NA_real_, nrow(d19)), ds19, "EUR", "T")$why) &&
       grepl("PLINK is not available", eaf_panel_check(d19, d19$eaf_x, ds19, "EUR", "T", bin = NA_character_)$why))
expect("Round 33: panel frequencies are cached in the dataset folder and read again without PLINK",
       length(list.files(file.path(ds19, "panel_freq"), pattern = "^EUR_.*\\.csv$")) >= 1L && nrow(ld_panel_freq_cached(ds19, d19$variant_id, "EUR", bin = "/no/plink")) >= 1L)
save_eaf_check(h19$dir, r19$pair_folder, p19$eaf_rows); ef_rel <- file.path("03_pairs", r19$pair_folder, "01_data", "allele_frequency_check.csv")
expect("Round 33: the check is saved per pair with one row per variant and dataset, and listed in the manifest",
       file.exists(file.path(h19$dir, ef_rel)) && nrow(utils::read.csv(file.path(h19$dir, ef_rel))) == 2L * p19$ledger$kept && ef_rel %in% manifest_read(h19$dir)$relative_path)
expect("Round 33: the Methods report the check of both datasets with the panel and the largest difference",
       grepl("The effect-allele frequencies of exp_full were compared with the 1000 Genomes EUR reference panel", htm19, fixed = TRUE) && grepl("none differed by more than 0.2", htm19, fixed = TRUE) && grepl("The effect-allele frequencies of out_full", htm19, fixed = TRUE))   # Round 119 (I-121): datasets are named by their source (here the file name), not the library name
l33 <- p19$ledger; l33$eaf_check$x <- fl19[setdiff(names(fl19), "rows")]
ui_state_set(h19$con, "pairs", list(list(ex = "lib:Full exposure", out = "lib:Full outcome", exName = p19$exposure_label, outName = p19$outcome_label, folder = r19$pair_folder, methods = list("ivw_mre", "egger"), ci = 0.95, pthr = 5e-8, simulated = FALSE, ledger = l33, anc_x = "EUR", anc_y = "EUR")))
t33 <- report_text(lapply(ui_state_get(h19$con, "pairs"), function(p) pair_context(h19, p)), "Clumped here")
expect("Round 33: flagged variants are named in the Methods (kept, listed in the file) and the Limitations advise a sensitivity analysis without them",
       grepl(sprintf("%d differed by more than 0.2, which suggests an allele or strand error", fl19$flagged), paste(t33$methods, collapse = " "), fixed = TRUE) &&
       grepl("Flagged variants were kept in the analysis and are listed in allele_frequency_check.csv", paste(t33$methods, collapse = " "), fixed = TRUE) &&
       grepl(sprintf("In one pair, %d variant", fl19$flagged), paste(t33$limitations, collapse = " "), fixed = TRUE) && grepl("a sensitivity analysis without", paste(t33$limitations, collapse = " "), fixed = TRUE))
# ---- Round 34: the analysis without the flagged variants, as a labelled sensitivity analysis ----
rm34 <- utils::head(sort(unique(fl19$flagged_ids)), 2L)   # 2 of the flagged variants, so that enough instruments remain
r34 <- studio_run_without(h19, "lib:Full exposure", "lib:Full outcome", rm34, c("ivw_mre", "egger"), 0.95, 2L, params = run_params(list()), pthr = 5e-8)
ui_state_set(h19$con, "sens", list(list(parent = r19$pair_folder, remove = as.list(rm34), folder = r34$pair_folder, label = r34$label, kept = r34$kept, kind = "eaf")))
t34 <- report_text(lapply(ui_state_get(h19$con, "pairs"), function(p) pair_context(h19, p)), "Clumped here")
e34 <- pair_payload(h19$dir, r34$pair_folder)$estimates; e34 <- Filter(function(e) e$method == "ivw_mre" && e$estimand == "causal_effect", e34)[[1]]
expect("Round 34: the run without the flagged variants leaves them out (and nothing else), and the primary analysis is unchanged",
       r34$kept == p19$ledger$kept - length(rm34) && e34$n_ivs_used == p19$ledger$kept - length(rm34) && identical(r19$replay$status, "identical") && !identical(r34$pair_folder, r19$pair_folder))
expect("Round 34: the Results report the analysis without the flagged variants, naming them, and the Limitations point to it instead of advising it",
       grepl(sprintf("Sensitivity analysis without the %d variant", length(rm34)), paste(t34$results, collapse = " "), fixed = TRUE) && grepl(rm34[1], paste(t34$results, collapse = " "), fixed = TRUE) &&
       grepl("compared with", paste(t34$results, collapse = " "), fixed = TRUE) && grepl("the Results report a sensitivity analysis without", paste(t34$limitations, collapse = " "), fixed = TRUE) &&
       !grepl("is advisable", paste(grep("allele frequency|effect-allele", t34$limitations, value = TRUE), collapse = " "), fixed = TRUE))
invisible(ui_state_set(h19$con, "sens", list()))
# the download job, against a local copy of the fixture packed like the real archive
dl_src <- tempfile("panel-src-"); dir.create(dl_src); file.copy(file.path(fix_dir, c("EUR.bed", "EUR.bim", "EUR.fam")), dl_src)
tgz <- file.path(tempdir(), "fake-1kg.tgz"); old_wd <- setwd(dl_src); utils::tar(tgz, files = c("EUR.bed", "EUR.bim", "EUR.fam"), compression = "gzip", tar = "internal"); setwd(old_wd)
dl_dir <- tempfile("ldref-")
ld_panel_download_start("EUR", dir = dl_dir, url = paste0("file://", normalizePath(tgz, winslash = "/")), bytes = file.size(tgz), sha256 = digest::digest(file = tgz, algo = "sha256"))
for (i in 1:60) { js <- .ld_job_read(dl_dir); if (!is.null(js) && js$state %in% c("done", "error")) break; Sys.sleep(1) }
expect("panel download: the job downloads, checks the checksum, unpacks the chosen ancestry and removes the archive",
       identical(.ld_job_read(dl_dir)$state, "done") && isTRUE(ld_panel_status(dl_dir)$installed$EUR) && !file.exists(file.path(dl_dir, "1kg.v3.tgz.part")) && file.exists(file.path(dl_dir, "SOURCE.txt")))
bad_dir <- tempfile("ldref-bad-")
ld_panel_download_start("EUR", dir = bad_dir, url = paste0("file://", normalizePath(tgz, winslash = "/")), bytes = file.size(tgz), sha256 = strrep("0", 64))
for (i in 1:60) { js <- .ld_job_read(bad_dir); if (!is.null(js) && js$state %in% c("done", "error")) break; Sys.sleep(1) }
expect("panel download: a file with the wrong checksum is refused and deleted", identical(.ld_job_read(bad_dir)$state, "error") && grepl("SHA-256", .ld_job_read(bad_dir)$msg) && !isTRUE(ld_panel_status(bad_dir)$installed$EUR))
ld_panel_remove("EUR", dl_dir)
expect("panel: an ancestry can be removed", !isTRUE(ld_panel_status(dl_dir)$installed$EUR))
# ---- Round 23: an archive the user downloaded in a browser ----
wait_job <- function(d) { for (i in 1:60) { js <- .ld_job_read(d); if (!is.null(js) && js$state %in% c("done", "error")) break; Sys.sleep(1) }; .ld_job_read(d) }
tb <- file.size(tgz); pend <- "PANEL_SHA256_PENDING"
own <- tempfile("browser-"); dir.create(own); own_tgz <- file.path(own, "1kg.v3.tgz"); file.copy(tgz, own_tgz)
file.copy(tgz, file.path(own, "1kg.v3 (1).tgz.crdownload")); dir.create(file.path(own, "1kg.v3")); writeBin(as.raw(1:10), file.path(own, "1kg.v3.tar"))
expect("own archive: missing path, folder, unfinished download, unpacked .tar and wrong size each get their own sentence; the right file passes",
       grepl("No file was found", ld_archive_problem(file.path(own, "nope.tgz"), tb)) && grepl("folder, not the archive", ld_archive_problem(file.path(own, "1kg.v3"), tb)) &&
       grepl("unfinished browser download", ld_archive_problem(file.path(own, "1kg.v3 (1).tgz.crdownload"), tb)) && grepl("unpacked .tar", ld_archive_problem(file.path(own, "1kg.v3.tar"), tb)) &&
       grepl("incomplete or a different file", ld_archive_problem(own_tgz)) && is.null(ld_archive_problem(paste0('"', own_tgz, '"'), tb)))
fnd <- ld_archive_find(own, tb)
expect("own archive: files named 1kg.v3... are found with a verdict each, only the complete .tgz is usable",
       length(fnd) == 4L && sum(vapply(fnd, `[[`, TRUE, "ok")) == 1L && basename(Filter(function(x) x$ok, fnd)[[1]]$path) == "1kg.v3.tgz" && length(ld_archive_find(file.path(own, "none"), tb)) == 0L)
od <- tempfile("ldref-own-")
expect("own archive: a wrong file is refused before any job starts", grepl("incomplete", err_of(ld_panel_download_start("EUR", dir = od, bytes = tb + 1, sha256 = pend, local_file = own_tgz))) && !file.exists(.ld_job_file(od)))
ld_panel_download_start("EUR", dir = od, bytes = tb, sha256 = pend, local_file = own_tgz); jo <- wait_job(od); src_txt <- readLines(file.path(od, "SOURCE.txt"))
expect("own archive: checked and unpacked without downloading, the user's file is left in place, SHA-256 recorded (not called verified), sizes listed",
       identical(jo$state, "done") && identical(jo$mode, "local") && isTRUE(ld_panel_status(od)$installed$EUR) && file.exists(own_tgz) && !file.exists(file.path(od, "1kg.v3.tgz.part")) &&
       identical(jo$sha256, digest::digest(file = own_tgz, algo = "sha256")) && !isTRUE(jo$pinned) && any(grepl("browser", src_txt)) && any(grepl("recorded only", src_txt)) && any(grepl("^EUR: 13 variants", src_txt)))
expect("own archive: the installed panel clumps exactly as the fixture", { o <- Sys.getenv("MRGUI_LD_DIR"); Sys.setenv(MRGUI_LD_DIR = od); r <- identical(ld_clump_here(cand$snp, cand$p, 0.001, 10000, "EUR")$status, cl$status); Sys.setenv(MRGUI_LD_DIR = o); r })
od2 <- tempfile("ldref-own-bad-"); ld_panel_download_start("EUR", dir = od2, bytes = tb, sha256 = strrep("0", 64), local_file = own_tgz); jo2 <- wait_job(od2)
expect("own archive: when a SHA-256 is pinned and differs, the file is refused but not deleted", identical(jo2$state, "error") && grepl("SHA-256 differs", jo2$msg) && file.exists(own_tgz) && !isTRUE(ld_panel_status(od2)$installed$EUR))
dmg <- tempfile("dmg-"); dir.create(dmg); file.copy(file.path(fix_dir, c("EUR.bim", "EUR.fam")), dmg); bb <- readBin(file.path(fix_dir, "EUR.bed"), "raw", file.size(file.path(fix_dir, "EUR.bed"))); writeBin(bb[-length(bb)], file.path(dmg, "EUR.bed"))
dtgz <- file.path(tempdir(), "damaged-1kg.tgz"); old_wd <- setwd(dmg); utils::tar(dtgz, files = c("EUR.bed", "EUR.bim", "EUR.fam"), compression = "gzip", tar = "internal"); setwd(old_wd)
od3 <- tempfile("ldref-own-dmg-"); ld_panel_download_start("EUR", dir = od3, bytes = file.size(dtgz), sha256 = pend, local_file = dtgz); jo3 <- wait_job(od3)
expect("panel check: a .bed that does not match its .bim and .fam (one byte short) is refused and not installed", identical(jo3$state, "error") && grepl("does not match its .bim and .fam", jo3$msg) && !isTRUE(ld_panel_status(od3)$installed$EUR))
# ---- Round 24: panel files the user already has unpacked ----
fixp <- c(EUR = 300, EAS = 504, AFR = 661, AMR = 347, SAS = 489)     # the synthetic fixture has 300 people
unp <- tempfile("unpacked-"); dir.create(file.path(unp, "1000G_EUR"), recursive = TRUE); file.copy(file.path(fix_dir, c("EUR.bed", "EUR.bim", "EUR.fam")), file.path(unp, "1000G_EUR"))
sub_dir <- file.path(unp, "proj"); dir.create(sub_dir); file.copy(file.path(fix_dir, "EUR.bed"), file.path(sub_dir, "local489_EUR.bed")); file.copy(file.path(fix_dir, "EUR.bim"), file.path(sub_dir, "local489_EUR.bim"))
writeLines(readLines(file.path(fix_dir, "EUR.fam"))[1:250], file.path(sub_dir, "local489_EUR.fam"))
r_ok <- ld_unpacked_problem(file.path(unp, "1000G_EUR"), people = fixp)
expect("unpacked panel: a folder with EUR.bed/.bim/.fam is recognised as EUR with its full number of people", is.null(r_ok$problem) && identical(r_ok$pop, "EUR") && r_ok$people == 300L)
expect("unpacked panel: a subset made from the panel (fewer people), a missing .fam, a wrong ancestry choice and a non-.bed file are refused with a sentence",
       grepl("subset made from the panel", ld_unpacked_problem(file.path(sub_dir, "local489_EUR.bed"), people = fixp)$problem) &&
       { file.rename(file.path(sub_dir, "local489_EUR.fam"), file.path(sub_dir, "x.fam")); m <- ld_unpacked_problem(file.path(sub_dir, "local489_EUR.bed"), people = fixp)$problem; file.rename(file.path(sub_dir, "x.fam"), file.path(sub_dir, "local489_EUR.fam")); grepl(".fam file next to", m) } &&
       grepl("file name says EUR but EAS", ld_unpacked_problem(file.path(unp, "1000G_EUR", "EUR.bed"), "EAS", people = fixp)$problem) &&
       grepl("Give the .bed file", ld_unpacked_problem(file.path(unp, "1000G_EUR", "EUR.bim"), people = fixp)$problem))
cd24 <- tempfile("ldref-copy-")
ld_panel_copy_start(file.path(unp, "1000G_EUR", "EUR.bed"), dir = cd24, people = fixp); jc <- wait_job(cd24); sc <- readLines(file.path(cd24, "SOURCE_EUR.txt"))
expect("unpacked panel: copied in, checked, the originals untouched, SHA-256 of all three files recorded",
       identical(jc$state, "done") && identical(jc$mode, "folder") && isTRUE(ld_panel_status(cd24)$installed$EUR) && all(file.exists(file.path(unp, "1000G_EUR", c("EUR.bed", "EUR.bim", "EUR.fam")))) &&
       identical(unname(tools::md5sum(file.path(cd24, "EUR.bed"))), unname(tools::md5sum(file.path(fix_dir, "EUR.bed")))) && sum(grepl("^sha256 EUR\\.(bed|bim|fam): [0-9a-f]{64}$", sc)) == 3L &&
       identical(jc$sha256, digest::digest(file = file.path(fix_dir, "EUR.bed"), algo = "sha256")) && !dir.exists(file.path(cd24, "unpack")))
expect("unpacked panel: the copied panel clumps exactly as the fixture", { o <- Sys.getenv("MRGUI_LD_DIR"); Sys.setenv(MRGUI_LD_DIR = cd24); r <- identical(ld_clump_here(cand$snp, cand$p, 0.001, 10000, "EUR")$status, cl$status); Sys.setenv(MRGUI_LD_DIR = o); r })
dmg24 <- file.path(unp, "dmg"); dir.create(dmg24); file.copy(file.path(dmg, c("EUR.bed", "EUR.bim", "EUR.fam")), dmg24); cd24b <- tempfile("ldref-copy-dmg-")
ld_panel_copy_start(file.path(dmg24, "EUR.bed"), dir = cd24b, people = fixp); jcb <- wait_job(cd24b)
expect("unpacked panel: a damaged .bed is refused before copying and nothing is installed", identical(jcb$state, "error") && grepl("does not match its .bim and .fam", jcb$msg) && !isTRUE(ld_panel_status(cd24b)$installed$EUR) && !dir.exists(file.path(cd24b, "unpack")))
# ---- Round 29: the panel SHA-256 is pinned ----
expect("panel pin: the archive SHA-256 and the 15 file hashes are pinned (64 hex characters each)",
       grepl("^[0-9a-f]{64}$", LD_PANEL$sha256) && length(LD_FILE_SHA256) == 15L && all(grepl("^[0-9a-f]{64}$", LD_FILE_SHA256)) &&
       setequal(names(LD_FILE_SHA256), as.vector(outer(LD_PANEL$pops, c(".bed", ".bim", ".fam"), paste0))))
fixh <- vapply(c(".bed", ".bim", ".fam"), function(e) digest::digest(file = file.path(fix_dir, paste0("EUR", e)), algo = "sha256"), "")
fixpins <- setNames(fixh, paste0("EUR", c(".bed", ".bim", ".fam")))
cd29 <- tempfile("ldref-copy29-"); ld_panel_copy_start(file.path(unp, "1000G_EUR", "EUR.bed"), dir = cd29, people = fixp, pins = fixpins); j29 <- wait_job(cd29); s29 <- readLines(file.path(cd29, "SOURCE_EUR.txt"))
expect("panel pin: files copied in that equal the pinned files are marked as identical, in the job, SOURCE_EUR.txt and the status",
       identical(j29$state, "done") && isTRUE(j29$pinned) && any(grepl("identical to the files in the pinned MRC IEU 1kg.v3 archive", s29, fixed = TRUE)) &&
       isTRUE(ld_panel_matches_pin("EUR", cd29, files = fixpins)) && !isTRUE(ld_panel_matches_pin("EUR", cd29)))
expect("panel pin: the earlier copy (compared with the real pins) is recorded as differing, not refused, and the status says it is not the pinned panel",
       identical(jc$state, "done") && !isTRUE(jc$pinned) && any(grepl("SHA-256 differs from the files in the pinned MRC IEU 1kg.v3 archive", readLines(file.path(cd24, "SOURCE_EUR.txt")), fixed = TRUE)) &&
       isTRUE(ld_panel_status(cd24)$installed$EUR) && identical(ld_panel_status(cd24)$verified$EUR, FALSE))
ownsha <- digest::digest(file = own_tgz, algo = "sha256")
expect("panel pin: an archive install writes one record per ancestry, and it matches when the archive hash equals the pin",
       file.exists(file.path(od, "SOURCE_EUR.txt")) && isTRUE(ld_panel_matches_pin("EUR", od, pin = ownsha)) && !isTRUE(ld_panel_matches_pin("EUR", od)) && !isTRUE(ld_panel_matches_pin("EAS", od, pin = ownsha)))
old29 <- tempfile("ldref-old-"); dir.create(old29); writeLines(c("source: x", paste("sha256 of the archive:", LD_PANEL$sha256), "ancestries: EUR EAS"), file.path(old29, "SOURCE.txt"))
expect("panel pin: installs from before Round 29 (one SOURCE.txt) are judged by the archive hash and the ancestries it lists",
       isTRUE(ld_panel_matches_pin("EUR", old29)) && isTRUE(ld_panel_matches_pin("EAS", old29)) && !isTRUE(ld_panel_matches_pin("SAS", old29)))
ld_panel_remove("EUR", cd29)
expect("panel pin: removing an ancestry also removes its record", !file.exists(file.path(cd29, "SOURCE_EUR.txt")) && !isTRUE(ld_panel_status(cd29)$installed$EUR))
# ---- Round 22: OpenGWAS exposure clumped on this computer ----
set.seed(22); k22 <- nrow(cand)
th22 <- data.frame(rsid = cand$snp, chr = "1", position = 1e6 * seq_len(k22), ea = "A", nea = "C", eaf = 0.35, beta = runif(k22, 0.03, 0.08) * sample(c(-1, 1), k22, TRUE), se = NA_real_, p = cand$p, n = 300000, stringsAsFactors = FALSE)
th22$se <- abs(th22$beta) / stats::qnorm(th22$p / 2, lower.tail = FALSE)
th22 <- rbind(th22, transform(th22[1, ], rsid = "rs9100099", ea = "AT"))     # an indel: dropped before clumping
mock22 <- new.env(); mock22$calls <- list()
BE22 <- list(info = BE$info,
  tophits = function(id, p, r2, kb, pop, jwt, clump = 1, force = FALSE) { chk(jwt); mock22$calls[[length(mock22$calls) + 1L]] <- list("tophits", id, p, clump, force); if (clump == 0) th22 else th22[th22$rsid %in% c("rs9100002", "rs9200001", "rs9300001"), ] },
  outcome = function(snps, id, proxies, rsq, maf, jwt) { chk(jwt); mock22$calls[[length(mock22$calls) + 1L]] <- list("outcome", id, length(snps)); i <- match(snps, th22$rsid)
    data.frame(SNP = snps, chr = "1", pos = th22$position[i], beta.outcome = 0.3 * th22$beta[i] + rnorm(length(i), 0, 0.003), se.outcome = 0.008, samplesize.outcome = 230000, pval.outcome = 0.01, eaf.outcome = 0.35,
               effect_allele.outcome = "A", other_allele.outcome = "C", outcome = "Simulated heart disease", id.outcome = id, proxy.outcome = FALSE, target_snp.outcome = NA_character_, proxy_snp.outcome = NA_character_, stringsAsFactors = FALSE) })
options(mrgui.ogw_backend = BE22); ogw_token_set(tok_ok); mock$fail <- NULL; unlink(ogw_cache_file()); ogw_catalogue_update(tok_ok)
lx <- ogw_get_exposure("sim-exp-1", tok_ok, where = "local")
expect("opengwas local clump: the server is asked for unclumped hits (clump = 0) with the user's P threshold",
       { c1 <- Filter(function(x) x[[1]] == "tophits", mock22$calls)[[1]]; identical(c1[[4]], 0) && c1[[3]] == 5e-8 })
expect("opengwas local clump: 15 rows, 1 indel dropped, 14 candidates clumped here: 5 removed for LD, 1 not in the panel, 8 instruments (as ld_clump_here)",
       lx$rows_in_file == 15L && lx$clump$candidates == 14L && lx$clump$clumped == 5L && lx$clump$not_in_panel == 1L && lx$rows_kept == 8L && lx$clump$kept == 8L &&
       identical(sort(library_dataset(lx$trait)$data$snp), sort(cl$variant_id[cl$status == "index"])))
lxd <- file.path(library_dir(), lx$trait)
expect("opengwas local clump: saved with its own name, where = local, the candidates and every candidate's status kept in the dataset folder",
       grepl("clumped here$", lx$trait) && identical(lx$source$params$where, "local") && identical(lx$facts$independent, "yes") && isTRUE(lx$usable_as_exposure) &&
       nrow(lib_table_read(lxd, "candidates")) == 14L && setequal(lib_table_read(lxd, "instrument_selection")$status, c("index", "clumped", "not_in_panel")) && grepl("clumped on this computer", lx$source$note))
expect("opengwas local clump: a not-in-panel candidate is explained in the warnings", any(grepl("not in the reference panel", unlist(lx$warnings))))
n22 <- length(mock22$calls); lx2 <- ogw_get_exposure("sim-exp-1", tok_ok, where = "local")
expect("opengwas local clump: the same request reuses the saved copy without asking the server", isTRUE(lx2$reused) && length(mock22$calls) == n22)
sx22 <- ogw_get_exposure("sim-exp-1", tok_ok, name = "Server clumped 22")
expect("opengwas local clump: server clumping still sends clump = 1 and keeps its old settings (no where field)", is.null(sx22$source$params$where) && sx22$source$params$clump == 1 && is.null(sx22$clump))
expect("opengwas local clump: an ancestry whose panel is not installed is refused before anything is downloaded",
       { n0 <- length(mock22$calls); m <- err_of(ogw_get_exposure("sim-eas-1", tok_ok, where = "local", name = "EAS local")); grepl("East Asian \\(EAS\\) LD reference panel is not installed", m) && length(mock22$calls) == n0 })
expect("opengwas local clump: without PLINK it is refused before anything is downloaded",
       { Sys.setenv(MRGUI_PLINK = file.path(tempdir(), "no-plink-here")); n0 <- length(mock22$calls); m <- err_of(ogw_get_exposure("sim-exp-1", tok_ok, where = "local", name = "No plink")); Sys.unsetenv("MRGUI_PLINK"); grepl("PLINK was not found", m) && length(mock22$calls) == n0 })
lo <- ogw_get_outcome("sim-out-1", lx$trait, tok_ok, name = "Outcome for local")
expect("opengwas local clump: the outcome lookup sends only the 8 clumped instruments, not the 14 candidates", tail(Filter(function(x) x[[1]] == "outcome", mock22$calls), 1)[[1]][[3]] == 8L && lo$lookup$requested == 8L)
p22 <- pair_input(paste0("lib:", lx$trait), "lib:Outcome for local", 5e-8)
expect("opengwas local clump pair: the ledger shows the clumping (14 below P, 5 for LD, 1 not in panel, 8 kept) and the selection is passed on",
       p22$ledger$below_threshold == 14L && p22$ledger$clump$clumped == 5L && p22$ledger$clump$not_in_panel == 1L && p22$ledger$clump$kept == 8L && p22$ledger$instruments == 8L && nrow(p22$selection) == 14L)
p22s <- pair_input(paste0("lib:", lx$trait), "lib:Outcome for local", 5e-10)
fresh <- ld_clump_here(cand$snp[cand$p < 5e-10], cand$p[cand$p < 5e-10], 0.001, 10000, "EUR")
expect("opengwas local clump pair: a stricter study threshold cuts the saved selection, and the result equals clumping those candidates afresh",
       p22s$ledger$below_threshold == nrow(fresh) && p22s$ledger$clump$kept == sum(fresh$status == "index") && p22s$ledger$clump$clumped == sum(fresh$status == "clumped") &&
       setequal(p22s$input$data$variant_id, fresh$variant_id[fresh$status == "index"]) && p22s$ledger$instruments == sum(fresh$status == "index"))
h22 <- studio_new("OpenGWAS clumped here")
r22 <- studio_run(h22, p22$exposure_label, p22$outcome_label, p22$input, c("ivw_mre", "egger"), idx = 1L)
save_instrument_selection(h22$dir, r22$pair_folder, p22$selection)
ui_state_set(h22$con, "pairs", list(list(ex = paste0("lib:", lx$trait), out = "lib:Outcome for local", exName = p22$exposure_label, outName = p22$outcome_label, folder = r22$pair_folder, methods = list("ivw_mre", "egger"), ci = 0.95, pthr = 5e-8, simulated = FALSE, ledger = p22$ledger, anc_x = "EUR", anc_y = "EUR")))
pk22 <- build_package(h22, c("report", "text", "refs", "strobe"), 140)
htm22 <- paste(readLines(file.path(pk22$dir, "report.html"), warn = FALSE), collapse = "\n")
expect("opengwas local clump report: methods say downloaded unclumped (clump = 0) and clumped here with PLINK, with the outcome lookup, and never 'clumped on the OpenGWAS server'",
       grepl("downloaded from OpenGWAS without clumping", htm22, fixed = TRUE) && grepl("clumped with PLINK", htm22, fixed = TRUE) && grepl("extract_outcome_data", htm22, fixed = TRUE) &&
       grepl("5 variants were removed as correlated", htm22, fixed = TRUE) && !grepl("clumped on the OpenGWAS server with", htm22, fixed = TRUE) && identical(r22$replay$status, "identical") &&
       file.exists(file.path(h22$dir, "03_pairs", r22$pair_folder, "01_data", "instrument_selection.csv")))
# ---- Round 25: three places to clump, outcome names, ties at P = 0 ----
lv <- ogw_get_exposure("sim-exp-1", tok_ok, where = "server_live")
c25 <- tail(Filter(function(x) x[[1]] == "tophits", mock22$calls), 1)[[1]]
expect("clump choice: live server clumping asks OpenGWAS with force_server, is named '... live clump' and says so in its record",
       isTRUE(c25[[5]]) && identical(c25[[4]], 1) && grepl("live clump$", lv$trait) && identical(lv$source$params$where, "server_live") && grepl("force_server = TRUE", lv$source$note) && is.null(lv$clump))
expect("clump choice: stored clumps are recognised only for a plain server request with the default settings",
       ogw_stored_clumps(sx22$source$params) && !ogw_stored_clumps(lv$source$params) && !ogw_stored_clumps(lx$source$params) && !ogw_stored_clumps(modifyList(sx22$source$params, list(kb = 10001))) && grepl("stored, pre-computed clumps", sx22$source$note))
lo_lv <- ogw_get_outcome("sim-out-1", lv$trait, tok_ok); lo_sx <- ogw_get_outcome("sim-out-1", "Server clumped 22", tok_ok)
# Round 116 (I-27): an exposure copy with the same instruments as an earlier one reuses that outcome lookup (same exposure checksum)
own_or_reused <- function(o, ex, suffix) grepl(paste0(suffix, "$"), o$trait) || identical(o$source$params$exposure_sha256, ex$original$sha256)
expect("outcome names: copies of one exposure (live, renamed, clumped here) get their own default outcome names unless their instruments are identical to an earlier copy; the default-named exposure keeps the old ID tag",
       own_or_reused(lo_lv, lv, "for sim-exp-1 live clump") && own_or_reused(lo_sx, sx22, "for Server clumped 22") && own_or_reused(ogw_get_outcome("sim-out-1", lx$trait, tok_ok), lx, "for sim-exp-1 clumped here") &&
       (identical(lo_lv$trait, lo_sx$trait) == identical(lv$original$sha256, sx22$original$sha256) || !identical(lv$original$sha256, sx22$original$sha256)) &&
       { e0 <- .ogw_label("Simulated body mass", "sim-exp-1"); if (dir.exists(file.path(library_dir(), e0))) own_or_reused(ogw_get_outcome("sim-out-1", e0, tok_ok), library_recipe(e0), "for sim-exp-1") else TRUE })
p25 <- pair_input(paste0("lib:", lv$trait), paste0("lib:", lo_lv$trait), 5e-8)
h25 <- studio_new("OpenGWAS live clump"); r25 <- studio_run(h25, p25$exposure_label, p25$outcome_label, p25$input, c("ivw_mre"), idx = 1L)
ui_state_set(h25$con, "pairs", list(list(ex = paste0("lib:", lv$trait), out = paste0("lib:", lo_lv$trait), exName = p25$exposure_label, outName = p25$outcome_label, folder = r25$pair_folder, methods = list("ivw_mre"), ci = 0.95, pthr = 5e-8, simulated = FALSE, ledger = p25$ledger, anc_x = "EUR", anc_y = "EUR")))
pk25 <- build_package(h25, c("report", "strobe"), 140); htm25 <- paste(readLines(file.path(pk25$dir, "report.html"), warn = FALSE), collapse = "\n")
expect("clump choice report: live server clumping is described as such (force_server), not as stored clumps", grepl("clumped live on the OpenGWAS server with ieugwasr::tophits (force_server = TRUE)", htm25, fixed = TRUE) && !grepl("pre-computed", htm25, fixed = TRUE))
# ties: two variants of LD block A with P = 0. Tie sensitivity order: the larger |beta/SE| leads, whichever comes first.
t1 <- ld_clump_here(c("rs9100001", "rs9100003", "rs9300001"), c(0, 0, 1e-9), z = c(5, 50, 6), tie_order = "strongest")
t2 <- ld_clump_here(c("rs9100001", "rs9100003", "rs9300001"), c(0, 0, 1e-9), z = c(50, 5, 6), tie_order = "strongest")
expect("ties at P = 0, strongest order: the variant with the larger |beta/SE| becomes the lead, and the tie-break is recorded",
       identical(t1$variant_id[t1$status == "index"][1], "rs9100003") && identical(t2$variant_id[t2$status == "index"][1], "rs9100001") && grepl("beta/SE", attr(t1, "settings")$tie_break))
# Round 28: the default order is that of ieugwasr::ld_clump_local and the OpenGWAS server (PLINK keeps the tied variant first in the panel)
s1 <- ld_clump_here(c("rs9100001", "rs9100003", "rs9300001"), c(0, 0, 1e-9), z = c(5, 50, 6)); s2 <- ld_clump_here(c("rs9100003", "rs9100001", "rs9300001"), c(0, 0, 1e-9))
ie28 <- ieugwasr::ld_clump_local(data.frame(rsid = c("rs9100001", "rs9100003", "rs9300001"), pval = c(0, 0, 1e-9)), clump_kb = 10000, clump_r2 = 0.001, clump_p = 1, bfile = file.path(fix_dir, "EUR"), plink_bin = plink_bin())
expect("ties, default order (Round 28): PLINK keeps the tied variant first in the panel whatever the input order, beta/SE is ignored, and the result equals ieugwasr::ld_clump_local",
       identical(s1$variant_id[s1$status == "index"][1], "rs9100001") && "rs9100001" %in% s2$variant_id[s2$status == "index"] && !"rs9100003" %in% s2$variant_id[s2$status == "index"] && setequal(ie28$rsid, s1$variant_id[s1$status == "index"]) &&
       grepl("order of the reference panel", attr(s1, "settings")$tie_break) && identical(attr(s1, "settings")$tied, 2L))
ts28 <- ld_tie_summary(s1, t1)
expect("ties: the summary names the lead the tie order kept and the one with the larger |beta/SE| (1 region)", ts28$regions == 1L && identical(unlist(ts28$out), "rs9100001") && identical(unlist(ts28[["in"]]), "rs9100003") && ts28$tied == 2L)
expect("ties: the strongest order without beta/SE is refused", grepl("needs beta / SE", err_of(ld_clump_here(c("rs9100001", "rs9100003"), c(0, 0), tie_order = "strongest"))))
pu <- cand$p * (1 + seq_along(cand$p) / 1000); nz <- ld_clump_here(cand$snp, pu, 0.001, 10000, "EUR", z = rev(seq_along(pu)), tie_order = "strongest"); n0 <- ld_clump_here(cand$snp, pu, 0.001, 10000, "EUR")
expect("ties: when no P values are equal, the strongest order changes nothing", identical(nz$status, n0$status) && identical(nz$index_variant, n0$index_variant) && identical(attr(nz, "settings")$tie_break, "none needed"))
# ---- Round 28: tied P values from OpenGWAS (stored as 1e-200), the tie notice and the tie sensitivity analysis ----
th28 <- th22[th22$rsid != "rs9100099", ]
th28$p[th28$rsid %in% c("rs9100001", "rs9100002")] <- 1e-200; th28$se[th28$rsid == "rs9100001"] <- abs(th28$beta[th28$rsid == "rs9100001"]) / 20; th28$se[th28$rsid == "rs9100002"] <- abs(th28$beta[th28$rsid == "rs9100002"]) / 40
mock28 <- new.env(); mock28$calls <- list()
BE28 <- list(info = BE$info,
  tophits = function(id, p, r2, kb, pop, jwt, clump = 1, force = FALSE) { chk(jwt); if (clump == 0) th28 else th28[th28$rsid %in% c("rs9100001", "rs9200001", "rs9300001", "rs9300002"), ] },
  outcome = function(snps, id, proxies, rsq, maf, jwt) { chk(jwt); mock28$calls[[length(mock28$calls) + 1L]] <- snps; i <- match(snps, th28$rsid)
    data.frame(SNP = snps, chr = "1", pos = th28$position[i], beta.outcome = 0.3 * th28$beta[i] + rnorm(length(i), 0, 0.003), se.outcome = 0.008, samplesize.outcome = 230000, pval.outcome = 0.01, eaf.outcome = 0.35,
               effect_allele.outcome = "A", other_allele.outcome = "C", outcome = "Simulated heart disease", id.outcome = id, proxy.outcome = FALSE, target_snp.outcome = NA_character_, proxy_snp.outcome = NA_character_, stringsAsFactors = FALSE) })
options(mrgui.ogw_backend = BE28)
x28 <- ogw_get_exposure("sim-exp-1", tok_ok, where = "local", name = "Ties 28")
x28d <- library_dataset(x28$trait)$data$snp
expect("ties from OpenGWAS: clumped in the server's order (rs9100001, first in the panel, leads block A), the tie decided 1 region and the alternative selection is saved",
       "rs9100001" %in% x28d && !"rs9100002" %in% x28d && isTRUE(x28$clump$ties$regions == 1) && identical(unlist(x28$clump$ties[["in"]]), "rs9100002") && x28$clump$ties$tied >= 2 &&
       file.exists(file.path(library_dir(), x28$trait, "instrument_selection_ties.parquet")) && grepl("order of the reference panel", x28$clump$tie_break))
o28 <- ogw_get_outcome("sim-out-1", x28$trait, tok_ok, name = "Outcome for ties 28")
expect("ties from OpenGWAS: the outcome lookup also asks for the 1 alternative lead, which is not counted as an instrument",
       "rs9100002" %in% tail(mock28$calls, 1)[[1]] && length(tail(mock28$calls, 1)[[1]]) == length(x28d) + 1L && o28$lookup$requested == length(x28d) && o28$lookup$tie_alternatives == 1L && o28$lookup$tie_alternatives_found == 1L)
p28 <- pair_input(paste0("lib:", x28$trait), paste0("lib:", o28$trait), 5e-8)
q28 <- pair_input(paste0("lib:", x28$trait), paste0("lib:", o28$trait), 5e-8, ties = "strongest")
expect("ties pair: the primary analysis uses the server's lead; the ledger reports 1 tied region",
       "rs9100001" %in% p28$input$data$variant_id && !"rs9100002" %in% p28$input$data$variant_id && isTRUE(p28$ledger$ties$regions == 1) && is.null(p28$ledger$tie_order))
expect("ties pair, sensitivity: the lead with the larger |beta/SE| replaces it, every other instrument is the same, and the selection says so",
       "rs9100002" %in% q28$input$data$variant_id && !"rs9100001" %in% q28$input$data$variant_id && setequal(setdiff(p28$input$data$variant_id, "rs9100001"), setdiff(q28$input$data$variant_id, "rs9100002")) &&
       identical(q28$ledger$tie_order, "strongest") && identical(attr(q28$selection, "settings")$tie_order, "strongest"))
h28 <- studio_new("Ties 28")
r28 <- studio_run(h28, p28$exposure_label, p28$outcome_label, p28$input, c("ivw_mre", "egger"), idx = 1L)
rt28 <- studio_run_ties(h28, paste0("lib:", x28$trait), paste0("lib:", o28$trait), c("ivw_mre", "egger", "presso"), idx = 2L)
pt28 <- pair_payload(h28$dir, rt28$pair_folder)
expect("tie sensitivity run: its own labelled pair folder, detectors left out, replay identical, and the estimate differs from the primary",
       grepl("\\[ties: strongest\\]", rt28$label) && !identical(rt28$pair_folder, r28$pair_folder) && !any(vapply(pt28$estimates, function(e) identical(e$method, "presso"), TRUE)) &&
       identical(pt28$replay$status, "identical") && rt28$ties$regions == 1L &&
       { a <- Filter(function(e) e$method == "ivw_mre", pair_payload(h28$dir, r28$pair_folder)$estimates)[[1]]$estimate; b <- Filter(function(e) e$method == "ivw_mre", pt28$estimates)[[1]]$estimate; !isTRUE(all.equal(a, b)) })
ui_state_set(h28$con, "pairs", list(list(ex = paste0("lib:", x28$trait), out = paste0("lib:", o28$trait), exName = p28$exposure_label, outName = p28$outcome_label, folder = r28$pair_folder, methods = list("ivw_mre", "egger"), ci = 0.95, pthr = 5e-8, simulated = FALSE, ledger = p28$ledger, anc_x = "EUR", anc_y = "EUR")))
ui_state_set(h28$con, "sens", list(list(parent = r28$pair_folder, kind = "ties", remove = list(), folder = rt28$pair_folder, label = rt28$label, kept = rt28$kept, regions = rt28$ties$regions, swaps = list(out = rt28$ties$out, `in` = rt28$ties[["in"]]))))
pk28 <- build_package(h28, c("report", "text", "strobe"), 140); htm28 <- paste(readLines(file.path(pk28$dir, "report.html"), warn = FALSE), collapse = "\n")
expect("tie report: the Methods say PLINK kept the tied variant first in the reference panel, as ieugwasr and the server do, that the sensitivity analysis left out 1 and added 1 instrument (Round 29 wording), and the Results give the sensitivity IVW",
       grepl("PLINK kept the one that comes first in the reference panel, as in ieugwasr::ld_clump_local and OpenGWAS server clumping", htm28, fixed = TRUE) && grepl("A sensitivity analysis that kept the variant with the larger |beta/SE| instead left out 1 of the primary instruments and added 1 other", htm28, fixed = TRUE) && grepl("(1 primary instrument left out, 1 other added; ", htm28, fixed = TRUE) && !grepl("decided the lead variant", htm28, fixed = TRUE) &&
       grepl("Sensitivity analysis for tied P values", htm28, fixed = TRUE) && !grepl("were ordered by the absolute value of beta/SE", htm28, fixed = TRUE))
expect("tie sensitivity refusals: no tie that changes a lead, server clumping, simulated traits",
       grepl("No tied P value changed an instrument", err_of(pair_input(paste0("lib:", lx$trait), "lib:Outcome for local", 5e-8, ties = "strongest"))) &&
       grepl("clumped on the OpenGWAS server", err_of(pair_input("lib:Server clumped 22", paste0("lib:", lo_sx$trait), 5e-8, ties = "strongest"))) &&
       grepl("Simulated traits", err_of(pair_input("expA", "outA", ties = "strongest"))))
ps28 <- pair_input("lib:Server clumped 22", paste0("lib:", lo_sx$trait), 5e-8)
expect("ties with server clumping: the ledger says the ties could not be checked (server = TRUE) and counts the instruments that share a P value",
       isTRUE(ps28$ledger$ties$server) && is.numeric(ps28$ledger$ties$tied))
expect("Round 31: the ledger says whether the smallest P is itself shared, and the wording names a storage floor only then",
       is.logical(ps28$ledger$ties$floor_tied) && length(ps28$ledger$ties$floor_tied) == 1L &&
       identical(p_store_phrase(list(floor_tied = TRUE, floor = 0)), "OpenGWAS stores P values with a limited number of digits, and the smallest ones as the same value, 0") &&
       identical(p_store_phrase(list(floor_tied = FALSE, floor = 0)), "OpenGWAS stores P values with a limited number of digits") &&
       !grepl("below 0", p_store_phrase(list(floor_tied = TRUE, floor = 0)), fixed = TRUE))
expect("ties: an outcome downloaded before Round 28 is refused for the tie sensitivity analysis with a clear message",
       { rp <- file.path(library_dir(), o28$trait, "recipe.json"); rj <- jsonlite::fromJSON(rp, simplifyVector = FALSE); bak <- readLines(rp, warn = FALSE); rj$lookup[["tie_alternatives"]] <- NULL
         writeLines(jsonlite::toJSON(rj, auto_unbox = TRUE, pretty = TRUE, null = "null"), rp); m <- err_of(pair_input(paste0("lib:", x28$trait), paste0("lib:", o28$trait), 5e-8, ties = "strongest")); writeLines(bak, rp); grepl("Download the outcome again", m) })
options(mrgui.ogw_backend = NULL); ogw_token_set(NULL)
Sys.unsetenv("MRGUI_LD_DIR")

# ---- Round 20: STROBE-MR checklist ----
expect("strobe: the item list has 20 items with 30 sub-items (10d in two parts), 43 rows", nrow(STROBE_ITEMS) == 43L && !anyDuplicated(STROBE_ITEMS$item) &&
       length(unique(sub("[a-e](-i+)?$", "", STROBE_ITEMS$item))) == 20L)
pk20 <- build_package(h19, c("report", "text", "refs", "strobe"), 140)
c19 <- lapply(ui_state_get(h19$con, "pairs"), function(p) pair_context(h19, p))
rows19 <- strobe_rows(c19, report_text(c19, "Clumped here"), list(aim = "Does X cause Y?", prereg = FALSE), c("report", "strobe"))
g19 <- function(i, col = "status") rows19[[col]][rows19$item == i]
expect("strobe: every row has a known status and the rows follow the checklist order", identical(rows19$item, STROBE_ITEMS$item) && all(rows19$status %in% c("FILLED", "PARTLY", "AUTHOR")))
expect("strobe: instrument selection is filled with the local clumping and the counts", identical(g19("4c"), "FILLED") && grepl("clumped on the analyst's computer with PLINK", g19("4c", "provides"), fixed = TRUE) && grepl("5 removed by clumping", g19("10a", "provides"), fixed = TRUE))
expect("strobe: the recorded aim is quoted, one pair needs no multiple-testing correction, no direction test means AUTHOR",
       identical(g19("3"), "PARTLY") && grepl("Does X cause Y?", g19("3", "provides"), fixed = TRUE) && identical(g19("6e"), "FILLED") && identical(g19("13c"), "AUTHOR"))
expect("strobe: items only the authors can write stay AUTHOR, and 13e asks for leave-one-out when it was not run",
       all(vapply(c("1", "2", "4e", "5", "16a", "16b", "16c", "18", "20"), function(i) identical(g19(i), "AUTHOR"), TRUE)) && identical(g19("13e"), "AUTHOR") && grepl("Turn on Leave-one-out", g19("13e", "provides"), fixed = TRUE))
expect("strobe: plots count as filled only when figures are in the package", identical(g19("11d"), "FILLED") && identical(strobe_rows(c19, report_text(c19, "x"), list(), c("text"))$status[rows19$item == "11d"], "PARTLY"))
c15 <- lapply(list(list(ex = "expA", out = "outA", exName = p8$exposure_label, outName = p8$outcome_label, folder = r15$pair_folder, methods = list("ivw_mre", "steiger"), ci = 0.95, pthr = 5e-8, simulated = TRUE)), function(p) pair_context(h15, p))
r15s <- strobe_rows(c15, report_text(c15, "S"), list(), c("strobe"))
expect("strobe: a Steiger run fills 13c, and a simulated study is marked as such", identical(r15s$status[r15s$item == "13c"], "FILLED") && isTRUE(attr(r15s, "simulated")) && !isTRUE(attr(rows19, "simulated")))
sf <- file.path(pk20$dir, "strobe_mr_checklist.docx"); zl <- utils::unzip(sf, list = TRUE)$Name
td20 <- tempfile(); utils::unzip(sf, exdir = td20); dx <- paste(readLines(file.path(td20, "word", "document.xml"), warn = FALSE), collapse = "")
expect("strobe: the package holds the checklist as a Word file with every item and the official citations",
       file.exists(sf) && "word/document.xml" %in% zl && grepl("STROBE-MR checklist", dx, fixed = TRUE) && grepl("10d-ii", dx, fixed = TRUE) && grepl("34702754", dx, fixed = TRUE) && grepl("34698778", dx, fixed = TRUE))
expect("strobe: the package reports the counts, which add up to 43", !is.null(pk20$strobe) && pk20$strobe$filled + pk20$strobe$partly + pk20$strobe$author == 43L && !any(grepl("was not built", pk20$notes)))

# ---- Round 21: feasibility engine ----
fr <- feas_rules(); spec_ids <- utils::read.csv(file.path(dirname(dirname(args_dir)), "mr_feasibility_rules.csv"), stringsAsFactors = FALSE)$rule_id
known_tests <- c("divw_condition_below", "several_pairs", "ancestry_differs", "steiger_data", "iv_below_min", "iv_below_recommended", "mean_f_below", "i2gx_below", "i2gx_near", "overlap", "palindromic_dropped", "palindromic_kept", "binary_exposure", "presso_nbdist", "heavy_runtime", "q_significant", "egger_intercept", "steiger_reversed")
expect("feasibility: every rule id is unique and comes from the project's rule list, every active rule has a known test and a source",
       !anyDuplicated(fr$rule_id) && all(fr$rule_id %in% spec_ids) && all(fr$test[fr$active_v1 == "yes"] %in% known_tests) && all(nzchar(fr$source)) && all(spec_ids %in% fr$rule_id))
fx_base <- pair_facts("expA", "outA")
fz <- feasibility(list(fx_base))
expect("feasibility: the demo pair (40 strong instruments) leaves every method available, IVW without any rule (a method whose package is not in this runtime is locked for that reason only, Round 70b)", all(vapply(fz$methods, function(x) x$state %in% c("ok", "check") || all(vapply(x$reasons, `[[`, "", "rule") == "PKG"), TRUE)) && identical(fz$methods$ivw_mre$state, "ok") && !length(fz$methods$ivw_mre$reasons))
mk <- function(...) modifyList(fx_base, list(...))
f3 <- feasibility(list(mk(instruments = 3)))
expect("feasibility: 3 instruments lock MR-PRESSO and radial MR-Egger (R20) and warn for MR-Egger (R21); IVW stays usable with the R21b warning",
       f3$methods$presso$state == "locked" && f3$methods$radegger$state == "locked" && f3$methods$egger$state == "check" && "R21" %in% vapply(f3$methods$egger$reasons, `[[`, "", "rule") &&
       f3$methods$ivw_mre$state == "check" && identical(vapply(f3$methods$ivw_mre$reasons, `[[`, "", "rule"), "R21b"))
f4 <- feasibility(list(mk(instruments = 4)))
expect("Round 30: R21b warns for IVW below 4 instruments only, and says why (heterogeneity cannot be estimated reliably)",
       !"R21b" %in% vapply(f4$methods$ivw_mre$reasons, `[[`, "", "rule") && grepl("cannot be estimated reliably", f3$methods$ivw_mre$reasons[[1]]$msg) && grepl("3 instruments", f3$methods$ivw_mre$reasons[[1]]$msg))
fw <- feasibility(list(mk(mean_f = 8.2, i2gx = 0.8)))
rl <- function(fe, m) vapply(fe$methods[[m]]$reasons, `[[`, "", "rule")
expect("feasibility: mean F below 10 warns every estimator except debiased IVW and MR-RAPS (R23); I2GX below 0.9 warns the Egger methods only (R24)",
       all(vapply(setdiff(FEAS_CAUSAL, c("divw", "raps")), function(m) "R23" %in% rl(fw, m), TRUE)) && !("R23" %in% rl(fw, "raps")) && !("R23" %in% rl(fw, "steiger")) && "R24" %in% rl(fw, "egger") && "R24" %in% rl(fw, "radegger") && !("R24" %in% rl(fw, "ivw_mre")))
expect("feasibility: the F message does not claim that F above 10 means no bias", grepl("does not rule out bias", fw$methods$ivw_mre$reasons[[1]]$msg, fixed = TRUE))
expect("Round 32: the F message says the Egger, median and mode methods are biased more and names selection in the same exposure GWAS",
       grepl("MR-Egger and the weighted median and mode more than IVW", fw$methods$ivw_mre$reasons[[1]]$msg, fixed = TRUE) && grepl("winner's curse", fw$methods$ivw_mre$reasons[[1]]$msg, fixed = TRUE))
fn92 <- feasibility(list(mk(i2gx = 0.92))); fn89 <- feasibility(list(mk(i2gx = 0.89))); fn96 <- feasibility(list(mk(i2gx = 0.96)))
expect("Round 32: R24b notes radial MR-Egger for I2GX from 0.9 to below 0.95 only, as information; MR-Egger gets no note there and R24 takes over below 0.9",
       "R24b" %in% rl(fn92, "radegger") && !("R24" %in% rl(fn92, "radegger")) && !("R24b" %in% rl(fn92, "egger")) && fn92$methods$radegger$state == "ok" &&
       !("R24b" %in% rl(fn89, "radegger")) && "R24" %in% rl(fn89, "radegger") && !("R24b" %in% rl(fn96, "radegger")) &&
       grepl("about 11%", Filter(function(r) r$rule == "R24b", fn92$methods$radegger$reasons)[[1]]$msg, fixed = TRUE))
freal <- mk(simulated = FALSE, ex_id = "lib:A", out_id = "lib:B", ukb_both = FALSE)
fo1 <- feasibility(list(freal)); fo2 <- feasibility(list(freal), overlap = setNames(list(list(answer = "none")), "lib:A | lib:B"))
fo3 <- feasibility(list(freal), overlap = setNames(list(list(answer = "some", pct = 20)), "lib:A | lib:B"))
# Round 35: R24 says where the MR-Egger bias goes, by the overlap answer; R21 adds the median note for 3 or 4 instruments.
fe24 <- function(ans) { ov <- if (is.null(ans)) list() else setNames(list(list(answer = ans)), "lib:A | lib:B")
  r <- feasibility(list(modifyList(freal, list(i2gx = 0.8))), overlap = ov)$methods$egger$reasons; r[[which(vapply(r, `[[`, "", "rule") == "R24")]]$msg }
expect("Round 35: R24 says diluted toward the null without declared overlap, toward the observational association with some or unknown overlap",
       grepl("diluted toward the null", fe24(NULL)) && grepl("diluted toward the null", fe24("none")) &&
       grepl("toward the observational association", fe24("some")) && grepl("toward the observational association", fe24("unknown")) && !grepl("\\{", fe24("some")))
# Round 37: dIVW is not warned for weak-instrument bias (it removes it) but warns when its condition number is below 20.
fd1 <- feasibility(list(mk(mean_f = 8.2, instruments = 30))); fd2 <- feasibility(list(mk(mean_f = 4, instruments = 9)))
expect("Round 37: R23 skips debiased IVW; R23b warns when (mean F - 1) x sqrt(k) is below 20, not otherwise",
       !("R23" %in% rl(fd1, "divw")) && "R23" %in% rl(fd1, "ivw_mre") && !("R23b" %in% rl(fd1, "divw")) && "R23b" %in% rl(fd2, "divw") &&
       grepl("is 9.0 \\(below 20\\)", fd2$methods$divw$reasons[[which(rl(fd2, "divw") == "R23b")]]$msg) && !("R23b" %in% rl(fd2, "ivw_mre")))
expect("Round 37: debiased IVW is offered with its schema, citation and Methods sentence",
       "divw" %in% names(param_schemas()) && identical(METHOD_REFS$divw, "ye2021") && grepl("doi:10.1214/20-AOS2027.$", ref_text(REFS$ye2021)))
expect("Round 38: MR-RAPS is offered with its two settings, citation and a separate setting name from debiased IVW",
       all(c("raps_dispersion", "loss") %in% names(param_schemas()$raps)) && identical(METHOD_REFS$raps, "zhao2020") && grepl("doi:10.1214/19-AOS1866.$", ref_text(REFS$zhao2020)) &&
       "dispersion" %in% names(param_schemas()$divw) && !("dispersion" %in% names(param_schemas()$raps)))
expect("Round 38: run_params passes the enum settings of the new methods and refuses values outside their schema",
       identical(run_params(list(loss = "tukey", raps_dispersion = "none", dispersion = "none"))[c("loss", "raps_dispersion", "dispersion")], list(loss = "tukey", raps_dispersion = "none", dispersion = "none")) &&
       is.null(run_params(list(loss = "bogus"))$loss) && identical(run_params(list(ivw_model = "fixed"))$ivw_model, "fixed"))
expect("Round 40: contamination mixture and MR-Lasso are offered with their settings, citations and the R21 instrument-count warning",
       all(c("psi", "ci_step") %in% names(param_schemas()$conmix)) && "lasso_dist" %in% names(param_schemas()$lasso) && identical(METHOD_REFS$conmix, "burgess2020") && identical(METHOD_REFS$lasso, "rees2019") &&
       "R21" %in% rl(f3, "conmix") && "R21" %in% rl(f3, "lasso") && identical(run_params(list(psi = 2, ci_step = 0.001, lasso_dist = "t-dist"))[c("psi", "ci_step", "lasso_dist")], list(psi = 2, ci_step = 0.001, lasso_dist = "t-dist")))
expect("Round 41: MR-Egger with SIMEX correction is offered with its citation, R21 coverage and as the R24 recommendation",
       "simex_b" %in% names(param_schemas()$egger_simex) && identical(METHOD_REFS$egger_simex, c("bowden2016i2", "lederer2006")) && "R21" %in% rl(f3, "egger_simex") &&
       grepl("SIMEX correction (sensitivity analysis)", feas_rules()$recommend[feas_rules()$rule_id == "R24"], fixed = TRUE) && !any(grepl("SIMEX correction (NOT BUILT)", feas_rules()$recommend, fixed = TRUE)) &&
       identical(run_params(list(simex_b = 300))$simex_b, 300L))
r21m <- function(n, m) { r <- feasibility(list(mk(instruments = n)))$methods[[m]]$reasons; r[[which(vapply(r, `[[`, "", "rule") == "R21")]]$msg }
expect("Round 35: R21 adds the median false-positive note for the weighted and simple median with 3 or 4 instruments only",
       grepl("about 10% instead of 5%", r21m(3, "wm")) && grepl("about 10% instead of 5%", r21m(4, "smed")) && !grepl("about 10%", r21m(5, "wm")) &&
       !grepl("about 10%", r21m(3, "egger")) && !grepl("\\{", r21m(5, "wm")))
expect("feasibility: sample overlap warns until answered 'none' (R28), and quotes a stated share", "R28" %in% rl(fo1, "ivw_mre") && !("R28" %in% rl(fo2, "ivw_mre")) && grepl("about 20%", fo3$methods$ivw_mre$reasons[[1]]$msg, fixed = TRUE))
expect("feasibility: different declared ancestries warn (R13)", "R13" %in% rl(feasibility(list(mk(anc_x = "EUR", anc_y = "EAS"))), "wm"))
fp <- feasibility(list(fx_base), params = list(nbdist = 30))
expect("feasibility: too few MR-PRESSO simulated datasets lock it with the fix (R31)", fp$methods$presso$state == "locked" && grepl("Raise the number of simulated datasets", fp$methods$presso$reasons[[which(rl(fp, "presso") == "R31")]]$msg, fixed = TRUE))
f2p <- feasibility(list(fx_base, pair_facts("expA", "outC")))
expect("feasibility: several pairs give the multiple-testing note once (R05b) and name the pair in pair-level messages", sum(rl(f2p, "ivw_mre") == "R05b") == 1L && grepl("Bonferroni", f2p$methods$ivw_mre$reasons[[1]]$msg, fixed = TRUE))
expect("feasibility: a binary exposure adds the interpretation note (R30), not a lock", "R30" %in% rl(feasibility(list(mk(scale_x = "log_or"))), "ivw_mre") && feasibility(list(mk(scale_x = "log_or")))$methods$ivw_mre$state == "ok")
# consistency with the adapters' own checks: a method is locked by the engine exactly when its adapter blocks
din <- demo_input("expA", "outA"); dd <- din$input$data[din$input$data$mr_keep, ]
agree <- TRUE
for (k in 2:6) {
  sub_in <- din$input; sub_in$data <- dd[seq_len(k), ]   # not modifyList: it would merge the data frame column by column
  fk <- feasibility(list(mk(instruments = k, mean_f = mean((dd$beta_x[1:k] / dd$se_x[1:k])^2), i2gx = feas_i2gx(dd$beta_x[1:k], dd$se_x[1:k]), steiger = steiger_readiness(list(input = sub_in, binary = NULL)))))
  for (m in FEAS_METHODS) { a <- param_adapters()[[m]]; blk <- identical(a$check(sub_in, resolve_params(a, list()))$status, "block")
    if (blk != identical(fk$methods[[m]]$state, "locked")) { agree <- FALSE; cat("  disagree:", m, "k =", k, "\n") } }
}
expect("feasibility: the engine and every adapter agree on what is blocked, for 2 to 6 instruments", agree)
expect("feasibility: results rules match the saved diagnostics (R25 heterogeneity)", {
  q <- Filter(function(d) d$method == "ivw_mre" && d$name == "cochran_q", pl10$diagnostics)[[1]]; adv <- feasibility_results(pl10)
  identical("R25" %in% vapply(adv, `[[`, "", "rule"), q$p < 0.05) && !is.null(pair_payload(h10$dir, r10$pair_folder)$advice) })
expect("feasibility: the Steiger result rule fires only when the direction is not clearly supported (R27)", {
  sg <- Filter(function(d) d$method == "steiger" && d$name == "steiger_direction", pl15$diagnostics)[[1]]
  identical("R27" %in% vapply(feasibility_results(pl15), `[[`, "", "rule"), !(sg$value == 1 && sg$p < 0.05)) })

# ---- Round 26: files without a sample-size or allele-frequency column (found while replicating Bowden 2016) ----
expect("an imported pair with no sample-size and no frequency column can be paired and run", {
  nx <- exd[, c("snp", "ea", "oa", "beta", "se", "p")]; ny <- exd[, c("snp", "ea", "oa", "beta", "se", "p")]; ny$beta <- 0.3 * nx$beta + rnorm(nrow(nx), 0, .01); ny$p <- 2 * pnorm(-abs(ny$beta / ny$se))
  f1 <- tempfile(fileext = ".csv"); f2 <- tempfile(fileext = ".csv"); utils::write.csv(nx, f1, row.names = FALSE); utils::write.csv(ny, f2, row.names = FALSE)
  m6 <- list(snp = "snp", ea = "ea", oa = "oa", beta = "beta", se = "se", p = "p")
  invisible(import_save(f1, "nx.csv", ",", names(nx), m6, modifyList(fct("NoN X", "exposure", "yes"), list(frq = "none"))))
  invisible(import_save(f2, "ny.csv", ",", names(ny), m6, modifyList(fct("NoN Y", "outcome", "no"), list(frq = "none"))))
  pn <- pair_input("lib:NoN X", "lib:NoN Y", pthr = 1e-4)
  pn$ledger$kept >= 2 && pn$ledger$kept + pn$ledger$dropped_palindromic + pn$ledger$dropped_mismatch == pn$ledger$in_outcome && all(is.na(pn$input$data$n_x)) })

# ---- Round 26: keep palindromic variants when both files are declared forward strand ----
sx26 <- exd[, c("snp", "ea", "oa", "beta", "se", "p")]; sy26 <- sx26; sy26$beta <- 0.3 * sx26$beta + rnorm(nrow(sx26), 0, .01); sy26$p <- 2 * pnorm(-abs(sy26$beta / sy26$se))
pal26 <- sum(paste0(sx26$ea, sx26$oa) %in% c("AT", "TA", "CG", "GC") & sx26$p < 1e-4)
m26 <- list(snp = "snp", ea = "ea", oa = "oa", beta = "beta", se = "se", p = "p")
imp26 <- function(df, nm, role, ind, strand) { f <- tempfile(fileext = ".csv"); utils::write.csv(df, f, row.names = FALSE)
  invisible(import_save(f, basename(f), ",", names(df), m26, modifyList(fct(nm, role, ind), list(frq = "none", strand = strand)))) }
imp26(sx26, "Fwd X", "exposure", "yes", "forward"); imp26(sy26, "Fwd Y", "outcome", "no", "forward"); imp26(sy26, "Unk Y", "outcome", "no", "unknown")
pf <- pair_input("lib:Fwd X", "lib:Fwd Y", pthr = 1e-4); pu <- pair_input("lib:Fwd X", "lib:Unk Y", pthr = 1e-4)
expect("strand: both files forward keeps every palindromic variant (action 1) and counts them", pal26 > 0 && identical(pf$ledger$strand, "forward") && pf$ledger$dropped_palindromic == 0 && pf$ledger$kept_palindromic == pal26 && pf$ledger$harmonise_action == 1L)
expect("strand: one file not declared forward drops them as before (action 2)", identical(pu$ledger$strand, "unknown") && pu$ledger$dropped_palindromic == pal26 && pu$ledger$kept_palindromic == 0 && pu$ledger$harmonise_action == 2L)
expect("strand: the import warning says palindromic variants are kept only when both files are forward strand", {
  f <- tempfile(fileext = ".csv"); utils::write.csv(sx26, f, row.names = FALSE); h6 <- import_read_head(f)
  any(grepl("unless both files are declared to be on the forward strand", import_validate(f, h6$sep, h6$columns, m26, modifyList(fct("w", "exposure", "yes"), list(frq = "none")))$warnings)) &&
  any(grepl("You declared the forward strand", import_validate(f, h6$sep, h6$columns, m26, modifyList(fct("w", "exposure", "yes"), list(frq = "none", strand = "forward")))$warnings)) })
h26 <- studio_new("Strand test"); r26 <- studio_run(h26, pf$exposure_label, pf$outcome_label, pf$input, c("ivw_mre"), idx = 1L)
ui_state_set(h26$con, "pairs", list(list(ex = "lib:Fwd X", out = "lib:Fwd Y", exName = pf$exposure_label, outName = pf$outcome_label, folder = r26$pair_folder, methods = list("ivw_mre"), ci = 0.95, pthr = 1e-4, simulated = FALSE, ledger = pf$ledger, anc_x = "EUR", anc_y = "EUR")))
c26 <- lapply(ui_state_get(h26$con, "pairs"), function(p) pair_context(h26, p)); t26 <- report_text(c26, "Strand test"); s26 <- strobe_rows(c26, t26, list(), c("strobe"))
expect("strand: Methods name action 1 and the kept palindromic variants, Limitations warn that the strand was not verified", {
  m <- paste(t26$methods, collapse = " "); l <- paste(t26$limitations, collapse = " ")
  grepl("action 1: the analyst declared that both datasets report alleles on the forward strand", m, fixed = TRUE) && grepl(sprintf("%d palindromic variants were kept", pal26), m, fixed = TRUE) &&
  !grepl("action 2", m, fixed = TRUE) && grepl("This was not verified", l, fixed = TRUE) })
expect("strand: STROBE 4c and 10a report the kept palindromic variants", grepl("declared forward strand (action 1)", s26$provides[s26$item == "4c"], fixed = TRUE) && grepl(sprintf("%d palindromic kept", pal26), s26$provides[s26$item == "10a"], fixed = TRUE))
expect("strand: the feasibility note R29b fires for kept palindromic variants and R29 does not", {
  fr <- feasibility(list(pair_facts("lib:Fwd X", "lib:Fwd Y", 1e-4)))$methods$ivw_mre$reasons; ids <- vapply(fr, `[[`, "", "rule"); "R29b" %in% ids && !("R29" %in% ids) })

# ---- Round 30: default IVW model (TwoSampleMR::mr_ivw) in the Methods, and the Limitations sentence below 4 variants ----
expect("Round 30: the Methods name the default IVW model (mr_ivw, SE not below fixed effect) and cite the guidelines", {
  m <- paste(t26$methods, collapse = " ")
  grepl("multiplicative random effects, with the residual standard error not allowed below 1", m, fixed = TRUE) && grepl("TwoSampleMR mr_ivw)", m, fixed = TRUE) &&
    grepl("Burgess 2013, Burgess 2023, Hemani 2018", m, fixed = TRUE) && !grepl("fewer than 4 variants", paste(t26$limitations, collapse = " ")) })
p3 <- pf$input; p3$data <- utils::head(p3$data[order(p3$data$se_x / abs(p3$data$beta_x)), ], 3)
h30 <- studio_new("Three variants"); r30 <- studio_run(h30, pf$exposure_label, pf$outcome_label, p3, c("ivw_mre"), idx = 1L)
ui_state_set(h30$con, "pairs", list(list(ex = "lib:Fwd X", out = "lib:Fwd Y", exName = pf$exposure_label, outName = pf$outcome_label, folder = r30$pair_folder, methods = list("ivw_mre"), ci = 0.95, pthr = 1e-4, simulated = FALSE, ledger = pf$ledger, anc_x = "EUR", anc_y = "EUR")))
c30 <- lapply(ui_state_get(h30$con, "pairs"), function(p) pair_context(h30, p)); t30 <- report_text(c30, "Three variants")
e30 <- pair_payload(h30$dir, r30$pair_folder)$estimates[[1]]
f30 <- suppressWarnings(TwoSampleMR::mr_ivw(p3$data$beta_x, p3$data$beta_y, p3$data$se_x, p3$data$se_y, TwoSampleMR::default_parameters()))
expect("Round 30: with 3 variants IVW still runs (equal to TwoSampleMR::mr_ivw) and the Limitations say heterogeneity could not be estimated reliably",
       e30$n_ivs_used == 3L && abs(e30$se - f30$se) < 1e-9 && abs(e30$estimate - f30$b) < 1e-9 &&
       grepl("In one pair, fewer than 4 variants were used, so the heterogeneity between the variants could not be estimated reliably", paste(t30$limitations, collapse = " "), fixed = TRUE))

# ---- Round 31: the Limitations name only the robust estimators that were run ----
lim_of <- function(meth, nm) { h <- studio_new(nm); r <- studio_run(h, pf$exposure_label, pf$outcome_label, pf$input, meth, idx = 1L)
  ui_state_set(h$con, "pairs", list(list(ex = "lib:Fwd X", out = "lib:Fwd Y", exName = pf$exposure_label, outName = pf$outcome_label, folder = r$pair_folder, methods = as.list(meth), ci = 0.95, pthr = 1e-4, simulated = FALSE, ledger = pf$ledger)))
  paste(report_text(lapply(ui_state_get(h$con, "pairs"), function(p) pair_context(h, p)), nm)$limitations, collapse = " ") }
l31a <- paste(t30$limitations, collapse = " "); l31b <- lim_of(c("ivw_mre", "wm"), "R31 median"); l31c <- lim_of(c("ivw_mre", "wm", "mode"), "R31 median mode"); l31d <- lim_of(c("ivw_mre", "smode"), "R31 mode")
expect("Round 31: with IVW (and MR-Egger) only, the Limitations do not mention median or mode estimators",
       !grepl("median", l31a, fixed = TRUE) && !grepl("mode estimators", l31a, fixed = TRUE) && grepl("cannot be proven from summary data.", l31a, fixed = TRUE))
expect("Round 31: a median estimator alone is described with its majority condition, a mode estimator alone with its plurality condition, both together with both",
       grepl("The median estimators relax the third assumption only if a majority of the instruments are valid.", l31b, fixed = TRUE) && !grepl("mode", l31b, fixed = TRUE) &&
       grepl("The mode estimators relax the third assumption only if a plurality of the instruments are valid.", l31d, fixed = TRUE) && !grepl("median", l31d, fixed = TRUE) &&
       grepl("The median and mode estimators relax the third assumption only under their own conditions (a majority or plurality of valid instruments).", l31c, fixed = TRUE))

# ---- Round 39: leave-one-out and single-variant analyses (part of IVW) ----
h39 <- studio_new("Leave one out"); wi39 <- pair_input("expA", "outA")
r39 <- studio_run(h39, wi39$exposure_label, wi39$outcome_label, wi39$input, c("ivw_mre", "egger", "loo"), idx = 1L)
p39 <- pair_payload(h39$dir, r39$pair_folder); k39 <- p39$estimates[[1]]$n_ivs_used
ui_state_set(h39$con, "pairs", list(list(ex = "expA", out = "outA", exName = wi39$exposure_label, outName = wi39$outcome_label, folder = r39$pair_folder, methods = as.list(c("ivw_mre", "egger", "loo")), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = wi39$ledger, anc_x = "EUR", anc_y = "EUR")))
c39 <- lapply(ui_state_get(h39$con, "pairs"), function(p) pair_context(h39, p)); lf39 <- loo_facts(c39[[1]])
expect("Round 39: leave-one-out runs with IVW, replays identically and gives one row per variant", identical(p39$replay$status, "identical") && nrow(lf39) == k39 && all(is.finite(lf39$loo_b)) && all(is.finite(lf39$wr)))
d39 <- wi39$input$data[wi39$input$data$mr_keep, ]; j39 <- match(lf39$id[1], d39$variant_id)
m39 <- TwoSampleMR::mr_ivw(d39$beta_x[-j39], d39$beta_y[-j39], d39$se_x[-j39], d39$se_y[-j39])
expect("Round 39: the stored leave-one-out estimate equals mr_ivw without that variant", abs(lf39$loo_b[1] - m39$b) < 1e-12 && abs(lf39$wr[1] - d39$beta_y[j39] / d39$beta_x[j39]) < 1e-12)
t39 <- report_text(c39, "Leave one out")
expect("Round 39: Results text and two supplementary legends describe the analysis", any(grepl("^Leave-one-out analysis .* the IVW estimate ranged from", t39$results)) && length(t39$supp[[1]]) == 2L &&
       grepl("^Supplementary Figure S1\\. Leave-one-out", t39$supp[[1]][1]) && grepl("^Supplementary Figure S2\\. Funnel plot", t39$supp[[1]][2]) && any(grepl("leave-one-out analysis", t39$methods, fixed = TRUE)))
pk39 <- build_package(h39, c("figs", "text", "tables", "report"), 140); fd39 <- file.path(pk39$dir, "figures")
expect("Round 39: the package has the leave-one-out and funnel plots, the supplementary sheet and both in the HTML report",
       all(file.exists(file.path(fd39, c("P1_leave_one_out.pdf", "P1_funnel.pdf")))) && any(grepl("Pair 1 leave-one-out", readLines(utils::unzip(file.path(pk39$dir, "supplement_tables.xlsx"), "xl/workbook.xml", exdir = tempfile("x39")), warn = FALSE), fixed = TRUE)) &&
       any(grepl("Supplementary figures", readLines(file.path(pk39$dir, "report.html"), warn = FALSE), fixed = TRUE)))
s39 <- strobe_rows(c39, t39, list(aim = "x", prereg = FALSE), c("report", "strobe"))
expect("Round 39: STROBE-MR 13e is filled when leave-one-out ran", identical(s39$status[s39$item == "13e"], "FILLED"))
big <- data.frame(id = sprintf("rs%d", 1:80), loo_b = seq(0.1, 0.5, length.out = 80), loo_se = 0.01, loo_p = 0.01, wr = 0, wr_se = 1, wr_p = 1)
expect("Round 39: above 60 variants the plot shows the 30 whose removal changes the estimate most", nrow(.loo_rows(big, 0.1)) == 30L && min(.loo_rows(big, 0.1)$loo_b) > 0.3)
expect("Round 39: the leave-one-out switch is excluded from reduced-set sensitivity runs and is not a causal method", !("loo" %in% FEAS_CAUSAL) && "loo" %in% FEAS_METHODS)

# ---- Round 42: outlier module (FR-90 to FR-103) ----
d42 <- demo_pair(args_dir)$input; out42 <- d42$data$variant_id[c(3, 11, 27)]; hit42 <- d42$data$variant_id %in% out42
d42$data$beta_y[hit42] <- d42$data$beta_y[hit42] + 8 * d42$data$se_y[hit42]
h42 <- studio_new("Outliers"); inp42 <- list(input = d42, exposure_label = "Exposure 42", outcome_label = "Outcome 42")
r42 <- studio_run(h42, "Exposure 42", "Outcome 42", d42, c("ivw_mre", "egger", "wm", "radial", "radegger", "lasso"), idx = 1L, params = list(ci_level = 0.95, nboot = 200L))
p42 <- pair_payload(h42$dir, r42$pair_folder)
expect("Round 42: detectors and re-analysis methods run and replay identically", all(vapply(r42$results, function(x) identical(x$status, "ok"), TRUE)) && identical(p42$replay$status, "identical"))
ra42 <- Filter(function(g) g$method == "radial" && g$name == "radial_alpha", p42$diagnostics)[[1]]
expect("Round 42: radial detectors test each variant at 0.05 divided by the number of variants by default, written in the script",
       abs(ra42$value - 0.05 / 40) < 1e-12 && grepl("divided by 40", ra42$note) && identical(pair_settings(h42$dir, r42$pair_folder)$alpha_correction, "bonferroni"))
sg42 <- outlier_signals(p42)
expect("Round 42: planted outliers give a heterogeneity signal; a detector not run gives no signal", isTRUE(sg42$q) && "q" %in% outlier_triggered(sg42) && is.na(sg42$presso))
s42 <- outlier_sets(p42)
expect("Round 42: one set per detector that ran, plus the consensus set", setequal(attr(s42, "detectors_run"), c("radial", "radegger")) && "consensus" %in% s42$set)
expect("Round 42: the radial IVW set holds the three planted outliers", all(out42 %in% s42$ids[[which(s42$set == "radial")]]))
expect("Round 42: the cap (20%) and floor (5) decide eligibility", all(s42$eligible == (s42$n_removed > 0 & s42$n_removed <= 8 & 40 - s42$n_removed >= 5)))
pays42 <- list(); k42 <- 1L
for (i in which(s42$eligible)) { k42 <- k42 + 1L; rr <- studio_run_reduced(h42, inp42, s42$ids[[i]], OUTLIER_REANALYSIS, 0.95, k42, params = list(ci_level = 0.95, nboot = 200L)); pays42[[s42$set[i]]] <- pair_payload(h42$dir, rr$pair_folder) }
sc42 <- outlier_scenarios(p42, s42, pays42); se42 <- outlier_select(sc42, outlier_triggered(sg42))
expect("Round 42: comparison has all instruments first, with Q, I2, Rucker Q', intercept and excess reduction", sc42$set[1] == "all" && all(c("q", "i2", "q_rucker", "int_p", "excess_reduction") %in% names(sc42)) && sc42$excess_reduction[1] == 0)
expect("Round 42: removing the planted outliers lowers Q by more than the number removed", sc42$excess_reduction[sc42$set == "radial"] > 3)
expect("Round 42: the rule picks a set that clears the Q signal (step 2) and never reads the causal estimate",
       se42$step == 2L && sc42$q_p[sc42$set == se42$set] >= 0.05 && identical(outlier_select(transform(sc42, ivw = -ivw, egger = 99, wm = NA), "q"), se42))
rel42 <- outlier_write(h42$dir, r42$pair_folder, p42, s42, sc42, se42)
fl42 <- utils::read.csv(file.path(h42$dir, rel42, "01_flagged", "outliers_flagged.csv")); cm42 <- utils::read.csv(file.path(h42$dir, rel42, "03_tables", "outlier_comparison.csv"))
expect("Round 42: flag ledger has one row per instrument with each detector's flag and the removal decision", nrow(fl42) == 40L && all(c("flagged_radial", "flagged_radegger", "n_detectors", "removed_in_selected_set") %in% names(fl42)) && !("flagged_lasso" %in% names(fl42)) && all(fl42$removed_in_selected_set[fl42$variant_id %in% out42] == "yes"))
expect("Round 42: comparison table marks the selected set and says the P values are descriptive", sum(cm42$decision == "selected by the rule") == 1L && all(grepl("descriptive only", cm42$note)))
rec42 <- outlier_record(r42$pair_folder, sg42, outlier_triggered(sg42), sc42, se42, NULL); rec42$chosen <- "all"; outlier_write_choice(h42$dir, rec42)
cm42b <- utils::read.csv(file.path(h42$dir, rel42, "03_tables", "outlier_comparison.csv")); fl42b <- utils::read.csv(file.path(h42$dir, rel42, "01_flagged", "outliers_flagged.csv"))
expect("Round 42: keeping all instruments is recorded as the analyst's choice beside the rule's", cm42b$decision[cm42b$set == "all"] == "chosen by the analyst" && cm42b$decision[cm42b$set == se42$set] == "selected by the rule, not adopted" && all(fl42b$removed_in_selected_set == "no"))
expect("Round 42: the study manifest still checks clean after the module wrote its files", { mc <- manifest_check(h42$dir); all(mc$status[grepl("08_outlier_analysis", mc$relative_path)] == "ok") && !any(mc$status %in% c("missing", "modified")) })
mk42 <- function(set, n, elig, qp, ip, agr, er) data.frame(set = set, label = set, n_removed = n, eligible = elig, q_p = qp, int_p = ip, presso_p = NA_real_, agreement = agr, excess_reduction = er, stringsAsFactors = FALSE)
sy42 <- mk42(c("all", "a", "b", "c"), c(0, 2, 2, 5), c(TRUE, TRUE, TRUE, TRUE), c(0.001, 0.2, 0.3, 0.6), c(0.01, 0.01, 0.2, 0.3), c(NA, 1, 2, 1), c(0, 4, 3, 9))
expect("Round 42: with two signals both must clear; fewest removed wins", outlier_select(sy42, c("q", "intercept"))$set == "b")
expect("Round 42: equal counts go to higher detector agreement", outlier_select(sy42, "q")$set == "b" && grepl("detector agreement", outlier_select(sy42, "q")$reason))
expect("Round 42: no set clears the signal, so the largest positive excess reduction is chosen (step 3)", { s <- sy42; s$q_p <- 0.001; r <- outlier_select(s, "q"); r$set == "c" && r$step == 3L })
expect("Round 42: no improvement keeps all instruments", { s <- sy42; s$q_p <- 0.001; s$excess_reduction <- c(0, -1, -2, 0); outlier_select(s, "q")$set == "all" })
expect("Round 42: no signal keeps all instruments and removes nothing", outlier_select(sy42, character())$set == "all")
expect("Round 42: an over-cap set is shown but never chosen", { s <- sy42; s$eligible <- c(TRUE, FALSE, FALSE, TRUE); outlier_select(s, "q")$set == "c" })

rec42$chosen <- se42$set; rec42$review <- "reviewed"; rec42$chosen_row <- Filter(function(x) identical(x$set, se42$set), rec42$scenarios)[[1]]
ce42 <- data.frame(method = "ivw_mre", estimate = 0.3, ci_lower = 0.2, ci_upper = 0.4, p = 0.001, scale = "beta", stringsAsFactors = FALSE)
tx42 <- outlier_results_text(rec42, ce42, "beta")
expect("Round 42: Results text names the signal, the rule's set, the removed variants and the descriptive Q P", grepl("started by Cochran's Q", tx42) && grepl("pre-specified rule chose the ", tx42) && all(vapply(rec42$chosen_row$ids, function(i) grepl(i, tx42, fixed = TRUE), TRUE)) && grepl("descriptive", tx42))
expect("Round 42: Methods text states the cap, floor, Bonferroni level, rule and that the primary used all instruments", all(vapply(c("20%", "at least 5", "divided by the number of variants", "without using the causal estimates", "primary analysis used all instruments"), function(k) grepl(k, OUTLIER_METHODS_TEXT, fixed = TRUE), TRUE)))
expect("Round 42: the radial Methods phrase says Bonferroni unless the correction is off", grepl("Bonferroni", .radial_level_txt(list(alpha = 0.05))) && grepl("no correction", .radial_level_txt(list(alpha = 0.01, alpha_correction = "none"))))

ui_state_set(h42$con, "outliers", list(rec42)); back42 <- ui_state_get(h42$con, "outliers")[[1]]
expect("Round 42: the saved outlier record keeps small P values (study state is stored at full precision)", isTRUE(abs(back42$scenarios[[1]]$q_p - rec42$scenarios[[1]]$q_p) <= 1e-12 * max(1, rec42$scenarios[[1]]$q_p)) && rec42$scenarios[[1]]$q_p < 1e-4)

# ---- Round 43: dominant variant and leave-subset-out checks (FR-105), R25 and R26 advice ----
sf43 <- subset_facts(p39); w43 <- d39$beta_x^2 / d39$se_y^2
expect("Round 43: the strongest variant's share of the IVW weight is stored with its leave-one-out estimate", !is.null(sf43) && identical(sf43$dom_id, d39$variant_id[which.max(w43)]) && abs(sf43$dom_share - max(w43) / sum(w43)) < 1e-12 && is.finite(sf43$dom_without))
expect("Round 43: leave-subset-out runs with 10 or more variants and replays identically (fixed seed)", sf43$lso && sf43$lso_n == 200L && sf43$lso_lo <= sf43$lso_med && sf43$lso_med <= sf43$lso_hi && sf43$lso_min <= sf43$lso_lo && identical(p39$replay$status, "identical"))
sd43 <- as.integer(sub("^set\\.seed\\(([0-9]+)\\)$", "\\1", grep("^set\\.seed\\(", readLines(Sys.glob(file.path(h39$dir, "03_pairs", r39$pair_folder, "02_scripts", "*loo*.R"))[1]), value = TRUE)[1]))
RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(sd43); dd43 <- .loo_core(d39, "mre_floor")
expect("Round 43: the stored quantiles equal a recomputation with the seed written in the script", is.finite(sd43) && abs(dd43$value[dd43$name == "lso_median"] - sf43$lso_med) < 1e-12)
lp43 <- .loo_core(d39[1:6, ], "mre_floor")
expect("Round 43: fewer than 10 variants give the dominant share but no leave-subset-out", "dominant_share" %in% lp43$name && !any(grepl("^lso_", lp43$name)))
expect("Round 43: Results text reports the strongest variant and the leave-subset-out spread", any(grepl("The strongest variant, .* carried .*% of the total IVW weight", t39$results)) && any(grepl("Leaving out random subsets", t39$results)))
fr43 <- feas_rules()
expect("Round 43: R25 names MR-RAPS, contamination mixture, MR-Lasso and the outlier analysis; R26 leaves out MR-RAPS (balanced pleiotropy only)",
       all(vapply(c("MR-RAPS", "contamination mixture", "MR-Lasso", "outlier analysis"), function(k) grepl(k, fr43$recommend[fr43$rule_id == "R25"], fixed = TRUE), TRUE)) && !grepl("MR-RAPS", fr43$recommend[fr43$rule_id == "R26"]) && grepl("MR-Lasso", fr43$recommend[fr43$rule_id == "R26"]))

# ---- Round 44: outlier comparison and agreement figures (FR-98) ----
ag44 <- outlier_agreement(rec42)
expect("Round 44: agreement matrix has one column per detector that ran and the planted outliers flagged by radial IVW", !is.null(ag44) && setequal(colnames(ag44$m), c("Radial IVW", "Radial MR-Egger")) && all(ag44$m[intersect(out42, rownames(ag44$m)), "Radial IVW"]))
expect("Round 44: the removed column marks exactly the adopted set's variants", setequal(rownames(ag44$m)[ag44$removed], intersect(rownames(ag44$m), unlist(Filter(function(x) identical(x$set, rec42$chosen), rec42$scenarios)[[1]]$ids))))
f44 <- tempfile(fileext = ".pdf"); ok44 <- tryCatch({ grDevices::pdf(f44, 7, 3); draw_outlier_comparison(rec42, "beta"); draw_outlier_agreement(ag44); grDevices::dev.off(); TRUE }, error = function(e) { try(grDevices::dev.off(), silent = TRUE); FALSE })
expect("Round 44: both figures draw without error", ok44 && file.size(f44) > 1000)
lg44 <- outlier_legends(rec42, list(p = list(exName = "X", outName = "Y")), 3L, ag44)
expect("Round 44: legends numbered from the given figure, saying the estimate was not used by the rule", length(lg44) == 3L && grepl("^Supplementary Figure S3\\.", lg44[1]) && grepl("^Supplementary Figure S4\\.", lg44[2]) && grepl("^Supplementary Figure S5\\. Radial", lg44[3]) && grepl("did not use", lg44[1]))

# ---- Round 45: bidirectional MR ----
rv45 <- pair_input("outB", "expB"); fw45 <- pair_input("expB", "outB")
expect("Round 45: the reverse demo pair uses the outcome trait's own instruments and swaps the labels", identical(rv45$exposure_label, "Simulated outcome B") && identical(rv45$outcome_label, "Simulated exposure B") && !length(intersect(rv45$input$data$variant_id, fw45$input$data$variant_id)))
h45 <- studio_new("Both ways"); m45 <- c("ivw_mre", "egger")
ra45 <- studio_run(h45, fw45$exposure_label, fw45$outcome_label, fw45$input, m45, idx = 1L); rb45 <- studio_run(h45, rv45$exposure_label, rv45$outcome_label, rv45$input, m45, idx = 2L)
ra45b <- pair_input("expA", "outA"); rc45 <- pair_input("outA", "expA")
rA45 <- studio_run(h45, ra45b$exposure_label, ra45b$outcome_label, ra45b$input, m45, idx = 3L); rB45 <- studio_run(h45, rc45$exposure_label, rc45$outcome_label, rc45$input, m45, idx = 4L)
pr45 <- function(ex, out, r, w) list(ex = ex, out = out, rev = w, exName = if (startsWith(ex, "exp")) DEMO_EXPOSURES$name[DEMO_EXPOSURES$id == ex] else DEMO_OUTCOMES$name[DEMO_OUTCOMES$id == ex], outName = if (startsWith(out, "exp")) DEMO_EXPOSURES$name[DEMO_EXPOSURES$id == out] else DEMO_OUTCOMES$name[DEMO_OUTCOMES$id == out], folder = r$pair_folder, methods = as.list(m45), ci = 0.95, pthr = 5e-8, simulated = TRUE)
ui_state_set(h45$con, "pairs", list(pr45("expB", "outB", ra45, FALSE), pr45("outB", "expB", rb45, TRUE), pr45("expA", "outA", rA45, FALSE), pr45("outA", "expA", rB45, TRUE)))
c45 <- lapply(ui_state_get(h45$con, "pairs"), function(p) pair_context(h45, p)); t45 <- report_text(c45, "Both ways")
expect("Round 45: forward and reverse pairs are matched", identical(bidir_pairs(c45), list(c(1L, 2L), c(3L, 4L))))
expect("Round 45: the reverse pair recovers the simulated reverse effect (0.10 for B) and none for A",
       { b <- c45[[2]]$ce; a <- c45[[4]]$ce; abs(b$estimate[b$method == "ivw_mre"] - 0.10) < 0.05 && b$p[b$method == "ivw_mre"] < 0.05 && a$p[a$method == "ivw_mre"] >= 0.05 })
expect("Round 45: Results say both directions for B and one direction for A", any(grepl("^Bidirectional analysis \\(Simulated exposure B .*Both directions gave P below 0.05", t45$results)) && any(grepl("^Bidirectional analysis \\(Simulated exposure A .*supports an effect of Simulated exposure A on Simulated outcome A but not", t45$results)))
expect("Round 45: Methods and Limitations describe bidirectional MR once", sum(t45$methods == BIDIR_METHODS_TEXT) == 1L && sum(t45$limitations == BIDIR_LIMITS_TEXT) == 1L)
expect("Round 45: verdict covers all four cases", identical(vapply(list(c(0.01, 0.5), c(0.5, 0.01), c(0.01, 0.01), c(0.5, 0.5)), function(x) bidir_verdict(x[1], x[2]), ""), c("forward", "reverse", "both", "neither")))
# ---- Round 46: PDF report ----
pk46 <- build_package(h45, c("report", "figs"))
pf46 <- file.path(h45$dir, grep("report\\.pdf$", pk46$files, value = TRUE))
expect("Round 46: the package has a PDF report next to the Word and HTML ones", length(pf46) == 1L && file.exists(pf46) && file.size(pf46) > 20000 && identical(readBin(pf46, "raw", 5), charToRaw("%PDF-")))
ff46 <- tempfile(fileext = ".pdf"); np46 <- pdf_write(ff46, list(list(type = "title", text = "T"), list(type = "p", text = paste(rep("word", 2000), collapse = " ")), list(type = "table", data = data.frame(a = 1:60, b = "x"))))
expect("Round 46: long text and tables flow onto further pages without error", file.exists(ff46) && np46 >= 3L && file.size(ff46) > 5000)

# ---- Round 47: radial plot and leave-one-out before and after outlier removal (FR-98) ----
lg47 <- outlier_legends(rec42, list(p = list(exName = "X", outName = "Y")), 5L, ag44, loo = TRUE)
expect("Round 47: legends are named and numbered in order: comparison, agreement, radial, leave-one-out", identical(names(lg47), c("comparison", "agreement", "radial", "loo")) && all(mapply(function(k, x) grepl(sprintf("^Supplementary Figure S%d\\.", k), x), 5:8, lg47)) && grepl("20% of them", lg47[["comparison"]], fixed = TRUE))
f47 <- tempfile(fileext = ".pdf"); ok47 <- tryCatch({ grDevices::pdf(f47, 7, 5); draw_outlier_radial(p42, rec42, "beta"); lf47 <- data.frame(loo_b = rnorm(30, 0.3, 0.01)); draw_outlier_loo(lf47, lf47[1:25, , drop = FALSE], 0.3, 0.29, "beta"); grDevices::dev.off(); TRUE }, error = function(e) { try(grDevices::dev.off(), silent = TRUE); FALSE })
expect("Round 47: radial and before-and-after figures draw without error", ok47 && file.size(f47) > 1000)
rr47 <- studio_run_reduced(h42, inp42, out42, OUTLIER_REANALYSIS, 0.95, 20L, params = list(ci_level = 0.95, nboot = 200L), keep_loo = TRUE)
expect("Round 47: an outlier set can carry its own leave-one-out analysis (one row per remaining variant)", { lf <- loo_facts(list(pay = pair_payload(h42$dir, rr47$pair_folder))); !is.null(lf) && nrow(lf) == 37L })

# ---- Round 48: instrument strength per outlier set (FR-95c) ----
d48 <- d42$data[d42$data$mr_keep, ]
expect("Round 48: mean F and I2GX are recomputed for every set from the remaining variants", all(c("mean_f", "i2gx", "strength_flag") %in% names(sc42)) &&
       abs(sc42$mean_f[1] - mean((d48$beta_x / d48$se_x)^2)) < 1e-9 && { k <- !(d48$variant_id %in% sc42$ids[[which(sc42$set == "radial")]]); abs(sc42$i2gx[sc42$set == "radial"] - TwoSampleMR::Isq(abs(d48$beta_x[k]), d48$se_x[k])) < 1e-12 })
sw48 <- sc42; sw48$mean_f[2] <- 8; sw48$i2gx[3] <- 0.5; sw48 <- outlier_strength(sw48[, setdiff(names(sw48), c("mean_f", "i2gx", "strength_flag"))], p42)
expect("Round 48: a set below the R23 or R24 threshold is flagged but stays eligible", { f <- outlier_strength(transform(sc42[, setdiff(names(sc42), c("mean_f", "i2gx", "strength_flag"))]), list(variants = lapply(p42$variants, function(v) { v$sx <- as.numeric(v$sx) * 5; v }))); all(grepl("mean F below 10", f$strength_flag)) && identical(f$eligible, sc42$eligible) })

# ---- Round 49: genes and other traits of flagged variants (FR-106, FR-112); folder layout (FR-101) ----
expect("Round 49: the module folder has the FR-101 layout with a README, Excel comparison and the scenario index", all(file.exists(file.path(h42$dir, rel42, c("README.txt", "01_flagged/outliers_flagged.csv", "02_scenarios/scenarios.csv", "03_tables/outlier_comparison.csv", "03_tables/outlier_comparison.xlsx")))))
rs49 <- rec42; rs49$scenarios <- lapply(rs49$scenarios, function(x) { x$ids <- as.list(sub("^demo:([0-9]+):A:G$", "rs\\1", unlist(x$ids))); x })
fake49 <- list(genes = function(rs) data.frame(rsid = rs, chr = "1", pos = 100, gene = paste0("G", seq_along(rs)), stringsAsFactors = FALSE),
               phewas = function(snps, p, jwt) data.frame(rsid = rep(snps[1], 4), id = c("own-1", "t-1", "t-2", "t-2"), trait = c("Own GWAS", "Height", "Waist", "Waist"), p = c(1e-20, 1e-10, 1e-9, 1e-12), stringsAsFactors = FALSE))
lk49 <- outlier_lookup(rs49, "jwt", fake49, exclude = "own-1"); f49 <- lk49$rows[lk49$rows$variant_id == outlier_flagged_ids(rs49)[1], ]
expect("Round 49: lookup gives nearest gene and other traits, excluding the pair's own GWAS and counting each trait once", nrow(lk49$rows) == length(outlier_flagged_ids(rs49)) && f49$n_other_traits == 2L && grepl("^Waist \\(P = 1.00e-12\\); Height", f49$top_other_traits) && !grepl("Own GWAS", f49$top_other_traits))
expect("Round 49: without a token genes are still found and the note says traits need a token", { l <- outlier_lookup(rs49, NULL, fake49); all(!is.na(l$rows$nearest_gene)) && all(is.na(l$rows$n_other_traits)) && any(grepl("OpenGWAS token", l$notes)) })
expect("Round 49: simulated variants without rsIDs give a clear message", grepl("no rsIDs", err_of(outlier_lookup(rec42, "jwt", fake49))))
outlier_write_lookup(h42$dir, r42$pair_folder, lk49); fl49 <- utils::read.csv(file.path(h42$dir, rel42, "01_flagged", "outliers_flagged.csv"))
expect("Round 49: the lookup is saved on its own and merged into the flag ledger", file.exists(file.path(h42$dir, rel42, "01_flagged", "flagged_annotations.csv")) && all(c("nearest_gene", "n_other_traits", "top_other_traits") %in% names(fl49)))
rl49 <- rs49; rl49$lookup <- list(rows = lapply(seq_len(nrow(lk49$rows)), function(i) as.list(lk49$rows[i, ])), date = "2026-11-18")
expect("Round 49: the report lists each flagged variant with its gene and number of other traits", grepl("Flagged variants, with nearest gene and number of other traits", outlier_lookup_text(rl49)) && grepl("G1; 2 other traits", outlier_lookup_text(rl49), fixed = TRUE))

# ---- Round 50: multivariable MR ----
h50 <- studio_new("Multivariable"); p50 <- mv_pair_input(c("expA", "expB"), "outA"); m50 <- c("mvivw", "mvegger", "mvmedian", "mvlasso")
r50 <- studio_run(h50, p50$exposure_label, p50$outcome_label, p50$input, m50, idx = 1L, params = list(ci_level = 0.95, mv_iter = 1000L))
pl50 <- pair_payload(h50$dir, r50$pair_folder); e50 <- .est_df(pl50); d50 <- e50[e50$estimand == "direct_effect", ]
expect("Round 50: the four MVMR methods run as scripts and replay identically", all(vapply(r50$results, function(x) identical(x$status, "ok"), TRUE)) && identical(pl50$replay$status, "identical"))
expect("Round 50: one direct effect per exposure and method, plus the MVMR-Egger intercept", nrow(d50) == 8L && setequal(d50$exposure_id, c("demo:expA", "demo:expB")) && sum(e50$estimand == "pleiotropy_intercept") == 1L)
dd50 <- p50$input$data; mi50 <- MendelianRandomization::mr_mvivw(MendelianRandomization::mr_mvinput(bx = as.matrix(dd50[, c("beta_x_1", "beta_x_2")]), bxse = as.matrix(dd50[, c("se_x_1", "se_x_2")]), by = dd50$beta_y, byse = dd50$se_y), nx = c(DEMO_EXPOSURES$n[1], DEMO_EXPOSURES$n[2]))
expect("Round 50: MVMR-IVW equals MendelianRandomization::mr_mvivw called directly", max(abs(d50$estimate[d50$method == "mvivw"] - mi50@Estimate)) < 1e-12)
expect("Round 52: the conditional F statistics and Q_A follow Sanderson et al. 2021 (zero covariance), without needing sample sizes", {
  bx <- as.matrix(dd50[, c("beta_x_1", "beta_x_2")]); sx <- as.matrix(dd50[, c("se_x_1", "se_x_2")]); J <- nrow(bx)
  f1 <- { d <- coef(lm(bx[, 1] ~ 0 + bx[, 2])); sum((bx[, 1] - d * bx[, 2])^2 / (sx[, 1]^2 + d^2 * sx[, 2]^2)) / (J - 1) }
  qa <- sum((dd50$beta_y - bx %*% mi50@Estimate)^2 / (dd50$se_y^2 + sx^2 %*% mi50@Estimate^2))
  dg <- Filter(function(g) g$method == "mvivw", pl50$diagnostics); cf <- vapply(Filter(function(g) g$name == "mv_cond_f", dg), function(g) g$value, 0)
  length(cf) == 2L && abs(cf[1] - f1) < 1e-8 && abs(Filter(function(g) g$name == "mv_q_a", dg)[[1]]$value - qa) < 1e-8 })
r53 <- studio_run(h50, "MV correlated", p50$outcome_label, p50$input, "mvivw", idx = 2L, params = list(ci_level = 0.95, mv_r_1_2 = 0.3)); pl53 <- pair_payload(h50$dir, r53$pair_folder)
expect("Round 53: with a phenotypic correlation the conditional F and Q_A use covariance r x se1 x se2, as MVMR::phenocov_mvmr", {
  bx <- as.matrix(dd50[, c("beta_x_1", "beta_x_2")]); sx <- as.matrix(dd50[, c("se_x_1", "se_x_2")]); J <- nrow(bx); r <- 0.3
  d <- coef(lm(bx[, 1] ~ 0 + bx[, 2])); f1 <- sum((bx[, 1] - d * bx[, 2])^2 / (sx[, 1]^2 + d^2 * sx[, 2]^2 - 2 * d * r * sx[, 1] * sx[, 2])) / (J - 1)
  b <- mi50@Estimate; qa <- sum((dd50$beta_y - bx %*% b)^2 / (dd50$se_y^2 + b[1]^2 * sx[, 1]^2 + b[2]^2 * sx[, 2]^2 + 2 * b[1] * b[2] * r * sx[, 1] * sx[, 2]))
  dg <- Filter(function(g) g$method == "mvivw", pl53$diagnostics)
  identical(pl53$replay$status, "identical") && abs(Filter(function(g) g$name == "mv_cond_f", dg)[[1]]$value - f1) < 1e-8 && abs(Filter(function(g) g$name == "mv_q_a", dg)[[1]]$value - qa) < 1e-8 })
expect("Round 53: the correlation is read back from the script, and an invalid correlation matrix is blocked with the reason", {
  st <- pair_settings(h50$dir, r53$pair_folder); v <- ADAPTER_MVIVW_V11$check(mv_pair_input(c("expA", "expB", "expC"), "outA")$input, list(mv_r_1_2 = 0.9, mv_r_1_3 = 0.9, mv_r_2_3 = -0.9))
  isTRUE(all.equal(st$mv_r_1_2, 0.3)) && st$mv_r_1_3 == 0 && identical(v$status, "block") && identical(v$codes, "FEAS_INVALID_CORRELATION") })
expect("Round 53: the methods text states the covariance assumption, with the correlation when one is set", grepl("zero covariance", .mv_cov_text(list(), c("A", "B"))) &&
  grepl("A and B r = 0.3", .mv_cov_text(list(mv_r_1_2 = 0.3), c("A", "B")), fixed = TRUE))
r54 <- studio_run(h50, "MV Q-min", p50$outcome_label, p50$input, "mvqhet", idx = 3L, params = list(ci_level = 0.95, mv_r_1_2 = 0.3)); pl54 <- pair_payload(h50$dir, r54$pair_folder); e54 <- .est_df(pl54)
expect("Round 54: MVMR Q-minimisation runs as a script, replays identically and gives one direct effect per exposure with a jackknife SE", identical(pl54$replay$status, "identical") &&
  nrow(e54) == 2L && all(e54$estimand == "direct_effect") && all(is.finite(e54$se) & e54$se > 0) && all(e54$ci_method == "wald"))
expect("Round 54: the Q-minimisation estimate minimises Q_A (lower than at MVMR-IVW) and Q_A at the estimate is at most its degrees of freedom once tau2 is added", {
  bx <- as.matrix(dd50[, c("beta_x_1", "beta_x_2")]); sx <- as.matrix(dd50[, c("se_x_1", "se_x_2")]); r <- 0.3
  qa <- function(b, t2 = 0) sum((dd50$beta_y - bx %*% b)^2 / (dd50$se_y^2 + b[1]^2 * sx[, 1]^2 + b[2]^2 * sx[, 2]^2 + 2 * b[1] * b[2] * r * sx[, 1] * sx[, 2] + t2))
  dg <- Filter(function(g) g$method == "mvqhet", pl54$diagnostics); t2 <- Filter(function(g) g$name == "mv_qhet_tau2", dg)[[1]]$value; b <- e54$estimate
  qa(b, t2) <= qa(mi50@Estimate, t2) + 1e-9 && t2 >= 0 && qa(b, t2) <= nrow(bx) - 2 + 1e-6 })
expect("Round 55: the Q-minimisation script pins boot by its CRAN version (1.3-32, the conda-forge build for R 4.5), so the re-run helper can install it", {
  h <- readLines(Sys.glob(file.path(h50$dir, "03_pairs", r54$pair_folder, "02_scripts", "*mvqhet*.R"))[1], n = 12)
  any(grepl("^# Package  : MendelianRandomization version 0\\.10\\.0; boot version 1\\.3-32$", h)) })
r54b <- studio_run(h50, "MV Q-min boot", p50$outcome_label, p50$input, "mvqhet", idx = 4L, params = list(ci_level = 0.95, mv_qhet_ci = "bootstrap", mv_qhet_iter = 60L)); e54b <- .est_df(pair_payload(h50$dir, r54b$pair_folder))
expect("Round 54: the bootstrap option gives BCa intervals around the same estimate, and the methods text names the method and its uncertainty", all(e54b$ci_method == "bootstrap") &&
  all(e54b$ci_lower < e54b$estimate & e54b$estimate < e54b$ci_upper) && isTRUE(all.equal(e54b$estimate, .est_df(pair_payload(h50$dir, studio_run(h50, "MV Q-min 0", p50$outcome_label, p50$input, "mvqhet", idx = 5L, params = list(ci_level = 0.95))$pair_folder))$estimate)) && {
  tx <- report_text(list(mv_context(h50, list(folder = r54b$pair_folder, exNames = list("A", "B"), methods = list("mvqhet"), outName = "Y"))), "Q")
  any(grepl("Q-statistic minimisation", tx$methods)) && any(grepl("bootstrap intervals \\(60 iterations, boot 1\\.3-32\\)", tx$methods)) })
expect("Round 55: mv_snpcov gives the covariance of single-variant slopes whose diagonal is exactly lm()'s squared SE, and the file reader skips non-dosage columns and reads PLINK --recode A files", {
  set.seed(5); n <- 400; G <- sapply(1:3, function(j) rbinom(n, 2, 0.3)); colnames(G) <- c("rs1", "rs2", "rs3"); X <- cbind(G %*% c(.2, .1, 0) + rnorm(n), G %*% c(0, .1, .2) + rnorm(n))
  cv <- mv_snpcov(G, X); se <- summary(lm(X[, 2] ~ G[, 3]))$coefficients[2, 2]
  e2 <- resid(lm(X[, 1] ~ G[, 2])); f2 <- resid(lm(X[, 2] ~ G[, 2])); c12 <- sum(e2 * f2) / ((n - 2) * sum((G[, 2] - mean(G[, 2]))^2))
  f <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(pid = 1001:1400, x1 = X[, 1], x2 = X[, 2], G), f, row.names = FALSE); fc <- mv_cov_from_file(f, c("x1", "x2"))
  fr <- tempfile(fileext = ".raw"); utils::write.table(data.frame(FID = 1:n, IID = 1:n, PAT = 0, MAT = 0, SEX = 1, PHENOTYPE = -9, x1 = X[, 1], x2 = X[, 2], rs1_A = G[, 1], rs2_G = G[, 2], rs3_T = G[, 3]), fr, sep = " ", row.names = FALSE, quote = FALSE)
  fp <- mv_cov_from_file(fr, c("x1", "x2"))
  identical(fp$variant_id, c("rs1", "rs2", "rs3")) && isTRUE(all.equal(fp$cov_x_1_2, cv$cov_x_1_2)) && setequal(attr(fp, "meta")$ignored, c("FID", "IID", "PAT", "MAT", "SEX", "PHENOTYPE")) &&
  abs(cv$cov_x_2_2[3] - se^2) < 1e-15 && abs(cv$cov_x_1_2[2] - c12) < 1e-15 && identical(fc$variant_id, c("rs1", "rs2", "rs3")) && identical(attr(fc, "meta")$ignored, "pid") && attr(fc, "meta")$people == 400L })
d55 <- p50$input$data; cv55 <- data.frame(variant_id = d55$variant_id, cov_x_1_1 = d55$se_x_1^2, cov_x_1_2 = 0.3 * d55$se_x_1 * d55$se_x_2, cov_x_2_2 = d55$se_x_2^2)
mv_cov_save(h50, c("expA", "expB"), cv55, "cohort.csv"); i55 <- mv_with_cov(h50, c("expA", "expB"), p50$input)
r55 <- studio_run(h50, "MV indiv", p50$outcome_label, i55, c("mvivw", "mvqhet"), idx = 6L, params = list(ci_level = 0.95)); pl55 <- pair_payload(h50$dir, r55$pair_folder)
expect("Round 55: a covariance table equal to 0.3 x se1 x se2 gives the same conditional F, Q_A and Q-minimisation as the phenotypic correlation 0.3, and is recorded as individual-level data", {
  v <- function(pl, m, n) vapply(Filter(function(g) g$method == m && g$name == n, pl$diagnostics), function(g) as.numeric(g$value), 0)
  identical(pl55$replay$status, "identical") && max(abs(v(pl55, "mvivw", "mv_cond_f") - v(pl53, "mvivw", "mv_cond_f"))) < 1e-10 && abs(v(pl55, "mvivw", "mv_q_a") - v(pl53, "mvivw", "mv_q_a")) < 1e-10 &&
    max(abs(.est_df(pl55)$estimate[.est_df(pl55)$method == "mvqhet"] - e54$estimate)) < 1e-8 && identical(Filter(function(g) g$name == "mv_pheno_cor" && g$method == "mvivw", pl55$diagnostics)[[1]]$note, "individual-level data") })
expect("Round 55: the covariance table is saved in 02_datasets and registered, a model with uncovered instruments is refused with the count, and clearing it returns to the correlations", {
  e <- mv_cov_get(h50, c("expA", "expB")); ok1 <- length(e) == 1L && file.exists(file.path(h50$dir, e[[1]]$file)) && startsWith(e[[1]]$file, "02_datasets/") && any(manifest_read(h50$dir)$relative_path == e[[1]]$file)
  bad <- tryCatch({ mv_attach_cov(p50$input, cv55[-(1:2), ]); "" }, error = function(x) conditionMessage(x))
  ok1 && grepl("^2 of the [0-9]+ instruments have no covariance", bad) && length(mv_cov_clear(h50, c("expA", "expB"))) == 0L && identical(mv_with_cov(h50, c("expA", "expB"), p50$input), p50$input) })
expect("Round 55: the methods text says the covariances came from individual-level data", grepl("computed from individual-level data", .mv_cov_text(list(), c("A", "B"), "individual-level data")))
# ---- Round 57: mediation ----
h57 <- studio_new("Mediation"); ms57 <- c("expC", "expD"); st57 <- c(list(list(role = "total")), lapply(ms57, function(m) list(role = "xm", m = m)), lapply(ms57, function(m) list(role = "direct", m = m)), list(list(role = "joint")))
pr57 <- lapply(seq_along(st57), function(k) { med <- c(st57[[k]], list(x = "expA", ms = ms57, y = "outA")); p <- mediation_pair_input(med); mv <- p$input$kind == "multi_iv"
  r <- studio_run(h57, p$exposure_label, p$outcome_label, p$input, if (mv) "mvivw" else c("ivw_mre", "egger"), idx = k, params = list(ci_level = 0.95))
  ex <- switch(med$role, total = "expA", xm = "expA", direct = c("expA", med$m), joint = c("expA", ms57)); out <- if (med$role == "xm") med$m else "outA"
  list(ex = ex, out = out, med = med, folder = r$pair_folder, exName = p$exposure_label, outName = p$outcome_label, exNames = as.list(p$exposure_labels), mv = mv, methods = as.list(if (mv) "mvivw" else c("ivw_mre", "egger")), replay = pair_payload(h57$dir, r$pair_folder)$replay$status) })
res57 <- mediation_run(h57, pr57); w57 <- demo_mediation_world("expA", ms57, "outA"); g57 <- function(m, me, q) res57[res57$mediator == m & res57$method == me & res57$quantity == q, ]
expect("Round 57: every mediation step runs as an ordinary pair and replays identically", all(vapply(pr57, function(p) identical(p$replay, "identical"), TRUE)) && length(pr57) == 6L)
expect("Round 57: the simulated mediation is recovered: indirect effect through C covers 0.4 x 0.2, through D covers 0, and the total is within 3 SE of 0.38 (one simulated draw)", {
  ic <- g57("Simulated exposure C", "product", "indirect"); id <- g57("Simulated exposure D", "product", "indirect"); tt <- res57[res57$quantity == "total", ]
  ic$ci_lower <= 0.08 && 0.08 <= ic$ci_upper && id$ci_lower <= 0 && 0 <= id$ci_upper && abs(tt$estimate - w57$truth$total) < 3 * tt$se })
expect("Round 57: the product, difference and proportion follow their formulas from the pair tables (delta method)", {
  e <- function(f, m) .est_df(pair_payload(h57$dir, f))[.est_df(pair_payload(h57$dir, f))$method == m, ]; tt <- e(pr57[[1]]$folder, "ivw_mre"); a <- e(pr57[[2]]$folder, "ivw_mre"); mv <- e(pr57[[4]]$folder, "mvivw")
  b <- mv[mv$exposure_id == "demo:expC", ]; d <- mv[mv$exposure_id == "demo:expA", ]; ip <- g57("Simulated exposure C", "product", "indirect"); pp <- g57("Simulated exposure C", "product", "proportion mediated"); pd <- g57("Simulated exposure C", "difference", "proportion mediated")
  abs(ip$estimate - a$estimate * b$estimate) < 1e-12 && abs(ip$se - sqrt(a$estimate^2 * b$se^2 + b$estimate^2 * a$se^2)) < 1e-12 && abs(pp$estimate - a$estimate * b$estimate / tt$estimate) < 1e-12 &&
    abs(pd$estimate - (1 - d$estimate / tt$estimate)) < 1e-12 && any(res57$mediator == "(all together)") })
expect("Round 57: the mediation script is written to 04_across_pairs, registered, and re-running it from the study folder gives the same table", {
  f <- file.path(h57$dir, "04_across_pairs", "mediation", "mediation.R"); old <- setwd(h57$dir); again <- sys.source(f, envir = new.env()); setwd(old)
  again <- utils::read.csv(file.path(h57$dir, "04_across_pairs", "mediation", "mediation_results.csv"), stringsAsFactors = FALSE)
  file.exists(f) && isTRUE(all.equal(again, res57, check.attributes = FALSE)) && all(c("04_across_pairs/mediation/mediation.R", "04_across_pairs/mediation/mediation_results.csv") %in% manifest_read(h57$dir)$relative_path) })
expect("Round 76: each mediation row carries its own scale (the exposure on a mediator in its units, proportions as proportions; test 3 labelled them log OR)", all(res57$scale[res57$quantity == "proportion mediated"] == "proportion") && all(res57$scale[res57$quantity != "proportion mediated"] == "beta"))
expect("Round 57: the check screen can describe every step, a mediator equal to the exposure is refused, and the results text reports the proportions", {
  f1 <- pair_facts("expA", "expC", 5e-8, mediation_pair_input(pr57[[2]]$med)); f2 <- mv_pair_facts(c("expA", "expC"), "outA", 5e-8, mediation_pair_input(pr57[[4]]$med))
  bad <- tryCatch({ mediation_pair_input(list(role = "total", x = "expA", ms = "expA", y = "outA")); "" }, error = function(e) conditionMessage(e)); tx <- mediation_results_text(res57, attr(res57, "spec"))
  f1$instruments == 50L && f2$instruments == 100L && grepl("must differ", bad) && any(grepl("^Through Simulated exposure C: .*proportion mediated [0-9]+%", tx)) && any(grepl("^All mediators together", tx)) })
expect("Round 57: the publication package text has the mediation methods, results, limitations and the Carter references", {
  ui_state_set(h57$con, "pairs", lapply(pr57, function(p) p[setdiff(names(p), "replay")])); pk57 <- build_package(h57, c("report", "text", "refs"), 140)
  hs <- paste(readLines(file.path(pk57$dir, "report.html"), warn = FALSE), collapse = "\n")
  grepl("Mediation was assessed with Mendelian randomization", hs) && grepl("Through Simulated exposure C", hs) && grepl("assume no interaction between the exposure and the mediator", hs) && grepl("Understanding the consequences of education inequality", hs) && grepl("Mendelian randomisation for mediation analysis", hs) })
# ---- Round 58: more MendelianRandomization estimators ----
h58 <- studio_new("MR methods"); p58 <- pair_input("expA", "outA"); m58 <- c("maxlik", "mbe", "cml", "robust_ivw", "pivw")
r58 <- studio_run(h58, p58$exposure_label, p58$outcome_label, p58$input, m58, idx = 1L, params = list(ci_level = 0.95, mbe_iter = 1000L, cml_pert = 50L)); pl58 <- pair_payload(h58$dir, r58$pair_folder); e58 <- .est_df(pl58)
expect("Round 58: maximum likelihood, MBE, MR-cML, MR-Robust and pIVW run as scripts, replay identically and cover the simulated effect 0.30", identical(pl58$replay$status, "identical") &&
  all(vapply(r58$results, function(x) identical(x$status, "ok"), TRUE)) && setequal(e58$method, m58) && all(e58$ci_lower <= 0.3 & 0.3 <= e58$ci_upper))
expect("Round 58: maximum likelihood and MR-Robust equal MendelianRandomization called directly", { d <- p58$input$data; mi <- MendelianRandomization::mr_input(d$beta_x, d$se_x, d$beta_y, d$se_y)
  abs(e58$estimate[e58$method == "maxlik"] - MendelianRandomization::mr_maxlik(mi)@Estimate) < 1e-10 && abs(e58$estimate[e58$method == "robust_ivw"] - MendelianRandomization::mr_ivw(mi, robust = TRUE, penalized = FALSE)@Estimate) < 1e-10 })
expect("Round 58: MR-cML and MVMR-cML are blocked with the reason when sample sizes are missing", { q <- p58$input; q$data$n_x <- NA; m <- mv_pair_input(c("expA", "expB"), "outA")$input; m$data$n_y <- NULL
  identical(ADAPTER_CML_V11$check(q, resolve_params(ADAPTER_CML_V11, list()))$codes, "FEAS_NEEDS_N") && identical(ADAPTER_MVCML_V11$check(m, resolve_params(ADAPTER_MVCML_V11, list()))$codes, "FEAS_NEEDS_N") })
# ---- Round 59: TwoSampleMR estimators and diagnostics ----
m59 <- c("egger_boot", "pwm", "smode_nome", "wmode_nome", "rucker", "sign")
r59 <- studio_run(h58, p58$exposure_label, p58$outcome_label, p58$input, m59, idx = 2L, params = list(ci_level = 0.95, eb_nboot = 200L, pwm_nboot = 200L, smn_nboot = 200L, wmn_nboot = 200L)); pl59 <- pair_payload(h58$dir, r59$pair_folder); e59 <- .est_df(pl59)
expect("Round 59: bootstrap Egger, penalised weighted median, NOME modes and Rucker run as scripts, replay identically and cover the simulated effect 0.30", identical(pl59$replay$status, "identical") &&
  all(vapply(r59$results, function(x) identical(x$status, "ok"), TRUE)) && { ce <- e59[e59$estimand == "causal_effect", ]; setequal(ce$method, setdiff(m59, "sign")) && all(ce$ci_lower <= 0.3 & 0.3 <= ce$ci_upper) })
expect("Round 59: the sign test gives a diagnostic only, Rucker reports Q, Q' and the selected model, and bootstrap Egger adds its intercept", {
  g <- function(n) Filter(function(x) x$name == n, pl59$diagnostics); !any(e59$method == "sign") && length(g("sign_concordance")) == 1L && all(c("q_ivw", "q_rucker", "q_diff", "rucker_model") %in% vapply(pl59$diagnostics, function(x) x$name, "")) &&
    any(e59$method == "egger_boot" & e59$estimand == "pleiotropy_intercept") })
expect("Round 59: the funnel figure has a precision-weighted density panel and its legend says so", { f <- tempfile(fileext = ".png"); lf <- data.frame(wr = rnorm(20, 0.3, 0.05), wr_se = runif(20, 0.02, 0.06))
  grDevices::png(f); .draw_funnel(lf, list()); grDevices::dev.off(); file.exists(f) && grepl("Right: density", paste(deparse(.report_text_uni), collapse = " ")) })
# ---- Round 60: MRMix ----
r60 <- studio_run(h58, p58$exposure_label, p58$outcome_label, p58$input, "mrmix", idx = 3L, params = list(ci_level = 0.95)); pl60 <- pair_payload(h58$dir, r60$pair_folder); e60 <- .est_df(pl60)
expect("Round 60: MRMix runs as a script, replays identically, covers the simulated effect 0.30 and keeps its standardised estimate", identical(pl60$replay$status, "identical") && nrow(e60) == 1L &&
  e60$ci_lower <= 0.3 && 0.3 <= e60$ci_upper && any(vapply(pl60$diagnostics, function(g) identical(g$name, "mrmix_theta_std"), TRUE)))
expect("Round 60: MRMix is blocked with the reason without allele frequencies or sample sizes", { q <- p58$input; q$data$eaf_x <- NA; q$data$eaf_y <- NA; q2 <- p58$input; q2$data$n_y <- NA
  identical(ADAPTER_MRMIX_V11$check(q, list())$codes, "FEAS_NEEDS_EAF") && identical(ADAPTER_MRMIX_V11$check(q2, list())$codes, "FEAS_NEEDS_N") })
# ---- Round 61: MR-GRIP ----
r61 <- studio_run(h58, p58$exposure_label, p58$outcome_label, p58$input, "grip", idx = 4L, params = list(ci_level = 0.95)); pl61 <- pair_payload(h58$dir, r61$pair_folder); e61 <- .est_df(pl61)
expect("Round 61: MR-GRIP runs as a script, replays identically, equals TwoSampleMR::mr_grip and is unchanged when an allele is recoded", {
  d <- p58$input$data; g <- TwoSampleMR::mr_grip(d$beta_x, d$beta_y, d$se_x, d$se_y, TwoSampleMR::default_parameters()); d2 <- d; d2$beta_x[1:5] <- -d2$beta_x[1:5]; d2$beta_y[1:5] <- -d2$beta_y[1:5]
  g2 <- TwoSampleMR::mr_grip(d2$beta_x, d2$beta_y, d2$se_x, d2$se_y, TwoSampleMR::default_parameters()); ce <- e61[e61$estimand == "causal_effect", ]
  identical(pl61$replay$status, "identical") && abs(ce$estimate - g$b) < 1e-10 && abs(g2$b - g$b) < 1e-12 && any(e61$estimand == "pleiotropy_intercept") })
# ---- Round 68b: IVW after Steiger filtering ----
in68b <- p58$input; uv <- which(in68b$data$variant_id %in% .usable(in68b$data)$variant_id)[1:3]
in68b$data$beta_y[uv] <- 6 * in68b$data$beta_x[uv]   # three variants that explain more variance in the outcome than in the exposure
r68b <- studio_run(h58, p58$exposure_label, p58$outcome_label, in68b, "ivw_steiger", idx = 6L, params = list(ci_level = 0.95)); pl68b <- pair_payload(h58$dir, r68b$pair_folder); e68b <- .est_df(pl68b)
expect("Round 68b: IVW after Steiger filtering equals TwoSampleMR::steiger_filtering then mr_ivw (3 variants removed), replays identically and lists the removed variants", {
  d <- .usable(in68b$data)
  td <- data.frame(SNP = d$variant_id, beta.exposure = d$beta_x, se.exposure = d$se_x, samplesize.exposure = d$n_x, pval.exposure = 2 * stats::pnorm(-abs(d$beta_x / d$se_x)),
                   beta.outcome = d$beta_y, se.outcome = d$se_y, samplesize.outcome = d$n_y, pval.outcome = 2 * stats::pnorm(-abs(d$beta_y / d$se_y)), units.exposure = NA, units.outcome = NA,   # no units: r2 from beta, se and n, as the app's Steiger test
                   id.exposure = "x", id.outcome = "y", exposure = "x", outcome = "y", mr_keep = TRUE, stringsAsFactors = FALSE)
  sf <- suppressMessages(TwoSampleMR::steiger_filtering(td)); k <- sf[sf$steiger_dir, ]; f <- TwoSampleMR::mr_ivw(k$beta.exposure, k$beta.outcome, k$se.exposure, k$se.outcome)
  dg <- pl68b$diagnostics; gv <- function(n) dg[vapply(dg, function(g) identical(g$name, n), TRUE)][[1]]
  identical(pl68b$replay$status, "identical") && abs(e68b$estimate - f$b) < 1e-10 && abs(e68b$se - f$se) < 1e-10 && gv("steiger_kept")$value == nrow(k) &&
    gv("steiger_removed")$value == 3 && setequal(strsplit(gv("steiger_removed")$note, " ")[[1]], sf$SNP[!sf$steiger_dir]) })
# ---- Round 62, Round 70e: BWMR, MR Studio's own implementation of the published algorithm ----
r62 <- studio_run(h58, p58$exposure_label, p58$outcome_label, p58$input, "bwmr", idx = 5L, params = list(ci_level = 0.95)); pl62 <- pair_payload(h58$dir, r62$pair_folder); e62 <- .est_df(pl62)
sc62 <- readLines(Sys.glob(file.path(h58$dir, "03_pairs", r62$pair_folder, "02_scripts", "*_bwmr.R")))
expect("Round 70e: BWMR runs as a script that contains the whole algorithm and needs no package, replays identically and covers the simulated effect 0.30",
       identical(pl62$replay$status, "identical") && nrow(e62) == 1L && e62$ci_lower <= 0.3 && 0.3 <= e62$ci_upper &&
       any(grepl("^bwmr_mrs <- function", sc62)) && !any(grepl("BWMR::", sc62, fixed = TRUE)) && any(grepl("none beyond base R", sc62, fixed = TRUE)))
local({ eval(parse(text = BWMR_MRS_SRC)); set.seed(62); n <- 30; sx <- runif(n, .01, .03); g <- rnorm(n, .08, .04); sy <- runif(n, .01, .04); G <- .3 * g + rnorm(n, 0, sy); G[3] <- G[3] + .4
  f <- bwmr_mrs(g, G, sx, sy)
  expect("Round 70e: BWMR converges, down-weights the planted outlier and gives a variance larger than the mean-field one",
         isTRUE(f$converged) && f$weights[3] < 0.5 && all(f$weights[-3] > 0.5) && f$se > f$se_mfvb) })

# ---- Round 63: bidirectional cML ----
if (requireNamespace("BiDirectCausal", quietly = TRUE)) {
h63 <- studio_new("BiDir cML"); a63 <- pair_input("expB", "outB"); b63 <- pair_input("outB", "expB")
f63 <- studio_run(h63, a63$exposure_label, a63$outcome_label, a63$input, "ivw_mre", idx = 1L)$pair_folder; g63 <- studio_run(h63, b63$exposure_label, b63$outcome_label, b63$input, "ivw_mre", idx = 2L)$pair_folder
pr63 <- list(list(ex = "expB", out = "outB", folder = f63, exName = "B", outName = "outcome B", rev = FALSE), list(ex = "outB", out = "expB", folder = g63, exName = "outcome B", outName = "B", rev = TRUE))
res63 <- bidir_cml_run(h63, pr63)[[1]]
expect("Round 63: BiDirMRcML recovers both simulated directions (B on outcome B 0.25, back 0.10) from the forward and reverse pairs", { g <- function(d) res63[res63$method == "BiDirMRcML" & res63$version == "S.DP" & res63$direction == d, ]
  is.data.frame(res63) && g("XtoY")$ci_lower <= 0.25 && 0.25 <= g("XtoY")$ci_upper && g("YtoX")$ci_lower <= 0.10 && 0.10 <= g("YtoX")$ci_upper })
expect("Round 63: the bidirectional script is registered, re-running it gives the same table, and the text labels BiDirCDcML as standardised", {
  f <- file.path(h63$dir, "04_across_pairs", "bidirectional_cml", paste0(f63, ".R")); old <- setwd(h63$dir); sys.source(f, envir = new.env()); setwd(old)
  again <- utils::read.csv(file.path(h63$dir, "04_across_pairs", "bidirectional_cml", paste0(f63, "_results.csv")))
  isTRUE(all.equal(again, res63, check.attributes = FALSE)) && any(manifest_read(h63$dir)$relative_path == file.path("04_across_pairs", "bidirectional_cml", paste0(f63, ".R"))) && grepl("standardised", bidir_cml_text(res63)) })
} else cat("SKIP  Round 63 (bidirectional cML): package BiDirectCausal is not installed in this runtime\n")
# ---- Round 64: LD scores and LD score regression ----
local({
  set.seed(64); n <- 61L; m <- 40L; g <- matrix(rbinom(n * m, 2, 0.3), n, m); g[, 5] <- g[, 4]; g[3, 7] <- NA; g[, 9] <- 0   # a copy, a missing value, a monomorphic variant
  for (j in 2:m) if (j != 5 && j != 9) { k <- runif(n) < 0.6; g[k, j] <- g[k, j - 1] }   # LD between neighbours
  enc <- function(x) { code <- ifelse(is.na(x), 1L, c(3L, 2L, 0L)[x + 1L]); code <- c(code, rep(0L, (4 - n %% 4) %% 4)); q <- matrix(code, 4); as.raw(q[1, ] + 4L * q[2, ] + 16L * q[3, ] + 64L * q[4, ]) }
  pre <- file.path(tempdir(), "r64"); con <- file(paste0(pre, ".bed"), "wb"); writeBin(as.raw(c(0x6c, 0x1b, 0x01)), con); for (j in 1:m) writeBin(enc(g[, j]), con); close(con)
  bp <- cumsum(sample(20000:60000, m)); writeLines(sprintf("22\trs%d\t0\t%d\tA\tG", 1:m, bp), paste0(pre, ".bim")); writeLines(sprintf("f%d i%d 0 0 0 -9", 1:n, 1:n), paste0(pre, ".fam"))
  d <- ldsc_l2_bfile(pre, wind = 2e5)
  keep <- setdiff(1:m, 9); gi <- g[, keep]; for (j in seq_len(ncol(gi))) gi[is.na(gi[, j]), j] <- mean(gi[, j], na.rm = TRUE)
  r2 <- suppressWarnings(stats::cor(gi))^2; u <- r2 - (1 - r2) / (n - 2); u[abs(outer(bp[keep], bp[keep], "-")) > 2e5] <- 0
  expect("Round 64: LD scores equal the LDSC estimator computed directly (corrected r2 summed within the window; missing set to the mean; monomorphic dropped)",
         nrow(d) == m - 1L && !("rs9" %in% d$SNP) && max(abs(d$L2 - rowSums(u))) < 1e-10)
  expect("Round 64: the decoded genotypes give the allele frequencies of the data", isTRUE(all.equal(d$MAF[1], min(mean(g[, 1]) / 2, 1 - mean(g[, 1]) / 2))))
  hm <- data.frame(SNP = c("rs1", "rs2", "rs3", "rs4", "rs5"), A1 = c("A", "C", "A", "G", "T"), A2 = c("G", "T", "C", "A", "G"), stringsAsFactors = FALSE)
  ds <- data.frame(snp = c("rs1", "rs2", "rs3", "rs4", "rs5", "rs6"), ea = c("A", "T", "A", "G", "T", "A"), oa = c("G", "C", "G", "A", "G", "C"), beta = c(0.2, 0.3, 0.1, 0.4, 0.5, 0.1), se = 0.1, eaf = c(0.3, 0.4, 0.2, 0.005, 0.5, 0.3), n = c(1000, 1000, 1000, 1000, 500, 1000), stringsAsFactors = FALSE)
  mu <- ldsc_munge(ds, hm); led <- attr(mu, "ledger")
  expect("Round 64: preparation keeps HapMap3 variants with matching alleles, signs Z for the list's A1, drops MAF < 0.01 and low N (munge_sumstats rules)",
         identical(mu$SNP, c("rs1", "rs2")) && isTRUE(all.equal(mu$Z, c(2, -3))) && led$hapmap3 == 5L && led$alleles_match == 4L && led$maf == 3L && led$kept == 2L)
  expect("Round 64: preparation refuses a dataset without rsIDs or without sample size",
         inherits(tryCatch(ldsc_munge(ds[, setdiff(names(ds), "snp")], hm), error = function(e) e), "error") && inherits(tryCatch(ldsc_munge(ds[, setdiff(names(ds), "n")], hm), error = function(e) e), "error"))
  sc <- ldsc_script("p1", c("02_datasets/ldsc/a.sumstats.gz", "02_datasets/ldsc/b.sumstats.gz"), c("A", "B"), "/ld", "official", c(NA, 0.4), c(NA, 0.1))
  expect("Round 64: the LDSC script parses, pins GenomicSEM and writes the liability-scale prevalences", !inherits(tryCatch(parse(text = sc), error = function(e) e), "error") && any(grepl(PIN_GENOMICSEM, sc)) && any(grepl("c(NA, 0.4)", sc, fixed = TRUE)))
  res <- data.frame(quantity = c("h2", "h2", "rg", "genetic_covariance", "intercept", "intercept", "cross_trait_intercept"), trait = c("A", "B", "both", "both", "A", "B", "both"),
                    estimate = c(0.44, 0.24, -0.17, -0.06, 1.3, 1.07, -0.128), se = c(0.02, 0.007, 0.018, 0.007, 0.057, 0.019, 0.013), p = c(1e-50, 1e-60, 3.7e-22, 1e-15, 1e-7, 1e-4, 2e-24),
                    ci_lower = -0.2, ci_upper = -0.14, scale = "observed", mean_chi2 = NA, snps = 1173569, stringsAsFactors = FALSE); attr(res, "labels") <- c(x = "A", y = "B")
  expect("Round 64: the results text gives heritabilities, genetic correlation and the cross-trait intercept with its reading", grepl("genetic correlation -0.170 (SE 0.018)", ldsc_text(res), fixed = TRUE) && grepl("overlapping samples", ldsc_text(res)))
  dd <- file.path(tempdir(), "ldsc_ref64"); dir.create(dd, showWarnings = FALSE)
  expect("Round 64: with nothing installed the status says so", { st <- ldsc_ref_status(dd); !st$hm3 && !st$official && !length(st$computed) })
})
# ---- Round 65: LHC-MR ----
local({
  ldpos <- data.frame(CHR = c(1, 1, 6, 6, 6), POS = c(1000, 2000, 28.4e6, 30e6, 33.6e6), RSID = paste0("rs", 1:5), stringsAsFactors = FALSE)
  d <- data.frame(snp = c(paste0("rs", 1:5), "rs9"), ea = "A", oa = "G", beta = c(0.02, -0.01, 0.03, 0.5, 0.01, 0.1), se = 0.01, eaf = c(0.3, 0.6, 0.2, 0.4, 0.1, 0.2), n = 1e5, stringsAsFactors = FALSE)
  m <- lhcmr_prepare(d, ldpos); led <- attr(m, "ledger")
  expect("Round 65: LHC-MR preparation keeps variants of the authors' LD file, takes chromosome and position from it and leaves out HLA (chr6 28.5-33.5 Mb)",
         identical(m$SNP, c("rs1", "rs2", "rs3", "rs5")) && identical(m$POS, c(1000, 2000, 28.4e6, 33.6e6)) && led$in_ld_file == 5L && led$hla_removed == 1L && isTRUE(all.equal(m$TSTAT, m$BETA / m$SE)) && isTRUE(all.equal(m$MAF[2], 0.4)))
  expect("Round 65: LHC-MR preparation refuses a dataset without sample size", inherits(tryCatch(lhcmr_prepare(d[, names(d) != "n"], ldpos), error = function(e) e), "error"))
  sc <- lhcmr_script("p1", c("02_datasets/lhcmr/a.tsv.gz", "02_datasets/lhcmr/b.tsv.gz"), c("A", "B"), "/ld.csv", "/rho.csv", "/ldsc", "/hm3", 7L, 1L, bfile = "/panel/EUR", plink = "/bin/plink")
  expect("Round 65: the LHC-MR script parses, pins lhcMR and GenomicSEM, sets the seed and clumps locally", !inherits(tryCatch(parse(text = sc), error = function(e) e), "error") && any(grepl(PIN_LHCMR, sc)) && any(grepl(PIN_GENOMICSEM, sc)) && any(grepl("set.seed(seed)", sc, fixed = TRUE)) && any(grepl("assignInNamespace(\"clump_data\"", sc, fixed = TRUE)) && any(grepl("mrstudio_local", sc, fixed = TRUE)) && which(grepl("loadNamespace(\"ieugwasr\")", sc, fixed = TRUE))[1] < which(grepl("set.seed(seed)", sc, fixed = TRUE))[1])
  res <- data.frame(parameter = c("axy", "ayx", "tX", "tY", "h2X", "h2Y", "iXY"), estimate = c(-0.128, -0.128, 0.032, -0.124, 0.256, 0.546, -0.103), se = 0.02, p = 1e-5, ci_lower = -0.2, ci_upper = 0, variants = 1e6, variants_used = 1e5, bimodal = c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE), stringsAsFactors = FALSE); attr(res, "labels") <- c(x = "BMI", y = "Height")
  expect("Round 65: the LHC-MR text gives both directions, the confounder effects and the bimodality caution", { t <- lhcmr_text(res); grepl("BMI on Height -0.128", t) && grepl("confounder effects 0.032 on BMI", t) && grepl("bimodal", t) })
  expect("Round 65: with nothing installed the LHC-MR status says so", { st <- lhcmr_ref_status(file.path(tempdir(), "nolhc")); !st$ld && !st$rho })
})
# ---- Round 66: memory-aware heavy analyses ----
local({
  mi <- mem_info()
  expect("Round 66: the computer's total and free memory are read (macOS, Linux and Windows readers)", is.finite(mi$total_gb) && mi$total_gb > 0 && is.finite(mi$available_gb) && mi$available_gb > 0 && mi$available_gb <= mi$total_gb * 1.01)
  fake <- list(total_gb = 16, available_gb = 6)
  expect("Round 66: a run starts only when its peak fits in half of the free memory, and the refusal gives the numbers", mem_check(2.9, "X", fake)$ok && !mem_check(3.1, "X", fake)$ok && grepl("6.0 GB is free now", mem_check(3.1, "X", fake)$msg))
  cal <- list(base_gb = 1, main_gb_per_mvar = 1, per_worker_gb_per_mvar = 1, sp_fits = 50L, sp_minutes = 8, jk_fits = 200L, jk_minutes = 2, prep_hours = 0.2)
  o <- lhcmr_options(1e6, list(total_gb = 16, available_gb = 10), cal, max_workers = 8L); o2 <- lhcmr_options(1e6, list(total_gb = 16, available_gb = 5), cal, max_workers = 8L)
  expect("Round 66: LHC-MR offers only the worker counts whose estimated peak fits safely (none when even one does not)",
         (if (.Platform$OS.type == "windows") identical(o$workers, 1L) else identical(o$workers, c(1L, 2L))) && all(o$memory_gb <= 5) && nrow(o2) == 0L)
  expect("Round 66: the LHC-MR estimate grows with workers and variants, and time falls with workers", { a <- lhcmr_estimate(1e6, 1L, cal); b <- lhcmr_estimate(2e6, 2L, cal); b$memory_gb > a$memory_gb && lhcmr_estimate(1e6, 2L, cal)$hours < a$hours })
  expect("Round 66: LDSC and LD score computation have memory needs that grow with the data", ldsc_memory_gb(1e7) > ldsc_memory_gb(1e6) && LDSCORE_MEMORY_GB > 0)
  bl <- tempfile(fileext = ".log"); rscript_background(c("--vanilla", "-e", shQuote("cat(Sys.getenv('RHOME'), '|', Sys.getenv('MRGUI_T66'))")), log = bl, vars = list(MRGUI_T66 = "MR Studio test"))
  rd <- function(f) tryCatch(readLines(f, warn = FALSE), error = function(e) character())   # on Windows a file still open for writing may refuse to open
  for (w in 1:30) { if (file.exists(bl) && length(rd(bl))) break; Sys.sleep(1) }
  bx <- if (file.exists(bl)) paste(tryCatch(readLines(bl, warn = FALSE), error = function(e) ""), collapse = "") else ""
  ok66b <- grepl(R.home(), bx, fixed = TRUE) && grepl("| MR Studio test", bx, fixed = TRUE) && is.na(Sys.getenv("MRGUI_T66", unset = NA))
  if (!ok66b) cat("  background diagnostics: log exists =", file.exists(bl), "| log =", bx, "| R.home =", R.home(), "| Rscript =", default_rscript(), "\n")
  expect("Round 66: background R jobs get RHOME (needed by a moved runtime) and variables with spaces intact", ok66b)
  if (.Platform$OS.type != "windows") {
    sf <- tempfile(fileext = ".json"); writeLines('{"state":"running"}', sf)
    old <- Sys.getenv("MRSTUDIO_GUARD_FLOOR"); Sys.setenv(MRSTUDIO_GUARD_FLOOR = "2")
    job <- parallel::mcparallel(Sys.sleep(60)); pid <- job$pid
    glog <- tempfile(fileext = ".log"); mem_guard_start(pid, sf, every = 1, engine = if (exists("args_dir")) args_dir else getwd(), log = glog); for (w in 1:60) { if (grepl("stopped", paste(tryCatch(readLines(sf, warn = FALSE), error = function(e) ""), collapse = ""))) break; Sys.sleep(1) };   # up to 60 s: R starts slowly on CI runners
    Sys.setenv(MRSTUDIO_GUARD_FLOOR = old)
    st <- tryCatch(jsonlite::fromJSON(sf), error = function(e) list())
    gone <- !is.null(suppressWarnings(parallel::mccollect(job, wait = TRUE, timeout = 3)))   # a stopped child is collected at once
    if (!gone) { tools::pskill(pid); invisible(suppressWarnings(parallel::mccollect(job))) }
    ok66 <- identical(st$state, "stopped") && grepl("Stopped to protect the computer", st$msg) && gone
    if (!ok66) cat("  guard diagnostics: status =", paste(tryCatch(readLines(sf, warn = FALSE), error = function(e) ""), collapse = " "), "| gone =", gone, "| Rscript =", default_rscript(), "| log:", if (file.exists(glog)) paste(tryCatch(readLines(glog, warn = FALSE), error = function(e) ""), collapse = " / ") else "(none)", "\n")
    expect("Round 66: the memory guard stops the running analysis and writes why when free memory falls below its floor", ok66)
  }
})
# ---- Round 67: adaptive, resumable LHC-MR runner ----
local({
  re <- new.env(); eval(parse(text = LHCMR_RUNNER_SRC), re)
  X <- as.list(1:7); FUN <- function(x) { Sys.sleep(0.2); x^2 }; ck <- file.path(tempfile("ck67"), "units"); big <- function() list(total_gb = 16, available_gb = 12)
  r1 <- re$lhcmr_schedule(X, FUN, 1L, ck, max_workers = 3L, per_worker_gb = 1, poll = 0.2, mem = big)
  expect("Round 67: the scheduler returns what lapply returns, in order, and saves one checkpoint per unit", identical(r1, lapply(X, function(x) x^2)) && length(list.files(ck)) == 7L)
  t0 <- Sys.time(); r2 <- re$lhcmr_schedule(X, function(x) stop("must not be computed again"), 1L, ck, mem = big)
  expect("Round 67: a second run reads the checkpoints instead of computing (resume after a stop)", identical(r2, r1) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < 5)
  r3 <- re$lhcmr_schedule(list(1, 2), FUN, 1L, ck, mem = big)
  expect("Round 67: a checkpoint is used only for the same input (inputs are keyed by hash)", identical(r3, list(1, 4)))
  sf <- tempfile(fileext = ".json"); calls <- 0L; seen <- character()
  lowfirst <- function() { calls <<- calls + 1L; if (calls <= 2L) list(total_gb = 16, available_gb = 0.4) else list(total_gb = 16, available_gb = 12) }
  ck2 <- file.path(tempfile("ck67"), "units"); r4 <- re$lhcmr_schedule(X[1:3], FUN, 1L, ck2, max_workers = 2L, per_worker_gb = 1, status = sf, poll = 0.2, pause = 0.2,
    mem = function() { m <- lowfirst(); seen <<- c(seen, tryCatch(jsonlite::fromJSON(sf)$state, error = function(e) "")); m })
  expect("Round 67: with too little memory for one worker the run pauses, then continues by itself and completes", identical(r4, list(1, 4, 9)) && "paused" %in% seen)
  if (.Platform$OS.type != "windows") {
    n <- 0L; dip <- function() { n <<- n + 1L; if (n %in% 3:4) list(total_gb = 16, available_gb = 1.5) else list(total_gb = 16, available_gb = 12) }   # memory falls during a batch
    ck3 <- file.path(tempfile("ck67"), "units"); st <- new.env(); slow <- function(x) { Sys.sleep(1); x + 100 }
    sf5 <- tempfile(fileext = ".json"); msgs <- character()
    r5 <- re$lhcmr_schedule(as.list(1:4), slow, 2L, ck3, max_workers = 3L, per_worker_gb = 1, floor_share = 0.15, status = sf5, poll = 0.2, pause = 0.2, state = st,
      mem = function() { msgs <<- c(msgs, tryCatch(jsonlite::fromJSON(sf5)$msg, error = function(e) "")); dip() })
    expect("Round 67: when free memory falls during a batch, the batch is stopped and redone with fewer workers, and the results are unchanged", isTRUE(all.equal(unlist(r5), 101:104)) && any(grepl("Free memory fell", msgs)))
  }
  hj <- list(dir = tempfile("h67")); pj <- list(folder = "p1"); dir.create(file.path(hj$dir, "04_across_pairs", "lhcmr"), recursive = TRUE)
  writeLines(jsonlite::toJSON(list(state = "running", msg = "", pid = 999999L, time = "x"), auto_unbox = TRUE), .lhcmr_status_file(hj$dir, "p1"))
  j1 <- lhcmr_job_read(hj, pj)
  writeLines(jsonlite::toJSON(list(state = "running", msg = "", pid = Sys.getpid(), time = "x"), auto_unbox = TRUE), .lhcmr_status_file(hj$dir, "p1"))
  expect("Round 67: a run whose process is gone is reported as stopped (resumable), a live one as running", identical(j1$state, "stopped") && grepl("continue from the fits already saved", j1$msg) && identical(lhcmr_job_read(hj, pj)$state, "running"))
  sc <- lhcmr_script("p1", c("a", "b"), c("A", "B"), "/ld", "/rho", "/ldsc", "/hm3", 7L, 2L)
  expect("Round 67: the study script embeds the runner and the memory reader, and no longer calls lhc_mr() directly", !inherits(tryCatch(parse(text = sc), error = function(e) e), "error") &&
         any(grepl("^lhcmr_adaptive\\(sp", sc)) && any(grepl("^mem_info <-", sc)) && !any(grepl("^lhc_mr\\(", sc)) && !any(grepl("on.exit(", sc, fixed = TRUE)))
})
# ---- Round 68: MRlap ----
local({
  d <- data.frame(snp = c("rs1", "rs2", "rs3", "rs4"), chr = c("1", "chr2", NA, NA), pos = c(100, 200, NA, NA), ea = "A", oa = "G", beta = c(0.1, 0.2, 0.3, 0.4), se = 0.05, n = 1e5, stringsAsFactors = FALSE)
  pm <- data.frame(snp = "rs3", chr = 3L, pos = 300, stringsAsFactors = FALSE); m <- mrlap_prepare(d, pm); led <- attr(m, "ledger")
  expect("Round 68: MRlap input has rsid chr pos a1 a2 beta se N, positions from the dataset or the 1000 Genomes panel, variants without one left out",
         identical(names(m), c("rsid", "chr", "pos", "a1", "a2", "beta", "se", "N")) && identical(m$rsid, c("rs1", "rs2", "rs3")) && identical(m$chr, c(1L, 2L, 3L)) && led$no_position == 1L)
  sc <- mrlap_script("p1", c("02_datasets/mrlap/a.tsv.gz", "02_datasets/mrlap/b.tsv.gz"), c("A", "B"), "/ld", "/hm3", 5L)
  expect("Round 68: the MRlap script parses, pins MRlap and GenomicSEM, and loads ieugwasr before setting the seed (the corrected SE is simulated)",
         !inherits(tryCatch(parse(text = sc), error = function(e) e), "error") && any(grepl(PIN_MRLAP, sc)) && any(grepl(PIN_GENOMICSEM, sc)) &&
         which(grepl("loadNamespace(\"ieugwasr\")", sc, fixed = TRUE))[1] < which(grepl("set.seed(seed)", sc, fixed = TRUE))[1])
  res <- data.frame(quantity = c("observed_effect", "corrected_effect", "difference"), estimate = c(0.0856, 0.1146, NA), se = c(0.0398, 0.0528, NA), p = c(0.031, 0.03, 0.037), z = NA,
                    ci_lower = c(0.008, 0.011, NA), ci_upper = c(0.163, 0.218, NA), instruments = 39L, rg = 0.19, int_crosstrait = -0.0011, int_crosstrait_se = 0.0063, h2_exposure = 0.24, h2_outcome = 0.14, stringsAsFactors = FALSE); attr(res, "labels") <- c(x = "BMI", y = "SBP")
  expect("Round 68: the MRlap text gives the observed and corrected effects (Round 100: on the standardised scale, with the size of the change, no preference)", { t <- mrlap_text(res); grepl("39 instruments selected by MRlap", t) && grepl("0.115", t) && grepl("on the standardised scale", t) && grepl("a change of", t) && !grepl("should be preferred", t) })
  sd <- tempfile("st68"); dir.create(sd); writeLines(c("writeLines(getwd(), 'where.txt')"), file.path(sd, "ok.R")); writeLines("stop('planned failure')", file.path(sd, "bad.R"))
  s1 <- file.path(sd, "s1.json"); s2 <- file.path(sd, "s2.json"); script_job_start(sd, "ok.R", s1, file.path(sd, "l1.log")); script_job_start(sd, "bad.R", s2, file.path(sd, "l2.log"))
  rd <- function(f) tryCatch(jsonlite::fromJSON(f)$state, error = function(e) "")
  for (w in 1:60) { if (rd(s1) %in% c("done", "error") && rd(s2) %in% c("done", "error")) break; Sys.sleep(1) }
  expect("Round 68: a study script runs in the background from the study folder and reports done, or error with the reason",
         identical(rd(s1), "done") && file.exists(file.path(sd, "where.txt")) && identical(normalizePath(readLines(file.path(sd, "where.txt"))), normalizePath(sd)) &&
         identical(rd(s2), "error") && grepl("planned failure", tryCatch(jsonlite::fromJSON(s2)$msg, error = function(e) "")))
})
# ---- Round 69: MR-APSS ----
local({
  d <- data.frame(snp = c("rs1", "rs2", "rs3"), ea = "A", oa = "G", beta = c(0.1, NA, 0.3), se = 0.05, eaf = c(0.3, 0.4, 0.2), n = 1e5, stringsAsFactors = FALSE)
  m <- mrapss_prepare(d)
  expect("Round 69: MR-APSS input uses the column names format_data() reads (SNP A1 A2 b se n freq) and drops unusable rows",
         identical(names(m), c("SNP", "A1", "A2", "b", "se", "n", "freq")) && identical(m$SNP, c("rs1", "rs3")) && attr(m, "ledger")$kept == 2L)
  sc <- mrapss_script("p1", c("02_datasets/mrapss/a.tsv.gz", "02_datasets/mrapss/b.tsv.gz"), c("A", "B"), "/ld", "/panel/EUR", "/bin/plink", 9L)
  expect("Round 69: the MR-APSS script parses, pins MRAPSS, clumps locally with PLINK and loads ieugwasr before the seed",
         !inherits(tryCatch(parse(text = sc), error = function(e) e), "error") && any(grepl(PIN_MRAPSS, sc)) && any(grepl("bfile = BFILE, plink_bin = PLINK", sc, fixed = TRUE)) &&
         which(grepl("loadNamespace(\"ieugwasr\")", sc, fixed = TRUE))[1] <= which(grepl("set.seed(seed)", sc, fixed = TRUE))[1])
  res <- data.frame(estimate = 0.216, se = 0.026, ci_lower = 0.165, ci_upper = 0.268, p = 1.9e-16, instruments = 1227L, pi0 = 0.23, sigma_sq = 2e-6, tau_sq = 5e-7, iv_threshold_corrected = 2.2e-5, c12 = 0.05); attr(res, "labels") <- c(x = "BMI", y = "T2D")
  expect("Round 69: the MR-APSS text gives the estimate, the instruments and what was corrected", { t <- mrapss_text(res); grepl("1227 instruments at P < 5e-5", t) && grepl("BMI on T2D 0.216", t) })
})
# ---- Round 70b: a method whose package is missing is locked before the run ----
expect("Round 70b: a missing package is detected, an installed one is not", identical(.pkg_missing(c("stats", "NoSuchPackageMRS")), "NoSuchPackageMRS"))
expect("Round 70e: BWMR needs no package, so it is never locked for a missing one", { b <- feasibility(list())$methods$bwmr; is.null(b) || !identical(b$state, "locked") })
local({ uni <- list(data = data.frame(beta_x = 1, se_x = 1, beta_y = 1, se_y = 1)); mv <- list(data = data.frame(beta_x_1 = 1, se_x_1 = 1, beta_x_2 = 1, se_x_2 = 1, beta_y = 1, se_y = 1))
  a <- runnable_methods(c("mvivw", "ivw_mre", "egger"), uni); b <- runnable_methods(c("mvivw", "ivw_mre"), mv)
  expect("Round 70b: multivariable methods are left out of a one-exposure pair, and one-exposure methods out of a multivariable pair, with the reason",
         identical(a$methods, c("ivw_mre", "egger")) && grepl("two or more exposures", a$left_out[["mvivw"]]) && identical(b$methods, "mvivw") && grepl("one-exposure method", b$left_out[["ivw_mre"]])) })
expect("Round 72c: an ancestry with no reference panel keeps OpenGWAS's own word instead of a question mark", identical(.ogw_ancestry("Mixed"), "Mixed") && identical(.ogw_ancestry("European"), "EUR") && identical(.ogw_ancestry(NULL), "not reported"))
# ---- Round 72c: the reverse direction of a bidirectional study from OpenGWAS downloads ----
local({ root <- file.path(tempfile("bidirrev"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  mk <- function(name, src, usable_x, usable_y) { dd <- file.path(library_dir(root), name); dir.create(dd)
    lib_table_write(data.frame(snp = "rs1", ea = "A", oa = "G", beta = 0.1, se = 0.01), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = name, usable_as_exposure = usable_x, usable_as_outcome = usable_y, source = src), auto_unbox = TRUE)) }
  px <- list(pval = 5e-8, clump = 1, r2 = 0.001, kb = 10000, pop = "EUR", where = "server_live"); py <- list(proxies = TRUE, rsq = 0.8, maf_threshold = 0.3)
  mk("LDL", list(type = "opengwas", role = "exposure", id = "ieu-a-300", trait = "LDL cholesterol", params = px), TRUE, FALSE)
  mk("CHD for LDL", list(type = "opengwas", role = "outcome", id = "ieu-a-7", trait = "Coronary heart disease", params = py, for_exposure = "LDL"), FALSE, TRUE)
  calls <- character()
  gx <- function(id, jwt, p, r2, kb, pop, name, offline, root, where) { calls <<- c(calls, sprintf("x %s %s %s %s", id, format(p), pop, where)); mk(name, list(type = "opengwas", role = "exposure", id = id, trait = "CHD", params = px), TRUE, FALSE); list(trait = name) }
  gy <- function(id, exposure_name, jwt, proxies, rsq, maf, name, offline, root) { calls <<- c(calls, sprintf("y %s for %s %s", id, exposure_name, rsq)); getOption("mrstudio.say")(sprintf("Looking up the instruments of %s in %s", exposure_name, id), "Each instrument is looked up in the outcome dataset."); mk(name, list(type = "opengwas", role = "outcome", id = id, trait = "LDL", params = py, for_exposure = exposure_name), FALSE, TRUE); list(trait = name) }
  said <- list(); options(mrstudio.say = function(msg, why) said[[length(said) + 1L]] <<- list(msg = msg, why = why))
  r1 <- bidir_reverse("lib:LDL", "lib:CHD for LDL", "tok", root = root, get_exposure = gx, get_outcome = gy); n1 <- length(said)
  r2 <- bidir_reverse("lib:LDL", "lib:CHD for LDL", "tok", root = root, get_exposure = gx, get_outcome = gy); options(mrstudio.say = NULL)
  expect("Round 75d: the background work is narrated step by step, each step with a one-sentence explanation, and a reused download says so",
         n1 >= 3L && any(grepl("^Reverse direction", vapply(said, `[[`, "", "msg"))) && any(grepl("^Downloading the instruments", vapply(said, `[[`, "", "msg"))) &&
         all(nzchar(vapply(said[1:3], `[[`, "", "why"))) && any(grepl("reused", vapply(said[-seq_len(n1)], `[[`, "", "msg"))))
  expect("Round 72c: the reverse direction downloads the outcome trait as an exposure with the forward settings, and the exposure trait as an outcome for it",
         identical(calls, c("x ieu-a-7 5e-08 EUR server_live", sprintf("y ieu-a-300 for %s 0.8", r1$exName))) && identical(r1$ex, paste0("lib:", r1$exName)) && grepl("downloaded", r1$note))
  expect("Round 72c: a second preparation reuses the reverse downloads", length(calls) == 2L && identical(r2[c("ex", "out")], r1[c("ex", "out")]) && grepl("^reused", r2$note))
  mk("My file", list(type = "import"), TRUE, FALSE); mk("Outcome for My file", list(type = "import", for_exposure = "My file"), FALSE, TRUE)
  expect("Round 72c: data that is neither full summary statistics nor from OpenGWAS gets a clear message", grepl("needs .* as an exposure", err_of(bidir_reverse("lib:My file", "lib:Outcome for My file", root = root)))) })
# ---- Round 72c: multivariable data from OpenGWAS downloads ----
local({ root <- file.path(tempfile("ogwmv"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  set.seed(72); snps <- sprintf("rs%d", 101:140); b1 <- rnorm(40, 0, .05); b2 <- rnorm(40, 0, .05); by <- 0.3 * b1 + 0 * b2 + rnorm(40, 0, .002)
  truth <- list(`ieu-x1` = b1, `ieu-x2` = b2, `ieu-y` = by)
  mkx <- function(name, id, rows) { dd <- file.path(library_dir(root), name); dir.create(dd)
    lib_table_write(data.frame(snp = snps[rows], ea = "A", oa = "C", eaf = .3, beta = truth[[id]][rows], se = .002, p = 1e-12 / seq_along(rows), stringsAsFactors = FALSE), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = name, usable_as_exposure = TRUE, usable_as_outcome = FALSE, facts = list(ancestry = "EUR", n = 1e5, kind = "continuous"),
      original = list(sha256 = name), source = list(type = "opengwas", role = "exposure", id = id, params = list(pval = 5e-8))), auto_unbox = TRUE)) }
  mkx("X1", "ieu-x1", 1:22); mkx("X2", "ieu-x2", 15:40)
  dd <- file.path(library_dir(root), "Y for X1"); dir.create(dd); lib_table_write(data.frame(snp = "rs101", ea = "A", oa = "C", beta = 0, se = 1), dd, "standardised")
  atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = "Y for X1", usable_as_exposure = FALSE, usable_as_outcome = TRUE, facts = list(ancestry = "EUR", kind = "continuous"),
    source = list(type = "opengwas", role = "outcome", id = "ieu-y", for_exposure = "X1", params = list(proxies = TRUE, rsq = 0.9, maf_threshold = 0.3))), auto_unbox = TRUE))
  asked <- list()
  bk <- list(clump = function(snps, p, r2, kb, pop, jwt) snps,
             outcome = function(q, id, proxies, rsq, maf, jwt) { asked[[length(asked) + 1L]] <<- list(id = id, proxies = proxies, rsq = rsq); i <- match(q, snps)
               data.frame(SNP = q, effect_allele.outcome = "A", other_allele.outcome = "C", eaf.outcome = .3, beta.outcome = truth[[id]][i], se.outcome = .002, pval.outcome = .01, samplesize.outcome = 1e5, stringsAsFactors = FALSE) })
  r1 <- ogw_mv_build(c("lib:X1", "lib:X2"), "lib:Y for X1", "tok", root = root, backend = bk, panel = FALSE)
  r2 <- ogw_mv_build(c("lib:X1", "lib:X2"), "lib:Y for X1", "tok", root = root, backend = bk, panel = FALSE)
  inp <- ogw_mv_input(c("lib:X1", "lib:X2"), "lib:Y for X1", root = root)$input$data; inp <- inp[inp$mr_keep, ]
  f <- stats::lm(beta_y ~ 0 + beta_x_1 + beta_x_2, data = inp, weights = 1 / inp$se_y^2)
  expect("Round 72c: OpenGWAS multivariable set: the union of both exposures' instruments, every exposure and the outcome looked up there, the outcome with its own proxy settings",
         nrow(inp) == 40L && r1$ledger$union == 40L && length(asked) == 3L && identical(asked[[3]]$id, "ieu-y") && isTRUE(asked[[3]]$proxies) && asked[[3]]$rsq == 0.9 && isTRUE(asked[[1]]$proxies) && asked[[1]]$rsq == 0.9)   # Round 116 (I-18): the exposures are looked up with the outcome's proxy settings too
  expect("Round 72c: OpenGWAS multivariable set recovers the direct effects (0.3 and 0) and is reused while its downloads are unchanged",
         abs(coef(f)[[1]] - 0.3) < 0.02 && abs(coef(f)[[2]]) < 0.02 && isTRUE(r2$reused) && identical(r2$name, r1$name) && length(asked) == 3L)
  old <- Sys.getenv("MRGUI_STUDIES_DIR"); Sys.setenv(MRGUI_STUDIES_DIR = root); on.exit(Sys.setenv(MRGUI_STUDIES_DIR = old))
  expect("Round 72c: a multivariable pair of OpenGWAS downloads uses the prepared set", identical(mv_pair_input(c("lib:X1", "lib:X2"), "lib:Y for X1")$input$kind, "multi_iv")) })
# ---- Round 72c: mediation from OpenGWAS downloads ----
local({ root <- file.path(tempfile("ogwmed"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  set.seed(73); snps <- sprintf("rs%d", 201:240); bx <- rnorm(40, 0, .05); bm <- 0.5 * bx + rnorm(40, 0, .05); by <- 0.2 * bx + 0.4 * bm + rnorm(40, 0, .002)
  truth <- list(`ieu-x` = bx, `ieu-m` = bm, `ieu-y` = by)
  rec <- function(name, src, ux, uy, rows) { dd <- file.path(library_dir(root), name); dir.create(dd)
    lib_table_write(data.frame(snp = snps[rows], ea = "A", oa = "C", eaf = .3, beta = truth[[src$id]][rows], se = .002, p = 1e-12 / seq_along(rows), stringsAsFactors = FALSE), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = name, usable_as_exposure = ux, usable_as_outcome = uy, facts = list(ancestry = "EUR", n = 1e5, kind = "continuous"),
      original = list(sha256 = name), source = src), auto_unbox = TRUE)); list(trait = name) }
  px <- list(pval = 5e-8, clump = 1, r2 = 0.001, kb = 10000, pop = "EUR", where = "server_live"); py <- list(proxies = TRUE, rsq = 0.8, maf_threshold = 0.3)
  rec("X", list(type = "opengwas", role = "exposure", id = "ieu-x", params = px), TRUE, FALSE, 1:20)
  rec("M for X", list(type = "opengwas", role = "outcome", id = "ieu-m", for_exposure = "X", params = py), FALSE, TRUE, 1:20)
  rec("Y for X", list(type = "opengwas", role = "outcome", id = "ieu-y", for_exposure = "X", params = py), FALSE, TRUE, 1:20)
  gx <- function(id, jwt, p, r2, kb, pop, name, offline, root, where) rec(name, list(type = "opengwas", role = "exposure", id = id, params = px), TRUE, FALSE, 15:40)
  gy <- function(id, exposure_name, jwt, proxies, rsq, maf, name, offline, root) stop("not expected")
  bk <- list(clump = function(snps, p, r2, kb, pop, jwt) snps, outcome = function(q, id, proxies, rsq, maf, jwt) { i <- match(q, snps)
    data.frame(SNP = q, effect_allele.outcome = "A", other_allele.outcome = "C", eaf.outcome = .3, beta.outcome = truth[[id]][i], se.outcome = .002, pval.outcome = .01, samplesize.outcome = 1e5, stringsAsFactors = FALSE) })
  r <- mediation_prepare("lib:X", "lib:M for X", "lib:Y for X", "tok", root = root, get_exposure = gx, get_outcome = gy, backend = bk, panel = FALSE)
  old <- Sys.getenv("MRGUI_STUDIES_DIR"); Sys.setenv(MRGUI_STUDIES_DIR = root); on.exit(Sys.setenv(MRGUI_STUDIES_DIR = old))
  d <- mediation_pair_input(list(role = "direct", x = "lib:X", ms = list("lib:M for X"), y = "lib:Y for X", m = "lib:M for X", m_out = r$m_out[[1]], m_inst = r$m_inst[[1]]))$input$data; d <- d[d$mr_keep, ]
  f <- stats::lm(beta_y ~ 0 + beta_x_1 + beta_x_2, data = d, weights = 1 / d$se_y^2)
  expect("Round 72c: a mediator downloaded as an outcome is also downloaded as its own instruments, and the direct-effect step recovers 0.2 (exposure) and 0.4 (mediator)",
         identical(r$m_out[[1]], "lib:M for X") && grepl("^lib:", r$m_inst[[1]]) && r$m_inst[[1]] != "lib:M for X" && abs(coef(f)[[1]] - 0.2) < 0.03 && abs(coef(f)[[2]] - 0.4) < 0.03) })
# ---- Round 72e: MVMR heterogeneity review and reruns without chosen variants ----
local({ inp <- mv_pair_input(c("expA", "expB"), "outA"); h <- studio_new("MV review")
  r <- studio_run(h, inp$exposure_label, inp$outcome_label, inp$input, c("mvivw", "mvlasso"), idx = 1L)
  rv <- mv_review(h, r$pair_folder); q <- Filter(function(d) identical(d$method, "mvivw") && identical(d$name, "mv_q"), pair_payload(h$dir, r$pair_folder)$diagnostics)[[1]]
  expect("Round 72e: the per-variant contributions add up to Cochran's Q of MVMR-IVW, largest first", abs(rv$q_total - as.numeric(q$value)) < 1e-6 && !is.unsorted(rev(rv$rows$q)))
  s2 <- studio_run_reduced(h, inp, rv$rows$variant_id[1:2], "mvivw", 0.95, idx = 2L)
  expect("Round 72e: an MVMR pair reruns without chosen variants as a sensitivity analysis", identical(s2$results$mvivw$status, "ok") && s2$kept == sum(inp$input$data$mr_keep) - 2L) })
local({ root <- file.path(tempfile("fullgw"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  mk <- function(name, rec) { dd <- file.path(library_dir(root), name); dir.create(dd); lib_table_write(data.frame(snp = "rs1", ea = "A", oa = "G", beta = 0.1, se = 0.01), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(c(list(trait = name), rec), auto_unbox = TRUE)) }
  mk("OG", list(usable_as_exposure = TRUE, usable_as_outcome = FALSE, rows_kept = 79, source = list(type = "opengwas", id = "ieu-a-300")))
  mk("OGY", list(usable_as_exposure = FALSE, usable_as_outcome = TRUE, rows_kept = 77, source = list(type = "opengwas", id = "ieu-a-7", for_exposure = "OG")))
  mk("TAB", list(usable_as_exposure = TRUE, usable_as_outcome = FALSE, rows_kept = 50, source = list(type = "import")))
  mk("FX", list(usable_as_exposure = TRUE, usable_as_outcome = TRUE, rows_kept = 2.4e6, source = list(type = "import")))
  mk("FY", list(usable_as_exposure = TRUE, usable_as_outcome = TRUE, rows_kept = 1.1e6, source = list(type = "import")))
  expect("Round 72e: complete-GWAS analyses are offered only when both traits are complete summary statistics, with the reason otherwise",
         identical(full_gwas_status("lib:OG", "lib:OGY", root)$why, "opengwas") && identical(full_gwas_status("lib:TAB", "lib:FY", root)$why, "instruments") &&
         isTRUE(full_gwas_status("lib:FX", "lib:FY", root)$ok) && identical(full_gwas_status("expA", "outA", root)$why, "simulated")) })
# ---- Round 72c: IVW after Steiger filtering without the prevalence of a binary outcome is left out, not failed ----
local({ d <- data.frame(variant_id = sprintf("rs%d", 1:12), ea = "A", oa = "G", beta_x = seq(.05, .16, length.out = 12), se_x = .01, eaf_x = .3, beta_y = seq(.05, .16, length.out = 12) * .3, se_y = .02, eaf_y = .3,
                        p_x = 1e-10, p_y = .01, n_x = 1e5, n_y = 2e5, ncase_y = 6e4, ncontrol_y = 1.4e5, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  inp <- list(kind = "pair_iv", data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta")
  h <- studio_new("Steiger prevalence"); r <- studio_run(h, "X", "Y binary", inp, c("ivw_mre", "ivw_steiger"), idx = 1L, steiger_in = inp)
  expect("Round 72c: without the prevalence of a binary outcome, IVW after Steiger filtering is left out with the reason and IVW still runs",
         identical(names(r$results), "ivw_mre") && identical(r$results$ivw_mre$status, "ok") && grepl("prevalence", r$left_out[["ivw_steiger"]])) })
# ---- Round 70: CAUSE ----
local({
  d <- data.frame(snp = c("rs1", "rs2", "rs3", "rs1", NA), ea = c("a", "C", "G", "a", "T"), oa = c("g", "T", "A", "g", "C"), beta = c(0.1, NA, 0.3, 0.1, 0.2), se = 0.05, stringsAsFactors = FALSE)
  m <- cause_prepare(d)
  expect("Round 70: CAUSE input has the columns gwas_merge() is told to read, upper-case alleles, no duplicate, missing or unusable rows",
         identical(names(m), c("snp", "beta", "se", "ea", "oa")) && identical(m$snp, c("rs1", "rs3")) && identical(m$ea, c("A", "G")) && attr(m, "ledger")$kept == 2L)
  sc <- cause_script("p1", c("02_datasets/cause/a.tsv.gz", "02_datasets/cause/b.tsv.gz"), c("A", "B"), "/panel/EUR", "/bin/plink", 9L)
  expect("Round 70: the CAUSE script parses, pins cause, clumps locally with PLINK at P < 1e-3 and r2 < 0.01, and loads ieugwasr before the seed",
         !inherits(tryCatch(parse(text = sc), error = function(e) e), "error") && any(grepl(PIN_CAUSE, sc)) && any(grepl("plink_bin = PLINK, bfile = BFILE", sc, fixed = TRUE)) &&
         any(grepl("P_THRESHOLD <- 0.001; R2_THRESHOLD <- 0.01; N_SAMPLE <- 1000000", sc, fixed = TRUE)) &&
         which(grepl("loadNamespace(\"ieugwasr\")", sc, fixed = TRUE))[1] < which(grepl("set.seed(seed)", sc, fixed = TRUE))[1])
  res <- data.frame(gamma = 0.32, gamma_lower = 0.24, gamma_upper = 0.40, eta = -0.03, q = 0.03, sharing_eta = 0.39, sharing_q = 0.62, z = -4.337, p = 7.2e-6, instruments = 719L, rho = 0.065, delta_elpd = -7.075, se_delta_elpd = 1.631)
  attr(res, "labels") <- c(x = "LDL cholesterol", y = "CAD")
  expect("Round 70: the CAUSE text says whether the causal model fits better, with P and the posterior of gamma",
         { t <- cause_text(res); grepl("719 variants", t) && grepl("fitted better than the sharing model (P = 7.2e-06)", t, fixed = TRUE) && grepl("LDL cholesterol on CAD gamma 0.32 (95% credible interval 0.24 to 0.40)", t, fixed = TRUE) })
  res$p <- 0.4; expect("Round 70: a P value above 0.05 is reported as not fitting better", grepl("did not fit better than", cause_text(res)))
  expect("Round 70: the CAUSE reference is in the reference list", identical(REFS$morrison2020$pmid, "32451458"))
})
expect("Round 50: the demo recovers the simulated direct effects (A on outcome A 0.30, B none) with MVMR-IVW", { iv <- d50[d50$method == "mvivw", ]; a <- iv[iv$exposure_id == "demo:expA", ]; b <- iv[iv$exposure_id == "demo:expB", ]; a$ci_lower <= 0.3 && 0.3 <= a$ci_upper && b$ci_lower <= 0 && 0 <= b$ci_upper })
expect("Round 50: too few variants for the number of exposures are blocked with the reason", { q <- p50$input; q$data <- q$data[1:3, ]; v <- ADAPTER_MVEGGER_V11$check(q, list()); identical(v$status, "block") && grepl("needs at least 4 variants", paste(v$messages, collapse = " ")) })
expect("Round 50: one exposure, more than six, or mixing simulated and imported traits is refused", grepl("at least two exposures", err_of(mv_pair_input("expA", "outA"))) && grepl("at most six", err_of(mv_pair_input(rep("expA", 7), "outA"))) && grepl("cannot be mixed", err_of(mv_pair_input(c("expA", "lib:X"), "outA"))))
ui_state_set(h50$con, "pairs", list(list(ex = list("expA", "expB"), out = "outA", mv = TRUE, exName = p50$exposure_label, exNames = as.list(p50$exposure_labels), outName = p50$outcome_label, folder = r50$pair_folder, methods = as.list(m50), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = p50$ledger)))
t50 <- report_text(list(mv_context(h50, ui_state_get(h50$con, "pairs")[[1]])), "MV")
expect("Round 50: report text gives the direct effects, conditional F, Q and intercept, with the MVMR references", any(grepl("^MVMR of Simulated exposure A, Simulated exposure B on Simulated outcome A", t50$results)) && any(grepl("Conditional F statistics: Simulated exposure A", t50$results)) && any(grepl("\\[Sanderson 2021\\]", t50$methods)) && any(grepl("SIMULATED DATA", t50$limitations)))
b50 <- build_package(h50, c("report", "figs", "tables"))
expect("Round 50: the package has the MVMR forest of direct effects and the PDF report", any(grepl("P1_mvmr_forest\\.png$", b50$files)) && any(grepl("report\\.pdf$", b50$files)) && !length(grep("^No plain-language summary", unlist(b50$notes), invert = TRUE, value = TRUE)))   # Round 119 (I-155): the only note says why a multivariable study has no plain-language summary
f50 <- mv_pair_facts(c("expA", "expB"), "outA")
expect("Round 50: Check-screen facts for a multivariable pair", isTRUE(f50$mv) && f50$instruments == 60L && length(f50$mean_f_each) == 2L)
# library datasets: two exposures with full summary statistics, joint instruments, every exposure looked up at every instrument
set.seed(50); n5 <- 120; s5 <- sprintf("rs%d", 50000 + seq_len(n5)); g5 <- rep(1:3, each = 40)
b1 <- ifelse(g5 == 1, runif(n5, .05, .1), rnorm(n5, 0, .003)); b2 <- ifelse(g5 == 2, runif(n5, .05, .1), ifelse(g5 == 1, .3 * b1, rnorm(n5, 0, .003))); se5 <- rep(.008, n5)
y5 <- 0.3 * b1 + 0 * b2 + rnorm(n5, 0, .01)
w5 <- function(b, nm, role, ind) { f <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(snp = s5, ea = "A", oa = "G", eaf = .3, beta = b, se = se5, p = 2 * pnorm(-abs(b / se5)), n = 100000), f, row.names = FALSE)
  invisible(import_save(f, paste0(nm, ".csv"), ",", c("snp", "ea", "oa", "eaf", "beta", "se", "p", "n"), mpl, fct(nm, role, ind))) }
w5(b1, "MV X1", "either", "yes"); w5(b2, "MV X2", "either", "yes"); w5(y5, "MV Y", "outcome", "no")
lm50 <- library_mv_input(c("lib:MV X1", "lib:MV X2"), "lib:MV Y", pthr = 1e-6, clump = function(snp, p, pop) data.frame(variant_id = snp, status = "index", stringsAsFactors = FALSE))
expect("Round 50: library MVMR data hold the union of both exposures' instruments with each exposure's effect at every one", lm50$ledger$mv$union == 80L && lm50$ledger$mv$final == 80L && all(c("beta_x_1", "beta_x_2", "n_x_1") %in% names(lm50$input$data)) && identical(lm50$input$kind, "multi_iv"))
expect("Round 50: library MVMR data recover the direct effects (0.3 and 0)", { d <- lm50$input$data; f <- MendelianRandomization::mr_mvivw(MendelianRandomization::mr_mvinput(bx = as.matrix(d[, c("beta_x_1", "beta_x_2")]), bxse = as.matrix(d[, c("se_x_1", "se_x_2")]), by = d$beta_y, byse = d$se_y)); abs(f@Estimate[1] - 0.3) < 0.05 && abs(f@Estimate[2]) < 0.05 })
m50x <- err_of(library_mv_input(c("lib:MV X1", "lib:Trait X"), "lib:MV Y", 1e-6, clump = function(snp, p, pop) data.frame(variant_id = snp, status = "index")))
expect("Round 50: an exposure that holds only its own instruments is refused for MVMR", grepl("holds only its own instruments|full summary statistics", m50x))

# ---- Round 51: MVMR keeps palindromic variants when every exposure is declared forward strand (found in the Rees 2017 validation) ----
w51 <- function(b, nm, role, ind, strand) { f <- tempfile(fileext = ".csv"); al <- ifelse(seq_len(n5) %% 4 == 0, "T", "G")
  utils::write.csv(data.frame(snp = s5, ea = "A", oa = al, beta = b, se = se5, p = 2 * pnorm(-abs(b / se5)), n = 100000), f, row.names = FALSE)
  invisible(import_save(f, paste0(nm, ".csv"), ",", c("snp", "ea", "oa", "beta", "se", "p", "n"), mpl[setdiff(names(mpl), "eaf")], utils::modifyList(fct(nm, role, ind), list(frq = "none", strand = strand)))) }
for (st in c("forward", "unknown")) { w51(b1, paste("P1", st), "either", "yes", st); w51(b2, paste("P2", st), "either", "yes", st); w51(y5, paste("PY", st), "outcome", "no", st) }
cl51 <- function(snp, p, pop) data.frame(variant_id = snp, status = "index", stringsAsFactors = FALSE)
f51 <- library_mv_input(c("lib:P1 forward", "lib:P2 forward"), "lib:PY forward", 1e-6, clump = cl51); u51 <- library_mv_input(c("lib:P1 unknown", "lib:P2 unknown"), "lib:PY unknown", 1e-6, clump = cl51)
expect("Round 51: declared forward strand keeps the palindromic (A/T) instruments in MVMR; undeclared, they are dropped without allele frequencies",
       f51$ledger$mv$final == 80L && isTRUE(f51$ledger$mv$palindromic_kept) && u51$ledger$mv$final == 60L && !isTRUE(u51$ledger$mv$palindromic_kept))

# ---- Round 75: complete GWAS inside the app (OpenGWAS GWAS-VCF downloads, VCF imports, free-space check) ----
local({ root <- file.path(tempfile("fg75"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  vf <- file.path(dirname(root), "t.vcf.gz"); con <- gzfile(vf, "w")
  set.seed(75); nn <- 300; bb <- round(rnorm(nn, 0, .02), 5); ss <- round(runif(nn, .005, .02), 5); lp <- round(-log10(2 * pnorm(-abs(bb / ss))), 4)
  body <- sprintf("%d\t%d\trs%d\t%s\t%s\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t%s:%s:%s:0.3:250000:rs%d", (seq_len(nn) %% 22) + 1L, seq_len(nn) * 1000L, seq_len(nn), "A", "G", bb, ss, lp, seq_len(nn))
  writeLines(c("##fileformat=VCFv4.2", "##contig=<ID=1,length=249250621,assembly=HG19/GRCh37>", sprintf("##SAMPLE=<ID=ieu-a-300,TotalVariants=%d,StudyType=Continuous>", nn + 4),
    "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tieu-a-300", body,
    "1\t9001\trs9001\tC\tT,G\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t0.1:0.02:5:0.2:250000:rs9001", "1\t9002\trs9002\tCT\tC\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t0.1:0.02:5:0.2:250000:rs9002",
    "1\t9003\t.\tG\tC\t.\tPASS\t.\tSE:ES:SS\t0.01:-0.05:250000", "1\t9004\trs1\tA\tG\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t0.2:0.03:2:0.3:250000:rs1"), con); close(con)
  r <- vcf_read_gwas(vf, chunk = 100L)
  expect("Round 75: GWAS-VCF is read in chunks: effect of ALT (ea = ALT, oa = REF), P from LP, fields by FORMAT name in any order, with every row left out counted",
         r$stats$rows_read == nn + 4 && r$stats$rows_kept == nn + 1 && identical(unlist(r$stats$dropped), c(not_snv = 1, multiallelic = 1, missing = 0, duplicate = 1)) &&
         all(r$data$ea[1:nn] == "G") && all(r$data$oa[1:nn] == "A") && max(abs(r$data$p[1:nn] - 10^-lp)) < 1e-12 && r$data$beta[nn + 1] == -0.05 && r$data$snp[nn + 1] == "1:9003" && all(r$data$n == 250000))
  g <- file.path(dirname(root), "geno.vcf"); writeLines(c("##fileformat=VCFv4.2", "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tNA12878", "1\t100\trs1\tA\tG\t.\tPASS\t.\tGT\t0|1"), g)
  nf <- file.path(dirname(root), "x.txt"); writeLines("a\tb", nf)
  expect("Round 75: a genotype VCF and a file that is not a VCF are refused with the reason", grepl("not a GWAS summary statistics", err_of(vcf_peek(g))) && grepl("not a VCF", err_of(vcf_peek(nf))))
  fb <- disk_free_bytes(root); expect("Round 75: the free space of the disk that holds the Data library is measured", is.finite(fb) && fb > 0)
  # the plan: size from the server, compared with the free space
  B <- getOption("mrgui.ogw_backend"); B$files <- function(id, jwt) { chk(jwt); list(list(paste0("https://example.org/files/", id, ".vcf.gz?sig=1"), paste0("https://example.org/files/", id, ".vcf.gz.tbi?sig=1"))) }
  pl <- function(free) fullgwas_plan("sim-exp-1", tok_ok, root = root, backend = B, size_fun = function(u) { if (!grepl("\\.vcf\\.gz\\?", u)) stop("wrong link"); 5e8 }, free_fun = function(p) free)
  p1 <- pl(1e9); p2 <- pl(2.5e9); p3 <- pl(1e10)
  expect("Round 75: before a download the space needed (download + standard copy) is compared with the free space: block, warn or ok, with the numbers",
         identical(c(p1$level, p2$level, p3$level), c("block", "warn", "ok")) && abs(p1$need_bytes - (5e8 + max(2.2 * 5e8, 60 * 1e7))) < 1 && grepl("Not enough free space", p1$msg) && grepl("only about", p2$msg))
  expect("Round 75: a download that does not fit cannot start", grepl("Not enough free space", err_of(fullgwas_download_start("sim-exp-1", "X", tok_ok, root = root, backend = B, plan = p1))))
  expect("Round 75: a dataset without a complete GWAS file says so", grepl("no complete summary statistics", err_of(ogw_vcf_link("sim-exp-1", tok_ok, list(files = function(id, jwt) list())))))
  # the job: download with resume (file:// link, half already downloaded), read, saved in the library; the original kept
  spec <- list(key = "ieu-a-300", mode = "opengwas", url = paste0("file://", normalizePath(vf)), bytes = file.size(vf), name = "LDL complete", keep_vcf = TRUE,
               facts = list(role = "either", kind = "continuous", ancestry = "EUR", independent = "clump", clump_pop = "EUR", scope = "genomewide"), source = list(type = "opengwas_vcf", id = "ieu-a-300", trait = "LDL cholesterol"),
               library = normalizePath(library_dir(root)))
  dir <- .fg_dl_dir("ieu-a-300", root); dir.create(dir, recursive = TRUE); writeLines(jsonlite::toJSON(spec, auto_unbox = TRUE, digits = NA), file.path(dir, "spec.json"))
  raw <- readBin(vf, "raw", file.size(vf)); writeBin(raw[seq_len(length(raw) %/% 2)], file.path(dir, "gwas.vcf.gz.part"))
  fullgwas_job_run(dir); js <- fullgwas_job_read("ieu-a-300", root); ds <- library_dataset("LDL complete", root)
  expect("Round 75: a download resumes from the part already downloaded, is checked by size, read and saved as a complete GWAS; the original VCF is kept with its SHA-256",
         identical(js$state, "done") && nrow(ds$data) == nn + 1 && isTRUE(ds$recipe$complete_gwas) && isTRUE(ds$recipe$usable_as_outcome) && isTRUE(ds$recipe$usable_as_exposure) &&
         identical(ds$recipe$source$sha256, digest::digest(file = vf, algo = "sha256")) && file.exists(file.path(ds$dir, "ieu-a-300.vcf.gz")) && !file.exists(file.path(dir, "gwas.vcf.gz.part")))
  expect("Round 75: the GWAS-VCF dataset is offered as an exposure (clumped on this computer) and as an outcome", identical(ds$recipe$facts$independent, "clump") && any(vapply(library_catalogue(root)$outcomes, function(x) x$name == "LDL complete", TRUE)))
  expect("Round 75: a finished dataset name cannot be downloaded again over it", grepl("already exists", err_of(fullgwas_job_start(spec, root))))
  # linking: the OpenGWAS instrument download of the same dataset uses the complete GWAS for the complete-GWAS analyses
  mk <- function(name, rec) { dd <- file.path(library_dir(root), name); dir.create(dd); lib_table_write(data.frame(snp = "rs1", ea = "A", oa = "G", beta = 0.1, se = 0.01), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(c(list(trait = name), rec), auto_unbox = TRUE)) }
  mk("LDL", list(usable_as_exposure = TRUE, usable_as_outcome = FALSE, rows_kept = 79, source = list(type = "opengwas", id = "ieu-a-300", trait = "LDL cholesterol")))
  mk("CHD", list(usable_as_exposure = FALSE, usable_as_outcome = TRUE, rows_kept = 77, source = list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease", for_exposure = "LDL")))
  mk("CHD complete", list(usable_as_exposure = TRUE, usable_as_outcome = TRUE, rows_kept = 9e6, complete_gwas = TRUE, source = list(type = "opengwas_vcf", id = "ieu-a-7")))
  rj <- jsonlite::fromJSON(file.path(ds$dir, "recipe.json"), simplifyVector = FALSE); rj$rows_kept <- 2.4e6; writeLines(jsonlite::toJSON(rj, auto_unbox = TRUE, null = "null", digits = NA), file.path(ds$dir, "recipe.json"))
  s1 <- full_gwas_status("lib:LDL", "lib:CHD", root)
  expect("Round 75: a pair of OpenGWAS downloads uses the complete GWAS of the same OpenGWAS datasets when they are downloaded, and says so",
         isTRUE(s1$ok) && identical(full_gwas_ids(c("lib:LDL", "lib:CHD"), root), c("lib:LDL complete", "lib:CHD complete")) && length(s1$linked) == 2L)
  unlink(file.path(library_dir(root), "CHD complete"), recursive = TRUE); s2 <- full_gwas_status("lib:LDL", "lib:CHD", root)
  expect("Round 75: without it, the pair names the OpenGWAS dataset to download", !isTRUE(s2$ok) && identical(s2$why, "opengwas") && length(s2$need) == 1L && identical(s2$need[[1]]$id, "ieu-a-7"))
  # a job whose process has gone is reported as stopped, ready to resume; discarding removes only the download folder
  d2 <- .fg_dl_dir("ieu-a-7", root); dir.create(d2, recursive = TRUE); .fg_write_status(d2, state = "running", step = "downloading", pid = 999999L, mode = "opengwas")
  expect("Round 75: a download whose process has gone (app or computer closed) is shown as stopped, to resume", identical(fullgwas_job_read("ieu-a-7", root)$state, "cancelled"))
  fullgwas_discard("ieu-a-300", root); expect("Round 75: removing a finished download clears it from the list and keeps the dataset", !dir.exists(dir) && dir.exists(ds$dir))
  # a VCF the user has, imported in the background (the separate R process)
  j <- vcf_import_start(vf, "My VCF", list(ancestry = "EUR"), root); t0 <- Sys.time()
  repeat { Sys.sleep(1); s <- fullgwas_job_read(j$key, root); if (!identical(s$state, "running") || difftime(Sys.time(), t0, units = "secs") > 90) break }
  expect("Round 75: a GWAS-VCF file is imported in a background R process, and the user's file is not changed or moved",
         identical(s$state, "done") && nrow(library_dataset("My VCF", root)$data) == nn + 1 && file.exists(vf) && identical(library_dataset("My VCF", root)$recipe$source$type, "vcf_file")) })

# ---- Round 75e: narration while the method scripts run; the watched run gives the same results as the plain one ----
local({ said <- list(); live_reset()
  pi <- pair_input("expA", "outA"); m <- c("ivw_mre", "egger", "wm")
  ha <- studio_new("Plain run"); ra <- studio_run(ha, pi$exposure_label, pi$outcome_label, pi$input, m, idx = 1L)
  options(mrstudio.say = function(msg, why) said[[length(said) + 1L]] <<- list(msg = msg, why = why), mrstudio.script_progress = function(dir, cn) live_scripts(dir, cn))
  hb <- studio_new("Watched run"); rb <- tryCatch(studio_run(hb, pi$exposure_label, pi$outcome_label, pi$input, m, idx = 1L), finally = options(mrstudio.say = NULL, mrstudio.script_progress = NULL))
  ea <- .est_df(pair_payload(ha$dir, ra$pair_folder)); eb <- .est_df(pair_payload(hb$dir, rb$pair_folder)); msgs <- vapply(said, `[[`, "", "msg")
  expect("Round 75e: a run watched for narration gives exactly the same estimates and replay result as the plain run",
         identical(ea$estimate, eb$estimate) && identical(ea$se, eb$se) && identical(pair_payload(hb$dir, rb$pair_folder)$replay$status, "identical"))
  expect("Round 75e: the Run screen is told when the method scripts start and when the replay check starts, each with why (fast methods finish before the first look)",
         any(grepl("^Running 3 method scripts", msgs)) && any(grepl("^Replay check: rerunning", msgs)) && all(nzchar(vapply(said[grepl("^Running 3 method scripts|^Replay check: rerunning", msgs)], `[[`, "", "why"))))   # Round 76: only the two start messages (a per-method replay line, said when the first look comes early, has no why by design)
  # a slow method: reported as still running after 45 s, once; a failed one is named
  d <- file.path(tempfile("live"), "pair"); dir.create(file.path(d, "02_scripts"), recursive = TRUE); dir.create(file.path(d, "04_tables")); dir.create(file.path(d, "03_console"))
  file.create(file.path(d, "02_scripts", c("00_run_all.R", "01_ivw_mre.R", "02_presso.R", "03_wm.R"))); said <<- list(); said <- list(); live_reset()
  options(mrstudio.say = function(msg, why) said[[length(said) + 1L]] <<- list(msg = msg, why = why))
  live_scripts(d); file.create(file.path(d, "04_tables", "ivw_mre_estimates.csv")); k <- paste(d, "run_all_console.txt"); .live[[k]]$t <- Sys.time() - 10; live_scripts(d)
  .live[[k]]$t <- Sys.time() - 50; live_scripts(d); live_scripts(d); writeLines("02_presso.R", file.path(d, "03_console", "failed_scripts.txt")); live_scripts(d)
  options(mrstudio.say = NULL); msgs <- vapply(said, `[[`, "", "msg")
  expect("Round 75e: a finished method is reported with its time, a slow one as still running (once, with why it is slow), a failed one by name",
         any(grepl("finished in 10 s \\(1 of 3\\)", msgs)) && sum(grepl("still running", msgs)) == 1L && grepl("refits the model many times", said[[which(grepl("still running", msgs))]]$why) &&
         any(grepl("MR-PRESSO.*stopped with an error", msgs)) && any(grepl("^Method 3 of 3", msgs))) })

# ---- Round 77: files from other sources (Excel, preambles, decimal commas, MAF and -log10 P headings, derived SE, Z scores, GRCh38) ----
local({
  td <- tempfile("imp77"); dir.create(td); set.seed(77)
  k <- 40; snp <- sprintf("rs%d", 5000 + seq_len(k)); ea <- rep(c("A", "C", "G", "T"), 10); oa <- rep(c("G", "T", "A", "C"), 10)
  b <- round(stats::runif(k, -0.1, 0.1), 6); se <- round(stats::runif(k, 0.01, 0.02), 6); p <- 2 * stats::pnorm(-abs(b / se)); f <- round(stats::runif(k, 0.05, 0.95), 4)
  mk <- function(name, lines) { fp <- file.path(td, name); writeLines(lines, fp); fp }
  head_of <- function(fp) { h <- import_read_head(fp); s <- import_suggest(h$columns, h$rows); list(h = h, s = s, hint = import_hints(h$columns, h$rows, s), map = lapply(s, `[[`, "column")) }
  facts0 <- list(name = "x", role = "either", kind = "continuous", scale = "beta", ea_ok = "yes", frq = "eaf", strand = "unknown", build = "37", ancestry = "EUR", n = "100000", scope = "selected", independent = "yes")
  # MAF heading: matched to the frequency column but marked as a minor allele frequency; an EAF heading in the same file wins
  a <- head_of(mk("maf.tsv", c("SNP\tA1\tA2\tMAF\tBETA\tSE\tP", sprintf("%s\t%s\t%s\t%s\t%s\t%s\t%s", snp, ea, oa, pmin(f, 1 - f), b, se, p))))
  a2 <- head_of(mk("both.tsv", c("SNP\tA1\tA2\tMAF\tEAF\tBETA\tSE\tP", sprintf("%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s", snp, ea, oa, pmin(f, 1 - f), f, b, se, p))))
  expect("Round 77: a MAF heading is marked as a minor allele frequency (not used as the effect allele frequency); an EAF heading wins over it",
         identical(a$hint$frq, "maf") && identical(a2$map$eaf, "EAF") && identical(a2$hint$frq, "eaf"))
  # -log10 P: hinted, converted, and a plain P column with values above 1 is refused with the reason
  ml <- mk("mlog.tsv", c("SNP\tA1\tA2\tBETA\tSE\tLOG10P", sprintf("%s\t%s\t%s\t%s\t%s\t%.10g", snp, ea, oa, b, se, -log10(p))))
  c1 <- head_of(ml); v1 <- import_validate(ml, c1$h$sep, c1$h$columns, c1$map, modifyList(facts0, list(p_scale = c1$hint$p_scale, frq = "none")))
  v2 <- import_validate(ml, c1$h$sep, c1$h$columns, c1$map, modifyList(facts0, list(p_scale = "p", frq = "none")))
  expect("Round 77: a -log10(P) column is recognised and converted; read as plain P it is refused with what to choose instead",
         identical(c1$hint$p_scale, "mlog10") && identical(c1$map$p, "LOG10P") && v1$ok && any(grepl("converted from -log10", unlist(v1$changes))) && !v2$ok && any(grepl("above 1", v2$errors)))
  # SE from the effect and P (Altman and Bland 2011), including a P value too small for double precision given as -log10(P)
  nose <- mk("nose.csv", c("rsid,effect_allele,other_allele,beta,pval", sprintf("%s,%s,%s,%s,%.17g", snp, ea, oa, b, p)))
  c2 <- head_of(nose); fa <- modifyList(facts0, list(name = "Derived SE", frq = "none", p_scale = "p"))
  r2 <- import_save(c2$h$path, "nose.csv", c2$h$sep, c2$h$columns, c2$map, fa); d2 <- lib_table_read(file.path(library_dir(), "Derived SE"), "standardised")
  lp <- -400 * log(10); zz <- stats::qnorm(lp - log(2), lower.tail = FALSE, log.p = TRUE)
  tiny <- .import_transform(data.frame(ea = "A", oa = "G", beta = "0.5", p = "400", stringsAsFactors = FALSE), list(p_scale = "mlog10", scale = "beta"))$d
  expect("Round 77: the SE is derived from the effect and its P value (exact for unrounded P; also for P below 1e-300 given as -log10 P); the change is recorded",
         isTRUE(all.equal(d2$se[match(snp, d2$snp)], se, tolerance = 1e-8)) && any(grepl("Altman and Bland", unlist(r2$changes))) && isTRUE(all.equal(tiny$se, 0.5 / zz)) && is.finite(tiny$se))
  # Z score with N and frequency (Zhu et al. 2016): b = z / sqrt(2f(1-f)(n + z^2)), se = 1 / sqrt(...)
  n <- 50000; zs <- stats::rnorm(k, 0, 4); den <- sqrt(2 * f * (1 - f) * (n + zs^2))
  zf <- mk("z.txt", c("ID REF ALT ALT_FREQ ZSCORE N", sprintf("%s %s %s %s %.12g %d", snp, oa, ea, f, zs, n)))
  c3 <- head_of(zf); m3 <- c3$map
  r3 <- import_save(c3$h$path, "z.txt", c3$h$sep, c3$h$columns, m3, modifyList(facts0, list(name = "From Z", scale = "z", frq = "eaf", n = "")))
  d3 <- lib_table_read(file.path(library_dir(), "From Z"), "standardised"); i3 <- match(snp, d3$snp)
  vb <- import_validate(c3$h$path, c3$h$sep, c3$h$columns, m3, modifyList(facts0, list(scale = "z", kind = "binary")))
  expect("Round 77: effect sizes and SEs are derived from Z scores with N and the frequency (Zhu 2016); ALT is the effect allele; refused for a binary trait",
         identical(m3$ea, "ALT") && identical(m3$oa, "REF") && identical(m3$z, "ZSCORE") && identical(c3$hint$scale, "z") && isTRUE(all.equal(d3$beta[i3], zs / den, tolerance = 1e-9)) && isTRUE(all.equal(d3$se[i3], 1 / den, tolerance = 1e-9)) &&
         !vb$ok && any(grepl("binary trait", vb$errors)))
  # Preamble, byte-order mark, semicolons with decimal commas, lower-case alleles, chr-prefixed chromosomes
  pre <- mk("pre.txt", c("\xef\xbb\xbf## produced by some pipeline", "## build GRCh37", "", "#CHROM;POS;ID;EA;NEA;BETA;SE", sprintf("chr1;%d;%s;%s;%s;%s;%s", 1000 + seq_len(k), snp, tolower(ea), tolower(oa), sub(".", ",", format(b, scientific = FALSE), fixed = TRUE), sub(".", ",", format(se, scientific = FALSE), fixed = TRUE))))
  c4 <- head_of(pre); v4 <- import_validate(c4$h$path, c4$h$sep, c4$h$columns, c4$map, modifyList(facts0, list(frq = "none")))
  d4 <- .import_transform(.import_read(c4$h$path, c4$h$sep, c4$h$columns, c4$map), facts0)$d
  expect("Round 77: comment lines, a byte-order mark, a #-heading, semicolons and decimal commas are handled; alleles upper-cased; chr1 written as 1",
         identical(c4$h$columns, c("CHROM", "POS", "ID", "EA", "NEA", "BETA", "SE")) && v4$ok && v4$stats$kept == k && isTRUE(all.equal(d4$beta, b)) && all(d4$chr == "1") && all(d4$ea == ea) && length(c4$h$notes) >= 3)
  # Excel: the results sheet of a workbook, with title, note and footnote rows
  x <- head_of(file.path(args_dir, "test_fixtures", "messy_gwas.xlsx"))
  vx <- import_validate(x$h$path, x$h$sep, x$h$columns, x$map, modifyList(facts0, list(p_scale = "p")))
  expect("Round 77: an Excel workbook is read from its results sheet (title, note and footnote rows left out), every column matched and 30 variants kept",
         identical(x$h$sheet, "Results") && identical(unname(unlist(x$map[c("snp", "ea", "oa", "eaf", "beta", "se", "p")])), c("MarkerName", "Allele1", "Allele2", "Freq1", "Effect", "StdErr", "P-value")) && vx$ok && vx$stats$kept == 30L && length(x$h$notes) == 3L)
  # GRCh38 positions: APOE rs7412 and rs429358 (GRCh37 19:45412079 and 19:45411941); a reverse-strand block complements the alleles
  bl <- liftover_blocks(); rb <- bl[bl$qstrand == "-" & bl$tchr == "1", ][1, ]
  g38 <- mk("g38.tsv", c("CHR\tBP\tA1\tA2\tBETA\tSE", "19\t44908822\tT\tC\t0.1\t0.01", "19\t44908684\tC\tT\t0.2\t0.01", sprintf("1\t%d\tA\tG\t0.3\t0.01", rb$tstart + 6), "1\t1\tA\tG\t0.4\t0.01"))
  old5 <- Sys.getenv("MRGUI_LD_DIR"); Sys.setenv(MRGUI_LD_DIR = tempfile("nopanel"))   # Round 79: without a panel, so the positions stay the IDs (no rsIDs added)
  c5 <- head_of(g38); Sys.setenv(MRGUI_LD_DIR = tempfile("nopanel")); r5 <- import_save(c5$h$path, "g38.tsv", c5$h$sep, c5$h$columns, c5$map, modifyList(facts0, list(name = "GRCh38 file", build = "38", frq = "none")))
  Sys.setenv(MRGUI_LD_DIR = old5)
  d5 <- lib_table_read(file.path(library_dir(), "GRCh38 file"), "standardised"); u5 <- import_validate(c5$h$path, c5$h$sep, c5$h$columns, c5$map, modifyList(facts0, list(build = "unknown")))
  expect("Round 77: GRCh38 positions are converted to GRCh37 (APOE variants at their known positions), reverse-strand alleles complemented, an unmappable one dropped, the chain recorded",
         identical(d5$pos[1:2], c(45412079, 45411941)) && identical(d5$ea[3], "T") && identical(d5$oa[3], "C") && nrow(d5) == 3L && identical(r5$liftover$sha256, LIFTOVER_CHAIN$sha256) && identical(r5$build_saved, "GRCh37") &&
         !u5$ok && any(grepl("genome build must be known", u5$errors)))
  # Frequencies from the 1000 Genomes panel (synthetic fixture panel), then Z scores to effects
  old_ld <- Sys.getenv("MRGUI_LD_DIR"); Sys.setenv(MRGUI_LD_DIR = file.path(args_dir, "test_fixtures", "ld_panel")); on.exit(Sys.setenv(MRGUI_LD_DIR = old_ld), add = TRUE)   # the synthetic fixture panel
  bim <- utils::read.table(file.path(Sys.getenv("MRGUI_LD_DIR"), "EUR.bim"), stringsAsFactors = FALSE)
  pz <- mk("pz.tsv", c("SNP\tEA\tOA\tZ\tN", sprintf("%s\t%s\t%s\t%s\t%d", bim$V2, bim$V5, bim$V6, round(stats::rnorm(nrow(bim), 0, 3), 4), 20000)))
  c6 <- head_of(pz); r6 <- tryCatch(import_save(c6$h$path, "pz.tsv", c6$h$sep, c6$h$columns, c6$map, modifyList(facts0, list(name = "Panel freq", scale = "z", frq = "none", eaf_fill = "panel", n = ""))), error = function(e) conditionMessage(e))
  d6 <- tryCatch(lib_table_read(file.path(library_dir(), "Panel freq"), "standardised"), error = function(e) NULL)
  expect("Round 77: missing frequencies are taken from the 1000 Genomes panel by rsID and allele, and then used to derive effects from Z scores",
         is.list(r6) && !is.null(d6) && nrow(d6) >= 1L && all(d6$eaf > 0 & d6$eaf < 1) && any(grepl("1000 Genomes EUR panel", unlist(r6$changes))) && isTRUE(all.equal(d6$se, 1 / sqrt(2 * d6$eaf * (1 - d6$eaf) * (20000 + (d6$beta / d6$se)^2)))))
})

# ---- Round 79: layouts of real sources (GWAS Catalog harmonised, FinnGen, Neale UKB, PLINK 2, SAIGE, papers' tables) ----
local({
  td <- tempfile("imp79"); dir.create(td); mk <- function(name, lines, eol = "\n") { fp <- file.path(td, name); con <- if (grepl("gz$", name)) gzfile(fp, "w") else file(fp, "wb"); writeLines(lines, con, sep = eol); close(con); fp }
  hs <- function(fp) { h <- import_read_head(fp); s <- import_suggest(h$columns, h$rows); list(h = h, s = s, map = lapply(s, `[[`, "column"), hint = import_hints(h$columns, h$rows, s, build_check = FALSE)) }
  tf <- function(x, facts = list()) { d <- .import_read(x$h$path, x$h$sep, x$h$columns, x$map); .import_transform(d, utils::modifyList(list(scale = "beta", p_scale = "p"), facts)) }
  # GWAS Catalog harmonised: hm_ prefixes; hm_beta wins over hm_odds_ratio; hm_rsid over variant_id
  a <- hs(mk("h.tsv", c("hm_variant_id\thm_rsid\thm_chrom\thm_pos\thm_other_allele\thm_effect_allele\thm_beta\thm_odds_ratio\thm_ci_lower\thm_ci_upper\thm_effect_allele_frequency\tvariant_id\tp_value\tstandard_error",
                         "1_100_A_G\trs1\t1\t100\tA\tG\t0.1\tNA\tNA\tNA\t0.3\trs1\t0.01\t0.02", "1_200_C_T\trs2\t1\t200\tC\tT\t-0.2\tNA\tNA\tNA\t0.4\trs2\t0.02\t0.03", "1_300_G_A\trs3\t1\t300\tG\tA\t0.05\tNA\tNA\tNA\t0.5\trs3\t0.3\t0.04")))
  expect("Round 79: GWAS Catalog harmonised headings (hm_) are recognised: effect hm_beta (not hm_odds_ratio), rsID hm_rsid, alleles and frequency",
         identical(unlist(a$map[c("snp", "chr", "pos", "ea", "oa", "beta", "eaf", "se", "p")]), c(snp = "hm_rsid", chr = "hm_chrom", pos = "hm_pos", ea = "hm_effect_allele", oa = "hm_other_allele", beta = "hm_beta", eaf = "hm_effect_allele_frequency", se = "standard_error", p = "p_value")) && is.null(a$hint$scale))
  # SAIGE: the effect allele is Allele2
  b <- hs(mk("saige.txt", c("CHR POS MarkerID Allele1 Allele2 AC_Allele2 AF_Allele2 N BETA SE Tstat p.value", "1 100 rs1 A G 10 0.3 1000 0.1 0.02 5 1e-6", "1 200 rs2 C T 20 0.4 1000 -0.2 0.03 -6 1e-8", "1 300 rs3 G A 30 0.5 1000 0.05 0.04 1 0.2")))
  expect("Round 79: SAIGE output: Allele2 (whose frequency is AF_Allele2) is proposed as the effect allele, Allele1 as the other", identical(b$map$ea, "Allele2") && identical(b$map$oa, "Allele1") && identical(b$map$eaf, "AF_Allele2"))
  # PLINK 2: A1 can be REF; covariate rows are left out
  c2 <- hs(mk("p.glm.logistic", c("#CHROM\tPOS\tID\tREF\tALT\tA1\tA1_FREQ\tTEST\tOBS_CT\tOR\tLOG(OR)_SE\tZ_STAT\tP", "1\t100\trs1\tA\tG\tG\t0.3\tADD\t1000\t1.2\t0.05\t3.6\t3e-4", "1\t200\trs2\tC\tT\tC\t0.4\tADD\t1000\t0.8\t0.06\t-3.7\t2e-4",
                                   "1\t200\trs2\tC\tT\tC\t0.4\tAGE\t1000\t1.01\t0.01\t1\t0.3", "1\t300\trs3\tG\tA\tA\t0.5\tADD\t1000\t1.05\t0.04\t1.2\t0.2")))
  t2 <- tf(c2, list(scale = c2$hint$scale))
  expect("Round 79: PLINK 2 --glm: A1 is the effect allele, the other allele is REF or (where A1 is REF) ALT; OR and LOG(OR)_SE read as log OR and SE; covariate rows left out",
         identical(c2$map$ea, "A1") && identical(c2$map$oa_alt, "ALT") && identical(c2$map$se, "LOG(OR)_SE") && identical(c2$hint$scale, "or") && nrow(t2$d) == 3L && identical(t2$d$oa, c("A", "T", "G")) && isTRUE(all.equal(t2$d$beta, log(c(1.2, 0.8, 1.05)))) && any(grepl("AGE", t2$changes)))
  # FinnGen: several rsIDs in one cell
  f <- hs(mk("fg.tsv.gz", c("#chrom\tpos\tref\talt\trsids\tpval\tmlogp\tbeta\tsebeta\taf_alt", "1\t100\tA\tG\trs1,rs99\t1e-6\t6\t0.1\t0.02\t0.3", "1\t200\tC\tT\trs2\t1e-8\t8\t-0.2\t0.03\t0.4", "1\t300\tG\tA\trs3\t0.2\t0.7\t0.05\t0.04\t0.5")))
  expect("Round 79: FinnGen: alt is the effect allele, af_alt its frequency, and a cell with several rsIDs keeps the first", identical(f$map$ea, "alt") && identical(f$map$eaf, "af_alt") && identical(tf(f)$d$snp, c("rs1", "rs2", "rs3")))
  # Neale lab UK Biobank: .bgz, variant chr:pos:ref:alt only
  n <- hs(mk("neale.tsv.bgz", c("variant\tminor_allele\tminor_AF\tn_complete_samples\tbeta\tse\ttstat\tpval", "1:100:A:G\tG\t0.3\t1000\t0.1\t0.02\t5\t1e-6", "1:200:C:T\tT\t0.4\t1000\t-0.2\t0.03\t-6\t1e-8", "1:300:G:A\tA\t0.45\t1000\t0.05\t0.04\t1\t0.2")))
  expect("Round 79: Neale lab files (.bgz, variant chr:pos:ref:alt): chromosome, position, REF (other) and ALT (effect) are read from the variant; it is not taken as an rsID",
         identical(unlist(n$map[c("chr", "pos", "ea", "oa")]), c(chr = "CHR", pos = "POS", ea = "ALT", oa = "REF")) && is.null(n$map$snp) && identical(tf(n)$d$pos, c(100, 200, 300)) && any(grepl("chr:pos:ref:alt", unlist(n$h$notes))))
  # A paper's table: combined columns and typeset P values
  sc <- .split_combined(c("Lead SNP", "Chr:position (hg19)", "Effect/other allele", "OR (95% CI)", "Beta (SE)", "P"),
                        data.frame(a = c("rs1", "rs2"), b = c("1:1,000", "2:2000"), c = c("t/c", "A/G"), d = c("1.12 (1.05\xe2\x80\x931.19)", "0.90 (0.80 to 1.01)"), e = c("\xe2\x88\x920.15 (0.01)", "0.2 (0.03)"), f = c("3.2 \xc3\x97 10\xe2\x88\x928", "0.04"), stringsAsFactors = FALSE))
  expect("Round 79: combined columns of published tables are split (chr:pos, effect/other allele, OR with its 95% CI, beta with its SE), and typeset P values are read",
         identical(sc$head, c("Lead SNP", "Chromosome", "Position (hg19)", "Effect allele", "Other allele", "OR", "OR CI lower", "OR CI upper", "Beta", "SE", "P")) && identical(sc$body[[3]], c("1000", "2000")) &&
         identical(sc$body[[4]], c("T", "A")) && identical(sc$body[[8]], c("1.19", "1.01")) && identical(sc$body[[9]], c("-0.15", "0.2")) && isTRUE(all.equal(.num_parse(c("3.2 \xc3\x97 10\xe2\x88\x928", "1.2x10^-5", "<1e-300", "5E-8")), c(3.2e-8, 1.2e-5, 1e-300, 5e-8))))
  # SE from a 95% CI (log scale for OR), and per-row SE from P where the SE cell is missing
  ci <- .import_transform(data.frame(ea = "A", oa = "G", beta = c("1.2", "0.8"), ci_lower = as.character(exp(log(c(1.2, 0.8)) - 1.959964 * 0.05)), ci_upper = as.character(exp(log(c(1.2, 0.8)) + 1.959964 * 0.05)), stringsAsFactors = FALSE), list(scale = "or"))$d
  pr <- .import_transform(data.frame(ea = "A", oa = "G", beta = c("0.1", "0.2"), se = c("0.02", "."), p = c("1e-6", as.character(2 * stats::pnorm(-0.2 / 0.04))), stringsAsFactors = FALSE), list(scale = "beta", p_scale = "p"))
  expect("Round 79: the SE is derived from a 95% confidence interval (on the log scale for odds ratios), and for single rows whose SE is missing, from the P value",
         isTRUE(all.equal(ci$se, c(0.05, 0.05), tolerance = 1e-6)) && isTRUE(all.equal(ci$beta, log(c(1.2, 0.8)))) && isTRUE(all.equal(pr$d$se, c(0.02, 0.04))) && any(grepl("1 variant", pr$changes)))
  w <- .import_transform(data.frame(ea = "A", oa = "G", beta = c("1.1", "0.95", "1.2", "1.05", "0.9"), se = "0.02", stringsAsFactors = FALSE), list(scale = "beta"))
  expect("Round 79: odds ratios in a column read as beta are flagged (all positive and centred on 1)", any(grepl("as odds ratios are", w$warnings)))
  # The 1000 Genomes panel (fixture): build detected from rsID positions (GRCh37, or GRCh38 converted), rsIDs added by position and alleles
  options(mrgui.engine_dir = args_dir); old79 <- Sys.getenv("MRGUI_LD_DIR"); Sys.setenv(MRGUI_LD_DIR = file.path(args_dir, "test_fixtures", "ld_panel")); on.exit(Sys.setenv(MRGUI_LD_DIR = old79), add = TRUE)   # the fixture panel
  b37 <- import_build_guess(list(list(ID = "rs9100001", CHR = "1", POS = "1000000"), list(ID = "rs9100002", CHR = "1", POS = "1000100"), list(ID = "rs9200001", CHR = "1", POS = "15000000"), list(ID = "rs9300001", CHR = "1", POS = "40000000")),
                            list(snp = list(column = "ID"), chr = list(column = "CHR"), pos = list(column = "POS")))
  bl <- liftover_blocks(); inv <- function(p37) { bb <- bl[bl$qchr == "1" & bl$qstrand == "+", ]; k <- which(p37 - 1 >= bb$qstart & p37 - 1 < bb$qstart + bb$size)[1]; bb$tstart[k] + (p37 - 1 - bb$qstart[k]) + 1 }
  b38 <- import_build_guess(lapply(c(1000000, 1000100, 15000000, 40000000), function(p) list(ID = c("rs9100001", "rs9100002", "rs9200001", "rs9300001")[match(p, c(1000000, 1000100, 15000000, 40000000))], CHR = "1", POS = as.character(inv(p)))),
                            list(snp = list(column = "ID"), chr = list(column = "CHR"), pos = list(column = "POS")))
  rr <- .rsid_from_panel(data.frame(chr = c("1", "1", "1"), pos = c(1000000, 1000100, 5), ea = c("C", "A", "A"), oa = c("A", "G", "C"), stringsAsFactors = FALSE))
  expect("Round 79: the genome build is detected from where rsIDs sit in the 1000 Genomes panel (GRCh37 directly, GRCh38 after conversion), and position-only variants get rsIDs by position and alleles",
         identical(b37$build, "37") && identical(b38$build, "38") && identical(rr$snp, c("rs9100001", NA, NA)) && rr$n == 1L)
})

# ---- Round 80: narration per kind of wait, in every kind of study; every finished method reported; OpenGWAS populations ----
local({
  # fast methods that finish between two looks are all reported
  d <- file.path(tempfile("live80"), "pair"); dir.create(file.path(d, "02_scripts"), recursive = TRUE); dir.create(file.path(d, "04_tables")); dir.create(file.path(d, "03_console"))
  file.create(file.path(d, "02_scripts", c("00_run_all.R", "01_ivw_mre.R", "02_egger.R", "03_wm.R", "04_mode.R", "05_presso.R"))); said <- list(); live_reset()
  options(mrstudio.say = function(msg, why) said[[length(said) + 1L]] <<- list(msg = msg, why = why))
  live_scripts(d); file.create(file.path(d, "04_tables", paste0(c("ivw_mre", "egger", "wm"), "_estimates.csv"))); live_scripts(d)
  file.create(file.path(d, "04_tables", "mode_estimates.csv")); writeLines("05_presso.R", file.path(d, "03_console", "failed_scripts.txt")); live_scripts(d)
  options(mrstudio.say = NULL); msgs <- vapply(said, `[[`, "", "msg")
  expect("Round 80: every method that finished between two looks is reported (three at once, then the next one and a failed one by name)",
         any(grepl("^Inverse-variance weighted.* finished in .*\\(1 of 5\\)", msgs)) && any(grepl("^Finished: MR-Egger, Weighted median \\(3 of 5\\)", msgs)) && any(grepl("^Weighted mode finished in", msgs)) && any(grepl("MR-PRESSO did not finish: .*\\(5 of 5\\)", msgs)))
  # every engine action that narrates has its own box on the screen, the engine names the action in every message and marks its end
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  grp <- regmatches(js, regexpr("const LIVE_GROUP = \\{[^}]*\\}", js)); keys <- regmatches(grp, gregexpr("[a-z_]+(?=: ')", grp, perl = TRUE))[[1]]
  acts <- c("facts", "mv_prepare", "med_prepare", "bidir_prepare", "run_all", "build_package", "ogw_dl_exposure", "ogw_dl_outcome", "run_sens", "run_outliers", "mediation", "bidir_cml", "instruments", "run_ties", "compare_default", "init", "diagnostics")
  expect("Round 80: each action that narrates (two-sample, multivariable, mediation and bidirectional studies, reruns, outliers, publishing, downloads) has its own box group; messages name their action and every action's end is sent",
         all(acts %in% keys) && grepl('act = getOption("mrstudio.act", "")', app, fixed = TRUE) && grepl('ev("live_end", act = t)', app, fixed = TRUE) && grepl('bg_start(rq$dir, "run_pair", a, act = "run_all")', app, fixed = TRUE) && !grepl("S\\.live\\b", js))
  # the screen's boxes, run in node: a run opens its own box (a new clock) after the Check box closed; news from another action does not land in it
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "global.document = { getElementById: () => null }; global.S = { lives: {}, _pin: {}, _top: {} }; let now = 1000; Date.now = () => now; global.setTimeout = () => 0; global.clearTimeout = () => 0;",
      "eval(cst('LIVE_GROUP') + cst('LIVE_PREP') + cst('mmss') + grab('liveOpen') + grab('liveEnd') + grab('liveAdd') + grab('liveFollow') + grab('liveTick'));",
      "liveOpen('check'); liveAdd('Pair 1 of 2', '', 'facts'); now = 200000; liveEnd('check');",
      "now = 380000; liveAdd('Running 31 method scripts', '', 'run_all'); now = 381000; liveAdd('Instrument review: loading', '', 'instruments');",
      "console.log([S.lives.run.t0, S.lives.run.lines.length, S.lives.check.open, S.lives.check.lines.length, S.lives.review.lines.length].join(' '));"), f)
    o <- strsplit(system2("node", f, stdout = TRUE), " ")[[1]]
    expect("Round 80: on the screen, a run gets its own box and clock (it showed the Check step's clock), the Check box stays closed, and news from another action goes to that action's box",
           identical(o, c("380000", "1", "false", "1", "1")))
  }
  # populations: the GWAS's own (OpenGWAS) in the Check, the ancestry rule and the draft text, not the panel used for clumping
  r <- list(source = list(type = "opengwas", population = "Mixed"), facts = list(ancestry = "EUR")); r2 <- list(source = list(type = "opengwas", population = "European"), facts = list(ancestry = "EUR"))
  expect("Round 80: an OpenGWAS download's population is OpenGWAS's own (Mixed stays Mixed although its instruments were clumped with the EUR panel; European is EUR)",
         identical(.gwas_pop(r), "Mixed") && identical(.gwas_pop(r2), "EUR") && is.null(.gwas_pop(list(source = list(type = "file"), facts = list(ancestry = "EUR")))))
})

# ---- Round 81: LD-based methods with the panel of the GWAS's ancestry; Mixed data only with the analyst's accepted choice ----
local({
  pd <- tempfile("panel81"); ld <- tempfile("ldsc81"); dir.create(pd); file.create(file.path(pd, c("EUR.bed", "EAS.bed")))
  full <- function(d) { dir.create(d, recursive = TRUE); file.create(file.path(d, c(paste0(1:22, ".l2.ldscore.gz"), paste0(1:22, ".l2.M_5_50")))) }
  full(file.path(ld, "eur_w_ld_chr")); writeLines("SNP A1 A2", file.path(ld, "w_hm3.snplist"))
  rc <- function(tr, anc, pop = NULL) list(trait = tr, facts = list(ancestry = anc), source = if (is.null(pop)) list(type = "file") else list(type = "opengwas_vcf", population = pop))
  eu <- rc("LDL", "EUR", "European"); eu2 <- rc("CHD", "EUR"); mx <- rc("CHD mixed", "", "Mixed"); mx2 <- rc("LDL mixed", "", "Mixed"); ea <- rc("BMI EAS", "EAS"); ea2 <- rc("T2D EAS", "EAS")
  r1 <- ldref_resolve(list(eu, eu2), "mrlap", NULL, ld, pd)
  expect("Round 81: two European GWAS use the LDSC authors' European LD scores, with nothing to accept and no Limitations sentence",
         identical(r1$source, "official") && is.null(r1$accepted) && !length(ldref_limitation(list(method = "mrlap", reference = r1$what, accepted = NULL), c("LDL", "CHD"))))
  i2 <- ldref_info(list(eu, mx), "cause", ld, pd); e2 <- tryCatch(ldref_resolve(list(eu, mx), "cause", NULL, ld, pd), error = conditionMessage)
  r2 <- ldref_resolve(list(eu, mx), "cause", list(pop = "EAS", ok = TRUE), ld, pd)
  expect("Round 81: a GWAS labelled Mixed needs the analyst's acceptance; with one European GWAS the European panel is used whatever was picked, and the acceptance is dated",
         isTRUE(i2$needs_accept) && i2$fixed && grepl("labelled Mixed", e2) && grepl("I accept this and take responsibility for it", e2, fixed = TRUE) &&
         identical(r2$pop, "EUR") && identical(basename(r2$bfile), "EUR") && isTRUE(r2$accepted$ok) && grepl("^\\d{4}-\\d\\d-\\d\\d", r2$accepted$at))
  r3 <- ldref_resolve(list(mx2, mx), "cause", list(pop = "EAS", ok = TRUE), ld, pd)
  e3 <- tryCatch(ldref_resolve(list(mx2, mx), "ldsc", list(pop = "EAS", ok = TRUE), ld, pd), error = conditionMessage)
  e3b <- tryCatch(ldref_resolve(list(mx2, mx), "cause", list(pop = "AFR", ok = TRUE), ld, pd), error = conditionMessage)
  expect("Round 81: for two Mixed GWAS the analyst's panel is used (East Asian for CAUSE); LD scores not computed yet and a panel not installed are refused with what to do",
         identical(r3$pop, "EAS") && identical(basename(r3$bfile), "EAS") && grepl("LD scores for EAS have not been computed yet.*about 30 minutes", e3) && grepl("AFR panel; install that panel first", e3b))
  full(file.path(ld, "computed", "EAS")); r4 <- ldref_resolve(list(ea, ea2), "mrapss", NULL, ld, pd)
  l4 <- ldref_limitation(list(method = "mrapss", reference = r4$what, accepted = NULL), c("BMI EAS", "T2D EAS"))
  expect("Round 81: two East Asian GWAS use LD scores computed from the East Asian panel and that panel, without acceptance; the Limitations say the scores were computed by MR Studio",
         identical(r4$source, "EAS") && grepl("computed/EAS$", r4$scores) && identical(basename(r4$bfile), "EAS") && is.null(r4$accepted) &&
         grepl("computed by MR Studio from the 1000 Genomes Phase 3 EAS panel \\(504 people\\)", l4) && grepl("less precise", l4))
  ref <- function(a, b, m) ldref_info(list(a, b), m, ld, pd)$refused
  expect("Round 81: different ancestries, an ancestry without a panel, and LHC-MR with Mixed or non-European data are refused with the reason; LHC-MR on two European GWAS is not",
         grepl("different ancestries \\(EUR and EAS\\)", ref(eu, ea, "ldsc")) && grepl("Middle Eastern ancestry, which has no 1000 Genomes panel", ref(eu, rc("X", "", "Middle Eastern"), "cause")) &&
         grepl("UK10K", ref(eu, mx, "lhcmr")) && grepl("UK10K", ref(ea, ea2, "lhcmr")) && !nzchar(ref(eu, eu2, "lhcmr")) && !nzchar(ref(eu, mx, "mrlap")))
  # saved beside the result; the draft's Limitations sentence names the datasets, the panel, the date and what may be biased
  h <- list(dir = tempfile("study81")); dir.create(h$dir); old <- get("manifest_register", globalenv()); assign("manifest_register", function(...) invisible(NULL), globalenv())
  on.exit(assign("manifest_register", old, globalenv()), add = TRUE)
  pr <- list(folder = "P01_LDL__to__CHD", exName = "LDL", outName = "CHD mixed"); ldref_save(h, pr, r2); back <- ldref_read(h, pr, "cause")
  lim <- ldref_limitation(back, c("LDL", "CHD mixed"))
  expect("Round 81: the LD reference and the acceptance are saved beside the result, and the Limitations sentence names the dataset labelled Mixed, the panel, the date and what may be biased",
         file.exists(file.path(h$dir, "04_across_pairs", "cause", "P01_LDL__to__CHD_ld_reference.json")) && identical(back$pop, "EUR") && isTRUE(back$accepted$ok) &&
         grepl("CAUSE for LDL and CHD mixed used the 1000 Genomes Phase 3 EUR panel", lim) && grepl("CHD mixed \\(Mixed\\)", lim) && grepl(substr(r2$accepted$at, 1, 10), lim, fixed = TRUE) && grepl("causal and sharing models", lim))
  # every method uses it: no European-only check is left in the four methods, and each saves its reference
  src <- paste(unlist(lapply(c("ldsc_core.R", "mrlap_core.R", "mrapss_core.R", "cause_core.R"), function(f) readLines(file.path(args_dir, f), warn = FALSE))), collapse = "\n")
  expect("Round 81: LDSC, MRlap, MR-APSS and CAUSE resolve their LD reference (no European-only check left) and save it with the result",
         !grepl("must be of European ancestry", src) && length(gregexpr("ldref_resolve\\(lapply\\(ds", src)[[1]]) == 4L && length(gregexpr("ldref_save\\(h, pair, lr\\)", src)[[1]]) == 4L)
  # Settings: the copy job's note follows the current pins (SAS showed "differs" while its files matched)
  pd2 <- tempfile("panel81b"); dir.create(pd2); file.create(file.path(pd2, paste0("SAS", c(".bed", ".bim", ".fam"))))
  writeLines(jsonlite::toJSON(list(state = "done", mode = "folder", pops = list("SAS"), pinned = FALSE), auto_unbox = TRUE), file.path(pd2, "download_status.json"))
  om <- get("ld_panel_matches_pin", globalenv()); assign("ld_panel_matches_pin", function(p, dir) TRUE, globalenv()); on.exit(assign("ld_panel_matches_pin", om, globalenv()), add = TRUE)
  s1 <- ld_panel_status(pd2); assign("ld_panel_matches_pin", function(p, dir) FALSE, globalenv()); s2 <- ld_panel_status(pd2)
  expect("Round 81: the panel copy note is judged with the current pins (it showed the flag written at install time)", isTRUE(s1$job$pinned) && identical(s2$job$pinned, FALSE))
  # the screen: a Mixed pair needs the tick before the Run button is offered; the panel used is shown beside the result
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "global.S = { ldscRef: { official: true, computed: [] } }; global.send = () => 0; global.esc = (x) => String(x);",
      "eval(cst('POPN') + grab('ldrefState') + grab('ldrefNote'));",
      "const av = { EUR: { panel: true, scores: true, official: true }, EAS: { panel: true, scores: false, official: false } };",
      "const R = { anc: { name: 'MRlap', pop: 'EUR', fixed: false, needs_accept: true, unknown: [{ trait: 'CHD', label: 'Mixed' }], refused: '', needs: { scores: true, panel: false }, avail: av, bias: 'the corrected effect' } }, pr = { folder: 'P01' };",
      "const a = ldrefState('mrlap', pr, R); S.ldacc['mrlap|P01'].ok = true; const b = ldrefState('mrlap', pr, R); S.ldacc['mrlap|P01'] = { pop: 'EAS', ok: true }; const c = ldrefState('mrlap', pr, R);",
      "const n = ldrefNote({ ldref: { reference: 'the LDSC authors\\' European LD scores', accepted: { at: '2026-11-21 19:30:00' } } });",
      "console.log(JSON.stringify([a.ok, /labelled Mixed/.test(a.html), /I accept this and take responsibility for it/.test(a.html), b.ok, b.accept, c.ok, /not been computed yet/.test(c.html), /2026-11-21/.test(n)]));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""), simplifyVector = FALSE)
    expect("Round 81: on the screen, a pair with Mixed data shows the warning and the tick, offers the run only after the tick, sends the panel and the acceptance, and shows the acceptance date beside the result",
           identical(o[[1]], FALSE) && isTRUE(o[[2]]) && isTRUE(o[[3]]) && isTRUE(o[[4]]) && identical(o[[5]], list(pop = "EUR", ok = TRUE)) && identical(o[[6]], FALSE) && isTRUE(o[[7]]) && isTRUE(o[[8]]))
  }
})

# Round 82: the European LD scores download in a background R process, with progress, a time limit per connection and resume
# (it ran inside the app: a stalled connection froze the app at 18 of 34 MB with no sign of progress)
local({
  pay <- tempfile(); set.seed(82); writeBin(as.raw(sample(0:255, 300000, TRUE)), pay); md5 <- unname(tools::md5sum(pay))
  srv <- tempfile(fileext = ".R"); pidf <- tempfile(); port <- httpuv::randomPort()
  writeLines(c("a <- commandArgs(TRUE); x <- readBin(a[1], 'raw', file.size(a[1])); writeLines(as.character(Sys.getpid()), a[3])",
    "hd <- list('Content-Type' = 'application/octet-stream')",
    "httpuv::runServer('127.0.0.1', as.integer(a[2]), list(call = function(req) { r <- if (is.null(req$HTTP_RANGE)) '' else req$HTTP_RANGE",
    "  if (nzchar(r) && !grepl('norange', req$QUERY_STRING)) { s <- as.numeric(sub('bytes=([0-9]+)-.*', '\\\\1', r)); list(status = 206L, headers = hd, body = x[(s + 1):length(x)]) }",
    "  else list(status = 200L, headers = hd, body = x) }))"), srv)
  rscript_background(c("--vanilla", shQuote(srv), shQuote(pay), port, shQuote(pidf)), log = tempfile())   # as the app starts R (a moved runtime needs RHOME; plain Rscript failed on the CI Macs)
  on.exit(if (file.exists(pidf)) tools::pskill(as.integer(readLines(pidf))), add = TRUE)
  url <- sprintf("http://127.0.0.1:%d/f.bin", port)
  up <- FALSE; for (i in 1:240) { if (isTRUE(tryCatch(curl::curl_fetch_memory(url)$status_code == 200, error = function(e) FALSE))) { up <- TRUE; break }; Sys.sleep(0.5) }
  dl <- function(...) tryCatch({ ldsc_download_resume(...); TRUE }, error = function(e) { cat("   download test:", conditionMessage(e), "\n"); FALSE })
  p1 <- tempfile(); ok1 <- dl(url, p1)
  p2 <- tempfile(); writeBin(readBin(pay, "raw", 100000), p2); first <- NA; ok2 <- dl(url, p2, progress = function(n) if (is.na(first)) first <<- n)
  p3 <- tempfile(); writeBin(as.raw(rep(7, 100000)), p3); ok3 <- dl(paste0(url, "?norange"), p3)
  e <- tryCatch(ldsc_download_resume(sprintf("http://127.0.0.1:%d/f.bin", httpuv::randomPort()), tempfile(), tries = 2L, wait = 0), error = function(e) conditionMessage(e))
  expect("Round 82: the LD score download continues where it stopped (Range), starts over when the server ignores Range, and stops with a clear message after its attempts",
         up && ok1 && ok2 && ok3 && identical(unname(tools::md5sum(p1)), md5) && identical(unname(tools::md5sum(p2)), md5) && isTRUE(first > 100000) && identical(unname(tools::md5sum(p3)), md5) &&
         grepl("after 2 attempts", e) && grepl("continue where it stopped", e))
  d <- tempfile(); dir.create(d); .ldsc_fetch_write(d, state = "running", pid = 999999L, done_bytes = 5, bytes = 10)
  s <- ldsc_fetch_read(d)
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); core <- paste(readLines(file.path(args_dir, "ldsc_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 82: the download runs in the background (the app no longer downloads it itself; LD score computation fetches its 5 MB list with the resumable download), and a job ended by closing the app reads as stopped",
         grepl("ldsc_fetch = { r <- tryCatch(ldsc_fetch_start()", app, fixed = TRUE) && !grepl("ldsc_ref_fetch()", app, fixed = TRUE) && !grepl('ldsc_ref_fetch("hm3", dir)\n', core, fixed = TRUE) &&
         identical(s$state, "stopped") && grepl("continue where it stopped", s$msg) && "fetch" %in% names(ldsc_status(d)))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "global.esc = (x) => String(x); let sent = []; global.send = (a) => sent.push(a); let t = 0; global.setTimeout = (fn, ms) => { t = ms; return 1; }; global.clearTimeout = () => 0;",
      "eval(grab('ldscFetchUi') + grab('ldscPoll'));",
      "const a = ldscFetchUi({ fetch: { state: 'running', step: 'downloading', done_bytes: 9437184, bytes: 33357890 } }), b = ldscFetchUi({ fetch: { state: 'error', msg: 'The download stopped after 5 attempts' } }), c = ldscFetchUi({});",
      "global.S = { ldscRef: { fetch: { state: 'running' } } }; ldscPoll();",
      "console.log([/9\\.0 of 31\\.8 MB/.test(a) && !/button/.test(a), /Continue the download/.test(b) && /after 5 attempts/.test(b), /34 MB/.test(c), t].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE), collapse = "")
    expect("Round 82: on the screen, the download shows the megabytes received, offers to continue after a stop, and is followed every 2 seconds",
           identical(o, "true true true 2000"))
  }
})


# Round 83: long analyses run in a background process, so the Studies screen lists and opens studies while a study runs (the engine
# answered nothing for the minutes a pair took), a run stays with its own study, and the screen keeps a running study's state aside
local({
  h <- studio_new("R83 background"); DBI::dbDisconnect(h$con)
  old <- options(mrgui.engine_dir = args_dir); on.exit(options(old), add = TRUE)
  job <- bg_start(h$dir, "mediation", list(ci = 0.95), act = "mediation")
  run_now <- length(bg_running(h$dir)) == 1L && identical(studies_overview()[[which(vapply(studies_overview(), `[[`, "", "name") == "R83 background")]]$status, "RUNNING")
  for (i in 1:240) { r <- bg_poll(job, 0); if (isTRUE(r$done)) break; Sys.sleep(0.5) }
  ts <- vapply(r$lines, function(l) jsonlite::parse_json(l)$t, "")
  expect("Round 83: an analysis runs as a background job of its study (listed as RUNNING meanwhile); its messages arrive, as the screen would get them, and it ends done",
         run_now && isTRUE(r$done) && isTRUE(r$ok) && all(c("live", "mediation", "live_end") %in% ts) && !length(bg_running(h$dir)) &&
         identical(jsonlite::parse_json(r$lines[ts == "mediation"])$rows, list()))
  # a study opened while its job runs keeps the job's task running; with no job, a task left running by a crash goes back to pending
  h2 <- studio_open("R83 background"); db_upsert_task(h2$con, "t83", "method", "ivw_mre", "1"); DBI::dbExecute(h2$con, "UPDATE tasks SET state = 'running' WHERE task_id = 't83'"); DBI::dbDisconnect(h2$con)
  fake <- file.path(h$dir, ".engine", "jobs", "run_pair_fake"); dir.create(fake, recursive = TRUE); writeLines(jsonlite::toJSON(list(state = "running", pid = Sys.getpid()), auto_unbox = TRUE), file.path(fake, "status.json"))
  h3 <- studio_open("R83 background"); kept <- DBI::dbGetQuery(h3$con, "SELECT state FROM tasks WHERE task_id = 't83'")$state; DBI::dbDisconnect(h3$con)
  unlink(fake, recursive = TRUE); h4 <- studio_open("R83 background"); back <- DBI::dbGetQuery(h4$con, "SELECT state FROM tasks WHERE task_id = 't83'")$state; DBI::dbDisconnect(h4$con)
  gone <- file.path(h$dir, ".engine", "jobs", "x_gone"); dir.create(gone); file.create(file.path(gone, "events.jsonl")); writeLines('{"state":"running","pid":999999}', file.path(gone, "status.json")); g <- bg_poll(gone, 0)
  runner <- paste(readLines(file.path(dirname(args_dir), "..", "contracts", "r", "runner.R"), warn = FALSE), collapse = "\n")
  expect("Round 83: opening a study does not reset the running task of its background job (it still recovers tasks of a crash); a job whose process vanished ends with a message; the database waits for the other process's write",
         identical(kept, "running") && identical(back, "pending") && isTRUE(g$done) && any(grepl("stopped before it finished: its R process ended without a result", g$lines, fixed = TRUE)) &&
         regexpr("sqliteSetBusyHandler", runner) < regexpr("journal_mode=WAL", runner))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); bodies <- paste(vapply(BG_ACTIONS, function(f) paste(deparse(f), collapse = "\n"), ""), collapse = "\n")
  expect("Round 83: the run of every kind of study (one pair at a time), the sensitivity, tie and outlier reanalyses, mediation, bidirectional MR-cML, LD score regression and the publication package run in the background; a run stays with its own study",
         setequal(names(BG_ACTIONS), c("run_pair", "run_sens", "run_outliers", "run_ties", "run_harm", "mediation", "bidir_cml", "build_package", "ldsc", "mv_corr", "validate", "screen_store_move", "genes_lookup", "verify_run", "compare_list", "compare_run", "grid_options", "grid_run", "reviewer_check", "prior_check", "pop_closest", "screen_run", "scale_convert", "diag_ping")) &&
         all(vapply(c("mediation", "bidir_cml", "run_sens", "run_outliers", "run_ties", "run_harm", "build_package"), function(k) grepl(sprintf('%s = bg_go("%s", a)', k, k), app, fixed = TRUE), TRUE)) &&
         grepl('if (identical(t, "ldsc")) return(bg_go("ldsc", a))', app, fixed = TRUE) && grepl('bg_start(rq$dir, "run_pair", a, act = "run_all")', app, fixed = TRUE) &&
         grepl("rq$dir <- rv$h$dir", app, fixed = TRUE) && grepl("A run is already going on in", app, fixed = TRUE) && !grepl("rv$h", bodies, fixed = TRUE) && !grepl("(?<![a-z_])run_one\\(", app, perl = TRUE))
  cz <- paste(readLines(file.path(args_dir, "cause_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 83: CAUSE's memory estimate covers the measured peak (7.35 GB for 8.5 million variants in the shipped runtime), and its script says it needs loo 2.8.0 before it starts (newer loo stops it at the very end)",
         CAUSE_MEMORY_GB(8479693) >= 7.35 && CAUSE_MEMORY_GB(8479693) < 8.5 && grepl("CAUSE needs loo 2.8.0", cz, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "global.S = { lives: {} }; let sent = [], drawn = 0; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => { if (!S._quiet) drawn++; }; global.liveTick = () => 0;",   # Round 90: a restored study restarts its live box
      "global.send = (t, p) => { if (S._quiet) { (S._deferred = S._deferred || []).push([t, p]); return; } sent.push(t); };",
      "global.handle = (m) => { if (m.t === 'pair_done') { S.run.done++; S.payloads[m.folder] = 1; } if (m.t === 'run_queue_done') { S.run.state = 'done'; send('mediation'); } render(); };",
      "const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };",
      "eval(cst('PARAM_DEFAULTS') + arr('STUDY_KEYS') + arr('PAIR_CACHES') + grab('prepReset') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('inStudy') + grab('route') + grab('geneMap') + grab('pairsByFolder') + grab('applyStudy')); global.scrNorm = (x) => x;",
      "applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: {} }); S.run = { state: 'running', done: 0, total: 2 }; S.ldsc = { P01: { rows: ['A'] } };",
      "applyStudy({ name: 'B', dir: '/b', pairs: [], payloads: {} }); const freshB = S.name === 'B' && !S.run && !Object.keys(S.ldsc).length;",
      "drawn = 0; route({ t: 'pair_done', _study: 'A', folder: 'P01' }); route({ t: 'run_queue_done', _study: 'A' }); const quietB = S.name === 'B' && !S.payloads.P01 && sent.length === 0;",
      "route({ t: 'pair_done', _study: 'Z', folder: 'P09' });",
      "const back = applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: { P02: 2 } });",
      "console.log([freshB, quietB, !!S.notice && /\"A\": the run finished/.test(S.notice.msg), back === true && S.run.done === 1 && S.run.state === 'done' && S.payloads.P01 === 1 && S.payloads.P02 === 2 && S.ldsc.P01.rows[0] === 'A', sent.join(','), Object.keys(S.parked).length].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 83: on the screen, a running study is set aside when another is opened (the other starts clean, without the first's results), its news is filed into it without drawing, and opening it again shows it as it is, its requests sent then",
           identical(o, "true true true true mediation 0"))
  }
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "global.S = {}; let sent = 0; global.send = () => { sent++; }; global.STEPS = []; global.liveEndAll = () => 0; global.window = { scrollTo: () => 0 }; global.render = () => 0; global.outUnprepared = () => [];",   # Round 88: go() prepares two-sample outcomes
      "eval(grab('openStudy') + grab('go'));",
      "openStudy('A', 'auto'); openStudy('A', 'auto'); const once = sent === 1;",
      "const ok1 = !!S._opening && S._opening.nav === (S._nav || 0);",
      "go('outliers'); const late = !(S._opening && S._opening.nav === (S._nav || 0));",
      "console.log([once, ok1, late, S.screen].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    st <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    expect("Round 83: a study opens once however often it is clicked, and an answer that arrives after the analyst moved on (clicks queued while the engine was busy) no longer jumps back to Results",
           identical(o, "true true true outliers") && grepl("if (!w || w.name !== m.name || w.nav !== (S._nav || 0)) break;", st, fixed = TRUE))
  }
})


# Round 84: opening a study is fast. Each script is read once for the settings (it was read again for every setting), a pair's results
# are kept while its files stay the same, their JSON is made once, and the status checks no longer load packages to see if they exist.
local({
  h <- studio_new("R84 fast open"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger", "wm"), idx = 1L, params = list(ci_level = 0.95))
  fo <- r$pair_folder; pd <- file.path(h$dir, "03_pairs", fo)
  b0 <- .pair_payload_build(h$dir, fo); p1 <- pair_payload(h$dir, fo)
  t0 <- Sys.time(); p2 <- pair_payload(h$dir, fo); fast <- as.numeric(Sys.time() - t0, units = "secs") < 0.05
  ef <- file.path(pd, "04_tables", "wm_estimates.csv"); keep <- readLines(ef); e <- utils::read.csv(ef); e$estimate[1] <- 123.25; Sys.sleep(1.1); utils::write.csv(e, ef, row.names = FALSE)
  p3 <- pair_payload(h$dir, fo); writeLines(keep, ef); Sys.sleep(1.1); Sys.setFileTime(ef, Sys.time()); p4 <- pair_payload(h$dir, fo)
  wm3 <- Filter(function(x) identical(x$method, "wm"), p3$estimates)[[1]]$estimate
  expect("Round 84: a pair's results are built once and kept while its files stay the same; a changed file builds them again; they equal a fresh build",
         identical(p1, b0) && identical(p2, b0) && fast && identical(wm3, 123.25) && identical(p4, b0))
  expect("Round 84: the results' JSON is made once and is what Shiny would send for them",
         identical(as.character(pair_payload_json(h$dir, fo)), as.character(shiny:::toJSON(b0))) && identical(pair_payload_json(h$dir, fo), pair_payload_json(h$dir, fo)))
  sc <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"); i <- regexpr("pair_settings <- function", sc, fixed = TRUE)
  ps <- substr(sc, i, i + regexpr("\n}\n", substr(sc, i, nchar(sc)), fixed = TRUE))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  lh <- paste(readLines(file.path(args_dir, "lhcmr_core.R"), warn = FALSE), collapse = "\n"); ld <- paste(readLines(file.path(args_dir, "ldsc_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 84: settings read each script once; opening a study sends the kept JSON; the LHC-MR and LDSC status checks see whether a package is installed without loading it",
         lengths(regmatches(ps, gregexpr("readLines(", ps, fixed = TRUE))) == 1L && grepl("lns <- readLines(f, warn = FALSE)", ps, fixed = TRUE) &&
         grepl("pair_payload_json(h$dir, p$folder)", app, fixed = TRUE) && grepl("pair_payload_json(h$dir, sn$folder)", app, fixed = TRUE) &&
         grepl('package = nzchar(system.file(package = "lhcMR"))', lh, fixed = TRUE) && grepl('genomicsem = nzchar(system.file(package = "GenomicSEM"))', ld, fixed = TRUE) &&
         identical(pair_settings(h$dir, fo)$ci_level, 0.95))
  # the recipe of a dataset is read without its table (LHC-MR's options read a complete GWAS of millions of rows to know its variant count)
  lib <- library_list(); nm <- if (length(lib)) lib[[1]]$trait else NULL
  srcs <- paste(vapply(c("lhcmr_core.R", "app.R", "mv_core.R", "report_core.R"), function(f) paste(readLines(file.path(args_dir, f), warn = FALSE), collapse = "\n"), ""), collapse = "\n")
  expect("Round 84: a dataset's recipe is read without its table wherever only the recipe is needed (LHC-MR options took 10 to 14 s for a complete GWAS)",
         !is.null(nm) && identical(library_recipe(nm), library_dataset(nm)$recipe) && grepl("is not in the Data library any more", err_of(library_recipe("no such dataset"))) &&
         !grepl("library_dataset\\([^)]*\\)\\$recipe", srcs))
})


# Round 85: CAUSE starts when its measured peak fits in 85% of the free memory (half, the rule for estimated peaks, kept a 16 GB Mac from
# running it on complete GWAS: about 7 GB for 8.5 million variants needed 14 GB free); the other analyses keep the half rule
local({
  mi <- list(available_gb = 9.3, total_gb = 16); cz <- paste(readLines(file.path(args_dir, "cause_core.R"), warn = FALSE), collapse = "\n")
  a <- mem_check(CAUSE_MEMORY_GB(8479693), "CAUSE", mi, share = CAUSE_SAFE_SHARE); b <- mem_check(CAUSE_MEMORY_GB(8479693), "CAUSE", mi); c <- mem_check(CAUSE_MEMORY_GB(1.2e7), "CAUSE", mi, share = CAUSE_SAFE_SHARE)
  expect("Round 85: CAUSE on complete GWAS of 8.5 million variants starts with 9.3 GB free (85% rule), the half rule would refuse it, and a larger one is still refused with the memory it needs",
         isTRUE(a$ok) && !isTRUE(b$ok) && !isTRUE(c$ok) && grepl("starts only when about 12.4 GB is free", c$msg) && grepl('mem_check(CAUSE_MEMORY_GB(rows), "CAUSE", share = CAUSE_SAFE_SHARE)', cz, fixed = TRUE) &&
         identical(RES_SAFE_SHARE, 0.5))
  # Round 86: MRlap measured on the same complete GWAS (7.55 GB peak; the estimate from the package example said 6.9 GB)
  lp <- paste(readLines(file.path(args_dir, "mrlap_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 86: MRlap's memory estimate covers its measured peak on complete GWAS (7.55 GB for 8.5 million variants) and, measured, starts at 85% of the free memory",
         MRLAP_MEMORY_GB(8479693) >= 7.55 && MRLAP_MEMORY_GB(8479693) < 8.5 && isTRUE(mem_check(MRLAP_MEMORY_GB(8479693), "MRlap", list(available_gb = 9.6, total_gb = 16), share = MRLAP_SAFE_SHARE)$ok) &&
         grepl('mem_check(MRLAP_MEMORY_GB(rows), "MRlap", share = MRLAP_SAFE_SHARE)', lp, fixed = TRUE))
})

# Round 86: the draft text of a pair run with MR-Egger and another method that estimates an intercept stopped with an
# error ("the condition has length > 1"); bootstrapped MR-Egger and MR-GRIP have one too. It reports MR-Egger's own intercept
local({
  h <- studio_new("R86 two intercepts"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger", "egger_boot"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = r$exposure_label %||% "expA", outName = r$outcome_label %||% "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger", "egger_boot"))))
  cx <- pair_context(h, ui_state_get(h$con, "pairs")[[1]]); n_ic <- sum(cx$est$estimand == "pleiotropy_intercept")
  eg <- cx$est$estimate[cx$est$estimand == "pleiotropy_intercept" & cx$est$method == "egger"]
  tx <- tryCatch(report_text(list(cx), "R86"), error = function(e) conditionMessage(e))
  expect("Round 86: the draft text of a pair with two intercept estimates (MR-Egger and bootstrapped MR-Egger) is written, with MR-Egger's own intercept",
         n_ic >= 2 && is.list(tx) && any(grepl(sprintf("The MR-Egger intercept was %s", .fnum(eg, 4)), unlist(tx$results), fixed = TRUE)))
})

# Round 87: lead variants that tie at the smallest P value when CAUSE clumps (ieugwasr then picks one arbitrarily) are stated beside the
# CAUSE result and in the Limitations of the draft text (the warning was only in the run's log)
local({
  d <- tempfile(); dir.create(file.path(d, "04_across_pairs", "cause"), recursive = TRUE); h <- list(dir = d); pr <- list(folder = "P01_X__to__Y", exName = "LDL", outName = "CHD")
  cd <- file.path(d, "04_across_pairs", "cause"); utils::write.csv(data.frame(gamma = 0.29, gamma_lower = 0.21, gamma_upper = 0.38, p = 4e-4, instruments = 862), file.path(cd, "P01_X__to__Y_results.csv"), row.names = FALSE)
  w1 <- "3 variants for Se6ATg share the smallest p-value (0), e.g. because of numerical underflow"; w2 <- "2 variants for Ab12Cd share the smallest p-value (0), e.g. because"
  writeLines(c("Refining grid", "Warning messages:", paste("1:", w1), paste("2:", w2)), file.path(cd, "P01_X__to__Y_job.log"))
  a <- cause_ties(h, pr); ta <- cause_ties_text(cause_pair_read(h, pr))
  writeLines(character(), file.path(cd, "P01_X__to__Y_ties.txt")); b <- cause_ties(h, pr)          # a new run with no tie: the empty file wins over the log
  writeLines("4 variants for Zz share the smallest p-value (1e-200), e.g. because p-values were capped", file.path(cd, "P01_X__to__Y_ties.txt")); cc <- cause_ties(h, pr); tc <- cause_ties_text(cause_pair_read(h, pr))
  expect("Round 87: the CAUSE tie warning is read from the run (or, for an older run, its log): regions and variants counted, worded for P = 0 and for capped P values; none when the run had none",
         identical(a$groups, 2L) && identical(a$variants, 5L) && grepl("5 variants in 2 regions shared the smallest P value (recorded as P = 0, a value too small to be stored)", ta, fixed = TRUE) &&
         grepl("CAUSE for LDL on CHD", ta, fixed = TRUE) && is.null(b) && identical(cc$variants, 4L) && grepl("P = 1e-200, perhaps capped", tc, fixed = TRUE) && grepl("of that region was chosen arbitrarily", tc, fixed = TRUE))
  cz <- paste(readLines(file.path(args_dir, "cause_core.R"), warn = FALSE), collapse = "\n"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 87: the CAUSE script keeps the clumping's tie warnings in its own file; the draft text's Limitations and the screen message carry the sentence",
         grepl("cl <- withCallingHandlers(ieugwasr::ld_clump(", cz, fixed = TRUE) && grepl('_ties.txt', cz, fixed = TRUE) && grepl("invokeRestart(\\\"muffleWarning\\\")", cz, fixed = TRUE) &&
         grepl("txt$limitations <- c(txt$limitations, unlist(lapply(cau, cause_ties_text)))", rc, fixed = TRUE) && grepl("ties = if (is.null(res)) \"\" else paste(cause_ties_text(res)", app, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const i = src.indexOf(\"case 'cause':\"); const line = src.slice(i, src.indexOf('\\n', i)); const j = src.indexOf('function causeSection('); const body = src.slice(j, src.indexOf('\\nfunction ', j + 10));",
      "console.log([/ties: m\\.ties \\|\\| ''/.test(line), /R\\.ties \\? '<div role=\"note\"/.test(body)].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 87: on the screen, the CAUSE message keeps the tie sentence and the result shows it as a note", identical(o, "true true"))
  }
})


# Round 88: a two-sample study picks its outcome once. An OpenGWAS outcome download holds only the variants looked up for one exposure
# (so the other exposures' pairs were refused at Check); for each other exposure it is now looked up again at that exposure's instruments,
# with the same proxy settings, preferring a lookup the study already has, then one in the Data library
local({
  rt <- tempfile(); lib <- file.path(rt, "Data library"); dir.create(lib, recursive = TRUE)
  put <- function(nm, src, ex, out) { dir.create(file.path(lib, nm)); writeLines(jsonlite::toJSON(list(trait = nm, source = src, usable_as_exposure = ex, usable_as_outcome = out), auto_unbox = TRUE, null = "null"), file.path(lib, nm, "recipe.json")) }
  py <- list(proxies = TRUE, rsq = 0.8, maf_threshold = 0.3)
  for (x in c("LDL", "BMI", "HDL")) put(x, list(type = "opengwas", id = paste0("ieu-", x)), TRUE, FALSE)
  put("CHD for LDL", list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease", for_exposure = "LDL", params = py), FALSE, TRUE)
  put("CHD for BMI", list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease", for_exposure = "BMI", params = py), FALSE, TRUE)
  put("LDL full", list(type = "opengwas_vcf", id = "ieu-a-300"), TRUE, TRUE); put("My CHD", list(type = "import"), FALSE, TRUE)
  calls <- list(); fake <- function(id, exposure_name, jwt, proxies, rsq, maf, name, offline, root) { calls[[length(calls) + 1L]] <<- list(id = id, ex = exposure_name, proxies = proxies, rsq = rsq, maf = maf); put(name, list(type = "opengwas", id = id, for_exposure = exposure_name, params = py), FALSE, TRUE); list(trait = name) }
  old <- options(mrstudio.say = function(...) NULL); on.exit(options(old), add = TRUE)
  a <- pair_outcome_for("lib:LDL", "lib:CHD for LDL", "tok", root = rt, get_outcome = fake)
  b <- pair_outcome_for("lib:BMI", "lib:CHD for LDL", "tok", root = rt, get_outcome = fake, prefer = c("lib:CHD for LDL", "lib:CHD for BMI"))
  n0 <- length(calls); cc <- pair_outcome_for("lib:HDL", "lib:CHD for LDL", "tok", root = rt, get_outcome = fake)
  again <- pair_outcome_for("lib:HDL", "lib:CHD for BMI", "tok", root = rt, get_outcome = fake)          # the new lookup is reused
  d <- tryCatch(pair_outcome_for("lib:LDL full", "lib:CHD for BMI", "tok", root = rt, get_outcome = fake), error = function(e) conditionMessage(e))
  e <- pair_outcome_for("lib:HDL", "lib:My CHD", "tok", root = rt, get_outcome = fake)
  expect("Round 88: an OpenGWAS outcome serves other exposures: kept for its own, the study's own lookup preferred, otherwise looked up once with the same proxy settings and reused; refused with the reason for an exposure that is not an OpenGWAS instrument set; an imported outcome is left as it is",
         identical(a$out, "lib:CHD for LDL") && identical(b$out, "lib:CHD for BMI") && n0 == 0L && length(calls) == 1L &&
         identical(calls[[1]]$id, "ieu-a-7") && identical(calls[[1]]$ex, "HDL") && isTRUE(calls[[1]]$proxies) && identical(calls[[1]]$rsq, 0.8) && identical(calls[[1]]$maf, 0.3) &&
         grepl("^lib:Coronary heart disease for HDL", cc$out) && grepl("downloaded", cc$note) && identical(again$out, cc$out) &&
         grepl("was downloaded from OpenGWAS only for the instruments of \"BMI\"", d) && grepl("choose the outcome's complete GWAS or import it", d) && identical(e$out, "lib:My CHD"))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 88: the engine prepares a two-sample study's outcomes on request, the study's own outcomes preferred",
         grepl("out_prepare = {", app, fixed = TRUE) && grepl("prefer = pref", app, fixed = TRUE) && grepl('ev("out_ready", sid = a$sid, rows = rows)', app, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const isLib = (id) => String(id).indexOf('lib:') === 0; global.S = { pairs: [{ ex: 'lib:LDL', out: 'lib:CHD' }, { ex: 'lib:BMI', out: 'lib:CHD', outReady: true }, { ex: 'expA', out: 'outB' }, { ex: 'lib:X', out: 'lib:Y', rev: true }, { ex: ['lib:A', 'lib:B'], out: 'lib:Y', mv: true }] };",
      "eval(grab('outUnprepared')); const u = outUnprepared();",
      "const i = src.indexOf(\"case 'out_ready':\"); const blk = src.slice(i, src.indexOf(\"case 'bidir_ready':\", i));",
      "console.log([u.length === 1 && u[0].ex === 'lib:LDL', /kept once/.test(blk), /prepFailOut\\(\\)/.test(blk), /send\\('out_prepare'/.test(src), /out_prepare: 'check'/.test(src)].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 88: on the screen, a two-sample study's OpenGWAS pairs are prepared before the checks (narrated in the Check box); a pair that becomes another one's twin is kept once, and one that cannot be prepared leaves the study with the reason",
           identical(o, "true true true true true"))
  }
})


# Round 89 (the parked Round 77b): on the Data screen every dataset says what it is ready for in that role, and each list offers to import
# a file or find one on OpenGWAS, coming back to the study with the new dataset selected
local({
  pn <- tempfile(); dir.create(pn); file.create(file.path(pn, "EUR.bed"))
  rec <- function(type, ex = TRUE, out = FALSE, facts = list(), ...) list(trait = "T", source = c(list(type = type), list(...)), facts = facts, usable_as_exposure = ex, usable_as_outcome = out)
  L <- function(r, role, panel = pn) .lib_ready(r, role, panel)
  a <- L(rec("opengwas"), "exposure"); b <- L(rec("opengwas", params = list(where = "local", pop = "EUR")), "exposure")
  c1 <- L(rec("import", facts = list(independent = "clump", clump_pop = "EUR")), "exposure"); c2 <- L(rec("import", facts = list(independent = "clump", clump_pop = "EAS")), "exposure")
  d <- L(rec("opengwas_vcf", facts = list(ancestry = "EUR", clump_pop = "EUR")), "exposure"); e <- L(rec("import"), "exposure")
  f <- L(rec("opengwas", for_exposure = "LDL"), "outcome"); g <- L(rec("opengwas_vcf"), "outcome"); h <- L(rec("import", facts = list(scope = "genomewide")), "outcome"); i <- L(rec("import", facts = list(scope = "selected")), "outcome")
  expect("Round 89: each dataset's readiness for its role: OpenGWAS instruments (clumped on the server or here), clumped at Check (with a warning when its 1000 Genomes panel is missing), complete GWAS, an outcome looked up for one exposure, selected variants only",
         identical(a$txt, "Instruments, clumped on OpenGWAS") && grepl("clumped on this computer when downloaded (1000 Genomes EUR)", b$txt, fixed = TRUE) &&
         identical(c1$lvl, "ok") && identical(c2$lvl, "warn") && grepl("needs the 1000 Genomes EAS panel", c2$txt) && grepl("^Complete GWAS: clumped here at Check", d$txt) &&
         identical(e$txt, "Independent instruments, as imported") && grepl("^Looked up for LDL; looked up again for other OpenGWAS exposures", f$txt) && identical(f$lvl, "note") &&
         grepl("^Complete GWAS: any exposure", g$txt) && grepl("^Complete GWAS: any exposure", h$txt) && grepl("^Selected variants only", i$txt) &&
         grepl("ready = .lib_ready(r, role)$txt, ready_lvl = .lib_ready(r, role)$lvl", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    fjs <- tempfile(fileext = ".js"); on.exit(unlink(fjs), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "global.esc = (x) => String(x); global.svg = () => ''; global.IC = {}; global.S = { out: [] };",
      "global.IMP_HELP = { n_rule: 'rule' }; eval(grab('rowItem'));",
      "const w = rowItem({ id: 'lib:X', name: 'X', src: 'Imported', n: '1', anc: 'EUR', ready: 'Clumped here at Check: needs the 1000 Genomes EAS panel', ready_lvl: 'warn' }, 'out');",
      "const ok = rowItem({ id: 'lib:Y', name: 'Y', src: 'Imported', n: '1', anc: 'EUR', ready: 'Selected variants only', ready_lvl: 'note' }, 'out');",
      "const pa = grab('pendApply'), pi = src.indexOf(\"case 'import_saved':\"), isv = src.slice(pi, src.indexOf('\\n', pi));",
      "console.log([/needs the 1000 Genomes EAS panel/.test(w) && /var\\(--warn\\)\">Clumped here/.test(w), /var\\(--mute\\)\">Selected variants only/.test(ok),",
      "  /lnk\\('Import a file', 'imp_from_data', key\\) \\+ lnk\\('Find on OpenGWAS', 'find_online', key\\)/.test(src), /S\\.imp\\.fromKey = v; if \\(v === 'out'\\) S\\.imp\\.facts\\.role = 'outcome'; else if \\(v === 'med'\\) S\\.imp\\.facts\\.role = 'either'/.test(src),",
      "  /S\\[c\\] = S\\[c\\]\\.concat\\(\\[p\\.id\\]\\)/.test(pa) && /pendAdd\\(m\\.rec\\.trait/.test(isv), /You came here from the study/.test(grab('vImport'))].join(' '));"), fjs)
    o <- paste(system2("node", fjs, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 89: on the screen, each dataset row shows its readiness (a missing panel in the warning colour); each list links to Import a file and Find on OpenGWAS; going back to the study selects the dataset just imported or downloaded",
           identical(o, "true true true true true true"))
  }
})


# Round 90: the live box of a study that was set aside (Round 83) stopped typing after two characters ("MR" of "MR-PRESSO is still
# running") once the analyst came back: news filed while it was away started typing there, and the typing timer was not restarted
local({
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };",
      "global.document = { getElementById: () => null }; let timer = 0; global.setTimeout = () => { timer++; return 1; }; global.clearTimeout = () => 0; global.send = () => 0; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => 0;",
      "global.S = { lives: {}, _pin: {}, _top: {} };",
      "eval(cst('PARAM_DEFAULTS') + cst('LIVE_GROUP') + cst('LIVE_PREP') + cst('mmss') + arr('STUDY_KEYS') + arr('PAIR_CACHES') + grab('liveOpen') + grab('liveAdd') + grab('liveFollow') + grab('liveTick') + grab('prepReset') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('inStudy') + grab('geneMap') + grab('pairsByFolder') + grab('applyStudy')); global.scrNorm = (x) => x;",
      "applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: {} }); S.run = { state: 'running' }; liveOpen('run'); liveAdd('Method 5 of 7: MR-PRESSO', '', 'run_all');",
      "applyStudy({ name: 'B', dir: '/b', pairs: [], payloads: {} });",
      "S._quiet = false; inStudy('A', () => liveAdd('MR-PRESSO is still running (45 s so far)', '', 'run_all'));",
      "const away = S.parked.A.lives.run, awayDone = away.typed === away.lines[away.lines.length - 1].msg.length;",
      "const t0 = timer; applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: {} }); const L = S.lives.run, cur = L.lines[L.lines.length - 1];",
      "console.log([awayDone, L.typed === cur.msg.length, cur.msg === 'MR-PRESSO is still running (45 s so far)', timer > t0].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 90: news that arrives while a study is set aside is shown complete, and coming back to the study restarts the clocks of its live box (the line stopped at \"MR\")",
           identical(o, "true true true true"))
  }
  bg <- paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 90: a background job sets a UTF-8 locale before it reads the engine (its messages showed \"LDL <e2><86><92> CHD\" when started without one)",
         grepl('!isTRUE(l10n_info()[["UTF-8"]])) for (lc in c("en_US.UTF-8", "C.UTF-8", "UTF-8"))', bg, fixed = TRUE) && regexpr("Sys.setlocale", bg) < regexpr("for (f in files) { source(", bg, fixed = TRUE) &&
         { j <- tempfile(); dir.create(j); writeBin(charToRaw('{"t":"live","msg":"LDL \u2192 CHD"}\n'), file.path(j, "events.jsonl")); writeLines('{"state":"done"}', file.path(j, "status.json")); ln <- bg_poll(j, 0)$lines; identical(Encoding(ln), "UTF-8") && grepl("\u2192", ln, fixed = TRUE) && grepl("\u2192", as.character(shiny:::toJSON(list(j = ln))), fixed = TRUE) })
})


# Round 91: faults the user found on screenshots of a finished run and its instrument review, and the same kinds of faults elsewhere
local({
  # P values: an underflowed P (0) read "0.00e+0" on the screen and would read "P = 0.00e+00" in the draft text and the advice texts
  rules <- utils::read.csv(file.path(args_dir, "feasibility_rules.csv"), stringsAsFactors = FALSE)
  expect("Round 91: an underflowed P value reads \"< 1e-300\" in the draft text and the advice texts (\"P < 1e-300\", never \"P = 0.00e+00\"); P values switch to scientific form below 0.001 as on the screen; no advice calls a built method NOT BUILT",
         identical(.fp(0), "< 1e-300") && identical(.pfix(list(a = "Q (P = < 1e-300)", b = list("P = < 1e-300")))$b[[1]], "P < 1e-300") &&
         identical(.feas_p(0), "< 1e-300") && identical(.feas_p(8.18e-4), "8.18e-04") && identical(.fill("Q P = {p}.", list(p = .feas_p(0))), "Q P < 1e-300.") &&
         !any(grepl("NOT BUILT", unlist(rules))))
  # the narration of a run: the running method's own duration, the replay's own "still running", and how the replay ended
  d <- tempfile(); dir.create(file.path(d, "02_scripts"), recursive = TRUE); dir.create(file.path(d, "04_tables")); dir.create(file.path(d, "03_console"))
  for (f in c("00_run_all.R", "01_ivw_mre.R", "02_presso.R")) file.create(file.path(d, "02_scripts", f))
  said <- character(); old <- options(mrstudio.say = function(msg, why = "") said <<- c(said, msg)); on.exit(options(old), add = TRUE); live_reset()
  live_scripts(d); file.create(file.path(d, "04_tables", "ivw_mre_estimates.csv")); live_scripts(d)
  k <- paste(d, "run_all_console.txt"); st <- .live[[k]]; st$t <- st$t - 400; .live[[k]] <- st; live_scripts(d)
  file.create(file.path(d, "04_tables", "presso_estimates.csv")); live_scripts(d)
  live_scripts(d, "replay_console.txt"); unlink(file.path(d, "04_tables", c("ivw_mre_estimates.csv", "presso_estimates.csv"))); live_scripts(d, "replay_console.txt")
  k2 <- paste(d, "replay_console.txt"); s2 <- .live[[k2]]; s2$t <- s2$t - 60; .live[[k2]] <- s2; live_scripts(d, "replay_console.txt")
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 91: a run's narration gives the running method's own time (\"MR-PRESSO finished in 6 min 40 s\"), marks the replay's \"still running\" as the replay's, and ends with how the replay check ended",
         any(grepl("^MR-PRESSO is still running \\(started at [0-9]{2}:[0-9]{2}:[0-9]{2}\\)$", said)) && any(grepl("^MR-PRESSO finished in 6 min 4[0-9] s \\(2 of 2\\)$", said)) &&
         any(grepl("^Replay check: .* is still running", said)) && grepl("Replay check finished: all %s numbers identical to the first run. Saved.", app, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 91: figure PDFs are written with Cairo where it is available, which embeds their fonts as journals ask, and the screen reports it",
         grepl('if (.fig_cairo()) grDevices::cairo_pdf(f, width = w, height = h, family = "sans")', rc, fixed = TRUE) && grepl("fonts = .fig_cairo()", app, fixed = TRUE) &&
         grepl('opacity:0;pointer-events:none", "MR GUI engine prototype. Engine: "', app, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "const line = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('\\n', i)); };",
      "global.esc = (x) => String(x); global.mmss = (ms) => String(Math.round(ms / 1000)); global.S = { lives: {}, methods: ['ivw_mre', 'presso'], pairs: [{ folder: 'P01' }], payloads: { P01: { variants: Array.from({ length: 300 }, () => ({ keep: true })) } } };",
      "eval([line('fp'), line('pEq'), line('fcol'), cst('DETECTORS')].join('\\n').replace(/^const /gm, 'var ').replace(/;\\s*const /g, '; var '));",
      "var METHODS = [{ id: 'ivw_mre', built: true }, { id: 'presso', built: true }, { id: 'radial', built: true }, { id: 'radegger', built: true }, { id: 'lasso', built: true }]; var minInst = () => null; var pairFact = () => null; global.localStorage = { getItem: () => null, setItem: () => 0 };",
      "eval(grab('pairKK') + grab('pairMethods') + grab('methodBase') + cst('CAL_KEY') + grab('calLoad') + grab('calRate') + grab('methodSecs') + grab('replayOver') + grab('estPairSecs') + grab('hms') + grab('etaParts') + grab('detMissing') + grab('vLive'));",   # Round 113: the estimate uses each method's learned speed
      "S.lives.run = { open: false, t0: 0, typed: 0, lines: [{ msg: 'Method 5 of 7: MR-PRESSO', t: 0 }, { msg: 'MR-PRESSO is still running (45 s so far)', t: 1 }, { msg: 'Replay check finished: all 940 numbers identical to the first run. Saved.', t: 2 }] };",
      "const box = vLive('Running the analysis.', '', false, 'run'); S.run = { state: 'done', times: [870], tStart: 1000, tEnd: 871000 };",
      "const dm = detMissing(1), est = estPairSecs(['ivw_mre', 'presso'], S.pairs[0]);",
      "console.log([fp(0) === '< 1e-300', pEq(0) === '< 1e-300', pEq(0.012) === '= 0.012', src.indexOf(\"= ' + fp(\") < 0, fcol(1.09e-4) === '0.000109', fcol(-0.032) === '-0.032',",
      "  !/still running/.test(box) && /Finished\\./.test(box) && /all 940 numbers identical/.test(box), etaParts()[1] === 'The run took 14:30.',",
      "  /Only one detector was run/.test(dm) && /data-a=\"add_detectors\"/.test(dm) && /about 15 min/.test(dm), est > 800 && est < 1000,",
      "  /\\['ivw_mre', 'egger', 'wm', 'mode', 'smode'\\]/.test(src), /function outUnitsTxt\\(name, id\\)/.test(src), !/not built/i.test(src.replace(/=== 'NOT BUILT'/g, ''))].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 91: on the screen, an underflowed P reads \"< 1e-300\", table columns stay in decimals, a finished box drops its \"still running\" notes and says Finished, the time tile says how long the run took, the review offers the missing outlier detectors with a fair time, MR-PRESSO time follows its measurement, the recommended set holds all four detectors, the effect sentence names its units, and no screen says \"not built\"",
           identical(o, paste(rep("true", 13), collapse = " ")))
    if (!identical(o, paste(rep("true", 13), collapse = " "))) cat("   node said:", o, "\n")
  }
})


# Round 78: a trailing comment must never swallow code (Round 75d turned the rest of the Check screen's result handler into a comment, so the
# Check screen never finished in build-34). Every line of the screen code with code before "//" is scanned for statements after it.
local({
  L <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8")
  bad <- which(vapply(L, function(l) {
    m <- gregexpr("(?<![:'\"\\\\])//", l, perl = TRUE)[[1]]; if (m[1] < 0) return(FALSE)
    for (k in m) { before <- substr(l, 1, k - 1); q <- function(ch) lengths(regmatches(before, gregexpr(ch, before, fixed = TRUE)))
      if (q("'") %% 2 || q('"') %% 2 || q("`") %% 2) next
      after <- substr(l, k + 2, nchar(l)); return(grepl("\\S", before) && grepl("(break;|render\\(\\);|\\bS\\.[A-Za-z]+ = )", after)) }
    FALSE }, TRUE))
  expect("Round 78: no trailing comment in the screen code swallows statements (the bug that kept the Check screen from finishing)", !length(bad) || { cat("  lines:", bad, "\n"); FALSE })
})

# Round 80: the same check for the engine's R code (a trailing comment turned the UK Biobank overlap flag into a comment during Round 80)
local({
  fs <- c(list.files(args_dir, pattern = "\\.R$", full.names = TRUE), file.path(find_contracts_dir(args_dir), "r", c("script.R", "study.R")))
  fs <- fs[!grepl("test_studio\\.R$", fs)]
  hits <- unlist(lapply(fs, function(f) { L <- readLines(f, warn = FALSE, encoding = "UTF-8")
    k <- vapply(L, function(l) { p <- regexpr("#", l, fixed = TRUE); if (p < 2) return(FALSE); b <- substr(l, 1, p - 1)
      if (!grepl("\\S", b) || lengths(regmatches(b, gregexpr('"', b, fixed = TRUE))) %% 2 || lengths(regmatches(b, gregexpr("'", b, fixed = TRUE))) %% 2) return(FALSE)
      grepl("\\b[a-z_.]+ = (isTRUE|list|c\\(|as\\.|[a-z_.]+\\$|[a-z_.]+\\()|<-\\s*[a-zA-Z(]|\\)\\s*\\}\\s*,?\\s*$|^\\s*\\},", substr(l, p + 1, nchar(l)), perl = TRUE) }, TRUE)
    if (any(k)) paste0(basename(f), ":", which(k)) }))
  expect("Round 80: no trailing comment in the engine's R code swallows code", !length(hits) || { cat("  ", hits, "\n"); FALSE })
})

# Round 76: the run-time estimate counts on each pair only the methods it runs, at its own variants (test 3: 52 min shown, 26.5 min real)
if (nzchar(Sys.which("node"))) local({
  js <- tempfile(fileext = ".js"); on.exit(unlink(js))
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath("prototype/engine/ui/studio.js"))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const uni = 'ivw_mre egger wm divw bwmr grip ivw_steiger mrmix wmode_nome smode_nome pwm egger_boot rucker sign pivw maxlik raps mbe robust_ivw cml conmix lasso egger_simex smode mode smed radegger radial presso'.split(' '), mv = 'mvivw mvegger mvmedian mvlasso mvqhet mvcml'.split(' ');",
    "global.METHODS = uni.map((id) => ({ id })).concat(mv.map((id) => ({ id, mv: true }))); global.localStorage = { getItem: () => null, setItem: () => 0 };",
    "global.S = { facts: [['a','y',78],['a','m1',75],['a','m2',75],['a|m1','y',142],['a|m2','y',117],['a|m1|m2','y',154]].map((f) => ({ ex_id: f[0], out_id: f[1], instruments: f[2], exposures: f[0].split('|') })) };",
    "S.pairs = S.facts.map((f) => ({ ex: f.ex_id.indexOf('|') >= 0 ? f.ex_id.split('|') : f.ex_id, out: f.out_id, mv: f.ex_id.indexOf('|') >= 0 }));",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "eval(grab('minInst') + grab('pairFact') + grab('pairKK') + grab('pairMethods') + grab('methodBase') + cst('CAL_KEY') + grab('calLoad') + grab('calRate') + grab('methodSecs') + grab('replayOver') + grab('estPairSecs'));",
    "console.log(S.pairs.map((p) => estPairSecs(uni.concat(mv), p)).join(' '));"), js)
  e <- as.numeric(strsplit(system2("node", js, stdout = TRUE), " ")[[1]]); real <- c(348, 358, 333, 322, 270, 491)   # Round 116 (I-4): multivariable pairs from the method times measured in build-67 (MVMR-cML 200 s at 143 instruments and 3 exposures), run and replay
  expect("Round 76: test 3 pairs estimated within 20% each and the study within 10% of the real 26.5 min (52 min before)",
         length(e) == 6L && all(abs(e / real - 1) < 0.2) && abs(sum(e) / sum(real) - 1) < 0.1)
})


# Round 92: the review build carries one version (0.9.0) in the installer, the screen and every package, so feedback names one build
local({
  shell <- file.path(args_dir, "..", "shell")
  if (file.exists(file.path(shell, "tauri.conf.json"))) {
    tv <- sub('.*"version": *"([^"]+)".*', "\\1", grep('"version"', readLines(file.path(shell, "tauri.conf.json"), warn = FALSE), value = TRUE)[1])
    cv <- sub('^version *= *"([^"]+)".*', "\\1", grep("^version", readLines(file.path(shell, "Cargo.toml"), warn = FALSE), value = TRUE)[1])
    expect("Round 92: the engine version agrees with the installer (tauri.conf.json) and the shell (Cargo.toml)", identical(tv, MRS_VERSION) && identical(cv, MRS_VERSION))
  }
  d <- run_diagnostics(tempfile("r92-"))
  expect("Round 92: Run diagnostics lists the MR Studio version first", identical(d[[1]]$name, "MR Studio") && identical(d[[1]]$detail, paste("version", mrs_version_text())) && startsWith(d[[1]]$detail, paste("version", MRS_VERSION)))   # Round 101: a build adds its number and commit
  htm <- paste(readLines(file.path(pkd, "report.html"), warn = FALSE), collapse = "\n")
  ses <- { z <- file.path(pkd, "reproducibility_capsule.zip"); n <- grep("SESSION.txt$", utils::unzip(z, list = TRUE)$Name, value = TRUE)[1]
           td <- tempfile("r92z-"); utils::unzip(z, n, exdir = td); readLines(file.path(td, n), warn = FALSE) }
  r9a <- paste(unlist(rows19[rows19$item == "9a", ]), collapse = " ")
  expect("Round 92: the report (methods and its note), the capsule's SESSION.txt and STROBE item 9a name the MR Studio version",
         grepl(paste0("run in MR Studio ", MRS_VERSION, ","), htm, fixed = TRUE) && grepl(paste0("Generated by MR Studio ", .mrs_ver_build(), " on"), htm, fixed = TRUE) &&
         any(ses == paste("MR Studio version:", .mrs_ver_build())) && grepl(paste0("MR Studio ", MRS_VERSION, "; R "), r9a, fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 92: the screen keeps the version from the engine's init message and shows it in Settings",
         grepl("S.version = m.version || ''", js, fixed = TRUE) && grepl("' MR Studio ' + esc(S.version)", js, fixed = TRUE))
})


# Round 93: faults found in test H (simulated traits, offline, no token) on build-43
local({
  htm <- paste(readLines(file.path(pkd, "report.html"), warn = FALSE), collapse = "\n")
  ids <- regmatches(htm, gregexpr(' id="[^"]+"', htm))[[1]]
  expect("Round 93: every figure inlined in report.html keeps its own ids and references, so one figure's glyphs and clips never draw another's text",
         length(ids) > 50L && !anyDuplicated(ids) && grepl('href="#f2-', htm, fixed = TRUE) && !grepl('href="#glyph', htm, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 93: the scatter and funnel plots leave room for the y-axis title beside numbers such as -0.02 and for the x-axis title below (Round 114: the x title close to its numbers, the y title on its own line)",
         lengths(regmatches(rc, gregexpr("mar = c(3.7, 4.9, 0.8, 0.8), mgp = c(2.3, 0.6, 0)", rc, fixed = TRUE))) == 2L && lengths(regmatches(rc, gregexpr("graphics::title(ylab = ", rc, fixed = TRUE))) == 3L)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 93: a pair of simulated traits gets the one box that says why the complete-GWAS analyses cannot run, not five sections marked Ready",
         grepl("if (st.ok) return", js, fixed = TRUE) && !grepl("st.why === 'simulated') return", js, fixed = TRUE) && grepl("The simulated traits are instrument tables of 40 variants", js, fixed = TRUE))
  expect("Round 93: Settings no longer shows the inactive automatic-updates switch, and the pre-registration switch no longer promises a plan writer",
         !grepl("'Automatic updates'", js, fixed = TRUE) && !grepl("plan writer is planned", js, fixed = TRUE) && grepl("you write and register the plan itself", js, fixed = TRUE))
  expect("Round 93: a finished live box drops its 'You can leave this screen; the work continues' footer",
         grepl("(closed ? '' : foot == null ?", js, fixed = TRUE))
})


# Round 94: faults found in tests A (LDL and BMI on CHD, OpenGWAS) and G (pause, stop) on build-43
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 94: while paused the screen tells a pair still being calculated (FINISHING, 'Pausing after this pair') from one not yet started (QUEUED), and the bar does not count time for a pair that has not started",
         grepl("r.busy = true;", js, fixed = TRUE) && grepl("r.busy = false; r.i =", js, fixed = TRUE) && grepl("|| r.busy === false) return 0;", js, fixed = TRUE) &&
         grepl("(paused ? 'FINISHING' : 'RUNNING')", js, fixed = TRUE) && grepl("'Pausing after this pair'", js, fixed = TRUE) && !grepl("Paused after pair ' + r.done", js, fixed = TRUE))
  expect("Round 94: a stopped run says 'Analysis stopped' with how many pairs are saved, and marks the pairs it did not run NOT RUN, not QUEUED",
         grepl("stopped ? 'Analysis stopped'", js, fixed = TRUE) && grepl("(stopped ? 'NOT RUN' : 'QUEUED')", js, fixed = TRUE) &&
         grepl("are not kept in the study: to run them later, pick their traits again on the Data step", js, fixed = TRUE) && !grepl("you can run them later from the Data step", js, fixed = TRUE))
  expect("Round 94: the Methods panel shows the sample overlap the analyst stated at Check, not 'Not tested'",
         grepl("ovSummary(fc)", js, fixed = TRUE) && grepl("' (stated)'", js, fixed = TRUE) && !grepl("? 'Not tested' : 'None (simulated)'", js, fixed = TRUE))
  sn <- regmatches(js, regexpr("function steigerNotRun\\(\\) \\{[\\s\\S]*?\\n\\}", js, perl = TRUE))
  expect("Round 94: a direction test skipped for a missing prevalence says so, instead of asking to turn on a switch that is on",
         length(sn) == 1L && regexpr("sp && !sp.ok", sn, fixed = TRUE) < regexpr("if (!S.steiger)", sn, fixed = TRUE))
  expect("Round 94: the package panel no longer says the fonts are not embedded when its own check says they are",
         grepl("(S.pkg.fonts ? 'Fonts are embedded in the PDF figures.'", js, fixed = TRUE))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 94: the complete-GWAS box receives the downloads each pair needs, so its 'Download the complete GWAS' button appears",
         grepl("need = r$need %||% list(), linked = r$linked %||% list())", ap, fixed = TRUE))
  sc <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
  rec <- list(source = list(type = "opengwas", population = "Mixed"), facts = list(ancestry = "EUR"))
  expect("Round 94: the Data screen badge shows the ancestry OpenGWAS lists (Mixed), not the panel the instruments were clumped with (EUR)",
         grepl("anc = .gwas_pop(r) %||% r$facts$ancestry", sc, fixed = TRUE) && identical(.gwas_pop(rec), "Mixed"))
  expect("Round 94: an automatic outcome name longer than 60 characters is cut after a whole word",
         identical(.word_cut("Coronary heart disease for Body mass index (ieu-a-2) live clump", 60L), "Coronary heart disease for Body mass index (ieu-a-2) live") &&
         identical(.word_cut("CHD for LDL", 60L), "CHD for LDL"))
})

local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 94: pairs reused unchanged do not count as measured times, so they no longer shrink the time left to seconds ('5 sec', then 'soon')",
         grepl("if (!m.reused) { r.times.push(", js, fixed = TRUE))
  expect("Round 94: the Home card of a study running in the background says so, not 'No results yet'",
         grepl("last.status === 'RUNNING' ? 'An analysis is running in the background. Open the study to follow it.'", js, fixed = TRUE))
})

local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 95: the Data panel of a bidirectional study says each pair is analysed in both directions and that the reverse is prepared at Check, and '1 pair' is singular",
         grepl("outcome pair' + (pairs === 1 ? '' : 's')", js, fixed = TRUE) && grepl("analysed in both directions (' + 2 * pairs + ' analyses; the reverse is prepared at Check)", js, fixed = TRUE))
  expect("Round 95: Check names a binary exposure (the reverse of a bidirectional study) and says its estimate is per unit of log odds, the effect of the liability, as a REVIEW item; instrument counts read 'each pair has at least N instruments'",
         grepl("x.scale_x === 'log_or'", js, fixed = TRUE) && grepl("per unit increase in the log odds of the exposure (multiply by 0.693 for a doubling of its odds)", js, fixed = TRUE) && grepl("(each pair has at least ' + minI + (minI === 1 ? ' instrument)' : ' instruments)')", js, fixed = TRUE))
})

# Round 95: test B (bidirectional LDL and CHD on OpenGWAS): MR-cML found no reverse pair and gave nothing, silently
local({
  root <- tempfile("r95-"); dir.create(root)
  mkr <- function(nm, id) { d <- file.path(library_dir(root), nm); dir.create(d, recursive = TRUE); jsonlite::write_json(list(trait = nm, source = list(type = "opengwas", id = id), facts = list(kind = "continuous")), file.path(d, "recipe.json"), auto_unbox = TRUE) }
  mkr("LDL live clump", "ieu-a-300"); mkr("CHD for LDL", "ieu-a-7"); mkr("CHD own instruments", "ieu-a-7"); mkr("LDL for CHD", "ieu-a-300")
  expect("Round 95: a forward pair and its reverse are recognised through their OpenGWAS dataset IDs although the reverse uses other downloads",
         identical(.bidir_trait("lib:CHD for LDL", root), .bidir_trait("lib:CHD own instruments", root)) && identical(.bidir_trait("lib:LDL live clump", root), "ogw:ieu-a-300") &&
         identical(.bidir_trait("expA", root), "expA"))
  h <- list(dir = tempfile("r95s-")); dir.create(h$dir)
  r <- bidir_cml_run(h, list(list(ex = "lib:LDL live clump", out = "lib:CHD for LDL", folder = "P01", exName = "LDL", outName = "CHD", rev = FALSE)), root = root)
  expect("Round 95: a forward pair without a reverse pair is reported as an error, not dropped in silence",
         inherits(r[["P01"]], "bidir_cml_error") && grepl("No reverse pair was found for LDL on CHD", r[["P01"]]$error, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 95: the report states the bidirectional design, reuses the saved MR-cML result, says the reverse direction was estimated when Steiger did not run, and gives the binary-exposure caveat with its reference",
         grepl("The study was bidirectional: each pair was also analysed in the reverse direction", rc, fixed = TRUE) && grepl("bidir_cml_run(h, pairs, reuse = TRUE)", rc, fixed = TRUE) &&
         grepl("The direction of the effect was examined instead by estimating each pair in both directions", rc, fixed = TRUE) && grepl("[Burgess 2018a]", rc, fixed = TRUE) &&
         identical(REFS$burgess2018$pmid, "30039250") && grepl("if (length(.ctx_bin_x(ctxs))) \"burgess2018\"", rc, fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 95: the screen pairs the two directions by OpenGWAS dataset ID too (both-directions panel and MR-cML), and shows an MR-cML error instead of nothing",
         grepl("tkey(q.ex) === tkey(pair.out) && tkey(q.out) === tkey(pair.ex)", js, fixed = TRUE) && grepl("S.bcmlErr = m.errors || {}", js, fixed = TRUE) &&
         grepl("Bidirectional MR-cML: ' + esc(er.error)", js, fixed = TRUE) && grepl("'bcml', 'bcmlErr'", js, fixed = TRUE))
})

# Round 96: test C (multivariable LDL, HDL, TG on CHD from OpenGWAS): the package failed and left empty folders
local({
  d <- tempfile("r96-"); dir.create(file.path(d, "P01", "05_figures"), recursive = TRUE); dir.create(file.path(d, "P01", "04_tables")); writeLines("x", file.path(d, "P01", "04_tables", "t.csv"))
  .rm_empty_dirs(d)
  expect("Round 96: folders an analysis did not use are left out of the package, folders with files stay",
         !dir.exists(file.path(d, "P01", "05_figures")) && file.exists(file.path(d, "P01", "04_tables", "t.csv")))
  sb <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"); mv <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 96: the STROBE checklist describes a multivariable OpenGWAS dataset and a dataset without a file, and a missing sample size, instead of stopping the package ('argument is of length zero')",
         grepl("if (!is.null(s$mv)) sprintf(\"OpenGWAS %s, each looked up at the joint instruments\"", sb, fixed = TRUE) && grepl("length(s$file) && !is.na(s$file)", sb, fixed = TRUE) &&
         grepl(".strobe_fmt_n <- function(n) if (length(n) == 1L && is.finite(n))", sb, fixed = TRUE))   # Round 118: the guard moved into .strobe_fmt_n
  expect("Round 96: a multivariable report states the sample overlap answered at Check and the OpenGWAS dataset IDs under Data availability",
         grepl("overlap = tryCatch(overlap_get(h)[[ovk]]", mv, fixed = TRUE) && grepl("overlap_limitations(o)", mv, fixed = TRUE) && grepl("txt$availability <- unique(c(.avail_sentence(src), txt$availability))", mv, fixed = TRUE))
  expect("Round 96: a new study and a new pair get no folders that stay empty (05_report_and_supplement, 06_reproducibility, 05_figures, 06_method_reports, 08_outlier_analysis), and the MVMR forest legend is numbered and points to the multivariable scatter plot (Round 116)",
         !any(c("05_report_and_supplement", "06_reproducibility") %in% STUDY_FOLDERS) && !any(c("05_figures", "06_method_reports", "08_outlier_analysis") %in% PAIR_SUBFOLDERS) &&
         grepl("\"Figure %d. Direct effects of %s on %s from multivariable MR", mv, fixed = TRUE) && grepl("The usual exposure-outcome scatter plot does not apply", mv, fixed = TRUE))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 96: a pair that ran radial MR without an outlier analysis gets a numbered radial plot, supplementary figures are numbered in order, and the scripts folder carries every pair folder (outlier reruns too), as the capsule does",
         grepl("paste0(tag, \"_radial\")", rc, fixed = TRUE) && grepl("draw_outlier_radial(cx$pay, NULL, est$unit[1])", rc, fixed = TRUE) && grepl("so <- sn   # Round 44", rc, fixed = TRUE) &&
         !grepl("2L * sn", rc, fixed = TRUE) && grepl("list.dirs(file.path(h$dir, \"03_pairs\"), recursive = FALSE)", rc, fixed = TRUE))
})

# Round 97: test D (mediation BMI, TG and HDL on CHD from OpenGWAS)
local({
  mc <- paste(readLines(file.path(args_dir, "mediation_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  fc <- paste(readLines(file.path(args_dir, "feasibility_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 97: the total effect of a mediation study uses the outcome looked up for the exposure (an outcome download made for another exposure failed the step)",
         grepl("yt <- if (exists(\"pair_outcome_for\")) pair_outcome_for(x, y, jwt, offline, root, get_outcome)", mc, fixed = TRUE) && grepl("y_tot = yt$out", mc, fixed = TRUE) &&
         grepl("total = pair_input(x, med$y_tot %||% y, pthr)", mc, fixed = TRUE) && grepl("p.med.role === 'total' && r.y_tot && r.y_tot !== p.out", js, fixed = TRUE))
  expect("Round 97: Results open on the first pair with results when an earlier one failed, and the mediation section names a step without a result",
         grepl("const k = S.pairs.findIndex((q) => q.folder && S.payloads[q.folder])", js, fixed = TRUE) && grepl("Mediation cannot be computed: ", js, fixed = TRUE))
  expect("Round 97: going Home during Check and back keeps the choices and the Check in progress (preparation counts as busy; the same loaded study is not reloaded)",
         grepl("S.medBusy || S.revBusy || S.mvBusy || S.factsBusy || ld(S.ldsc)", js, fixed = TRUE) && grepl("S._kept = true; return false;", js, fixed = TRUE) &&
         grepl("if (S._kept) { S._kept = false; go(S._stepScreen || 'data'); break; }", js, fixed = TRUE))
  expect("Round 97: the mediation standard set adds weighted mode, MVMR-Egger and MVMR median; mediation steps get no multiple-testing note; a failed pair's reason is shown whole",
         grepl("const PRESET_UNI = ['ivw_mre', 'egger', 'wm', 'mode', 'smode'], PRESET_MV = ['mvivw', 'mvegger', 'mvmedian'];", js, fixed = TRUE) && grepl("kind === 'mediation' ? PRESET_UNI.concat(PRESET_MV)", js, fixed = TRUE) && grepl("n_pairs = if (identical(kind, \"mediation\")) 1L else length(facts)", fc, fixed = TRUE) &&
         grepl("send('feas', { params: S.params, kind: S.kind })", js, fixed = TRUE) && !grepl(".slice(0, 220));", js, fixed = TRUE))
})

# Round 98: test D redo (the built package of a mediation study)
local({
  pk <- build_package(h57, c("scripts", "report", "figs", "tables", "text", "strobe", "refs", "capsule"), 140)
  hs <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE), collapse = "\n")
  nums <- as.integer(regmatches(hs, gregexpr("(?<=Figure )[0-9]+(?=\\.)", hs, perl = TRUE))[[1]])
  wb <- { zc <- unz(file.path(pk$dir, "supplement_tables.xlsx"), "xl/workbook.xml", "rb"); on.exit(close(zc), add = TRUE); rawToChar(readBin(zc, "raw", 1e6)) }   # R 4.4 readLines on unz drops a last line without a newline
  cap <- utils::unzip(file.path(pk$dir, "reproducibility_capsule.zip"), list = TRUE)$Name
  expect("Round 98: a mediation package numbers its figures 1 to n without restarting, adds the mediation figure, sheet and scripts, and has no multiple-testing line",
         length(nums) > 3 && identical(nums, seq_along(nums)) && file.exists(file.path(pk$dir, "figures", "mediation_forest.pdf")) && grepl("Mediation of the effect of", hs) &&
         grepl("sheet name=\"Mediation\"", wb, fixed = TRUE) && "04_across_pairs/mediation/mediation.R" %in% cap &&
         dir.exists(file.path(pk$dir, "scripts_and_tables", "04_across_pairs")) && !grepl("No correction for multiple testing", hs, fixed = TRUE))
})
local({
  res <- data.frame(mediator = c("(none)", "M", "M", "M", "M"), method = c("univariable", "MVMR", "product", "difference", "two-step"), quantity = c("total", "direct", "indirect", "indirect", "exposure on mediator"),
                    estimate = c(0.4, 0.3, 0.05, 0.1, -0.2), ci_lower = c(0.3, 0.2, 0.02, -0.1, -0.3), ci_upper = c(0.5, 0.4, 0.08, 0.3, -0.1), scale = c("log_or", "log_or", "log_or", "log_or", "beta"), stringsAsFactors = FALSE)
  d <- mediation_forest_df(res)
  expect("Round 98: the mediation figure shows the total, direct and both indirect effects on the outcome scale, not the effect on the mediator",
         identical(d$label, c("Total effect", "M: direct", "M: indirect (product)", "M: indirect (difference)")) && identical(d$unit[1], "odds ratio (log scale)") && isTRUE(d$ratio[1]) && isTRUE(all.equal(d$estimate[1], exp(0.4))))   # Round 118 (I-108): OR on a log scale
  g <- function(id, ex, jwt, px, rsq, maf, name, offline, root) list(trait = name)
  r1 <- ogw_ensure_outcome(list(id = "ieu-a-7", trait = "Coronary heart disease"), "CHD", "Body mass index (ieu-a-2) live clump", list(), NULL, FALSE, root, g)
  r2 <- ogw_ensure_outcome(list(id = "ieu-a-7", trait = "Coronary heart disease"), "CHD", "BMI", list(), NULL, FALSE, root, g)
  expect("Round 98: an outcome looked up for a long exposure name is named with the dataset tags, not cut mid-word",
         identical(r1$name, "Coronary heart disease (ieu-a-7) for ieu-a-2 live clump") && identical(r2$name, "Coronary heart disease for BMI"))
  hf <- studio_new("Round 98 folders"); dir.create(file.path(hf$dir, "archive")); DBI::dbDisconnect(hf$con); hf2 <- studio_open("Round 98 folders")
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 98: a new study has no empty optional folders, opening a study removes one left empty, and a mediation step cites the dataset it used as outcome",
         !dir.exists(file.path(hf$dir, "02_datasets")) && !dir.exists(file.path(hf$dir, "archive")) && dir.exists(file.path(hf$dir, "03_pairs")) &&
         grepl("srcname(if (identical(p$med$role, \"xm\") && !is.null(p$med$m_out)) p$med$m_out else p$out", rc, fixed = TRUE))
  expect("Round 98: the activity box lists the newest entry first and mediation Results tabs say Pair, not Outcome",
         grepl("r.log.slice().reverse()", js, fixed = TRUE) && grepl("S.pairs.some((q) => !q.mv) ? 'Pair ' : 'Outcome '", js, fixed = TRUE))
  try(DBI::dbDisconnect(hf2$con), silent = TRUE)
})

# Round 99: test E (BMI on type 2 diabetes with an imported genome-wide outcome file)
local({
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
  lc <- paste(readLines(file.path(args_dir, "live_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  a1 <- .avail_sentence(c("OpenGWAS:ieu-a-2", "Xue_T2D.gz")); a2 <- .avail_sentence(c("OpenGWAS:ieu-a-2", "OpenGWAS:ieu-a-7"))
  expect("Round 99: Data availability names OpenGWAS IDs and imported files separately (an OpenGWAS ID was listed as a file)",
         grepl("dataset IDs: ieu-a-2; and read from the files Xue_T2D.gz [Add the public source", a1, fixed = TRUE) && identical(a2, "Summary statistics were obtained from the public OpenGWAS database (api.opengwas.io), dataset IDs: ieu-a-2; ieu-a-7."))
  sg <- import_suggest(c("SNP", "A1", "A2", "frq_A1", "b", "se", "P"), list(list(SNP = "rs1", A1 = "T", A2 = "C", frq_A1 = "0.06", b = "0.001", se = "0.01", P = "0.9")))
  expect("Round 99: a frq_A1 column is recognised as the effect allele frequency with high confidence",
         identical(sg$eaf$column, "frq_A1") && identical(sg$eaf$confidence, "high"))
  expect("Round 99: an imported outcome states its build, cases and controls and that missing instruments had no proxies; the clumping limitation only with an imported exposure; no multiple-testing line for one pair",
         grepl("genome build GRCh%s", rc, fixed = TRUE) && grepl("were not replaced by proxy variants", rc, fixed = TRUE) && grepl("if (xfile) \"For imported exposure files", rc, fixed = TRUE) &&
         grepl("if (length(ctxs) > 1L) \"No correction for multiple testing", rc, fixed = TRUE))
  expect("Round 99: the import check says it looked at the first rows only, and the recipe records the rows of the whole file",
         grepl("This check looked at the first %s rows only; saving reads the whole file.", ic, fixed = TRUE) && grepl("rows_in_file = n_all", ic, fixed = TRUE))
  expect("Round 99: a long method says when it started instead of a count that stays at 45 s; one pair is not called all 1 pair; the complete-GWAS note says which trait is an OpenGWAS download",
         grepl("is still running (started at %s)", lc, fixed = TRUE) && !grepl("so far)\", if (replay)", lc, fixed = TRUE) && grepl("'All variants have F above 10 (the pair has '", js, fixed = TRUE) &&
         grepl("One trait of this pair is an OpenGWAS download", js, fixed = TRUE))
  expect("Round 99: a file imported through the Data library after leaving a study is selected in the study by its role when the analyst goes back",
         grepl("pendAdd(m.rec.trait, m.rec.role || (m.rec.facts || {}).role, (S.imp && S.imp.fromKey) || S.backKey)", js, fixed = TRUE) && grepl("function pendCtx() { return S.study && S.study.name && (S.back === 'data' || S._stepScreen === 'data')", js, fixed = TRUE))
})

# Round 100: test F (LDL on CHD with complete OpenGWAS GWAS): MR-APSS in the shipped runtime, memory, and the report of genome-wide methods
local({
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  ac <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  rs <- paste(readLines(file.path(args_dir, "resource_core.R"), warn = FALSE), collapse = "\n")
  ap <- paste(readLines(file.path(args_dir, "mrapss_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ry <- file.path(args_dir, "..", "ci", "runtime.yml"); wf <- file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml")
  expect("Round 100: the runtime installs mvtnorm, which MRAPSS calls without declaring it; the build checks it and the app says so before starting",
         (!file.exists(ry) || any(trimws(readLines(ry, warn = FALSE)) == "- r-mvtnorm")) && (!file.exists(wf) || grepl("\"MRAPSS\", \"mvtnorm\")", paste(readLines(wf, warn = FALSE), collapse = "\n"), fixed = TRUE)) &&
         grepl("MR-APSS needs the package mvtnorm", ac, fixed = TRUE))
  expect("Round 100: MR-APSS memory is the measured peak (about 3.5 GB for 8.5 M variants) with the 85% share, so it starts with 9.9 GB free on a 16 GB computer",
         MRAPSS_MEMORY_GB(8.5e6) > 3 && MRAPSS_MEMORY_GB(8.5e6) < 4 && identical(MRAPSS_SAFE_SHARE, 0.85) &&
         isTRUE(mem_check(MRAPSS_MEMORY_GB(8.5e6), "MR-APSS", list(available_gb = 9.9, total_gb = 16), share = MRAPSS_SAFE_SHARE)$ok) &&
         grepl('mem_check(MRAPSS_MEMORY_GB(rows), "MR-APSS", share = MRAPSS_SAFE_SHARE)', ap, fixed = TRUE))
  expect("Round 100: on Windows free memory is the Available memory (with the standby cache), not FreePhysicalMemory alone",
         grepl("Win32_PerfFormattedData_PerfOS_Memory", rs, fixed = TRUE) && grepl("v[3] / 1073741824", rs, fixed = TRUE))
  expect("Round 100: a complete GWAS downloaded from OpenGWAS gives its population (the ancestry pill and the Methods were empty)",
         identical(.gwas_pop(list(source = list(type = "opengwas_vcf", population = "Mixed"))), "Mixed") && is.null(.gwas_pop(list(source = list(type = "file")))))
  res <- data.frame(quantity = c("observed_effect", "corrected_effect", "difference"), estimate = c(0.143, 0.149, 0.006), se = c(0.018, 0.018, 0.003), p = c(1e-16, 1e-16, 0.023),
                    ci_lower = c(0.109, 0.113, NA), ci_upper = c(0.178, 0.186, NA), instruments = 87L, int_crosstrait = 0.02); attr(res, "labels") <- c(x = "LDL", y = "CHD")
  t <- mrlap_text(res)
  expect("Round 100: MRlap is reported on the standardised scale with the size of the change, and its Methods give the scale, its own instruments and the simulation seed",
         grepl("on the standardised scale", t, fixed = TRUE) && grepl("a change of +4%", t, fixed = TRUE) && !grepl("preferred", t, fixed = TRUE) &&
         grepl("cannot be compared in size", MRLAP_METHODS_TEXT, fixed = TRUE) && grepl("1000 simulated draws", MRLAP_METHODS_TEXT, fixed = TRUE) && grepl("its own instruments", MRLAP_METHODS_TEXT, fixed = TRUE))
  lr <- function(icp) { d <- data.frame(quantity = c("h2", "h2", "rg", "intercept", "intercept", "cross_trait_intercept"), trait = c("LDL", "CHD", NA, "LDL", "CHD", NA),
                                         estimate = c(0.108, 0.066, 0.222, 1.004, icp, 0.021), se = c(0.014, 0.005, 0.054, 0.02, 0.008, 0.006), ci_lower = c(NA, NA, 0.116, NA, NA, NA), ci_upper = c(NA, NA, 0.327, NA, NA, NA),
                                         p = c(NA, NA, 3.8e-5, NA, NA, 4e-4), snps = 1173569); attr(d, "labels") <- c(x = "LDL", y = "CHD"); ldsc_text(d) }
  expect("Round 100: an LDSC intercept clearly below 1 is explained by genomic control; one near 1 is not",
         grepl("intercept below 1 for CHD usually means that genomic control was applied", lr(0.886), fixed = TRUE) && !grepl("genomic control", lr(0.99), fixed = TRUE))
  expect("Round 100: CAUSE states that its estimates depend on the seed, and a tie of P = 0 is worded plainly",
         grepl("depend on a seed recorded in the script", CAUSE_METHODS_TEXT, fixed = TRUE) && !grepl("too small for the computer", paste(deparse(cause_ties_text), collapse = " "), fixed = TRUE))
  e <- list(x = list(run = FALSE, trait = "LDL", why = "The ancestry of \"LDL\" () is not one of the five 1000 Genomes ancestries."))
  expect("Round 100: the allele-frequency sentence of an older ledger gives the OpenGWAS ancestry instead of empty brackets; OpenGWAS files are harmonised to the forward strand",
         grepl("its ancestry (Mixed) is not one", eaf_check_text(e, list(x = "Mixed")), fixed = TRUE) &&
         grepl("both datasets are OpenGWAS files", .strand_forward_text("(action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous)", list(), TRUE), fixed = TRUE) &&
         grepl("the analyst declared", .strand_forward_text("(action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous)", list(), FALSE), fixed = TRUE))
  expect("Round 100: Limitations no longer say clumping was not done when MR Studio clumped the file, name the methods that allow for overlap, and Data availability names OpenGWAS complete GWAS by ID",
         grepl("is.null(cx$src_x$og) && is.null(cx$ledger$clump)", rc, fixed = TRUE) && grepl("reported in the Results, allow%s for sample overlap", rc, fixed = TRUE) &&
         grepl("paste0(\"OpenGWAS:\", s$vcf$id, gwas_cite(s$vcf, \" \"), \" (complete summary statistics)\")", rc, fixed = TRUE) && grepl("of which 1 was absent", rc, fixed = TRUE))
  expect("Round 100: the supplement has a sheet for each genome-wide method that ran",
         grepl("Round 100: genome-wide methods in the supplement", rc, fixed = TRUE) && grepl("\"04_across_pairs\", m, \"*_results.csv\"", rc, fixed = TRUE))
  ok <- tryCatch({ .lhcmr_download(paste0("file://", file.path(tempdir(), "no_such_file.gz")), file.path(tempdir(), "lhc_x.gz"), tries = 1L); "no error" }, error = function(e) conditionMessage(e))
  expect("Round 100: the LHC-MR LD download allows time for a large file and fails in plain words",
         grepl("could not be downloaded from Google Drive after 1 tries", ok, fixed = TRUE) && !grepl("drive.usercontent", ok, fixed = TRUE) && grepl("max(7200, getOption(\"timeout\"))", paste(deparse(.lhcmr_download), collapse = " "), fixed = TRUE))
  expect("Round 100: the screen says it is waiting for memory instead of Ready, gives the start time instead of now, asks prevalence only for a binary trait, and words OpenGWAS strand",
         grepl("Waiting for memory: press Run again when more memory is free.", js, fixed = TRUE) && !grepl("time: 'now'", js, fixed = TRUE) && grepl("time: nowStamp()", js, fixed = TRUE) &&
         grepl("bx = !sb || !!sb.bin_x", js, fixed = TRUE) && grepl("which harmonises its files to the forward strand of the reference genome", js, fixed = TRUE))
})

local({   # Round 101: a full run keeps only the pairs of the current design (test E: a replaced outcome stayed in the package)
  h101 <- studio_new("Round 101 prune"); on.exit(DBI::dbDisconnect(h101$con), add = TRUE)
  ui_state_set(h101$con, "pairs", list(list(ex = "lib:BMI", out = "lib:T2D", folder = "P01_old"), list(ex = "lib:BMI", out = "lib:T2D v2", folder = "P02_new"),
                                       list(ex = list("lib:A", "lib:B"), out = "lib:C", mv = TRUE, folder = "P03_mv"), list(ex = "lib:T2D v2", out = "lib:BMI", rev = TRUE, folder = "P04_rev")))
  prune_pairs(h101$con, list(list(i = 0, ex = "lib:BMI", out = "lib:T2D v2", rev = FALSE), list(i = 1, ex = c("lib:A", "lib:B"), out = "lib:C", rev = FALSE), list(i = 2, ex = "lib:T2D v2", out = "lib:BMI", rev = TRUE)))
  kept <- vapply(ui_state_get(h101$con, "pairs"), `[[`, "", "folder")
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 101: a full run drops pairs left out of the design and keeps multivariable and reverse pairs",
         identical(kept, c("P02_new", "P03_mv", "P04_rev")) && grepl("if (identical(length(a$pairs), rq$total)) tryCatch(prune_pairs(rv$h$con, a$pairs)", ap, fixed = TRUE))
})

local({   # Round 101: an LHC-MR download error saved by an earlier version is shown in plain words
  d <- file.path(tempdir(), "lhc101"); dir.create(d, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(list(state = "error", msg = "download from 'https://drive.usercontent.google.com/x' failed"), auto_unbox = TRUE), file.path(d, "fetch_status.json"))
  st <- tryCatch(lhcmr_status(dir = d), error = function(e) NULL)
  expect("Round 101: an old raw LHC-MR download error is replaced by a plain message", !is.null(st) && grepl("^The LD files of the LHC-MR authors could not be downloaded", st$fetch$msg) && !grepl("drive.usercontent", st$fetch$msg, fixed = TRUE))
})

local({   # Round 101: wording found by tests F, E and 6
  w <- function(t, a) sprintf("The ancestry of \"%s\" (%s) is not one of the five 1000 Genomes ancestries.", t, a)
  e2 <- eaf_check_text(list(x = list(run = FALSE, trait = "LDL", why = w("LDL", "Mixed")), y = list(run = FALSE, trait = "CHD", why = "Its ancestry (Mixed) is not one of the five 1000 Genomes ancestries.")))
  expect("Round 101: allele frequencies not checked for an ancestry outside 1000 Genomes read as one sentence, without quotes or a capital after a colon",
         identical(e2, "The effect-allele frequencies of LDL and CHD were not compared with a reference panel, because their ancestry (Mixed) is not one of the five 1000 Genomes ancestries.") &&
         grepl("not compared with a reference panel (no allele frequency in the file).", eaf_check_text(list(x = list(run = FALSE, trait = "A", why = "No allele frequency in the file."))), fixed = TRUE))
  expect("Round 101: lists read A, B and C", identical(.and_join(c("MRlap", "MR-APSS", "CAUSE")), "MRlap, MR-APSS and CAUSE") && identical(.and_join(c("MRlap", "CAUSE")), "MRlap and CAUSE"))
  un <- list(list(trait = "LDL", label = "Mixed"), list(trait = "CHD", label = "Mixed")); acc <- list(at = "2026-11-23T10:00:00")
  rr <- lapply(c("ldsc", "mrlap", "mrapss"), function(m) list(method = m, reference = "the LDSC authors' European LD scores", unknown_ancestry = un, accepted = acc, labels = c("LDL", "CHD")))
  rr[[4]] <- list(method = "cause", reference = "the 1000 Genomes Phase 3 EUR panel (503 people)", unknown_ancestry = un, accepted = acc, labels = c("LDL", "CHD"))
  lim <- ldref_limitations(rr)
  expect("Round 101: the LD panels accepted for one pair on one day make one limitation sentence that names every method and its bias",
         length(lim) == 1L && grepl("^For LDL and CHD, LD score regression, MRlap and MR-APSS used the LDSC authors' European LD scores and CAUSE used the 1000 Genomes Phase 3 EUR panel", lim) &&
         grepl("the analyst chose these panels and accepted on 2026-11-23", lim, fixed = TRUE) && grepl("the corrected effect (MRlap)", lim, fixed = TRUE) && length(ldref_limitations(rr[1])) == 1L)
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 101: MR-APSS states the standardised scale in the Methods, the Results and on screen, as MRlap does; Steiger limitation without a comma splice",
         grepl("works on the standardised scale", MRAPSS_METHODS_TEXT, fixed = TRUE) && grepl("on the standardised scale: %s on %s", paste(deparse(mrapss_text), collapse = " "), fixed = TRUE) &&
         lengths(regmatches(js, gregexpr("On the standardised scale (Z divided by the square root of N)", js, fixed = TRUE))) == 2L && grepl("only through the exposure and is sensitive", rc, fixed = TRUE) && !grepl("exposure, it is sensitive", rc, fixed = TRUE))
  expect("Round 101: the import asks for the type of trait instead of presetting continuous; Publish no longer promises to open the folder; Settings names the studies folder",
         grepl("kind: '',", js, fixed = TRUE) && grepl("Choose the type of trait: continuous, or binary (cases and controls).", js, fixed = TRUE) &&
         !grepl("The package folder opens when it is done", js, fixed = TRUE) && grepl("When it is done, press Show the package folder.", js, fixed = TRUE) && !grepl(">Local data library<", js, fixed = TRUE))
  d <- file.path(tempdir(), "bi101"); dir.create(d, showWarnings = FALSE); writeLines('{"build":"build-49","commit":"0123456789abcdef"}', file.path(d, "BUILD_INFO.json"))
  dg <- run_diagnostics(); wf <- paste(readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  expect("Round 101: the build number and commit come from BUILD_INFO.json, written by the workflow; diagnostics list the genome-wide method packages",
         identical(mrs_build(d), "build-49, commit 0123456") && identical(mrs_build(tempfile()), "") && grepl("BUILD_INFO.json", wf, fixed = TRUE) &&
         any(vapply(dg, function(x) identical(x$name, "Genome-wide method packages") && grepl("MRAPSS", x$detail, fixed = TRUE) && grepl("mvtnorm", x$detail, fixed = TRUE), TRUE)))
})

# ---- Round 102: Test 7 (scenario H, offline demo study) ----
local({
  ov <- overlap_limitations(list(list(simulated = TRUE)))
  expect("Round 102: a simulated pair says its samples do not overlap instead of 'not tested'", grepl("generated independently, so their samples do not overlap", ov, fixed = TRUE) && !grepl("not tested", ov, fixed = TRUE))
  mk <- function(p) list(pay = list(diagnostics = list(list(method = "ivw_mre", name = "cochran_q", value = 63.7, p = p))))
  h1 <- heterogeneity_limitation(list(mk(0.007))); h2 <- heterogeneity_limitation(list(mk(0.007), mk(0.4))); h0 <- heterogeneity_limitation(list(mk(0.4)))
  expect("Round 102: heterogeneity with Q P below 0.05 is written into the limitations, as the Results screen promises",
         startsWith(h1, "Cochran's Q showed more heterogeneity") && startsWith(h2, "In 1 of 2 single-exposure pairs, Cochran's Q showed") && is.null(h0) && grepl("[Burgess 2023]", h1, fixed = TRUE))
  d <- tempfile("r102-"); dir.create(d); writeLines('{"build": "build-77", "commit": "abcdef0123456789"}', file.path(d, "BUILD_INFO.json"))
  op <- options(mrgui.engine_dir = d); v <- .mrs_ver_build(); options(op)
  expect("Round 102: the package note and the capsule's SESSION.txt name the build", identical(v, paste0(MRS_VERSION, " (build-77, commit abcdef0)")))
})

# ---- Round 103: every univariable method in one run (Part 1 on build-53) ----
local({
  est <- list(egger_boot = list(list(method = "egger_boot", estimand = "causal_effect", p = 0, ci_method = "wald"), list(method = "egger_boot", estimand = "pleiotropy_intercept", p = 0.476, ci_method = "wald")),
              pivw = list(list(method = "pivw", estimand = "causal_effect", p = 0, ci_method = "bootstrap")), divw = list(list(method = "divw", estimand = "causal_effect", p = 0, ci_method = "wald")))
  dg <- list(egger_boot = list(list(method = "egger_boot", name = "egger_boot_nboot", value = 500)))
  mk <- p_resolution_mark(est, dg); mk2 <- p_resolution_mark(list(pivw = list(list(method = "pivw", p = 0, ci_method = "wald"))), list())
  expect("Round 103: a bootstrap P (bootstrap MR-Egger, pIVW with bootstrap Fieller) carries its resolution, 1 / draws; other estimates do not",
         identical(mk$egger_boot[[1]]$p_resolution, 1 / 500) && identical(mk$egger_boot[[2]]$p_resolution, 1 / 500) && identical(mk$pivw[[1]]$p_resolution, 1 / 1000) &&
         is.null(mk$divw[[1]]$p_resolution) && is.null(mk2$pivw[[1]]$p_resolution) && identical(mk$egger_boot[[1]]$p, 0))
  r <- data.frame(estimate = 0.292, ci_lower = 0.194, ci_upper = 0.390, ci_level = 0.95, p = 0, p_resolution = 0.001)
  expect("Round 103: a bootstrap P of 0 reads \"< 0.001\" in the text and the tables, never \"< 1e-300\"; an underflowed P without a resolution keeps \"< 1e-300\"",
         identical(.fp_res(c(0, 0.5, 0), c(0.001, 0.001, NA)), c("< 0.001", "0.500", "< 1e-300")) && identical(.pfix(.ci_phrase(r, "beta")), "beta = 0.292 (95% CI 0.194 to 0.390; P < 0.001)") &&
         identical(.pfix("P = < 0.001"), "P < 0.001") && identical(.fp_res(numeric(0), NULL), character(0)))
  s1 <- software_sentence(c("ivw_mre", "pivw", "raps", "bwmr")); s2 <- software_sentence(c("ivw_mre", "egger"))
  expect("Round 103: the Methods name the package of every method that was run, and MR Studio's own BWMR, instead of 'All estimates come from TwoSampleMR'",
         grepl("TwoSampleMR (commit 5e93ee7d8e)", s1, fixed = TRUE) && grepl("MendelianRandomization (version ", s1, fixed = TRUE) && grepl("mr.raps (commit ", s1, fixed = TRUE) &&
         grepl("and with MR Studio's own implementation of BWMR", s1, fixed = TRUE) && !grepl("MendelianRandomization", s2, fixed = TRUE) && startsWith(s2, "The estimates were computed with TwoSampleMR") &&
         !grepl("All estimates come from", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  cx <- list(p = list(exName = "X", outName = "Y"), pay = list(diagnostics = list(list(method = "sign", name = "sign_concordance", value = 0.75, df = 40, p = 1.38e-6),
    list(method = "rucker", name = "rucker_model", value = NA, note = "B"), list(method = "rucker", name = "q_diff", value = 0.2466, df = 1, p = 0.6195))))
  mt <- method_result_text(cx)
  expect("Round 103: the sign concordance test and Rucker's choice are reported in the Results (they were described in the Methods only)",
         length(mt) == 2L && identical(mt[1], "Sign concordance test: 35 of 40 variants (88%) had associations with X and Y in the same direction (binomial test P = 1.38e-06).") &&
         identical(mt[2], "Rucker's model selection chose the random-effects IVW model (model B); the fall in Q from adding the MR-Egger intercept was 0.25 (P = 0.620).") &&
         length(method_result_text(list(p = cx$p, pay = list(diagnostics = list())))) == 0L)
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); sc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 103: the report's scatter line, the Results card and the screen's scatter use MR-Egger's own intercept; the workbook has a Diagnostics sheet; STROBE 9a names the packages used",
         grepl('cx$est$estimand == "pleiotropy_intercept" & cx$est$method == "egger"]', rc, fixed = TRUE) && grepl("list(Diagnostics = dgs)", rc, fixed = TRUE) &&
         lengths(regmatches(js, gregexpr("e.method === 'egger' && e.estimand === 'pleiotropy_intercept'", js, fixed = TRUE))) >= 3L &&
         !grepl("find((e) => e.estimand === 'pleiotropy_intercept')", js, fixed = TRUE) && grepl("software_pkgs(", sc, fixed = TRUE) && !grepl("TwoSampleMR commit", sc, fixed = TRUE))
  ids <- c("ivw_steiger", "bwmr", "grip", "mrmix", "egger_boot", "pwm", "smode_nome", "wmode_nome", "rucker", "maxlik", "mbe", "cml", "robust_ivw", "pivw", "divw", "raps", "conmix", "lasso", "egger_simex", "wm", "smed", "mode", "smode", "presso", "radial")
  mc <- regmatches(js, regexpr("const MCOL = \\{[^\n]*", js))
  expect("Round 103: the screen's scatter draws a coloured line for every method in its legend (it drew 8 of 27)",
         all(vapply(ids, function(i) grepl(paste0(i, ": '"), mc, fixed = TRUE), TRUE)) && grepl("filter((e) => ['ivw_mre', 'egger', 'radegger'].indexOf(e.method) < 0)", js, fixed = TRUE) && grepl("function methodResults(pay)", js, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    gl <- function(n) { L <- strsplit(js, "\n", fixed = TRUE)[[1]]; sub("^const ", "var ", L[startsWith(L, paste0("const ", n, " = "))][1]) }
    f <- tempfile(fileext = ".js"); writeLines(c(gl("fp"), gl("fpr"), "console.log([fpr(0, 0.001) === '< 0.001', fpr(0) === '< 1e-300', fpr(0.0123, 0.001) === '0.012', fpr(0.0005, 0.001) === '< 0.001'].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 103: on the screen a bootstrap P of 0 reads \"< 0.001\"", identical(o, "true true true true"))
  }
})

# ---- Round 104: every multivariable method in one run (Part 2 on build-54) ----
local({
  sp <- software_pkgs(c("mvivw", "mvegger", "mvqhet"))
  expect("Round 104: MVMR Q-minimisation is named as MR Studio's own implementation, not as MendelianRandomization or boot",
    identical(sp$own, "mvqhet") && identical(sp$ver, paste0("MendelianRandomization (version ", PIN_MENDELIANRANDOMIZATION, ")")))
  expect("Round 104: the software sentence with one package and one own implementation",
    identical(software_sentence(c("mvivw", "mvqhet")), paste0("The estimates were computed with MendelianRandomization (version ", PIN_MENDELIANRANDOMIZATION, ") and with MR Studio's own implementation of MVMR Q-minimisation")))
  m <- paste(t50$methods, collapse = " ")
  expect("Round 104: an MVMR-only report names MR Studio's version, the packages, the R version and the replay check",
    grepl(paste0("run in MR Studio ", .mrs_ver(), ","), m, fixed = TRUE) && grepl("The estimates were computed with MendelianRandomization", m, fixed = TRUE) &&
    grepl(R.version.string, m, fixed = TRUE) && grepl("the replay check was", m, fixed = TRUE) && !grepl("Methods (MendelianRandomization", m, fixed = TRUE))
  expect("Round 104: an MVMR-only report has a Data availability statement",
    length(t50$availability) >= 2L && AVAIL_SCRIPTS %in% t50$availability)
  src <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 104: MVMR-Egger names the exposure it is oriented to; Q-minimisation is credited to MR Studio",
    grepl("oriented to %s [Rees 2017]", src, fixed = TRUE) && grepl("MR Studio's implementation of MVMR::qhet_mvmr", src, fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  lc <- paste(readLines(file.path(args_dir, "live_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 104: the direct effects table puts P on its own line; the replay check names every method when there are 10 or fewer",
    grepl("white-space:nowrap\">P ' + fpr(e.p, e.p_resolution)", js, fixed = TRUE) && grepl("length(ids) <= 10L ||", lc, fixed = TRUE))
})

# ---- Round 104b: no empty folder in a study, its package or its capsule, for every study kind ----
local({
  empt <- function(d) { x <- list.dirs(d, recursive = TRUE, full.names = TRUE); x <- x[!grepl("/[.]engine(/|$)", x)]
    x[vapply(x, function(p) !length(list.files(p, all.files = TRUE, no.. = TRUE)), TRUE)] }
  zempt <- function(z) { if (!file.exists(z)) return(character(0)); n <- utils::unzip(z, list = TRUE)$Name; d <- n[endsWith(n, "/")]
    d[vapply(d, function(x) !any(startsWith(n, x) & n != x), TRUE)] }
  full <- c("scripts", "report", "figs", "tables", "text", "strobe", "refs", "capsule")
  kinds <- list(two_sample = hl, multivariable = h50, mediation = h57)
  if (exists("h63")) { ui_state_set(h63$con, "pairs", lapply(pr63, function(p) c(p, list(methods = list("ivw_mre"))))); kinds$bidirectional <- h63 }
  for (k in names(kinds)) { h <- studio_open(basename(kinds[[k]]$dir)); study_plan_save(h, list(kind = k, aim = "", prereg = FALSE)); pk <- build_package(h, full, 140)   # the app saves the plan when a study is made
    e <- c(empt(h$dir), zempt(file.path(pk$dir, "reproducibility_capsule.zip")))
    expect(sprintf("Round 104b: a %s study, its full package and its capsule have no empty folder%s", gsub("_", "-", k), if (length(e)) paste0(" (", paste(sub(h$dir, "", e, fixed = TRUE), collapse = ", "), ")") else ""), !length(e)) }
})

# ---- Round 105: first launch (clean-install walkthrough as Dr. Chang) ----
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  sh <- paste(readLines(file.path(args_dir, "..", "shell", "dist", "index.html"), warn = FALSE), collapse = "\n")
  expect("Round 105: the first Home screen says Welcome, not Welcome back, and says MR Studio made the studies folder and that it can be changed in Settings",
    grepl("h1(st.length ? 'Welcome back' : 'Welcome')", js, fixed = TRUE) && grepl("MR Studio saves your studies in a folder it made for you", js, fixed = TRUE) &&
    grepl("You can change it in Settings.", js, fixed = TRUE) && !grepl("Your studies are kept in", js, fixed = TRUE))
  expect("Round 105: a new install starts in the light Paper theme, in the settings, the screen and the loading screen",
    identical(SETTINGS_DEFAULT$theme, "paper") && grepl("theme: 'paper', settings: {}", js, fixed = TRUE) && grepl("THEMES[S.theme] || THEMES.paper", js, fixed = TRUE) &&
    grepl("--bg:#F5F3EE", sh, fixed = TRUE) && isFALSE(SETTINGS_DEFAULT$offline))
})

# ---- Round 106: Dr. Akbarzadeh walkthrough on build-56 ----
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 106: Settings offers the system's folder picker for the studies folder; the chosen path fills the box and Save checks it as before",
    grepl("data-a=\"folder_pick\"", js, fixed = TRUE) && grepl("Choose folder...", js, fixed = TRUE) && grepl("case 'folder_picked'", js, fixed = TRUE) &&
    grepl("folder_pick = { r <- tryCatch(if (lab_mode()) stop(", ap, fixed = TRUE) && grepl("else .with_user_env(pick_folder(a$start", ap, fixed = TRUE) && is.function(pick_folder))
  if (!identical(.Platform$OS.type, "windows") && !identical(Sys.info()[["sysname"]], "Darwin"))
    expect("Round 106: where there is no folder picker the user is told to type the path", grepl("type the path", err_of(pick_folder()), fixed = TRUE))
  d <- tempfile("r106-"); dir.create(file.path(d, "02_scripts"), recursive = TRUE); dir.create(file.path(d, "04_tables")); dir.create(file.path(d, "03_console"))
  for (x in c("01_ivw_mre.R", "02_egger.R", "03_wmedian.R")) writeLines("x", file.path(d, "02_scripts", x))
  said <- character(); op <- options(mrstudio.say = function(msg, why = "") said <<- c(said, msg)); on.exit(options(op), add = TRUE)
  live_scripts(d, "replay_console.txt")
  for (m in c("ivw_mre", "egger")) writeLines("x", file.path(d, "04_tables", paste0(m, "_estimates.csv")))
  live_scripts(d, "replay_console.txt")
  expect("Round 106: the replay check names the quick methods that finished between two looks",
    any(grepl("^Replay check: finished .*\\(2 of 3\\)$", said)))
})

# ---- Round 107: quitting MR Studio during a run (scenario A walkthrough on build-56) ----
local({
  if (!exists("bg_orphan_runs")) source(file.path(args_dir, "bg_core.R"))
  st <- tempfile("r107-"); mk <- function(nm, state, t = "run_pair") { j <- file.path(.bg_jobs_dir(st), nm); dir.create(j, recursive = TRUE)
    saveRDS(list(t = t, a = list(ex = "lib:LDL", out = "lib:CHD"), act = "run_all"), file.path(j, "args.rds"))
    .bg_write_status(j, state = state, t = t, started = "2026-11-25 17:52:09", pid = Sys.getpid()); normalizePath(j, winslash = "/") }
  run <- mk("run_pair_a", "running"); mk("run_pair_b", "done"); mk("build_package_c", "running", "build_package")
  o <- bg_orphan_runs(st)
  expect("Round 107: a pair run still going from before MR Studio was closed is found, with its pair and start time; finished jobs and other kinds are not",
    length(o) == 1L && identical(o[[1]]$pair, "LDL -> CHD") && identical(o[[1]]$started, "17:52"))
  expect("Round 107: a run this window already watches is not reported again", !length(bg_orphan_runs(st, watched = vapply(o, `[[`, "", "job"))))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 107: opening the study says what is still finishing and that the rest must be run again; a new run is refused until it ends; its end is announced",
    grepl("bg_watch(o$job, name, quiet = TRUE, on_done = function(r) ev(\"bg_finished\", study = name))", ap, fixed = TRUE) &&
    grepl("is still finishing in the background. Wait until it ends", ap, fixed = TRUE) && grepl("An analysis is still finishing", js, fixed = TRUE) &&
    grepl("case 'bg_finished'", js, fixed = TRUE) && grepl("If you close MR Studio, the pair being calculated still finishes", js, fixed = TRUE))
})

# ---- Round 108: forest plot numbers ran under the scatter plot in a window that was not full size ----
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 108: the forest plot number column fits a full line with a P value, the card wraps below the scatter plot before it is squeezed, and a very narrow window scrolls instead of hiding numbers",
    grepl("flex:none;width:380px;white-space:nowrap;text-align:right", js, fixed = TRUE) && grepl("margin:6px 392px 0 132px", js, fixed = TRUE) &&   # Round 116 (I-6): 50 px wider, values on one line
    grepl("<div style=\"overflow-x:auto\"><div style=\"min-width:664px\">' + body + ax", js, fixed = TRUE) &&
    grepl("<section style=\"flex:1 1 620px;min-width:0", js, fixed = TRUE) && !grepl("width:236px", js, fixed = TRUE))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 108: the pairs of a run are kept with the study when the run starts and come back when the study is reopened before they all finished",
    grepl('if (length(a$design)) tryCatch(ui_state_set(rv$h$con, "design", a$design)', ap, fixed = TRUE) && grepl('design = ui_state_get(h$con, "design") %||% list()', ap, fixed = TRUE) &&
    grepl("design: S.pairs.map((p) => ({ ex: p.ex, out: p.out", js, fixed = TRUE) && grepl("(m.design || []).filter((d) => !(m.pairs || []).some((p) => same(p, d)))", js, fixed = TRUE))
  h <- studio_new("Round 108 design")
  ui_state_set(h$con, "design", list(list(ex = "lib:LDL", out = "lib:CHD", rev = FALSE), list(ex = "lib:BMI", out = "lib:CHD", rev = FALSE)))
  expect("Round 108: the outcome download says it can be paired with other OpenGWAS exposures, as Check looks it up again for them",
    grepl("You can still pair this outcome with any other OpenGWAS exposure in a study: before Check, MR Studio looks it up again", js, fixed = TRUE) && !grepl("can only be paired with that exposure", js, fixed = TRUE))
  d <- ui_state_get(h$con, "design")
  expect("Round 108: a saved design reads back with every pair", length(d) == 2L && identical(d[[2]]$ex, "lib:BMI") && identical(d[[2]]$out, "lib:CHD"))
  DBI::dbDisconnect(h$con)
})

# ---- Round 109: further MendelianRandomization estimators (items 20 to 24) ----
h109 <- studio_new("Round 109 methods"); p109 <- pair_input("expA", "outA"); d109 <- p109$input$data[1:14, ]; q109 <- p109$input; q109$data <- d109
mi109 <- MendelianRandomization::mr_input(d109$beta_x, d109$se_x, d109$beta_y, d109$se_y)
r109 <- studio_run(h109, p109$exposure_label, "Outcome 14", q109, c("egger_rob", "hetpen", "clr"), idx = 1L, params = list(ci_level = 0.95)); pl109 <- pair_payload(h109$dir, r109$pair_folder); e109 <- .est_df(pl109)
expect("Round 109: robust / penalised MR-Egger, heterogeneity-penalised and CLR run as scripts and replay identically", identical(pl109$replay$status, "identical") && all(vapply(r109$results, function(x) identical(x$status, "ok"), TRUE)))
expect("Round 109: robust / penalised MR-Egger equals MendelianRandomization::mr_egger(robust, penalized)", abs(e109$estimate[e109$method == "egger_rob"] - MendelianRandomization::mr_egger(mi109, robust = TRUE, penalized = TRUE)@Estimate) < 1e-10)
expect("Round 109: heterogeneity-penalised equals mr_hetpen on the same grid", { r <- d109$beta_y / d109$beta_x; lo <- min(r) - 1; hi <- max(r) + 1
  f <- MendelianRandomization::mr_hetpen(mi109, CIMin = lo, CIMax = hi, CIStep = (hi - lo) / 2000); x <- e109[e109$method == "hetpen", ]
  abs(x$estimate - f@Estimate) < 1e-10 && abs(x$ci_lower - min(f@CILower)) < 1e-10 && abs(x$ci_upper - max(f@CIUpper)) < 1e-10 && is.na(x$se) })
expect("Round 109: CLR gives intervals as diagnostics and no point estimate, as mr_clr", { g <- Filter(function(x) x$name == "clr_interval", pl109$diagnostics)
  r <- d109$beta_y / d109$beta_x; lo <- min(r) - 1; hi <- max(r) + 1; f <- MendelianRandomization::mr_clr(mi109, nx = stats::median(d109$n_x), ny = stats::median(d109$n_y), CIMin = lo, CIMax = hi, CIStep = (hi - lo) / 2000)
  !any(e109$method == "clr") && length(g) == 1L && identical(g[[1]]$note, paste(sprintf("%.4g to %.4g", f@CLRlower, f@CLRupper), collapse = "; ")) })
expect("Round 109: heterogeneity-penalised is refused above 16 variants, CLR without sample sizes", { q <- p109$input; q2 <- q109; q2$data$n_x <- NA
  identical(ADAPTER_HETPEN_V11$check(q, resolve_params(ADAPTER_HETPEN_V11, list()))$codes, "FEAS_TOO_MANY_IVS") && identical(ADAPTER_CLR_V11$check(q2, resolve_params(ADAPTER_CLR_V11, list()))$codes, "FEAS_NEEDS_N") })
expect("Round 109: the package example of mr_clr (LDL on CHD) gives the help page intervals", { f <- MendelianRandomization::mr_clr(MendelianRandomization::mr_input(MendelianRandomization::ldlc, MendelianRandomization::ldlcse, MendelianRandomization::chdlodds, MendelianRandomization::chdloddsse), nx = 17723, ny = 60801)
  abs(f@CLRlower - 2.51) < 0.01 && abs(f@CLRupper - 3.74) < 0.01 })
mv109 <- mv_pair_input(c("expA", "expB"), "outA")
r109m <- studio_run(h109, "A and B", "outA", mv109$input, c("mvivwme", "mvgmm"), idx = 2L, params = list(ci_level = 0.95)); pl109m <- pair_payload(h109$dir, r109m$pair_folder); e109m <- .est_df(pl109m)
expect("Round 109: MVMR-IVW with measurement error and MVMR GMM run as scripts, replay identically and equal the package", { d <- mv109$input$data; d <- d[d$mr_keep, ]
  bx <- as.matrix(d[, c("beta_x_1", "beta_x_2")]); sx <- as.matrix(d[, c("se_x_1", "se_x_2")]); mi <- MendelianRandomization::mr_mvinput(bx = bx, bxse = sx, by = d$beta_y, byse = d$se_y)
  sd <- as.integer(sub("^seed <- ([0-9]+).*", "\\1", grep("^seed <- ", readLines(Sys.glob(file.path(h109$dir, "03_pairs", r109m$pair_folder, "02_scripts", "*mvivwme*.R"))), value = TRUE)[1])); a <- MendelianRandomization::mr_mvivwme(mi, correl.x = diag(2), seed = sd); b <- MendelianRandomization::mr_mvgmm(mi, nx = c(stats::median(d$n_x_1), stats::median(d$n_x_2)), ny = stats::median(d$n_y), cor.x = diag(2))
  identical(pl109m$replay$status, "identical") && all(vapply(r109m$results, function(x) identical(x$status, "ok"), TRUE)) &&
    max(abs(e109m$estimate[e109m$method == "mvivwme"] - a@Estimate)) < 1e-8 && max(abs(e109m$estimate[e109m$method == "mvgmm"] - b@Estimate)) < 1e-8 })
expect("Round 109: the new methods are named in the report, the UI list and the references", { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  all(c("egger_rob", "hetpen", "clr", "mvivwme", "mvgmm") %in% names(METHOD_REFS)) && all(vapply(c("egger_rob", "hetpen", "clr", "mvivwme", "mvgmm"), function(m) grepl(paste0("id: '", m, "'"), js, fixed = TRUE), TRUE)) &&
    all(c("burgess2018hetpen", "wang2022clr", "patel2023") %in% names(REFS)) })
# ---- Round 109: items 2, 3, 5, 7, 10, 25, 26, 28, 29, 30, 31 ----
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 109: the standard publication set is IVW, MR-Egger, weighted median, weighted mode and simple mode", grepl("const PRESET_UNI = ['ivw_mre', 'egger', 'wm', 'mode', 'smode']", js, fixed = TRUE) && grepl("const set = presetSet(S.kind);", js, fixed = TRUE) && !grepl("'mode', 'presso', 'radial', 'radegger', 'lasso'];", js, fixed = TRUE))
  expect("Round 109: P cut points print in scientific form (5e-6, not 0.000005 or 5e-06); results such as P < 0.001 are untouched",
    identical(fmt_thr(c(0.000005, 5e-8, 1e-5, 0.05, 0.001)), c("5e-6", "5e-8", "1e-5", "0.05", "0.001")) && identical(sci_thr_text("variants below P 0.000005, P < 5e-06, P = 0.003, P < 0.001"), "variants below P 5e-6, P < 5e-6, P = 0.003, P < 0.001") &&
      grepl("fmtThr(l.threshold)", js, fixed = TRUE) && grepl("fmtThr(r.source.params.pval)", js, fixed = TRUE))
  expect("Round 109: Backspace, Delete, F5, Ctrl or Cmd+R and history keys do nothing outside text fields", grepl("if (blockNavKey(e)) return;", js, fixed = TRUE) && grepl("(k === 'Backspace' || k === 'Delete') && !editableTarget(e.target)", js, fixed = TRUE) && grepl("k === 'F5'", js, fixed = TRUE))
  expect("Round 109: the OpenGWAS window stays open when fewer than 3 instruments pass, and the next download replaces it", grepl("const OGW_FEW = 3;", js, fixed = TRUE) && grepl("replace: (P.replace && P.replace === P.name) ? P.replace : ''", js, fixed = TRUE) &&
    grepl("identical(replace, nm)) unlink(dest, recursive = TRUE)", paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  expect("Round 109: a binary outcome shows OR (95% CI) with the log OR on Results, in the report sentence and the supplement", grepl("(lor ? 'OR (' + ciL(lev) + ') ", js, fixed = TRUE) && grepl(" log OR' : ", js, fixed = TRUE) &&
    grepl("OR = 1.492 (95% CI 1.105 to 2.014; log OR 0.400; P = ", .ci_phrase(list(estimate = 0.4, ci_lower = 0.1, ci_upper = 0.7, ci_level = 0.95, p = 0.01), "log_or"), fixed = TRUE) &&
    grepl("beta = 0.400 (95% CI", .ci_phrase(list(estimate = 0.4, ci_lower = 0.1, ci_upper = 0.7, ci_level = 0.95, p = 0.01), "beta"), fixed = TRUE))
  expect("Round 109: SIMEX check row on Check and the instrument review table has a column for every method", grepl("Regression dilution of MR-Egger (I", js, fixed = TRUE) && grepl("oMs.map((m) => th(esc(MSHORT(m.id))", js, fixed = TRUE))
})
expect("Round 109: MAF below 0.01 is removed (exposure EAF, else outcome EAF), a variant with no EAF is kept and counted", {
  d <- data.frame(variant_id = paste0("rs", 1:5), eaf_x = c(0.005, 0.5, NA, NA, 0.995), eaf_y = c(0.5, 0.5, 0.004, NA, 0.5), mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE)
  m <- maf_filter(d); identical(m$d$mr_keep, c(FALSE, TRUE, FALSE, TRUE, FALSE)) && m$led$removed == 3L && m$led$not_checked == 1L && identical(m$d$harmonise_action[1], "dropped_low_maf") &&
    grepl("could not be checked (kept)", maf_text(m$led), fixed = TRUE) })
expect("Round 109: the three F statistics follow their formulas, and say why when EAF or N is missing", {
  d <- data.frame(beta_x = c(0.1, 0.2, 0.05), se_x = c(0.01, 0.02, 0.01), eaf_x = c(0.3, 0.5, 0.1), n_x = 10000, stringsAsFactors = FALSE)
  f <- instrument_f_stats(d); r2 <- 2 * d$beta_x^2 * d$eaf_x * (1 - d$eaf_x); f2 <- r2 * (10000 - 2) / (1 - r2); R2 <- sum(r2); fa <- R2 * (10000 - 3 - 1) / (3 * (1 - R2))
  g <- instrument_f_stats(d[, c("beta_x", "se_x")])
  abs(f$f_z$mean - mean((d$beta_x / d$se_x)^2)) < 1e-9 && abs(f$f_r2$mean - mean(f2)) < 1e-9 && abs(f$f_all$value - fa) < 1e-9 && !is.null(g$f_r2$why) && !is.null(g$f_all$why) &&
    grepl("Overall F of the 3 instruments", f_stats_text(f), fixed = TRUE) && grepl("could not be computed", f_stats_text(g), fixed = TRUE) })
expect("Round 109: a library pair reports the MAF filter and the three F statistics in its ledger and at Check", {
  pf <- tryCatch(pair_facts("expA", "outA"), error = function(e) NULL); !is.null(pf) && is.character(pf$f_text) && nzchar(pf$f_text) })
expect("Round 109: SIMEX is added by itself when MR-Egger is chosen and I2GX is below 0.9, and not otherwise", {
  set.seed(1); d <- data.frame(beta_x = rnorm(20, 0.05, 0.01), se_x = 0.02, mr_keep = TRUE); d2 <- d; d2$se_x <- 0.001
  a <- simex_auto(c("ivw_mre", "egger"), d); b <- simex_auto(c("ivw_mre", "egger"), d2); cc <- simex_auto(c("ivw_mre", "wm"), d)
  identical(a$added, "egger_simex") && "egger_simex" %in% a$methods && is.null(b$added) && is.null(cc$added) })
expect("Round 109: each GWAS is cited with author, year and PMID in the report and on the Data card", identical(gwas_cite(list(author = "Xue A", year = 2018, pmid = "30054458")), "(Xue, 2018; PMID 30054458)") &&
  identical(gwas_cite(list(author = "", year = NA, pmid = "")), "") && grepl("pub = sub(", paste(deparse(library_catalogue), collapse = " "), fixed = TRUE))
expect("Round 109: the instrument review reruns every estimating method of the study, not the detectors", { p <- list(estimates = list(list(method = "ivw_mre", estimand = "causal_effect"), list(method = "presso", estimand = "causal_effect"), list(method = "cml", estimand = "causal_effect"), list(method = "mode", estimand = "causal_effect")))
  m <- outlier_methods(p); all(c("ivw_mre", "egger", "wm", "cml", "mode") %in% m) && !("presso" %in% m) &&
    all(c("m_cml", "m_cml_lo", "m_cml_hi") %in% names(outlier_stats(list(), c("ivw_mre", "cml")))) })
expect("Round 109: an outcome lookup says per variant why there was no proxy (or that the panel is needed to tell)", {
  b <- list(info = function(jwt, id = NULL) data.frame(id = "x-1", trait = "T", population = "European", sample_size = 1000, stringsAsFactors = FALSE))
  r <- proxy_reasons(c("rs1", "rs2"), dir = file.path(tempdir(), "no_panel")); is.null(r) && grepl("Why no proxy: ", paste(deparse(.ogw_outcome_build), collapse = " "), fixed = TRUE) })
pnl <- file.path(Sys.getenv("HOME"), "Library", "Application Support", "org.R-project.R", "R", "MRStudio.before-clean-test", "ld_ref", "1kg.v3")
if (!file.exists(file.path(pnl, "EUR.bed"))) pnl <- ld_panel_dir()
real_pnl <- file.exists(file.path(pnl, "EUR.bed")) && file.info(file.path(pnl, "EUR.bed"))$size > 1e8   # the full 1000 Genomes panel, not the small test fixture
if (real_pnl && !is.na(plink_bin())) expect("Round 109: real case (VitD1 instruments lost in T2D): no r2 0.8 proxy, or proxies missing in the outcome", {
  r <- proxy_reasons(c("rs9328367", "rs80261862", "rs10469075"), 0.8, 0.3, "EUR", dir = pnl); if (is.null(r) || nrow(r) < 3L) cat("  proxy_reasons gave nothing; plink:", plink_bin(), "panel:", pnl, "\n") else cat("  ", paste(r$why, collapse = " | "), "\n")
  grepl("no other variant has r2 of at least 0.8", r$why[1], fixed = TRUE) && grepl("rs75145722", r$why[2], fixed = TRUE) && grepl("not in this outcome either", r$why[2], fixed = TRUE) && grepl("rs10469076", r$why[3], fixed = TRUE) && grepl("not in this outcome either", r$why[3], fixed = TRUE) })
# ---- Round 109: power (item 1) and the added figures (items 8, 9, 12, 13, 14) ----
expect("Round 109: power reproduces the mRnd worked example (N = 53,218 for 80% power) and rounds sample sizes up", {
  a <- mr_power_2sls(alpha = 0.05, byx = 1.3, bOLS = 1.41, R2xz = 0.01, varx = 1, vary = 116.6, power_target = 0.8); b <- mr_power_2sls(N = 53218, byx = 1.3, bOLS = 1.41, R2xz = 0.01, vary = 116.6)
  c1 <- mr_power_binary(N = 10000, K = 0.5, OR = 1.5, R2xz = 0.02, power_target = 0.8); y <- mr_power_yz(byx = 0.2, R2xz = 0.02, power_target = 0.8)
  identical(a$n_needed, 53218) && abs(b$power - 0.8) < 1e-4 && c1$n_needed == ceiling(c1$n_needed) && y$n_needed == ceiling(y$n_needed) && abs(b$f - (1 + 53218 * 0.01 / 0.99)) < 1e-9 })
expect("Round 109: power inputs are checked (alpha, R2, K, OR, negative residual variance)", grepl("alpha must be", err_of(mr_power_yz(N = 100, alpha = 2, byx = 0.1, R2xz = 0.1))) && grepl("share of cases", err_of(mr_power_binary(N = 100, K = 1.2, OR = 1.5, R2xz = 0.1))) &&
  grepl("not 1", err_of(mr_power_binary(N = 100, K = 0.2, OR = 1, R2xz = 0.1))) && grepl("negative residual variance", err_of(mr_power_2sls(N = 100, byx = 1, bOLS = 2, R2xz = 0.1, vary = 1))))
expect("Round 109: pair power fills N and R2 from the pair and writes the Methods sentence", { pw <- tryCatch(pair_power("expA", "outA", 0.3), error = function(e) e)
  !inherits(pw, "error") && is.finite(pw$power) && grepl("Brion et al. (mRnd", pw$text, fixed = TRUE) && is.finite(pw$r2xz) })
h109f <- studio_new("Round 109 figures"); p109f <- pair_input("expA", "outA")
r109f <- studio_run(h109f, p109f$exposure_label, p109f$outcome_label, p109f$input, c("ivw_mre", "egger", "wm", "mode", "egger_simex"), idx = 1L, params = list(ci_level = 0.95, nboot = 200L, simex_b = 50L))
ui_state_set(h109f$con, "pairs", list(list(ex = "expA", out = "outA", exName = p109f$exposure_label, outName = p109f$outcome_label, folder = r109f$pair_folder, methods = c("ivw_mre", "egger", "wm", "mode", "egger_simex"))))
pk109 <- tryCatch(build_package(h109f, c("report", "figures", "text"), 140), error = function(e) e)
expect("Round 109: the package has the MendelianRandomization forest, funnel, scatter and all-methods plots, the mode density, the MR-Egger plot and the SIMEX plot, named in the report", {
  !inherits(pk109, "error") && { f <- list.files(file.path(pk109$dir, "figures")); keys <- c("mr_forest_variants", "mr_forest_methods", "mr_funnel", "mr_plot", "mr_allmethods", "mode_density", "mregger", "mregger_simex", "knigge_mr_plot", "knigge_forest", "knigge_funnel_ivw", "knigge_funnel_egger")
    all(vapply(keys, function(k) any(grepl(paste0("_", k, "\\.pdf$"), f)), TRUE)) && grepl("as mrrobust mreggersimex", paste(readLines(file.path(pk109$dir, "report.html"), warn = FALSE), collapse = " "), fixed = TRUE) } })
# ---- Round 109: Cook's distance and studentized residuals (item 27) ----
h109o <- studio_new("Round 109 influence"); p109o <- pair_input("expA", "outA"); q109o <- p109o$input; q109o$data$beta_y[3] <- q109o$data$beta_y[3] + 0.5
r109o <- studio_run(h109o, p109o$exposure_label, "Outcome with an outlier", q109o, c("ivw_mre", "egger", "cook", "studres"), idx = 1L, params = list(ci_level = 0.95)); pl109o <- pair_payload(h109o$dir, r109o$pair_folder)
expect("Round 109: Cook's distance (4 / k) and studentized residuals (|r| > 2) flag the variants lm() flags, replay identically and feed the outlier analysis", {
  d <- q109o$data[q109o$data$mr_keep, ]; f <- stats::lm(beta_y ~ beta_x - 1, data = d, weights = 1 / d$se_y^2)
  c1 <- d$variant_id[stats::cooks.distance(f) > 4 / nrow(d)]; s1 <- d$variant_id[abs(stats::rstudent(f)) > 2]
  g <- function(n) { x <- Filter(function(z) identical(z$name, n), pl109o$diagnostics); if (length(x)) .o_ids(x[[1]]$note) else "missing" }
  st <- outlier_sets(pl109o)
  identical(pl109o$replay$status, "identical") && setequal(g("cook_outliers"), c1) && setequal(g("studres_outliers"), s1) && d$variant_id[3] %in% c1 && all(c("cook", "studres") %in% attr(st, "detectors_run")) })
# ---- Round 109: MR-Clust (item 15); runs where mrclust is installed (the build installs it), otherwise only the registration is checked ----
expect("Round 109: MR-Clust is registered (adapter, name, reference, screen) and left out with the reason where it is not installed", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rm_ <- runnable_methods(c("ivw_mre", "mrclust"), pair_input("expA", "outA")$input)
  !is.null(param_adapters()$mrclust) && identical(METHOD_REFS$mrclust, "foley2021") && grepl("id: 'mrclust'", js, fixed = TRUE) &&
    (requireNamespace("mrclust", quietly = TRUE) || grepl("not installed", rm_$left_out[["mrclust"]], fixed = TRUE)) })
if (requireNamespace("mrclust", quietly = TRUE)) {
  expect("Round 109: MR-Clust reproduces the published SBP on CAD example (four clusters, one negative, seed 2000030885)", {
    s <- mrclust::SBP_CAD; d <- data.frame(variant_id = s$chr.pos, beta_x = s$bx, se_x = s$bxse, beta_y = s$by, se_y = s$byse, mr_keep = TRUE, stringsAsFactors = FALSE)
    r <- ADAPTER_MRCLUST_V11$run(list(data = d, exposure_id = "SBP", outcome_id = "CAD", outcome_scale = "log_or"), resolve_params(ADAPTER_MRCLUST_V11, list()), list(seed = 2000030885L))
    g <- r$diagnostics[grepl("^mrclust_cluster_", r$diagnostics$name), ]
    nrow(g) == 4L && all(abs(g$value - c(-0.071, 0.053, 0.113, 0.208)) < 5e-4) && identical(as.integer(g$df), c(4L, 45L, 9L, 4L)) && !nrow(r$estimates) &&
      r$diagnostics$value[r$diagnostics$name == "mrclust_null"] == 5 })
  h109c <- studio_new("Round 109 MR-Clust"); p109c <- pair_input("expA", "outA")
  r109c <- studio_run(h109c, p109c$exposure_label, p109c$outcome_label, p109c$input, c("ivw_mre", "mrclust"), idx = 1L, params = list(ci_level = 0.95)); pl109c <- pair_payload(h109c$dir, r109c$pair_folder)
  expect("Round 109: MR-Clust runs as a script in a study and replays identically", identical(pl109c$replay$status, "identical") && all(vapply(r109c$results, function(x) identical(x$status, "ok"), TRUE)))
}
# ---- Round 109: GSMR (item 6); the published example runs where gsmr2 is installed and MRGUI_GSMR_XMAT names gsmr_example.xmat.gz ----
expect("Round 109: GSMR is registered, needs the LD matrix, and is left out with the reason when the LD matrix cannot be built", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); sc <- paste(readLines(file.path(args_dir, "..", "..", "contracts", "r", "script.R"), warn = FALSE), collapse = "\n")
  h <- studio_new("Round 109 GSMR"); p <- pair_input("expA", "outA"); r <- tryCatch(studio_run(h, p$exposure_label, p$outcome_label, p$input, c("ivw_mre", "gsmr"), idx = 1L), error = function(e) e)
  !is.null(param_adapters()$gsmr) && identical(METHOD_REFS$gsmr, "zhu2018") && grepl("id: 'gsmr'", js, fixed = TRUE) && grepl("spec$ld_file <- sprintf(\"ld_matrix_%s.csv\", a$id)", sc, fixed = TRUE) &&
    !inherits(r, "error") && grepl("^left out,", r$left_out[["gsmr"]]) })
xm <- Sys.getenv("MRGUI_GSMR_XMAT")
if (requireNamespace("gsmr2", quietly = TRUE) && nzchar(xm) && file.exists(xm)) expect("Round 109: GSMR reproduces the gsmr2 vignette (LDL-C on CAD: bxy 0.4234802, SE 0.02221671; 39 weak, 5 in LD, 9 HEIDI outliers)", {
  e <- new.env(); utils::data("gsmr", package = "gsmr2", envir = e); g <- e$gsmr_data
  id <- scan(xm, what = "", nlines = 1, quiet = TRUE); X <- utils::read.table(xm, header = FALSE, skip = 2); sid <- intersect(g$SNP, id); gd <- g[match(sid, g$SNP), ]; o <- match(sid, id)
  ld <- stats::cor(X[, o]); dimnames(ld) <- list(id[o], id[o])
  d <- data.frame(variant_id = as.character(gd$SNP), beta_x = gd$bzx, se_x = gd$bzx_se, p_x = gd$bzx_pval, eaf_x = gd$a1_freq, n_x = gd$bzx_n, beta_y = gd$bzy, se_y = gd$bzy_se, p_y = gd$bzy_pval, n_y = gd$bzy_n, mr_keep = TRUE, stringsAsFactors = FALSE)
  r <- suppressWarnings(ADAPTER_GSMR_V11$run(list(data = d, ld = ld, exposure_id = "LDL-C", outcome_id = "CAD", outcome_scale = "log_or", exposure_scale = "beta"), resolve_params(ADAPTER_GSMR_V11, list(gsmr_std = "yes", gsmr_n_ref = 7703L)), list(seed = 1L)))
  abs(r$estimates$estimate[1] - 0.4234802) < 1e-6 && abs(r$estimates$se[1] - 0.02221671) < 1e-7 })
# ---- Round 109: harmonisation action 1, 2 or 3 as a sensitivity setting (item 4) ----
expect("Round 109: the harmonisation action can be chosen (1 keeps palindromic variants, 3 drops all of them) and each runs as its own labelled pair", {
  a1 <- tryCatch(pair_input("lib:Trait X", "lib:Trait Y", action = 1L), error = function(e) e); a3 <- tryCatch(pair_input("lib:Trait X", "lib:Trait Y", action = 3L), error = function(e) e)
  a0 <- tryCatch(pair_input("lib:Trait X", "lib:Trait Y"), error = function(e) e)
  ok <- !inherits(a1, "error") && !inherits(a3, "error") && !inherits(a0, "error") && identical(a1$ledger$harmonise_action, 1L) && identical(a3$ledger$harmonise_action, 3L) &&
    a1$ledger$dropped_palindromic == 0L && a3$ledger$dropped_palindromic >= a0$ledger$dropped_palindromic && grepl("must be 1, 2 or 3", err_of(pair_input("lib:Trait X", "lib:Trait Y", action = 4L)))
  h <- studio_new("Round 109 harmonisation"); r <- tryCatch(studio_run_harm(h, "lib:Trait X", "lib:Trait Y", 3L, c("ivw_mre"), 0.95, idx = 2L), error = function(e) e)
  ok && !inherits(r, "error") && grepl("[harmonisation: action 3]", r$label, fixed = TRUE) && identical(r$counts$dropped_palindromic, a3$ledger$dropped_palindromic) &&
    grepl("Simulated traits are already aligned", err_of(pair_input("expA", "outA", action = 1L))) })
local({ js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 109: Results offers the other harmonisation actions, the comparison and the report name each one", grepl("function harmSection(pair)", js, fixed = TRUE) && grepl("case 'run_harm'", js, fixed = TRUE) &&
    grepl("x.kind === m.rec.kind", js, fixed = TRUE) && grepl("BG_ACTIONS$run_harm", ap, fixed = TRUE) && grepl("harmonised again with TwoSampleMR action", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = " "), fixed = TRUE)) })
# ---- Round 109: GRAPPLE and PPMR (items 18, 19); full simulations are in private_notes/r109_methods/<pkg>/tests.R ----
expect("Round 109: GRAPPLE, MVMR GRAPPLE and PPMR are registered and left out with the reason where their package is not installed", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rm_ <- runnable_methods(c("ivw_mre", "grapple"), pair_input("expA", "outA")$input)
  all(c("grapple", "mvgrapple", "ppmr") %in% names(param_adapters())) && identical(METHOD_REFS$ppmr, "yuan2020") && grepl("id: 'mvgrapple'", js, fixed = TRUE) &&
    (requireNamespace("GRAPPLE", quietly = TRUE) || grepl("not installed", rm_$left_out[["grapple"]], fixed = TRUE)) })
if (requireNamespace("GRAPPLE", quietly = TRUE)) {
  h109g <- studio_new("Round 109 GRAPPLE"); p109g <- pair_input("expA", "outA")
  r109g <- studio_run(h109g, p109g$exposure_label, p109g$outcome_label, p109g$input, c("ivw_mre", "grapple"), idx = 1L, params = list(ci_level = 0.95, gr_loss = "l2")); pl109g <- pair_payload(h109g$dir, r109g$pair_folder); e109g <- .est_df(pl109g)
  expect("Round 109: GRAPPLE runs as a script, replays identically and agrees with IVW within one SE on the demo pair", {
    g <- e109g[e109g$method == "grapple" & e109g$estimand == "causal_effect", ]; i <- e109g[e109g$method == "ivw_mre" & e109g$estimand == "causal_effect", ]
    identical(pl109g$replay$status, "identical") && nrow(g) == 1L && abs(g$estimate - i$estimate) < g$se })
}
if (requireNamespace("PPMR", quietly = TRUE)) expect("Round 109: PPMR gives an estimate with likelihood-ratio P values and no interval, as the package gives none; Round 110a: on the pair's scale (k saved)", {
  set.seed(7); J <- 20; R <- 0.3^abs(outer(1:J, 1:J, "-")); bx <- as.vector(R %*% stats::rnorm(J, 0, 0.05)); by <- 0.3 * bx + as.vector(R %*% stats::rnorm(J, 0, 0.002))
  d <- data.frame(variant_id = paste0("rs", 1:J), beta_x = bx, se_x = 0.01, beta_y = by, se_y = 0.02, n_x = 10000, n_y = 10000, mr_keep = TRUE)   # Round 110a: SD(outcome) = 2 SD(exposure)
  ld <- R; dimnames(ld) <- list(d$variant_id, d$variant_id)
  r <- ADAPTER_PPMR_V11$run(list(data = d, ld = ld, exposure_id = "X", outcome_id = "Y", outcome_scale = "beta"), resolve_params(ADAPTER_PPMR_V11, list()), list(seed = 1L))
  k <- r$diagnostics$value[r$diagnostics$name == "ppmr_scale"]
  nrow(r$estimates) == 1L && is.finite(r$estimates$estimate) && is.na(r$estimates$ci_lower) && is.finite(r$estimates$p) &&
    isTRUE(all.equal(k, 2)) && abs(r$estimates$estimate - 0.3) < 0.05 })   # on the pair's scale (true 0.3), not the standardised 0.15
# ---- Round 109: mode estimates table (item 9) ----
expect("Round 109: the mode table gives simple, weighted and NOME mode estimates at phi 0.25, 0.5 and 1, equal to mr_mbe, and the workbook has the sheet", {
  p <- pair_input("expA", "outA"); d <- p$input$data[p$input$data$mr_keep, ]; k <- data.frame(id = d$variant_id, bx = d$beta_x, by = d$beta_y, sx = d$se_x, sy = d$se_y)
  m <- mode_table(k, 0.95, iterations = 200L); f <- MendelianRandomization::mr_mbe(MendelianRandomization::mr_input(k$bx, k$sx, k$by, k$sy), weighting = "weighted", stderror = "delta", phi = 0.5, seed = 12345L, iterations = 200L)
  w <- m[m$estimator == "Weighted mode" & m$phi == 0.5, ]
  nrow(m) == 12L && setequal(unique(m$estimator), c("Simple mode", "Weighted mode", "Simple mode (NOME)", "Weighted mode (NOME)")) && abs(w$estimate - f@Estimate) < 1e-12 && abs(w$se - f@StdError) < 1e-12 &&
    grepl("sheets$`Mode estimates` <- mtab", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 109: the MBE method with simple-mode weighting runs (mr_mbe calls it unweighted; Simple mode returned nothing before)", {
  p <- pair_input("expA", "outA"); r <- ADAPTER_MBE_V11$run(p$input, resolve_params(ADAPTER_MBE_V11, list(mbe_weighting = "simple", mbe_iter = 500L)), list(seed = 1L)); nrow(r$estimates) == 1L && is.finite(r$estimates$estimate) })
# ---- Round 109: PubMed ID at import (item 10) ----
expect("Round 109: an imported file can carry the PubMed ID of its GWAS; it is checked, saved and cited in the report and on the Data card", {
  r <- import_save(fxx, "ex.csv", ",", names(exd), mpl, modifyList(fct("Trait P", "exposure", "yes"), list(pmid = "PMID 30054458", author = "Xue A", year = 2018)))
  rec <- library_recipe("Trait P"); bad <- err_of(import_save(fxx, "ex.csv", ",", names(exd), mpl, modifyList(fct("Trait Q", "exposure", "yes"), list(pmid = "30054x58"))))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  identical(rec$facts$pmid, "30054458") && grepl("digits only", bad, fixed = TRUE) && grepl("PMID 30054458", gwas_cite_rec(rec), fixed = TRUE) && grepl("id=\"f_pmid\"", js, fixed = TRUE) })
# ---- Round 109: the further figures on the Results screen (items 8, 9, 11 to 14) ----
expect("Round 109: Results shows the package's further figures of a pair, drawn by the same code (SVG with caption for every figure)", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  pr <- ui_state_get(h109f$con, "pairs")[[1]]; cx <- pair_context(h109f, pr); td <- tempfile("figs-"); dir.create(file.path(td, "figures"), recursive = TRUE)
  xf <- extra_figures(cx, td, "P", 160); keys <- vapply(xf, `[[`, "", "key"); sv <- vapply(xf, function(x) { s <- grep("[.]svg$", x$files, value = TRUE); if (length(s)) paste(readLines(s[1], warn = FALSE), collapse = "") else "" }, "")
  all(c("mr_forest_variants", "mr_funnel", "mr_plot", "mode_density", "mregger", "mregger_simex", "knigge_mr_plot", "knigge_forest", "knigge_funnel_ivw", "knigge_funnel_egger") %in% keys) && all(grepl("<svg", sv, fixed = TRUE)) &&
    grepl("function figsSection(pair)", js, fixed = TRUE) && grepl("case 'pair_figs'", js, fixed = TRUE) && grepl("pair_figs = {", ap, fixed = TRUE) })
# ---- Round 109: the figures script of each pair reproduces the shipped figures ----
expect("Round 109: each pair gets 05_figures/make_figures.R (in the capsule), and running it redraws the pair's figures identical to the package", {
  pk <- build_package(h109f, c("figs", "capsule"), 140); pr <- ui_state_get(h109f$con, "pairs")[[1]]; fd <- file.path(h109f$dir, "03_pairs", pr$folder, "05_figures")
  cap <- utils::unzip(file.path(pk$dir, "reproducibility_capsule.zip"), list = TRUE)$Name
  td <- tempfile("mkfig-"); dir.create(td); file.copy(list.files(fd, full.names = TRUE), td)
  rb <- default_rscript(); old <- Sys.getenv(c("RHOME", "R_LIBS"), unset = NA); Sys.setenv(RHOME = R.home(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))   # as the app starts R (a moved runtime needs RHOME)
  wd <- getwd(); setwd(td); o <- suppressWarnings(system2(rb, c("--vanilla", "make_figures.R"), stdout = TRUE, stderr = TRUE)); setwd(wd)
  for (v in names(old)) if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, stats::setNames(list(old[[v]]), v))
  shipped <- list.files(file.path(pk$dir, "figures"), pattern = "^P1_.*[.]png$"); redrawn <- list.files(file.path(td, "figures"), pattern = "^P1_.*[.]png$")
  same <- vapply(shipped, function(f) file.exists(file.path(td, "figures", f)) && identical(unname(tools::md5sum(file.path(pk$dir, "figures", f))), unname(tools::md5sum(file.path(td, "figures", f)))), TRUE)
  if (!all(same) && nzchar(Sys.getenv("MRGUI_FIG_EVIDENCE"))) { ev <- Sys.getenv("MRGUI_FIG_EVIDENCE"); dir.create(ev, showWarnings = FALSE, recursive = TRUE); for (f in shipped[!same]) { file.copy(file.path(pk$dir, "figures", f), file.path(ev, paste0("package_", f)), overwrite = TRUE); file.copy(file.path(td, "figures", f), file.path(ev, paste0("script_", f)), overwrite = TRUE) }; file.copy(file.path(td, "figure_inputs.rds"), ev, overwrite = TRUE); writeLines(c(Sys.getlocale(), paste(names(options()[c("scipen", "digits", "OutDec")]), unlist(options()[c("scipen", "digits", "OutDec")])), paste("devices:", paste(names(grDevices::dev.list()), collapse = " ")), utils::capture.output(print(utils::sessionInfo()))), file.path(ev, "package_session.txt")) }   # evidence of a mismatch, kept only when MRGUI_FIG_EVIDENCE names a folder
  if (!all(same)) cat("  figures script output (last lines):", utils::tail(o, 8), sep = "\n    ")
  if (!all(same)) for (f in shipped[!same]) { if (!file.exists(file.path(td, "figures", f))) { cat("  not redrawn:", f, "\n"); next }; a <- png::readPNG(file.path(pk$dir, "figures", f)); b <- png::readPNG(file.path(td, "figures", f)); cat("  not identical:", f, if (identical(dim(a), dim(b))) sprintf("share of differing pixels %.5f, max diff %.3f", mean(abs(a - b) > 1e-6), max(abs(a - b))) else "size differs", "\n") }
  ck <- c(script = file.exists(file.path(fd, "make_figures.R")), capsule = any(grepl("05_figures/make_figures.R$", cap)), count = length(shipped) >= 10L, same_set = setequal(shipped, redrawn), identical = all(same))
  if (!all(ck)) cat("  failed checks:", names(ck)[!ck], "| shipped only:", setdiff(shipped, redrawn), "| redrawn only:", setdiff(redrawn, shipped), "| status:", attr(o, "status") %||% 0L, "\n")
  all(ck) })
# ---- Round 109a: R's cached text height is cleared before every figure device (labels were sometimes drawn about 11 px off) ----
expect("Round 109a: the cached height of M is cleared before each figure device and the report PDF, without leaving a device open", {
  fw <- paste(deparse(.fig_write), collapse = "\n"); pw <- paste(deparse(pdf_write), collapse = "\n")
  n0 <- length(grDevices::dev.list()); cur <- grDevices::dev.cur(); .fig_metric_reset(); same_dev <- identical(grDevices::dev.cur(), cur) && length(grDevices::dev.list()) == n0
  td <- tempfile("mreset-"); dir.create(td); est <- data.frame(label = c("IVW", "MR-Egger", "Weighted median"), estimate = c(0.3, 0.2, 0.25), ci_lower = c(0.2, 0.05, 0.15), ci_upper = c(0.4, 0.35, 0.35), col = c("#2b3fc7", "#c0392b", "#16a085"), ratio = FALSE, unit = "beta", stringsAsFactors = FALSE)
  f1 <- .fig_write(file.path(td, "a"), 140, 50, function() .draw_forest(est)); f2 <- .fig_write(file.path(td, "b"), 140, 50, function() .draw_forest(est))
  p1 <- grep("[.]png$", f1, value = TRUE); p2 <- grep("[.]png$", f2, value = TRUE)
  lengths(regmatches(fw, gregexpr(".fig_metric_reset()", fw, fixed = TRUE))) == (3L + grepl("FIG_OPTS$tiff", fw, fixed = TRUE)) && grepl(".fig_metric_reset()", pw, fixed = TRUE) && same_dev &&
    length(p1) == 1L && identical(unname(tools::md5sum(p1)), unname(tools::md5sum(p2))) })
# ---- Round 110: F statistics on the exposure's scale (item 3) ----
expect("Round 110: the variance-explained F statistics follow the exposure's scale (SD, unknown, other unit, binary; OpenGWAS unit forms such as SD (mg/dL))", {
  set.seed(1); d <- data.frame(beta_x = rnorm(20, .05, .01), se_x = .005, eaf_x = runif(20, .1, .9), n_x = 1e5)
  sc <- vapply(list(list(facts = list(kind = "binary")), list(source = list(unit = "SD")), list(source = list(unit = "standard deviation units")), list(source = list(unit = "mmol/L")), list(source = list(unit = NA)), list(), list(source = list(unit = "SD (mg/dL)")), list(source = list(unit = "1 SD = 0.780 litres")), list(source = list(unit = "logOR")), list(source = list(unit = "beta and SE")), list(source = list(unit = "log10 units"))), .f_scale, "")
  t_sd <- f_stats_text(instrument_f_stats(d, "sd")); t_un <- f_stats_text(instrument_f_stats(d, "unknown")); fo <- instrument_f_stats(d, "other"); t_ot <- f_stats_text(fo); fb <- instrument_f_stats(d, "binary"); t_bi <- f_stats_text(fb)
  identical(sc, c("binary", "sd", "sd", "other", "unknown", "unknown", "sd", "sd", "binary", "unknown", "other")) && !grepl("assumes", t_sd) && grepl("assumes the exposure is in standard deviation (SD) units", t_un, fixed = TRUE) &&
    identical(fo$f_r2$r2_from, "beta, SE and N") && grepl("not in SD units", t_ot) && grepl("N = 100,000", t_ot, fixed = TRUE) &&
    !is.null(fb$f_r2$why) && is.null(fb$f_all$value) && grepl("is not given: the exposure is binary", t_bi, fixed = TRUE) && !grepl("Overall F", t_bi) && is.finite(fb$f_z$mean) &&
    identical(instrument_f_stats(d)$f_r2$mean, instrument_f_stats(d, "sd")$f_r2$mean) })
expect("Round 110: the pair ledger records the exposure's scale and computes the F statistics on it", {
  src <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"); grepl("led$x_scale <- .f_scale(ex$recipe)", src, fixed = TRUE) && grepl("instrument_f_stats(d[d$mr_keep, , drop = FALSE], led$x_scale)", src, fixed = TRUE) })
# ---- Round 110: multivariable mr_plot (item 12) ----
ui_state_set(h50$con, "pairs", list(list(ex = list("expA", "expB"), out = "outA", mv = TRUE, exName = p50$exposure_label, exNames = as.list(p50$exposure_labels), outName = p50$outcome_label, folder = r50$pair_folder, methods = as.list(m50), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = p50$ledger)))
expect("Round 110: a multivariable pair gets the MendelianRandomization mr_plot of its MRMVInput in the package, with caption", {
  cx <- mv_context(h50, ui_state_get(h50$con, "pairs")[[1]]); td <- tempfile("mvf-"); dir.create(file.path(td, "figures"), recursive = TRUE); x <- mv_extra_figures(cx, td, "P1", 140)
  nrow(cx$mvdat) == 60L && identical(x[[1]]$key, "mvmr_plot") && any(grepl("[.]png$", x[[1]]$files)) && grepl("fitted value from the MVMR-IVW model", x[[1]]$caption, fixed = TRUE) && grepl("Simulated exposure A, Simulated exposure B", x[[1]]$caption, fixed = TRUE) })
expect("Round 110: the figures script of a multivariable pair redraws its figures identical to the package", {
  pk <- build_package(h50, c("figs", "capsule"), 140); pr <- ui_state_get(h50$con, "pairs")[[1]]; fd <- file.path(h50$dir, "03_pairs", pr$folder, "05_figures")
  td <- tempfile("mkmv-"); dir.create(td); file.copy(list.files(fd, full.names = TRUE), td)
  rb <- default_rscript(); old <- Sys.getenv(c("RHOME", "R_LIBS"), unset = NA); Sys.setenv(RHOME = R.home(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  wd <- getwd(); setwd(td); o <- suppressWarnings(system2(rb, c("--vanilla", "make_figures.R"), stdout = TRUE, stderr = TRUE)); setwd(wd)
  for (v in names(old)) if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, stats::setNames(list(old[[v]]), v))
  shipped <- list.files(file.path(pk$dir, "figures"), pattern = "^P1_.*[.]png$"); redrawn <- list.files(file.path(td, "figures"), pattern = "^P1_.*[.]png$")
  same <- vapply(shipped, function(f) file.exists(file.path(td, "figures", f)) && identical(unname(tools::md5sum(file.path(pk$dir, "figures", f))), unname(tools::md5sum(file.path(td, "figures", f)))), TRUE)
  ck <- c(script = file.exists(file.path(fd, "make_figures.R")), both = all(c("P1_mvmr_forest.png", "P1_mvmr_plot.png") %in% shipped), same_set = setequal(shipped, redrawn), identical = all(same))
  if (!all(ck)) cat("  failed checks:", names(ck)[!ck], "| output:", utils::tail(o, 6), "\n"); all(ck) })
expect("Round 110: Results gets the interactive mr_plot (plotly JSON, variant on hover) of a univariable and a multivariable pair, with plotly.js once and no device left open", {
  n0 <- length(grDevices::dev.list()); iu <- interactive_figures(pair_context(h109f, ui_state_get(h109f$con, "pairs")[[1]])); im <- interactive_figures(mv_context(h50, ui_state_get(h50$con, "pairs")[[1]]))
  ju <- jsonlite::fromJSON(iu[[1]]$json, simplifyVector = FALSE); jm <- jsonlite::fromJSON(im[[1]]$json, simplifyVector = FALSE)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  identical(iu[[1]]$key, "mr_plot_interactive") && identical(im[[1]]$key, "mvmr_plot_interactive") && length(ju$data) >= 2L && length(jm$data) >= 2L && length(grDevices::dev.list()) == n0 &&
    nchar(plotly_js_text() %||% "") > 1e6 && grepl("function drawPly()", js, fixed = TRUE) && grepl("have_plotly: !!window.Plotly", js, fixed = TRUE) && !grepl("!pair.folder || pair.mv) return", js, fixed = TRUE) &&
    grepl("figsSection(pair) + hetOptions(pay, 'mv')", js, fixed = TRUE) && grepl("mv_extra_figures(cx, td, \"P\", 160, cl)", ap, fixed = TRUE) && grepl("tryCatch(interactive_figures(cx), error = function(e) list())", ap, fixed = TRUE) })
expect("Round 110: drawing the package's figures writes no Rplots.pdf (mr_forest prints its plot itself) and leaves the current device current", {
  td <- tempfile("quiet-"); dir.create(file.path(td, "figures"), recursive = TRUE); wd <- getwd(); setwd(td)
  grDevices::pdf(NULL); mine <- grDevices::dev.cur(); n0 <- length(grDevices::dev.list())
  xf <- tryCatch(extra_figures(pair_context(h109f, ui_state_get(h109f$con, "pairs")[[1]]), td, "Q", 140), error = function(e) list()); xm <- tryCatch(mv_extra_figures(mv_context(h50, ui_state_get(h50$con, "pairs")[[1]]), td, "M", 140), error = function(e) list()); setwd(wd)
  ok <- !file.exists(file.path(td, "Rplots.pdf")) && identical(grDevices::dev.cur(), mine) && length(grDevices::dev.list()) == n0 && length(xf) >= 8L && length(xm) >= 2L
  grDevices::dev.off(mine); ok })
# ---- Round 110a: found in the real-data test of build-60 (LDL on CAD) ----
expect("Round 110a: a method without a confidence interval (PPMR) reads 'no CI' on the screen and in the report, not 1.00 to 1.00", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  r <- data.frame(estimate = 0.42, ci_lower = NA_real_, ci_upper = NA_real_, ci_level = 0.95, p = 1e-90, p_resolution = NA_character_)
  t1 <- .ci_phrase(r, "log_or"); t2 <- .ci_phrase(transform(r, ci_lower = 0.3, ci_upper = 0.5), "log_or")
  grepl("const CI = (lo, hi, d, ex, fixed)", js, fixed = TRUE) && !grepl("Math.exp(r.ci_lower)", js, fixed = TRUE) && grepl("no confidence interval", t1, fixed = TRUE) && !grepl("NA", t1, fixed = TRUE) && grepl("95% CI 1.350 to 1.649", t2, fixed = TRUE) })
expect("Round 110a: More figures is on the main Results page of every pair (not on Review instruments)", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("methodResults(pay) + figsSection(pair) +", js, fixed = TRUE) && !grepl("harmSection(pair) + figsSection(pair)", js, fixed = TRUE) && grepl("figsSection(pair) + hetOptions(pay, 'mv')", js, fixed = TRUE) })
expect("Round 110a: the run's time estimate counts GSMR, MR-Clust, GRAPPLE and PPMR and the LD matrix GSMR and PPMR need", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("const t = { gsmr: 1, mrclust: 2, grapple: 2, ppmr: 1,", js, fixed = TRUE) && grepl("const ld = use.some((m) => m === 'gsmr' || m === 'ppmr') ? 0.5 * k : 0;", js, fixed = TRUE) })
expect("Round 110a: touchpad gestures on the interactive plot: pinch zooms (WebKit gesture events and Ctrl+wheel); two-finger scroll pans when zoomed and scrolls the page at the full view", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("el.addEventListener('wheel', plyPinch, { passive: false });", js, fixed = TRUE) && grepl("['gesturestart', 'gesturechange', 'gestureend'].forEach((t) => el.addEventListener(t, plyGesture", js, fixed = TRUE) &&
    grepl("function plyPinch(e) {", js, fixed = TRUE) && grepl("if (!plyZoomed(el) || !window.Plotly) return;", js, fixed = TRUE) && grepl("el._plyHome = {", js, fixed = TRUE) && grepl("window.Plotly.newPlot(el, j.data || [], plyLayout(j.layout)", js, fixed = TRUE) && grepl("function plyLayout(lay)", js, fixed = TRUE) && grepl("function plyZoom(el, f, clientX, clientY)", js, fixed = TRUE) })
expect("Round 110a: the Data step counts a multivariable study as one model per outcome (all exposures together), not exposures x outcomes", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("S.kind === 'multi' ? (S.ex.length >= 2 && S.ex.length <= 6 ? S.out.length : 0) : S.ex.length * S.out.length", js, fixed = TRUE) && grepl("'multivariable model' + (pairs === 1 ? '' : 's')", js, fixed = TRUE) &&
    grepl("(pairs || (S.kind === 'multi' && S.ex.length && S.out.length) ? '' : 'disabled')", js, fixed = TRUE) })
expect("Round 110a: the MVMR GRAPPLE script has the multivariable data head (no single-exposure F filter, whose min_f it does not have)", {
  b <- ADAPTER_MVGRAPPLE_V11$emit_script(list(exposure_id = "A|B", outcome_id = "Y", outcome_scale = "beta", data_file = "d.csv", estimates_file = "e.csv", diagnostics_file = "g.csv"), resolve_params(ADAPTER_MVGRAPPLE_V11, list()), 1L)
  sc <- b$method_script; !grepl("min_f", sc, fixed = TRUE) && !grepl("dat$beta_x)", sc, fixed = TRUE) && grepl("beta_x_%d", sc, fixed = TRUE) })
if (requireNamespace("GRAPPLE", quietly = TRUE)) expect("Round 110a: MVMR GRAPPLE runs through the app's scripts on a multivariable pair and gives a direct effect per exposure", {
  h <- studio_new("Round 110a MV GRAPPLE"); p <- mv_pair_input(c("expA", "expB"), "outA")
  r <- studio_run(h, p$exposure_label, p$outcome_label, p$input, c("mvivw", "mvgrapple"), idx = 1L, params = list(ci_level = 0.95))
  e <- .est_df(pair_payload(h$dir, r$pair_folder)); g <- e[e$estimand == "direct_effect" & e$method == "mvgrapple", ]
  nrow(g) == 2L && all(is.finite(g$estimate)) && g$ci_lower[g$exposure_id == "demo:expA"] <= 0.3 && 0.3 <= g$ci_upper[g$exposure_id == "demo:expA"] })
expect("Round 110a: a multivariable pair gets each variant's contribution to Cochran's Q of MVMR-IVW as a figure, equal to the Results table, with the Bonferroni cut-off", {
  pr <- ui_state_get(h50$con, "pairs")[[1]]; cx <- mv_context(h50, pr); q <- mv_q_contrib(cx$mvdat); rv <- mv_review(h50, pr$folder)
  td <- tempfile("mvq-"); dir.create(file.path(td, "figures"), recursive = TRUE); x <- mv_extra_figures(cx, td, "P1", 140); k <- vapply(x, `[[`, "", "key")
  "mvmr_q" %in% k && isTRUE(all.equal(q$total, rv$q_total)) && identical(q$rows$variant_id[1:5], rv$rows$variant_id[1:5]) && isTRUE(all.equal(q$cut, stats::qchisq(1 - 0.05 / q$n, 1))) &&
    grepl("Bonferroni cut-off", x[[which(k == "mvmr_q")]]$caption, fixed = TRUE) && (requireNamespace("RMVMR", quietly = TRUE) == all(c("mvmr_radial", "mvmr_radial_corrected") %in% k)) })
expect("Round 110b: PPMR and MVMR GRAPPLE, whose calculation changed in Round 110a, have a new adapter version, so results saved by the old one are recomputed, not reused", {
  identical(ADAPTER_PPMR_V11$adapter_version, "1.1.1") && identical(ADAPTER_MVGRAPPLE_V11$adapter_version, "1.1.2") &&
    !identical(task_fingerprint("method", list(a = "x"), list(), ADAPTER_PPMR_V11), task_fingerprint("method", list(a = "x"), list(), modifyList(ADAPTER_PPMR_V11, list(adapter_version = "1.1.0")))) })
expect("Round 110b: every method with a report colour has the same colour on the screen (GSMR, GRAPPLE and PPMR had none, so their scatter lines were invisible)", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); m <- regmatches(js, regexpr("const MCOL = \\{[^}]*\\}", js))
  jk <- regmatches(m, gregexpr("[a-z_]+(?=: ')", m, perl = TRUE))[[1]]; jv <- regmatches(m, gregexpr("#[0-9a-fA-F]{6}", m))[[1]]
  rk <- setdiff(names(.MCOL), "ivw_mre"); ok <- all(rk %in% jk)
  ok && all(vapply(intersect(c("gsmr", "grapple", "ppmr"), rk), function(k) grepl(sprintf("%s: '%s'", k, .MCOL[[k]]), m, fixed = TRUE), TRUE)) })
expect("Round 110b: the report's summary table shows a dash for a method without an interval (PPMR showed NA NA) and the Methods text says how PPMR was converted from the standardised scale", {
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl('`Lower confidence limit` = ifelse(is.finite(ce$ci_lower), .fnum(ce$ci_lower), "\\u2013")', rc, fixed = TRUE) && grepl("its estimate was converted to the scale of the other methods", rc, fixed = TRUE) && grepl("diagnostic ppmr_scale", rc, fixed = TRUE) })
expect("Round 110b: the radial MVMR captions name the software (RMVMR version, authors, repository)", {
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl('sw <- sprintf("RMVMR %s; Spiller, Bowden, Sanderson and Palmer; github.com/WSpiller/RMVMR"', rc, fixed = TRUE) && lengths(regmatches(rc, gregexpr("(plot_rmvmr of %s)", rc, fixed = TRUE))) == 2L })
expect("Round 110b: VERIFY_IN_R.R names the GitHub repository of every commit-pinned package, suggests the ready-made CRAN build when the pin is CRAN's current version, and haploR before GRAPPLE", {
  v <- VERIFY_SCRIPT_TEXT; ok <- tryCatch({ parse(text = v); TRUE }, error = function(e) FALSE)
  ok && all(vapply(c('gsmr2 = "JianYang-Lab/gsmr2"', 'mrclust = "cnfoley/mrclust"', 'GRAPPLE = "jingshuw/GRAPPLE"', 'cause = "jean997/cause"', 'MRAPSS = "YangLabHKUST/MR-APSS"'), grepl, TRUE, v, fixed = TRUE)) &&
    grepl("is CRAN's current version: a ready-made build", v, fixed = TRUE) && grepl('install_version(\\"haploR\\", version = \\"4.0.7\\")', v, fixed = TRUE) })
expect("Round 110c: the build's https check treats an OpenGWAS timeout as a network problem (it tries CRAN) and still fails on a real certificate error; the certificate-file note on every ping no longer counts as one", {
  src <- readLines(file.path(args_dir, "..", "ci", "https_check.R"), warn = FALSE)
  eval(parse(text = grep("^cert_like <-", src, value = TRUE)))
  !cert_like("Timeout was reached [api.opengwas.io]: Operation timed out after 20001 milliseconds with 0 bytes received [certificates: /r/ssl/cacert.pem]") &&
    cert_like("SSL certificate problem: unable to get local issuer certificate [certificates: /r/ssl/cacert.pem]") && cert_like("schannel: CertGetCertificateChain trust error") })
# ---- Round 111: Check instruments before downloading from OpenGWAS (simulated OpenGWAS, its own Data library) ----
m111 <- new.env(); m111$calls <- character()
cat111 <- data.frame(id = c("r111-exp", "r111-out", "r111-bin"), trait = c("R111 exposure", "R111 outcome", "R111 binary exposure"), population = "European", sex = "Males and Females", build = "HG19/GRCh37", author = "Sim", consortium = "",
  category = "Risk factor", subcategory = "Other", unit = "SD", note = "", pmid = "1", ncase = c(NA, 30000, 20000), ncontrol = c(NA, 200000, 180000), sample_size = c(300000, 230000, 200000), nsnp = 1e7, year = 2020, mr = 1, stringsAsFactors = FALSE)
BE111 <- list(info = function(jwt, id = NULL) cat111[cat111$id %in% id, , drop = FALSE],
  tophits = function(id, p, r2, kb, pop, jwt, clump = 1, force = FALSE) { m111$calls <- c(m111$calls, paste("tophits", p)); if (p < 1e-20) ex_raw[1, , drop = FALSE] else ex_raw },
  outcome = function(snps, id, proxies, rsq, maf, jwt) { m111$calls <- c(m111$calls, "outcome"); d <- mk_out(setdiff(1:15, c(4, 11, 15))); if (isTRUE(proxies)) d <- rbind(d, mk_out(c(4, 11), TRUE)); d })
root111 <- tempfile("r111_"); dir.create(root111)
c111 <- ogw_check_exposure("r111-exp", tok_ok, backend = BE111, where = "server_live")
expect("Round 111: Check instruments counts the instruments the settings give (15 of the 18 rows), with their strength, and saves nothing", c111$kept == 15L && c111$rows == 18L && is.finite(c111$f_mean) && c111$f_min <= c111$f_mean &&
  identical(m111$calls, "tophits 5e-08") && !length(list.files(library_dir(root111))))
expect("Round 111: a check with clumping on the server leaves out the local clumping counts, so the screen gets no empty fields", !any(c("candidates", "clumped", "not_in_panel") %in% names(c111)) && !any(vapply(c111, is.null, TRUE)))
d111 <- ogw_get_exposure("r111-exp", tok_ok, backend = BE111, where = "server_live", root = root111)
expect("Round 111: the download after a check saves exactly the checked instruments and sends no second request", d111$rows_kept == c111$kept && length(m111$calls) == 1L)
invisible(ogw_check_exposure("r111-exp", tok_ok, p = 5e-6, backend = BE111, where = "server_live"))
d111b <- ogw_get_exposure("r111-exp", tok_ok, p = 5e-7, backend = BE111, where = "server_live", name = "R111 other threshold", root = root111)
expect("Round 111: settings other than the checked ones are asked again, never served from an earlier check", identical(m111$calls, c("tophits 5e-08", "tophits 5e-06", "tophits 5e-07")) && d111b$source$params$pval == 5e-7)
expect("Round 111: too few instruments is reported by the check, with what to change", grepl("Fewer than 2 usable instruments", err_of(ogw_check_exposure("r111-exp", tok_ok, p = 1e-25, backend = BE111, where = "server_live"))))
nc111 <- length(m111$calls); d111c <- ogw_get_exposure("r111-exp", tok_ok, p = 5e-6, backend = BE111, where = "server_live", name = "R111 earlier check", root = root111)
expect("Round 111: going back to an earlier check (the window's history) downloads it without a new request", length(m111$calls) == nc111 && d111c$source$params$pval == 5e-6 && d111c$rows_kept == 15L)
expect("Round 111: the check gives the variance explained (sum of 2 beta^2 EAF (1 - EAF)) and the overall F, as Check and the report compute them", {
  x <- library_dataset(d111$trait, root111)$data; R2 <- sum(2 * x$beta^2 * x$eaf * (1 - x$eaf)); k <- nrow(x); N <- stats::median(x$n)
  abs(c111$r2_total - R2) < 1e-12 && abs(c111$f_all - R2 * (N - k - 1) / (k * (1 - R2))) < 1e-9 && c111$f_n == N && identical(c111$r2_from, "EAF") && is.null(c111$f_why) })
cb111 <- ogw_check_exposure("r111-bin", tok_ok, backend = BE111, where = "server_live")
expect("Round 111: for a binary exposure the check says why there is no variance explained, instead of a number", grepl("binary", cb111$f_why) && !any(c("r2_total", "f_all") %in% names(cb111)))
m111$calls <- character(); for (q in 1:7) invisible(ogw_check_exposure("r111-exp", tok_ok, p = q * 1e-9, backend = BE111, where = "server_live"))
invisible(ogw_check_exposure("r111-exp", tok_ok, p = 7e-9, backend = BE111, where = "server_live")); invisible(ogw_check_exposure("r111-exp", tok_ok, p = 2e-9, backend = BE111, where = "server_live"))
n7 <- length(m111$calls); invisible(ogw_check_exposure("r111-exp", tok_ok, p = 1e-9, backend = BE111, where = "server_live"))
expect("Round 111: the last 6 checks are kept; the oldest is dropped and asked again", n7 == 7L && length(m111$calls) == 8L)
co111 <- ogw_check_outcome("r111-out", d111$trait, tok_ok, root = root111, backend = BE111)
do111 <- ogw_get_outcome("r111-out", d111$trait, tok_ok, root = root111, backend = BE111)
expect("Round 111: the outcome check gives found, direct, proxy and missing counts, and its download reuses the lookup", co111$found == 14L && co111$direct == 12L && co111$by_proxy == 2L && co111$missing == 1L && co111$requested == 15L &&
  sum(m111$calls == "outcome") == 1L && do111$lookup$found == 14L && do111$lookup$by_proxy == 2L)
expect("Round 111: the window checks first and offers the download only for the settings that were checked", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  all(vapply(c("'ogw_check_exposure', 'ogw_check_outcome',", "ogw_check_exposure: 'ogw', ogw_check_outcome: 'ogw'", "if (ogwFresh(P) && P.check.ok) {", "if (m.sig === ogwSig(P)) { P.check =", ": 'Check instruments')", "case 'ogw_checked':", "case 'ogw_hist':", ".slice(-6); } } }", "ogwCheckBox(P) + ogwHist(P)", "overall F '"), grepl, TRUE, js, fixed = TRUE)) &&
    grepl("ogw_check_exposure = {", ap, fixed = TRUE) && grepl("ogw_check_outcome = {", ap, fixed = TRUE) })
unlink(root111, recursive = TRUE)
# Round 112: instrument record on reopening, diagnostics-only outlier detectors, CLR, MR-Clust and failed methods on Results, GRAPPLE minimum
if (nzchar(Sys.which("node"))) expect("Round 112: a pair's instrument record survives reopening the study (ties, harmonisation and allele-frequency cards), Cook's distance and Studentized residuals count as run from their diagnostics, and Results names CLR, MR-Clust and the methods that did not finish", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.S = { lives: {} }; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => 0; global.liveTick = () => 0; global.send = () => 0; global.scrNorm = (x) => x;   // Round 119: applyStudy also maps the saved genes and screens
eval(cst('PARAM_DEFAULTS') + arr('STUDY_KEYS') + arr('PAIR_CACHES') + grab('prepReset') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('inStudy') + grab('geneMap') + grab('pairsByFolder') + grab('applyStudy'));
applyStudy({ name: 'R112', dir: '/r', pairs: [{ ex: 'a', out: 'b', exName: 'A', outName: 'B', folder: 'P01', ledger: { harmonise_action: 2, ties: { server: true, tied: 4 } } }], payloads: { P01: {} } });
const led = S.pairs[0].ledger, keep = !!led && led.harmonise_action === 2 && led.ties.tied === 4;
eval(arr('DETECTORS') + grab('detInfo'));
const pay = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect' }], diagnostics: [{ method: 'cook', name: 'cook_outliers', value: 1, note: 'rs1' }, { method: 'studres', name: 'studres_outliers', value: 0, note: '' }] };
const c = detInfo(pay, 'cook'), s = detInfo(pay, 'studres'), l = detInfo(pay, 'lasso');
const det = !!c && c.n === 1 && c.ids[0] === 'rs1' && !!s && s.n === 0 && l === null;
eval(cst('esc') + cst('fxDig') + cst('fx') + cst('fp') + grab('causal') + grab('pairLevel') + grab('methodResults'));
const p2 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', ci_level: 0.95 }], failed: [{ method: 'lasso', method_name: 'MR-Lasso', msg: '0 (non-NA) cases', reason: 'its R function (MendelianRandomization::mr_lasso) stopped', remedy: 'With more instruments it usually runs.' }, { method: 'grapple', method_name: 'GRAPPLE', msg: 'sample size must be greater than 7', reason: 'it needs 8 or more variants; this pair has 7', remedy: 'To run it, get more instruments.' }],
  diagnostics: [{ method: 'clr', name: 'clr_interval', value: 1, note: '-1.014 to 1.435' }, { method: 'clr', name: 'clr_ar_interval', value: 1, note: '-1.388 to 1.722' }, { method: 'clr', name: 'clr_k_interval', value: 1, note: '-1.02 to 1.445' },
    { method: 'mrclust', name: 'mrclust_n_clusters', value: 0, note: 'clusters with at least 4 variants of probability >= 0.8; each row' }, { method: 'mrclust', name: 'mrclust_null', value: 7, note: 'rs1;rs2' }, { method: 'mrclust', name: 'mrclust_junk', value: 0, note: '' }, { method: 'mrclust', name: 'mrclust_unassigned', value: 0, note: '' }] };
const h = methodResults(p2);
const res = /95% confidence interval for the causal effect: CLR -1.014 to 1.435; Anderson-Rubin -1.388 to 1.722; K test -1.02 to 1.445/.test(h) && /No cluster was found. Null cluster 7, junk cluster 0, unassigned 0 variants. Rule: clusters with at least 4 variants of probability &gt;= 0.8./.test(h) &&
  /Did not finish/.test(h) && /MR-Lasso: its R function \(MendelianRandomization::mr_lasso\) stopped\. With more instruments it usually runs\./.test(h) && /GRAPPLE: it needs 8 or more variants; this pair has 7\. To run it, get more instruments\./.test(h) && methodResults({ estimates: [], diagnostics: [] }) === '';
console.log([keep, det, res].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  identical(o, "true true true") })
expect("Round 112: the methods whose script stopped are read from the pair folder with their messages, and the results carry them", {
  st <- tempfile(); d <- file.path(st, "03_pairs", "P01"); dir.create(file.path(d, "03_console"), recursive = TRUE)
  writeLines(c("13_grapple.R", "27_lasso.R"), file.path(d, "03_console", "failed_scripts.txt"))
  writeLines(c("=== 13_grapple.R ===", "FAILED 13_grapple.R: sample size must be greater than 7", "=== 27_lasso.R ===", "FAILED 27_lasso.R: 0 (non-NA) cases"), file.path(d, "03_console", "run_all_console.txt"))
  fl <- .pair_failed(st, "P01"); unlink(file.path(d, "03_console", "failed_scripts.txt")); none <- .pair_failed(st, "P01"); unlink(st, recursive = TRUE)
  length(fl) == 2L && identical(fl[[1]]$method, "grapple") && identical(fl[[1]]$msg, "sample size must be greater than 7") && identical(fl[[2]]$msg, "0 (non-NA) cases") &&
    is.character(fl[[2]]$method_name) && nzchar(fl[[2]]$method_name) && !length(none) && grepl("out$failed <- .pair_failed(study, pair_folder)", paste(deparse(.pair_payload_build), collapse = "\n"), fixed = TRUE) })
expect("Round 112: GRAPPLE and MVMR GRAPPLE need 8 or more variants (their normality test stops below 8) in the engine and on the Methods screen, with new adapter versions", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  ADAPTER_GRAPPLE_V11$requires$min_ivs == 8L && ADAPTER_MVGRAPPLE_V11$requires$min_ivs == 8L && identical(ADAPTER_GRAPPLE_V11$adapter_version, "1.1.1") &&
    grepl("built: true, min: 8, speed: 'seconds', short: 'GRAPPLE' }", js, fixed = TRUE) && grepl("built: true, min: 8, speed: 'seconds', short: 'MVMR GRAPPLE'", js, fixed = TRUE) })
# Round 113: Data screen threshold, proxy allele frequency, two-click button, outlier detectors, sensitivity runs, failed methods, report figures and text, run time
if (nzchar(Sys.which("node"))) expect("Round 113: the log marks a method that did not finish with a cross, only the pressed sensitivity button shows its run and its result (with the comparison and the failed methods), MR-Lasso is not an outlier detector, and the time estimate learns each method's speed on this computer and follows the running pair", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.S = { lives: {}, pairs: [], payloads: {}, sens: [] }; global.METHODS = [{ id: 'ivw_mre' }, { id: 'presso' }, { id: 'egger' }]; global.minInst = () => null; global.pairFact = () => null;
const store = {}; global.localStorage = { getItem: (k) => (k in store ? store[k] : null), setItem: (k, v) => { store[k] = String(v); } };
eval(cst('esc') + cst('fxDig') + cst('fx') + cst('mmss') + grab('vLive') + grab('causal') + grab('curPair') + grab('curPay') + cst('SENS_NAME') + grab('sensBox') + grab('sensDone') + grab('notRunText'));
// 1 the log marks a method that did not finish with a cross, on its own line and on the line that started it
S.lives.run = { open: false, t0: 0, typed: 0, lines: [{ msg: 'Method 1 of 2: GRAPPLE', t: 0, done: 1000 }, { msg: 'GRAPPLE did not finish: it needs 8 or more variants; this pair has 7 (1 of 2). To run it, get more instruments.', t: 1000, done: 2000 }, { msg: 'Method 2 of 2: MR-Egger', t: 2000, done: 3000 }, { msg: 'MR-Egger finished in 1 s (2 of 2)', t: 3000, done: 4000 }] };
const h = vLive('x', '', false, 'run'), crosses = (h.match(/\u2717/g) || []).length, checks = (h.match(/\u2713/g) || []).length;
const log = crosses === 2 && checks === 2;
// 2 only the pressed button's section shows the run; the result appears there with the comparison pointer and the failed methods
S.pairs = [{ folder: 'P01' }]; S.rp = 0; S.payloads.P01 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.151, ci_lower: -1.058, ci_upper: 1.36 }] };
S.payloads.P02 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.2, ci_lower: -0.9, ci_upper: 1.3, n_ivs_used: 7 }], failed: [{ method: 'grapple', method_name: 'GRAPPLE', reason: 'it needs 8 or more variants; this pair has 7' }] };
S.sensBusy = 'harm1'; S.lives.sens = { open: true, t0: Date.now(), typed: 0, lines: [] };
const busy = /WORKING/.test(sensBox(['harm1', 'harm2', 'harm3'])) && sensBox(['ties']) === '';
S.sensBusy = false; S.sensLast = { 'ties|P01': { kind: 'ties', ok: true, folder: 'P02', label: 'Ties: strongest variant kept' } };
const r = sensBox(['ties']), res = /Done: Ties: strongest variant kept\. IVW 0\.200 \(-0\.900 to 1\.300\) with 7 instruments, against 0\.151 \(-1\.058 to 1\.360\) in the primary analysis\./.test(r) && /Comparison table/.test(r) && /Did not finish: GRAPPLE \(it needs 8 or more variants; this pair has 7\)/.test(r) && sensBox(['harm1', 'harm2', 'harm3']) === '';
// 3 MR-Lasso is not an outlier detector
const DET = eval(arr('DETECTORS').replace('const DETECTORS = ', '').replace(/;$/, '')), det = !DET.some((d) => d[0] === 'lasso') && DET.some((d) => d[0] === 'cook');
// 4 the time estimate learns this computer's speed per method and follows the running pair
eval(grab('pairKK') + grab('pairMethods') + grab('methodBase') + cst('CAL_KEY') + grab('calLoad') + grab('calSave') + grab('calLearn') + grab('calRate') + grab('methodSecs') + grab('replayOver') + grab('estPairSecs') + grab('runTrack') + grab('runLeft'));
const p = { ex: 'a', out: 'b' }, before = estPairSecs(['ivw_mre', 'presso'], p);
calLearn({ folder: 'P09', timing: { k: 30, secs: { presso: 87, ivw_mre: 1 } } }); calLearn({ folder: 'P09', timing: { k: 30, secs: { presso: 87, ivw_mre: 1 } } });
const after = estPairSecs(['ivw_mre', 'presso'], p), learnt = Math.abs(S._cal.r.presso - 2) < 1e-9 && S._cal.seen.length === 1 && after > before && JSON.parse(store.mrs_method_speed_v1).r.presso === 2;
S.methods = ['ivw_mre', 'presso']; S.pairs = [p]; S.run = { state: 'running', i: 0, total: 1, times: [], ests: [], t0: Date.now() - 50000 };
runTrack('Method 2 of 2: MR-PRESSO'); S.run.m1t = Date.now() - 40000; const midRun = runLeft();
runTrack('Replay check: finished MR-PRESSO (2 of 2)'); const endReplay = runLeft();
const track = S.run.mk === 2 && S.run.ph === 'replay' && midRun > 0 && endReplay === 0;
console.log([log, busy, res, det, learnt, track].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  identical(o, "true true true true true true") })
expect("Round 113: the instrument P threshold belongs to the dataset: the import's clumping threshold (5e-8 when missing), an OpenGWAS download's own P, all of a declared instrument set; a threshold given by the caller wins, and none from the screen means none", {
  lib_pthr(list(facts = list(independent = "clump", clump_p = "5e-6"))) == 5e-6 && lib_pthr(list(facts = list(independent = "clump"))) == 5e-8 && lib_pthr(list(facts = list(independent = "clump", clump_pop = "EUR"))) == 5e-8 &&
    lib_pthr(list(facts = list(independent = "yes"), source = list(type = "opengwas", params = list(pval = 5e-6)))) == 5e-6 && lib_pthr(list(facts = list(independent = "yes"))) == 1 &&
    lib_pthr(list(facts = list(independent = "clump", clump_p = 5e-6)), 1e-7) == 1e-7 && is.null(.ui_pthr(NULL)) && is.null(.ui_pthr(NA)) && .ui_pthr("5e-8") == 5e-8 })
expect("Round 113: the screen no longer has a Data screen threshold or sends 5e-8 of its own; the import asks for the clumping threshold and checks it", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
  !grepl("f_pthr", js, fixed = TRUE) && !grepl("pthrNum", js, fixed = TRUE) && !grepl("pthr || 5e-8", js, fixed = TRUE) && grepl("id=\"f_cp\"", js, fixed = TRUE) && grepl("I.facts.clump_p = cp;", js, fixed = TRUE) &&
    !grepl("a$pthr %||% 5e-8", ap, fixed = TRUE) && grepl("pthr = inp$ledger$threshold %||% inp$ledger$mv$threshold %||% pt", ap, fixed = TRUE) && grepl("The instrument P-value threshold must be between 0 and 1", ic, fixed = TRUE) })
expect("Round 113: palindromic proxies are accepted below an allele frequency of 0.42 by default, in the download window and the engine", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  formals(ogw_get_outcome)$maf == 0.42 && formals(ogw_check_outcome)$maf == 0.42 && grepl("rsq: '0.8', maf: '0.42'", js, fixed = TRUE) && grepl("'0.42 is the cut-off TwoSampleMR uses", js, fixed = TRUE) })
expect("Round 113: a redraw asked for while the mouse button is held waits for the release, so a button pressed as a typed field reports its change still gets its click", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  grepl("if (PTR.down && Date.now() - PTR.at < 1500) { PTR.pending = true; return; }", js, fixed = TRUE) && grepl("document.addEventListener('pointerdown', function () { PTR.down = true; PTR.at = Date.now(); }, true);", js, fixed = TRUE) &&
    grepl("document.addEventListener('pointerup', ptrUp, true);", js, fixed = TRUE) })
expect("Round 113: MR-Lasso is not an outlier detector in the engine either", !("lasso" %in% names(OUTLIER_DETECTORS)) && !("lasso" %in% names(OUTLIER_FLAG_ROW)) && all(c("cook", "studres") %in% names(OUTLIER_DETECTORS)))
expect("Round 113: a sensitivity analysis (leave out, ties, harmonisation action, outliers) is kept when at least one method finished, and a run that fails names each method with its reason", {
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  !grepl("Some methods did not finish", ap, fixed = TRUE) && lengths(regmatches(ap, gregexpr("if (length(bad) && length(bad) == length(r$results)) { ev(\"sens_done\"", ap, fixed = TRUE))) == 3L &&
    grepl("no method finished. \", .failed_text(", ap, fixed = TRUE) && grepl("sprintf(\"did not finish: %s. %s\", f$reason, f$remedy)", ap, fixed = TRUE) })
expect("Round 113: a failed method gets a plain reason and what to do (8 variants for GRAPPLE, the mr_lasso limit, the F filter, a missing package, any other error)", {
  a <- method_failure_text("grapple", "sample size must be greater than 7", 7L); b <- method_failure_text("lasso", "0 (non-NA) cases"); cc <- method_failure_text("egger", "Too few variants remain after the F filter (3 needed). Lower the minimum F.", 2L)
  d <- method_failure_text("x", "there is no package called 'foo'"); e <- method_failure_text("x", "boom")
  identical(a$reason, "it needs 8 or more variants; this pair has 7") && grepl("less strict P-value threshold", a$remedy, fixed = TRUE) && grepl("mr_lasso", b$reason, fixed = TRUE) &&
    identical(cc$reason, "it needs 3 or more variants; this pair has 2") && grepl("minimum F", cc$remedy, fixed = TRUE) && grepl("Install MR Studio again", d$remedy, fixed = TRUE) && identical(e$reason, "it stopped with an error: boom") })
expect("Round 113: the run script writes each failure message at once (so the live log can give the reason), and the reason is read from it before the console exists", {
  ms <- emit_master_script(c("01_bad.R", "02_ok.R")); pd <- file.path(tempfile(), "P01"); dir.create(file.path(pd, "03_console"), recursive = TRUE); dir.create(file.path(pd, "01_data"))
  writeLines("13_grapple.R\tsample size must be greater than 7", file.path(pd, "03_console", "failed_messages.txt")); utils::write.csv(data.frame(variant_id = paste0("rs", 1:7), mr_keep = TRUE), file.path(pd, "01_data", "analysis_data_grapple.csv"), row.names = FALSE)
  fi <- .fail_info(pd, "grapple"); unlink(dirname(pd), recursive = TRUE)
  grepl("failed_messages.txt", ms, fixed = TRUE) && grepl("c(\"failed_scripts.txt\", \"failed_messages.txt\")", ms, fixed = TRUE) && identical(fi$msg, "sample size must be greater than 7") && identical(fi$reason, "it needs 8 or more variants; this pair has 7") })
expect("Round 113: each method's time on this computer is measured once after the run (a later touch of a file changes nothing) for the time estimate; a method after a failed one has none", {
  pd <- file.path(tempfile(), "P01"); for (d in c("02_scripts", "04_tables", "01_data")) dir.create(file.path(pd, d), recursive = TRUE)
  for (f in c("00_run_all.R", "01_ivw_mre.R", "02_grapple.R", "03_presso.R")) writeLines("x", file.path(pd, "02_scripts", f))
  utils::write.csv(data.frame(variant_id = paste0("rs", 1:9), mr_keep = c(rep(TRUE, 8), FALSE)), file.path(pd, "01_data", "analysis_data_ivw_mre.csv"), row.names = FALSE)
  for (m in c("ivw_mre", "presso")) writeLines("x", file.path(pd, "04_tables", paste0(m, "_estimates.csv")))
  t0 <- as.POSIXct("2026-12-06 10:00:00"); Sys.setFileTime(file.path(pd, "02_scripts", "00_run_all.R"), t0); Sys.setFileTime(file.path(pd, "04_tables", "ivw_mre_estimates.csv"), t0 + 2); Sys.setFileTime(file.path(pd, "04_tables", "presso_estimates.csv"), t0 + 90)
  .pair_timing_save(pd); tm <- .pair_timing(pd); Sys.setFileTime(file.path(pd, "04_tables", "ivw_mre_estimates.csv"), t0 + 60); tm2 <- .pair_timing(pd); unlink(dirname(pd), recursive = TRUE)
  tm$k == 8L && identical(tm$secs$ivw_mre, 2) && is.null(tm$secs$presso) && is.null(tm$secs$grapple) && identical(tm2, tm) })
expect("Round 113: the forest axis follows the bulk of the intervals, cuts the very wide ones with an arrow (named in the caption), and leaves room for the longest name", {
  e <- data.frame(estimate = c(0.15, -0.6, -1.3, 0.1, 0.16, 0.08, -0.53, 0.09), ci_lower = c(-1.06, -7.7, -11.5, -1.2, -1.09, -1.2, -2.05, -1.69), ci_upper = c(1.36, 6.5, 8.9, 1.4, 1.41, 1.36, 0.99, 1.88), ratio = FALSE); ax <- .forest_axis(e)
  ce <- data.frame(method = c("ivw_mre", "egger", "egger_simex", "wm", "maxlik", "cml", "pwm", "smed"), estimate = e$estimate, ci_lower = e$ci_lower, ci_upper = e$ci_upper)
  b <- paste(deparse(.draw_forest), collapse = " ")
  all(ax$cut_lo == (seq_len(8) %in% 2:3)) && all(ax$cut_hi == (seq_len(8) %in% 2:3)) && ax$lim[1] <= -2.05 && ax$lim[2] >= 1.88 && grepl("MR-Egger", .forest_cut_txt(ce), fixed = TRUE) &&
    identical(.forest_cut_txt(ce[c(1, 4:8), ]), "") && grepl("graphics::par(\"csi\") * (graphics::par(\"mgp\")[2] + 1)", b, fixed = TRUE) && grepl("graphics::arrows(", b, fixed = TRUE) })
expect("Round 113: the scatter legend moves below the plot when there are more than 4 lines, the leave-one-out plot uses odds ratios on an odds-ratio axis, and the redrawn figures have readable text", {
  b <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); k <- b
  .scatter_legend_mm(4) == 0 && .scatter_legend_mm(29) > 0 && .scatter_legend_nc(29) == 3L && grepl("if (ratio) {", b, fixed = TRUE) && grepl("log = if (ratio) \"x\" else \"\"", b, fixed = TRUE) && grepl("max(9, 11 * f * .KN_TXT)", k, fixed = TRUE) })
expect("Round 113: a method without a P value says so (not P = NA), ConMix's interval reaching its estimate is flagged, and failed methods are not described as computed", {
  r <- list(estimate = -0.506, ci_lower = -2.46, ci_upper = 2.66, ci_level = 0.95, p = NA_real_, p_resolution = NA_real_); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  ce <- data.frame(method = "conmix", estimate = 0.084, ci_lower = 0.084, ci_upper = 4.19); pay <- list(diagnostics = list(list(method = "conmix", name = "conmix_grid_step", value = 0.01)))
  grepl("; no P value)", .ci_phrase(r, "beta"), fixed = TRUE) && grepl("ConMix", .conmix_note(ce, pay), fixed = TRUE) && identical(.conmix_note(transform(ce, ci_lower = -2), pay), "") &&
    grepl("used <- setdiff(used, Reduce(intersect, fid))", rc, fixed = TRUE) && grepl("did not finish and %s not part of the results", rc, fixed = TRUE) })
# Round 114: speed memory that survives a restart, sensitivity live boxes, each card's own result, figure axis titles
expect("Round 114: the method speeds are kept by the engine in the settings folder: read back as written, bad names or values dropped, at most 300 seen runs, and a missing or broken file gives an empty memory", {
  old <- Sys.getenv("MRGUI_CONFIG_DIR", NA); cd <- tempfile("cfg114"); Sys.setenv(MRGUI_CONFIG_DIR = cd); on.exit(if (is.na(old)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = old), add = TRUE)
  e0 <- speed_read(); speed_write(list(presso = 2, ivw_mre = 0.5, `bad/name` = 1, huge = 999, none = NA), as.list(paste0("k", 1:305)))
  x <- speed_read(); ok <- identical(sort(names(x$r)), c("ivw_mre", "presso")) && x$r$presso == 2 && length(x$seen) == 300L && x$seen[300] == "k305" && file.exists(file.path(cd, "method_speed.json"))
  writeLines("{not json", file.path(cd, "method_speed.json")); e1 <- speed_read(); unlink(cd, recursive = TRUE)
  ok && !length(e0$r) && !length(e0$seen) && !length(e1$r) })
expect("Round 114: the engine sends the saved speeds when the window starts and saves them on request; the outlier message names the detectors that exist; the radial plot's axis title has no bar characters", {
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); oc <- paste(readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE), collapse = "\n")
  grepl("speed = tryCatch(speed_read(), error = function(e) NULL)", ap, fixed = TRUE) && grepl("speed_save = tryCatch(speed_write(a$r, a$seen), error = function(e) NULL)", ap, fixed = TRUE) &&
    grepl("radial MR-Egger, Cook's distance or Studentized residuals on the Methods screen", ap, fixed = TRUE) && !grepl("or MR-Lasso on the Methods", ap, fixed = TRUE) &&
    grepl("absolute exposure effect / SE of the outcome effect", oc, fixed = TRUE) && !grepl("|beta exposure|", oc, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 114: a new run opens a fresh live box and draws it at once (never the finished box of the run before); the sensitivity box is the whole scrollable log; each card keeps its own last result for the pair on screen; the speeds come back from the engine and are sent to it when they change", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.S = { lives: {}, _pin: {}, _top: {}, pairs: [{ folder: 'P01' }], rp: 0, payloads: {}, sens: [] }; let renders = 0, sent = [];
global.render = () => { renders++; }; global.setTimeout = (fn) => { if (fn === global.render) fn(); return 0; }; global.clearTimeout = () => {}; global.document = { getElementById: () => null };
global.Shiny = { setInputValue: (k, v) => { sent.push(v); } }; global.localStorage = { getItem: () => null, setItem: () => {} };
eval([arr('LIVE_START'), cst('LIVE_GROUP').replace(/\r?\n/g, ' '), grab('liveOpen'), grab('liveTick'), grab('liveFollow'), cst('mmss'), cst('esc'), cst('fxDig') + cst('fx'), grab('vLive'), grab('causal'), grab('curPair'), grab('curPay'), cst('SENS_NAME'), grab('sensBox'), grab('sensDone') + cst('SENS_WHY') + grab('notRunText'), cst('send'), cst('CAL_KEY'), grab('calLoad'), grab('calSave'), grab('calInit')].join('\n').replace(/(^|\n)const /g, '$1var '));
// 1 fresh box, drawn at once
S.lives.sens = { open: false, t0: 0, end: 1000, typed: 0, lines: [{ msg: 'Replay check: finished Simple mode (32 of 32)', t: 0, done: 1000 }] };
S.sensBusy = 'harm1'; send('run_harm', {}); const fresh = S.lives.sens.open === true && S.lives.sens.lines.length === 0 && renders === 1 && sent[0].t === 'run_harm';
const box = sensBox(['harm1', 'harm3']), scroll = /WORKING/.test(box) && /max-height:420px;overflow-y:auto/.test(box) && !/32 of 32/.test(box);
// 2 each card keeps its own result for the pair on screen
S.payloads.P05 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.153, ci_lower: -1.08, ci_upper: 1.386, n_ivs_used: 7 }] };
S.payloads.P06 = { estimates: [{ method: 'ivw_mre', estimand: 'causal_effect', estimate: 0.151, ci_lower: -1.058, ci_upper: 1.36, n_ivs_used: 7 }] };
S.sensLast = { 'ties|P01': { kind: 'ties', ok: true, folder: 'P05', label: 'VitD [ties: strongest]', not_run: [{ method: 'presso', name: 'MR-PRESSO', why: 'detector' }] }, 'harm1|P01': { kind: 'harm1', ok: true, folder: 'P06', label: 'VitD [harmonisation: action 1]' }, 'harm3|P09': { kind: 'harm3', ok: true, folder: 'P06', label: 'other pair' } };
S.sensBusy = 'harm3'; const busyHarm = /WORKING/.test(sensBox(['harm1', 'harm3'])), tiesKept = /Done: VitD \[ties: strongest\]/.test(sensBox(['ties'])) && /Not rerun in this set: MR-PRESSO \(outlier detector/.test(sensBox(['ties']));
S.sensBusy = false; const hb = sensBox(['harm1', 'harm3']), own = /action 1\]/.test(hb) && !/other pair/.test(hb) && !/not repeated/.test(hb);
// 3 the speeds from the engine are used and saved back
S._cal = null; calInit({ r: { presso: 2.5, bad: -1 }, seen: ['a|1|2'] }); const seeded = S._cal.r.presso === 2.5 && !S._cal.r.bad && S._cal.seen[0] === 'a|1|2';
sent = []; calSave(); const saved = sent.length === 1 && sent[0].t === 'speed_save' && sent[0].r.presso === 2.5 && sent[0].seen[0] === 'a|1|2';
console.log([fresh, scroll, busyHarm, tiesKept, own, seeded, saved].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  if (!identical(o, "true true true true true true true")) message(o)
  identical(o, "true true true true true true true") })
# ---- Round 115: removing studies and datasets (10 seconds to undo), projects as folders, moving studies ----------------------
local({
  old <- Sys.getenv("MRGUI_CONFIG_DIR", NA); Sys.setenv(MRGUI_CONFIG_DIR = tempfile("cfg115")); on.exit(if (is.na(old)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = old), add = TRUE)
  r <- file.path(tempfile("st115-"), "MR Studio"); dir.create(r, recursive = TRUE)
  trashed <- character(); assign("move_to_trash", function(path) { trashed <<- c(trashed, basename(path)); unlink(path, recursive = TRUE); invisible(TRUE) }, envir = globalenv())
  on.exit(rm("move_to_trash", envir = globalenv()), add = TRUE)
  for (n in c("Alpha", "Beta")) { h <- studio_new(n, root = r); DBI::dbDisconnect(h$con) }
  pj <- project_create("Thesis", root = r)
  h <- studio_new("Gamma", root = r, project = "Thesis"); DBI::dbDisconnect(h$con)
  expect("R115 projects: a project is a marked folder and its studies are listed as Project/Study",
    identical(pj, "Thesis") && identical(projects_list(r), "Thesis") && setequal(studies_list(r), c("Alpha", "Beta", "Thesis/Gamma")) && file.exists(file.path(r, "Thesis", PROJECT_MARK)))
  ov <- studies_overview(r); g <- Find(function(x) identical(x$name, "Thesis/Gamma"), ov)
  expect("R115 overview: each study has its project, title, creation time and facts",
    identical(g$project, "Thesis") && identical(g$title, "Gamma") && is.numeric(g$created) && abs(g$created - as.numeric(Sys.time())) < 120 && identical(g$facts$kind, "basic") && file.exists(file.path(r, "Thesis", "Gamma", ".engine", "created.txt")))
  expect("R115 names: paths outside the studies folder are refused",
    !is.na(err_of(study_dir_of("../x", r))) && !is.na(err_of(study_dir_of("A/B/C", r))) && !is.na(err_of(study_dir_of("Nope/Alpha", r))) && !is.na(err_of(rm_path("library", "../x", r))) && !is.na(err_of(project_create("Data library", root = r))))
  nid <- study_move("Alpha", "Thesis", root = r)
  expect("R115 move: a study moves into a project and back, and a name clash is refused",
    identical(nid, "Thesis/Alpha") && dir.exists(file.path(r, "Thesis", "Alpha")) && identical(study_move("Thesis/Alpha", "", root = r), "Alpha") &&
      { h <- studio_new("Beta", root = r, project = "Thesis"); DBI::dbDisconnect(h$con); !is.na(err_of(study_move("Beta", "Thesis", root = r))) })
  expect("R115 project delete: refused while it holds studies, done when empty",
    !is.na(err_of(project_delete("Thesis", root = r))) && { pe <- project_create("Empty", root = r); project_delete(pe, root = r); !("Empty" %in% projects_list(r)) && "Empty" %in% trashed })
  tok <- remove_start("studies", c("Alpha", "Thesis/Gamma"), delete = TRUE, root = r)
  hid <- studies_list(r, hidden = TRUE); vis <- studies_list(r)
  expect("R115 remove: the studies leave the list at once (not counted as kept while they wait for the Trash); Undo brings them back and nothing is moved",
    !length(hid) && identical(hidden_counts(r)$studies, 0L) && setequal(hidden_read("studies", r), c("Alpha", "Thesis/Gamma")) && !("Alpha" %in% vis) && !("Thesis/Gamma" %in% vis) && isTRUE(remove_undo(tok)) && "Alpha" %in% studies_list(r) && !length(trashed[trashed != "Empty"]) && is.null(remove_commit(tok)))
  tok <- remove_start("studies", c("Alpha", "Thesis/Gamma"), delete = TRUE, root = r); res <- remove_commit(tok)
  expect("R115 remove: after the wait the folders go to the Trash and the hidden list is cleared",
    setequal(unlist(res$done), c("Alpha", "Thesis/Gamma")) && !dir.exists(file.path(r, "Alpha")) && !dir.exists(file.path(r, "Thesis", "Gamma")) && !length(hidden_read("studies", r)) && !isTRUE(remove_undo(tok)))
  tok <- remove_start("studies", "Beta", delete = FALSE, root = r); res <- remove_commit(tok)
  expect("R115 remove from MR Studio only: the folder stays and the study can be brought back",
    dir.exists(file.path(r, "Beta")) && identical(studies_list(r, hidden = TRUE), "Beta") && identical(hidden_counts(r)$studies, 1L) && { hidden_drop("studies", "Beta", r); "Beta" %in% studies_list(r) })
  ld <- file.path(library_dir(r), "LDL"); dir.create(ld, recursive = TRUE); writeLines('{"trait":"LDL","role":"exposure"}', file.path(ld, "recipe.json"))
  pv <- remove_preview("library", "LDL", root = r); tok <- remove_start("library", "LDL", root = r)
  expect("R115 library: a dataset is previewed with its size, hidden from the list, and listed again after Undo",
    identical(pv[[1]]$name, "LDL") && pv[[1]]$files == 1L && !length(library_list(r)) && length(library_list(r, hidden = TRUE)) == 1L && length(library_list(r, hidden = NA)) == 1L && isTRUE(remove_undo(tok)) && length(library_list(r)) == 1L)
  expect("R115 trash: move_to_trash in studio_core uses the Trash, the Recycle Bin or gio, and never unlink",
    { L <- readLines(file.path(args_dir, "studio_core.R"), warn = FALSE); i <- grep("^move_to_trash <- function", L); j <- i + which(L[(i + 1):length(L)] == "}")[1]; b <- paste(L[i:j], collapse = "\n"); grepl("SendToRecycleBin", b, fixed = TRUE) && grepl("/usr/bin/trash", b, fixed = TRUE) && grepl("gio", b, fixed = TRUE) && !grepl("unlink", b, fixed = TRUE) })
})
expect("R115 wiring: the engine actions, the hidden list in library_list, the Windows drag and drop switch, and the Undo bar", {
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); ms <- paste(readLines(file.path(args_dir, "..", "shell", "src", "main.rs"), warn = FALSE), collapse = "\n")
  css <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE), collapse = "\n")
  all(vapply(c("remove_preview = ", "remove_items = ", "remove_undo = { ok <- remove_undo(a$token);", "hidden_list = ", "unhide_items = ", "project_new = ", "project_rename = ", "project_delete = ", "study_move = ", "remove_commit_all()", "RM_UNDO_S + 0.5", "name <- study_id(h$dir)", "studio_new(nm, project = pj)"), function(x) grepl(x, ap, fixed = TRUE), logical(1))) &&
    grepl(".disable_drag_drop_handler()", ms, fixed = TRUE) && grepl("@keyframes mrsToast", css, fixed = TRUE) && grepl(".drop-on{", css, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("R115 screen: search, filters and sorting of the studies; the remove window starts on Remove from MR Studio with Cancel focused; the Trash choice says what goes; a running study blocks it; a renamed project stays selected", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1); };
const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };
global.navigator = { userAgent: 'Mac' }; global.render = () => {};
eval([arr('KINDS'), cst('KIND_SHORT'), cst('esc'), cst('CHK'), grab('stTitle'), grab('kindShort'), grab('fmtDay'), grab('fmtBytes'), grab('binName'), grab('plural'), grab('stFacts'), grab('stDays'), grab('stShown'), grab('picked'), grab('vRemove'), grab('onLists'), grab('stClosed'), grab('onStudiesInfo')].join('\n').replace(/^const /gm, 'var '));
const now = Date.now() / 1000, st = (name, project, kind, ex, out, days, status) => ({ name: name, project: project, status: status || 'DRAFT', mtime: now - days * 86400, created: now - days * 86400, pairs: 1, methods: 2, when: 'today', facts: { kind: kind, exposures: [ex], outcomes: [out] } });
global.S = { studies: [st('Thesis/LDL on CAD', 'Thesis', 'basic', 'LDL cholesterol', 'CAD', 40), st('Thesis/Lipids', 'Thesis', 'multi', 'HDL cholesterol', 'CAD', 3), st('Quick', '', 'basic', 'BMI', 'Stroke', 400)],
  sq: '', sf: 'all', sk: 'all', sx: '', so: '', sd: 'any', ss: 'changed', sp: '', pick: { studies: { 'Gone': true, 'Quick': true }, library: {} }, projects: ['Thesis'], lib: [], hidN: {}, parked: {} };
const names = () => stShown().map((x) => x.name).join(',');
const order = names() === 'Thesis/Lipids,Thesis/LDL on CAD,Quick';
S.sq = 'ldl cad'; const search = names() === 'Thesis/LDL on CAD'; S.sq = '';
S.sk = 'multi'; const kind = names() === 'Thesis/Lipids'; S.sk = 'all';
S.sd = '30'; const recent = names() === 'Thesis/Lipids'; S.sd = 'older'; const older = names() === 'Quick'; S.sd = 'any';
S.sp = '~'; const noProj = names() === 'Quick'; S.sp = 'Thesis'; S.ss = 'name'; const proj = names() === 'Thesis/LDL on CAD,Thesis/Lipids'; S.sp = ''; S.ss = 'changed';
S.rm = { kind: 'studies', names: ['Quick', 'Thesis/Lipids'], items: [{ name: 'Quick', bytes: 2048, files: 3, packages: 1 }, { name: 'Thesis/Lipids', bytes: 1024, files: 2, packages: 0 }], mode: 'app' };
const w1 = vRemove(), safe = /id="rm_cancel" data-focus="1"/.test(w1) && /aria-checked="true" data-a="rm_mode" data-v="app"/.test(w1) && /Remove 2 studies from MR Studio/.test(w1) && /background:var\(--accent\)/.test(w1.slice(w1.indexOf('data-a="rm_go"'))) && !/What this will do/.test(w1) && /10 seconds to undo/.test(w1);
S.rm.mode = 'trash'; const w2 = vRemove(), trash = /What this will do/.test(w2) && /3 KB in 5 files/.test(w2) && /go to the Trash/.test(w2) && /Move 2 folders to the Trash/.test(w2) && /background:var\(--warn\)/.test(w2.slice(w2.indexOf('data-a="rm_go"')));
S.rm.items[0].running = true; const block = / disabled/.test(vRemove().slice(vRemove().indexOf('data-a="rm_go"') - 2)) && /is running/.test(vRemove()); S.rm = null;
onLists({ studies: S.studies, projects: ['Thesis'] }); const pruned = !S.pick.studies.Gone && S.pick.studies.Quick === true;
S.sp = 'Thesis'; onLists({ studies: S.studies, projects: ['Thesis 2026'], info: { renamed: 'Thesis', project: 'Thesis 2026' } }); onStudiesInfo({ renamed: 'Thesis', project: 'Thesis 2026' }); const renamed = S.sp === 'Thesis 2026';
console.log([order, search, kind, recent, older, noProj, proj, safe, trash, block, pruned, renamed].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  ok <- identical(o, paste(rep("true", 12), collapse = " ")); if (!ok) message(o); ok })
# Round 116: overlap between exposure studies, the correlation from complete GWAS, the validator, planned methods hidden
expect("Round 116: the null-variant correlation is corrected for the selection on P > 0.5, matches variants by rsID with swapped alleles, and needs complete data", {
  set.seed(116); n <- 60000; z1 <- rnorm(n); z2 <- 0.3 * z1 + sqrt(1 - 0.09) * rnorm(n)
  mk <- function(z) data.frame(snp = paste0("rs", 1:n), chr = rep(1:22, length.out = n), pos = 1:n, ea = "A", oa = "G", beta = z * 0.01, se = 0.01, stringsAsFactors = FALSE)
  d2 <- mk(z2); d2$ea[1:500] <- "G"; d2$oa[1:500] <- "A"; d2$beta[1:500] <- -d2$beta[1:500]
  r <- mv_corr_nullz(mk(z1), d2)
  abs(r$r - 0.3) < 0.1 && r$r_raw < 0.1 && r$se > 0 && r$se < 0.1 && r$n > 10000 && grepl("at least 10,000", err_of(mv_corr_nullz(mk(z1)[1:5000, ], d2[1:5000, ]))) })
h116 <- studio_new("R116 overlap")
expect("Round 116: each pair of exposures gets one answer; different cohorts give 0, a value typed before is kept as entered by hand, an invalid matrix stops the run", {
  mv_overlap_set(h116, "lib:B", "lib:A", "none"); mv_overlap_set(h116, "lib:A", "lib:C", "some")
  p <- mv_corr_params(h116, c("lib:A", "lib:B", "lib:C"), list(mv_r_1_3 = 0.5, mv_r_2_3 = 0.2)); src <- attr(p, "mv_r_source")
  ov <- mv_overlap_get(h116); ov[["lib:A & lib:C"]]$r <- 0.95; ov[["lib:A & lib:C"]]$r_source <- "LD score regression cross-trait intercept"; ui_state_set(h116$con, "mv_overlap", ov)
  p2 <- mv_corr_params(h116, c("lib:A", "lib:C"), list())
  identical(sort(names(ov)), c("lib:A & lib:B", "lib:A & lib:C")) && p$mv_r_1_2 == 0 && p$mv_r_1_3 == 0.5 && grepl("1-2: different cohorts, 0", src, fixed = TRUE) && grepl("1-3: entered by hand", src, fixed = TRUE) &&
    p2$mv_r_1_2 == 0.95 && grepl("intercept", attr(p2, "mv_r_source")) &&
    grepl("not positive definite", err_of(mv_corr_params(h116, c("lib:A", "lib:B", "lib:C"), list(mv_r_2_3 = -0.9)))) &&
    grepl("missing", err_of(mv_overlap_set(h116, "lib:A", "lib:A", "none"))) && grepl("Choose one of", err_of(mv_overlap_set(h116, "lib:A", "lib:B", "unknown"))) &&
    file.exists(file.path(h116$dir, "01_study_plan", "exposure_overlap.json")) && length(mv_overlap_pairs(c("a", "b", "c", "d", "e"))) == 10L })
expect("Round 116: the methods text says how the correlations were obtained", {
  grepl("cross-trait intercept", .mv_cov_text(list(mv_r_1_2 = 0.2, mv_r_source = "1-2: LD score regression cross-trait intercept"), c("A", "B"))) &&
    grepl("entered by the analyst", .mv_cov_text(list(mv_r_1_2 = 0.2, mv_r_source = "1-2: entered by hand"), c("A", "B"))) && grepl("zero covariance", .mv_cov_text(list(), c("A", "B"))) })
expect("Round 116: the dataset validator passes a clean dataset and blocks impossible P values, identical alleles and odds ratios stored as effects; repeats are for review", {
  set.seed(7); n <- 2000; f <- runif(n, 0.05, 0.95); se <- 1 / sqrt(2 * f * (1 - f) * 5e4); b <- rnorm(n, 0, se)
  d <- data.frame(snp = paste0("rs", 1:n), chr = rep(1:22, length.out = n), pos = 1:n, ea = "A", oa = "G", beta = b, se = se, p = 2 * pnorm(-abs(b / se)), eaf = f, n = 5e4, stringsAsFactors = FALSE)
  v0 <- dataset_validate(d, list(kind = "continuous", unit = "SD"))
  d2 <- d; d2$p[1:300] <- 3; d2$oa[1:5] <- "A"; d2$snp[10] <- "rs1"; v2 <- dataset_validate(d2, list(kind = "continuous", unit = "SD"))
  d3 <- d; d3$beta <- exp(d$beta); v3 <- dataset_validate(d3, list(kind = "binary"))
  !nrow(v0) && all(c("A4", "A5", "B11") %in% v2$code) && "BLOCK" %in% v2$level[v2$code == "B11"] && "REVIEW" %in% v2$level[v2$code == "A4"] && any(v3$level == "BLOCK" & grepl("near 1", v3$found)) &&
    identical(dataset_validate(d[0, ], list())$code, "A2") })
expect("Round 116: the study validator blocks the same GWAS as exposure and outcome and unanswered pairs of exposures, and writes the summary file", {
  v <- study_validate(h116, list(list(ex = "lib:Zz", out = "lib:Zz"), list(ex = c("lib:Za", "lib:Zb"), out = "lib:Zc")))
  any(v$code == "G27" & v$level == "BLOCK") && any(v$code == "G30" & v$level == "BLOCK" & grepl("Za and Zb", v$found)) &&
    file.exists(file.path(h116$dir, "02_datasets", "validation_summary.csv")) && v$level[1] == "BLOCK" })
if (nzchar(Sys.which("node"))) expect("Round 116: the Check screen needs an answer for every pair of exposures, a typed value from an older study counts until it is calculated, and planned methods and kinds are not shown", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
global.S = { pairs: [{ mv: true, ex: ['lib:a', 'lib:b', 'lib:c'], out: 'lib:y' }], params: {}, cat: { exposures: [] } };
eval(grab('mvoName') + grab('mvoPairs') + grab('mvoHand') + grab('mvoState') + grab('mvoReady'));
const three = mvoPairs().length === 3, none = !mvoReady();
S.mvov = { 'lib:a & lib:b': { answer: 'none' }, 'lib:a & lib:c': { answer: 'none' }, 'lib:b & lib:c': { answer: 'some' } };
const waits = !mvoReady(); S.params = { mv_r_2_3: 0.3 }; const hand = mvoReady();
S.params = {}; S.mvov['lib:b & lib:c'].r = 0.12; const calc = mvoReady();
const planned = /PLANNED_METHODS = METHODS\.filter\(\(m\) => m\.plan\)/.test(src) && /if \(METHODS\[i\]\.plan\) METHODS\.splice\(i, 1\)/.test(src) && /KINDS\.filter\(\(k\) => k\[4\]\)\.map/.test(src);
const gate = /case 'c_next': if \(!mvoReady\(\)\)/.test(src) && /!\/\^mv_r_\\d_\\d\$\/\.test\(k\)/.test(src);
console.log([three, none, waits, hand, calc, planned, gate].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " "); unlink(f)
  ok <- identical(o, paste(rep("true", 7), collapse = " ")); if (!ok) message(o); ok })
local({ d <- data.frame(snp = paste0("rs", 1:6), beta = c(0.5, 0.6, 0.7, 0.1, 0.2, 0.05), se = c(0.015, 0.01, 0.012, 0.01, 0.02, 0.01), p = c(1e-200, 1e-200, 1e-200, 1e-22, 1e-23, 5.7e-7))
  a <- values_check(d); w <- d; w$p <- c(0.5, 0.6, 0.7, 0.8, 0.9, 0.4); w$beta[1] <- 0.9; w$se[1] <- 0.02; b <- values_check(w)
  expect("Round 116 (I-35): P values at the OpenGWAS floor of 1e-200 and z beyond the double range agree with the effect and SE; wrong P columns are still refused",
         !length(a$block) && !length(a$review) && length(b$block) == 1L && grepl("do not match the stated P", b$block) && grepl("about 1e-", b$block) &&
         grepl('paste0("rules-5;", sig)', paste(deparse(dataset_validate_cached), collapse = "\n"), fixed = TRUE)) })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-33, I-34): the Check panel names what still stops the methods step, and the covariance card points to the overlap answers instead of Customise", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
global.S = { pairs: [{ mv: true, ex: ['lib:a', 'lib:b'], out: 'lib:y' }], params: {}, cat: { exposures: [] }, factErr: [], valid: { rows: [] } };
eval(grab('mvoName') + grab('mvoPairs') + grab('mvoHand') + grab('mvoState') + grab('mvoReady') + grab('valRows') + grab('checkGate'));
const ask = /^Before the methods: answer the sample overlap/.test(checkGate());
S.valid.rows = [{ level: 'BLOCK' }]; const both = /BLOCK in Data validation, and answer the sample overlap/.test(checkGate());
S.valid.rows = []; S.mvov = { 'lib:a & lib:b': { answer: 'none' } }; const free = /^Nothing is blocked/.test(checkGate());
const card = !/set them in Customise/.test(src) && /btn\('mvo_goto', 'Change the overlap answers'\)/.test(src) && /case 'mvo_goto': S\.mvoOpen = true;/.test(src);
console.log([ask, both, free, card].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, paste(rep("true", 4), collapse = " ")); if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-39, I-40): Methods says the data are not checked yet; preparation results stay with their study", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const line = (p) => src.split('\n').find((l) => l.startsWith(p)) + '\n';
global.S = { facts: null, factErr: [], parked: {} };
eval(grab('notChecked') + grab('methodState') + grab('methodState0') + 'const DET_IDS = [];' + grab('prepReset') + grab('handle') + line('const PREP_EVS') + line('const sidNow').replace('const ', 'global.sidNow = ').replace('sidNow = () =>', '() =>'));
const ms = methodState({ id: 'egger', built: true, min: 3 }); const locked = ms.st === 'locked' && /not checked yet/.test(ms.why);
const panel = /'Not checked yet' : 'What the engine found for '/.test(src) && /nc \? '' : '<div style="font-size:12px;color:var\(--mute\);padding:12px;border-radius:12px;background:var\(--panel2\)">Rough guide to the run time/.test(src) && /nc \? '\u2026' : fc\.some/.test(src);
S.study = { name: 'B' }; S.parked = { A: { mvBusy: true, facts: [1] } }; S.revNote = ['x'];
const r = handle({ t: 'mv_ready', sid: 'A', rows: [{ ok: true, note: 'reused' }] }); const dropped = r === undefined && S.revNote.length === 1 && S.parked.A.mvBusy === false && S.parked.A.facts === null;
S.facts = [1]; S.factErr = ['e']; S.revFailed = [1]; S.revBusy = true; prepReset(); const reset = S.facts === null && !S.factErr.length && !S.revFailed.length && !S.revNote.length && !S.revBusy;
const wired = /function freshSettings\(\) \{ prepReset\(\);/.test(src) && /if \(!S\.study \|\| S\.study\.name !== m\.name\) prepReset\(\);/.test(src) && /'factErr', 'revErr', 'revNote', 'revFailed', 'feas', 'oprepBusy'/.test(src) && src.includes("'bidir_prepare'].indexOf(t) >= 0 ? { sid: S.study ? S.study.name : '' } : {}");
console.log([locked, panel, dropped, reset, wired].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ap <- readLines(file.path(args_dir, "app.R"))
  ok <- identical(o, paste(rep("true", 5), collapse = " ")) && sum(grepl("sid = a$sid", ap, fixed = TRUE)) == 6L; if (!ok) message(o); ok })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-41, I-42): the overlap window offers the LD panel and the tick, with one full stop; the outcome lookup lists only instrument datasets", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const line = (p) => src.split('\n').find((l) => l.startsWith(p)) + '\n';
global.S = {}; global.esc = (x) => String(x); global.ghost = (l, a, v) => '<button data-a="' + a + '" data-v="' + v + '">' + l + '</button>';
eval(grab('mvoLdAcc') + grab('instrLib') + line('const POPN').replace('const POPN', 'global.POPN'));
const h = mvoLdAcc('a & b', 'x is labelled Mixed: there is no LD reference for these ancestries. Choose a panel and tick "I accept this and take responsibility for it" to run LDSC.');
const offer = /data-a="mvo_pop"/.test(h) && /data-a="mvo_acc"/.test(h) && /data-a="mvo_calc"/.test(h) && mvoLdAcc('a & b', 'GenomicSEM is not installed') === '';
const stop1 = src.includes("esc(String(e.ldsc_why).replace(") && src.includes("+ '. The null-variant value is used.</div>' + mvoLdAcc(pr.k, e.ldsc_why)") && src.includes("accept: { pop: acc.pop, ok: true }");
const lst = [{ usable_as_exposure: true, facts: { scope: 'genomewide' } }, { usable_as_exposure: true, source: { type: 'opengwas_vcf' } }, { usable_as_exposure: true, source: { type: 'opengwas' } }, { usable_as_exposure: true, complete_gwas: true }, { usable_as_exposure: false }].filter(instrLib).length === 1;
const used = (src.match(/libNewest\(\(S\.lib \|\| \[\]\)\.filter\(instrLib\)\)/g) || []).length === 2;
console.log([offer, stop1, lst, used].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  lc <- readLines(file.path(args_dir, "ldsc_core.R")); ap <- readLines(file.path(args_dir, "app.R"))
  ok <- identical(o, paste(rep("true", 4), collapse = " ")) && any(grepl('"these ancestries"', lc, fixed = TRUE)) && any(grepl("mv_corr_compute(h, a$a, a$b, accept = a$accept)", ap, fixed = TRUE)); if (!ok) message(o); ok })
# ---- Round 116 (I-37): a joint set is reused by content (another exposure order, another library name) ----
local({ root <- file.path(tempfile("ogwmv37"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  set.seed(37); snps <- sprintf("rs%d", 1:30); truth <- list(`ieu-x1` = rnorm(30, 0, .05), `ieu-x2` = rnorm(30, 0, .05)); truth$`ieu-y` <- 0.3 * truth$`ieu-x1` + rnorm(30, 0, .002)
  mkx <- function(name, id, rows, sha) { dd <- file.path(library_dir(root), name); dir.create(dd)
    lib_table_write(data.frame(snp = snps[rows], ea = "A", oa = "C", eaf = .3, beta = truth[[id]][rows], se = .002, p = 1e-12 / seq_along(rows), stringsAsFactors = FALSE), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = name, usable_as_exposure = TRUE, usable_as_outcome = FALSE, facts = list(ancestry = "EUR", n = 1e5, kind = "continuous"),
      original = list(sha256 = sha), source = list(type = "opengwas", role = "exposure", id = id, params = list(pval = 5e-8))), auto_unbox = TRUE)) }
  mkx("X1", "ieu-x1", 1:15, "h1"); mkx("X2", "ieu-x2", 12:30, "h2"); mkx("X1 again", "ieu-x1", 1:15, "h1")
  dd <- file.path(library_dir(root), "Y"); dir.create(dd); lib_table_write(data.frame(snp = "rs101", ea = "A", oa = "C", beta = 0, se = 1), dd, "standardised")
  atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = "Y", usable_as_exposure = FALSE, usable_as_outcome = TRUE, facts = list(ancestry = "EUR", kind = "continuous"),
    original = list(sha256 = "hy"), source = list(type = "opengwas", role = "outcome", id = "ieu-y", params = list(proxies = TRUE, rsq = 0.8, maf_threshold = 0.3))), auto_unbox = TRUE))
  asked <- 0L; said <- character()
  bk <- list(clump = function(snps, p, r2, kb, pop, jwt) snps,
             outcome = function(q, id, proxies, rsq, maf, jwt) { asked <<- asked + 1L; i <- match(q, snps)
               data.frame(SNP = q, effect_allele.outcome = "A", other_allele.outcome = "C", eaf.outcome = .3, beta.outcome = truth[[id]][i], se.outcome = .002, pval.outcome = .01, samplesize.outcome = 1e5, stringsAsFactors = FALSE) })
  r1 <- ogw_mv_build(c("lib:X1", "lib:X2"), "lib:Y", "tok", root = root, backend = bk, panel = FALSE); n1 <- asked
  op <- options(mrstudio.say = function(m, w) said <<- c(said, m)); on.exit(options(op))
  r2 <- ogw_mv_build(c("lib:X2", "lib:X1"), "lib:Y", "tok", root = root, backend = bk, panel = FALSE)
  r3 <- ogw_mv_build(c("lib:X1 again", "lib:X2"), "lib:Y", "tok", root = root, backend = bk, panel = FALSE)
  a <- ogw_mv_input(c("lib:X1", "lib:X2"), "lib:Y", root = root)$input$data; b <- ogw_mv_input(c("lib:X2", "lib:X1"), "lib:Y", root = root)
  expect("Round 116 (I-37): a joint set is reused for the exposures in another order or under another library name, with no new lookups, and the log says reused",
         isTRUE(r2$reused) && isTRUE(r3$reused) && identical(r2$name, r1$name) && identical(r3$name, r1$name) && asked == n1 && length(list.dirs(library_dir(root), recursive = FALSE)) == 5L &&
         sum(grepl("is reused", said)) == 2L)
  expect("Round 116 (I-37): a reused set in another exposure order gives each column to the right exposure",
         isTRUE(all.equal(b$input$data$beta_x_1, a$beta_x_2)) && isTRUE(all.equal(b$input$data$beta_x_2, a$beta_x_1)) && identical(b$exposure_labels, c("X2", "X1")))
  mkx("X3", "ieu-x1", 1:15, "h3")
  expect("Round 116 (I-37): different exposure data is not matched", is.null(ogw_mv_find(c("lib:X3", "lib:X2"), "lib:Y", root = root))) })
# ---- Round 116 (I-38): names saved as "<U+00F6>" are shown with their characters; the engine starts in a UTF-8 locale ----
local({ root <- file.path(tempfile("utf38"), "MR Studio"); dd <- file.path(library_dir(root), "Stroke 38"); dir.create(dd, recursive = TRUE)
  writeLines('{"trait": "Stroke 38", "source": {"type": "opengwas", "author": "D<U+00F6>nerta<U+015F> HM", "year": 2021}}', file.path(dd, "recipe.json"))
  a1 <- library_recipe("Stroke 38", root)$source$author; a2 <- library_list(root)[[1]]$source$author
  want <- c(68L, 246L, 110L, 101L, 114L, 116L, 97L, 351L, 32L, 72L, 77L)
  mn <- readLines(file.path(args_dir, "main.R"))
  cat0 <- ogw_tidy_catalogue(data.frame(id = "x", author = "M<U+00FC>ller", stringsAsFactors = FALSE))
  expect("Round 116 (I-38): a recipe or catalogue name saved as <U+00F6> is read back with its characters, and main.R sets a UTF-8 locale before the engine is read",
         identical(utf8ToInt(a1), want) && identical(utf8ToInt(a2), want) && identical(utf8ToInt(cat0$author), c(77L, 252L, 108L, 108L, 101L, 114L)) &&
         identical(fix_uesc(list(1, NULL, "plain")), list(1, NULL, "plain")) &&
         any(grepl("Sys.setlocale(\"LC_CTYPE\", lc)", mn, fixed = TRUE)) && which(grepl("Sys.setlocale", mn))[1] < which(grepl("gate.R", mn, fixed = TRUE))[1]) })
# ---- Round 116 (I-44, I-45): a complete GWAS is refused for an outcome lookup; a recipe with "<U+00F6>" is repaired in its file ----
local({ root <- file.path(tempfile("r4445"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  dd <- file.path(library_dir(root), "LDL complete"); dir.create(dd)
  lib_table_write(data.frame(snp = c("rs1", "rs2"), ea = "A", oa = "C", beta = 0.1, se = 0.01, p = 1e-9), dd, "standardised")
  writeLines('{"trait": "LDL complete", "usable_as_exposure": true, "usable_as_outcome": true, "rows_kept": 2400000, "facts": {"scope": "genomewide"}, "source": {"type": "opengwas_vcf", "id": "ieu-a-300"}}', file.path(dd, "recipe.json"))
  called <- FALSE; bk <- list(outcome = function(...) { called <<- TRUE; data.frame() }, info = function(...) data.frame())
  e1 <- err_of(ogw_get_outcome("ieu-a-7", "LDL complete", tok_ok, root = root, backend = bk))
  d3 <- file.path(library_dir(root), "BMI imported full"); dir.create(d3); lib_table_write(data.frame(snp = "rs1", ea = "A", oa = "C", beta = 0.1, se = 0.01, p = 1e-9), d3, "standardised")
  writeLines('{"trait": "BMI imported full", "usable_as_exposure": true, "usable_as_outcome": true, "complete_gwas": true, "rows_kept": 9000000, "source": {"type": "import"}}', file.path(d3, "recipe.json"))
  e3 <- err_of(ogw_get_outcome("ieu-a-7", "BMI imported full", tok_ok, root = root, backend = bk))
  expect("Round 116 (I-44): the engine refuses a complete GWAS as the exposure of an outcome lookup, before any request, and says what to choose",
         grepl("is a complete GWAS (2,400,000 variants), not a set of instruments", e1, fixed = TRUE) && grepl("instrument download", e1) && grepl("is a complete GWAS (9,000,000 variants)", e3, fixed = TRUE) && !called)
  d2 <- file.path(library_dir(root), "Stroke 45"); dir.create(d2)
  raw <- '{"trait": "Stroke 45", "rows_kept": 123456789.125, "list1": ["a"], "empty": {}, "source": {"author": "D<U+00F6>nerta<U+015F> HM", "q": "x<U+0022>y"}}'
  writeLines(raw, file.path(d2, "recipe.json"))
  r1 <- library_recipe("Stroke 45", root); txt <- paste(readLines(file.path(d2, "recipe.json"), warn = FALSE), collapse = "")
  r2 <- jsonlite::fromJSON(file.path(d2, "recipe.json"), simplifyVector = FALSE); m1 <- file.mtime(file.path(d2, "recipe.json")); Sys.sleep(1.1); r3 <- library_recipe("Stroke 45", root)
  expect("Round 116 (I-45): a recipe saved with <U+00F6> is repaired in the file once (JSON escapes, structure and numbers as saved), and read the same afterwards",
         !grepl("<U+", txt, fixed = TRUE) && grepl("\\u00F6", txt, fixed = TRUE) && grepl("123456789.125", txt, fixed = TRUE) && grepl('"list1": ["a"]', txt, fixed = TRUE) &&
         identical(utf8ToInt(r2$source$author), c(68L, 246L, 110L, 101L, 114L, 116L, 97L, 351L, 32L, 72L, 77L)) && identical(r2$source$q, "x\"y") && identical(r1, r2) && identical(r3, r2) &&
         identical(file.mtime(file.path(d2, "recipe.json")), m1)) })
if (nzchar(Sys.which("node"))) expect("Round 116 (I-43): the Data step readiness panel names the units of the chosen exposures, not per unit", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
global.S = { ex: ['lib:a', 'lib:b', 'lib:c'] }; global.perUnit = (i) => (i === 'lib:a' ? 'per year' : 'per unit');
eval(grab('unitsNow'));
const one = unitsNow() === 'per year, unit not stated'; S.ex = []; const none = unitsNow() === 'no exposure chosen yet';
const wired = src.includes("rd('Units', esc(unitsNow()))") && src.includes("rd('Units', 'simulated')") && !src.includes('Units passport complete') && !src.includes("'as you declared'");
console.log([one, none, wired].join(' '));)---", f)
  o <- paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = " ")
  ok <- identical(o, "true true true"); if (!ok) message(o); ok })
# ---- Round 117 (I-46 to I-64) ----
local({ set.seed(117); b <- runif(30, 0.004, 0.03) * sample(c(-1, 1), 30, TRUE); se <- abs(b) / runif(30, 5.5, 14); z <- abs(b / se)
  pz <- 2 * pnorm(-z); clean <- values_check(data.frame(snp = paste0("rs", 1:30), beta = b, se = se, p = signif(pz, 2)))
  gc <- values_check(data.frame(snp = paste0("rs", 1:30), beta = b, se = se, p = 2 * pnorm(-z / 1.15)))
  sw <- values_check(data.frame(snp = paste0("rs", 1:30), beta = se, se = abs(b), p = signif(pz, 2)))
  ck <- values_check(data.frame(snp = c("rs17319721", "rs1", "rs2"), beta = c(0.0060, 0.0081, -0.0052), se = c(0.0004, 0.0006, 0.0005), p = c(1.1e-50, 4.0e-41, 2.0e-25)))
  expect("Round 117 (I-47): the P value check judges on z: clean, CKDGen-like and genomic-control P values pass (GC as REVIEW only), a swapped effect and SE is blocked",
         !length(clean$block) && !length(clean$review) && !length(ck$block) && !length(gc$block) && length(gc$review) >= 1L && any(grepl("genomic control", gc$review, fixed = TRUE)) &&
         length(sw$block) == 1L) })
expect("Round 117 (I-48): sex labels: Males and Females is sex-combined, NA and not reported are unknown, words are matched whole", {
  identical(.sex_class("Males and Females"), "both") && identical(.sex_class("Females"), "female") && identical(.sex_class("males"), "male") && identical(.sex_class("NA"), "") &&
    identical(.sex_class("Not reported"), "") && identical(.sex_class(""), "") && identical(.sex_class("combined"), "both") && identical(.sex_class(NA), "") })
expect("Round 117 (I-49): grammar_counts writes the singular after a count of 1 only, in lists too, and leaves data frames alone", {
  g <- grammar_counts(list(a = "1 variants were dropped; 2 variants were dropped; 0 variants were dropped; 11 variants were dropped.", b = list("of 1 pairs", "1 because their EAF is missing"), d = data.frame(x = "1 variants")))
  identical(g$a, "1 variant was dropped; 2 variants were dropped; 0 variants were dropped; 11 variants were dropped.") && identical(g$b[[1]], "of 1 pair") &&
    identical(g$b[[2]], "1 because its EAF is missing") && identical(g$d$x, "1 variants") })
expect("Round 117 (I-50): the MR-Egger bias text follows the overlap answer", {
  a <- i2gx_bias_text("none"); s <- i2gx_bias_text("some"); f <- i2gx_bias_text("full")
  grepl("diluted toward the null", a) && !grepl("observational", a) && grepl("diluted toward the null", s) && grepl("toward the observational association", s) && grepl("a few shared cohorts", s) &&
    grepl("share their participants", f) && identical(i2gx_bias_text(NULL), a) })
expect("Round 117 (I-56): the trait of a dataset is its source trait, never NA", {
  identical(dataset_trait(list(source = list(trait = " Body mass index "))), "Body mass index") && identical(dataset_trait(list(source = list(trait = "NA"))), "") && identical(dataset_trait(list()), "") })
expect("Round 117 (I-55): small numbers in the report keep two significant digits instead of 0.000", {
  identical(.fnum(0.0117663507), "0.012") && identical(.fnum(0.00001234), "0.000012") && identical(.fnum(0), "0.000") && identical(.fnum(NA), "NA") })
expect("Round 117 (I-61, I-62): a left-out reverse pair of a bidirectional study is named in methods, limitations and STROBE-MR; the plan is called bidirectional", {
  lo <- list(list(ex = "demo:x", out = "demo:y", exName = "eGFR", outName = "BMI", rev = TRUE, why = "eGFR -> BMI: the P values do not match. On the Data step, choose another copy of this GWAS."))
  n <- design_notes("bidir", list(), lo); n0 <- design_notes("basic", list(), list())
  any(grepl("planned as a bidirectional two-sample MR", n$methods, fixed = TRUE)) && any(grepl("(the reverse direction) was not run", n$methods, fixed = TRUE)) &&
    any(grepl("Only one direction could be analysed", n$limitations, fixed = TRUE)) && !any(grepl("On the Data step", c(n$methods, n$strobe, n$limitations), fixed = TRUE)) &&
    any(grepl("eGFR -> BMI not analysed", n$strobe, fixed = TRUE)) && !length(n0$methods) && !length(n0$limitations) &&
    grepl("Bidirectional two-sample MR (each pair of traits planned in both", paste(deparse(strobe_rows), collapse = " "), fixed = TRUE) })
expect("Round 117 (I-63): GWAS citations: empty, NA and None fields are dropped, and PubMed is not called when MRGUI_PUBMED is off", {
  old <- Sys.getenv("MRGUI_PUBMED"); Sys.setenv(MRGUI_PUBMED = "off"); on.exit(Sys.setenv(MRGUI_PUBMED = old))
  identical(.ok_txt("NA"), "") && identical(.ok_txt(NULL), "") && identical(.ok_txt("None"), "") && identical(.ok_txt(" Locke "), "Locke") && is.null(pubmed_cite("27625185")) && is.null(pubmed_cite("abc")) })
local({ d <- data.frame(beta_x = c(.1, .05, .08), se_x = c(.01, .012, .01), eaf_x = c(.3, .2, .4), n_x = 1e5)
  t3 <- f_stats_prose(instrument_f_stats(d, "sd"), 0, 3, 10); tb <- f_stats_prose(instrument_f_stats(d, "binary"), 0, 3); d$n_x <- NA; d$eaf_x <- NA; tn <- f_stats_prose(instrument_f_stats(d, "sd"), 0, 3)
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 117 (I-64): the Methods text gives instrument strength once, as one plain paragraph with the three F statistics",
         grepl("^Instrument strength was assessed with three F statistics\\. Per variant, F = \\(beta_x / se_x\\)\\^2 had a mean of 60\\.5 and a minimum of 17\\.4, with 0 of 3 variants below 10\\.", t3) &&
         grepl("Variants with a per-variant F below 10 were left out.", t3, fixed = TRUE) && grepl("The overall F of the 3 instruments together", t3, fixed = TRUE) && !grepl(": mean", t3, fixed = TRUE) &&
         grepl("^Instrument strength was assessed with the F statistic\\.", tb) && grepl("is not given, because the exposure is binary", tb, fixed = TRUE) && !grepl("overall F", tb, fixed = TRUE) &&
         grepl("could not be computed, because the exposure sample size", tn, fixed = TRUE) &&
         !grepl("Instrument strength, three F statistics:", rc, fixed = TRUE) && !grepl("The strength of the instruments was summarised", rc, fixed = TRUE) && grepl("f_stats_prose(fsx, cx$n_weak", rc, fixed = TRUE)) })
local({ pd <- tempfile("pair-"); dir.create(file.path(pd, "02_scripts"), recursive = TRUE); dir.create(file.path(pd, "01_data"))
  writeLines(c("seed <- 4242   # task seed", "simex_b <- 50", "min_f <- 10"), file.path(pd, "02_scripts", "P01_egger_simex.R"))
  utils::write.csv(data.frame(beta_x = c(.1, .05, .08, .02), se_x = c(.01, .012, .01, .01), beta_y = c(.02, .01, .015, .3), se_y = .01, mr_keep = c(TRUE, TRUE, TRUE, TRUE)), file.path(pd, "01_data", "analysis_data_egger_simex.csv"), row.names = FALSE)
  si <- simex_inputs(pd); sp <- paste(deparse(simex_plot), collapse = " ")
  expect("Round 117 (I-57): the SIMEX figure uses the analysis's seed, simulations, F filter and data, and marks the reported estimate",
         identical(si$seed, 4242L) && identical(si$B, 50L) && nrow(si$d) == 3L && is.null(simex_inputs(tempfile())) &&
         grepl("sx$coefficients[[colnames(th)[j]]]", sp, fixed = TRUE) && grepl("weights = .mrgui_simex_w", sp, fixed = TRUE) && grepl("set.seed(as.integer(seed))", sp, fixed = TRUE)) })
expect("Round 117 (I-58, I-59): the Knigge legends say what red means, the method names are plain, and the all-methods figure uses the oriented data", {
  kf <- paste(deparse(knigge_figures), collapse = " "); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl("Cochran's Q step", kf, fixed = TRUE) && grepl("Flagged (left out after Q)", kf, fixed = TRUE) && grepl("IVW after Q filtering", kf, fixed = TRUE) && grepl("MR-Egger after Q filtering", kf, fixed = TRUE) &&
    grepl('IVW.Q = "IVW after Q filtering"', kf, fixed = TRUE) && grepl("mro", rc, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 117 (I-46, I-49, I-50, I-51, I-52, I-53, I-54, I-55, I-56, I-60): screen helpers: singular after 1, the MR-Egger bias text as in R, presets, replay time, number formats, method agreement on a null estimate, trait names, left-out pairs, datasets saved on a trip are selected by their role", {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const block = (p, q) => { const i = src.indexOf(p); return src.slice(i, src.indexOf(q, i)).replace(/^const /gm, 'var '); };
eval(block('const STEIGER_WHERE = ', '\n'));
var S = {}; const isLib = (id) => String(id).indexOf('lib:') === 0, pEq = (p) => String(p), esc = (x) => String(x); let calR = {}; const MSHORT = (id) => id;
const calLoad = () => ({ r: calR }); const store = {}; var localStorage = { getItem: (k) => (k in store ? store[k] : null), setItem: (k, v) => { store[k] = String(v); } };
eval(block('const fxDig', '\n// Round 110a: a confidence') + block('const CI', 't(hi); };') + 't(hi); };\n' + block('const GC_ADJ', 'function gramCounts') + block('const PRESET_NAMES', 'function presetSet') +
  ['gramCounts', 'presetSet', 'presetText', 'replayOver', 'agreeText', 'i2gxBias', 'hetOptions', 'hetCheckTxt', 'dispNm', 'trOf', 'dispPair', 'leftOutTitle', 'pendCtx', 'pendLoad', 'pendSave', 'pendPush', 'pendAdd', 'pendApply'].map(grab).join(''));
const g1 = gramCounts('1 variants were dropped, 2 variants were dropped, 0 variants were dropped, 21 variants were dropped, of 1 pairs') === '1 variant was dropped, 2 variants were dropped, 0 variants were dropped, 21 variants were dropped, of 1 pair';
const eg = JSON.stringify(['none', 'some', 'full'].map(i2gxBias));
const pr = JSON.stringify(presetSet('multi')) === JSON.stringify(PRESET_MV) && presetSet('mediation').length === 8 && /^IVW with the direction test and leave-one-out, MR-Egger, weighted median, weighted mode and simple mode: /.test(presetText('basic')) && presetText('multi').indexOf('MVMR-IVW, MVMR-Egger and MVMR median.') === 0;
const rp = replayOver() === 6 && (calR = { _replay: 2 }, replayOver() === 12) && src.includes('here = f >= 1 ? 0 : Math.max(estR * (1 - f), estR - elR, 1)') && src.includes('replayLearn(');
const nf = fx(0.0000123) === '0.000012' && fx(123456) === '1.23e+5' && fx(1e-9) === '1.00e-9' && fx(0.25) === '0.250' && CI(-0.014, 0.013) === '-0.014 to 0.013' && CI(0.00001, 0.5) === '0.000010 to 0.500000';
const ag = agreeText(true, 3, 3) === 'all 3 methods show no clear effect (confidence interval includes 0)' && agreeText(false, 2, 3) === '2 of 3 methods agree with IVW on direction' && agreeText(false, 1, 1) === 'only one method was run';
const pay = { diagnostics: [{ name: 'cochran_q', method: 'ivw_mre', p: 0.01 }], estimates: [{ estimand: 'causal_effect', method: 'ivw_mre', exposure_id: 'x', estimate: 0.01, ci_lower: -0.1, ci_upper: 0.1 }, { estimand: 'causal_effect', method: 'egger', exposure_id: 'x', estimate: -0.02, ci_lower: -0.2, ci_upper: 0.1 }, { estimand: 'causal_effect', method: 'wm', exposure_id: 'x', estimate: 0.03, ci_lower: 0.01, ci_upper: 0.05 }] };
const het = hetOptions(pay, 'uni'), hn = het.includes('IVW shows no clear effect (its CI includes 0), so the sign is not compared; 1 of 2 robust estimates also include 0.');
S.cat = { exposures: [{ id: 'lib:A', trait: 'Body mass index' }, { id: 'lib:E', trait: 'Body mass index' }], outcomes: [{ id: 'lib:B', trait: 'Glomerular filtration rate' }] };
const d1 = dispPair({ ex: 'lib:A', out: 'lib:B', exName: 'BMI Burg BiDir', outName: 'Glo burgess test 2 bidir' }), d2 = dispPair({ ex: ['lib:A', 'lib:E'], out: 'lib:B', exName: 'BMI one (ieu-a-2) + BMI two', outName: 'x' });
const dp = d1.exName === 'Body mass index' && d1.outName === 'Glomerular filtration rate' && d2.exName === 'BMI one + BMI two';
S.factErr = ['BMI -> eGFR: blocked']; const l1 = leftOutTitle() === 'Pair left out: BMI ' + String.fromCharCode(8594) + ' eGFR'; S.factErr = ['a -> b: x', 'c -> d: y']; const lo = l1 && leftOutTitle().indexOf('2 pairs left out: ') === 0;
S = { study: { name: 'St' }, kind: 'bidir', ex: ['lib:E'], out: [], med: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:E' }, { id: 'lib:F' }], outcomes: [{ id: 'lib:O' }, { id: 'lib:F' }] } };
pendAdd('O', 'outcome', 'ex'); pendPush('s:St', 'F', 'either', 'out', true); S._stepScreen = 'library'; S.back = 'data'; S.backKey = 'ex'; pendApply();
const p1 = JSON.stringify(S.out) === '["lib:O","lib:F"]' && S.notice.msg === 'O and F were added to the outcomes.' && S.back === null && S.backKey === null && !S.pend['s:St'];
S.notice = null; pendApply(); const p2 = S.notice === null;
S = { study: { name: 'Med' }, kind: 'mediation', ex: ['lib:E'], out: ['lib:Y'], med: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:E' }, { id: 'lib:E2' }], outcomes: [{ id: 'lib:Y' }, { id: 'lib:M' }] } };
pendAdd('M', 'outcome', 'med'); pendAdd('E2', 'exposure', 'ex'); pendAdd('Z', 'exposure', 'ex'); pendApply();
const p3 = JSON.stringify(S.med) === '["lib:M"]' && JSON.stringify(S.ex) === '["lib:E"]' && /M was added to the mediators\./.test(S.notice.msg) && /E2 is listed under the exposure, but this study already has one/.test(S.notice.msg) && /Z is in your Data library, but this study cannot use it as an exposure/.test(S.notice.msg);
S = { study: { name: 'R' }, ex: [], out: [], back: null, _stepScreen: 'results', cat: { exposures: [], outcomes: [] } }; pendAdd('Q', 'outcome', null); const p4a = !S.pend;
S = { study: { name: 'K' }, kind: 'basic', ex: [], out: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:K1' }], outcomes: [] } }; pendAdd('K1', 'exposure', null);
S = { study: { name: 'K' }, kind: 'basic', ex: [], out: [], back: null, _stepScreen: 'data', cat: { exposures: [{ id: 'lib:K1' }], outcomes: [] } }; pendApply();
const p4 = p4a && JSON.stringify(S.ex) === '["lib:K1"]' && JSON.parse(store.mrs_pending_data).pend.hasOwnProperty('s:K') === false;
const wired = src.includes("if (['library', 'import', 'settings'].indexOf(screen) < 0) { S.back = null; S.backKey = null; }") && src.includes("if (S.screen === 'data' && S.study) pendApply();") &&
  src.includes("pendPush(f.k, j.name || j.trait, 'either', f.hint, true)") && src.includes("if (pendCtx()) { pendLoad(); S.fgFor[F.id] = { k: pendCtx(), hint: S.backKey || null }; pendSave(); }") && !src.includes('newFromStudy') &&
  src.includes("r.innerHTML = gramCounts(") ;
console.log(eg); console.log([g1, pr, rp, nf, ag, hn, dp, lo, p1, p2, p3, p4, wired].join(' '));)---", f)
  o <- system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE); unlink(f)
  ok <- length(o) == 2L && identical(jsonlite::fromJSON(o[1]), c(i2gx_bias_text("none"), i2gx_bias_text("some"), i2gx_bias_text("full"))) && identical(o[2], paste(rep("true", 13), collapse = " "))
  if (!ok) message(paste(o, collapse = "\n")); ok })

# ---- Round 118: I-65 to I-108 ----
r118_node <- function(code) {   # runs a node snippet with grab()/block() over studio.js; returns its stdout lines
  if (!nzchar(Sys.which("node"))) return(NULL)
  f <- tempfile(fileext = ".js"); on.exit(unlink(f))
  writeLines(c(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) throw new Error('no function ' + n); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const block = (p, q) => { const i = src.indexOf(p); return src.slice(i, src.indexOf(q, i)).replace(/^const /gm, 'var '); };
eval(block('const STEIGER_WHERE = ', '\n'));
var esc = (x) => String(x == null ? '' : x).replace(/&/g, '&amp;').replace(/</g, '&lt;'); const isLib = (id) => String(id).indexOf('lib:') === 0;)---", code), f)
  system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE)
}
js118 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
if (nzchar(Sys.which("node"))) expect("Round 118 (I-94, I-95): a deleted or invalid selection is dropped and named once; the mediator column and every column put their own selection first in the order chosen", {
  o <- r118_node(r"---(var S = { kind: 'mediation', ex: ['lib:Men'], out: ['lib:BC'], med: ['lib:BMI', 'lib:Gone'], cat: { exposures: [{ id: 'lib:Men', src: 'OpenGWAS' }, { id: 'lib:BMI', src: 'OpenGWAS' }, { id: 'lib:WHR', src: 'OpenGWAS' }], outcomes: [{ id: 'lib:BC', src: 'OpenGWAS' }] } };
eval(['medCandidates', 'pruneSel', 'selGoneNote'].map(grab).join(''));
pruneSel(); const a = S.med.join(','), g = S.selGone.join(','), note = selGoneNote();
S.kind = 'single'; S.ex = ['lib:Gone2']; pruneSel();
console.log([a, g, /Gone was removed from your selection/.test(note), S.ex.length, S.selGone.length].join(' '));)---")
  ok <- identical(o, "lib:BMI Gone true 0 2")
  ok <- ok && grepl("if (ia >= 0) return ia - ib;", js118, fixed = TRUE) && grepl("const ex = flt(S.cat.exposures, S.ex || []), out", js118, fixed = TRUE) &&
    grepl("case 'study_created': pendLoad(); if (S.pend['s:' + m.name])", js118, fixed = TRUE) && grepl("Selected: ' + esc((S[key] || [])", js118, fixed = TRUE)
  if (!ok) message(paste(o, collapse = "\n")); ok })
expect("Round 118 (I-65): the unit asked at import is kept in facts$unit (SD, a stated unit, log odds; not stated removes it; a Z-score import is per SD; a stated unit must be written)", {
  a <- import_unit_fact(list(unit_kind = "sd")); b <- import_unit_fact(list(unit_kind = "stated", unit = " years ")); cc <- import_unit_fact(list(unit_kind = "logodds"))
  d <- import_unit_fact(list(unit_kind = "none", unit = "x")); z <- import_unit_fact(list(scale = "z")); e <- err_of(import_unit_fact(list(unit_kind = "stated", unit = "")))
  identical(a$unit, "SD") && identical(b$unit, "years") && identical(cc$unit, "log odds") && is.null(d[["unit"]]) && identical(dataset_unit(list(facts = d)), "") && identical(z$unit, "SD") && grepl("Write the unit", e) &&
    grepl("field('Unit of the effect sizes'", js118, fixed = TRUE) && grepl("'Choose the unit of the effect sizes", js118, fixed = TRUE) && grepl("is not stated by its source, so this formula treats its effects as per SD", js118, fixed = TRUE) })
expect("Round 118 (I-66, I-97, I-67): validation findings carry no pair label (the dataset column has it); the Limitations name each finding once with its pairs; selected-variant files have no P threshold", {
  rv <- data.frame(level = "REVIEW", dataset = c("A -> B", "A + C -> D"), found = "A sex-specific GWAS combined with a sex-combined one.", stringsAsFactors = FALSE)
  t1 <- .val_points(rv); src <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
  identical(t1, "a sex-specific GWAS combined with a sex-combined one (A -> B; A + C -> D)") && !grepl('sprintf("%s combines a sex-specific', src, fixed = TRUE) && !grepl('sprintf("%s: not answered."', src, fixed = TRUE) &&
    grepl("part('To review (reported as limitations)', r)", js118, fixed = TRUE) && grepl("(k[6] || esc(k[1]))", js118, fixed = TRUE) &&
    grepl("'NOT CHECKED' : 'NOT RUN')];", js118, fixed = TRUE) && grepl("Continue to methods opens these questions until every pair has an answer.", js118, fixed = TRUE) &&
    !grepl("Enter it on the next step. Without it the test is skipped", js118, fixed = TRUE) && grepl("variants in the exposure file (selected variants, no P threshold)", js118, fixed = TRUE) })
expect("Round 118 (I-68, I-69): OpenGWAS pairs say why palindromic variants used action 2; MR-Robust defaults to robust regression only (adapter 1.2.0), the penalised form is named", {
  a <- ADAPTER_ROBUST_V11; rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  identical(a$adapter_version, "1.2.0") && grepl('.enum_p("rob_variant", "robust"', paste(readLines(file.path(find_contracts_dir(args_dir), "r", "adapters", "reference_adapters_v11.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl('rob_variant = "robust"', paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl("harmonisation action 2, the TwoSampleMR default", .og_action2_text(), fixed = TRUE) &&
    grepl("(penalised robust IVW)", rep, fixed = TRUE) && grepl("TwoSampleMR\\'s default action 2, used although OpenGWAS data are on the forward strand", js118, fixed = TRUE) })
expect("Round 118 (I-70): Compare with default says Unchanged for methods whose settings are the defaults, and interval recomputed only when the confidence level differs",
  grepl("'Same estimate, 95% interval recomputed' : 'Unchanged (its settings are the defaults)')", js118, fixed = TRUE) && !grepl("'Same estimate, interval recomputed')", js118, fixed = TRUE))
if (nzchar(Sys.which("node"))) expect("Round 118 (I-90, I-92): every column role, study fact and option of the import has a short reviewed help line (no em dash, at most 40 words); the sample-size rule is the same on the screen, the library card and the recipe", {
  o <- r118_node(r"---(eval(block('const IMP_ROLES', 'function impHelp(') + grab('impHelp'));
const vi = grab('vImport'), miss = [];
IMP_ROLES.forEach((r) => { if (!impHelp('col', r[0])) miss.push('col.' + r[0]); });
const re = /chips\('(\w+)', \[(.*?)\]\], /g; let m; while ((m = re.exec(vi))) { const key = m[1] === 'unit_kind' ? 'unit' : m[1]; (m[2] + ']').match(/\['(\w+)'/g).forEach((x) => { const v = x.slice(2, -1); if (!impHelp('opt', key + '.' + v)) miss.push('opt.' + key + '.' + v); }); }
['name', 'role', 'kind', 'scale', 'unit', 'p_scale', 'ea_ok', 'frq', 'eaf_fill', 'strand', 'n_total', 'pmid', 'ncase', 'ncontrol', 'build', 'ancestry', 'scope', 'independent', 'sex', 'ukb', 'template', 'file'].forEach((k) => { if (!impHelp('fact', k) || vi.indexOf("impHelp('fact', '" + k + "')") < 0 && k !== 'file' && k !== 'template' && k !== 'n_total') miss.push('fact.' + k); });
const all = [].concat(...['col', 'fact', 'opt'].map((g) => Object.values(IMP_HELP[g]))).concat([IMP_HELP.n_rule]);
const bad = all.filter((t) => /\u2014/.test(t) || t.split(/\s+/).length > 40);
console.log(JSON.stringify({ miss: miss, bad: bad.length, n: all.length, rule: IMP_HELP.n_rule }));)---")
  r <- jsonlite::fromJSON(o[1])
  ok <- !length(r$miss) && r$bad == 0 && r$n >= 70 && identical(r$rule, IMPORT_N_NOTE) && grepl("sample_size_note = IMPORT_N_NOTE", paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE)
  if (!ok) message(paste(o, collapse = "\n")); ok })
expect("Round 118 (I-76): the methods of the run before the current one that the current run no longer has are named (archive), and not otherwise", {
  sd <- tempfile("st"); pf <- "P01_a_b"; a1 <- file.path(sd, "archive", "run_20261212-142940", pf, "04_tables"); cur <- file.path(sd, "03_pairs", pf, "04_tables")
  dir.create(a1, recursive = TRUE); dir.create(cur, recursive = TRUE)
  for (m in c("ivw_mre", "presso", "robust_ivw", "loo")) writeLines("x", file.path(a1, paste0(m, "_estimates.csv")))
  for (m in c("ivw_mre", "cook")) writeLines("x", file.path(cur, paste0(m, "_estimates.csv")))
  e <- pair_earlier_methods(sd, pf); e2 <- pair_earlier_methods(sd, pf, c("ivw_mre", "presso", "robust_ivw"))
  setequal(unlist(e$dropped), c("presso", "robust_ivw")) && identical(e$run, "run_20261212-142940") && is.null(e2) && is.null(pair_earlier_methods(sd, "P02_x")) })
expect("Round 118 (I-72, I-75, I-76, I-77): detectors run by default and a turned-off one is recorded and reported; reruns keep each pair's method set; sensitivity sets use the primary set; Publish warns when methods were dropped", {
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl("const DET_IDS = ['presso', 'radial', 'radegger', 'cook', 'studres'];", js118, fixed = TRUE) && grepl("S.methods = defMethods('basic'); S.detOff = [];", js118, fixed = TRUE) &&
    grepl("send('run_begin', { det_off: S.detOff || [] });", js118, fixed = TRUE) && grepl('ui_state_set(rv$h$con, "det_off"', app, fixed = TRUE) && grepl("the analyst turned off %s.", rep, fixed = TRUE) &&
    grepl("const line = !inf ? detWhy(pay, d[0]) :", js118, fixed = TRUE) && !grepl("'Not run for this pair.'", js118, fixed = TRUE) &&
    grepl("const had = S.run && S.run.keep ? pairRan(p) : []", js118, fixed = TRUE) && grepl("startRun(true); break; }", js118, fixed = TRUE) &&
    !grepl("methods: S.methods.filter((m) => METHODS.find((x) => x.id === m && x.built && m !== 'steiger'))", js118, fixed = TRUE) && grepl("methods: sensMethods(p), params: S.params", js118, fixed = TRUE) &&
    grepl("Results offers to run the pair again with them.", js118, fixed = TRUE) && grepl("earlierNote(curPay())", js118, fixed = TRUE) })
expect("Round 118 (I-71, I-73, I-74, I-78): sensitivity sets are labelled with their reason, listed with every method, the MR-Egger intercept and Q with df in the workbook and report; the same set chosen again names both reasons", {
  e1 <- list(method = "ivw_mre", estimand = "causal_effect", estimate = 0.1, se = 0.02, ci_lower = 0.06, ci_upper = 0.14, ci_level = 0.95, p = 1e-7, n_ivs_used = 90, scale = "beta")
  e2 <- modifyList(e1, list(method = "egger", estimate = 0.12)); e3 <- modifyList(e1, list(method = "egger", estimand = "pleiotropy_intercept", estimate = -0.003, ci_lower = -0.01, ci_upper = 0.004, p = 0.526))
  pay <- list(estimates = list(e1, e2, e3), diagnostics = list(list(method = "ivw_mre", name = "cochran_q", value = 236.6, df = 94, p = 2.83e-14)))
  ss <- list(parent = "P01", folder = "P02", remove = list("rs1", "rs2"), why = "flagged by Radial IVW", kept = 90, pay = pay); ss$label_text <- .sens_label(ss)
  cx <- list(p = list(exName = "BMI", outName = "CAD"), sens_all = list(ss)); st <- sens_table(list(cx)); sm <- sens_sentence(cx, ss)
  identical(ss$label_text, "Without 2 variants flagged by Radial IVW") && nrow(st) == 2 && st$cochran_q_df[1] == 94 && st$egger_intercept_p[1] == 0.526 && identical(st$variants_left_out[1], "rs1;rs2") &&
    grepl("Cochran's Q 236.600 on 94 df", sm, fixed = TRUE) && !grepl("methods):", sm, fixed = TRUE) && identical(.sens_label(list(kind = "harm3", action = 3)), "No palindromic variants (harmonisation action 3)") &&
    identical(.sens_why("flagged by Cook's distance", "flagged by Radial IVW"), "flagged by Radial IVW; also flagged by Cook's distance") && identical(.sens_why("x", "x"), "x") &&
    grepl("MR-Egger intercept' + KEY('(95% CI), P')", js118, fixed = TRUE) && grepl("case 'cmp_open':", js118, fixed = TRUE) && grepl("(x.why ? ' ' + esc(x.why) : '')", js118, fixed = TRUE) })
expect("Round 118 (I-79): Cook's distance and studentized residuals are reported in Results, are detectors (not robust methods) in STROBE, use full names, and the studentized cut-off states its chance rate with a reference", {
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); stb <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  !grepl("Cook's D\"", rep, fixed = TRUE) && !grepl("Stud. residuals", rep, fixed = TRUE) && !grepl("Stud. residuals", js118, fixed = TRUE) && grepl('detect <- intersect(c("presso", "radial", "radegger", "cook", "studres"), used)', stb, fixed = TRUE) &&
    grepl("about %s of variants exceed this by chance) [Beckman 1983]", rep, fixed = TRUE) && identical(METHOD_REFS$studres, "beckman1983") && !is.null(REFS$beckman1983) })
expect("Round 118 (I-80, I-83, I-108.7): names in the allele-frequency paragraph follow the report; imported GWAS and figure packages are cited; no invented GWAS title", {
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); fs <- figure_software_text(c("mr_plot", "mregger_simex", "knigge_forest"))
  grepl("E <- .eaf_rename(E, cx$p$exName, cx$p$outName)", rep, fixed = TRUE) && grepl("GWAS publication PMID %s, in the references", rep, fixed = TRUE) && !grepl('title = sprintf("Genome-wide association study of %s', rep, fixed = TRUE) &&
    all(c("yavorska2017", "spiller2019", "lederer2006", "knigge") %in% fs$refs) && grepl("[Yavorska 2017]", fs$text, fixed = TRUE) && identical(figure_software_text(character())$text, "") &&
    identical(REFS$yavorska2017$pmid, "28398548") && "lederer2006" %in% unlist(METHOD_REFS["egger_simex"]) })
expect("Round 118 (I-84, I-85): scripts point to the R packages section; the package lists every R package, describes each file and pair folder, and has a checksum list; sensitivity folders keep their tag", {
  pk <- tempfile("pkg"); dir.create(file.path(pk, "figures"), recursive = TRUE); writeLines("a", file.path(pk, "report.pdf")); writeLines("b", file.path(pk, "figures", "P1_forest.svg"))
  pkg_checksums(pk); ck <- readLines(file.path(pk, "SHA256SUMS.txt")); fl <- pkg_file_lines(file.path("05_publication", basename(pk), c("report.pdf", "figures/P1_forest.svg")), pk)
  pl <- pkg_pair_lines(list(list(p = list(folder = "P01_a__to__b", exName = "A", outName = "B"), sens_all = list(list(folder = "P02_a-action-1__to__b", label_text = "Harmonisation action 1")))))
  rp <- r_package_list(list(list(methods = c("ivw_mre", "egger"))))
  length(ck) == 2 && grepl("^[0-9a-f]{64}  figures/P1_forest.svg$", ck[1]) && any(grepl("report.pdf: the report as PDF", fl, fixed = TRUE)) && any(grepl("figures/ (1 files)", fl, fixed = TRUE)) &&
    any(grepl("sensitivity analysis of pair 1, Harmonisation action 1", pl, fixed = TRUE)) && "TwoSampleMR" %in% rp$package && all(nzchar(rp$version)) &&
    identical(exposure_slug("BMI Locke97 [harmonisation: action 1]"), "BMI-Locke97-action-1") && exposure_slug("BMI Locke97 [harmonisation: action 3]") != exposure_slug("BMI Locke97 [harmonisation: action 1]") &&
    grepl("See README_RERUN.md (section R packages)", paste(readLines(file.path(find_contracts_dir(args_dir), "r", "adapters", "reference_adapters_v11.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl("R_PACKAGES.csv", RERUN_README_TEXT, fixed = TRUE) && !grepl("exactly as shipped", RERUN_README_TEXT, fixed = TRUE) })
expect("Round 118 (I-86): a binary outcome reads 'odds ratio ... per' the exposure unit; one instrument absent is singular in STROBE; an exposure imported per SD is read per SD", {
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); stb <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  grepl('sprintf("odds ratio of %s %s of %s%s"', rep, fixed = TRUE) && !grepl('sprintf("odds of %s %s of %s"', rep, fixed = TRUE) && grepl('"%d instrument%s absent from the outcome%s"', stb, fixed = TRUE) &&
    identical(.f_scale(list(facts = import_unit_fact(list(unit_kind = "sd")))), "sd") })
expect("Round 118 (I-87): SVG figures state their size in points on every cairo version, the figures script does not promise identical files, and MR Studio's plots use no deprecated ggplot2 geom", {
  b <- file.path(tempdir(), "r118svg"); .fig_write(b, 80, 60, function() plot(1:3))
  x <- readLines(paste0(b, ".svg"), warn = FALSE); k <- grep("<svg ", x, fixed = TRUE)[1]; rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl(' width="[0-9.]+pt"', x[k]) && grepl(' height="[0-9.]+pt"', x[k]) && !grepl("geom_errorbarh", rep, fixed = TRUE) && !grepl("exactly as in the publication package", rep, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-88, I-89): Run shows the time elapsed (mm:ss, h:mm:ss) and the total at the end; a running job always has a live line and says when R has been quiet for a minute", {
  o <- r118_node(r"---(global.esc = (x) => String(x); global.mmss = (ms) => String(Math.round(ms / 1000)); global.S = { lives: {}, run: { state: 'running', tStart: Date.now() - 3725000 }, sensBusy: null };
eval(grab('hms') + grab('etaParts') + grab('vLive'));
const a = etaParts(); S.run = { state: 'done', tStart: 1000, tEnd: 96000 }; const b = etaParts();
S.run = { state: 'running', tStart: Date.now() }; S.lives.run = { open: false, t0: Date.now() - 200000, typed: 0, lines: [{ msg: 'Method 2 of 3: MR-PRESSO', t: Date.now() - 125000 }] };
const box = vLive('Running the analysis.', '', false, 'run');
console.log([a[0] === '1:02:05', b[1] === 'The run took 01:35.', hms(59) === '00:59', /live-dot/.test(box), /no news from R for 2 min/.test(box), /data-a="run_stop"/.test(box), !/>DONE</.test(box)].join(' '));)---")
  ok <- identical(o, paste(rep("true", 7), collapse = " ")); if (!ok) message(paste(o, collapse = "\n")); ok })
expect("Round 118 (I-91): live boxes describe the result in the future tense until it is done",
  grepl("When the run finishes, its row will be added to the Comparison table below.", js118, fixed = TRUE) && grepl("The comparison will appear here when it is done.", js118, fixed = TRUE) &&
  grepl("The results will stay the same; the detectors will be added.", js118, fixed = TRUE) && !grepl("Its row is added to the Comparison table", js118, fixed = TRUE) && !grepl("and is compared below;", js118, fixed = TRUE))
expect("Round 118 (I-93): saved pair data with odds ratios in the beta column of a binary outcome are found when the study opens, marked NOT VALID and block the package; results without a recorded build are flagged", {
  pd <- tempfile("pd"); dir.create(file.path(pd, "01_data"), recursive = TRUE); set.seed(3)
  d <- data.frame(variant_id = paste0("rs", 1:40), beta_x = rnorm(40, 0, 0.05), se_x = 0.01, beta_y = runif(40, 0.8, 1.3), se_y = 0.05); d$p_x <- 2 * stats::pnorm(-abs(d$beta_x / d$se_x)); d$p_y <- 2 * stats::pnorm(-abs(d$beta_y / d$se_y))
  utils::write.csv(d, file.path(pd, "01_data", "analysis_data_ivw_mre.csv"), row.names = FALSE)
  est <- list(ivw_mre = list(list(scale = "log_or"))); bad <- pair_data_check(pd, est); d$beta_y <- rnorm(40, 0, 0.02); d$p_y <- 2 * stats::pnorm(-abs(d$beta_y / d$se_y)); utils::write.csv(d, file.path(pd, "01_data", "analysis_data_ivw_mre.csv"), row.names = FALSE)
  ok <- pair_data_check(pd, est); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  !is.null(bad) && grepl("^Outcome data:", bad$text) && is.null(ok) && grepl("build = mrs_version_text()", app, fixed = TRUE) && grepl("fail the dataset checks, so no package is built", rep, fixed = TRUE) &&
    grepl("const canBuild = !S.pkgBusy && !badPairs().length", js118, fixed = TRUE) && grepl("+ nav + dataNote(pay, pair) +", js118, fixed = TRUE) })
expect("Round 118 (I-96): the token can be remembered only in the system's secure store (passed on standard input), the settings keep only the choice and the date, Forget removes it, and the prompt says why it is asked again", {
  fake <- "eyJhbGciOiJIUzI1NiJ9.eyJleHAiOjQxMDI0NDQ4MDB9.r118fakesignature"; ogw_token_set(fake); settings_set("ogw_entered", "2026-12-13"); st <- ogw_token_state()
  sj <- paste(readLines(file.path(settings_dir(), "settings.json"), warn = FALSE), collapse = ""); ogw_token_set(NULL)
  oc <- paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  isTRUE(st$set) && identical(st$entered, "2026-12-13") && !grepl("r118fakesignature", sj, fixed = TRUE) && grepl('system2("security", "-i", input = sprintf(', oc, fixed = TRUE) &&
    grepl('c("-NoProfile", "-NonInteractive", "-Command", "-"), input =', oc, fixed = TRUE) && grepl("ogw_token_clear = { ogw_token_set(NULL); ogw_keychain_forget();", app, fixed = TRUE) &&
    grepl("it was cleared when MR Studio closed (last entered ", js118, fixed = TRUE) && grepl("? tokenAsk() : '')", js118, fixed = TRUE) && grepl("ghost('Forget token', 'ogw_tok_clear'", js118, fixed = TRUE) })
expect("Round 118 (I-98): exposure overlap can be answered 'shared, not estimated (0)' or with a known correlation; the methods text and the limitation say so; the download size is shown before the buttons", {
  h <- list(dir = tempfile("mvo")); dir.create(h$dir)
  ok <- "zero" %in% MV_OVL_ANSWERS && "known" %in% MV_OVL_ANSWERS && !is.na(err_of(mv_overlap_set(list(dir = h$dir), "a", "b", "known", r = 2)))
  mvx <- list(list(labels = c("A", "B"), settings = list(mv_r_1_2 = 0, mv_r_source = "1-2: shared participants, not estimated, set to 0")))
  lim <- .mv_cov_limit(mvx); nt <- fullgwas_size_note(1e7); nt0 <- fullgwas_size_note(NA)
  ok && grepl("their correlation was not estimated and was set to 0, as in the standard MVMR", lim, fixed = TRUE) && grepl("roughly 0.5 GB", nt, fixed = TRUE) && grepl("0.2 to 1.5 GB", nt0, fixed = TRUE) &&
    grepl("['zero', 'Yes, but do not estimate it (use 0)'], ['known', 'I know the correlation']", js118, fixed = TRUE) && grepl("case 'mvo_known':", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-99): method cards read 'Runs with the 157 to 166 instruments of the single-exposure pairs'; the side panel labels the mean F of each kind of pair and names each pair's ancestry", {
  o <- r118_node(r"---(global.S = { facts: [{ instruments: 157, ex_id: 'a' }, { instruments: 166, ex_id: 'b' }, { instruments: 140, ex_id: 'a|b', ledger: { mv: true } }] };
eval(grab('instFacts') + grab('instTxt') + grab('instPhrase'));
console.log(instPhrase({ mv: false })); console.log(instPhrase({ mv: true }));)---")
  identical(o, c("the 157 to 166 instruments of the single-exposure pairs", "the 140 instruments of the multivariable set")) &&
    grepl("'single-exposure pairs ' + r(one) + '; multivariable set, lowest per-exposure mean F ' + r(mv)", js118, fixed = TRUE) && grepl("x.exposure + ' \u2192 ' + x.outcome + ': ' + (x.gpop_x || x.anc_x) + '/'", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-100): chosen methods come first in their own group, in the order chosen; the side panel numbers them and shows options and SIMEX added by itself; Home counts what was chosen", {
  o <- r118_node(r"---(global.S = { loo: true, steiger: true, facts: [{ i2gx: 0.8 }] }; global.METHODS = [];
eval(grab('selFirst') + grab('selList'));
const all = [{ id: 'mvivw', mv: true, short: 'MVMR-IVW' }, { id: 'ivw_mre', short: 'IVW' }, { id: 'egger', short: 'MR-Egger' }, { id: 'wm', short: 'Weighted median' }, { id: 'mode', short: 'Weighted mode' }, { id: 'mvegger', mv: true, short: 'MVMR-Egger' }];
console.log(selFirst(all, ['wm', 'mvegger', 'ivw_mre']).map((m) => m.id).join(','));
const h = selList(['ivw_mre', 'egger', 'wm'], all); console.log((h.match(/<li>/g) || []).length + ' ' + (h.match(/option/g) || []).length + ' ' + (h.match(/added by itself/g) || []).length);)---")
  d <- tempfile("st"); for (p in c("P01_a", "P02_b")) dir.create(file.path(d, "03_pairs", p, "04_tables"), recursive = TRUE)
  for (m in c("ivw_mre", "egger", "egger_simex", "loo", "steiger", "wm")) file.create(file.path(d, "03_pairs", "P01_a", "04_tables", paste0(m, "_estimates.csv")))
  n_old <- study_method_count(d, c("P01_a", "P02_b")); writeLines(c("ivw_mre", "egger"), file.path(d, "03_pairs", "P01_a", "methods_chosen.txt")); writeLines(c("ivw_mre", "mvivw"), file.path(d, "03_pairs", "P02_b", "methods_chosen.txt"))
  identical(o, c("mvegger,mvivw,wm,ivw_mre,egger,mode", "3 2 1")) && n_old == 3L && study_method_count(d, c("P01_a", "P02_b")) == 3L })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-101): run progress counts finished method scripts and replay checks over the units fixed at the start, and never goes back (3-pair mediation run)", {
  o <- r118_node(r"---(global.S = { run: { total: 3, state: 'running', busy: true, i: 0, results: [], units: [12, 12, 6], pctMax: 0 } };
// Round 119 (I-117): the share of the running pair now comes from pairDoneFrac (time-weighted, tested in the Round 119 block); here it counts methods equally, as Round 118 did
global.pairDoneFrac = (j) => { const r = S.run; return r.ph === 'replay' ? 0.5 + 0.5 * (r.rk || 0) / (r.rn || 1) : r.ph === 'run' ? 0.5 * (r.fk || 0) / (r.mn || 1) : 0; };
eval(grab('runPct'));
const r = S.run, out = []; r.mn = 6; r.fk = 3; r.ph = 'run'; out.push(runPct()); r.fk = 6; r.ph = 'replay'; r.rn = 6; r.rk = 6; out.push(runPct());
r.results[0] = { ok: true }; r.i = 1; r.fk = 0; r.rk = 0; r.ph = ''; out.push(runPct()); r.results[1] = { ok: true }; r.i = 2; r.mn = 3; r.fk = 1; r.ph = 'run'; out.push(runPct());
r.pctMax = 90; out.push(runPct()); console.log(out.join(','));)---")
  identical(o, "10,36,40,83,90") && grepl("S.run.units = S.pairs.map((p, i) => 2 * Math.max(1, pairSpec(i).methods.length));", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-102, I-104): mediation box with trait names, one SIMEX name, funnel caption without 'above', the Steiger check says when it was not run, no lipid example in other studies", {
  o <- r118_node(r"---(eval(grab('hetCheckTxt')); console.log(hetCheckTxt({ methods_run: ['ivw_mre', 'egger'] })); console.log(hetCheckTxt({ methods_run: ['steiger'] }));)---")
  rep <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  length(o) == 2L && grepl("MR-Egger intercept (on this page) and the Steiger direction test (not run for this pair", o[1], fixed = TRUE) && grepl("(not run: choose MR-Egger on Methods) and the Steiger direction test (on this page)", o[2], fixed = TRUE) &&
    grepl("Mediation: ' + esc(tn(sp.x_label || ''))", js118, fixed = TRUE) && !grepl("apolipoprotein", js118, fixed = TRUE) && !grepl("funnel plot above", rep, fixed = TRUE) &&
    grepl("short: 'MR-Egger (SIMEX)'", js118, fixed = TRUE) && identical(names(METHOD_CHOICES)[METHOD_CHOICES == "egger_simex"], "MR-Egger (SIMEX)") })
expect("Round 118 (I-103): the mediation adds the weighted-median sensitivity row and flags an exposure-on-mediator estimate that differs strongly between methods", {
  rw <- function(me, q, e, s) data.frame(mediator = "BMI", method = me, quantity = q, estimate = e, se = s, ci_lower = e - 1.96 * s, ci_upper = e + 1.96 * s, p = 0.01, scale = "beta", stringsAsFactors = FALSE)
  res <- rbind(data.frame(mediator = "(none)", method = "univariable", quantity = "total", estimate = -0.1, se = 0.02, ci_lower = -0.14, ci_upper = -0.06, p = 1e-6, scale = "beta"),
    rw("two-step", "exposure on mediator", -0.17, 0.02), rw("two-step", "mediator on outcome given exposure", 0.3, 0.05), rw("MVMR", "direct", -0.05, 0.02), rw("product", "indirect", -0.051, 0.01),
    rw("difference", "indirect", -0.05, 0.03), rw("product", "proportion mediated", 0.5, 0.1), rw("difference", "proportion mediated", 0.5, 0.1), rw("two-step (weighted median)", "exposure on mediator", -0.048, 0.015), rw("product (weighted median)", "indirect", -0.0144, 0.005))
  fl <- med_robust_flag(res, "BMI"); tx <- mediation_results_text(res, list(x_label = "Menarche", y_label = "Breast cancer", scale = "beta"))
  sc <- paste(mediation_script(list(x_id = "a", y_id = "b", x_label = "A", y_label = "B", scale = "beta", ci_level = 0.95, uni_method = "ivw_mre", total = "P01", mediators = list(list(id = "m", label = "M", xm = "P02", direct = "P03")), joint = NULL)), collapse = "\n")
  isTRUE(fl$differs) && any(grepl("indirect effect is sensitive to it", tx, fixed = TRUE)) && grepl("product (weighted median)", sc, fixed = TRUE) && grepl("function medSens(m, g, ef, td)", js118, fixed = TRUE) })
if (nzchar(Sys.which("node"))) expect("Round 118 (I-103, I-104): one decimals rule per forest table, LOO change in standard errors on every pair, both OpenGWAS traits named, units without nested brackets, 3 to 5 even ticks, robust agreement names its methods", {
  o <- r118_node(r"---(global.S = { cat: { exposures: [{ id: 'lib:BMI', unit: 'SD (kg/m^2)' }], outcomes: [] } }; global.isLib = (id) => String(id).indexOf('lib:') === 0;
eval(grab('niceTicks') + grab('tickTxt') + grab('tabDig') + grab('unitOf') + grab('outUnitsTxt'));
const T = niceTicks(-0.55, 0.15); console.log(T.map((v) => tickTxt(v, T)).join(' ')); console.log(tabDig([{ ci_lower: -0.0883, ci_upper: -0.0065 }, { ci_lower: -0.2, ci_upper: -0.1 }])); console.log(outUnitsTxt('Body mass index', 'lib:BMI'));)---")
  identical(o, c("-0.4 -0.2 0.0", "3", "SD of Body mass index (kg/m2)")) && grepl("standard errors' + (sig ? ' (' + fx(100 * dmax / Math.abs(full), 1) + '% of the estimate)' : '')", js118, fixed = TRUE) &&
    grepl("function ogCount(pair)", js118, fixed = TRUE) && grepl("' in direction with ' + mainLab + ' for ' + (nEx === 2 ? 'both'", js118, fixed = TRUE) && grepl("trOf(id) || dispNm(", js118, fixed = TRUE) })
expect("Round 118 (I-105): the multivariable pair of a mediation study has its variant review; every scroll button has its target on the same screen or says so", {
  sc <- unique(regmatches(js118, gregexpr("data-a=\"scroll_[a-z_]+\"|'scroll_[a-z_]+'", js118))[[1]]); ids <- unique(sub("^.*scroll_([a-z_]+).*$", "\\1", sc))
  all(vapply(ids, function(i) grepl(sprintf("id=\"%s\"", i), js118, fixed = TRUE) && grepl(sprintf("case 'scroll_%s': { const el = document.getElementById('%s'); if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' }); else {", i, i), js118, fixed = TRUE), TRUE)) &&
    length(ids) >= 1L && !grepl("if (!pair || !pair.folder || pair.med) return '';", js118, fixed = TRUE) && grepl("reruns without chosen variants are sensitivity analyses shown on their own pair, never used here", js118, fixed = TRUE) })
expect("Round 118 (I-106): the multivariable overlap question starts from the Check step answer for the same two GWAS; a different answer needs a note; the conflict is in the limitations and in the README checks", {
  h <- studio_new("R118 overlap"); overlap_set(h, "lib:Men", "lib:BMI", "some")
  pri <- mv_overlap_priors(h, list(c("lib:BMI", "lib:Men"))); e1 <- err_of(mv_overlap_set(h, "lib:Men", "lib:BMI", "none"))
  mv_overlap_set(h, "lib:Men", "lib:BMI", "none", note = "test note"); oc <- overlap_conflicts(h)
  pc <- package_self_check(list(limitations = character(), legends = character(), availability = character(), overlap_conflicts = oc))
  identical(pri[[.mvo_key("lib:Men", "lib:BMI")]], "some") && grepl("differs from your answer on the Check step", e1, fixed = TRUE) && length(oc) == 1L && grepl("disagree", oc) && grepl("test note", oc, fixed = TRUE) &&
    identical(pc, oc) && grepl("case 'mvo_conf_ok':", js118, fixed = TRUE) && grepl("ANSWERS DISAGREE", js118, fixed = TRUE) })
expect("Round 118 (I-107): the workbook writes every number in full precision (a P of 1e-300 stays 1e-300) and an underflowed P as '< 1e-300', never 0", {
  f <- tempfile(fileext = ".xlsx"); xlsx_write(f, list(Diagnostics = data.frame(name = c("Q", "Rucker", "Steiger"), value = c(1500.5, 12.25, 3), p = c(5.02e-246, 1e-300, 0), est = c(0.123456789012345, -0.0065, 2))))
  d <- tempfile("x"); utils::unzip(f, exdir = d); x <- paste(readLines(file.path(d, "xl", "worksheets", "sheet1.xml"), warn = FALSE), collapse = "")
  # Round 118: compare with the value as it is held in memory, written the same way (15 significant digits). R on Apple Silicon has no
  # extended precision, so it reads the literal 1e-300 as 9.99999999999999e-301 and reads such strings back with a larger error (CI runs 72 to 74);
  # comparing text with text avoids reading numbers back at all.
  vs <- regmatches(x, gregexpr("(?<=<v>)[^<]+(?=</v>)", x, perl = TRUE))[[1]]; want <- sprintf("%.15g", c(1500.5, 12.25, 3, 5.02e-246, 1e-300, 0.123456789012345, -0.0065, 2))
  ok <- c(cells = setequal(vs, want), lt = grepl("&lt; 1e-300", x, fixed = TRUE), digits = "0.123456789012345" %in% vs, nozero = !("0" %in% vs))
  if (!all(ok)) message("I-107 detail: ", paste(names(ok), ok, collapse = " "), " | written ", paste(vs, collapse = " "), " | expected ", paste(want, collapse = " "))
  all(ok) })
rc118 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
expect("Round 118 (I-108.1-3): the mediation script finds its study folder; the mediation figure has its own redraw script; a binary outcome is drawn as OR on a log scale", {
  sc <- paste(mediation_script(list(x_id = "a", y_id = "b", x_label = "A", y_label = "B", scale = "log_or", ci_level = 0.95, uni_method = "ivw_mre", total = "P01", mediators = list(list(id = "m", label = "M", xm = "P02", direct = "P03")), joint = NULL)), collapse = "\n")
  res <- data.frame(mediator = c("(none)", "M", "M"), method = c("univariable", "MVMR", "product"), quantity = c("total", "direct", "indirect"), estimate = c(-0.1, -0.08, -0.02), se = 0.05, ci_lower = c(-0.2, -0.18, -0.04), ci_upper = c(0, 0.02, 0), p = 0.1, scale = "log_or", stringsAsFactors = FALSE)
  md <- mediation_forest_df(res); h <- studio_new("R118 medfig"); write_mediation_figure_script(h, md, 120, 60); fd <- file.path(h$dir, "04_across_pairs", "mediation")
  grepl("sys.frame(1)$ofile", sc, fixed = TRUE) && isTRUE(md$ratio[1]) && isTRUE(all.equal(md$estimate[1], exp(-0.1))) && file.exists(file.path(fd, "make_figures.R")) && file.exists(file.path(fd, "mediation_forest_data.rds")) &&
    is.na(err_of(parse(file.path(fd, "make_figures.R")))) })
expect("Round 118 (I-108.4-5): figure axes carry the units of both traits; scatter lines that lie on top of each other get their own line types and say so", {
  cx <- list(p = list(ex = "x", out = "y", exName = "Age at menarche", outName = "Breast cancer"), ce = data.frame(scale = "log_or"))
  ln <- .scatter_overlap(list(list(name = "IVW", lty = 1, a = 0, b = -0.17), list(name = "Weighted median", lty = 3, a = 0, b = -0.048), list(name = "Weighted mode", lty = 3, a = 0, b = -0.047)))
  grepl("per unit of Age at menarche", .fig_unit(cx, FALSE), fixed = TRUE) && grepl("^odds ratio of Breast cancer per unit of Age at menarche \\(log scale\\)$", .fig_unit(cx, TRUE)) &&
    identical(.fig_axis(cx, "x"), "Effect on Age at menarche (units per allele)") && identical(.fig_axis(cx, "y"), "Effect on Breast cancer (log odds per allele)") &&
    identical(ln[[3]]$name, "Weighted mode (overlaps Weighted median)") && ln[[3]]$lty != 3 && grepl("vapply(ce$exposure_id, .ex_unit, \"\")", rc118, fixed = TRUE) })
expect("Round 118 (I-108.8-9): pair names said once in the data-check limitation; no 'studies of the exposure studies'; Steiger says why it did not run; funnel figure numbers; wording", {
  rv <- data.frame(dataset = c("Men -> BMI v2", "Men + BMI v2 -> Breast"), found = c("Men -> BMI v2 combines a sex-specific GWAS with a sex-combined one.", "Men + BMI v2 -> Breast combines a sex-specific GWAS with a sex-combined one."), stringsAsFactors = FALSE)
  vp <- .val_points(rv); E <- .eaf_rename(list(x = list(trait = "Menarche Burgess", run = FALSE, why = "\"Menarche Burgess\" reports no effect-allele frequency.")), "Age at menarche", "Y")
  ol <- overlap_limitations(list(list(mv = TRUE, labels = c("A", "B"), p = list(outName = "Y"), overlap = list(answer = "none")), list(p = list(exName = "A", outName = "Y"), overlap = list(answer = "none"))))
  fz <- paste(readLines(file.path(args_dir, "feasibility_core.R"), warn = FALSE), collapse = "\n")
  grepl("^each pair combines a sex-specific GWAS with a sex-combined one \\(", vp) && !grepl("Men -> BMI v2 combines", vp, fixed = TRUE) && identical(E$x$trait, "Age at menarche") && !grepl("Menarche Burgess", E$x$why, fixed = TRUE) &&
    !any(grepl("studies of the exposure studies", ol, fixed = TRUE)) && any(grepl("stated that the exposure studies (A, B) and the outcome study Y; the studies of A and Y do not share", ol, fixed = TRUE)) &&
    grepl(".steiger_why_not(cx)", rc118, fixed = TRUE) && grepl("In both single-exposure pairs", rc118, fixed = TRUE) && grepl("leave-one-out estimates are shown in Supplementary Figure S%d and the single-variant estimates in a funnel plot (Supplementary Figure S%d)", rc118, fixed = TRUE) &&
    grepl("cohorts are close to no overlap", fz, fixed = TRUE) && !grepl("cohorts is close", fz, fixed = TRUE) && grepl("was not run for the single-exposure analyses", rc118, fixed = TRUE) && grepl("ol <- sub(ut, \"\", ol, fixed = TRUE)", paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 118 (I-108.10): the workbook names methods, labels the exposures of a multivariable pair, says why a variant was not used, flags a proportion mediated that is not estimable", {
  d <- .wb_mv_vars(data.frame(variant_id = 1:3, beta_x_1 = c(1, NA, 1), se_x_1 = 1, beta_x_2 = c(1, 1, NA), se_x_2 = 1, beta_y = c(1, NA, 1), mr_keep = c(TRUE, FALSE, FALSE)), list(labels = c("Age at menarche", "Body mass index")))
  m <- .wb_med(data.frame(quantity = c("total", "proportion mediated"), estimate = c(0.01, 0.4), ci_lower = c(-0.05, 0.1), ci_upper = c(0.06, 0.7)))
  identical(.wb_method("egger_simex"), "MR-Egger (SIMEX)") && "beta_x_1 (Age at menarche)" %in% names(d) && identical(d$reason_not_used, c("", "no association with Age at menarche; absent from the outcome", "no association with Body mass index")) &&
    grepl("not estimable", m$flag[2], fixed = TRUE) && identical(m$flag[1], "") })
expect("Round 118 (I-108.11): STROBE gives each exposure's median N, the multivariable instrument flow and ancestry, keeps pairs apart, and does not call leave-one-out or Steiger estimators", {
  cx <- list(mv = TRUE, labels = c("A", "B"), nx_mv = c(n_x_1 = 182416, n_x_2 = 339224), ny = 89677, ledger = list(mv = list(exposures = c("a", "b"), own = c(206L, 78L), union = 284L, clumped = 227L, final = 177L)), kept = data.frame(x = 1:177))
  sc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  grepl("median N over the instruments (not the total GWAS N): exposures A 182,416, B 339,224, outcome 89,677", .strobe_n(cx), fixed = TRUE) && grepl("^284 candidate instruments \\(A 206, B 78\\), 227 after joint clumping, 177 with every exposure", .strobe_mv_flow(cx)) &&
    grepl("collapse = \" | \")", sc, fixed = TRUE) && grepl("Additional analyses (not estimators)", sc, fixed = TRUE) && grepl("setdiff(names(ests), METHOD_OPTIONS)", sc, fixed = TRUE) && grepl(".strobe_anc(cx)", sc, fixed = TRUE) })
expect("Round 118 (I-109): the sex answered at import is used by the data checks", {
  identical(.v_sex(list(facts = list(sex = "female"))), "female") && identical(.v_sex(list(source = list(sex = "Males and Females"), facts = list(sex = "female"))), "both") && identical(.v_sex(list(facts = list())), "") })
expect("Round 118 (I-110): MRlap takes positions from the file only for GRCh37; otherwise from the panel by rsID, and says why it cannot run without the panel", {
  d <- data.frame(snp = c("rs1", "rs2"), chr = c(1, 2), pos = c(100, 200), ea = "A", oa = "G", beta = 0.1, se = 0.01, n = 1000, stringsAsFactors = FALSE)
  pm <- data.frame(snp = c("rs1", "rs2"), chr = c(1L, 2L), pos = c(150, 250)); m1 <- mrlap_prepare(d, pm, use_file_pos = TRUE); m2 <- mrlap_prepare(d, pm, use_file_pos = FALSE)
  mc <- paste(readLines(file.path(args_dir, "mrlap_core.R"), warn = FALSE), collapse = "\n")
  !mrlap_build37(list(facts = list(build = "Unknown"))) && !mrlap_build37(list(facts = list(build = "38"))) && mrlap_build37(list(facts = list(build = "37"))) && mrlap_build37(list(source = list(type = "opengwas"))) &&
    identical(m1$pos, c(100, 200)) && identical(m2$pos, c(150, 250)) && grepl("by rsID", attr(m2, "ledger")$positions, fixed = TRUE) && identical(mrlap_build_word(list(facts = list(build = "38"))), "GRCh38") && grepl("MRlap needs GRCh37 positions", mc, fixed = TRUE) })
expect("Round 118 (I-81): every package and layout figure is numbered in report order and goes into the PDF and Word reports; no print-to-PDF sentence", {
  fg <- number_extra_figures(list(list(xtra = list(list(caption = "A."), list(caption = "B."))), NULL, list(xtra = list(list(caption = "C.")))), 5L)
  identical(c(fg[[1]]$xtra[[1]]$caption, fg[[1]]$xtra[[2]]$caption, fg[[3]]$xtra[[1]]$caption), c("Supplementary Figure S5. A.", "Supplementary Figure S6. B.", "Supplementary Figure S7. C.")) &&
    identical(number_extra_figures(fg, 9L)[[3]]$xtra[[1]]$caption, "Supplementary Figure S7. C.") && grepl("the package and layout figures in the PDF and Word reports too", rc118, fixed = TRUE) && !grepl("To make a PDF", rc118, fixed = TRUE) })
expect("Round 118 (I-82): funnel legend in the emptier corner above the points; radial plot marks radial IVW flags and the radial MR-Egger line; scatter error bars inside the panel; 'exceeds'", {
  pay <- list(variants = lapply(1:6, function(i) list(id = paste0("rs", i), keep = TRUE, bx = 0.05 * i, by = 0.01 * i + (i == 6) * 0.2, sy = 0.01)), estimates = list(list(method = "ivw_mre", estimand = "causal_effect", estimate = 0.3), list(method = "radegger", estimand = "causal_effect", estimate = 0.25)),
    diagnostics = list(list(method = "radial", name = "radial_outliers", value = 1, note = "rs6"), list(method = "radegger", name = "radial_intercept", value = 0.4)))
  rk <- radial_marks(pay); f <- tempfile(fileext = ".pdf"); grDevices::pdf(f); e <- err_of(draw_outlier_radial(pay, NULL, "beta")); grDevices::dev.off()
  identical(rk$ids, "rs6") && isTRUE(all.equal(unname(rk$egger), c(0.4, 0.25))) && is.na(e) && identical(.funnel_corner(c(-1, -0.9, 0.5), c(10, 9, 1)), "topright") && identical(.funnel_corner(c(1, 0.9, -0.5), c(10, 9, 1)), "topleft") &&
    grepl("ylim = c(0, top * 1.35)", rc118, fixed = TRUE) && grepl("yl <- range(c(y - 1.96 * v$sy, y + 1.96 * v$sy, 0), na.rm = TRUE)", rc118, fixed = TRUE) && grepl("contribution to Cochran's Q exceeds the chi-squared", rc118, fixed = TRUE) && grepl("flagged by radial IVW (contribution to Cochran's Q above the cut-off)", rc118, fixed = TRUE) })
expect("Round 118 (end-to-end build): the README file list survives a folder added whole and a file without a description; the workbook gives method names with ids; GWAS references and STROBE use trait names and the multivariable flow", {
  pk <- tempfile("pkg"); dir.create(file.path(pk, "scripts_and_tables", "P01"), recursive = TRUE); writeLines("a", file.path(pk, "scripts_and_tables", "P01", "x.R")); writeLines("b", file.path(pk, "odd.txt"))
  fl <- pkg_file_lines(file.path(pk, c("scripts_and_tables", "odd.txt")), pk); sc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  mvc <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
  any(grepl("^  scripts_and_tables/ \\(1 files\\)", fl)) && any(grepl("odd.txt: file of the package", fl, fixed = TRUE)) && grepl("method_id = mid", rc118, fixed = TRUE) &&
    grepl("tr <- tryCatch(dataset_trait(r), error = function(e) \"\")", rc118, fixed = TRUE) && grepl("nx_mv = .mv_med_n(h, p, \"x\")", mvc, fixed = TRUE) &&
    grepl("joint instruments of the exposures", .strobe_mv_inst(list(ledger = list(mv = list(final = 177L)), cond_f = c(12.1, 8.4), labels = c("A", "B"), pthr = 5e-8)), fixed = TRUE) && grepl("if (isTRUE(cx$mv)) return(.strobe_mv_inst(cx))", sc, fixed = TRUE) })
# ---- Round 119 (I-115 to I-156) ----
js119 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); app119 <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
expect("Round 119 (I-115): a pair just run takes the running build on screen and in the pair_done event, so no earlier-build note on a fresh run", {
  grepl("p.build = m.build || S.version || p.build || null", js119, fixed = TRUE) && lengths(regmatches(app119, gregexpr('ev("pair_done", ..., build = mrs_version_text()', app119, fixed = TRUE))) == 2L })
expect("Round 119 (I-117): the run bar weights each method by its expected time and moves the running method smoothly, never back", {
  ok <- grepl("function pairDoneFrac(j)", js119, fixed = TRUE) && grepl("d += Math.min(u - 1, u * pairDoneFrac(j))", js119, fixed = TRUE) && grepl("r.pfMax = r.pfJ === j ? Math.max(r.pfMax || 0, f) : f", js119, fixed = TRUE)
  ok && grepl("return el <= est ? 0.9 * el / est : 0.9 + 0.09 * (1 - Math.exp(-(el - est) / est))", js119, fixed = TRUE) })
expect("Round 119 (I-119): one rule names the methods a sensitivity set does not rerun, with reasons, in the done message, the Comparison table, the report sentence and the workbook", {
  p1 <- sens_method_plan(c("ivw_mre", "egger", "wm", "presso", "radial", "radegger", "steiger", "loo"), 10)
  p2 <- sens_method_plan(c("ivw_mre", "egger", "presso", "loo"), 10, keep_presso = TRUE, keep_loo = TRUE)
  p3 <- sens_method_plan(c("ivw_mre", "egger", "wm"), 2); p4 <- sens_method_plan(c("ivw_mre", "presso"), 10, detectors = FALSE)
  w1 <- vapply(p1$left, `[[`, "", "why"); tx <- sens_left_text(p1$left)
  cx <- list(p = list(exName = "X", outName = "Y"), pay = list(methods_run = c("ivw_mre", "egger", "wm", "presso")))
  ss <- list(label_text = "Without 1 variant", pay = list(methods_run = c("ivw_mre", "egger", "wm"), estimates = list(list(method = "ivw_mre", estimand = "causal_effect", estimate = 0.1, ci_lower = 0, ci_upper = 0.2, ci_level = 0.95, p = 0.04, scale = "beta"), list(method = "egger", estimand = "causal_effect", estimate = 0.1, ci_lower = -0.1, ci_upper = 0.3, ci_level = 0.95, p = 0.3, scale = "beta"), list(method = "wm", estimand = "causal_effect", estimate = 0.1, ci_lower = 0, ci_upper = 0.2, ci_level = 0.95, p = 0.05, scale = "beta"))))
  st <- sens_sentence(cx, ss)
  setequal(p1$run, c("ivw_mre", "egger", "wm")) && setequal(w1, c("detector", "detector", "detector", "steiger", "loo")) && grepl("^Not rerun in this set: MR-PRESSO", tx) &&
    "presso" %in% p2$run && "loo" %in% p2$run && identical(p3$run, "ivw_mre") && any(vapply(p3$left, `[[`, "", "why") == "few") && "presso" %in% p4$run &&
    !grepl("methods):", st, fixed = TRUE) && grepl("The other method rerun in this set", st, fixed = TRUE) && grepl("Not rerun in this set: MR-PRESSO", st, fixed = TRUE) &&
    grepl("function notRunText(left)", js119, fixed = TRUE) && grepl("x.kept + ' kept', x.remove, x.not_run)", js119, fixed = TRUE) && grepl("not_run = r$not_run", app119, fixed = TRUE) })
expect("Round 119 (I-125): full sentences for the dataset line, harmonisation counts, MAF filter and leave-one-out; specific clumping/proxy limitation; OR column; distinct estimators counted", {
  rc119 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  h0 <- .harm_counts(0, 3, 0, 38); h1 <- .harm_counts(1, 1, 2, 1)
  m0 <- maf_text(list(min = 0.01, removed = 0)); m2 <- maf_text(list(min = 0.01, removed = 2))
  oc <- .or_cell(data.frame(estimate = c(log(2), 0.1), ci_lower = c(0, 0), ci_upper = c(log(4), 0.2), scale = c("log_or", "beta"), ci_level = 0.95))
  grepl("^no variant needed its alleles swapped", h0) && grepl("3 palindromic variants were dropped because the strand was ambiguous", h0, fixed = TRUE) && grepl("38 instruments were used.", h0, fixed = TRUE) &&
    grepl("^1 variant had its alleles swapped", h1) && grepl("1 instrument was used.", h1, fixed = TRUE) && grepl("2 variants were dropped because the alleles did not match", h1, fixed = TRUE) &&
    identical(m0, "No instrument with a minor allele frequency (MAF = min(EAF, 1 - EAF)) below 0.01 was removed.") && grepl("^2 instruments with", m2) &&
    identical(oc[1], "2.000 (1.000 to 4.000)") && identical(oc[2], "") && !grepl("Exposure %s and outcome %s.", rc119, fixed = TRUE) && !grepl("had their alleles aligned to the exposure", rc119, fixed = TRUE) &&
    !grepl("on its server or, where stated", rc119, fixed = TRUE) && grepl("No proxy variants were used.", rc119, fixed = TRUE) && grepl("either %s or %s", rc119, fixed = TRUE) &&
    grepl("raised the IVW P value to 0.05 or above", rc119, fixed = TRUE) && grepl("counted once with it", rc119, fixed = TRUE) })
expect("Round 119 (I-126a-c): the Check summary names checks not run; palindromic note says whether frequencies exist and what harmonisation does; the ancestry card points to the frequency check", {
  d <- data.frame(snp = paste0("rs", 1:4), ea = c("A", "C", "A", "G"), oa = c("T", "G", "G", "T"), eaf = c(0.2, NA, 0.3, 0.4), beta = c(0.1, 0.2, 0.3, 0.4), se = 0.01, stringsAsFactors = FALSE)
  v <- tryCatch(dataset_validate(d), error = function(e) NULL); tx <- if (is.null(v)) "" else paste(v$found, collapse = " ")
  grepl("function nbSummary(C6)", js119, fixed = TRUE) && grepl("esc(nbSummary(C6))", js119, fixed = TRUE) && grepl("function ancEafNote(fc)", js119, fixed = TRUE) &&
    !grepl("This app does not verify ancestry.", js119, fixed = TRUE) && grepl("Allele frequencies are present for 1 of them", tx, fixed = TRUE) })
# Round 119 L1 (I-120 to I-124): one identity for every dataset
mk_rec119 <- function(nm, src, facts, extra = list()) { d <- file.path(library_dir(), nm); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(c(list(trait = nm, facts = facts, source = src), extra), auto_unbox = TRUE, null = "null"), file.path(d, "recipe.json")) }
mk_rec119("Insom alzh", list(type = "opengwas", id = "ukb-b-3957", trait = "Sleeplessness / insomnia", population = "European", sex = "Males and Females", sample_size = 462341, author = "Ben Elsworth", consortium = "MRC-IEU", year = 2018, pmid = "", unit = "SD", build = "HG19/GRCh37", nsnp = 9851867, downloaded_at = "2026-12-10 10:00:00"),
  list(kind = "continuous", ancestry = "EUR", build = "37", n = 462341))
mk_rec119("Alzh Insom noproxy", list(type = "opengwas", id = "finn-b-G6_ALZHEIMER", trait = "Alzheimer disease", population = "European", sex = "Males and Females", ncase = 3899, ncontrol = 214893, author = "NA", consortium = "NA", year = 2021, pmid = "", build = "HG19/GRCh37", nsnp = 16380454),
  list(kind = "binary", ancestry = "EUR", build = "37"))
mk_rec119("Alzh copy", list(type = "opengwas", id = "ieu-b-2", trait = "Alzheimer disease", population = "European", sample_size = 63926, author = "Kunkle BW", year = 2019, pmid = "30820047"), list(kind = "binary", ancestry = "EUR"))
mk_rec119("my file", list(), list(kind = "continuous", ancestry = "EUR", build = "37", n = 1000, unit = "mmol/L"), list(original = list(file = "ldl_gwas.tsv.gz")))
dx <- ds_identity("lib:Insom alzh"); dy <- ds_identity("lib:Alzh Insom noproxy"); dfl <- ds_identity("lib:my file")
expect("Round 119 L1: a dataset is named by its source trait and ID, never the Data library name", identical(dx$label, "Sleeplessness / insomnia (OpenGWAS ukb-b-3957)") && identical(dx$run_id, "ukb-b-3957") && !grepl("Insom alzh", dx$label, fixed = TRUE))
expect("Round 119 I-124: an import without a stated trait is named by its original file name, not the library label", identical(dfl$trait, "ldl_gwas") && identical(dfl$run_id, "file:ldl_gwas.tsv.gz") && !grepl("my file", dfl$label, fixed = TRUE))
expect("Round 119 I-121: runs carry dataset IDs and labels, sensitivity tags kept, simulated traits unchanged",
  identical(ds_run_side("Insom alzh [without 2]", "lib:Insom alzh")$label, "Sleeplessness / insomnia (OpenGWAS ukb-b-3957) [without 2]") && identical(ds_run_side("x", "lib:Insom alzh|lib:my file")$id, "ukb-b-3957|file:ldl_gwas.tsv.gz") &&
  identical(ds_run_side("Demo exposure", "demo:simulated-exposure")$label, "Demo exposure") && identical(ds_lib_id("ukb-b-3957"), "lib:Insom alzh"))
expect("Round 119 I-121: pair folders are named from the dataset IDs", identical(pair_folder_name(1, dx$label, dy$label), "P01_ukb-b-3957__to__finn-b-G6-ALZHEIMER") && identical(pair_folder_name(3, "BMI (old)", "Y"), "P03_BMI-old__to__Y"))
expect("Round 119 I-121: studio_run relabels input and steiger input before the scripts are written", grepl("rx <- ds_run_side(exposure_label, input$exposure_id)", paste(deparse(studio_run), collapse = " "), fixed = TRUE))
sx <- ds_spec_text(dx); sy <- ds_spec_text(dy)
expect("Round 119 I-122: the exposure facts give resource, author, ancestry, sex, N, unit with the PHESANT note, variants and build", grepl("UK Biobank, MRC-IEU GWAS pipeline", sx, fixed = TRUE) && grepl("Elsworth B, et al. 2018", sx, fixed = TRUE) &&
  grepl("sample size 462,341", sx, fixed = TRUE) && grepl("ordered categorical", sx, fixed = TRUE) && grepl("9,851,867 variants", sx, fixed = TRUE) && grepl("GRCh37 (hg19) as reported by OpenGWAS", sx, fixed = TRUE) && grepl("males and females", sx, fixed = TRUE))
expect("Round 119 I-122: the outcome facts give FinnGen R5, cases, controls and total, binary scale; NA author is left out", grepl("FinnGen, release R5", sy, fixed = TRUE) && grepl("3,899 cases and 214,893 controls (total 218,792)", sy, fixed = TRUE) && grepl("log-odds", sy, fixed = TRUE) && !grepl("NA", sy, fixed = TRUE))
expect("Round 119 I-122: an imported file says its facts were declared", grepl("as declared at import", ds_spec_text(dfl), fixed = TRUE) && grepl("file ldl_gwas.tsv.gz", ds_spec_text(dfl), fixed = TRUE) && grepl("mmol/L", ds_spec_text(dfl), fixed = TRUE))
cx119 <- .ctx_display(list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", exName = "Insom alzh", outName = "Alzh Insom noproxy")))
cx119b <- .ctx_display(list(p = list(ex = "lib:Alzh copy", out = "lib:Alzh Insom noproxy", exName = "Alzh copy", outName = "Alzh Insom noproxy")))
expect("Round 119 I-124: texts use the source trait; two datasets of one trait are told apart by ID and year, never by library names", identical(cx119$p$exName, "Sleeplessness / insomnia") && identical(cx119$p$outName, "Alzheimer disease") &&
  grepl("(OpenGWAS ieu-b-2; 2019)", cx119b$p$exName, fixed = TRUE) && grepl("finn-b-G6_ALZHEIMER", cx119b$p$outName, fixed = TRUE) && !grepl("copy|noproxy", paste(cx119b$p$exName, cx119b$p$outName)))
expect("Round 119 I-120: document titles come from the datasets, not the study name", { ti <- study_title_from(list(cx119)); startsWith(ti, "Sleeplessness / insomnia (OpenGWAS ukb-b-3957; MRC-IEU, 2018) and Alzheimer disease (OpenGWAS finn-b-G6_ALZHEIMER") && !grepl("Insom", ti) } &&
  !grepl("basename(h$dir)", paste(deparse(build_package), collapse = " "), fixed = TRUE))
gk <- .gwas_refs(list(cx119))
expect("Round 119 I-123: OpenGWAS batches cite their resource (FinnGen; MRC-IEU pipeline and UK Biobank), never Unknown authors", all(c("kurki2023", "mitchell2019", "sudlow2015") %in% gk) && !any(grepl("^gwas_", gk)) &&
  identical(au_vancouver("Ben Elsworth"), "Elsworth B") && identical(au_vancouver("Kunkle BW"), "Kunkle BW") && identical(au_vancouver("FinnGen consortium"), "FinnGen consortium") && !grepl("n.d..", ref_text(REFS$knigge), fixed = TRUE))
dsh <- ds_sheet(list(c(cx119, list(out_id = "lib:Alzh Insom noproxy"))))
expect("Round 119 I-122: the supplement Datasets sheet has one row per dataset with ID, trait, cases and build", nrow(dsh) == 2L && identical(dsh$dataset_id, c("ukb-b-3957", "finn-b-G6_ALZHEIMER")) && dsh$cases[2] == 3899 && grepl("GRCh37", dsh$genome_build[1]))
expect("Round 119 I-126d: the Check page and validation show the library name with the source trait and ID", identical(ds_check_name("lib:Insom alzh", "Insom alzh"), "Insom alzh (Sleeplessness / insomnia, ukb-b-3957)") &&
  identical(ds_check_name("demo:x", "Demo"), "Demo") && grepl("const dsX = (x) => x.exposure_ds || x.exposure", js119, fixed = TRUE) && grepl("exposure_ds = ds_check_name(exp_id", paste(deparse(pair_facts), collapse = " "), fixed = TRUE))
expect("Round 119 I-124: the import wizard asks for the trait as the GWAS names it, it is saved, and it names the dataset", grepl("id=\"f_strait\"", js119, fixed = TRUE) && grepl("S.imp.facts.source_trait = t.value.trim()", js119, fixed = TRUE) &&
  grepl("facts$source_trait <- if", paste(deparse(import_save), collapse = " "), fixed = TRUE) && identical(ds_identity_recipe(list(trait = "lib1", facts = list(source_trait = "LDL cholesterol"), original = list(file = "a.tsv")))$label, "LDL cholesterol (file a.tsv)"))
# Round 119 I-136, I-148, I-150, I-153: notes for the report
h119 <- studio_new("Notes 119")
expect("Round 119 I-150: a rescaling needs its unit and its source; a baseline risk must be a percentage", grepl("clinical unit", err_of(annot_set(h119, "rescale", "P01", list(sd = 30)))) && grepl("source of the standard deviation", err_of(annot_set(h119, "rescale", "P01", list(sd = 30, unit = "mg/dL")))) &&
  grepl("percentage between 0 and 100", err_of(annot_set(h119, "rescale", "P01", list(baseline = 150)))))
expect("Round 119 I-153: an observational estimate needs a type, an interval that contains it, a ratio above 0 and a source", grepl("Choose the type", err_of(annot_set(h119, "obs", "P01", list(est = 1)))) && grepl("lower limit", err_of(annot_set(h119, "obs", "P01", list(type = "OR", est = 1.2, lo = 1.3, hi = 1.4, cite = "x")))) &&
  grepl("above 0", err_of(annot_set(h119, "obs", "P01", list(type = "OR", est = 0.2, lo = -0.1, hi = 0.5, cite = "x")))) && grepl("source of the observational", err_of(annot_set(h119, "obs", "P01", list(type = "OR", est = 1.2, lo = 1.1, hi = 1.4)))))
annot_set(h119, "rescale", "P01", list(sd = "30", unit = "mg/dL", cite = "Smith 2020, Table 1", per = "10", baseline = "5", base_cite = "registry 2019")); annot_set(h119, "obs", "P01", list(type = "HR", est = 1.3, lo = 1.1, hi = 1.5, cite = "Doe 2018, PMID 1", population = "European adults"))
ce119 <- data.frame(method = "ivw_mre", estimand = "causal_effect", estimate = 0.2, se = 0.05, ci_lower = 0.1, ci_upper = 0.3, ci_level = 0.95, p = 1e-4, scale = "log_or", stringsAsFactors = FALSE)
cxr <- list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", exName = "Sleeplessness / insomnia", outName = "Alzheimer disease", folder = "P01"), ce = ce119)
rf <- rescale_facts(cxr, annot_get(h119))
expect("Round 119 I-150: per 10 mg/dL with the SD source, absolute risk from the baseline, each marked as rescaling", !is.null(rf) && any(grepl("per 10 mg/dL", rf$text)) && any(grepl("Smith 2020, Table 1", rf$text)) && any(grepl(sprintf("OR %.3f", exp(0.2 * 10 / 30)), rf$text, fixed = TRUE)) &&
  any(grepl(sprintf("risk of %.2f%%", 100 * .risk_from_or(exp(0.2), 0.05)), rf$text, fixed = TRUE)) && any(grepl("adds no information", rf$text)) && nrow(rf$rows) == 2L)
mk_rec119("Bin x", list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease", ncase = 60801, ncontrol = 123504), list(kind = "binary", ancestry = "EUR"))
rb <- rescale_facts(list(p = list(ex = "lib:Bin x", out = "lib:Alzh Insom noproxy", exName = "Coronary heart disease", outName = "Alzheimer disease", folder = "P02"), ce = ce119), annot_get(h119))
expect("Round 119 I-150: a binary exposure gets the per-doubling estimate (beta x ln 2) with the Burgess-Labrecque caution", !is.null(rb) && grepl(sprintf("OR %.3f", exp(0.2 * log(2))), rb$text[1], fixed = TRUE) && grepl("liability", rb$text[1]) && grepl("Burgess 2018", rb$text[1]))
of <- obs_facts(cxr, annot_get(h119))
expect("Round 119 I-153: the observational estimate is set beside the MR one with a warning that an HR is not an OR", !is.null(of) && grepl("Doe 2018, PMID 1", of$text) && grepl("the same direction", of$text) && grepl("rare", of$text) && isTRUE(of$same))
cxm <- function(i, pv) { e <- ce119; e$p <- pv; list(p = list(exName = paste0("X", i), outName = "Y"), ce = e) }
mtd119 <- mt_table(list(cxm(1, 1e-4), cxm(2, 0.02), cxm(3, 0.6))); mtx <- mt_text(mtd119)
expect("Round 119 I-136: Bonferroni and BH q values over the primary tests, the count and threshold stated, the old no-correction line gone", attr(mtd119, "m") == 3L && isTRUE(all.equal(mtd119$p_bonferroni, c(3e-4, 0.06, 1))) && isTRUE(all.equal(mtd119$q_bh, p.adjust(c(1e-4, 0.02, 0.6), "BH"))) &&
  grepl("3 tests", mtx$methods) && grepl("0.0167", mtx$methods) && grepl("1 of 3 tests", mtx$results) && is.null(mt_text(mt_table(list(cxm(1, 0.01))))) && grepl("setdiff(txt$limitations, \"No correction for multiple testing", paste(deparse(build_package), collapse = " "), fixed = TRUE))
pr119 <- protocol_write(h119, list(list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger"), pthr = 5e-8, params = list(ci_level = 0.95))))
pf <- file.path(h119$dir, unlist(pr119$files)[1])
expect("Round 119 I-148: the analysis plan is written as Markdown (and PDF) with its SHA256, naming datasets by trait and ID", file.exists(pf) && identical(unlist(pr119$sha256)[1], sha256_file(pf)) && any(grepl("Sleeplessness / insomnia (OpenGWAS ukb-b-3957)", readLines(pf), fixed = TRUE)) && any(grepl("OSF", readLines(pf))))
dv <- deviation_rows(h119, list(list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger", "wm"), pthr = 5e-8, ci = 0.95))), list(list(label = "without 2 variants")))
annot_set(h119, "devs", dv$item[1], "a reviewer asked for the weighted median"); dv2 <- deviation_rows(h119, list(list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger", "wm"), pthr = 5e-8, ci = 0.95))), list())
expect("Round 119 I-148: deviations list changed methods and post-hoc sensitivity sets, with the typed reason in the text and STROBE 9b", nrow(dv) == 2L && grepl("^methods of", dv$item[1]) && dv$done[2] == "added after results were seen" &&
  grepl("a reviewer asked", deviation_text(protocol_get(h119), dv2)) && grepl("plan$protocol", paste(deparse(strobe_rows), collapse = " "), fixed = TRUE) && is.null(protocol_write(h119, list(list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy")))$pairs[[1]]$x))
expect("Round 119 I-148: the first plan stays the reference and later ones are kept as versions; the plan is written before the first run", length(protocol_get(h119)$versions) == 2L && identical(protocol_get(h119)$at, pr119$at) && grepl("protocol_write(rv$h, a$pairs)", app119, fixed = TRUE))
expect("Round 119 notes card: Publish step shows plan, deviations, BH choice and per-pair notes; Results shows the rescaled lines", grepl("function notesCard()", js119, fixed = TRUE) && grepl("notesCard() + jpSection() + '<section>", js119, fixed = TRUE) && grepl("rescaleStrip() + proxyStrip(pair, pay) + adviceBlock", js119, fixed = TRUE) && grepl("annot_screen(rv$h)", app119, fixed = TRUE))
# Round 119 I-127, I-128 (L3): palindromic variants, before and after; one shared variant table
d127 <- data.frame(variant_id = paste0("rs", 1:6), ea = c("A", "A", "C", "A", "G", "A"), oa = c("T", "T", "G", "T", "A", "G"), beta_x = c(.1, .1, .1, .1, .1, .1), se_x = .01, eaf_x = c(.2, .45, .3, NA, .3, .3),
  beta_y = c(.02, .02, -.02, .02, .02, .02), se_y = .01, eaf_y = c(.21, .44, .72, .2, .3, .3), p_x = 1e-10, p_y = .1, n_x = 1, n_y = 1, harmonise_action = c("aligned", "dropped_palindromic", "aligned", "dropped_palindromic", "aligned", "aligned"),
  mr_keep = c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE), stringsAsFactors = FALSE)
pv127 <- c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
tb127 <- pal_table(d127, pv127)
expect("Round 119 I-127B: every palindromic variant is listed, kept or dropped, with the reason in plain words", length(tb127) == 4L && identical(vapply(tb127, `[[`, "", "what"), c("kept_aligned", "drop_maf", "kept_aligned", "drop_nofreq_x")) &&
  grepl("4 palindromic (A/T or C/G): 2 kept", pal_summary(tb127), fixed = TRUE) && grepl("minor allele frequency above the cut-off", pal_summary(tb127)) && is.finite(tb127[[2]]$w_share) && tb127[[2]]$w_share > 0)
r30 <- pal_rule(d127, pv127, 0.30); r46 <- pal_rule(d127, pv127, 0.46); rfw <- pal_rule(d127, pv127, 0.42, "forward")
expect("Round 119 I-127E: a lower cut-off drops rs3 (MAF 0.30), a higher one aligns rs2 by its frequencies, forward strand keeps the variant without frequency; 0.42 changes nothing", identical(r30$mr_keep, c(TRUE, FALSE, FALSE, FALSE, TRUE, TRUE)) &&
  isTRUE(r46$mr_keep[2]) && identical(r46$harmonise_action[2], "aligned") && isTRUE(rfw$mr_keep[4]) && identical(pal_rule(d127, pv127, 0.42)$mr_keep, d127$mr_keep) && grepl("between 0.30 and 0.49", err_of(pal_rule(d127, pv127, 0.2))))
d127b <- d127; d127b$harmonise_action[3] <- "dropped_palindromic"; d127b$mr_keep[3] <- FALSE; d127b$eaf_x[3] <- 0.43; d127b$eaf_y[3] <- 0.56
r46b <- pal_rule(d127b, pv127, 0.46)
expect("Round 119 I-127E: frequencies on opposite sides of 0.5 flip the outcome strand when the higher cut-off rescues a variant", isTRUE(r46b$mr_keep[3]) && identical(r46b$harmonise_action[3], "flipped") && r46b$beta_y[3] == 0.02 && abs(r46b$eaf_y[3] - 0.44) < 1e-12)
pay127 <- list(estimates = list(list(method = "ivw_mre", estimand = "causal_effect", estimate = 0.2, ci_lower = 0.1, ci_upper = 0.3, p = 0.001, scale = "beta")), variants = lapply(1:4, function(i) list(keep = TRUE)))
pay127b <- list(estimates = list(list(method = "ivw_mre", estimand = "causal_effect", estimate = -0.05, ci_lower = -0.2, ci_upper = 0.1, p = 0.5, scale = "beta")), variants = lapply(1:3, function(i) list(keep = TRUE)))
pf127 <- pal_facts(list(p = list(folder = "P01", exName = "X", outName = "Y"), pay = pay127, ledger = list(pal_table = tb127, harmonise_action = 2), harm_sens = list(list(action = 3, kind = "harm3", pay = pay127b))))
expect("Round 119 I-127F: the package gets the palindromic table, the comparison rows with change and a sentence saying the conclusion changes", nrow(pf127$table) == 4L && nrow(pf127$rows) == 2L && isTRUE(pf127$rows$direction_changes[2]) && grepl("-125% from the primary", pf127$results, fixed = TRUE) &&
  grepl("changed the direction or the significance", pf127$results) && grepl("action 3", pf127$rows$set[2]) && grepl("0.42", PAL_METHODS_TEXT))
tf127 <- tempfile(fileext = ".pdf"); grDevices::pdf(tf127); ok127 <- tryCatch({ draw_pal_forest(pf127$rows); .draw_scatter(data.frame(bx = c(.1, .2), by = c(.02, .05), sy = .01, pal = c(TRUE, FALSE)), list(list(name = "IVW", col = "blue", lty = 1, a = 0, b = .2)), "x", "y"); TRUE }, error = function(e) FALSE); grDevices::dev.off()
expect("Round 119 I-127D: the forest of the sets and the scatter with the palindromic marker draw; legends name the orange triangles", ok127 && is_pal("A", "T") && !is_pal("A", "G") && grepl("orange triangles", .pal_leg(list(kept = data.frame(pal = c(TRUE, FALSE))))))
expect("Round 119 I-127A, C: the Check card and table, the Palindromic variants card with one compare button and options, the plain set names", grepl("'What happened to the variants'", js119, fixed = TRUE) && grepl("function vPal()", js119, fixed = TRUE) && grepl("Compare with and without palindromic variants", js119, fixed = TRUE) &&
  grepl("actions: [1, 3]", js119, fixed = TRUE) && grepl("PAL_NAME = { 1: 'All palindromic variants kept'", js119, fixed = TRUE) && grepl("acts <- if (!is.null(pal)) 2L else as.integer(unlist(a$actions %||% a$action))", app119, fixed = TRUE))
expect("Round 119 I-128: one variant table with closed groups, weight share, F, strongest, sort, search, ticks, instant IVW preview and warnings", grepl("function vGroups(key, groups, opts)", js119, fixed = TRUE) && grepl("of the IVW weight, mean F", js119, fixed = TRUE) && grepl("Without these ' + sel.length", js119, fixed = TRUE) &&
  grepl("include the strongest instrument", js119, fixed = TRUE) && grepl("more than 20%", js119, fixed = TRUE) && grepl("each is counted once", js119, fixed = TRUE) && grepl("case 'vg_sort'", js119, fixed = TRUE) && grepl("dataset.a === 'vg_q'", js119, fixed = TRUE))
# Round 119 I-116: instruments found through an outcome proxy and the IVW estimate without them
k116 <- data.frame(variant_id = paste0("rs", 1:4), beta_x = c(.1, .2, .15, .1), beta_y = c(.01, .03, .02, .05), se_y = .01, stringsAsFactors = FALSE)
pe116 <- proxy_effect(k116, list(list(id = "rs4", proxy = "rs99"), list(id = "rs7", proxy = "rs98")))
w116 <- sum(k116$beta_x[1:3]^2 * (k116$beta_y[1:3] / k116$beta_x[1:3]) / k116$se_y[1:3]^2 * k116$beta_x[1:3]^0) / sum(k116$beta_x[1:3]^2 / k116$se_y[1:3]^2)
expect("Round 119 I-116: only proxied instruments that were used count; the estimate without them matches IVW on the rest", pe116$n == 1L && identical(pe116$list[[1]]$proxy, "rs99") && abs(pe116$without$b - w116) < 1e-12 && pe116$change_pct < 0 && proxy_effect(k116, NULL)$n == 0L)
px116 <- proxy_facts(list(p = list(folder = "P01", exName = "X", outName = "Y"), ledger = list(proxies = list(list(id = "rs4", proxy = "rs99"))), kept = data.frame(id = k116$variant_id, bx = k116$beta_x, by = k116$beta_y, sy = k116$se_y), est = data.frame(ci_level = 0.95)))
expect("Round 119 I-116: the report names the proxy, gives both estimates and the change; the workbook gets a Proxies row; Check and Results show it", nrow(px116$rows) == 1L && grepl("rs4 via rs99", px116$results, fixed = TRUE) && grepl("without it", px116$results, fixed = TRUE) && grepl("% change", px116$results, fixed = TRUE) &&
  grepl("'Instruments found through a proxy'", js119, fixed = TRUE) && grepl("proxyStrip(pair, pay)", js119, fixed = TRUE) && grepl("sheets[[\"Proxies\"]]", paste(readLines("prototype/engine/report_core.R"), collapse = "\n"), fixed = TRUE))
# Round 119 I-128: grouped lists on the ties, outlier and allele-frequency screens; per-variant details in the workbook
wv128 <- .wb_vars(list(vars = data.frame(id = c("rs1", "rs2", "rs3"), bx = c(.1, .2, .1), by = c(.01, .02, .03), sx = .01, sy = .01, keep = c(TRUE, TRUE, FALSE), pal = c(TRUE, FALSE, FALSE)), ledger = list(proxies = list(list(id = "rs2", proxy = "rs9")))))
expect("Round 119 I-128: the variants sheet gives F, the IVW weight share of the used variants, palindromic and proxy columns", abs(sum(wv128$ivw_weight_share, na.rm = TRUE) - 1) < 1e-12 && is.na(wv128$ivw_weight_share[3]) && identical(wv128$palindromic, c(TRUE, FALSE, FALSE)) && identical(wv128$outcome_proxy, c("", "rs9", "")) && !("pal" %in% names(wv128)))
expect("Round 119 I-128: ties, outlier sets and allele-frequency flags open as closed groups; absent variants are named", grepl("vGroups('ties_' + pair.folder", js119, fixed = TRUE) && grepl("vGroups('out_' + pair.folder", js119, fixed = TRUE) && grepl("vGroups('eaf_' + pair.folder", js119, fixed = TRUE) && grepl("Not in this analysis, so no numbers here", js119, fixed = TRUE))
# Round 119 L2: labelled variant sets share one path (leave-proxies-out, palindromic cut-off)
expect("Round 119 L2: the proxy and cut-off sets get plain labels and run through the shared variant-set path", identical(.sens_label(list(kind = "proxy", remove = list("rs4"))), "Without the 1 instrument found through an outcome proxy") &&
  grepl("MAF cut-off 0.35", .sens_label(list(kind = "palcut", pal = list(cut = 0.35)))) && grepl("rec$kind <- a$kind", app119, fixed = TRUE) && grepl("case 'run_proxy'", js119, fixed = TRUE) && grepl("kind: 'proxy', why: 'found through an outcome proxy'", js119, fixed = TRUE))
# Round 119 L4, I-140: dated lookup cache in the study; nearest gene of every instrument
sd140 <- file.path(tempdir(), "s140"); unlink(sd140, recursive = TRUE); dir.create(sd140); calls140 <- 0L
be140 <- list(annot = function(ids, build) { calls140 <<- calls140 + length(ids); data.frame(rsid = ids, chr = "1", pos = 100, gene = paste0("G", seq_along(ids)), distance_kb = c(0, 12.5)[seq_along(ids) %% 2 + 1], biotype = "protein_coding", consequence = "intron_variant", stringsAsFactors = FALSE) })
g1 <- genes_lookup(sd140, c("rs1", "rs2", "1:200"), "GRCh37", be140); g2 <- genes_lookup(sd140, c("rs1", "rs2", "rs3"), "GRCh37", be140)
expect("Round 119 L4: only missing items are fetched, every answer keeps its access date and source, rsID-less variants are skipped", calls140 == 3L && length(g2$items) == 3L && identical(g1$skipped, "1:200") && nzchar(g2$items$rs1$accessed) && grepl("Ensembl VEP REST GRCh37", g2$items$rs1$version) && file.exists(lookup_file(sd140, GENE_SRC("GRCh37"))))
g3 <- genes_lookup(sd140, c("rs1", "rs9"), "GRCh37", list(annot = function(ids, build) stop("timeout")))
g4 <- genes_lookup(sd140, c("rs1", "rs8"), "GRCh37", be140, offline = TRUE)
expect("Round 119 L4: an unreachable source or offline mode keeps the cached answers and names what was not looked up", length(g3$items) == 1L && identical(g3$missing, "rs9") && grepl("Could not reach the source", g3$error) && identical(g4$missing, "rs8") && grepl("Offline", g4$error))
gc140 <- genes_cached(sd140); wv140 <- .wb_vars(list(vars = data.frame(id = c("rs1", "rs7"), bx = .1, by = .01, sx = .01, sy = .01, keep = TRUE, pal = FALSE), ledger = list()), gc140)
expect("Round 119 I-140: cached genes reach the variants sheet (gene, distance, biotype, source and date) or say not looked up; Methods sentence; screen bar and gene column", length(gc140) == 3L && wv140$nearest_gene[1] == gc140$rs1$gene && identical(wv140$nearest_gene[2], "not looked up") && grepl("Ensembl VEP GRCh37", wv140$gene_source[1]) &&
  grepl("for 1 of the 2 instruments", genes_text(sd140, list(list(kept = data.frame(id = c("rs1", "rs7")))))) && grepl("function geneBar(pay)", js119, fixed = TRUE) && grepl("case 'genes_lookup'", js119, fixed = TRUE) && grepl("genes = tryCatch(genes_cached(h$dir)", app119, fixed = TRUE))
# Round 119 I-118: instrument screen for other traits (mocked sources)
n118 <- 0L; asc118 <- function(rs, tr, efo, p, ea) list(list(query_snp = rs, trait = tr, efo = tr, efo_id = efo, study = "GCST1", pmid = "123", author = "A", ea = ea, beta = 0.1, se = NA, p = p, dataset_id = "GCST1", gene = "G", catalogue = "GWAS", source = "GWAS Catalog"))
be118 <- list(gc_assoc = function(rs) { n118 <<- n118 + 1L; switch(rs, rs1 = asc118("rs1", "Coronary artery disease", "EFO_0001645", 1e-10, "A"), rs7 = asc118("rs7", "Systolic blood pressure", "EFO_0006335", 1e-8, "C"), rs2 = asc118("rs2", "Alzheimer disease", "MONDO_0004975", 1e-9, "A"), list()) },
  gc_region = function(chr, s, e) c("rs1", "rs5"),
  phewas = function(v, p, jwt) { n118 <<- n118 + 1L; data.frame(id = c("eqtl-a-ENSG1", "ieu-a-2", "met-a-1"), trait = c("ENSG1 expression", "Body mass index", "Glucose"), rsid = c("rs1", "rs2", "rs3"), ea = "A", nea = "G", beta = c(.1, -.2, .3), se = .01, p = c(1e-9, 1e-6, 1e-7), n = 1000, chr = "1", position = c(100, 200, 300), stringsAsFactors = FALSE) },
  ens_rsid = function(chr, pos, build) "rs9", ens_gene = function(g, build) list(chr = "16", start = 1, end = 1000, symbol = g, id = "ENSG1"),
  ens_var = function(ids, build) { n118 <<- n118 + 1L; stats::setNames(lapply(ids, function(i) list(chr = "1", pos = if (build == "GRCh37") 100 else 110, alleles = "A/G", consequence = "intron_variant", maf = .2, minor = "G", AFR = "A=0.500", AMR = NA, EAS = NA, EUR = "A=0.800", SAS = NA)), ids) },
  ldproxy = function(rs, pop, r2, tok, build) { n118 <<- n118 + 1L; if (rs == "rs1") list(list(proxy = "rs7", r2 = 0.9, alleles = "A=C,G=T")) else list() }, ols_anc = function(e) if (grepl("0006335", e)) c("measurement", "cardiovascular measurement") else c("disease", "cardiovascular disease"))
gb118 <- list(annot = function(ids, build) data.frame(rsid = ids, chr = "1", pos = 100, gene = "G1", distance_kb = 0, biotype = "protein_coding", consequence = "intron_variant", protein_change = NA_character_, stringsAsFactors = FALSE))
expect("Round 119 I-118 A-D: settings are checked (query, P, region size, proxies, catalogues)", grepl("at most 1 Mb", err_of(screen_settings_clean(list(query = "region", items = "1:1-2000000")))) && grepl("above 0 and at most 1", err_of(screen_settings_clean(list(p_mode = "custom", p = "2")))) &&
  grepl("between 0.5 and 1", err_of(screen_settings_clean(list(proxies = list(on = TRUE, pop = "EUR", r2 = 0.3))))) && grepl("at least one catalogue", err_of(screen_settings_clean(list(catalogues = list())))) && identical(screen_settings_clean(list(query = "list", items = "rs1, 16:53800954"))$items, c("rs1", "16:53800954")))
sd118 <- file.path(tempdir(), "s118"); unlink(sd118, recursive = TRUE); dir.create(sd118); ldlink_token_set("abc123")
st118 <- list(catalogues = list("GWAS", "eQTL", "mQTL", "methQTL"), p_mode = "bonferroni", proxies = list(on = TRUE, pop = "EUR", r2 = 0.8), sources = list("opengwas", "gwascatalog"))
r118 <- screen_run(sd118, st118, c("rs1", "rs2", "rs3", "rs4"), jwt = "tok", backend = be118, gene_backend = gb118, own = "ieu-a-2", qtraits = c("Body mass index", "Alzheimer disease"))
h118 <- r118$hits; px <- h118[h118$trait == "Systolic blood pressure", ]
expect("Round 119 I-118 G, D, K: hits from both sources, proxies mapped to the queried variant with aligned alleles, own dataset left out, relatives apart, EFO categories", nrow(h118) == 5L && px$query_snp == "rs1" && px$proxy_snp == "rs7" && px$ea_aligned == "A" && px$r2 == 0.9 &&
  !("ieu-a-2" %in% h118$dataset_id) && isTRUE(h118$related[h118$trait == "Alzheimer disease"]) && px$category == "Cardiovascular measurements" && h118$category[h118$trait == "Coronary artery disease"] == "Cardiovascular disease" && "eQTL" %in% h118$catalogue && "mQTL" %in% h118$catalogue)
expect("Round 119 I-118 C, F, J: Bonferroni threshold over the queried variants, annotation in both builds with frequencies and genes, methQTL said plainly, sources dated", abs(r118$p_used - 0.05 / 4) < 1e-15 && identical(r118$annot$pos_grch38[1], "1:110") && identical(r118$annot$freq_EUR[1], "A=0.800") && identical(r118$annot$gene[1], "G1") &&
  any(grepl("methQTL", r118$notes)) && grepl("GWAS Catalog REST API v2", r118$sources$gwascatalog) && grepl("LDlink", r118$sources$proxies))
n0 <- n118; r118b <- screen_run(sd118, st118, c("rs1", "rs2", "rs3", "rs4"), jwt = "tok", backend = be118, gene_backend = gb118, own = "ieu-a-2", qtraits = "Alzheimer disease")
r118c <- screen_run(sd118, c(st118[setdiff(names(st118), "p_mode")], list(p_mode = "1e-5")), c("rs1", "rs5"), jwt = NULL, backend = be118, gene_backend = gb118, offline = TRUE); ldlink_token_set(NULL)
expect("Round 119 I-118 L: a rerun reads the cache without querying; offline and without a token the screen says what was not searched", n118 == n0 && nrow(r118b$hits) == 5L && any(grepl("OpenGWAS token", r118c$notes)) && any(grepl("Offline", r118c$notes)))
rg118 <- screen_run(sd118, list(query = "gene", items = "FTO", catalogues = list("GWAS"), sources = list("gwascatalog")), backend = be118, gene_backend = gb118)
expect("Round 119 I-118 A: a gene is turned into its region and the region into its variants", identical(rg118$regions, "16:1-1000") && setequal(rg118$variants, c("rs1", "rs5")))
ch118 <- list(list(name = "drop cardio", categories = list("Cardiovascular disease"), traits = list(), p = 1, proxies = FALSE, variants = list("rs4")))
d118 <- screen_choice_drop(r118, ch118[[1]]); dec118 <- screen_decisions(r118, ch118); f118 <- screen_write(sd118, "P01_x__to__y", r118, ch118)
expect("Round 119 I-118 K, N, P: a saved choice drops ticked categories and chosen variants, never relatives; decisions per variant; files in the pair folder", setequal(d118$ids, c("rs1", "rs4")) && identical(d118$why$rs4, "chosen one by one") && sum(dec118$decision == "drop") == 2L &&
  all(c("screen_hits.csv", "variant_annotation.csv", "screen_decisions.csv", "screen_settings.json") %in% f118))
sf118 <- screen_facts(list(p = list(folder = "P01_x__to__y", exName = "X", outName = "Y"), pay = list(estimates = list(list(method = "ivw_mre", estimand = "causal_effect", estimate = .2, ci_lower = .1, ci_upper = .3)))), list(res = r118, choices = lapply(ch118, function(z) { z$drop <- as.list(d118$ids); z })),
  list(list(choice = "drop cardio", label_text = "Instrument screen, drop cardio: without 2 variants", pay = list(estimates = list(list(method = "ivw_mre", estimand = "causal_effect", estimate = .1, ci_lower = 0, ci_upper = .2, p = .05))))))
expect("Round 119 I-118 P: Methods, Results and Limitations text and the five sheets of the package", grepl("analyst chose which traits count", sf118$methods) && grepl("Bonferroni", sf118$methods) && grepl("\"drop cardio\" dropped 2 variants", sf118$results, fixed = TRUE) && grepl("-50% from the primary", sf118$results, fixed = TRUE) &&
  grepl("horizontal pleiotropy from vertical", sf118$limits) && nrow(sf118$hits) == 5L && nrow(sf118$decisions) == 4L && nrow(sf118$sets) == 1L && any(sf118$settings$setting == "choice: drop cardio") && identical(.sens_label(list(kind = "screen", choice = "drop cardio", remove = list("rs1", "rs4"))), "Instrument screen, drop cardio: without 2 variants"))
expect("Round 119 I-118 screens: card on Check and Instrument review, form options, choices, compare queue, comparison columns, scatter marker, package tick", grepl("function screenCard(pair, ids)", js119, fixed = TRUE) && grepl("main + popBar() + manhBlock() + vScreenCheck() + lsum", js119, fixed = TRUE) && grepl("screenCard(pair, ((pay || {}).variants", js119, fixed = TRUE) &&
  grepl("case 'scr_cmp'", js119, fixed = TRUE) && grepl("send('run_sens', S.scrQueue.shift())", js119, fixed = TRUE) && grepl("'Weighted mode', 'MR-PRESSO', \"Cochran's Q\", 'I2GX', 'Mean F', 'Change'", js119, fixed = TRUE) && grepl("dropped by a saved screen choice", js119, fixed = TRUE) &&
  grepl("['screen', 'Instrument screen',", js119, fixed = TRUE) && grepl("Related to the exposure or outcome (shown apart, never counted)", js119, fixed = TRUE) && grepl("kept in memory for this session only, never saved", js119, fixed = TRUE) && grepl("screen_run = bg_go(\"screen_run\", a)", app119, fixed = TRUE))
expect("Round 119 I-118 K: an EFO measurement term is grouped as a measurement even when an ancestor names a disease", identical(screen_category(c("measurement", "lipid or lipoprotein measurement", "cardiovascular disease biomarker measurement")), "Lipids") && identical(screen_category(c("disease", "urinary system disorder")), "Kidney and urinary disorders"))
# Round 119 I-131: PheWAS-TT and PheWAS-PVE; I-130: population match; saved screen state round trip
v131 <- list(list(id = "rs1", bx = 0.05, sx = 0.005, eafx = 0.3, nx = 400000), list(id = "rs2", bx = 0.05, sx = 0.005, eafx = 0.3, nx = 400000), list(id = "rs3", bx = 0.05, sx = 0.005, eafx = NA, nx = 400000))
h131 <- data.frame(query_snp = c("rs1", "rs2", "rs2"), proxy_snp = NA, trait = c("Strong trait", "Weak trait", "GWAS Catalog trait"), related = FALSE, beta = c(0.2, 0.051, 0.3), se = c(0.005, 0.005, NA), n = c(400000, 400000, NA), dataset_id = c("ukb-d-1", "ukb-d-2", "GCST1"), catalogue = "GWAS", category = "Other", p = 1e-9, stringsAsFactors = FALSE)
f131 <- phewas_filters(v131, h131); px131 <- pve_shim(0.05, 0.005, 400000, 0.3)
expect("Round 119 I-131: PVE as Shim 2015; TT drops only a significantly stronger trait (Bonferroni over traits); PVE drops any larger one; hits without SE or N and variants without frequency are not compared", abs(px131 - (2 * .05^2 * .21) / (2 * .05^2 * .21 + .005^2 * 2 * 4e5 * .21)) < 1e-15 && identical(f131$tt, "rs1") && setequal(f131$pve, c("rs1", "rs2")) && f131$n_traits == 2L && abs(f131$threshold - 0.025) < 1e-15 &&
  f131$table$note[3] == "exposure frequency or N missing" && identical(phewas_filters(v131, h131, batches = "ukb-a")$n_traits, 0L))
st131 <- jsonlite::fromJSON(jsonlite::toJSON(list(res = list(hits = h131, variants = c("rs1", "rs2"), p_used = 1e-5, annot = data.frame(variant = "rs1")), filters = list(table = f131$table)), auto_unbox = TRUE, na = "null"), simplifyVector = FALSE)
sd131 <- screen_state_df(st131)
expect("Round 119 I-118: a screen read back from the study (lists of rows) becomes data frames again, so choices, filters and the package keep working", is.data.frame(sd131$res$hits) && nrow(sd131$res$hits) == 3L && is.logical(sd131$res$hits$related) && is.numeric(sd131$res$hits$beta) && is.data.frame(sd131$filters$table) && setequal(screen_choice_drop(sd131$res, list(traits = list("Strong trait")))$ids, "rs1"))
sf131 <- screen_facts(list(p = list(folder = "P01", exName = "X", outName = "Y"), pay = list(estimates = list())), list(res = c(sd131$res[setdiff(names(sd131$res), c("settings", "date", "sources", "notes"))], list(settings = screen_settings_clean(list()), date = "2026-12-14", sources = list(a = "x"), notes = list())), choices = list(), filters = c(f131, list(batches = "all", date = "2026-12-14"))))
expect("Round 119 I-131: the Methods text names both filters, the formula, our TT implementation and that neither paper states the statistic, the rG step not done and the paper's caution; references verified", isTRUE(sf131$filters) && grepl("trait-wide Steiger filter", sf131$methods) && grepl("Neither paper states the per-variant statistic", sf131$methods) && grepl("genetic correlation above 0.75", sf131$methods) && grepl("did not recover", sf131$methods) &&
  any(sf131$settings$setting == "phewas_tt_drops") && all(c("sutton2026", "darrous2024", "shim2015", "li2026") %in% names(REFS)) && identical(REFS$shim2015$pmid, "25898129") && grepl("case 'scr_filt'", js119, fixed = TRUE) && grepl("Sutton et al. 2026 dropped MAF 0.45 to 0.55", js119, fixed = TRUE))
p1 <- c(.1, .2, .3, .4, .5); expect("Round 119 I-130: Hudson Fst is 0 for equal frequencies and grows with the difference", fst_hudson(p1, p1) == 0 && fst_hudson(p1, p1 + .05) < fst_hudson(p1, p1 + .15) && is.na(fst_hudson(c(.1, .2), c(.1, .2))))
pm130 <- pop_match(list(id = "ukb-b-3957", ancestry = "European"), list(id = "finn-b-G6_ALZHEIMER", ancestry = "European"), data.frame(eaf_x = p1, eaf_y = p1 + .02, n_x = 4e5, n_y = 2e5))
expect("Round 119 I-130: UK Biobank against FinnGen is the same continent but another population, with an Fst clue; the same cohort and different continents are graded; the text says toward the null and cites Li 2026", pm130$grade == "population" && identical(pm130$cohort_x, "UK Biobank") && identical(pm130$cohort_y, "FinnGen") && is.finite(pm130$fst) && pm130$n_snps == 5L &&
  pop_match(list(id = "ukb-b-1"), list(id = "ukb-a-2"))$grade == "same" && pop_match(list(id = "x", ancestry = "European"), list(id = "bbj-a-1", ancestry = "East Asian"))$grade == "continent" && grepl("toward the null", pop_match_text(pm130)) && grepl("[Li 2026]", pop_match_text(pm130), fixed = TRUE) && identical(pop_match_text(list(grade = "same")), ""))
sd130 <- file.path(tempdir(), "s130"); unlink(sd130, recursive = TRUE); dir.create(sd130)
fk130 <- function(ids) stats::setNames(lapply(ids, function(i) { j <- as.integer(sub("rs", "", i)); list(freqs = list(FIN = list(A = p1[j] + .02), GBR = list(A = p1[j]), YRI = list(A = 1 - p1[j]))) }), ids)
pc130 <- pop_closest(sd130, data.frame(variant_id = paste0("rs", 1:5), ea = "A", eaf_x = p1, eaf_y = p1 + .02), fetch = fk130)
expect("Round 119 I-130: the closest 1000 Genomes subpopulation of each dataset (GBR for the exposure, FIN for the outcome) from cached panel frequencies", identical(pc130$x$best, "GBR") && identical(pc130$y$best, "FIN") && pc130$n == 5L)
expect("Round 119 I-130 wiring: pair facts carry the population match, MVMR facts one per exposure, the Ancestry row shows it, the closest-panel action and button exist, the report adds Limitations and Results text with Li 2026", grepl("popm = tryCatch(pop_match(", paste(deparse(pair_facts), collapse = " "), fixed = TRUE) && grepl("popm_each = lapply(", paste(deparse(mv_pair_facts), collapse = " "), fixed = TRUE) &&
  grepl("popTxt(fc)", js119, fixed = TRUE) && grepl("case 'popclose'", js119, fixed = TRUE) && grepl("main + popBar() + manhBlock() + vScreenCheck()", js119, fixed = TRUE) && grepl("BG_ACTIONS$pop_closest", app119, fixed = TRUE) && grepl("pop_closest = bg_go(", app119, fixed = TRUE) &&
  grepl("pmx <- Filter(", paste(deparse(build_package), collapse = " "), fixed = TRUE) && is.null(pop_facts(list(simulated = TRUE))))
expect("Round 119 I-131 wiring: the filter action saves two named choices and a CSV, and the screen card shows the trait-set choice", grepl("screen_filters = {", app119, fixed = TRUE) && grepl("phewas_filters.csv", app119, fixed = TRUE) && grepl("name = \"PheWAS-TT\"", app119, fixed = TRUE) && grepl("data-f=\"fbatch\"", js119, fixed = TRUE) && grepl("x <- screen_state_light(rv$h$con, k)", app119, fixed = TRUE))
# Round 119 L5, I-135, I-134: figure specs, SNP flow, instrument Manhattan and locus view
f5 <- fig_text(fig_pts(fig_line(fig_rect(fig_new(200, 100), 10, 10, 50, 20), c(10, 90), c(50, 50), arrow = TRUE), c(20, 30), c(60, 70), shape = c("circle", "triangle")), 100, 20, "A < B & C", 8, adj = 0.5)
s5 <- fig_svg(f5); b5 <- file.path(tempdir(), "l5fig"); w5 <- fig_write_spec(b5, f5)
expect("Round 119 L5: one figure spec gives SVG text (escaped, arrow marker, shapes) and the PDF, SVG and PNG files through the existing figure path", grepl("^<svg ", s5) && grepl("</svg>$", s5) && grepl("A &lt; B &amp; C", s5, fixed = TRUE) && grepl("marker-end", s5, fixed = TRUE) && grepl("<polygon", s5, fixed = TRUE) && file.exists(paste0(b5, ".pdf")) && abs(fig_mm(f5)[["w"]] - 200 * 25.4 / 72) < 1e-9)
led5 <- list(candidates = 1000L, below_threshold = 60L, instruments = 40L, clump = list(r2 = 0.001, kb = 10000, clumped = 18L, not_in_panel = 2L), threshold = 5e-8, in_outcome = 37L, missing_in_outcome = 3L, by_proxy = 2L, dropped_palindromic = 2L, dropped_mismatch = 1L, maf = list(min = 0.01, removed = 1L), kept = 33L)
fl5 <- snp_flow(led5, 33L); st5 <- fl5$steps
expect("Round 119 I-135: the SNP flow steps and removals add up (1000, 60, 40, 37 with 2 by proxy, 34, 33, F not applied, 33 final) and match the final instruments", identical(st5$n, c(1000L, 60L, 40L, 37L, 34L, 33L, 33L, 33L)) && identical(st5$removed[2:7], c(940L, 20L, 3L, 3L, 1L, 0L)) && isTRUE(fl5$ok) && grepl("2 through a proxy", st5$step[4]) && grepl("2 not in the LD panel", st5$reason[3]) && grepl("not applied", st5$reason[7]))
led5b <- led5; led5b$kept <- 31L; fl5b <- snp_flow(led5b, 33L)
expect("Round 119 I-135: a gap becomes an Other removals step, and a final count unlike the analysis is flagged; MVMR flows use the union and clumping counts; the figure draws every step", any(fl5b$steps$step == "Other removals") && isFALSE(fl5b$ok) && identical(snp_flow(list(mv = list(exposures = c("a", "b"), own = c(10L, 8L), union = 16L, clumped = 14L, final = 12L)))$steps$n, c(10L, 8L, 16L, 14L, 12L)) &&
  sum(vapply(flow_fig(fl5)$items, function(z) z$t == "rect", TRUE)) == nrow(st5) && is.null(snp_flow(NULL)))
v134 <- list(list(id = "rs1", bx = 0.1, sx = 0.01, px = 1e-20, keep = TRUE), list(id = "rs2", bx = 0.1, sx = 0.02, px = 1e-9, keep = FALSE), list(id = "rs3", bx = 0.1, sx = 0.01, keep = TRUE), list(id = "rs4", bx = 0.1, sx = 0.01, keep = TRUE))
md134 <- manhattan_data(v134, list(rs1 = "1:1000000", rs2 = "chr2:5000", rs3 = "X:300"), list(rs1 = list(gene = "FTO")))
expect("Round 119 I-134: Manhattan data from downloaded positions (chr prefix and X read, missing positions left out, P from beta/SE when absent), kept and removed marked, build on the axis", nrow(md134) == 3L && identical(md134$chr, c(1, 2, 23)) && identical(md134$kept, c(TRUE, FALSE, TRUE)) && abs(md134$p[3] - 2 * pnorm(-10)) < 1e-30 && grepl("Chromosome (positions on GRCh38)", fig_svg(manhattan_fig(md134, "GRCh38")), fixed = TRUE) && grepl(">FTO<", fig_svg(manhattan_fig(md134)), fixed = TRUE))
X134 <- data.frame(variant_id = c("rs1", "rs9", "rs8", "rs7"), chr = c("1", "1", "1", "2"), pos = c(1e6, 1.2e6, 2e6, 1e6), p = c(1e-20, 1e-4, 1e-3, 1e-2))
ld134 <- locus_data(X134, "1", 1e6, 500, "rs1", "rs1")
expect("Round 119 I-134: the locus view takes downloaded variants within 500 kb on the same chromosome and marks the instrument; wiring on Check, Methods, app and package", identical(ld134$id, c("rs1", "rs9")) && identical(ld134$instrument, c(TRUE, FALSE)) && grepl("rs1 (FTO)", fig_svg(locus_fig(ld134, "1", 1e6, genes = list(rs1 = list(gene = "FTO")))), fixed = TRUE) &&
  grepl("manhBlock() + vScreenCheck()", js119, fixed = TRUE) && grepl("main + flowBlock()", js119, fixed = TRUE) && grepl("case 'locus_go'", js119, fixed = TRUE) && grepl("locus_view = {", app119, fixed = TRUE) && grepl("snp_flow_", paste(deparse(build_package), collapse = " "), fixed = TRUE) && grepl("SNP flow", paste(deparse(build_package), collapse = " "), fixed = TRUE) && grepl("flow_svg = tryCatch(", paste(deparse(pair_facts), collapse = " "), fixed = TRUE))
# Round 119 I-157: on-screen forest plot of the palindromic comparison sets
if (nzchar(Sys.which("node"))) {
  f157 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); eval(grab('forestSvg'));",
    "const a = forestSvg([{ label: 'Primary', est: 0.2, lo: 0.1, hi: 0.3, n: 30, primary: true }, { label: 'No palindromic variants', est: 0.25, lo: 0.1, hi: 0.4, n: 26 }, null, { label: 'Missing', est: null, lo: 0.1, hi: 0.2, n: 1 }]);",
    "const b = forestSvg([{ label: 'Primary', est: 0.2, lo: 0.1, hi: 0.3, n: 30, primary: true }]);",
    "const c = forestSvg([{ label: 'A', est: 0.5, lo: 0.4, hi: 0.6, n: 3 }, { label: 'B', est: 0.7, lo: 0.6, hi: 0.8, n: 4 }], { log: true, xlab: 'Odds ratio' });",
    "global.PAL_NAME = { 1: 'All palindromic kept', 2: 'Ambiguous dropped', 3: 'No palindromic variants' }; global.fcol = (x) => Number(x).toFixed(3); global.causal = (pl) => pl.estimates;",
    "const e = (m, b, lo, hi) => ({ method: m, estimate: b, ci_lower: lo, ci_upper: hi, scale: 'beta', ci_level: 0.9 }); const vv = (k) => Array.from({ length: k }, () => ({ keep: true }));",
    "global.S = { params: { ci_level: 0.9 }, payloads: { s1: { variants: vv(26), estimates: [e('ivw_mre', -0.1, -0.3, 0.1)] }, s2: { variants: vv(28), estimates: [e('ivw_mre', 0.2, 0.1, 0.3)] } } };",
    "global.sensFor = () => [{ kind: 'harm3', action: 3, folder: 's1' }, { kind: 'harm2', action: 2, folder: 's2' }, { kind: 'outlier', folder: 's2' }]; eval(grab('palLabel') + grab('palCompare'));",
    "const pc = palCompare({ folder: 'P', ledger: { harmonise_action: 1 } }, { variants: vv(30), estimates: [e('ivw_mre', 0.2, 0.1, 0.3)] });",
    "console.log([(pc.match(/<rect /g) || []).length, pc.indexOf('IVW (90% CI)') > 0, pc.indexOf('90% CI (dashed: primary)') > 0, pc.indexOf('direction changes') > 0, pc.indexOf('(n=26)') > 0].join(' '));",
    "console.log([(a.match(/<rect /g) || []).length, a.indexOf('(n=26)') > 0, a.indexOf('stroke-dasharray') > 0, b === '', c.indexOf('stroke-dasharray') < 0, c.indexOf('1.65 (n=3)') > 0, c.indexOf('>1.00<') > 0, /NaN/.test(a + c)].join(' '));"), f157)
  r157 <- tryCatch(suppressWarnings(system2("node", f157, stdout = TRUE)), error = function(e) character()); unlink(f157); r157 <- c(r157, "", "")[1:2]; o157 <- strsplit(r157[2], " ")[[1]]
  expect("Round 119 I-157: the comparison card itself (three sets: primary, none, ambiguous dropped) draws one plot row per set, uses the chosen 90% level in the table and the plot, and says when the direction changes; other sensitivity sets stay out", identical(strsplit(r157[1], " ")[[1]], c("3", "true", "true", "true", "true")))
  expect("Round 119 I-157: the palindromic comparison draws a forest plot on screen (one row per set with its estimate, CI and variants, the primary as the dashed line only when present; a missing estimate is left out, not drawn at 0; odds ratios on a log axis; none for a single set)", identical(o157, c("2", "true", "true", "true", "true", "true", "true", "false")) &&
    grepl("const fp = forestSvg(rows.map(", js119, fixed = TRUE) && grepl("/^harm[123]$|^palcut$/.test(x.kind || '')", js119, fixed = TRUE) && grepl("Odds ratio (IVW, log scale)", js119, fixed = TRUE) && grepl("Palindromic variants (MVMR)", js119, fixed = TRUE))
} else expect("Round 119 I-157: the palindromic comparison draws a forest plot on screen", grepl("const fp = forestSvg(rows.map(", js119, fixed = TRUE))
# Round 119 I-158: no 1000 Genomes alignment for palindromic variants without frequencies; the reason is stated
expect("Round 119 I-158: the Methods give the reason a reference panel cannot set the strand, the package adds it only when a dataset lacked frequencies, and the Options help and the guide say the same", grepl("a panel frequency describes the population, not the strand", PAL_NO_PANEL_TEXT, fixed = TRUE) &&
  grepl("if (pal_nopanel(ctxs)) PAL_NO_PANEL_TEXT", paste(deparse(build_package), collapse = " "), fixed = TRUE) && grepl("There is no 1000 Genomes alignment for these variants", js119, fixed = TRUE) &&
  any(grepl("There is no 1000 Genomes alignment", readLines(file.path(args_dir, "..", "..", "docs", "USER_GUIDE.md"), warn = FALSE), fixed = TRUE)) && grepl("text = PAL_NO_PANEL_TEXT)", paste(deparse(build_package), collapse = " "), fixed = TRUE))
expect("Round 119 I-158: the note fires for palindromic variants without frequency whether they were dropped or kept as forward strand, and not for MVMR, simulated or complete pairs", isTRUE(pal_nopanel(list(list(ledger = list(pal_nofreq_all = 2L, pal_no_eaf_x = 0L))))) && isTRUE(pal_nopanel(list(list(ledger = list(pal_no_eaf_y = 1L))))) &&
  isFALSE(pal_nopanel(list(list(ledger = list(mv = list())), list(ledger = NULL), list(ledger = list(pal_nofreq_all = 0L, pal_no_eaf_x = 0L, pal_no_eaf_y = 0L))))) && grepl("led$pal_nofreq_all <- ", paste(deparse(library_pair_input), collapse = " "), fixed = TRUE))
# Round 119 I-159: the instrument screen's lists as shared variant groups, four views, Check without numbers
if (nzchar(Sys.which("node"))) {
  f159 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); global.fcol = (x) => Number(x).toFixed(3); global.fp = (x) => String(x); global.S = { genes: {} }; global.curPair = () => ({ folder: 'P01', ledger: {} }); global.curPay = () => null; global.detAgreeSets = () => ({ cnt: {} });",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "eval(cst('isPal') + cst('_vgMemo') + grab('vgRowsCalc') + grab('vgRows') + grab('vgFlags') + grab('quickIvw') + grab('vgInGroups') + grab('vGroups'));",
    "const G = [{ name: 'Lipids (2 traits)', ids: ['rs1', 'rs2'], why: {} }];",
    "const a = vGroups('scr_x', G, { pick: true, pay: { variants: [] }, noPay: 'Numbers appear in Instrument review.' });",
    "S.vg.scr_x.open = { 0: true }; const b = vGroups('scr_x', G, { pick: true, pay: { variants: [] }, noPay: 'Numbers appear in Instrument review.' });",
    "const pay = { variants: [{ id: 'rs1', bx: 0.1, sx: 0.01, by: 0.05, sy: 0.01, keep: true }, { id: 'rs3', bx: 0.1, sx: 0.01, by: 0.02, sy: 0.01, keep: true }] }; const c = vGroups('scr_y', G, { pick: true, pay: pay }); S.vg.scr_y.open = { 0: true }; const d = vGroups('scr_y', G, { pick: true, pay: pay });",
    "S.vg.scr_x.sel = { rs1: true, rs2: true }; const e = vGroups('scr_x', G, { pick: true, pay: { variants: [] }, noPay: 'n' });",
    "console.log([a.indexOf('2 variants, numbers after the analysis') > 0, b.indexOf('<table') > 0 && b.indexOf('vg_pick') > 0 && b.indexOf('rs2') > 0, b.indexOf('Exposure beta') < 0, /data-a=\"vg_all\"[^>]*checked/.test(e) && e.indexOf('shown in Instrument review, after the analysis') > 0 && e.indexOf('cannot be estimated') < 0, c.indexOf('<table') < 0, d.indexOf('<table') > 0, d.indexOf('Not in this analysis') > 0, d.indexOf('vg_pick') > 0].join(' '));"), f159)
  r159 <- tryCatch(suppressWarnings(system2("node", f159, stdout = TRUE)), error = function(e) character()); unlink(f159)
  expect("Round 119 I-159: the screen's groups use the shared variant groups, closed by default with the full list when opened; before the analysis (Check) the header counts the variants and the opened group lists them by name with ticks (group tick shown as ticked); with the pair's numbers each variant has its tick and the ones outside the analysis are listed", identical(strsplit(c(r159, "")[1], " ")[[1]], rep("true", 8)))
}
expect("Round 119 I-159 wiring: the screen groups by trait category, trait, catalogue or source with ticks kept by variant; the Check card passes the pair's own payload, never another pair's", grepl("const GB = { category: 'Trait category', trait: 'Trait', catalogue: 'Catalogue', source: 'Source' }", js119, fixed = TRUE) && grepl("data-f=\"groupby\"", js119, fixed = TRUE) && grepl("else if (f === 'groupby')", js119, fixed = TRUE) &&
  grepl("pay: (curPair() && pair.folder && curPair().folder === pair.folder && curPay()) || { variants: [] }", js119, fixed = TRUE))
# Round 119 I-132: smarter, free dataset search (spelling suggestions offline, other names from EBI OLS, the search kept with the dataset)
cat132 <- data.frame(id = sprintf("t-a-%d", 1:8), trait = c("Alzheimer's disease", "Alzheimer's disease", "Insomnia", "Type 2 diabetes", "Body mass index", "Heart rate", "Myocardial infarction", "LDL cholesterol"), population = "European", sex = "Males and Females", build = "HG19/GRCh37", author = "A", consortium = "C", category = "Disease", subcategory = NA, unit = NA, note = NA, pmid = NA, ncase = NA, ncontrol = NA, sample_size = 1000, nsnp = 1e6, year = 2020, mr = 1, stringsAsFactors = FALSE)
fz <- function(q) ogw_fuzzy(cat132, q)
expect("Round 119 I-132 A: misspelled or reordered words find the catalogue trait offline (trigram Jaccard), with the score and the number of datasets; nonsense finds nothing; the exact name is not suggested back", fz("alzheimers diseese")$trait[1] == "Alzheimer's disease" && fz("alzheimers diseese")$n[1] == 2L && fz("insomina")$trait[1] == "Insomnia" && fz("diabetis type 2")$trait[1] == "Type 2 diabetes" && fz("body mas index")$score[1] > 0.7 && !nrow(fz("qqqzzzxxx")) && !("Insomnia" %in% fz("insomnia")$trait))
expect("Round 119 I-132 A: an apostrophe is ignored by the exact search, so alzheimers finds Alzheimer's", ogw_search(cat132, "alzheimers disease", mr_only = FALSE)$total == 2L)
expect("Round 119 I-132 C: suggestions only when fewer than 3 datasets match, never for a dataset ID or under 3 letters", is.null(ogw_suggest(cat132, "disease", 3L)) && is.null(ogw_suggest(cat132, "ieu-a-2", 0L)) && is.null(ogw_suggest(cat132, "ab", 0L)) && ogw_suggest(cat132, "insomina", 0L)$did[[1]]$trait == "Insomnia")
old132 <- Sys.getenv("MRGUI_CONFIG_DIR"); Sys.setenv(MRGUI_CONFIG_DIR = tempfile("cfg132-")); n_ols <- 0L
be132 <- list(ols = function(q) { n_ols <<- n_ols + 1L; list(list(label = "family history of high blood pressure", obo_id = "EFO:0900006", synonym = list()), list(label = "Hypertension", obo_id = "HP:0000822", synonym = list("high blood pressure", "HTN")), list(label = "high blood pressure", obo_id = "X:1", synonym = list())) })
a1 <- ols_aka("High  blood pressure", backend = be132); a2 <- ols_aka("high blood pressure", backend = list())
expect("Round 119 I-132 B: other names from EBI OLS put exact synonyms first, drop the typed name itself, and are cached on this computer so the same words are not asked again", n_ols == 1L && a1$terms[[1]]$label == "Hypertension" && a1$terms[[1]]$term == "HP:0000822" && isTRUE(a1$terms[[1]]$exact_synonym) && length(a1$terms) == 2L && isTRUE(a2$cached) && a2$terms[[1]]$label == "Hypertension" && file.exists(ols_cache_file()))
a3 <- ols_aka("heart attack", offline = TRUE, backend = be132); a4 <- ols_aka("heart attack", backend = list(ols = function(q) stop("timeout")))
expect("Round 119 I-132 B: offline or when OLS cannot be reached, no other names and a note saying only spelling suggestions are shown; nothing is cached from a failure", !length(a3$terms) && grepl("Offline mode", a3$note) && !length(a4$terms) && grepl("could not be reached", a4$note) && is.null(jsonlite::fromJSON(ols_cache_file(), simplifyVector = FALSE)[["heart attack"]]))
k132 <- ogw_aka_counts(cat132, list(list(label = "Myocardial infarction", term = "MONDO:0005068"), list(label = "Coronary thrombosis", term = "X:2")))
expect("Round 119 I-132 B: each other name shows how many catalogue datasets it finds; names that find none are dropped and counted", length(k132$aka) == 1L && k132$aka[[1]]$n == 1L && k132$none == 1L)
Sys.setenv(MRGUI_CONFIG_DIR = old132)
s132 <- ogw_search_record("Insomnia", "insomina", "spelling suggestion"); s132b <- ogw_search_record("insomnia", "Insomnia", "")
expect("Round 119 I-132 D: the search is kept with the dataset (query, what was typed when it differs, how it was reached); empty when nothing was searched", s132$query == "Insomnia" && s132$typed == "insomina" && s132$via == "spelling suggestion" && is.null(s132b$typed) && s132b$via == "typed search" && is.null(ogw_search_record("", "", "")))
ogw132 <- paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n")
expect("Round 119 I-132 wiring: both downloads save the search in the source record, the app passes it from the screen, OLS is asked only after a pause, and the import trait field offers catalogue names", lengths(regmatches(ogw132, gregexpr("packages = .ogw_versions(), search = search,", ogw132, fixed = TRUE))) == 2L && lengths(regmatches(app119, gregexpr("search = ogw_search_record(a$query, a$typed, a$via)", app119, fixed = TRUE))) == 2L &&
  grepl("suggest = ogw_suggest(cat, a$q", app119, fixed = TRUE) && grepl("ogw_aka = {", app119, fixed = TRUE) && grepl("trait_suggest = {", app119, fixed = TRUE) && grepl("send('ogw_aka', { q: m.q, pop: S.ogw.pop,", js119, fixed = TRUE) && grepl("}, 1200);", js119, fixed = TRUE) && grepl("curl::curl_fetch_multi(ols_query_url(key)", app119, fixed = TRUE) && grepl("later::later(tick, 0.25)", app119, fixed = TRUE) && grepl("dataset_searches_save(h$dir, lapply(pl, function(p) c(p$ex, p$out, p$med)))", app119, fixed = TRUE) && grepl("query: P.query || '', typed: P.typed || '', via: P.via || '' }; }", js119, fixed = TRUE) && grepl("case 'ogw_sug':", js119, fixed = TRUE) && grepl("impTraitSug(F)", js119, fixed = TRUE) && grepl("ontology = \"efo\", queryFields = \"label,synonym\"", ogw132, fixed = TRUE))
if (nzchar(Sys.which("node"))) {
  f132 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/\"/g, '&quot;'); global.S = { ogw: { q: 'insomina', sug: { did: [{ trait: 'Insomnia', score: 0.38, n: 3 }] }, aka: null } };",
    "eval(cst('sugBtn') + grab('ogwSugBlock'));",
    "const a = ogwSugBlock(); S.ogw.aka = { q: 'insomina', rows: [{ label: 'sleeplessness', term: 'EFO:0004698', n: 2 }], none: 1, note: '', accessed: '2026-12-14' }; const b = ogwSugBlock();",
    "S.ogw.aka = { q: 'other', rows: [{ label: 'x', term: 'Y:1', n: 1 }] }; const c = ogwSugBlock(); S.ogw.q = ''; const d = ogwSugBlock();",
    "console.log([a.indexOf('Did you mean') > 0 && a.indexOf('data-a=\"ogw_sug\" data-v=\"Insomnia\" data-via=\"spelling suggestion\"') > 0 && a.indexOf('similarity 0.38') > 0 && a.indexOf('Also known as') < 0, b.indexOf('Also known as') > 0 && b.indexOf('EFO:0004698') > 0 && b.indexOf('other name from EBI OLS (EFO:0004698)') > 0 && b.indexOf('nothing is chosen for you') > 0, c.indexOf('Y:1') < 0, d === ''].join(' '));"), f132)
  r132 <- tryCatch(system2("node", f132, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Round 119 I-132 screen: Did you mean shows each spelling suggestion with its score as a button that reruns the search; Also known as adds the EBI OLS names with their term IDs; an answer for other words is ignored; nothing shows without a query", identical(strsplit(c(r132, "")[1], " ")[[1]], rep("true", 4)))
}
# Round 119 I-132 (watchers): filtered counts, index refresh, unwritable cache, searches kept in the study
expect("Round 119 I-132: suggestion counts use the screen's filters (ancestry, minimum N, type, MR flag), and a name the filters hide is not offered", ogw_suggest(cat132, "insomina", 0L)$did[[1]]$n == 1L && !length(ogw_suggest(cat132, "insomina", 0L, population = "EAS")$did) && ogw_aka_counts(cat132, list(list(label = "Myocardial infarction", term = "M:1")), population = "EAS")$none == 1L)
cat132b <- cat132; cat132b$trait[3] <- "Insomnias"
expect("Round 119 I-132: a refreshed catalogue with the same row count and first and last IDs but other trait names rebuilds the spelling index", ogw_fuzzy(cat132, "insomina")$trait[1] == "Insomnia" && ogw_fuzzy(cat132b, "insomina")$trait[1] == "Insomnias")
# Round 119 (I-181): the settings folder sits under a regular file, which no system lets a folder be made in (a read-only mode does not stop it on Windows)
old132 <- Sys.getenv("MRGUI_CONFIG_DIR"); ro132 <- tempfile("ro132-"); writeLines("x", ro132); Sys.setenv(MRGUI_CONFIG_DIR = file.path(ro132, "cfg"))
a5 <- tryCatch(ols_aka("raised blood pressure", backend = be132), error = function(e) NULL)
expect("Round 119 I-132: when the settings folder cannot be written, the EBI OLS answer is still shown (only the cache is lost)", !is.null(a5) && length(a5$terms) == 3L && !isTRUE(a5$cached) && !file.exists(file.path(ro132, "cfg")))
unlink(ro132); Sys.setenv(MRGUI_CONFIG_DIR = old132)
expect("Round 119 I-132: the OLS query asks EFO's label and synonym fields with the words encoded", grepl("q=high%20blood%20pressure&ontology=efo&queryFields=label%2Csynonym", ols_query_url("high blood pressure"), fixed = TRUE) && length(ols_docs('{"response":{"docs":[{"label":"x"}]}}')) == 1L)
d132 <- file.path(root, "Library"); lr132 <- file.path(library_dir(root), "OGW insomnia"); dir.create(lr132, recursive = TRUE, showWarnings = FALSE)
writeLines(jsonlite::toJSON(list(trait = "OGW insomnia", source = list(type = "opengwas", id = "t-a-3", trait = "Insomnia", search = s132)), auto_unbox = TRUE), file.path(lr132, "recipe.json"))
sd132 <- tempfile("study132-"); dir.create(sd132); r132s <- dataset_searches_save(sd132, list(c("lib:OGW insomnia", "lib:missing one", "expA")), root = root)
j132 <- jsonlite::fromJSON(file.path(sd132, "01_study_plan", "dataset_searches.json"), simplifyVector = FALSE)
expect("Round 119 I-132 D: the study keeps how each of its OpenGWAS datasets was found (ID, trait, query, typed words, route); simulated and missing datasets are skipped", length(j132$datasets) == 1L && j132$datasets[[1]]$id == "t-a-3" && j132$datasets[[1]]$search$typed == "insomina" && j132$datasets[[1]]$search$via == "spelling suggestion")
unlink(lr132, recursive = TRUE)
old132c <- Sys.getenv("MRGUI_CONFIG_DIR"); Sys.setenv(MRGUI_CONFIG_DIR = tempfile("cfg132c-")); dir.create(Sys.getenv("MRGUI_CONFIG_DIR"))
jsonlite::write_json(list("old typo" = list(terms = list(), accessed = "2026-01-01"), "old hit" = list(terms = list(list(label = "X", term = "E:1")), accessed = "2026-01-01")), ols_cache_file(), auto_unbox = TRUE)
n_ols <- 0L; e1 <- ols_aka("old typo", backend = be132); e2 <- ols_aka("old hit", backend = be132)
expect("Round 119 I-132: an empty EBI OLS answer is kept for the day only (asked again later), a found one is kept", n_ols == 1L && !isTRUE(e1$cached) && isTRUE(e2$cached) && e2$terms[[1]]$label == "X")
Sys.setenv(MRGUI_CONFIG_DIR = old132c)
# Round 119 I-151: datasets side by side, overlap signs with the Data library, fixed-rule suggestion (the user chooses)
cat151 <- data.frame(id = c("ukb-b-1", "ieu-a-2", "ebi-a-3", "ieu-a-4"), trait = "Insomnia", population = c("European", "European", "East Asian", "European"), sex = "Males and Females", build = "HG19/GRCh37",
  author = c("Ben", "Jansen", "Wu", "Lane"), consortium = c("MRC-IEU", "CTG", NA, "CTG"), category = "Disease", subcategory = NA, unit = NA, note = NA, pmid = NA, ncase = c(30000, 100000, 5000, NA), ncontrol = c(400000, 900000, 50000, NA),
  sample_size = c(430000, 1000000, 55000, 200000), nsnp = c(9e6, 1e7, 8e6, 2e5), year = c(2018, 2019, 2021, 2017), mr = 1, stringsAsFactors = FALSE)
lib151 <- list(list(trait = "BMI", usable_in_runs = TRUE, facts = list(ukb = TRUE, ancestry = "EUR"), source = list(type = "opengwas", id = "ukb-b-19953", trait = "Body mass index", consortium = "MRC-IEU", author = "Ben", year = 2018)),
               list(trait = "Own LDL", usable_in_runs = TRUE, facts = list(ukb = FALSE, ancestry = "EUR", source_trait = "LDL cholesterol"), original = list(file = "ldl.tsv"), source = list(type = "file")))
c151 <- ogw_compare(cat151, cat151$id, lib151); rk <- vapply(c151$rows, function(r) r$rank, 0L); names(rk) <- cat151$id
expect("Round 119 I-151: the comparison lists every dataset with effective N and the overlap signs with the library, named by trait and ID (both UK Biobank, same consortium, same author and year)", length(c151$rows) == 4L && c151$rows[[1]]$neff == round(4 / (1 / 30000 + 1 / 400000)) && any(grepl("Both include UK Biobank: Body mass index (ukb-b-19953)", unlist(c151$rows[[1]]$risks), fixed = TRUE)) && any(grepl("Same consortium", unlist(c151$rows[[1]]$risks))) && any(grepl("Same first author and year", unlist(c151$rows[[1]]$risks))) && !length(c151$rows[[2]]$risks) && c151$lib_ancestry == "EUR")
expect("Round 119 I-151: the fixed rules rank no overlap first, then the library's ancestry, then genome-wide coverage, then effective N; the suggestion gives its reasons and picks nothing", c151$suggestion$id == "ieu-a-2" && rk[["ieu-a-2"]] == 1L && rk[["ieu-a-4"]] == 2L && rk[["ebi-a-3"]] == 3L && rk[["ukb-b-1"]] == 4L && grepl("no sign of sample overlap", c151$suggestion$text) && grepl("You choose", c151$suggestion$text) && length(c151$rules) == 5L && isFALSE(c151$rows[[4]]$genome_wide) && isFALSE(c151$rows[[3]]$anc_match))
c151b <- ogw_compare(cat151, c("ieu-a-2", "ieu-a-4"), list()); c151c <- ogw_compare(rbind(cat151[2, ], transform(cat151[2, ], id = "ieu-a-9")), c("ieu-a-2", "ieu-a-9"), list())
expect("Round 119 I-151: with an empty library the overlap and ancestry rules are skipped; identical datasets are a stated tie; fewer than two is refused with a sentence", c151b$lib_n == 0L && is.na(c151b$lib_ancestry) && isTRUE(c151c$suggestion$tie) && grepl("cannot separate", c151c$suggestion$text) && grepl("at least two", err_of(ogw_compare(cat151, "ieu-a-2", list()))))
expect("Round 119 I-151 wiring: Compare ticks and Compare the first 5 send the ticked IDs, the card shades the suggestion and lists the rules, the ticks clear on a new search", grepl("ogw_compare = {", app119, fixed = TRUE) && grepl("ogw_compare(ogw_catalogue_read(), a$ids, library_list(), as.character(unlist(a$other))", app119, fixed = TRUE) && grepl("case 'ogw_cmp_go': case 'ogw_cmp_top':", js119, fixed = TRUE) && grepl("data-a=\"ogw_cmp_t\"", js119, fixed = TRUE) && grepl("The fixed rules, in order", js119, fixed = TRUE) && grepl("S.ogw.cmp = null; S.ogw.cmpSel = {}; }", js119, fixed = TRUE))
if (nzchar(Sys.which("node"))) {
  f151 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/\"/g, '&quot;');",
    "global.S = { ogw: { res: [{ id: 'a' }, { id: 'b' }, { id: 'c' }], cmpSel: { a: true }, cmp: null } }; eval(grab('ogwCmpCard') + grab('ogwCmpBar'));",
    "const a = ogwCmpBar(); S.ogw.cmpSel = { a: true, b: true };",
    "S.ogw.cmp = { ok: true, res: { lib_n: 1, rules: ['1. r'], suggestion: { id: 'b', text: 'Suggested by the fixed rules: X (b), because y. You choose: the suggestion picks nothing.' }, rows: [{ id: 'a', trait: 'X', rank: 2, n: 10, risks: ['Both include UK Biobank: BMI (ukb-b-1)'], anc_match: false }, { id: 'b', trait: 'X', rank: 1, n: 20, risks: [], genome_wide: false }] } };",
    "const b = ogwCmpBar();",
    "console.log([a.indexOf('data-a=\"ogw_cmp_go\" style') > 0 && a.indexOf('disabled') > 0, b.indexOf('Compare 2 datasets') > 0 && b.indexOf('SUGGESTED') > 0 && b.indexOf('Both include UK Biobank: BMI (ukb-b-1)') > 0 && b.indexOf('differs from your library') > 0 && b.indexOf('not genome-wide') > 0 && b.indexOf('You choose') > 0 && b.indexOf('The fixed rules, in order') > 0].join(' '));"), f151)
  r151 <- tryCatch(system2("node", f151, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Round 119 I-151 screen: the compare button waits for two ticks; the card shows the suggestion, the overlap signs, the ancestry and coverage warnings, the reasons and the rules", identical(strsplit(c(r151, "")[1], " ")[[1]], rep("true", 2)))
}
# Round 119 I-133: study design diagram (DAG) from the study type and the datasets, Figure 1 of the package
sp133 <- list(basic = design_spec("basic", "BMI (ieu-b-40)", "T2D (ebi-a-1)"), multi = design_spec("multi", c("LDL (a-1)", "HDL (a-2)", "TG (a-3)", "ApoB (a-4)"), "CHD (a-7)"),
  mediation = design_spec("mediation", "Education (a-9)", "CHD (a-7)", c("BMI (ieu-b-40)", "SBP (ieu-b-38)")), bidir = design_spec("bidir", "Insomnia (u-1)", "Depression (i-2)"), other = design_spec("drug", character(), character()))
f133 <- lapply(sp133, design_fig); s133 <- lapply(f133, fig_svg)
inside <- function(f) all(vapply(f$items, function(z) all(z$x >= 0 & z$x <= f$w) && all(z$y >= 0 & z$y <= f$h) && (z$t != "rect" || (z$x + z$w <= f$w && z$y + z$h <= f$h)), TRUE))
expect("Round 119 I-133: every study type draws its own diagram (instruments, exposure or exposures, mediators, outcome, confounders, A1 to A3; both directions for bidirectional), with nothing outside the page", all(vapply(f133, inside, TRUE)) &&
  all(vapply(s133, function(s) grepl("A1", s) && grepl("A2", s) && grepl("A3", s) && grepl("CONFOUNDERS", s), TRUE)) && grepl("EXPOSURE 3", s133$multi) && grepl("and 1 more", s133$multi) && grepl("MEDIATOR", s133$mediation) && grepl("SBP (ieu-b-38)", s133$mediation, fixed = TRUE) &&
  grepl("forward", s133$bidir) && grepl("reverse", s133$bidir) && sp133$other$kind == "basic" && grepl("Exposure", s133$other) && grepl("BMI (ieu-b-40)", s133$basic, fixed = TRUE))
d133 <- design_text(sp133$mediation)
expect("Round 119 I-133: the Methods sentence and the legend name it Figure 1 and explain the arrows and the crossed paths", grepl("^Figure 1 shows the study design", d133$methods) && grepl("^Figure 1\\. Study design \\(Mediation", d133$legend) && grepl("assumed absent", d133$legend))
lg133 <- c("Figure 1. Forest plot of a.", "Figure 2. Scatter plot of a.", "", "Figure 3. Forest plot of b.")
expect("Round 119 I-133: with the diagram as Figure 1 the other main figures are numbered from 2, and the self-check accepts that order (and still flags a gap)", identical(.fig_renumber(lg133, 1L), c("Figure 2. Forest plot of a.", "Figure 3. Scatter plot of a.", "", "Figure 4. Forest plot of b.")) &&
  !any(grepl("not numbered", package_self_check(list(dag_legend = d133$legend, legends = .fig_renumber(lg133, 1L))))) && any(grepl("not numbered", package_self_check(list(dag_legend = d133$legend, legends = lg133)))))
cx133 <- list(list(p = list(exName = "Education (a-9)", outName = "CHD (a-7)")), list(p = list(exName = "Education (a-9)", outName = "BMI (b-40)")), list(p = list(exName = "BMI (b-40)", outName = "CHD (a-7)")), list(p = list(mv = TRUE, exNames = list("Education (a-9)", "BMI (b-40)"), outName = "CHD (a-7)")))
m133 <- design_from_ctxs("mediation", cx133); b133 <- design_from_ctxs("bidir", list(list(p = list(exName = "X (1)", outName = "Y (2)")), list(p = list(exName = "Y (2)", outName = "X (1)", rev = TRUE))))
expect("Round 119 I-133: the package's diagram takes the datasets from the pairs (named as in the rest of the package): mediators are the traits that are both exposure and outcome; the reverse pairs of a bidirectional study are not counted twice", identical(m133$med, "BMI (b-40)") && identical(m133$ex, "Education (a-9)") && identical(m133$out, "CHD (a-7)") && identical(b133$ex, "X (1)") && identical(b133$out, "Y (2)"))
local({
  h <- studio_new("R119 design figure"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); study_plan_save(h, list(kind = "basic", aim = "", prereg = FALSE))
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = r$exposure_label %||% "expA", outName = r$outcome_label %||% "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger"))))
  pk <- build_package(h, c("figs", "report", "text"), 140); fd <- file.path(pk$dir, "figures"); html <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  dx <- tempfile("dx133-"); utils::unzip(file.path(pk$dir, "report.docx"), "word/document.xml", exdir = dx); dt <- paste(readLines(file.path(dx, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = " ")
  expect("Round 119 I-133: a built package has the study design as Figure 1 (SVG, PDF, PNG; first in the report with its legend; the Methods sentence), and the forest plot becomes Figure 2", all(file.exists(file.path(fd, paste0("study_design.", c("svg", "pdf", "png"))))) &&
    regexpr("Figure 1. Study design (Two-sample MR)", html, fixed = TRUE) > 0 && regexpr("Figure 1. Study design", html, fixed = TRUE) < regexpr("Figure 2. Forest plot", html, fixed = TRUE) && grepl("Figure 1 shows the study design", html, fixed = TRUE) && grepl("Figure 1. Study design (Two-sample MR)", dt, fixed = TRUE) && grepl("study_design", paste(pk$files, collapse = " ")))
})
expect("Round 119 I-133 wiring: step 1 shows the engine's diagram for the type and the datasets chosen so far; dashed arrows are dashed in PDF and PNG too", grepl("design_dag = {", app119, fixed = TRUE) && grepl("+ '</aside></div>' + dagBlock()", js119, fixed = TRUE) && grepl("case 'design_dag':", js119, fixed = TRUE) &&
  length(gregexpr("lwd = it$lwd * k, lty = if (isTRUE(it$dash)) 2 else 1)", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE)[[1]]) >= 2L)
# Round 119 I-137: ready exposure lists as fixed, versioned lists of OpenGWAS IDs
ix137 <- exposure_lists(); m137 <- exposure_list_members("immune_roederer2015")
expect("Round 119 I-137: version 1 has 13 fixed lists (proteins, metabolites, immune cells, gut microbes, other OpenGWAS batches), each with its rule, catalogue date and size; the members are IDs with trait and paper, and the files match their checksums", nrow(ix137) == 13L && all(ix137$version == "1") && setequal(unique(ix137$group), c("Proteins", "Metabolites", "Immune cells", "Gut microbes", "Other OpenGWAS batches")) &&
  as.integer(ix137$n[ix137$list_key == "proteins_sun2018"]) == nrow(exposure_list_members("proteins_sun2018")) && all(grepl("^met-b-", m137$id)) && nrow(m137) == 150L && !anyDuplicated(m137$id) && identical(EXPOSURE_LISTS$sha256, .exl_sha(file.path(exposure_lists_dir(), EXPOSURE_LISTS$file))))
sd137 <- tempfile("study137-"); dir.create(sd137); r137 <- exposure_list_record(sd137, "immune_roederer2015", m137$id[1:3]); exposure_list_record(sd137, "biobank_japan", exposure_list_members("biobank_japan")$id[1]); j137 <- exposure_list_read(sd137)[[1]]
expect("Round 119 I-137: the study keeps the list, its version, rule, catalogue date, size and the ticked IDs; an unknown ID, an empty tick or an unknown list is refused with a sentence", length(exposure_list_read(sd137)) == 2L && j137$status == "downloading" && j137$version == "1" && j137$n_ticked == 3L && j137$n_list == 150L && identical(unlist(j137$ids), m137$id[1:3]) &&
  grepl("not in the list", err_of(exposure_list_record(sd137, "immune_roederer2015", c(m137$id[1], "ieu-a-2")))) && grepl("Tick at least one", err_of(exposure_list_record(sd137, "immune_roederer2015", character()))) && grepl("No ready list", err_of(exposure_list_record(sd137, "nope", "x"))))
expect("Round 119 I-137: the Methods name the list, its version, its rule and the catalogue date, with the counts", grepl("^The exposures included 3 of the 150 datasets of MR Studio's ready list \"Immune cell traits \\(Roederer et al. 2015\\)\" \\(version 1\\), a fixed list of OpenGWAS dataset IDs chosen by one rule \\(ID batch met-b\\) from the OpenGWAS catalogue as downloaded on 2026-11-27", exposure_list_text(j137)) && !length(exposure_list_text(NULL)))
expect("Round 119 I-137 wiring: the app downloads the ticked exposures one at a time in the main process (token never in a file), with progress and Stop, and records the list first; the package copies the record and cites it; the Data step offers the lists with the test count and the study-type caps",
  grepl("exl_dl = {", app119, fixed = TRUE) && grepl("later::later(exl_step, 0.05)", app119, fixed = TRUE) && grepl("ogw_get_exposure(id, ogw_token_get(), 5e-8, 0.001, 10000", app119, fixed = TRUE) && grepl("exl_stop = { xq$stop <- TRUE }", app119, fixed = TRUE) && grepl("exposure_list_text(exl)", paste(deparse(build_package), collapse = " "), fixed = TRUE) &&
  grepl("lnk('Ready exposure lists', 'exl_open', key)", js119, fixed = TRUE) && grepl("const EXL_CAP = { multi: 6, mediation: 1 };", js119, fixed = TRUE) && grepl("With a Bonferroni correction the threshold is P < ", js119, fixed = TRUE) && grepl("case 'exl_done':", js119, fixed = TRUE))
if (nzchar(Sys.which("node"))) {
  f137 <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "global.esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/\"/g, '&quot;'); global.INP = ''; global.lnk = (l, a, v) => '<a data-a=\"' + a + '\">' + l + '</a>'; global.fmtThr = (x) => x.toExponential(1);",
    "const mem = Array.from({ length: 250 }, (_, i) => ({ id: 'met-b-' + i, trait: 'Cell ' + i, n: 1000 }));",
    "global.S = { kind: 'basic', out: ['lib:a', 'lib:b'], exl: { open: true, version: '1', lists: [{ list_key: 'L', list_name: 'Immune', group: 'Immune cells', n: '250', version: '1', rule: 'ID batch met-b', catalogue_fetched: '2026-11-27 03:50:37' }], key: 'L', members: mem, membersKey: 'L', sel: { 'met-b-1': true, 'met-b-2': true } } };",
    "eval(cst('EXL_CAP') + grab('exlPanel')); const a = exlPanel(); S.kind = 'mediation'; const b = exlPanel(); S.kind = 'basic'; S.exl.q = 'cell 12'; const c = exlPanel();",
    "console.log([a.indexOf('Showing 100 of 250') > 0 && a.indexOf('4 tests with 2 outcomes') > 0 && a.indexOf('Bonferroni correction the threshold is P < ') > 0 && a.indexOf('data-a=\"exl_dl\"') > 0 && a.indexOf('ID batch met-b') > 0, b.indexOf('at most 1 exposure') > 0 && b.indexOf('data-a=\"exl_dl\"') < 0, c.indexOf('Cell 12<') > 0 && c.indexOf('Cell 3<') < 0].join(' '));"), f137)
  r137 <- tryCatch(system2("node", f137, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Round 119 I-137 screen: the panel shows the list's rule and date, pages a long list, counts the tests with the Bonferroni threshold, filters by trait, and blocks more exposures than the study type takes", identical(strsplit(c(r137, "")[1], " ")[[1]], rep("true", 3)))
}
c151o <- ogw_compare(cat151, cat151$id, lib151, other = "BMI", other_role = "outcome"); ro <- setNames(lapply(c151o$rows, function(r) unlist(r$risks)), cat151$id)
expect("Round 119 I-151 watcher fix: overlap with the dataset already chosen on the other side of this study is named first (UK Biobank, same consortium, same author and year); an unrelated library dataset is not named as the study's outcome", any(grepl("^Overlaps the outcome already chosen for this study", ro[["ukb-b-1"]])) &&
  !any(grepl("already chosen", ro[["ieu-a-2"]])) && !any(grepl("already chosen", unlist(ogw_compare(cat151, cat151$id, lib151)$rows[[1]]$risks))) && grepl("other_role: side === 'ex' ? 'exposure' : 'outcome'", js119, fixed = TRUE) && grepl("as.character(unlist(a$other))", app119, fixed = TRUE))
expect("Round 119 I-151 watcher fix: a missing case count reads 'not stated in the catalogue' unless a non-odds unit marks a continuous trait", grepl("r.continuous === true ? 'none (continuous trait' + (r.unit ? ', unit ' + r.unit : '') + ')' : 'not stated in the catalogue'", js119, fixed = TRUE) && !grepl(": 'continuous')", js119, fixed = TRUE))
local({
  h <- studio_new("R119 design figure fails"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); study_plan_save(h, list(kind = "basic", aim = "", prereg = FALSE))
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = r$exposure_label %||% "expA", outName = r$outcome_label %||% "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger"))))
  real <- fig_write_spec; assign("fig_write_spec", function(base, f) if (grepl("study_design", base)) stop("disk full") else real(base, f), envir = globalenv()); on.exit(assign("fig_write_spec", real, envir = globalenv()), add = TRUE)
  pk <- build_package(h, c("figs", "report", "text"), 140); html <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 119 I-133 watcher fix: when the diagram cannot be drawn the package cites no Figure 1 study design, the forest plot goes back to Figure 1, and the reason is noted", !grepl("Figure 1 shows the study design", html, fixed = TRUE) && !grepl("Study design (", html, fixed = TRUE) &&
    grepl("Figure 1. Forest plot", html, fixed = TRUE) && !any(grepl("study_design", pk$files)) && any(grepl("study design figure was not drawn: disk full", unlist(pk$notes), fixed = TRUE)))
})
expect("Round 119 I-133 watcher fix: a failed diagram at step 1 says so and that the report is still made, instead of waiting forever", grepl("paste(\"The diagram could not be drawn:\", conditionMessage(s))", app119, fixed = TRUE) && grepl("' The report is still made, without the diagram.'", js119, fixed = TRUE) && grepl("msg: m.msg || (m.svg ? '' : 'The diagram could not be drawn.')", js119, fixed = TRUE))
exposure_list_record(sd137, "immune_roederer2015", m137$id[1:3]); f137r <- exposure_list_finish(sd137, "immune_roederer2015", m137$id[1], list(list(id = m137$id[2], trait = m137$trait[2], why = "no instrument at P < 5e-8")), stopped = TRUE)
t137 <- exposure_list_text(exposure_list_read(sd137)); rr137 <- exposure_list_read(sd137)
expect("Round 119 I-137 watcher fix: after the downloads the record keeps the IDs used and those that failed with the reason, one record per list (a new tick of the same list replaces it); the Methods count what was used, what failed and what was not downloaded after Stop", length(rr137) == 2L &&
  identical(unlist(rr137[[2]]$used), m137$id[1]) && rr137[[2]]$failed[[1]]$why == "no instrument at P < 5e-8" && rr137[[2]]$status == "stopped" && length(t137) == 2L &&
  grepl("included 1 of the 150 datasets", t137[2], fixed = TRUE) && grepl("; 1 ticked dataset could not be downloaded; 1 was not downloaded because the downloads were stopped; the IDs", t137[2], fixed = TRUE) && grepl("included 1 of the 120 datasets", t137[1], fixed = TRUE))
expect("Round 119 I-137 watcher fix: downloading refuses at once (with a sentence, so the window never hangs) without a study, offline or without a token; token, allowance and connection failures stop the run with the reason; the done event survives errors and the list record is finished; the checksum check needs digest and is never skipped; STROBE-MR 4a cites the list",
  grepl("Open or start a study first", app119, fixed = TRUE) && grepl("set to work offline (Settings), so nothing can be downloaded", app119, fixed = TRUE) && grepl("h <- exl_halt(conditionMessage(r), xq$run_fail)", app119, fixed = TRUE) && grepl("items = tryCatch(library_list(), error = function(e) NULL)", app119, fixed = TRUE) &&
  grepl("exposure_list_finish(xq$dir, xq$key, xq$got_ids", app119, fixed = TRUE) && identical(deparse(body(.exl_sha)), "digest::digest(file = f, algo = \"sha256\")") &&
  grepl("grep(\"MR Studio's ready list\", unlist(txt$methods), fixed = TRUE, value = TRUE)", paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
h137 <- Reduce(function(s, m) { x <- exl_halt(m, s$run); list(run = x$run, halt = c(s$halt, x$halt)) }, c(rep("No variants reach P < 5e-08 in this dataset after clumping.", 5), "Fewer than 2 usable instruments remained (1)."), list(run = 0L, halt = character()))
n137 <- Reduce(function(s, m) { x <- exl_halt(m, s$run); list(run = x$run, halt = c(s$halt, x$halt)) }, c(rep("Cannot reach OpenGWAS. Check the internet connection.", 2), "No variants reach P < 5e-08.", rep("Cannot reach OpenGWAS. Check the internet connection.", 3)), list(run = 0L, halt = character()))
expect("Round 119 I-137 watcher fix: a dataset's own failure (no or too few instruments) never stops a ready-list run; a rejected token or the allowance stops at once; three connection failures in a row stop it (a dataset failure in between resets the count)",
  !any(nzchar(h137$halt)) && grepl("^Stopped: every later request", exl_halt("OpenGWAS did not accept the access token. It may be missing.")$halt) && grepl("^Stopped: every later", exl_halt("OpenGWAS has limited how many requests this token can make for now.")$halt) &&
  grepl("^Stopped: every later", exl_halt("The OpenGWAS access token expired on 2026-12-01. Create a new one.")$halt) && identical(which(nzchar(n137$halt)), 6L))
# Phase C speed: cached catalogue search text, native raster in the PDF, kept variant rows; results unchanged
cs1 <- data.frame(id = c("ieu-a-1", "ieu-a-2"), trait = c("Body mass index", "Alzheimer's disease"), author = "A", consortium = "C", note = NA, pmid = NA, population = "European", sample_size = 1e5, mr = 1, ncase = NA, stringsAsFactors = FALSE)
s1 <- ogw_search(cs1, "alzheimers", mr_only = FALSE)$total; cs2 <- cs1; cs2$trait[2] <- "Insomnia"; s2 <- ogw_search(cs2, "alzheimers", mr_only = FALSE)$total; s3 <- ogw_search(cs2, "insomnia", mr_only = FALSE)$total
expect("Phase C speed: the catalogue's search text is built once per catalogue and rebuilt when the catalogue changes (same answers as before); the PDF report draws figures as native rasters (same pixels)", s1 == 1L && s2 == 0L && s3 == 1L && grepl("png::readPNG(b$file, native = TRUE)", paste(readLines(file.path(args_dir, "pdf_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
if (nzchar(Sys.which("node"))) {
  fsp <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
    "global.isPal = () => false; eval(cst('_vgMemo') + grab('vgRowsCalc') + grab('vgRows') + grab('quickIvw'));",
    "const pay = { variants: Array.from({ length: 30 }, (_, i) => ({ id: 'rs' + i, bx: 0.1 + i / 100, sx: 0.01, by: 0.05 + (i % 7) / 100, sy: 0.02, keep: i !== 3 })) };",
    "const a = JSON.stringify(vgRows(pay)), b = JSON.stringify(vgRowsCalc(pay)), c = JSON.stringify(vgRows(pay)); pay.variants[5].keep = false; const d = JSON.stringify(vgRows(pay)), e = JSON.stringify(vgRowsCalc(pay));",
    "console.log([a === b, c === b, d === e, d !== a].join(' '));"), fsp)
  rsp <- tryCatch(system2("node", fsp, stdout = TRUE, stderr = TRUE), error = function(e) "node failed")
  expect("Phase C speed: the kept per-variant rows equal a fresh computation and are recomputed when a variant leaves the analysis", identical(strsplit(c(rsp, "")[1], " ")[[1]], rep("true", 4)))
}
# Round 119 I-138: earlier evidence (EpiGraphDB MR-EvE and PubMed), listed as given, cached in the study with the date
n138 <- 0L
be138 <- list(mreve = function(ex, out) { n138 <<- n138 + 1L; if (ex == "Fail") stop("timeout"); if (ex == "None") return(list())
    list(list(exposure = list(id = "ebi-a-9", trait = ex), outcome = list(id = "ieu-a-7", trait = out), mr = list(b = -0.2, se = 0.1, pval = 0.04, method = "WM", selection = "Tophits", moescore = 0.5)),
         list(exposure = list(id = "ieu-a-2", trait = ex), outcome = list(id = "ieu-a-7", trait = out), mr = list(b = 0.46, se = 0.04, pval = 5e-29, method = "FE IVW", selection = "HF", moescore = 0.91))) },
  esearch = function(term) { if (grepl("None", term)) list(count = 0L, ids = character()) else list(count = 31L, ids = c("111", "222")) },
  esummary = function(ids) list("111" = list(pubdate = "2024 Mar", source = "Int J Epidemiol", title = "BMI and CHD: an MR study.", authors = list(list(name = "Lee A"), list(name = "Kim B"))), "222" = list(pubdate = "2021", source = "BMJ", title = "Adiposity", authors = list(list(name = "Roe C")))))
sd138 <- tempfile("prior138-"); dir.create(sd138)
p138 <- prior_evidence(sd138, "Body mass index", "Coronary heart disease", "ieu-a-2", "ieu-a-7", backend = be138); q138 <- prior_evidence(sd138, "Body mass index", "Coronary heart disease", "ieu-a-2", "ieu-a-7", backend = be138)
o138 <- prior_evidence(sd138, "Body mass index", "Coronary heart disease", offline = TRUE, backend = list())
expect("Round 119 I-138: MR-EvE rows list the datasets, direction, estimate, SE, P and method as given, the study's own datasets first; PubMed lists first author, year, journal, title and PMID link with the total found; both are cached with the date and reused (also offline)",
  length(p138$mreve) == 2L && isTRUE(p138$mreve[[1]]$same) && p138$mreve[[1]]$exposure_id == "ieu-a-2" && p138$mreve[[1]]$direction == "positive" && p138$mreve[[2]]$direction == "negative" &&
  p138$pubmed_count == 31L && p138$pubmed[[1]]$first_author == "Lee A" && p138$pubmed[[1]]$year == "2024" && p138$pubmed[[1]]$link == "https://pubmed.ncbi.nlm.nih.gov/111/" && p138$pubmed[[2]]$title == "Adiposity" &&
  n138 == 1L && p138$mreve_checked == format(Sys.Date()) && length(o138$mreve) == 2L && length(o138$pubmed) == 2L && file.exists(file.path(sd138, "01_study_plan", "lookups", "epigraphdb_mr_eve.json")))
f138 <- prior_evidence(sd138, "Fail", "Coronary heart disease", backend = be138); z138 <- prior_evidence(sd138, "None", "Coronary heart disease", backend = be138); c138 <- prior_evidence(sd138, "Other", "Y", offline = TRUE, cache_only = TRUE, backend = be138)
expect("Round 119 I-138: an unreachable source is named (and nothing is cached for it), an empty answer is a stated none, and a pair never checked says so without asking the sources", grepl("^Could not reach the source: timeout", f138$mreve_note) && length(f138$pubmed) == 2L &&
  !length(z138$mreve) && z138$mreve_note == "" && z138$mreve_checked != "" && z138$pubmed_count == 0L && c138$mreve_note == "Not checked yet." && c138$pubmed_note == "Not checked yet.")
expect("Round 119 I-138: the PubMed search asks both trait names in the title or abstract and both spellings of Mendelian randomization", prior_pubmed_term("Body mass index", "Type 2 \"diabetes\"") == "\"Body mass index\"[tiab] AND \"Type 2 diabetes\"[tiab] AND (\"mendelian randomization\"[tiab] OR \"mendelian randomisation\"[tiab])")
pp138 <- prior_pairs(list(list(trait = "Education", id = "a"), list(trait = "BMI", id = "b")), list(list(trait = "CHD", id = "c"), list(trait = "bmi", id = "d")), list(list(trait = "SBP", id = "e")), cap = 4L)
expect("Round 119 I-138: the pairs are every exposure with every outcome and each mediator both ways, without a trait paired with itself, capped with the rest counted; simulated datasets are skipped", length(pp138$pairs) == 4L && pp138$more == 3L &&
  !any(vapply(pp138$pairs, function(p) tolower(p$ex$trait) == tolower(p$out$trait), TRUE)) && is.null(prior_trait(list(trait = "x", simulated = TRUE))) && identical(prior_trait(list(trait = "LDL", source = list(type = "opengwas", id = "ieu-a-300", trait = "LDL cholesterol")))$trait, "LDL cholesterol") &&
  identical(prior_trait(list(trait = "Own", facts = list(source_trait = "Insomnia"), source = list(type = "file")))$id, ""))
expect("Round 119 I-138 wiring: the check runs in the background and the cached answers show at once; the card is on step 1 and step 7, lists the sources as given and states that nothing is judged", grepl("BG_ACTIONS$prior_check <- function(h, a, ev)", app119, fixed = TRUE) && grepl("prior_study(rv$h$dir, a$ex, a$out, a$med, cache_only = TRUE)", app119, fixed = TRUE) &&
  grepl("dagBlock() + priorBlock();", js119, fixed = TRUE) && grepl("reviewBlock() + priorBlock() + (S.pkgBusy", js119, fixed = TRUE) && grepl("MR Studio does not summarise or judge them; read the papers.", js119, fixed = TRUE) && grepl("case 'prior': { if (m.key && m.key !== S.priorKey) { if (S.prior && S.prior.busy) { S.prior.busy = false; render(); } break; }", js119, fixed = TRUE))
sc138 <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
expect("Round 119 I-138 watcher fix: PubMed requests are paced (0.4 s, under NCBI's 3 a second); an answer without a result (error body) is an error, not a cached none; the button re-asks the sources only when every pair is checked, else checks the new pairs",
  length(gregexpr("Sys.sleep(0.4); r <- httr::GET(", sc138, fixed = TRUE)[[1]]) == 2L && grepl("EpiGraphDB gave no results field", sc138, fixed = TRUE) && grepl("PubMed gave no summaries", sc138, fixed = TRUE) && grepl("!is.null(x$ERROR) || is.null(x$count)", sc138, fixed = TRUE) &&
  grepl("'Check the pairs not checked yet'", js119, fixed = TRUE) && grepl("(S.prior.res.pairs || []).every((r) => r.mreve_checked && r.pubmed_checked)", js119, fixed = TRUE))
# Round 119 I-146: earlier studies in the package for the Discussion (sheet and report section), from the saved I-138 answers only
fk146 <- list(pairs = list(list(exposure = "Body mass index", outcome = "Coronary heart disease", mreve = lapply(1:7, function(i) list(exposure_id = paste0("ieu-a-", i), exposure_trait = "Body mass index", outcome_id = "ieu-a-7", outcome_trait = "Coronary heart disease", b = 0.4 + i / 100, se = 0.04, pval = 1e-10, method = "FE IVW", selection = "HF", same = i == 2L, direction = "positive")),
  mreve_checked = "2026-12-14", pubmed = list(list(pmid = "111", year = "2024", journal = "Int J Epidemiol", first_author = "Lee A", n_authors = 2L, title = "BMI and CHD", link = "https://pubmed.ncbi.nlm.nih.gov/111/")), pubmed_count = 31L, pubmed_term = "q", pubmed_checked = "2026-12-14"),
  list(exposure = "X", outcome = "Y", mreve = list(), mreve_checked = "", pubmed = list(), pubmed_count = 0L, pubmed_term = "", pubmed_checked = "")), more = 0L, skipped = list())
real146 <- prior_study; assign("prior_study", function(...) fk146, envir = globalenv()); pp146 <- prior_package(tempdir(), list()); assign("prior_study", function(...) list(pairs = list(fk146$pairs[[2]])), envir = globalenv()); np146 <- prior_package(tempdir(), list()); assign("prior_study", real146, envir = globalenv())
expect("Round 119 I-146: the package list names each PubMed study (author, year, title, journal, PMID) and up to five MR-EvE rows per pair (all in the sheet, own datasets marked), with sources, searches and dates, and draws no conclusion; nothing checked gives nothing",
  isTRUE(pp146$checked) && grepl("MR Studio draws no conclusion from them", pp146$lines[1], fixed = TRUE) && any(pp146$lines == "Lee A et al. (2024). BMI and CHD. Int J Epidemiol. PMID 111.") &&
  any(grepl("31 studies found; the newest one is listed", pp146$lines, fixed = TRUE)) && any(grepl("7 dataset pairs; 5 listed here, all in the Earlier studies sheet", pp146$lines, fixed = TRUE)) && sum(grepl("^Body mass index \\(ieu-a-", pp146$lines)) == 5L &&
  any(grepl("(ieu-a-2) on Coronary heart disease (ieu-a-7): estimate 0.42 (SE 0.04), P 1e-10, FE IVW, HF; direction positive; a dataset of this study.", pp146$lines, fixed = TRUE)) &&
  nrow(pp146$sheet) == 8L && sum(pp146$sheet$same_datasets_as_study %in% TRUE) == 1L && all(c("source", "pmid", "link", "direction", "estimate", "checked", "search") %in% names(pp146$sheet)) && !isTRUE(np146$checked) && !length(np146$lines))
local({
  h <- studio_new("R119 earlier studies"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = r$exposure_label %||% "expA", outName = r$outcome_label %||% "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger"))))
  real <- prior_study; assign("prior_study", function(...) fk146, envir = globalenv()); on.exit(assign("prior_study", real, envir = globalenv()), add = TRUE)
  pk <- build_package(h, c("report", "tables"), 140); html <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  wb <- file.path(pk$dir, "supplement_tables.xlsx"); xd <- tempfile("x146-"); utils::unzip(wb, exdir = xd)
  wbx <- paste(readLines(file.path(xd, "xl", "workbook.xml"), warn = FALSE), collapse = ""); ssx <- paste(unlist(lapply(list.files(file.path(xd, "xl", "worksheets"), full.names = TRUE), readLines, warn = FALSE, encoding = "UTF-8")), collapse = "")
  expect("Round 119 I-146: a built package has the section Earlier studies (for the Discussion) after the Limitations and the Earlier studies sheet with every row", grepl("Earlier studies (for the Discussion)", html, fixed = TRUE) && regexpr("Limitations", html, fixed = TRUE) < regexpr("Earlier studies (for the Discussion)", html, fixed = TRUE) &&
    grepl("Lee A et al. (2024). BMI and CHD. Int J Epidemiol. PMID 111.", html, fixed = TRUE) && grepl("name=\"Earlier studies\"", wbx, fixed = TRUE) && grepl("EpiGraphDB MR-EvE", ssx, fixed = TRUE) && grepl("https://pubmed.ncbi.nlm.nih.gov/111/", ssx, fixed = TRUE))
})
expect("Round 119 I-146 watcher fix: STROBE-MR 16a points to the Earlier studies section when the package has it", grepl("if (length(txt$prior)) \" The package lists earlier studies of this question under 'Earlier studies (for the Discussion)'; compare your result with them.\"", paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
sd146 <- tempfile("prior146-"); dir.create(sd146); invisible(prior_evidence(sd146, "Body mass index", "Coronary heart disease", "ieu-a-2", "ieu-a-7", backend = be138))
lib146 <- list(list(trait = "BMI", source = list(type = "opengwas", id = "ieu-a-2", trait = "Body mass index")), list(trait = "CHD", source = list(type = "opengwas", id = "ieu-a-7", trait = "Coronary heart disease")))
real146l <- library_list; assign("library_list", function(...) lib146, envir = globalenv())
rp146 <- prior_package(sd146, list(list(ex = "lib:BMI", out = "lib:CHD"), list(mv = TRUE, ex = list("lib:BMI"), exNames = list("Body mass index (ieu-a-2)"), out = "lib:CHD"))); assign("library_list", real146l, envir = globalenv())
expect("Round 119 I-146 watcher fix: the package resolves the study's lib:-prefixed pairs (and MVMR exposures) to the saved answers of the check, without the network", isTRUE(rp146$checked) && any(grepl("^Body mass index and Coronary heart disease, PubMed", rp146$lines)) && nrow(rp146$sheet) == 4L)
# Round 119 I-139: reviewer self-check by fixed rules (status, numbers, a sentence for the reply), sheet and report section
mk139 <- function(nweak = 0L, k = 30L, qp = 0.3, ip = 0.5, ig = 0.95, st = TRUE, est = c(ivw_mre = 0.2, egger = 0.15, wm = 0.18), outl = list(), prox = list(), pal = list(), ov = "no", methods = c("ivw_mre", "egger", "wm", "steiger")) {
  e <- data.frame(method = c(names(est), "egger"), estimand = c(rep("causal_effect", length(est)), "pleiotropy_intercept"), estimate = c(unname(est), 0.01), se = 0.05, p = c(rep(0.01, length(est)), ip), stringsAsFactors = FALSE)
  list(p = list(exName = "BMI (ieu-a-2)", outName = "CHD (ieu-a-7)"), kept = data.frame(bx = rep(0.1, k), sx = 0.01), est = e, mean_f = 40, min_f = if (nweak) 6 else 12, n_weak = nweak, methods = methods,
       pay = list(diagnostics = list(list(method = "ivw_mre", name = "cochran_q", value = 50, p = qp), list(method = "steiger", name = "steiger_direction", value = as.numeric(st), p = 1e-5), list(method = "steiger", name = "steiger_r2_exposure", value = 0.05), list(method = "steiger", name = "steiger_r2_outcome", value = 0.001))),
       outl = outl, ledger = list(proxies = prox, pal_table = pal), overlap = list(answer = ov), .ig = ig, simulated = TRUE) }
real139 <- simex_i2gx; assign("simex_i2gx", function(cx) cx$.ig, envir = globalenv())
g139 <- reviewer_checks(list(mk139(outl = list(scenarios = list(), chosen = "none"))), power = list(text = "Power was 80%."), correction = "none")
b139 <- reviewer_checks(list(mk139(nweak = 3L, k = 8L, qp = 0.001, ip = 0.01, ig = 0.6, st = FALSE, est = c(ivw_mre = 0.2, egger = -0.1), outl = list(chosen_row = list(ids = list("rs1", "rs2"))), prox = list(1, 2), pal = list(list(what = "kept, inferred")), ov = "some"), mk139()), vsum = data.frame(code = "G28", found = "EUR and EAS", level = "REVIEW"), correction = "none")
assign("simex_i2gx", real139, envir = globalenv())
st139 <- function(d, chk) d$status[d$check == chk][1]
expect("Round 119 I-139: a clean pair passes every check with its numbers and a plain sentence (F, instruments, Q, Egger intercept, I2GX, Steiger, methods agree, no outliers, proxies or palindromic variants, no overlap, same ancestry, one test, power)",
  all(g139$status %in% c("OK", "NOT APPLICABLE")) && nrow(g139) == 14L && st139(g139, "Ancestry of the datasets") == "NOT APPLICABLE" && st139(reviewer_checks(list(mk139())), "Outliers removed") == "NOT RUN" && !any(grepl("\\bwe\\b", c(g139$reply, b139$reply))) && st139(g139, "Multiple testing") == "NOT APPLICABLE" && grepl("All 30 instruments had an F statistic of at least 10", g139$reply[g139$check == "Instrument strength (F statistic)"], fixed = TRUE) && g139$reply[g139$check == "Power calculation"] == "Power was 80%.")
expect("Round 119 I-139: each problem is flagged REVIEW with its numbers and a reply sentence (weak instruments, under 10 instruments, Q, intercept, I2GX with SIMEX advice, Steiger, methods disagreeing, outliers, proxies, palindromic, overlap, ancestry, uncorrected tests); a missing power calculation is NOT RUN; REVIEW rows come first",
  all(vapply(c("Instrument strength (F statistic)", "Number of instruments", "Heterogeneity (Cochran's Q)", "Directional pleiotropy (MR-Egger intercept)", "I2GX for MR-Egger", "Direction of effect (Steiger)", "Agreement between methods", "Outliers removed", "Proxies used", "Palindromic variants", "Sample overlap", "Ancestry of the datasets", "Multiple testing"), function(k) st139(b139, k) == "REVIEW", TRUE)) &&
  st139(b139, "Power calculation") == "NOT RUN" && b139$status[1] == "REVIEW" && grepl("Bonferroni threshold (P < 0.025)", b139$reply[b139$check == "Multiple testing"], fixed = TRUE) && grepl("3 of the 8 instruments had an F statistic below 10", b139$reply[b139$check == "Instrument strength (F statistic)"][1], fixed = TRUE) &&
  !any(grepl("causes|causal effect of|we state|which is why|and discussed", b139$reply)) && grepl("^2 variant", b139$numbers[b139$check == "Outliers removed"][1]) && grepl("pleiotropy-robust methods are reported", b139$reply[b139$check == "Heterogeneity (Cochran's Q)"][1], fixed = TRUE) &&
  !grepl("pleiotropy-robust methods are reported", { i1 <- reviewer_checks(list(mk139(qp = 0.001, methods = "ivw_mre"))); i1$reply[i1$check == "Heterogeneity (Cochran's Q)"] }, fixed = TRUE))
local({
  h <- studio_new("R119 reviewer"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger", "wm"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = r$exposure_label %||% "expA", outName = r$outcome_label %||% "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger", "wm"))))
  rs <- reviewer_study(h); pk <- build_package(h, c("report", "text", "tables"), 140); html <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  xd <- tempfile("x139-"); utils::unzip(file.path(pk$dir, "draft_methods_results_limitations.docx"), "word/document.xml", exdir = xd); dr <- paste(readLines(file.path(xd, "word", "document.xml"), warn = FALSE), collapse = "")
  xw <- tempfile("w139-"); utils::unzip(file.path(pk$dir, "supplement_tables.xlsx"), "xl/workbook.xml", exdir = xw); wbx <- paste(readLines(file.path(xw, "xl", "workbook.xml"), warn = FALSE), collapse = "")
  expect("Round 119 I-139: the study's self-check runs on real results, and the package has it as a report section and a sheet but not in the draft manuscript text", nrow(rs) >= 12L && grepl("<h2>Reviewer self-check</h2>", html, fixed = TRUE) && grepl("Heterogeneity (Cochran&#39;s Q)|Heterogeneity \\(Cochran's Q\\)", html) &&
    grepl("name=\"Reviewer self-check\"", wbx, fixed = TRUE) && !grepl("Reviewer self-check", dr, fixed = TRUE) && grepl("Run the analysis first", err_of(reviewer_study(studio_new("R119 empty")))))
})
expect("Round 119 I-139 wiring: the Publish step runs the self-check in the background and lists status, check, pair, numbers and the reply sentence; another study's checks are cleared on opening", grepl("BG_ACTIONS$reviewer_check <- function(h, a, ev)", app119, fixed = TRUE) && grepl("+ reviewBlock() + priorBlock() +", js119, fixed = TRUE) && grepl("S.rev = null; S.prior = null; S.priorKey = null;", js119, fixed = TRUE))
real139b <- simex_i2gx; assign("simex_i2gx", function(cx) cx$.ig, envir = globalenv())
c139 <- mk139(); c139$pay$diagnostics[[1]]$p <- NULL; c139$est$method[1] <- NA
m139 <- reviewer_checks(list(c139, list(p = list(mv = TRUE, exNames = list("A (x-1)", "B (x-2)"), outName = "C (y-1)"))), correction = "none"); assign("simex_i2gx", real139b, envir = globalenv())
expect("Round 119 I-139 watcher fixes: a Q without a P value is NOT RUN, an NA method row does not break the intercept or agreement checks, the Egger intercept is found under its real estimand name, and a multivariable pair gets a NOT APPLICABLE row pointing to its own sheets",
  st139(m139, "Heterogeneity (Cochran's Q)") == "NOT RUN" && st139(m139, "Directional pleiotropy (MR-Egger intercept)") == "OK" && st139(m139, "Agreement between methods") == "OK" && st139(m139, "Multivariable pairs") == "NOT APPLICABLE" && grepl("A (x-1) + B (x-2) -> C (y-1)", m139$pair[m139$check == "Multivariable pairs"], fixed = TRUE))
expect("Round 119 I-139 watcher fixes: the screen keeps rows only for the results they were made from (key echoed by the engine, stale notice after a rerun)", grepl("ev(\"reviewer\", key = a$key %||% \"\",", app119, fixed = TRUE) && grepl("if (!S.rev || m.key !== S.rev.key) break;", js119, fixed = TRUE) && grepl("The results changed since the last self-check. Run it again.", js119, fixed = TRUE))
# Round 119 I-147: robustness grid (multiverse analysis): options, combinations, runs in their own folders, table, curve, text, package
local({
  h <- studio_new("R119 grid"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  p <- list(ex = "expA", out = "outB", exName = r$exposure_label %||% "expA", outName = r$outcome_label %||% "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger")); ui_state_set(h$con, "pairs", list(p))
  op <- grid_options(h, p)
  expect("Round 119 I-147: for simulated traits only the F filter can vary; every fixed choice says why (P threshold, clumping, palindromic action, proxies, outliers)", identical(op$values$fmin, c("0", "10")) && length(op$values$pthr) == 1L && length(op$values$pal) == 1L &&
    grepl("simulated traits have fixed instruments", op$why$pthr, fixed = TRUE) && grepl("no outcome proxy was used", op$why$proxies, fixed = TRUE) && grepl("no outlier set was chosen", op$why$outliers, fixed = TRUE) && op$main$fmin == "0")
  ids <- pair_input("expA", "outB")$input$data$variant_id[1:2]
  ui_state_set(h$con, "outliers", list(list(parent = p$folder, chosen = "s1", triggered = list("q"), scenarios = list(list(set = "all", label = "All instruments", ids = list(), n_removed = 0L, eligible = TRUE), list(set = "s1", label = "Radial IVW", ids = as.list(ids), n_removed = 2L, eligible = TRUE, excess_reduction = 3.1, q_p = 0.4)))))
  op <- grid_options(h, p); g <- grid_combos(op, list(fmin = c("0", "10", "99"), outliers = c("off", "on"), pal = c("1", "2", "3")))
  expect("Round 119 I-147: a chosen outlier set makes outlier removal a choice; values that cannot vary are ignored; 4 combinations with the main analysis marked once", identical(op$values$outliers, c("off", "on")) && nrow(g) == 4L && sum(g$main) == 1L && all(nchar(g$code) == 6L) && !anyDuplicated(g$code))
  e0 <- grid_estimate(h, p, g, op)
  opr <- c(op, list(params = pair_context(h, p)$settings, ci = 0.95)); grid_record_sel(h, p, list(fmin = c("0", "10"), outliers = c("off", "on"))); cache <- new.env()
  for (i in seq_len(nrow(g))) grid_record(h, p, grid_run_one(h, p, g[i, ], opr, cache))
  tb <- grid_table(h, p, g); s <- grid_summary(tb); main_b <- Filter(function(x) x$method == "ivw_mre" && x$estimand == "causal_effect", pair_payload(h$dir, r$pair_folder)$estimates)[[1]]$estimate
  expect("Round 119 I-147: every combination runs in its own folder under 05_grid with its own script; the main combination reproduces the main IVW estimate exactly; fewer instruments where variants are left out",
    all(tb$status == "ok") && isTRUE(all.equal(tb$estimate[tb$main], main_b, tolerance = 0)) && all(file.exists(file.path(grid_dir(h, p), "03_pairs", tb$folder, "02_scripts", "01_ivw_mre.R"))) &&
    tb$instruments[tb[["Outlier removal"]] == "on" & tb[["F filter"]] == "0"] == tb$instruments[tb$main] - 2L && e0$n == 4L && e0$left == 4L && grid_estimate(h, p, g, op)$left == 0L && !is.null(grid_read(h, p)$times$run))
  tx <- grid_text(s, "A (x-1)", "B (y-1)", c("F filter", "Outlier removal")); f <- grid_figure(tb, c("fmin", "outliers")); sv <- fig_svg(f)
  f10 <- tb$folder[tb[["F filter"]] == "10" & tb[["Outlier removal"]] == "off"]; s10 <- paste(readLines(file.path(grid_dir(h, p), "03_pairs", f10, "02_scripts", "01_ivw_mre.R"), warn = FALSE), collapse = "\n")
  tbn <- tb; tbn$main <- FALSE; tbn$ci_lower[1] <- NA; sn <- grid_summary(tbn); txn <- grid_text(sn, "A", "B", "F filter"); svn <- fig_svg(grid_figure(tbn, "fmin"))
  expect("Round 119 I-147 watcher fixes: the F filter is the script's own min_f per combination (so it can be relaxed below the main setting); without the main combination the sentence compares with the median; a combination without a CI is drawn without its bar",
    grepl("min_f <- 10", s10, fixed = TRUE) && !isTRUE(sn$main_ok) && grepl("the median of the finished combinations (the main analysis is not among them)", txn$results, fixed = TRUE) && !grepl("NA", svn, fixed = TRUE))
  expect("Round 119 I-147: summary counts, a Results sentence (combinations, same direction, P < alpha, range) and a specification curve with the choice matrix and the main analysis in red",
    s$n == 4L && s$ok == 4L && grepl("varied F filter, Outlier removal, 4 of 4 combinations finished;", tx$results, fixed = TRUE) && grepl("Red: main analysis", sv, fixed = TRUE) && grepl("F filter: 10", sv, fixed = TRUE) && grepl("Outlier removal: on", sv, fixed = TRUE) && grepl("#c53030", sv, fixed = TRUE))
  pk <- build_package(h, c("report", "tables"), 140); html <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  xw <- tempfile("w147-"); utils::unzip(file.path(pk$dir, "supplement_tables.xlsx"), "xl/workbook.xml", exdir = xw); wbx <- paste(readLines(file.path(xw, "xl", "workbook.xml"), warn = FALSE), collapse = "")
  expect("Round 119 I-147: the package has the grid as a Methods sentence, a Results sentence, a supplementary figure (PDF, SVG, PNG) and a sheet", grepl("repeated over 4 combinations of instrument-selection choices", html, fixed = TRUE) && grepl("In a robustness grid for", html, fixed = TRUE) &&
    grepl("Robustness grid (specification curve)", html, fixed = TRUE) && all(file.exists(file.path(pk$dir, "figures", paste0("robustness_grid_", gsub("[^A-Za-z0-9]", "_", p$folder), c(".pdf", ".svg", ".png"))))) && grepl("name=\"Robustness grid\"", wbx, fixed = TRUE))
  gj <- grid_read(h, p, check = FALSE); gj$basis <- "old"; .grid_save(h, p, gj)
  expect("Round 119 I-147: when the main analysis changes, the saved combinations no longer apply (stale, all to run again)", isTRUE(grid_read(h, p)$stale) && grid_estimate(h, p, g, op)$left == 4L && all(grid_table(h, p, g)$status == "not run"))
  expect("Round 119 I-147: a multivariable pair or a pair not run yet is refused with a reason", grepl("single-exposure pairs", err_of(grid_options(h, list(mv = TRUE, folder = "x")))) && grepl("Run the pair first", err_of(grid_options(h, list(ex = "expA", out = "outB")))))
})
expect("Round 119 I-147: a typed P threshold is used only where the pair is clumped on this computer; values are normalised", {
  o1 <- list(main = list(pthr = "5e-08", clump_r2 = "0.001", clump_kb = "10000", fmin = "0", proxies = "on", pal = "2", outliers = "off"), values = list(pthr = c("5e-08", "5e-06"), clump_r2 = c("0.001", "0.01"), clump_kb = "10000", fmin = c("0", "10"), proxies = "on", pal = c("1", "2", "3"), outliers = "off"), custom_pthr = TRUE)
  a <- grid_combos(o1, list(pthr = c("5e-8", "1e-5"))); o2 <- o1; o2$custom_pthr <- FALSE; b <- grid_combos(o2, list(pthr = c("5e-8", "1e-5")))
  identical(sort(a$pthr), c("1e-05", "5e-08")) && identical(b$pthr, "5e-08") && sum(a$main) == 1L })
expect("Round 119 I-147 wiring: options and runs in the background worker one combination at a time, a stop file, resumable, the Results card with counts, time and the curve; capsule and scripts include 05_grid",
  grepl("BG_ACTIONS$grid_run <- function(h, a, ev)", app119, fixed = TRUE) && grepl("if (file.exists(sf)) { stopped <- TRUE; break }", app119, fixed = TRUE) && grepl("figsSection(pair) + gridBlock(pair) +", js119, fixed = TRUE) &&
  grepl("if (m.seq !== G.seq) break;", js119, fixed = TRUE) && grepl("\"04_across_pairs\", \"05_grid\")", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
expect("Round 119 I-147 watcher fix: STROBE-MR item 8 points to the robustness grid when the package has one", grepl("if (any(grepl(\"robustness grid, or multiverse analysis\", txt$methods %||% character(), fixed = TRUE))) \" A robustness grid over instrument-selection choices is in the Methods and the Robustness grid sheet.\"", paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl("robustness grid, or multiverse analysis", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
# Round 119 I-152: read-only comparison of two runs (settings, datasets, instruments, estimates with the change, figure, workbook)
local({
  h <- studio_new("R119 compare"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "A (x-1)", outName = "B (y-1)", folder = r$pair_folder)))
  ids <- pair_input("expA", "outB")$input$data$variant_id[1:3]
  r2 <- studio_run_without(h, "expA", "outB", ids, c("ivw_mre", "egger"), 0.95, idx = 2L, params = list(ci_level = 0.95, min_f = 10))
  ui_state_set(h$con, "sens", list(list(parent = r$pair_folder, remove = as.list(ids), folder = r2$pair_folder, label = r2$label)))
  h2 <- studio_new("R119 compare other"); r3 <- studio_run(h2, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre"), idx = 1L, params = list(ci_level = 0.9)); DBI::dbDisconnect(h2$con)
  before <- tools::md5sum(list.files(file.path(h$dir, "03_pairs"), recursive = TRUE, full.names = TRUE))
  rl <- compare_runs_list(h); lab <- vapply(rl, `[[`, "", "label"); here <- vapply(rl, function(x) isTRUE(x$here), TRUE)
  cmp <- compare_runs(h, rl[[1]], rl[[2]]); tx <- compare_text(cmp); w <- compare_write(h, cmp)
  ot <- rl[[which(!here & vapply(rl, function(x) x$study == "R119 compare other", TRUE))[1]]]; c2 <- compare_runs(h, rl[[1]], ot)
  xw <- tempfile("w152-"); utils::unzip(w$files[grepl("xlsx$", w$files)], "xl/workbook.xml", exdir = xw); wbx <- paste(readLines(file.path(xw, "xl", "workbook.xml"), warn = FALSE), collapse = "")
  expect("Round 119 I-152: the list has this study's pairs and sensitivity sets (by name) and the pairs of other studies", "A (x-1) -> B (y-1)" %in% lab && any(grepl("(sensitivity set)", lab, fixed = TRUE)) && any(!here))
  expect("Round 119 I-152: a pair against its sensitivity set gives the setting that differs (min_f), 3 instruments removed, every estimate with the change, and a plain summary without a test",
    !any(cmp$estimates$exposure == "NA") && nrow(cmp$settings_diff) == 1L && cmp$settings_diff$setting == "min_f" && cmp$counts$removed == 3L && cmp$counts$added == 0L && cmp$counts$common == 37L &&
    isTRUE(all.equal(cmp$estimates$change, cmp$estimates$estimate_B - cmp$estimates$estimate_A)) && any(cmp$estimates$method == "IVW (multiplicative random effects)") &&
    grepl("1 setting differs; 37 instruments in both, 0 added in B and 3 removed in B.", tx[2], fixed = TRUE) && grepl("without a test", tx[length(tx)], fixed = TRUE))
  expect("Round 119 I-152: a pair of another study can be compared (CI level differs; methods only in A are listed with B empty)", "ci_level" %in% c2$settings_diff$setting && any(is.na(c2$estimates$estimate_B)) && c2$b$study == "R119 compare other")
  expect("Round 119 I-152: the comparison is written to 06_comparisons (paired forest PDF, SVG, PNG and a workbook with Summary, Datasets, Settings, Instruments, Estimates), and the pair folders are unchanged",
    all(file.exists(w$files)) && length(w$files) == 4L && startsWith(w$dir, file.path(h$dir, "06_comparisons")) && !identical(w$dir, compare_write(h, c2)$dir) && grepl("_[0-9a-f]{6}$", w$dir) && cmp$datasets$A[cmp$datasets$item == "Outcome"] == "B (y-1)" && all(vapply(c("Summary", "Datasets", "Settings", "Instruments", "Estimates"), function(s) grepl(sprintf("name=\"%s\"", s), wbx, fixed = TRUE), TRUE)) &&
    grepl("<svg", w$svg, fixed = TRUE) && identical(before, tools::md5sum(names(before))) && grepl("Choose two different runs", err_of(compare_runs(h, rl[[1]], rl[[1]]))) && grepl("was not found", err_of(compare_runs(h, rl[[1]], list(study = "R119 compare", here = TRUE, folder = "P99_x")))))
})
expect("Round 119 I-152 wiring: the list and the comparison run in the background; the Results card picks A and B, keys the reply to the chosen runs and opens only a folder inside 06_comparisons", grepl("BG_ACTIONS$compare_run <- function(h, a, ev)", app119, fixed = TRUE) && grepl("file.path(rv$h$dir, \"06_comparisons\", basename(", app119, fixed = TRUE) &&
  grepl("gridBlock(pair) + compareBlock(pair) +", js119, fixed = TRUE) && grepl("if (m.key !== C.key) break;", js119, fixed = TRUE) && grepl("S.grid = {}; S.cr = null;", js119, fixed = TRUE) && grepl("case 'runs_compared': { const C = S.cr", js119, fixed = TRUE) && sum(gregexpr("case 'compare':", js119, fixed = TRUE)[[1]] > 0) == 2L && sum(gregexpr("case 'cmp_open':", js119, fixed = TRUE)[[1]] > 0) == 1L && !grepl("S.cmp = S.cmp || {}", js119, fixed = TRUE) && grepl("only runs the list offered", app119, fixed = TRUE))
expect("Round 119 I-152 watcher fixes: a run without estimates compares without an error, and an MVMR run keeps one row per exposure", {
  e0 <- .cmp_est(list(estimates = list())); k <- c("ivw|causal_effect|x1", "ivw|causal_effect|x2")
  is.data.frame(e0) && nrow(e0) == 0L && grepl("one estimate per exposure", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && length(unique(k)) == 2L })
expect("Round 119 I-160: no two engine files define the same top-level function (a second definition silently replaces the first, depending on the loading order)", {
  fs <- setdiff(list.files(args_dir, pattern = "_core\\.R$|^app\\.R$", full.names = TRUE), character())
  nm <- unlist(lapply(fs, function(f) { l <- readLines(f, warn = FALSE); sub(" <- function.*$", "", grep("^[A-Za-z_.][A-Za-z0-9_.]* <- function", l, value = TRUE)) }))
  !anyDuplicated(nm) })
# Round 119 I-149: reviewer replay viewer (files against SHA256SUMS, scripts rerun in a temporary copy, each number compared, versions, report)
local({
  h <- studio_new("R119 verify"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "A (x-1)", outName = "B (y-1)", folder = r$pair_folder, methods = list("ivw_mre", "egger"))))
  pk <- build_package(h, c("tables", "capsule"), 140); before <- tools::md5sum(list.files(pk$dir, recursive = TRUE, full.names = TRUE))
  src <- verify_source(pk$dir); fl <- verify_files(src$root, src$sums); fc <- verify_files(src$pairs_root, src$capsule_sums); pd <- verify_pairs(src$pairs_root)
  est <- do.call(rbind, lapply(pd, verify_pair)); vs <- verify_versions(src); sm <- verify_summary(rbind(fl, fc), est, vs); od <- tempfile("vr-"); d <- verify_write(src, rbind(fl, fc), est, vs, sm, out_root = od)
  expect("Round 119 I-149: a package and its capsule verify file by file (the capsule carries its own SHA256SUMS), every saved number is reproduced by rerunning the scripts, versions are listed (R first), and nothing is written into the opened folder",
    src$kind == "package" && all(fl$status == "verified") && nrow(fc) > 5L && all(fc$status == "verified") && length(pd) == 1L && nrow(est) >= 4L && all(startsWith(est$status, "verified")) &&
    vs$item[1] == "R" && all(vs$same) && grepl("^Verified:", sm[1]) && identical(before, tools::md5sum(names(before))) && all(file.exists(file.path(d, c("verification_report.html", "verification_report.xlsx")))) && startsWith(d, od))
  cz <- file.path(pk$dir, "reproducibility_capsule.zip"); s2 <- verify_source(cz)
  expect("Round 119 I-149: the capsule zip alone can be opened (unpacked to a temporary folder) and checks itself", s2$kind == "capsule" && all(verify_files(s2$root, s2$sums)$status == "verified") && length(verify_pairs(s2$pairs_root)) == 1L && !startsWith(s2$root, pk$dir))
  cp <- tempfile("tamper-"); dir.create(cp); file.copy(pk$dir, cp, recursive = TRUE); tp <- file.path(cp, basename(pk$dir))
  cat("x", file = file.path(tp, "validation_summary.csv"), append = TRUE); unlink(file.path(tp, "README.txt")); writeLines("extra", file.path(tp, "new.txt"))
  ft <- verify_files(tp, file.path(tp, "SHA256SUMS.txt"))
  pc <- file.path(tempfile("pc-")); dir.create(pc); file.copy(pd[1], pc, recursive = TRUE); pp <- file.path(pc, basename(pd[1])); ef <- list.files(file.path(pp, "04_tables"), pattern = "ivw_mre_estimates.csv", full.names = TRUE)
  e1 <- utils::read.csv(ef); e1$estimate[1] <- e1$estimate[1] * 1.01; utils::write.csv(e1, ef, row.names = FALSE); et <- verify_pair(pp)
  expect("Round 119 I-149: a changed, a missing and an unlisted file are named; a saved number that was edited is not verified, and the summary says Not verified",
    ft$status[ft$file == "validation_summary.csv"] == "changed" && ft$status[ft$file == "README.txt"] == "missing" && ft$status[ft$file == "new.txt"] == "not listed" &&
    any(et$method == "ivw_mre" & et$estimand == "causal_effect" & et$status == "not verified (differs)") && grepl("^Not verified", verify_summary(ft, et, vs)[1]))
  expect("Round 119 I-149: a folder that is not a package or capsule, and a missing path, are refused with a plain reason", grepl("not an MR Studio package or capsule", err_of(verify_source(tempdir()))) && grepl("was not found", err_of(verify_source(file.path(tempdir(), "nope")))))
})
expect("Round 119 I-149 wiring: the check runs as a background job without a study (bg_start attach = FALSE), with progress and a stop file in MR Studio's folder; the Home card lists numbers, versions and files and opens only a report inside verification_reports; the engine file is loaded by main.R",
  grepl("bg_start(jd, \"verify_run\", a, act = \"verify_run\", attach = FALSE)", app119, fixed = TRUE) && grepl("study = if (attach) normalizePath(study_dir, winslash = \"/\") else \"\"", paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) &&
  grepl("file.path(settings_dir(), \"verification_reports\", basename(", app119, fixed = TRUE) && grepl("studyGrid(st.slice(0, 8), 'Recent studies') + newerBlock() + verifyBlock() +", js119, fixed = TRUE) && grepl("if (m.purpose === 'verify')", js119, fixed = TRUE) &&
  grepl("source(file.path(args_dir, \"verify_core.R\"))", paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
local({
  f1 <- data.frame(file = "a.csv", status = "verified", stringsAsFactors = FALSE); e1 <- data.frame(pair = "P", method = "ivw", estimand = "causal_effect", saved = 1, rerun = 1, rel_diff = 0, status = "verified (identical)", note = "", stringsAsFactors = FALSE)
  v1 <- data.frame(item = "R", used = "4.4.3", present = "4.4.3", same = TRUE, stringsAsFactors = FALSE)
  zd <- tempfile("zs-"); dir.create(zd); writeLines("x", file.path(zd, "evil.txt")); zf <- file.path(tempdir(), "zs_test.zip"); zip_write(zf, list(evil.txt = charToRaw("x\n")))
  raw <- readBin(zf, "raw", file.info(zf)$size); pat <- charToRaw("evil.txt"); rep <- charToRaw("../e.txt"); for (i in seq_len(length(raw) - 7L)) if (identical(raw[i:(i + 7L)], pat)) raw[i:(i + 7L)] <- rep; writeBin(raw, zf)
  expect("Round 119 I-149: a stopped check and a missing SHA256SUMS list never read as Verified, the summary names what is rerun and what is checked by checksum only, and a zip with a path outside its folder is refused",
    grepl("^Verified", verify_summary(f1, e1, v1)[1]) && grepl("^Not verified: the check was stopped", verify_summary(f1, e1, v1, stopped = TRUE)[1]) &&
    grepl("^Not verified: there is no SHA256SUMS list", verify_summary(f1[0, ], e1, v1)[1]) && any(grepl("checked by checksum only", verify_summary(f1, e1, v1))) &&
    grepl("paths outside its own folder", err_of(verify_source(zf))))
})
local({
  pf <- tempfile(fileext = ".csv"); dv <- as.character(utils::packageDescription("digest")$Version)
  utils::write.csv(data.frame(package = c("digest", "jsonlite"), version = c(substr(dv, 1, nchar(dv) - 1L), as.character(utils::packageDescription("jsonlite")$Version)), commit = "", stringsAsFactors = FALSE), pf, row.names = FALSE)
  vv <- verify_versions(list(pkgs = pf, session = ""))
  rd <- tempfile("vp-"); for (p in c("P01_a", "05_grid/P5e-06/03_pairs/P01_a", "P02_b")) for (s in c("01_data", "02_scripts", "04_tables")) dir.create(file.path(rd, p, s), recursive = TRUE)
  expect("Round 119 I-149: a version is the same only when it matches exactly (a prefix such as 0.6.3 vs 0.6.39 differs); R without SESSION.txt is not recorded rather than different; robustness-grid folders are rerun after the main pairs",
    is.na(vv$same[1]) && vv$used[1] == "not recorded" && identical(vv$same[2], FALSE) && identical(vv$same[3], TRUE) && identical(grepl("05_grid", verify_pairs(rd)), c(FALSE, FALSE, TRUE)))
})
expect("Round 119 I-149: a check stopped before the first pair gives a Not verified summary instead of an error, and the worker uses an empty table",
  grepl("^Not verified: the check was stopped", verify_summary(data.frame(file = "a", status = "verified", stringsAsFactors = FALSE), NULL, data.frame(item = "R", used = "4", present = "4", same = TRUE), stopped = TRUE)[1]) &&
  grepl("est <- if (length(est)) do.call(rbind, est) else verify_est_empty()", app119, fixed = TRUE))
# Round 119 I-156: newer-dataset alert after a catalogue refresh, and a comparison study that leaves the original unchanged
local({ root <- file.path(tempfile("newer"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE); old_cfg <- Sys.getenv("MRGUI_CONFIG_DIR"); Sys.setenv(MRGUI_CONFIG_DIR = tempfile("cfg")); on.exit(Sys.setenv(MRGUI_CONFIG_DIR = old_cfg), add = TRUE)
  mk <- function(name, src, x, y) { dd <- file.path(library_dir(root), name); dir.create(dd); lib_table_write(data.frame(snp = "rs1", ea = "A", oa = "G", beta = 0.1, se = 0.01), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = name, usable_as_exposure = x, usable_as_outcome = y, source = src), auto_unbox = TRUE)) }
  mk("BMI (ieu-a-2)", list(type = "opengwas", role = "exposure", id = "ieu-a-2", trait = "Body mass index"), TRUE, FALSE)
  mk("CHD (ieu-a-7)", list(type = "opengwas", role = "outcome", id = "ieu-a-7", trait = "Coronary heart disease"), FALSE, TRUE)
  h <- studio_new("BMI CHD", root); study_plan_save(h, list(kind = "basic", aim = "Does BMI cause CHD?", prereg = FALSE))
  ui_state_set(h$con, "pairs", list(list(ex = "lib:BMI (ieu-a-2)", out = "lib:CHD (ieu-a-7)", exName = "BMI (ieu-a-2)", outName = "CHD (ieu-a-7)", folder = "P01_x", methods = list("ivw_mre"), params = list(ci_level = 0.95))))
  DBI::dbDisconnect(h$con); sq <- file.path(root, "BMI CHD", ".engine", "project.sqlite"); md0 <- tools::md5sum(sq)
  cat0 <- function(id, trait, pop, n, year) data.frame(id = id, trait = trait, population = pop, sample_size = n, year = year, author = "A", consortium = "C", stringsAsFactors = FALSE)
  old <- rbind(cat0("ieu-a-2", "Body mass index", "European", 300000, 2015), cat0("ieu-a-7", "Coronary heart disease", "European", 180000, 2015))
  new <- rbind(old, cat0("ieu-b-40", "Body mass index", "European", 680000, 2018), cat0("ieu-b-41", "body mass  index", "East Asian", 900000, 2019), cat0("ieu-b-42", "Body mass index", "European", 100000, 2014), cat0("ieu-b-43", "Height", "European", 700000, 2019))
  u <- newer_used_ids(root); nw <- ogw_newer(old, new, u)
  expect("Round 119 I-156: used OpenGWAS IDs come from the studies through their library entries; only datasets added in the refresh with the same trait (case and spaces ignored) and population that are larger or newer are listed; nothing is listed without an older copy",
    setequal(u$id, c("ieu-a-2", "ieu-a-7")) && identical(nw$new_id, "ieu-b-40") && nw$why == "larger and newer" && nw$study == "BMI CHD" && nw$lib == "lib:BMI (ieu-a-2)" && nrow(ogw_newer(NULL, new, u)) == 0L)
  ogw_newer_save(nw); r1 <- ogw_newer_read(root)
  expect("Round 119 I-156: saved alerts are read back with a key and without a library entry until the newer dataset is downloaded; a comparison study is refused before the download",
    length(r1$rows) == 1L && r1$rows[[1]]$new_lib == "" && grepl("Download the newer dataset", err_of(newer_study("BMI CHD", "lib:BMI (ieu-a-2)", "lib:BMI (ieu-b-40)", root))))
  mk("BMI (ieu-b-40)", list(type = "opengwas", role = "exposure", id = "ieu-b-40", trait = "Body mass index"), TRUE, FALSE)
  r2 <- ogw_newer_read(root); ns <- newer_study("BMI CHD", "lib:BMI (ieu-a-2)", r2$rows[[1]]$new_lib, root)
  h2 <- studio_open(ns$name, root); des <- ui_state_get(h2$con, "design"); pl <- ui_state_get(h2$con, "plan"); DBI::dbDisconnect(h2$con)
  expect("Round 119 I-156: the comparison study copies the question and design with the newer dataset swapped in (names too), drops the run folders, says what it repeats, and leaves the original study's database byte-identical",
    r2$rows[[1]]$new_lib == "lib:BMI (ieu-b-40)" && ns$name == "BMI CHD - newer ieu-b-40" && des[[1]]$ex == "lib:BMI (ieu-b-40)" && des[[1]]$out == "lib:CHD (ieu-a-7)" && des[[1]]$exName == "BMI (ieu-b-40)" && is.null(des[[1]]$folder) &&
    identical(unlist(des[[1]]$methods), "ivw_mre") && grepl("Repeats the study \"BMI CHD\" with the newer dataset BMI (ieu-b-40) in place of BMI (ieu-a-2)", pl$aim, fixed = TRUE) && identical(md0, tools::md5sum(sq)))
  ogw_newer_dismiss(r2$rows[[1]]$key)
  expect("Round 119 I-156: a dismissed alert stays hidden; a second comparison study gets its own name", length(ogw_newer_read(root)$rows) == 0L && newer_study("BMI CHD", "lib:BMI (ieu-a-2)", "lib:BMI (ieu-b-40)", root)$name == "BMI CHD - newer ieu-b-40 2")
})
expect("Round 119 I-156 wiring: the catalogue refresh keeps the old copy, saves the alerts and reports how many match; Home shows the card; a download and the study list reread the alerts",
  grepl("old <- tryCatch(ogw_catalogue_read()", paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && grepl("list(n_newer = nw, first = is.null(old))", paste(readLines(file.path(args_dir, "opengwas_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) &&
  grepl("+ newerBlock() + verifyBlock() +", js119, fixed = TRUE) && grepl("case 'ogw_dl': liveEnd('ogw'); if (m.ok) S.newer = undefined;", js119, fixed = TRUE) && grepl("newer_study = { r <- tryCatch(newer_study(", app119, fixed = TRUE))
local({ root <- file.path(tempfile("newer2"), "MR Studio"); dir.create(library_dir(root), recursive = TRUE)
  mk <- function(name, src) { dd <- file.path(library_dir(root), name); dir.create(dd); lib_table_write(data.frame(snp = "rs1", ea = "A", oa = "G", beta = 0.1, se = 0.01), dd, "standardised")
    atomic_write_text(file.path(dd, "recipe.json"), jsonlite::toJSON(list(trait = name, usable_as_exposure = TRUE, usable_as_outcome = TRUE, source = src), auto_unbox = TRUE)) }
  mk("BMI (ieu-a-2)", list(type = "opengwas", id = "ieu-a-2")); mk("WHR (ieu-a-79)", list(type = "opengwas", id = "ieu-a-79")); mk("CHD (ieu-a-7)", list(type = "opengwas", id = "ieu-a-7"))
  h <- studio_new("Broken", root); ui_state_set(h$con, "pairs", list(list(ex = list(), out = "lib:CHD (ieu-a-7)"), "not a pair")); DBI::dbDisconnect(h$con)
  h <- studio_new("Med", root); ui_state_set(h$con, "design", list(list(ex = "lib:BMI (ieu-a-2)", out = "lib:CHD (ieu-a-7)", med = list(x = "lib:BMI (ieu-a-2)", ms = list("lib:WHR (ieu-a-79)"), y = "lib:CHD (ieu-a-7)")))); DBI::dbDisconnect(h$con)
  u <- newer_used_ids(root)
  expect("Round 119 I-156: a study with an empty or malformed design entry does not hide the others, and mediator datasets are covered",
    any(u$study == "Med" & u$role == "mediator" & u$id == "ieu-a-79") && any(u$study == "Broken" & u$id == "ieu-a-7") && any(u$study == "Med" & u$role == "exposure")) })
# Round 119 I-143: interactive figures in the app (hover values, click selects the variant); the package's static figures are unchanged
local({
  h <- studio_new("R119 inter"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  p1 <- list(ex = "expA", out = "outB", exName = "A (x-1)", outName = "B (y-1)", folder = r$pair_folder, methods = list("ivw_mre", "egger")); ui_state_set(h$con, "pairs", list(p1))
  cx <- pair_context(h, p1); ip <- interactive_pair_plots(cx, 0.95); j <- lapply(ip, function(x) jsonlite::fromJSON(x$json, simplifyVector = FALSE))
  ivw <- cx$est$estimate[cx$est$method == "ivw_mre" & cx$est$estimand == "causal_effect"][1]; sl <- j[[1]]$data[[2]]$y[[2]] / j[[1]]$data[[2]]$x[[2]]
  ws <- as.numeric(sub("^.*IVW weight ([0-9.]+)%.*$", "\\1", unlist(j[[1]]$data[[1]]$text)))
  expect("Round 119 I-143: five interactive per-variant figures (scatter, single-variant forest, funnel, leave-one-out, radial) with hover text naming the rs number, both betas and SEs, P, F and the weight share, customdata IDs for the click, and the same IVW estimate as the engine",
    identical(vapply(ip, `[[`, "", "key"), c("scatter_interactive", "forest_interactive", "funnel_interactive", "loo_interactive", "radial_interactive")) && all(vapply(ip, function(x) isTRUE(x$select), TRUE)) &&
    all(grepl("beta exposure .* \\(SE .*beta outcome .*P exposure .*F .*IVW weight", unlist(j[[1]]$data[[1]]$text))) && setequal(unlist(j[[1]]$data[[1]]$customdata), cx$kept$id[is.finite(cx$kept$bx)]) &&
    abs(sl - ivw) < 1e-10 && abs(sum(ws) - 100) < 0.5 && length(j[[4]]$data[[1]]$x) == nrow(cx$kept) && !any(grepl("\\bwe\\b", vapply(ip, `[[`, "", "caption"))))
  d <- data.frame(id = c("rs1", "rs2"), chr = c(1, 2), pos = c(1e6, 2e6), p = c(1e-9, 1e-10), kept = c(TRUE, FALSE), gene = c("ABC", ""), stringsAsFactors = FALSE)
  s0 <- fig_svg(manhattan_fig(d)); s1 <- fig_svg(manhattan_fig(d, hover = TRUE))
  expect("Round 119 I-143: the Manhattan plot carries hover text and a click target only on the screen; the package version is byte-identical to the drawing without hover",
    !grepl("data-snp", s0) && grepl('<g data-snp="rs1" data-a="selvar" data-v="rs1" style="cursor:pointer;pointer-events:all"><title>rs1: chr 1:1,000,000, P 1e-09, near ABC. Click to select.</title><circle', s1, fixed = TRUE) && grepl("removed. Click", s1) &&
    identical(gsub('<g data-snp="[^"]*" data-a="selvar" data-v="[^"]*" style="cursor:pointer;pointer-events:all"><title>[^<]*</title>(<circle[^>]*/>)</g>', "\\1", s1), s0))
})
expect("Round 119 I-143 wiring: Results receives the interactive per-variant figures; a click on a plotly point, the Check scatter or the Manhattan selects the variant; the panel shows its values and every table row with its data-snp is highlighted",
  grepl("inter = c(tryCatch(interactive_pair_plots(cx, cl)", app119, fixed = TRUE) && grepl("if (x.select && el.on) { el.on('plotly_click'", js119, fixed = TRUE) && grepl("pz = isFinite(z) ? 2 * normTail(z) : NaN", js119, fixed = TRUE) && grepl("'selected.marker.color': '#d69e2e'", js119, fixed = TRUE) && grepl("markSelVar();", js119, fixed = TRUE) &&
  grepl("selVarPanel(S.payloads[pair.folder])", js119, fixed = TRUE) && grepl("data-a=\"selvar\" data-v=\"' + esc(p[4])", js119, fixed = TRUE) && grepl("<tr data-snp=\"' + esc(r.variant_id)", js119, fixed = TRUE) &&
  grepl("p$ledger$threshold %||% pthr, hover = TRUE))", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
local({ d <- manhattan_data(list(list(id = "rs1", bx = 0.2, sx = 0.02, by = 0.05, sy = 0.01, keep = TRUE), list(id = "rs2", bx = 0.1, sx = 0.02, by = 0.02, sy = 0.01, keep = TRUE)), list(rs1 = "1:1000", rs2 = "2:2000"))
  s1 <- fig_svg(manhattan_fig(d, hover = TRUE)); s0 <- fig_svg(manhattan_fig(d))
  expect("Round 119 I-143: the Manhattan hover also gives both betas with SEs, F and the IVW weight share (the package drawing is unchanged); every shared variant table row carries data-snp and a group holding the selected variant opens unless closed by hand",
    grepl("rs1: chr 1:1,000, P [^,]*, beta exposure 0.2 \\(SE 0.02\\), beta outcome 0.05 \\(SE 0.01\\), F 100, IVW weight 80.0%. Click to select.", s1) && !grepl("data-snp|beta exposure", s0) &&
    grepl("rs.map((r) => '<tr data-snp=\"' + esc(r.id) + '\"'", js119, fixed = TRUE) && grepl("st.open[gi] !== false && rs.some((r) => r.id === S.selVar)", js119, fixed = TRUE) && grepl("st.open[g] = !((st._auto || {})[g] ?? st.open[g])", js119, fixed = TRUE)) })
local({ cx <- list(p = list(exName = "A", outName = "B"), kept = data.frame(id = c("rs1", "rs1", "<DEL>", "rs4"), bx = c(0.1, 0.12, 0.2, -0.15), by = c(0.02, 0.03, 0.05, -0.02), sx = 0.01, sy = 0.01, stringsAsFactors = FALSE))
  ip <- interactive_pair_plots(cx); j <- lapply(ip, function(x) jsonlite::fromJSON(x$json, simplifyVector = FALSE)); fy <- unlist(j[[2]]$data[[1]]$y)
  expect("Round 119 I-143: duplicate IDs get their own forest and leave-one-out rows (customdata keeps the ID), IDs are escaped in the hover HTML, numbers carry no padding",
    length(unique(fy)) == 4L && sum(unlist(j[[2]]$data[[1]]$customdata) == "rs1") == 2L && any(grepl("<b>&lt;DEL></b>", unlist(j[[1]]$data[[1]]$text), fixed = TRUE)) && !any(grepl("<b><DEL>", unlist(j[[1]]$data[[1]]$text), fixed = TRUE)) &&
    !any(grepl("SE  |beta exposure  ", unlist(j[[1]]$data[[1]]$text)))) })
# Round 119 I-155: plain-language summary and graphical abstract from fixed templates
local({
  mkcx <- function(ex, out, b, lo, hi, p, scale = "beta", sim = FALSE) list(p = list(exName = ex, outName = out), simulated = sim, settings = list(alpha = 0.05),
    ce = data.frame(method = "ivw_mre", estimate = b, ci_lower = lo, ci_upper = hi, ci_level = 0.95, p = p, scale = scale, n_ivs = 20L, stringsAsFactors = FALSE))
  rvc <- rbind(.rv_row("Instrument strength (F statistic)", "LDL (ieu-a-300) -> CHD (ieu-a-7)", "OK", "", ""), .rv_row("Heterogeneity (Cochran's Q)", "LDL (ieu-a-300) -> CHD (ieu-a-7)", "REVIEW", "", ""), .rv_row("Sample overlap", "study", "OK", "", ""))
  s1 <- plain_summary(list(mkcx("LDL (ieu-a-300)", "CHD (ieu-a-7)", log(1.6), log(1.4), log(1.8), 1e-12, "log_or")), rvc, 1L)
  s2 <- plain_summary(list(mkcx("BMI (ieu-a-2)", "Height (ieu-a-89)", 0.01, -0.02, 0.04, 0.5), mkcx("BMI (ieu-a-2)", "Asthma (x)", 0.01, -0.02, 0.04, 0.5, sim = TRUE)), NULL, 2L); all <- tolower(paste(c(s1, s2), collapse = " "))
  expect("Round 119 I-155: the plain-language summary uses fixed wording: a clear association is 'consistent with' and never proof, an odds ratio is read as a higher risk, a null result is never 'no effect', checks are named in plain words with 'and', several questions and simulated data are flagged, and no banned word appears",
    any(grepl("people whose genetic variants are linked to higher LDL (ieu-a-300) tended to have a higher risk of CHD (ieu-a-7) (odds ratio 1.600; 95% confidence interval 1.400 to 1.800)", s1, fixed = TRUE)) &&
    any(grepl("does not show that changing LDL (ieu-a-300) would change CHD (ieu-a-7)", s1, fixed = TRUE)) && any(grepl("raised questions about the consistency between variants, so", s1, fixed = TRUE)) &&
    any(grepl("found no clear evidence that BMI (ieu-a-2) affects Height (ieu-a-89)", s2, fixed = TRUE)) && any(grepl("This does not show that there is no effect", s2, fixed = TRUE)) &&
    any(grepl("The study asked 2 questions", s2, fixed = TRUE)) && grepl("^These results use simulated data", s2[1]) && !any(vapply(PLAIN_BANNED, function(w) grepl(w, all, fixed = TRUE), TRUE)) && .plain_and(c("a", "b", "c")) == "a, b and c")
  g <- graphical_abstract_fig(list(mkcx("LDL (ieu-a-300)", "CHD (ieu-a-7)", log(1.6), log(1.4), log(1.8), 1e-12, "log_or")), rvc, NULL); sv <- fig_svg(g)
  expect("Round 119 I-155: the graphical abstract is one panel with a title from the dataset names, the main estimate (odds ratio scale for a binary outcome), the key checks with their status and a caution line",
    grepl("LDL (ieu-a-300) and CHD (ieu-a-7): a Mendelian randomization study", sv, fixed = TRUE) && grepl("OR 1.600 (1.400 to 1.800)", sv, fixed = TRUE) && grepl("consistency between variants: needs review", sv, fixed = TRUE) && grepl("strength of the genetic variants: no concern", sv, fixed = TRUE) && grepl("grey: P not below 0.05.", sv, fixed = TRUE) &&
    grepl("never proof of one", sv, fixed = TRUE) && grepl("^<svg[^>]*><title>Graphical abstract. LDL", sv) && !grepl("Made with", sv) && !grepl("SIMULATED", sv) && is.null(graphical_abstract_fig(list(), NULL, NULL)))
  h <- studio_new("R119 plain"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "A (x-1)", outName = "B (y-1)", folder = r$pair_folder, methods = list("ivw_mre", "egger"))))
  pk <- build_package(h, c("report", "figs"), 160); rd <- paste(readLines(file.path(pk$dir, "README.txt"), warn = FALSE), collapse = "\n"); ht <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-155: the package holds plain_language_summary.txt and figures/graphical_abstract (PDF, SVG, PNG), the report has a Plain-language summary section, and the README names the file",
    file.exists(file.path(pk$dir, "plain_language_summary.txt")) && all(file.exists(file.path(pk$dir, "figures", paste0("graphical_abstract.", c("pdf", "svg", "png"))))) && grepl("Plain-language summary", ht) && grepl("plain_language_summary.txt: a plain-language summary", rd, fixed = TRUE))
})
local({
  mk <- function(ex, out, b, lo, hi, p, scale = "beta", m = "ivw_mre") list(p = list(exName = ex, outName = out), simulated = FALSE, settings = list(alpha = 0.05),
    ce = data.frame(method = m, estimate = b, ci_lower = lo, ci_upper = hi, ci_level = NA, p = p, scale = scale, n_ivs = 20L, stringsAsFactors = FALSE))
  mixed <- list(mk("LDL (a)", "CHD (b)", log(1.5), log(1.2), log(1.9), 1e-6, "log_or"), mk("BMI (c)", "SBP (d)", 0.3, 0.1, 0.5, 1e-4), mk("X (e)", "Y (f)", NA, NA, NA, NA), mk("W (g)", "Z (h)", 0.2, 0.1, 0.3, 0.01, m = "egger"))
  sv <- fig_svg(graphical_abstract_fig(mixed, NULL, NULL)); ps <- plain_summary(mixed, NULL, 4L)
  many <- lapply(1:10, function(i) mk(sprintf("E%d (e%d)", i, i), "O (o)", 0.1, 0.0, 0.2, 0.04)); sm <- fig_svg(graphical_abstract_fig(many, NULL, NULL))
  expect("Round 119 I-155: pairs on different scales get their own axis (said in the caption), a missing or non-IVW estimate is left out of the summary and the figure, a missing confidence level reads as 95%, more than 8 pairs are named as such, and only the graphical abstract carries an SVG title",
    grepl("each row on its own scale", sv) && grepl("Estimate or odds ratio", sv) && !grepl("X (e)", sv, fixed = TRUE) && !grepl("W (g)", sv, fixed = TRUE) && !any(grepl("X (e)|W (g)", ps)) && any(grepl("95% confidence interval", ps, fixed = TRUE)) && !any(grepl("NA%", ps)) &&
    grepl("The first 8 of 10 pairs are shown", sm, fixed = TRUE) && !grepl("<title>", fig_svg(manhattan_fig(data.frame(id = "rs1", chr = 1, pos = 1e6, p = 1e-9, kept = TRUE, gene = "", stringsAsFactors = FALSE)))))
})
local({
  h <- studio_new("R119 plain err"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "A (x-1)", outName = "B (y-1)", folder = r$pair_folder, methods = list("ivw_mre"))))
  ps0 <- plain_summary; on.exit(assign("plain_summary", ps0, envir = globalenv()), add = TRUE); assign("plain_summary", function(...) stop("boom 155"), envir = globalenv())
  pk <- build_package(h, c("text"), 160); nt <- paste(pk$notes, collapse = " | ")
  expect("Round 119 I-155: when the plain-language summary itself fails, the package note gives the error and never claims the study has no single-exposure pairs",
    grepl("The plain-language summary could not be written: boom 155", nt, fixed = TRUE) && !grepl("this study has none", nt, fixed = TRUE) && !file.exists(file.path(pk$dir, "plain_language_summary.txt")))
})
local({ r <- .rv_row("Sample overlap", "A -> B", "ODD", "", ""); cx <- list(p = list(exName = "A", outName = "B"), simulated = FALSE, settings = list(alpha = 0.05), ce = data.frame(method = "ivw_mre", estimate = 0.1, ci_lower = 0, ci_upper = 0.2, ci_level = 0.95, p = 0.04, scale = "beta"))
  expect("Round 119 I-155: a check status outside the known four is shown in lower case in the graphical abstract instead of failing", grepl("overlap between the two samples: odd", fig_svg(graphical_abstract_fig(list(cx), r, NULL)), fixed = TRUE)) })
# Round 119 I-161, I-162, I-154: citation labels, locale-free sources, journal presets and citation styles
local({
  lab <- cite_labels(); src <- unlist(lapply(list.files(args_dir, "_core\\.R$", full.names = TRUE), readLines, warn = FALSE)); src <- src[!grepl("^\\s*#", src)]
  g <- unlist(regmatches(src, gregexpr("\\[[A-Z0-9][^][\"]*[0-9]{4}[a-z]?[^][\"]*\\]", src))); tk <- sub("%s$", "", unique(trimws(unlist(strsplit(gsub("^\\[|\\]$", "", g), ",")))))
  keys <- vapply(REFS, function(r) r$key, "")
  expect("Round 119 I-161: every reference has its own in-text label (a and b by title for the same first author and year), every bracketed citation in the engine names exactly one reference, BibTeX keys are unique, the duplicate Rees 2019 entry is gone and the STROBE-MR statement has its own title",
    !anyDuplicated(lab) && all(tk %in% lab) && length(tk) > 30L && !anyDuplicated(keys) && is.null(REFS$rees2019robust) && !"rees2019robust" %in% unlist(METHOD_REFS) &&
    identical(unname(lab[c("bowden2016i2", "bowden2016", "bowden2018", "bowden2018het", "burgess2017", "burgess2017sens", "burgess2018", "burgess2018hetpen")]), c("Bowden 2016a", "Bowden 2016b", "Bowden 2018a", "Bowden 2018b", "Burgess 2017a", "Burgess 2017b", "Burgess 2018a", "Burgess 2018b")) &&
    grepl("the STROBE-MR statement$", REFS$skrivankova2021$title) && grepl("explanation and elaboration", REFS$skrivankova2021ee$title))
  code <- unlist(lapply(c(list.files(args_dir, "_core\\.R$", full.names = TRUE), file.path(args_dir, c("app.R", "main.R"))), function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[!grepl("^\\s*#", x)] }))
  expect("Round 119 I-162: no engine code line holds a non-ASCII character (Greek letters, arrows and the like are written as escapes), so the Word report stays valid XML in any locale",
    !any(grepl("[^\\x01-\\x7f]", code, perl = TRUE)) && grepl("names(est) <- sub(\"BETA\", \"\\u03b2\"", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  u <- c("hemani2018", "bowden2016", "bowden2016i2", "burgess2013", "burgess2023")
  x <- c("IVW [Burgess 2013, Burgess 2023].", "Median [Bowden 2016b] and I2 [Bowden 2016a]; again [Burgess 2013]; plotly [1,2,3] and [Unknown 2020] stay.")
  v <- cite_apply(x, u, "vancouver"); a <- cite_apply(x, u, "ama"); p <- cite_apply(x, u, "apa"); hv <- cite_apply(x, u, "harvard"); d <- cite_apply(x, u, "default")
  expect("Round 119 I-154: citation styles renumber in order of first mention (ranges joined, references never cited go last), set superscript marks for AMA, give author-year forms for APA and Harvard, leave unknown or non-citation brackets alone, and the default leaves the text as it was",
    identical(v$x[1], "IVW [1, 2].") && grepl("Median [3] and I2 [4]; again [1]; plotly [1,2,3] and [Unknown 2020] stay.", v$x[2], fixed = TRUE) && identical(v$order, c("burgess2013", "burgess2023", "bowden2016", "bowden2016i2", "hemani2018")) &&
    identical(a$x[1], "IVW \0021,2\003.") && identical(cite_plain(a$x[1]), "IVW [1,2].") && identical(cite_html(a$x[1]), "IVW <sup>1,2</sup>.") &&
    grepl("(Burgess et al., 2013; Burgess et al., 2023)", p$x[1], fixed = TRUE) && grepl("Median (Bowden et al., 2016b)", p$x[2], fixed = TRUE) && grepl("(Burgess et al. 2013; Burgess et al. 2023)", hv$x[1], fixed = TRUE) &&
    identical(p$order[1:2], c("bowden2016", "bowden2016i2")) && identical(d$x, x) && identical(d$order, u) && identical(.cite_ranges(c(5, 1, 2, 3, 7)), "1-3,5,7") &&
    identical(ref_style_text("burgess2013", "default"), ref_text(REFS$burgess2013)) && startsWith(ref_style_text("burgess2013", "vancouver", 1), "1. Burgess S, Butterworth A, Thompson SG. Mendelian randomization analysis") &&
    grepl("PMID: 24114802.$", ref_style_text("burgess2013", "vancouver")) && !grepl("PMID", ref_style_text("burgess2013", "ama")) && startsWith(ref_style_text("burgess2013", "apa", NULL, "Burgess 2013"), "Burgess, S., Butterworth, A., & Thompson, S. G. (2013). Mendelian randomization analysis") &&
    grepl("https://doi.org/", ref_style_text("burgess2013", "nature"), fixed = TRUE))
  cf <- journal_presets_file(); if (file.exists(cf)) file.remove(cf)
  p0 <- journal_presets(); ja0 <- journal_preset("JAMA Network Open"); pl0 <- journal_preset("PLOS Medicine"); journal_presets_save(list(list(name = "My journal", style = "apa", main_words = "4000", dpi = "9999", formats = list("tiff", "doc")), list(name = "PLOS Medicine", style = "bogus", abstract_words = "250")))
  p1 <- journal_presets(); mj <- journal_preset("My journal"); pl <- journal_preset("PLOS Medicine"); e2 <- err_of(journal_presets_save(list(list(name = "X"), list(name = "X"))))
  expect("Round 119 I-154: journal presets ship only checked values (PLOS Medicine, JAMA Network Open) plus publisher families with limits left to the user, and the user's own list adds presets or replaces a built-in one, with values cleaned (dpi capped, unknown styles and formats dropped) and duplicate names refused",
    length(p0) == 4L && identical(ja0$main_words, 3000L) && identical(ja0$display_items, 5L) && is.na(ja0$abstract_words) && identical(ja0$style, "ama") &&
    identical(pl0$style, "vancouver") && identical(pl0$formats, c("TIFF", "EPS")) && !isTRUE(pl0$user) && all(nzchar(vapply(p0[1:2], `[[`, "", "checked"))) && !any(nzchar(vapply(p0[3:4], `[[`, "", "checked"))))
  expect("Round 119 I-154: a user preset is cleaned and can override a built-in one",
    length(p1) == 5L && identical(mj$style, "apa") && identical(mj$main_words, 4000L) && identical(mj$dpi, 600L) && identical(mj$formats, "TIFF") && isTRUE(mj$user) &&
    identical(pl$style, "default") && identical(pl$abstract_words, 250L) && isTRUE(pl$user) && grepl("same name", e2) && is.null(journal_preset("")) && is.null(journal_preset("nope")))
  file.remove(cf)
})
local({
  # Round 119 (I-181): the XML check uses the XML package, which the runtime ships (xml2 is not in it, so the check failed on every build)
  .xml_ok <- function(f) !inherits(tryCatch(XML::xmlParse(f, error = function(...) stop("invalid XML")), error = function(e) e), "error")
  h <- studio_new("R119 journal"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger", "wm"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "A (x-1)", outName = "B (y-1)", folder = r$pair_folder, methods = list("ivw_mre", "egger", "wm"))))
  pj <- build_package(h, c("report", "text", "figs"), 160, journal = "JAMA Network Open"); jc <- readLines(file.path(pj$dir, "journal_check.txt"))
  ht <- paste(readLines(file.path(pj$dir, "report.html"), warn = FALSE), collapse = "\n"); dx <- utils::unzip(file.path(pj$dir, "report.docx"), "word/document.xml", exdir = tempfile()); dd <- paste(readLines(dx, warn = FALSE), collapse = "")
  d2 <- utils::unzip(file.path(pj$dir, "draft_methods_results_limitations.docx"), "word/document.xml", exdir = tempfile()); rd <- paste(readLines(file.path(pj$dir, "README.txt"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-154: with a journal preset the report, draft and HTML use its citation style (AMA superscript numbers in order of first mention, numbered reference list), the Word files stay valid XML, and journal_check.txt gives word counts against the limits, display items and figure resolution",
    any(grepl("^Journal preset: JAMA Network Open \\(from https://jamanetwork.com", jc)) && any(grepl("Reference style: AMA.", jc, fixed = TRUE)) && any(grepl("together: [0-9]+ words \\(journal limit 3000\\)", jc)) &&
    any(grepl("the journal allows 5 in the main text", jc, fixed = TRUE)) && grepl("<sup>1</sup>", ht, fixed = TRUE) && !grepl("[Burgess 2023]", ht, fixed = TRUE) && grepl("<h2>References</h2><ol><li>Burgess S, Davey Smith G", ht, fixed = TRUE) &&
    grepl("superscript", dd, fixed = TRUE) && .xml_ok(dx) && .xml_ok(d2) &&
    !grepl("\002", dd, fixed = TRUE) && grepl("journal_check.txt: word counts", rd, fixed = TRUE) && !length(ls(FIG_OPTS)))
  pp <- build_package(h, c("figs"), 160, journal = "PLOS Medicine"); p0 <- build_package(h, c("report", "figs"), 160)
  t0 <- list.files(file.path(p0$dir, "figures"), recursive = TRUE); h0 <- paste(readLines(file.path(p0$dir, "report.html"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-154: a preset that lists TIFF adds an LZW TIFF of every figure at its resolution, a figures-only build writes no journal check, and without a preset nothing changes (no TIFF, no journal check, author-year citations)",
    length(list.files(file.path(pp$dir, "figures"), "\\.tif$", recursive = TRUE)) == length(list.files(file.path(pp$dir, "figures"), "\\.png$", recursive = TRUE)) && !file.exists(file.path(pp$dir, "journal_check.txt")) &&
    !any(grepl("\\.tif$", t0)) && !file.exists(file.path(p0$dir, "journal_check.txt")) && grepl("[Burgess 2023]", h0, fixed = TRUE) && !grepl("<sup>", h0, fixed = TRUE))
})
expect("Round 119 I-154: the Publish step lists the journal presets, shows the chosen preset's limits and source, edits the user's own presets, and sends the preset with the build",
  grepl("if (screen === 'export' && !S.jpre) send('journal_presets');", js119, fixed = TRUE) && grepl("notesCard() + jpSection() +", js119, fixed = TRUE) && grepl("journal: S.journal || null", js119, fixed = TRUE) &&
  grepl("send('journal_presets_save', { presets: own })", js119, fixed = TRUE) && grepl("e.target.dataset.jp && S.jpEdit", js119, fixed = TRUE) &&
  grepl("journal = a$journal", app119, fixed = TRUE) && grepl("journal_presets_save = {", app119, fixed = TRUE))
local({ f1 <- tempfile(fileext = ".docx"); f0 <- tempfile(fileext = ".docx"); rows <- data.frame(item = "1a", section = "Title", asks = "a", status = "FILLED", provides = "b", where = "c", page = "", stringsAsFactors = FALSE)
  strobe_write(f1, rows, "S", journal_preset("JAMA Network Open")); strobe_write(f0, rows, "S"); rd <- function(f) paste(readLines(utils::unzip(f, "word/document.xml", exdir = tempfile()), warn = FALSE), collapse = "")
  expect("Round 119 I-154: with a journal preset the STROBE-MR checklist names the journal and gives the official checklist references in its style; without one it is unchanged",
    grepl("Prepared for JAMA Network Open.", rd(f1), fixed = TRUE) && grepl("Reference style|reference style \\(AMA\\)", rd(f1)) && !grepl("Prepared for", rd(f0), fixed = TRUE) && grepl("PMID 34698778", rd(f0), fixed = TRUE) && !grepl("PMID", rd(f1), fixed = TRUE)) })
local({ REFS$zz_many <<- list(pmid = "", key = "ZZ", authors = "Aa A, Bb B, Cc C, Dd D, Ee E, Ff F, Gg G", title = "T", journal = "J", year = "2020", vol = "1", pages = "2", doi = "")
  on.exit(REFS$zz_many <<- NULL, add = TRUE); v <- ref_style_text("zz_many", "vancouver"); a <- ref_style_text("zz_many", "ama")
  jp <- .jp_norm(list(name = "W", style = "ama", width_mm = "500", abstract_words = "250")); jc <- journal_check_text(jp, list(methods = "a b", results = "c", limitations = "d [1, 2]"), 3L, 1L)
  expect("Round 119 I-154: Vancouver lists six authors and AMA three when there are more than six, a preset width is kept within 40 to 250 mm and reported, the abstract is named as not counted, and words exclude citation numbers",
    startsWith(v, "Aa A, Bb B, Cc C, Dd D, Ee E, Ff F, et al. T.") && startsWith(a, "Aa A, Bb B, Cc C, et al. T.") && identical(jp$width_mm, 250L) &&
    any(grepl("Figures: 250 mm wide (from the preset; the Word and PDF reports show figures at most 160 mm wide, the page width); PNG at 300 dpi", jc, fixed = TRUE)) && identical(.jp_norm(list(name = "n", width_mm = 45))$width_mm, 60L) && any(grepl("MR Studio does not write the abstract, so it is not counted; keep it within 250 words", jc, fixed = TRUE)) &&
    any(grepl("Methods, Results and Limitations together: 4 words", jc, fixed = TRUE)) && identical(journal_preset("Cell Press journals")$style, "apa")) })
expect("Round 119 I-154: a preset's figure width replaces the Publish width in the UI and in the build", grepl("if (jw && jw.width_mm) return jw.width_mm;", js119, fixed = TRUE) &&
  grepl("if (!is.null(jp) && !is.na(jp$width_mm)) width_mm <- jp$width_mm", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
local({ old <- REFS; on.exit(REFS <<- old, add = TRUE)
  REFS$gwas_c1 <<- list(key = "G1", authors = "Genomes Project Consortium.", title = "A global reference", journal = "Nature", year = "2015", vol = "526", pages = "68-74", doi = "")
  REFS$gwas_n1 <<- list(key = "G2", authors = "Unknown authors.", title = "GWAS of x", year = "")
  REFS$gwas_b1 <<- list(key = "G3", authors = "Burgess S, Other A.", title = "Zeta", year = "2013")
  for (i in 1:30) REFS[[sprintf("gwas_z%02d", i)]] <<- list(key = "Z", authors = "Neale Lab.", title = sprintf("t%02d", i), year = "2018")
  lab <- cite_labels(c("burgess2013", "gwas_b1", sprintf("gwas_z%02d", 1:30)))
  expect("Round 119 I-154 (watcher B): group authors keep their name without invented initials, unknown authors read as such, more than 26 same-year references keep unique labels, and a GWAS reference never moves a fixed label",
    startsWith(ref_style_text("gwas_c1", "apa", NULL, "x 2015"), "Genomes Project Consortium (2015).") && !grepl(", .", ref_style_text("gwas_c1", "nature"), fixed = TRUE) &&
    startsWith(ref_style_text("gwas_n1", "harvard", NULL, "x"), "Unknown authors (") && identical(unname(lab[["burgess2013"]]), "Burgess 2013") && identical(unname(lab[["gwas_b1"]]), "Burgess 2013b") &&
    !anyDuplicated(lab) && !any(grepl("NA", lab)) && identical(.cite_surname("Neale Lab UKB"), "Neale Lab UKB")) })
local({ x <- '<img alt="Plot [Burgess 2013]"><p>Text [Burgess 2013, Burgess 2023] and code a[0] or {"k":[1,2]}.</p>'
  r <- cite_apply(x, c("burgess2013", "burgess2023"), "ama"); h <- cite_html(r$x)
  f <- tempfile(fileext = ".docx"); docx_write(f, list(list(type = "note", text = "Italic \0021\003 after."), list(type = "table", data = data.frame(A = "[Burgess 2013]", stringsAsFactors = FALSE))))
  dd <- paste(readLines(utils::unzip(f, "word/document.xml", exdir = tempfile()), warn = FALSE), collapse = "")
  bl <- .cite_blocks(list(list(type = "p", text = "See [Burgess 2023]."), list(type = "table", data = data.frame(A = "[Burgess 2013]", stringsAsFactors = FALSE)), list(type = "p", text = "r", ref = "burgess2013")), c("burgess2013", "burgess2023"), "vancouver")
  expect("Round 119 I-154 (watcher B): in HTML the numbers in attributes stay in brackets and code brackets are untouched, superscript runs keep italic, and table cells are numbered in reading order",
    grepl('alt="Plot [1]"', h, fixed = TRUE) && grepl("Text <sup>1,2</sup>", h, fixed = TRUE) && grepl('a[0] or {"k":[1,2]}', h, fixed = TRUE) &&
    grepl("<w:rPr><w:i/><w:vertAlign w:val=\"superscript\"/></w:rPr>", dd, fixed = TRUE) && grepl("<w:r><w:rPr><w:i/></w:rPr><w:t xml:space=\"preserve\"> after.", dd, fixed = TRUE) &&
    identical(bl[[1]]$text, "See [1].") && identical(bl[[2]]$data$A, "[2]") && startsWith(bl[[3]]$text, "1. Burgess S, Davey Smith G")) })
local({ cf <- journal_presets_file(); dir.create(dirname(cf), showWarnings = FALSE, recursive = TRUE); writeLines("{not json", cf); e <- err_of(journal_presets_save(list(list(name = "A"))))
  kept <- readLines(cf); file.remove(cf); jp <- .jp_norm(list(name = "D", dpi = "150", formats = list("TIFF"))); jp$tiff_ok <- FALSE
  jc <- journal_check_text(jp, list(methods = "a", results = "b", limitations = "c"), 1L, 0L)
  expect("Round 119 I-154 (watcher B): an unreadable preset file is never replaced, dpi is capped at 600 and the check reports the resolution actually written, and a TIFF that could not be written is said so",
    grepl("could not be read, so it was not replaced", e, fixed = TRUE) && identical(kept, "{not json") && identical(.jp_norm(list(name = "x", dpi = 2400))$dpi, 600L) &&
    any(grepl("PNG at 300 dpi; TIFF was asked for but this R cannot write TIFF files", jc, fixed = TRUE)) &&
    grepl("S.jpRename = S.journal === e.orig && e.orig ?", js119, fixed = TRUE) && grepl("if (S.jpRename && S.journal === S.jpRename[0]) S.journal = S.jpRename[1];", js119, fixed = TRUE)) })
expect("Round 119 I-154 (watcher B r2): a label starting with a digit (1000 Genomes) is numbered too, the 1000 Genomes citation in the text uses its label, and group detection uses whole words",
  identical(cite_apply("Panel [1000 Genomes Project Consortium 2015].", "kgp2015", "vancouver")$x, "Panel [1].") && identical(unname(cite_labels("kgp2015")), "1000 Genomes Project Consortium 2015") &&
  grepl("[1000 Genomes Project Consortium 2015]", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) && !.cite_group("Teamson AB") && .cite_group("Neale Lab"))
expect("Round 119 I-154 (watcher B r3): every image in the Word and PDF reports, the graphical abstract included, is at most 160 mm wide, the page width",
  !grepl("min(wmm, 170)", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
expect("Round 119 Phase D: the zip CRC-32 from digest equals the byte loop on every input (empty, one byte, long, values above 2^31) and the standard check value of 123456789",
  { set.seed(7); xs <- c(list(raw(0), as.raw(0), as.raw(255), charToRaw("123456789")), lapply(c(3, 1000, 40000), function(n) as.raw(sample(0:255, n, TRUE))))
    all(vapply(xs, function(x) identical(crc32_raw(x), crc32_loop(x)), TRUE)) && identical(crc32_raw(charToRaw("123456789")), -873187034L) })
expect("Round 119 Phase D: a figure drawn from plot data built once for the three devices is pixel-identical to print(g), and the figures script still records print(g)",
  { g <- ggplot2::ggplot(data.frame(x = 1:9, y = c(3, 1, 4, 1, 5, 9, 2, 6, 5)), ggplot2::aes(x, y)) + ggplot2::geom_point() + ggplot2::geom_smooth(method = "lm", formula = y ~ x) + ggplot2::labs(title = "check")
    td <- tempfile(); dir.create(td); bd <- NULL; rn <- function() { grid::grid.newpage(); if (is.null(bd)) bd <<- ggplot2::ggplot_build(g); grid::grid.draw(ggplot2::ggplot_gtable(bd)) }
    attr(rn, "rec") <- function() print(g); a <- .fig_write(file.path(td, "a"), 120, 80, function() print(g)); b <- .fig_write(file.path(td, "b"), 120, 80, rn)
    pa <- grep("\\.png$", a, value = TRUE); pb <- grep("\\.png$", b, value = TRUE)
    length(pa) == 1L && length(pb) == 1L && identical(png::readPNG(pa), png::readPNG(pb)) && identical(names(formals(.fig_write)), c("base", "w_mm", "h_mm", "draw")) &&
      length(gregexpr("attr(rn, \"rec\") <- function() print(g); f <- .fig_write(", paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE)[[1]]) == 2L })
expect("Round 119 I-163: the redraw scripts parse again: FIG_OPTS (an environment) is left out of the dumped definitions and written as list2env with this build's dpi and TIFF choice",
  { old <- as.list(FIG_OPTS); on.exit({ rm(list = ls(FIG_OPTS), envir = FIG_OPTS); for (k in names(old)) assign(k, old[[k]], envir = FIG_OPTS) }, add = TRUE)
    assign("dpi", 600, envir = FIG_OPTS); assign("tiff", TRUE, envir = FIG_OPTS); e <- new.env(); eval(parse(text = .fig_opts_def()), e)
    !("FIG_OPTS" %in% .fig_deps(".fig_write")) && identical(e$FIG_OPTS$dpi, 600) && isTRUE(e$FIG_OPTS$tiff) &&
      { df <- tempfile(); dump(.fig_deps(".fig_write"), file = df, envir = environment(extra_figures)); !inherits(tryCatch(parse(text = c(readLines(df), .fig_opts_def())), error = function(e) e), "error") } })
expect("Round 119 I-142: the offline guide is built from docs/USER_GUIDE.md into HTML and PDF, every in-page link and each step section exists, other docs link online, and an unchanged guide is reused",
  { od <- file.path(tempdir(), "guide119"); unlink(od, recursive = TRUE); md <- find_guide_md(args_dir); g <- guide_offline(md, od); g2 <- guide_offline(md, od)
    h <- paste(readLines(g$html, encoding = "UTF-8", warn = FALSE), collapse = "\n"); ids <- sub("^id=\"", "", sub("\"$", "", regmatches(h, gregexpr("id=\"[^\"]+\"", h))[[1]]))
    lk <- sub("^href=\"#", "", sub("\"$", "", regmatches(h, gregexpr("href=\"#[^\"]+\"", h))[[1]]))
    st <- vapply(names(GUIDE_STEP_ANCHORS), function(k) grepl(sprintf("url=user_guide.html#%s\"", GUIDE_STEP_ANCHORS[[k]]), paste(readLines(file.path(od, paste0("step_", k, ".html"))), collapse = "")), TRUE)
    isTRUE(g$built) && !isTRUE(g2$built) && !is.na(g$pdf) && file.size(g$pdf) > 20000 && all(GUIDE_STEP_ANCHORS %in% ids) && length(lk) >= 8L && all(lk %in% ids) && all(st) &&
      grepl(paste0("href=\"", dirname(GUIDE_URL), "/TUTORIAL_LDL_CHD.md\""), h, fixed = TRUE) && grepl(GUIDE_URL, h, fixed = TRUE) && startsWith(.file_url(g$html), "file:///") })
expect("Round 119 I-142: the guide PDF blocks turn headings, lists, tables and code into pdf_write blocks with markdown removed",
  { b <- guide_blocks(c("# T", "", "Some **bold** and [a link](#x) and [web](https://e.org) `code`.", "- item one", "", "| A | B |", "|---|---|", "| 1 | 2 |", "", "```", "x <- 1", "```", "### Sub"))
    identical(vapply(b, `[[`, "", "type"), c("title", "p", "p", "table", "note", "h2")) && identical(b[[2]]$text, "Some bold and a link and web (https://e.org) code.") && identical(b[[3]]$text, "- item one") && identical(names(b[[4]]$data), c("A", "B")) && identical(b[[5]]$text, "x <- 1") })
expect("Round 119 I-142: open_guide accepts only the seven step names, the step '?' button is in the study sidebar, and the docs folder ships with the app",
  { ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- js119; tc <- paste(readLines(file.path(args_dir, "..", "shell", "tauri.conf.json"), warn = FALSE), collapse = "\n")
    grepl("st %in% names(GUIDE_STEP_ANCHORS)", ap, fixed = TRUE) && grepl("data-a=\"open_guide\" data-v=\"' + STEPS[ai][1]", js, fixed = TRUE) && grepl("send('open_guide', { step: STEPS.some((s) => s[1] === v) ? v : '' })", js, fixed = TRUE) &&
      grepl("\"../../docs/\": \"docs/\"", tc, fixed = TRUE) && identical(unname(GUIDE_STEP_ANCHORS), c("1-question", "2-data", "3-check", "4-methods", "5-run", "6-results", "7-publish")) })
expect("Round 119 I-142 (watcher): file addresses encode #, ?, & and spaces in each segment and keep a Windows drive letter",
  identical(.file_url("C:/Users/Ana #1/x y.html"), "file:///C:/Users/Ana%20%231/x%20y.html") && identical(.file_url("/Users/a&b/r?s.html"), "file:///Users/a%26b/r%3Fs.html"))
expect("Round 119 I-142 (watcher): when the PDF cannot be written the HTML has no PDF link, the failure is remembered (not retried on every open), and a later guide change rebuilds; the UI clears its notice when the guide opened",
  { od <- file.path(tempdir(), "guide119b"); unlink(od, recursive = TRUE); md <- tempfile(fileext = ".md"); writeLines(c("# G", "", "### 1. Question", "", "Text."), md)
    pw <- pdf_write; assign("pdf_write", function(path, blocks) stop("no pdf here"), envir = globalenv()); on.exit(assign("pdf_write", pw, envir = globalenv()), add = TRUE)
    g1 <- guide_offline(md, od); g2 <- guide_offline(md, od); h1 <- paste(readLines(g1$html), collapse = "")
    assign("pdf_write", pw, envir = globalenv()); writeLines(c("# G", "", "### 1. Question", "", "Text two."), md); g3 <- guide_offline(md, od); h3 <- paste(readLines(g3$html), collapse = "")
    isTRUE(g1$built) && is.na(g1$pdf) && !grepl("user_guide.pdf", h1, fixed = TRUE) && identical(readLines(file.path(od, "source.md5"))[2], "pdf ok") && !isTRUE(g2$built) &&
      isTRUE(g3$built) && !is.na(g3$pdf) && grepl("href=\"user_guide.pdf\"", h3, fixed = TRUE) && !length(list.files(od, "\\.tmp$")) &&
      grepl("case 'guide_opened':", js119, fixed = TRUE) && grepl("ev(\"guide_opened\", ok = !inherits(r, \"error\"), url = url)", app119, fixed = TRUE) })
expect("Round 119 I-141: the sample study copies its two datasets into the Data library (once), sets the question, pair, methods and sample overlap of the validated study, and a second one gets its own name",
  { rt <- tempfile(); dir.create(rt); h1 <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); h2 <- sample_study_create(root = rt, src = file.path(args_dir, "sample"))
    on.exit({ try(DBI::dbDisconnect(h1$con), silent = TRUE); try(DBI::dbDisconnect(h2$con), silent = TRUE) }, add = TRUE)
    d <- ui_state_get(h1$con, "design"); pl <- ui_state_get(h1$con, "plan"); ov <- overlap_get(h1)
    all(dir.exists(file.path(rt, "Data library", SAMPLE_SETS))) && identical(basename(h1$dir), "Sample study insomnia on Alzheimer disease") && identical(basename(h2$dir), "Sample study insomnia on Alzheimer disease 2") &&
      isTRUE(pl$sample) && identical(d[[1]]$ex, "lib:Sample insomnia") && identical(d[[1]]$out, "lib:Sample Alzheimer disease") && identical(unlist(d[[1]]$methods), SAMPLE_METHODS) &&
      identical(ov[[1]]$answer, "none") && all(sort(unname(SAMPLE_SETS)) %in% vapply(library_list(rt), function(r) as.character(r$trait %||% ""), "")) })
expect("Round 119 I-141: a different dataset already named like a sample dataset is never overwritten, and missing sample data give a clear message",
  { rt <- tempfile(); d <- file.path(rt, "Data library", "Sample insomnia"); dir.create(d, recursive = TRUE); writeLines("x", file.path(d, "standardised.parquet"))
    e1 <- err_of(sample_study_create(root = rt, src = file.path(args_dir, "sample"))); e2 <- err_of(sample_study_create(root = tempfile(), src = tempfile()))
    grepl("already has a dataset named \"Sample insomnia\" that is not the sample data", e1, fixed = TRUE) && identical(readLines(file.path(d, "standardised.parquet")), "x") && grepl("not in this installation", e2, fixed = TRUE) })
expect("Round 119 I-141: the installation check passes on the validated numbers, says which differ, counts a left-out method as not run, and is not_run before the pair is saved",
  { rt <- tempfile(); dir.create(rt); h <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); on.exit(try(DBI::dbDisconnect(h$con), silent = TRUE), add = TRUE)
    c0 <- sample_check(h); ui_state_set(h$con, "pairs", list(list(ex = "lib:Sample insomnia", out = "lib:Sample Alzheimer disease", rev = FALSE, folder = "P01_x")))
    mk <- function(iv, se, k, eg) data.frame(Method = c("IVW (multiplicative random effects)", "MR-Egger", "MR-Egger", "Weighted median")[if (is.na(eg)) c(1, 4) else 1:4], estimand = c("causal_effect", "causal_effect", "intercept", "causal_effect")[if (is.na(eg)) c(1, 4) else 1:4],
      estimate = c(iv, eg, -0.004, 0.904011)[if (is.na(eg)) c(1, 4) else 1:4], se = c(se, 1.297, 0.0149, 0.64)[if (is.na(eg)) c(1, 4) else 1:4], n_ivs_used = k, stringsAsFactors = FALSE)
    pr <- pair_results; on.exit(assign("pair_results", pr, envir = globalenv()), add = TRUE)
    assign("pair_results", function(dir, folder) mk(0.973184, 0.436494, 38L, 1.301742), envir = globalenv()); c1 <- sample_check(h)
    assign("pair_results", function(dir, folder) mk(0.95, 0.436494, 38L, 1.301742), envir = globalenv()); c2 <- sample_check(h)
    assign("pair_results", function(dir, folder) mk(0.973184, 0.436494, 38L, NA), envir = globalenv()); c3 <- sample_check(h)
    identical(c0$state, "not_run") && identical(c1$state, "passed") && all(vapply(c1$rows, function(r) isTRUE(r$ok), TRUE)) && identical(c2$state, "differs") && identical(c2$rows[[1]]$ok, FALSE) &&
      identical(c3$state, "passed") && is.na(c3$rows[[4]]$ok) })
expect("Round 119 I-141 and I-164: the Home card and sidebar notes of the sample study are wired, the library is sent before the study, and the studies reply renders and breaks before its comment",
  grepl("data-a=\"sample_study\"", js119, fixed = TRUE) && grepl("case 'sample_study': S.createNav = S._nav || 0; send('sample_create', {})", js119, fixed = TRUE) && grepl("S.sample = !!plan.sample", js119, fixed = TRUE) && grepl("sampleNote(STEPS[ai][1])", js119, fixed = TRUE) &&
    grepl("if (screen === 'results' && S.sample && S.study) send('sample_check', {})", js119, fixed = TRUE) && grepl("ev(\"library\", items = library_list(), templates = template_list(), catalogue = catalogue_all())   # the two sample datasets", app119, fixed = TRUE) &&
    grepl("case 'studies': onLists(m); onStudiesInfo(m.info); if (m.studies && S.newer) S.newer = undefined; if (m.info || S.screen === 'home' || S.screen === 'studies') render(); break;   //", js119, fixed = TRUE) &&
    all(file.exists(file.path(args_dir, "sample", SAMPLE_SETS, "standardised.parquet"))))
expect("Round 119 I-141 (watcher B): a sample dataset removed earlier (hidden, removal pending) is shown again and its pending removal cancelled; the check is 'changed', not 'differs', when the settings or variants differ, and matches pairs whose ids came back as lists",
  { rt <- tempfile(); dir.create(rt); h1 <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); on.exit(try(DBI::dbDisconnect(h1$con), silent = TRUE), add = TRUE)
    od <- file.path(rt, "Data library", "Other"); dir.create(od); file.copy(file.path(args_dir, "sample", "Sample insomnia", "recipe.json"), od); tok <- remove_start("library", c("Sample insomnia", "Other"), root = rt); h2 <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); on.exit(try(DBI::dbDisconnect(h2$con), silent = TRUE), add = TRUE)
    hid_ok <- !("Sample insomnia" %in% hidden_read("library", rt)) && identical(get(tok, envir = .RM_PENDING)$names, "Other"); rm(list = tok, envir = .RM_PENDING)
    pr <- pair_results; on.exit(assign("pair_results", pr, envir = globalenv()), add = TRUE)
    mk <- function(k) data.frame(Method = c("IVW (multiplicative random effects)", "MR-Egger", "Weighted median"), estimand = "causal_effect", estimate = c(0.973184, 1.301742, 0.904011), se = c(0.436494, 1.297, 0.64), n_ivs_used = k, stringsAsFactors = FALSE)
    assign("pair_results", function(dir, folder) mk(38L), envir = globalenv())
    ui_state_set(h2$con, "pairs", list(list(ex = list("lib:Sample insomnia"), out = list("lib:Sample Alzheimer disease"), rev = FALSE, folder = "P01_x", params = list(ci_level = 0.9, ivw_model = "mre_floor", min_f = 0)))); c1 <- sample_check(h2)
    ui_state_set(h2$con, "pairs", list(list(ex = list("lib:Sample insomnia"), out = list("lib:Sample Alzheimer disease"), rev = FALSE, folder = "P01_x", params = list(ci_level = 0.95, ivw_model = "mre_floor", min_f = 0)))); c2 <- sample_check(h2)
    assign("pair_results", function(dir, folder) mk(36L), envir = globalenv()); c3 <- sample_check(h2)
    hid_ok && identical(c1$state, "changed") && identical(c2$state, "passed") && identical(c3$state, "changed") &&
      grepl("The installation check could not be made: ", js119, fixed = TRUE) && grepl("c.state === 'changed'", js119, fixed = TRUE) })
expect("Round 119 I-141 (watcher B): the shipped panel frequency caches of the sample data still match the current LD panel and PLINK pins (their names are the keys of their own variant lists)",
  { fs <- list.files(file.path(args_dir, "sample"), "^EUR_[0-9a-f]{16}[.]csv$", recursive = TRUE, full.names = TRUE)
    k <- function(snp) substr(digest::digest(list(snp = sort(unique(snp[!is.na(snp) & grepl("^rs[0-9]+$", snp)])), pop = "EUR", panel = LD_PANEL$sha256, plink = PLINK_PIN$build)), 1, 16)
    length(fs) == 3L && all(vapply(fs, function(f) identical(gsub("^EUR_|[.]csv$", "", basename(f), perl = TRUE), k(utils::read.csv(f, stringsAsFactors = FALSE)$SNP)), TRUE)) })
# Round 119 (I-217): the Persian and Chinese interface (I-144) was removed on the user's order; English only
expect("Round 119 I-217: no Persian or Chinese files ship, there is no language switch or right-to-left code, and a settings file that saved Persian or Chinese still opens in English",
  { cd <- tempfile(); dir.create(cd); old <- Sys.getenv("MRGUI_CONFIG_DIR"); Sys.setenv(MRGUI_CONFIG_DIR = cd); on.exit(Sys.setenv(MRGUI_CONFIG_DIR = old), add = TRUE)
    writeLines("{\"lang\": \"fa\", \"theme\": \"ocean\"}", file.path(cd, "settings.json")); s1 <- settings_read()
    writeLines("{\"lang\": \"zh\"}", file.path(cd, "settings.json")); s2 <- settings_read(); e <- err_of(settings_set("lang", "fa"))
    settings_set("theme", "sage"); kept <- jsonlite::fromJSON(file.path(cd, "settings.json"))
    js217 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); css217 <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE), collapse = "\n")
    page <- as.character(mr_ui_for(args_dir)(list()))
    !dir.exists(file.path(args_dir, "ui", "i18n")) && !length(list.files(args_dir, "^(fa|zh)[.]json$", recursive = TRUE)) &&
      is.null(s1$lang) && identical(s1$theme, "ocean") && is.null(s2$lang) && grepl("Unknown setting", e, fixed = TRUE) && is.null(kept$lang) &&
      !grepl("MR_I18N", paste(js217, page), fixed = TRUE) && !grepl("data-a=\"lang\"", js217, fixed = TRUE) && !grepl("'rtl'", js217, fixed = TRUE) && !grepl("dir=rtl", css217, fixed = TRUE) &&
      !grepl("[\\x{0600}-\\x{06FF}\\x{4E00}-\\x{9FFF}]", js217, perl = TRUE) && grepl("<html lang=\"en\">", page, fixed = TRUE) && grepl("function undoLeft(s) { return 'Undo within ' + s + ' s'; }", js217, fixed = TRUE) })
# ---- Round 119 (I-145): lab server ----
local({
  if (!exists("gate_loaded_119")) { source(file.path(args_dir, "gate.R")); gate_loaded_119 <<- TRUE }
  sec <- strrep("a", 64); key <- strrep("b", 64)
  rq <- function(host, path = "/", q = "", cookie = NULL, origin = NULL) list(HTTP_HOST = host, PATH_INFO = path, QUERY_STRING = q, HTTP_COOKIE = cookie, HTTP_ORIGIN = origin)
  st <- function(r) if (is.null(r)) 0L else r$status
  d <- install_gate(sec, key, 5000L, install = FALSE)
  expect("Round 119 I-145: desktop gate unchanged: one host, single-use login, cookie mrgui_s",
    identical(d$hosts, "127.0.0.1:5000") && identical(d$cookie, "mrgui_s") &&
    st(d$http(rq("127.0.0.1:5000", "/auth", paste0("t=", key)))) == 302L && st(d$http(rq("127.0.0.1:5000", "/auth", paste0("t=", key)))) == 403L &&
    st(d$http(rq("labpc:5000", "/", cookie = paste0("mrgui_s=", sec)))) == 403L && st(d$http(rq("127.0.0.1:5000", "/", cookie = paste0("mrgui_s=", sec)))) == 0L &&
    st(d$http(rq("127.0.0.1:5000", "/lab/dl/x", cookie = paste0("mrgui_s=", sec)))) == 0L)
  g <- install_gate(sec, key, 8401L, lab = list(hosts = c("labpc:8401", "10.0.0.5:8401")), install = FALSE)
  ck <- paste0("mrgui_s_8401=", sec)
  a1 <- g$http(rq("labpc:8401", "/auth", paste0("t=", key))); a2 <- g$http(rq("10.0.0.5:8401", "/auth", paste0("t=", key)))
  expect("Round 119 I-145: lab gate: the key is reusable on each allowed host, the cookie is named per port, other hosts and the desktop cookie are refused",
    st(a1) == 302L && st(a2) == 302L && grepl("^mrgui_s_8401=", a1$headers$`Set-Cookie`) && !grepl("Secure", a1$headers$`Set-Cookie`) &&
    grepl("; Secure$", g$http(c(rq("labpc:8401", "/auth", paste0("t=", key)), list(HTTP_X_FORWARDED_PROTO = "https")))$headers$`Set-Cookie`) && identical(g$cookie, "mrgui_s_8401") &&
    st(g$http(rq("evil:8401", "/auth", paste0("t=", key)))) == 403L && st(g$http(rq("labpc:8401", "/", cookie = paste0("mrgui_s=", sec)))) == 403L &&
    st(g$http(rq("labpc:8401", "/", cookie = ck))) == 0L && st(g$http(rq("labpc:8401", "/"))) == 403L)
  old <- options(mrstudio.lab_route = NULL)
  r404 <- g$http(rq("labpc:8401", "/lab/guide/x.html", cookie = ck))
  options(mrstudio.lab_route = function(req) shiny::httpResponse(200L, "text/plain", "ok"))
  r200 <- g$http(rq("labpc:8401", "/lab/guide/x.html", cookie = ck)); rno <- g$http(rq("labpc:8401", "/lab/guide/x.html"))
  options(mrstudio.lab_route = function(req) stop("boom")); rerr <- g$http(rq("labpc:8401", "/lab/x", cookie = ck)); options(old)
  expect("Round 119 I-145: lab gate: /lab/ goes to the lab route only with the cookie; no route or an error gives 404",
    st(r404) == 404L && st(r200) == 200L && st(rno) == 403L && st(rerr) == 404L)
  closed <- 0L; ws <- function(host, origin, cookie) list(request = rq(host, "/", cookie = cookie, origin = origin), close = function() closed <<- closed + 1L)
  expect("Round 119 I-145: lab host names are compared without case (browsers send them in lower case)",
    st(g$http(rq("LABPC:8401", "/", cookie = ck))) == 0L && identical(install_gate(sec, key, 8403L, lab = list(hosts = "LabPC:8403"), install = FALSE)$hosts, "labpc:8403"))
  expect("Round 119 I-145: lab websocket: Host and Origin must be an allowed pair member and the cookie valid",
    is.null(g$ws(ws("labpc:8401", "http://10.0.0.5:8401", ck))) && is.null(g$ws(ws("labpc:8401", "https://labpc:8401", ck))) && isTRUE(d$ws(list(request = rq("127.0.0.1:5000", "/", cookie = paste0("mrgui_s=", sec), origin = "https://127.0.0.1:5000"), close = function() NULL))) && isTRUE(g$ws(ws("labpc:8401", "http://evil:8401", ck))) &&
    isTRUE(g$ws(ws("labpc:8401", NULL, ck))) && isTRUE(g$ws(ws("labpc:8401", "http://labpc:8401", paste0("mrgui_s=", sec)))) && closed == 3L)
  g2 <- install_gate(sec, key, 8402L, lab = list(hosts = "labpc:8402"), install = FALSE)
  s10 <- vapply(1:10, function(i) st(g2$http(rq("labpc:8402", "/auth", paste0("t=bad", i)))), 0L)
  expect("Round 119 I-145: lab gate: 10 failed sign-ins lock the sign-in (429, even with the right key); the window is 10 minutes",
    all(s10 == 403L) && st(g2$http(rq("labpc:8402", "/auth", paste0("t=", key)))) == 429L)
  lm <- .gate_limiter(3L, 60); for (k in 1:3) lm$fail(now = 100)
  expect("Round 119 I-145: the sign-in limiter forgets failures older than its window",
    lm$blocked(now = 120) && !lm$blocked(now = 161) && grepl("at least one host", err_of(install_gate(sec, key, 1L, lab = list(hosts = character()), install = FALSE))))
})
local({
  expect("Round 119 I-145: lab_random_hex gives fresh lowercase hex of the asked length from the system source",
    grepl("^[0-9a-f]{64}$", lab_random_hex(32L)) && grepl("^[0-9a-f]{16}$", lab_random_hex(8L)) && lab_random_hex(32L) != lab_random_hex(32L))
  rt <- tempfile("labroot"); dir.create(rt)
  ud <- lab_user_dirs(rt, "alice_1")
  expect("Round 119 I-145: lab user names are letters, digits, _ and - only, so a name never leaves the root",
    identical(basename(dirname(ud$studies)), "alice_1") && identical(basename(ud$config), "settings") &&
    all(vapply(c("../x", "a/b", "", "-x", ".x", strrep("a", 33), "a b"), function(u) grepl("A user name", err_of(lab_user_dirs(rt, u))), TRUE)))
  h <- lab_hosts(8401L, c("labpc", "192.168.1.20"))
  expect("Round 119 I-145: lab_hosts uses the given names (lower case) with the port, else the computer name, its .local name and localhost",
    identical(h, c("labpc:8401", "192.168.1.20:8401")) && identical(lab_hosts(8401L, "LabPC"), "labpc:8401") &&
    all(c(paste0(tolower(Sys.info()[["nodename"]]), ":8401"), "localhost:8401", "127.0.0.1:8401") %in% lab_hosts(8401L)))
  expect("Round 119 I-145: lab_local_ipv4 reads ipconfig, ifconfig and ip addr output and leaves out loopback",
    identical(lab_local_ipv4(c("   IPv4 Address. . . . . . . . . . . : 192.168.1.20", "   Subnet Mask . . . . . . . . . . . : 255.255.255.0", "   IPv4 Address. . . : 10.0.0.7")), c("192.168.1.20", "10.0.0.7")) &&
    identical(lab_local_ipv4(c("inet 127.0.0.1 netmask 0xff000000", "inet 192.168.0.5 netmask 0xffffff00 broadcast 192.168.0.255", "2: eth0    inet 10.1.2.3/24 brd")), c("192.168.0.5", "10.1.2.3")) &&
    identical(lab_local_ipv4(character()), character()))
  ec <- lab_engine_cmd("/x/engine", r_home = "/r")
  expect("Round 119 I-145: lab engines start like the desktop shell: the R program itself, --vanilla, one thread per task, R_HOME set",
    identical(ec$bin, if (.Platform$OS.type == "windows") file.path("/r", "bin", "x64", "Rterm.exe") else file.path("/r", "bin", "exec", "R")) &&
    identical(ec$args, c("--no-echo", "--no-restore", "--vanilla", "--file=/x/engine/main.R")) && identical(unname(ec$env[c("R_HOME", "OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS")]), c("/r", "1", "1", "1")))
  sr <- file.path(rt, "S"); dir.create(file.path(sr, "st1", "03_pairs"), recursive = TRUE); writeLines("x", file.path(sr, "st1", "03_pairs", "a.csv"))
  out <- file.path(rt, "outside.txt"); writeLines("secret", out)
  u1 <- lab_offer(file.path(sr, "st1"), roots = sr); u2 <- lab_offer(file.path(sr, "st1", "03_pairs", "a.csv"), roots = sr)
  tk <- sub("^/lab/dl/([0-9a-f]{16})/.*$", "\\1", u1); x1 <- get(tk, envir = .LAB_DL)
  lst <- utils::untar(x1$file, list = TRUE)
  expect("Round 119 I-145: lab_offer packs a folder as .tar.gz with the folder name at the top, offers a file as itself, and refuses paths outside the user's folders",
    grepl("^/lab/dl/[0-9a-f]{16}/st1\\.tar\\.gz$", u1) && grepl("^/lab/dl/[0-9a-f]{16}/a\\.csv$", u2) && "st1/03_pairs/a.csv" %in% lst && isTRUE(x1$tmp) &&
    grepl("Only files in your own", err_of(lab_offer(out, roots = sr))) && grepl("Only files in your own", err_of(lab_offer(file.path(sr, "..", "outside.txt"), roots = sr))))
  rq <- function(p) list(PATH_INFO = p)
  r1 <- lab_route(rq(u2)); r2 <- lab_route(rq("/lab/dl/0123456789abcdef/a.csv")); r3 <- lab_route(rq("/lab/guide/..%2Fx")); r4 <- lab_route(rq("/lab/other"))
  expect("Round 119 I-145: lab_route serves an offered file as an attachment with nosniff; unknown tokens, odd guide names and other paths give 404",
    r1$status == 200L && identical(readLines(r1$content$file), "x") && isFALSE(r1$content$owned) && grepl("attachment; filename=\"a.csv\"", r1$headers$`Content-Disposition`, fixed = TRUE) &&
    identical(r1$headers$`X-Content-Type-Options`, "nosniff") && r2$status == 404L && r3$status == 404L && r4$status == 404L)
  for (k in ls(.LAB_DL)) { y <- get(k, envir = .LAB_DL); if (isTRUE(y$tmp)) unlink(y$file); rm(list = k, envir = .LAB_DL) }
  unlink(rt, recursive = TRUE)
})
local({
  old <- options(mrstudio.lab = list(user = "alice"))
  k <- ogw_keychain_kind(); rs <- ogw_token_restore(); lm <- lab_mode(); lu <- lab_user(); options(old)
  expect("Round 119 I-145: on a lab server the keychain is never used (all lab engines share one system account) and lab_mode is on",
    identical(k, "") && isFALSE(rs) && lm && identical(lu, "alice") && !lab_mode())
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145: app.R: every server-side open is replaced in lab mode (downloads, guide address, no notify, no server paths, no shared panel removal)",
    !any(vapply(c("= open_in_file_manager(", "; open_in_file_manager(", ") open_in_file_manager("), function(z) grepl(z, ap, fixed = TRUE), TRUE)) && lengths(regmatches(ap, gregexpr("show_path(", ap, fixed = TRUE))) == 6L &&
    grepl("if (lab_mode()) lab_dl(verify_script_path(rv$h$dir, a$folder)$script) else", ap, fixed = TRUE) && grepl("if (lab_mode()) lab_dl(sp) else open_in_text_editor(sp)", ap, fixed = TRUE) &&
    grepl("ev(\"guide_url\", url = url)", ap, fixed = TRUE) && grepl("if (!lab_mode() && isTRUE(settings_read()$notify)) notify_done(", ap, fixed = TRUE) &&
    grepl("if (!lab_mode() && isTRUE(settings_read()$notify)) { d <-", ap, fixed = TRUE) && lengths(regmatches(ap, gregexpr("if (lab_mode()) stop(", ap, fixed = TRUE))) >= 4L &&
    grepl("items = if (lab_mode()) list() else ld_archive_find()", ap, fixed = TRUE) && grepl("items = if (lab_mode()) list() else ld_unpacked_find()", ap, fixed = TRUE) &&
    grepl("lab_mode() && a$key %in% c(\"studies_root\", \"notify\")", ap, fixed = TRUE) && grepl("observeEvent(input$verifyfile", ap, fixed = TRUE) &&
    grepl("lab = if (lab_mode()) list(user = lab_user()) else NULL", ap, fixed = TRUE) &&
    grepl("verify_run = if (lab_mode() && !(file.exists(", ap, fixed = TRUE) && grepl("ev(\"verify_done\", ok = FALSE, msg = \"On the lab server only packages", ap, fixed = TRUE))
  mn <- paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = "\n")
  ls <- paste(readLines(file.path(args_dir, "lab_server.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145: main.R binds 127.0.0.1 unless started by the lab launcher; the launcher passes keys through a pipe and never writes them",
    grepl("port <- httpuv::randomPort(host = \"127.0.0.1\"); bind <- \"127.0.0.1\"", mn, fixed = TRUE) && grepl("shiny::runApp(app, host = bind, port = port", mn, fixed = TRUE) &&
    grepl("options(mrstudio.shell_notify = is.null(lab))", mn, fixed = TRUE) && grepl("if (lab_mode()) options(mrstudio.lab_route = lab_route)", mn, fixed = TRUE) &&
    !grepl("writeLines\\([^)]*key[^)]*file", ls) && !grepl("saveRDS|write.csv|cat\\([^)]*file =", ls))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145: the UI in lab mode: downloads, capsule upload, no server-disk LD options, no notify toggle, no folder change",
    grepl("S.lab = m.lab || null;", js, fixed = TRUE) && grepl("case 'lab_download':", js, fixed = TRUE) && grepl("case 'guide_url':", js, fixed = TRUE) &&
    grepl("case 'verify_upload':", js, fixed = TRUE) && grepl("function ldOwnFile() {\n  if (S.lab) return '';", js, fixed = TRUE) && grepl("function ldUnpacked() {\n  if (S.lab) return '';", js, fixed = TRUE) &&
    grepl(".filter((g) => !(S.lab && g[0] === 'notify'))", js, fixed = TRUE) && grepl("(S.lab ? '' : '<button type=\"button\" data-a=\"folder_edit\"", js, fixed = TRUE) &&
    grepl("if (w) w.opener = null; else {", js, fixed = TRUE) && grepl("(S.lab ? '' : sw('Notify me when finished', 'notify'))", js, fixed = TRUE) &&
    grepl("(busy || S.lab ? '' : '<button type=\"button\" data-a=\"ld_remove\"", js, fixed = TRUE) && grepl("if (m.ok && m.path) { S.ver.path = m.path; S.ver.res = null; }", js, fixed = TRUE))
})
local({
  ls <- paste(readLines(file.path(args_dir, "lab_server.R"), warn = FALSE), collapse = "\n")
  mn <- paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = "\n")
  lc <- paste(readLines(file.path(args_dir, "lab_core.R"), warn = FALSE), collapse = "\n")
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-145 (watcher B): the launcher probes the bound address, refuses names that differ only by case; Windows start and launcher check are robust",
    grepl("ph <- if (o$bind %in% c(\"0.0.0.0\", \"::\")) \"127.0.0.1\" else o$bind", ls, fixed = TRUE) && lengths(regmatches(ls, gregexpr("lab_port_open(u$port, ph)", ls, fixed = TRUE))) == 2L &&
    grepl("if (lab_port_open(port, ph))", ls, fixed = TRUE) && grepl("duplicated(tolower(out$users))", ls, fixed = TRUE) &&
    grepl("\"/FO\", \"CSV\", \"/NH\"", mn, fixed = TRUE) && grepl("any(f == as.character(as.integer(pid)))", mn, fixed = TRUE) &&
    grepl("cmd.exe /S /C", lc, fixed = TRUE) && grepl("COPYFILE_DISABLE=1", lc, fixed = TRUE) &&
    grepl("!(file.exists(as.character(a$path %||% \"\")[1]) && .lab_inside(normalizePath(as.character(a$path)[1], winslash = \"/\", mustWork = TRUE)", ap, fixed = TRUE) && grepl("\"--\", shQuote(name))", lc, fixed = TRUE))
  rt <- tempfile("labdl"); dir.create(file.path(rt, "S", "st x", "y"), recursive = TRUE); writeLines("a", file.path(rt, "S", "st x", "y", "f.csv"))
  u <- lab_offer(file.path(rt, "S", "st x"), roots = file.path(rt, "S")); r <- lab_route(list(PATH_INFO = u)); l <- utils::untar(r$content$file, list = TRUE)
  expect("Round 119 I-145 (watcher B): folder downloads hold only the folder (no ._ files) and carry an ASCII name plus the UTF-8 name",
    setequal(sub("/$", "", l), c("st x", "st x/y", "st x/y/f.csv")) &&
    identical(r$headers$`Content-Disposition`, "attachment; filename=\"st x.tar.gz\"; filename*=UTF-8''st%20x.tar.gz"))
  for (k in ls(.LAB_DL)) { y <- get(k, envir = .LAB_DL); if (isTRUE(y$tmp)) unlink(y$file); rm(list = k, envir = .LAB_DL) }
  unlink(rt, recursive = TRUE)
})
local({
  # Round 119 (I-311): the claim is checked directly (no checked package is loaded by the fast check), and its time is the CPU time of
  # this process: wall-clock time also counted the other build steps running on the same machine (build-83, arm64 CI). A failure says why.
  pk311 <- c("GenomicSEM", "MRlap", "MRAPSS", "mvtnorm", "cause", "lhcMR", "TwoSampleMR"); ns0 <- loadedNamespaces()
  tm <- system.time(a <- run_diagnostics(fast = TRUE)); t1 <- tm[["user.self"]] + tm[["sys.self"]]; ns1 <- loadedNamespaces(); b <- run_diagnostics()
  newns <- intersect(setdiff(ns1, ns0), pk311)
  strip <- function(x) lapply(x, function(z) if (z$name == "Studies folder is writable") z["name"] else z)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  same <- identical(strip(a), strip(b)); if (!same || t1 >= 1 || length(newns)) message(sprintf("I-311 detail: same result %s; CPU time %.2f s (elapsed %.2f s); loaded by the fast check: %s",
    same, t1, tm[["elapsed"]], if (length(newns)) paste(newns, collapse = ", ") else "none"))
  # Build 84 (arm64 CI): same result FALSE with nothing loaded and 0.01 s, not reproducible on a Mac; name each item that differs
  if (!same) { sa <- strip(a); sb <- strip(b); one <- function(z) paste(vapply(names(z), function(k) paste0(k, "=", paste(format(z[[k]]), collapse = " ")), ""), collapse = "; ")
    if (length(sa) != length(sb)) message("I-311 detail: ", length(sa), " items in the fast check, ", length(sb), " in the full check: ",
      paste(vapply(sa, `[[`, "", "name"), collapse = " | "), " / ", paste(vapply(sb, `[[`, "", "name"), collapse = " | "))
    for (i in seq_len(min(length(sa), length(sb)))) if (!identical(sa[[i]], sb[[i]])) message("I-311 detail: item ", i, " differs. Fast: ", one(sa[[i]]), ". Full: ", one(sb[[i]])) }
  expect("Round 119 speed: start-up diagnostics read package versions without loading the packages (none of them is loaded by it); same result as the full check, under 1 s of CPU time, used only at start",
    same && t1 < 1 && !length(newns) && grepl("diag = run_diagnostics(root, fast = TRUE), ld =", ap, fixed = TRUE) &&
    grepl("diagnostics = ev(\"diagnostics\", items = run_diagnostics(net = !isTRUE(settings_read()$offline), deep = TRUE)),", ap, fixed = TRUE))
})
local({
  old <- settings_read()$offline
  rh <- function(u) { r <- htmltools::renderTags(u); paste(as.character(r$head), as.character(r$html)) }
  settings_set("offline", TRUE); h1 <- rh(mr_ui_for(args_dir)(list()))
  settings_set("offline", FALSE); h2 <- rh(mr_ui_for(args_dir)(list())); settings_set("offline", isTRUE(old))
  fd <- file.path(args_dir, "ui", "fonts"); fc <- paste(readLines(file.path(fd, "fonts.css"), warn = FALSE), collapse = "\n")
  used <- unique(regmatches(fc, gregexpr("(?<=url\\(mrs-fonts/)[^)]+", fc, perl = TRUE))[[1]])
  rows <- grep("^[|] [a-z-]+[.]woff2 [|]", readLines(file.path(fd, "SOURCES.md"), warn = FALSE), value = TRUE); sp <- strsplit(rows, " [|] ?")
  sums <- stats::setNames(trimws(gsub("[|]", "", vapply(sp, function(z) z[length(z)], ""))), sub("^[|] ", "", vapply(sp, `[`, "", 1)))
  ok_sum <- length(used) == 13L && setequal(used, names(sums)) && all(vapply(used, function(f) identical(digest::digest(file = file.path(fd, f), algo = "sha256"), unname(sums[f])), logical(1)))
  ui_src <- c(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE), fc, deparse(mr_ui_for))
  expect("Round 119 I-165: the fonts ship with the app (no Google Fonts address in the page, online or offline, nor in the interface code); every file of fonts.css exists and matches its recorded SHA256; served from the engine, never blocking the first screen",
    !grepl("googleapis|gstatic", h1) && !grepl("googleapis|gstatic", h2) && grepl("url(mrs-fonts/inter-latin.woff2)", h2, fixed = TRUE) && grepl("font-display: swap", h2, fixed = TRUE) &&
    !any(grepl("googleapis|gstatic", ui_src)) && identical(getOption("mrstudio.fonts_dir"), normalizePath(fd, winslash = "/")) && ok_sum && all(file.exists(file.path(fd, c("Inter-OFL.txt", "JetBrainsMono-OFL.txt")))))
})
local({
  f <- ogw_cache_file(); had <- file.exists(f); if (had) { bk <- tempfile(); file.copy(f, bk) }
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  mk <- function(tr) data.frame(id = c("ieu-a-1", "ieu-a-2"), trait = tr, stringsAsFactors = FALSE)
  saveRDS(list(fetched = "x", data = mk(c("Body mass index", "Height"))), f)
  r1 <- ogw_catalogue_read()
  .OGW_CAT$d <- "sentinel"; r2 <- ogw_catalogue_read()
  Sys.sleep(1.1); saveRDS(list(fetched = "y", data = mk(c("Body mass index", "Weight"))), f)
  r3 <- ogw_catalogue_read()
  expect("Round 119 speed: the catalogue is read from disk once and kept while its file is unchanged; a rewritten file is read again",
    identical(r1$trait, c("Body mass index", "Height")) && identical(r2, "sentinel") && identical(r3$trait, c("Body mass index", "Weight")))
  unlink(f); if (had) file.copy(bk, f, overwrite = TRUE); rm(list = ls(.OGW_CAT), envir = .OGW_CAT)
})
local({
  set.seed(3); n <- 40L
  dd <- data.frame(id = sample(c("ukb-b-1", "eqtl-a-E1", "prot-a-2", "met-a-3", NA), n, TRUE), trait = sample(c("Body mass index", "Sleep duration", "Trait 7"), n, TRUE), rsid = sample(c("rs1", "rs2", NA), n, TRUE),
    ea = "A", nea = "G", beta = c(NA, rnorm(n - 1L)), se = runif(n), p = c("1e-9", rep("5e-8", n - 1L)), stringsAsFactors = FALSE)
  old_rec <- function(dd, x) lapply(seq_len(nrow(dd)), function(i) list(query_snp = if (grepl("^rs", x)) x else as.character(dd$rsid[i]), trait = as.character(dd$trait[i]), efo = NA_character_, efo_id = NA_character_, study = as.character(dd$id[i]), pmid = NA_character_, author = NA_character_,
    ea = as.character(dd$ea[i] %||% NA), oa = as.character(dd$nea[i] %||% NA), beta = .num1_ol(dd$beta[i]), se = .num1_ol(dd$se[i]), p = .num1_ol(dd$p[i]), n = .num1_ol(dd$n[i] %||% NA), dataset_id = as.character(dd$id[i]), gene = NA_character_, catalogue = screen_catalogue_of(as.character(dd$id[i])), source = "OpenGWAS PheWAS"))
  H <- c(.screen_ogw_assoc(dd, "rs1"), .screen_ogw_assoc(dd, "1:1-500"), list(list(query_snp = "rs9", trait = "Coronary artery disease", efo = "cad", efo_id = "EFO_1;EFO_2", study = "GCST1", pmid = 123, author = "A", ea = "A", beta = "0.1234567890123456789", se = NA, p = 1e-10, dataset_id = "GCST1", gene = "G", catalogue = "GWAS", source = "GWAS Catalog")))
  old_df <- do.call(rbind, lapply(H, function(h) { g <- function(k) { v <- h[[k]]; if (is.null(v) || !length(v)) NA else v[[1]] }
    data.frame(found_snp = g("query_snp"), trait = g("trait"), efo = g("efo"), efo_id = g("efo_id"), study = g("study"), pmid = as.character(g("pmid")), author = g("author"), ea = g("ea"), oa = g("oa"), beta = as.numeric(g("beta")), se = as.numeric(g("se")), p = as.numeric(g("p")),
               n = as.numeric(g("n")), dataset_id = g("dataset_id"), gene = g("gene"), catalogue = g("catalogue"), source = g("source"), stringsAsFactors = FALSE) }))
  nd <- .screen_hits_df(H); f <- function(i) paste(nd$trait[i], nd$efo[i], i %% 1L)
  ref_by <- vapply(seq_len(nrow(nd)), f, ""); new_by <- .screen_by_key(list(nd$trait, nd$efo), f, "")
  expect("Round 119 speed: screen association records, hit table and per-trait grouping are the same as the row-by-row code (NA, regions, mixed types)",
    identical(.screen_ogw_assoc(dd, "rs1"), old_rec(dd, "rs1")) && identical(.screen_ogw_assoc(dd[, setdiff(names(dd), c("ea", "beta"))], "1:1-500"), old_rec(dd[, setdiff(names(dd), c("ea", "beta"))], "1:1-500")) &&
    identical(.screen_ogw_assoc(dd[0, ], "rs1"), old_rec(dd[0, ], "rs1")) && identical(nd, old_df) && identical(new_by, ref_by) && identical(.screen_by_key(list(character()), f, ""), character()))
  m <- list(source = "s", items = list(a = list(assoc = H, accessed = "d", version = "v"), b = list(assoc = list(), accessed = "d", version = "v"), c = list(found = FALSE, accessed = "d", version = "v"),
    d = list(proxies = list(list(proxy = "rs7", r2 = 0.9, alleles = "A=C,G=T"), list(proxy = "rs8", r2 = 1L, alleles = "A=C")), accessed = "d", version = "v"), e = list(labels = list("x", "y"), accessed = "d", version = "v"),
    f = list(assoc = old_rec(dd, "rs2"), accessed = "d", version = "v")))
  js <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA))
  expect("Round 119 speed: lookup caches are written byte for byte as before (uniform records as a table, anything else as it is)",
    identical(js(.lookup_json_ready(m)), js(m)) && is.data.frame(.lookup_json_ready(m)$items$f$assoc) && !is.data.frame(.lookup_json_ready(m)$items$a$assoc) && !is.data.frame(.lookup_json_ready(m)$items$d$proxies))
})
local({
  set.seed(21); vv <- sprintf("rs%d", 100 + 1:30); nh <- 400L
  be <- list(phewas = function(v, p, jwt) data.frame(id = sample(c("ieu-a-2", "ukb-b-7", "eqtl-a-E1", "met-a-3"), nh, TRUE), trait = sample(c("Body mass index", "Sleep duration", "Trait 7", "Trait 8"), nh, TRUE), rsid = sample(c(v, "rs999"), nh, TRUE), ea = "A", nea = "G",
      beta = rnorm(nh, 0, .05), se = runif(nh, .005, .02), p = 10^-runif(nh, 5, 12), n = 3e5, chr = "1", position = 100, stringsAsFactors = FALSE),
    gc_assoc = function(rs) if (rs == "rs107") list(list(query_snp = rs, trait = "Coronary artery disease", efo = "cad", efo_id = "EFO_0001645", study = "GCST1", pmid = "1", author = "A", ea = "A", beta = 0.1, se = NA, p = 1e-10, dataset_id = "GCST1", gene = "G", catalogue = "GWAS", source = "GWAS Catalog")) else list(),
    ldproxy = function(rs, pop, r2, tok, build) if (rs == "rs105") list(list(proxy = "rs999", r2 = 0.9, alleles = "A=C,G=T")) else list(), ols_anc = function(e) c("cardiovascular disease", "disease"),
    ens_var = function(ids, build) stats::setNames(lapply(ids, function(i) list(chr = "1", pos = 100, alleles = "A/G", consequence = "intron_variant", maf = .2, minor = "G", AFR = "A=0.5", AMR = NA, EAS = NA, EUR = "A=0.8", SAS = NA)), ids))
  gb <- list(annot = function(ids, build) data.frame(rsid = ids, chr = "1", pos = 100, gene = "G1", distance_kb = 0, biotype = "protein_coding", consequence = "intron_variant", protein_change = NA_character_, stringsAsFactors = FALSE))
  chs <- list(list(name = "a", categories = list("Other"), traits = list(), proxies = TRUE), list(name = "b", categories = list(), traits = list("Trait 7", "Coronary artery disease"), proxies = FALSE), list(name = "c", categories = list("Other"), traits = list(), catalogues = list("eQTL"), p = "1e-8"))
  pv <- lapply(vv, function(v) list(id = v, keep = TRUE, bx = .05, sx = .01, eafx = .3, nx = 3e5))
  one <- function(prox, old_store) { h <- studio_new(paste0("S119scr", prox, old_store)); fd <- "P01_x"; dir.create(file.path(h$dir, "03_pairs", fd), recursive = TRUE); ldlink_token_set("tok")
    r <- screen_run(h$dir, list(catalogues = list("GWAS", "eQTL", "mQTL"), p_mode = "bonferroni", proxies = list(on = prox, pop = "EUR", r2 = 0.8), sources = list("opengwas", "gwascatalog")), vv, jwt = "tok", backend = be, gene_backend = gb, own = "ieu-a-2", qtraits = "Body mass index"); ldlink_token_set(NULL)
    st <- list(); st[[fd]] <- list(res = r, choices = list(), folder = fd)
    if (old_store) DBI::dbExecute(h$con, "INSERT OR REPLACE INTO ui_state(key, value_json, updated_at) VALUES ('screen', ?, 'x')", params = list(as.character(jsonlite::toJSON(st, auto_unbox = TRUE, null = "null", digits = NA)))) else ui_state_set(h$con, "screen", st)
    screen_write(h$dir, fd, r, list())
    full <- screen_state_df(ui_state_get(h$con, "screen")[[fd]]); lt <- screen_state_light(h$con, fd)
    dr_full <- lapply(chs, function(z) screen_choice_drop(full$res, z)); dr_lt <- lapply(chs, function(z) screen_choice_drop(lt$res, z)); dr_mem <- lapply(chs, function(z) screen_choice_drop(r, z))
    f_full <- phewas_filters(pv, full$res$hits); f_lt <- phewas_filters(pv, lt$res$hits); f_mem <- phewas_filters(pv, r$hits)
    cc <- lapply(chs, function(z) { z$drop <- as.list(screen_choice_drop(lt$res, z)$ids); z }); res_before <- ui_state_get(h$con, "screen")[[fd]]$res
    screen_state_patch(h$con, fd, list(choices = cc)); after <- ui_state_get(h$con, "screen")[[fd]]
    d <- file.path(h$dir, "03_pairs", fd, "09_instrument_screen"); hits_csv <- readLines(file.path(d, "screen_hits.csv"))
    screen_write_choices(h$dir, fd, lt$res, cc); a1 <- readLines(file.path(d, "screen_settings.json")); a2 <- readLines(file.path(d, "screen_decisions.csv")); a3 <- readLines(file.path(d, "screen_hits.csv"))
    screen_write(h$dir, fd, full$res, cc); b1 <- readLines(file.path(d, "screen_settings.json")); b2 <- readLines(file.path(d, "screen_decisions.csv")); b3 <- readLines(file.path(d, "screen_hits.csv"))
    DBI::dbDisconnect(h$con)
    list(drops = identical(dr_full, dr_lt) && identical(dr_lt, dr_mem) && any(lengths(lapply(dr_lt, `[[`, "ids")) > 0), filt = identical(f_full, f_lt) && identical(f_lt, f_mem) && f_lt$n_traits > 0,
         state = identical(after$res, res_before) && identical(length(after$choices), 3L) && identical(unlist(after$choices[[1]]$drop), dr_lt[[1]]$ids), files = identical(a1, b1) && identical(a2, b2) && identical(hits_csv, a3) && length(b3) == length(a3),
         cols = identical(names(full$res$hits), names(r$hits)) && identical(names(full$res$annot), names(r$annot))) }
  res <- list(one(FALSE, TRUE), one(FALSE, FALSE), one(TRUE, TRUE), one(TRUE, FALSE)); ok <- vapply(res, function(z) all(unlist(z)), TRUE); if (!all(ok)) print(res)
  expect("Round 119 bug fix: a screen read back keeps its empty columns (proxy_snp without proxies), so saved choices drop variants and the PheWAS filters find traits; old saved screens are repaired on reading",
    all(vapply(res, function(z) z$drops && z$filt && z$cols, TRUE)))
  expect("Round 119 speed: a choice or the filters read only the columns they need and write only their parts; drops, filters, saved state, settings and decisions files are the same as the full path, and the screen's own hits file is left as the screen wrote it (full precision)",
    all(vapply(res, function(z) z$state && z$files, TRUE)))
})
local({
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); called <- 0L
  boom <- function(...) { called <<- called + 1L; stop("network") }
  bb <- list(phewas = boom, gc_assoc = boom, gc_region = boom, ens_rsid = boom, ens_gene = boom, ens_var = boom, ldproxy = boom, ols_anc = boom); gbb <- list(annot = boom)
  sd <- file.path(tempdir(), "off119"); unlink(sd, recursive = TRUE); dir.create(sd)
  r <- screen_run(sd, list(catalogues = list("GWAS", "eQTL"), p_mode = "1e-5", proxies = list(on = FALSE), sources = list("opengwas", "gwascatalog")), c("rs1", "rs2"), jwt = "tok", backend = bb, gene_backend = gbb, offline = TRUE)
  g <- genes_lookup(sd, c("rs1", "rs2"), "GRCh37", backend = gbb, offline = TRUE)
  expect("Round 119 bug fix: offline mode reaches the instrument screen, the gene lookup and the closest population (nothing is sent; answers saved in the study are used)",
    called == 0L && is.data.frame(r$annot) && grepl("Offline", g$error %||% "") &&
    grepl("genes_lookup(h$dir, by[[b]], b, offline = isTRUE(settings_read()$offline))", ap, fixed = TRUE) && grepl("pop_closest(h$dir, k, offline = isTRUE(settings_read()$offline))", ap, fixed = TRUE) &&
    grepl("say = say, offline = isTRUE(settings_read()$offline)), error = function(e) e)", ap, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js")
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "eval(grab('colsToRows') + grab('scrNorm'));",
    "const a = colsToRows({ q: ['rs1', 'rs2'], p: [0.1, null] }), b = colsToRows({ q: 'rs1', p: 0.5 }), c = colsToRows([]), d = colsToRows([{ q: 'rs9' }]), e = colsToRows({});",
    "const X = scrNorm({ res: { hits: { q: ['rs1'], related: [false] }, annot: { variant: 'rs1' }, proxies: [] }, filters: { table: { variant: ['rs1', 'rs2'] } }, choices: [] }), Y = scrNorm({ res: { hits_n: 0 } }), Z = scrNorm({ res: { hits_n: 5 } });",
    "console.log(JSON.stringify([a, b, c, d, e, X.res.hits, X.res.annot, X.filters.table.length, Y.res.hits, Z.res.hits === undefined]));"), f)
  out <- system2("node", f, stdout = TRUE, stderr = TRUE)
  expect("Round 119 bug fix: the screen card reads its tables as rows whether they arrive as rows (saved) or as columns (an event), one-row tables included; a lazy screen keeps its count",
    identical(out, '[[{"q":"rs1","p":0.1},{"q":"rs2","p":null}],[{"q":"rs1","p":0.5}],[],[{"q":"rs9"}],[],[{"q":"rs1","related":false}],[{"variant":"rs1"}],2,[],true]'))
})
local({
  h <- studio_new("S119lazy"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  e0 <- as.character(ui_state_screen_light(h$con))
  hits <- data.frame(query_snp = c("rs1", "rs2"), trait = c("A", NA), p = c(1.234567890123e-9, 0.5), related = c(FALSE, TRUE), stringsAsFactors = FALSE)
  st <- list(P01_a = list(res = list(settings = list(query = "instruments"), p_used = 1e-5, variants = list("rs1", "rs2"), hits = hits, annot = data.frame(variant = "rs1")), choices = list(), folder = "P01_a"),
             `check:x|y` = list(res = list(settings = list(), p_used = 0.05, variants = list(), hits = list(), annot = list()), choices = list(), folder = NULL))
  ui_state_set(h$con, "screen", st); full <- ui_state_get(h$con, "screen")
  lt <- jsonlite::fromJSON(as.character(ui_state_screen_light(h$con)), simplifyVector = FALSE); one <- jsonlite::fromJSON(as.character(ui_state_screen_one(h$con, "P01_a")), simplifyVector = FALSE)
  strip <- function(x) { x$res$hits <- NULL; x }
  ok_light <- identical(names(lt), names(full)) && identical(lt$P01_a$res$hits_n, 2L) && identical(lt$`check:x|y`$res$hits_n, 0L) && is.null(lt$P01_a$res[["hits"]]) &&
    identical(within(lt$P01_a, res$hits_n <- NULL), strip(full$P01_a)) && identical(one, full$P01_a) && identical(e0, "[]")
  DBI::dbDisconnect(h$con)
  expect("Round 119 speed: a study opens with its screens without their hits (count only); the screen card loads one screen's hits when shown, exactly as saved",
    ok_light && grepl("screen = tryCatch(ui_state_screen_light(h$con)", ap, fixed = TRUE) && grepl("screen_get = { req(rv$h); ev(\"screen_full\"", ap, fixed = TRUE) && grepl("case 'screen_full':", js, fixed = TRUE) && grepl("send('screen_get', { key: k })", js, fixed = TRUE))
  expect("Round 119 bug fix: the saved screens have their own key in the window (they shared S.screen, the name of the screen shown, so they were lost on every move and a finished screen broke the view)",
    !grepl("(S.screen || {})", js, fixed = TRUE) && !grepl("S.screen = m.screen", js, fixed = TRUE) && grepl("S.scrRes = {}; Object.keys(m.screen || {})", js, fixed = TRUE) && grepl("'scrRes', 'genes', 'popClose', '_deferred'", js, fixed = TRUE))
})
local({
  h4 <- studio_new("S119strobe"); di <- demo_input("expA", "outA"); studio_run(h4, di$exposure_label, di$outcome_label, di$input, idx = 1L)
  c39 <- lapply(ui_state_get(h4$con, "pairs"), function(p) pair_context(h4, p)); t39 <- report_text(c39, "Strobe test"); DBI::dbDisconnect(h4$con)
  t4 <- t39; t4$methods <- c(unlist(t39$methods), "The exposures included 3 of the 150 datasets of MR Studio's ready list \"X\" (version 1).")
  a <- strobe_rows(c39, t4, list(aim = "x", prereg = FALSE), c("report", "strobe")); b <- strobe_rows(c39, t39, list(aim = "x", prereg = FALSE), c("report", "strobe"))
  w <- character(); withCallingHandlers(strobe_rows(c39, t4, list(aim = "x", prereg = FALSE), c("report", "strobe")), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
  x <- a$provides[a$item == "4a"]; y <- b$provides[b$item == "4a"]
  expect("Round 119 bug fix (full speed check): STROBE-MR 4a cites the ready list (its sentence was lost to a missing place in the text), without a warning, and is unchanged without a list",
    grepl("ready list \"X\" (version 1). Add the setting", x, fixed = TRUE) && !grepl("ready list", y, fixed = TRUE) && grepl("Add the setting and dates of the source studies.", y, fixed = TRUE) && !length(w))
})
local({
  ol <- list(scenarios = list(list(set = names(OUTLIER_DETECTORS)[1], ids = list("rs1", "rs2")))); called <- 0L; boom <- function(...) { called <<- called + 1L; stop("network") }
  e <- tryCatch(outlier_lookup(ol, "tok", backend = list(genes = boom, phewas = boom), offline = TRUE), error = function(e) conditionMessage(e))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 watcher fix: offline mode also stops the flagged-variant lookup (genes and other traits) before anything is sent, keeping an earlier lookup",
    called == 0L && grepl("Offline mode is on", e, fixed = TRUE) && grepl("exclude = own, offline = isTRUE(settings_read()$offline))", ap, fixed = TRUE))
})
local({
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:"); DBI::dbExecute(con, "CREATE TABLE ui_state(key TEXT PRIMARY KEY, value_json TEXT, updated_at TEXT)")
  DBI::dbExecute(con, "INSERT INTO ui_state VALUES ('screen', '{\"a.b\":\"x\"}', 'x')"); r <- screen_state_light(con, "a.b"); DBI::dbDisconnect(con)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 watcher fixes: screen events of another study are ignored, a choice saved before its screen was loaded is not stored without it, an unreadable saved screen says so instead of loading for ever, and an unreadable state reads as no screen",
    is.null(r) && grepl("case 'screen_full': { if (!S.study || (m.dir && S.study.dir !== m.dir)) break;", js, fixed = TRUE) && grepl("The saved associations of this screen could not be read. Run the screen again.", js, fixed = TRUE) &&
    grepl("if (m.dir && (!S.study || S.study.dir !== m.dir)) break; if (m.ok && m.data && !(m.res_kept && !((S.scrRes || {})[m.folder] || {}).res))", js, fixed = TRUE) &&
    lengths(regmatches(ap, gregexpr("folder = k, dir = rv$h$dir, data = x[setdiff(names(x), \"res\")], res_kept = TRUE", ap, fixed = TRUE))) == 2L && grepl("ev(\"screen\", ok = TRUE, folder = key, dir = h$dir, data = sc[[key]]", ap, fixed = TRUE) && grepl("ev(\"screen\", ok = FALSE, folder = key, dir = h$dir,", ap, fixed = TRUE) && grepl("ev(\"screen_full\", folder = a$key, dir = rv$h$dir,", ap, fixed = TRUE))
})
local({
  old <- Sys.getlocale("LC_COLLATE"); a <- r_package_list(list()); invisible(Sys.setlocale("LC_COLLATE", "C")); b <- r_package_list(list()); invisible(Sys.setlocale("LC_COLLATE", old))
  expect("Round 119 fix (full speed check): the R package list of a package has the same order in every locale, so its checksum does not depend on the computer's language",
    identical(a, b) && identical(a[[1]], sort(a[[1]], method = "radix")) && grepl("method = \"radix\")", paste(deparse(r_package_list), collapse = " "), fixed = TRUE))
})
local({
  set.seed(5); nh <- 60L; sd <- file.path(tempdir(), "cache119"); unlink(sd, recursive = TRUE); dir.create(sd)
  be <- list(phewas = function(v, p, jwt) data.frame(id = sample(c("ukb-b-1", "ieu-a-9"), nh, TRUE), trait = sample(c("Trait 1", "Trait 2"), nh, TRUE), rsid = sample(v, nh, TRUE), ea = "A", nea = "G", beta = rnorm(nh, 0, .05), se = runif(nh, .005, .02), p = 10^-runif(nh, 6, 9), n = 3e5, chr = "1", position = 100, stringsAsFactors = FALSE),
    ols_anc = function(e) "measurement", ens_var = function(ids, build) stats::setNames(lapply(ids, function(i) list(chr = "1", pos = 100, alleles = "A/G", consequence = "intron_variant", maf = .2, minor = "G", AFR = NA, AMR = NA, EAS = NA, EUR = NA, SAS = NA)), ids))
  gb <- list(annot = function(ids, build) data.frame(rsid = ids, chr = "1", pos = 100, gene = "G1", distance_kb = 0, biotype = "protein_coding", consequence = "intron_variant", protein_change = NA_character_, stringsAsFactors = FALSE))
  st <- list(catalogues = list("GWAS"), p_mode = "custom", p = "1e-5", proxies = list(on = FALSE), sources = list("opengwas")); vv <- sprintf("rs%d", 1:12)
  r1 <- screen_run(sd, st, vv, jwt = "tok", backend = be, gene_backend = gb); r2 <- tryCatch(screen_run(sd, st, vv, jwt = "tok", backend = be, gene_backend = gb, offline = TRUE), error = function(e) e)
  expect("Round 119 bug fix (full speed check): a screen with only OpenGWAS hits runs again from the saved answers (offline) with the same hits (numbers as saved, 15 digits); text columns stay text when all missing",
    !inherits(r2, "error") && is.character(r1$hits$efo_id) && isTRUE(all.equal(r1$hits, r2$hits, tolerance = 1e-13)) && identical(r1$hits[vapply(r1$hits, is.character, TRUE)], r2$hits[vapply(r2$hits, is.character, TRUE)]) && nrow(r1$hits) > 0)
})
local({
  old_drop <- function(res, ch) { h <- res$hits; ids <- character(); why <- list()
    if (is.data.frame(h) && nrow(h)) { p <- suppressWarnings(as.numeric(ch$p %||% res$p_used)); if (!is.finite(p)) p <- res$p_used
      px <- if (is.null(h$proxy_snp)) rep(NA_character_, nrow(h)) else h$proxy_snp
      k <- !h$related & (h$trait %in% unlist(ch$traits) | h$category %in% unlist(ch$categories)) & h$catalogue %in% (unlist(ch$catalogues) %||% unique(h$catalogue)) & h$p <= p & (isTRUE(ch$proxies %||% TRUE) | is.na(px))
      for (i in which(k)) { v <- h$query_snp[i]; ids <- c(ids, v); why[[v]] <- unique(c(why[[v]], h$trait[i])) } }
    for (v in unlist(ch$variants)) { ids <- c(ids, v); why[[v]] <- unique(c(why[[v]], "chosen one by one")) }
    ids <- unique(intersect(ids, res$variants)); list(ids = ids, why = why[ids]) }
  set.seed(9); n <- 3000; vv <- sprintf("rs%d", 1:80)
  h <- data.frame(query_snp = sample(c(vv, "rs999"), n, TRUE), trait = sample(c(sprintf("T%d", 1:40), NA), n, TRUE), category = sample(c("Other", "Lipids", "Cancer"), n, TRUE), catalogue = sample(c("GWAS", "eQTL"), n, TRUE),
    p = 10^-runif(n, 4, 12), related = runif(n) < 0.1, proxy_snp = ifelse(runif(n) < 0.2, "rs5", NA), stringsAsFactors = FALSE)
  res <- list(hits = h, variants = vv, p_used = 1e-5)
  chs <- list(list(categories = list("Other")), list(categories = list("Other", "Lipids"), traits = list("T3"), proxies = FALSE, variants = list("rs2", "rs7", "rs404")), list(traits = list("T1", "T2"), catalogues = list("eQTL"), p = "1e-8"),
    list(categories = list("None")), list(variants = list("rs3")), list(categories = list("Cancer"), p = "x"))
  same <- all(vapply(chs, function(z) identical(screen_choice_drop(res, z), old_drop(res, z)), TRUE)) && identical(screen_choice_drop(list(hits = h[0, ], variants = vv, p_used = 1e-5), chs[[2]]), old_drop(list(hits = h[0, ], variants = vv, p_used = 1e-5), chs[[2]]))
  big <- data.frame(query_snp = sample(vv, 150000, TRUE), trait = sprintf("T%d", sample(1:400, 150000, TRUE)), category = "Other", catalogue = "GWAS", p = 1e-9, related = FALSE, proxy_snp = NA_character_, stringsAsFactors = FALSE)
  tt <- system.time(screen_choice_drop(list(hits = big, variants = vv, p_used = 1e-5), list(categories = list("Other"))))[["elapsed"]]
  expect("Round 119 speed (full speed check): a choice over a category of 150,000 hits is grouped per variant (minutes before, now under 2 s) with the same dropped variants, order and reasons as hit by hit",
    same && tt < 2)
})
local({
  old_parse <- function(v) jsonlite::fromJSON(ui_state_json("screen", v), simplifyVector = FALSE)
  hits <- data.frame(query_snp = c("rs1", "rs2", "rs3"), proxy_snp = NA_character_, trait = c("A", NA, "C \"q\""), category = c("Other", "Lipids", "Other"), catalogue = "GWAS", dataset_id = c("d1", "d2", "d3"),
                     p = c(1.234567890123456e-9, 0.5, 3e-300), beta = c(-0.1, NA, 0.25), se = c(0.01, 0.02, NA), n = c(300000, NA, 12), related = c(FALSE, TRUE, NA), stringsAsFactors = FALSE)
  st <- list(P01_a = list(res = list(settings = list(query = "instruments"), p_used = 1e-5, variants = list("rs1", "rs2", "rs3"), hits = hits, annot = data.frame(variant = "rs1")), choices = list(list(name = "c1", drop = list("rs1"))), folder = "P01_a"),
             `check:x|y` = list(res = list(settings = list(), p_used = 0.05, variants = list(), hits = list(), annot = list()), choices = list(), folder = NULL),
             `a.b"c` = list(res = list(settings = list(), p_used = 0.05, variants = list("rs1"), hits = hits[1, ]), choices = list()), nores = list(choices = list()))
  h <- studio_new("S119store"); ui_state_set(h$con, "screen", st)
  raw <- DBI::dbGetQuery(h$con, "SELECT value_json FROM ui_state WHERE key = 'screen'")$value_json; tabs <- DBI::dbGetQuery(h$con, "SELECT skey, n FROM screen_hits ORDER BY skey")
  rt <- identical(ui_state_get(h$con, "screen"), old_parse(st)) && !grepl("Lipids", raw, fixed = TRUE) && identical(tabs$n[match(c("P01_a", "check:x|y", "a.b\"c"), tabs$skey)], c(3L, 0L, 1L)) && setequal(tabs$skey, c("P01_a", "check:x|y", "a.b\"c")) &&
    identical(DBI::dbGetQuery(h$con, "SELECT value FROM meta WHERE key = 'screen_store_version'")$value, SCREEN_STORE_VERSION) &&
    identical(jsonlite::fromJSON(as.character(ui_state_screen_one(h$con, "P01_a")), simplifyVector = FALSE), old_parse(st)$P01_a) &&
    identical(jsonlite::fromJSON(as.character(ui_state_screen_one(h$con, "a.b\"c")), simplifyVector = FALSE), old_parse(st)[["a.b\"c"]]) &&
    identical(jsonlite::fromJSON(as.character(ui_state_screen_light(h$con)), simplifyVector = FALSE)$P01_a$res$hits_n, 3L)
  # light read: same as from the old form
  h2 <- studio_new("S119store_old"); DBI::dbExecute(h2$con, "INSERT INTO ui_state(key, value_json, updated_at) VALUES ('screen', ?, 'x')", params = list(ui_state_json("screen", st)))
  l_old <- screen_state_light(h2$con, "P01_a"); l_new <- screen_state_light(h$con, "P01_a"); l_new2 <- screen_state_light(h$con, "P01_a")
  light <- identical(l_old, l_new) && identical(l_new, l_new2) && nrow(l_new$res$hits) == 3L
  # a screen removed from the state leaves the tables; a new run of a screen replaces its hits and the cached columns
  st2 <- st[c("P01_a", "nores")]; st2$P01_a$res$hits <- hits[2:3, ]; ui_state_set(h$con, "screen", st2)
  repl <- identical(DBI::dbGetQuery(h$con, "SELECT skey FROM screen_hits")$skey, "P01_a") && identical(screen_state_light(h$con, "P01_a")$res$hits$query_snp, c("rs2", "rs3")) &&
    identical(DBI::dbGetQuery(h$con, "SELECT COUNT(*) AS n FROM screen_hit_cols")$n, 2L) && identical(ui_state_get(h$con, "screen"), old_parse(st2))
  kept <- ui_state_get(h$con, "screen", attach = FALSE); ui_state_set(h$con, "screen", kept); mk <- identical(ui_state_get(h$con, "screen"), old_parse(st2))
  DBI::dbDisconnect(h$con); DBI::dbDisconnect(h2$con)
  expect("Round 119 I-166: a saved screen keeps its hits in their own tables (marker in the state); every reader gets exactly what the old form gave (keys with dots and quotes, empty and one-row screens, check screens)", rt)
  expect("Round 119 I-166: a choice reads the hit columns from the table, the same as from the old form, cached while the stored hits are unchanged; a new run replaces them and a removed screen leaves the tables; markers written back keep the hits", light && repl && mk)
})
local({
  hits <- data.frame(query_snp = sprintf("rs%d", 1:50), proxy_snp = NA_character_, trait = sprintf("T%d", 1:50 %% 7), category = "Other", catalogue = "GWAS", dataset_id = "d", p = 10^-(5 + (1:50) / 10), beta = 0.01 * 1:50, se = 0.01, n = 1e5, related = FALSE, stringsAsFactors = FALSE)
  st <- list(P01_a = list(res = list(settings = list(query = "instruments"), p_used = 1e-5, variants = as.list(sprintf("rs%d", 1:60)), hits = hits), choices = list(list(name = "keep me", categories = list("Other"), drop = as.list(sprintf("rs%d", 1:50)))), folder = "P01_a"),
             P02_b = list(res = list(settings = list(), p_used = 1e-5, variants = list(), hits = list()), choices = list()))
  txt_old <- as.character(jsonlite::toJSON(st, auto_unbox = TRUE, null = "null", digits = NA))
  mk <- function(nm) { h <- studio_new(nm); DBI::dbExecute(h$con, "INSERT INTO ui_state(key, value_json, updated_at) VALUES ('screen', ?, '2026-12-01T00:00:00Z')", params = list(txt_old)); d <- h$dir; DBI::dbDisconnect(h$con); d }
  d1 <- mk("S119mig"); con <- db_open(file.path(d1, ".engine")); before <- ui_state_get(con, "screen"); lt0 <- screen_state_light(con, "P01_a"); one0 <- jsonlite::fromJSON(as.character(ui_state_screen_one(con, "P01_a")), simplifyVector = FALSE); DBI::dbDisconnect(con)
  h <- studio_open(basename(d1)); ty <- DBI::dbGetQuery(h$con, "SELECT json_type(value_json, '$.P01_a.res.hits') AS t FROM ui_state WHERE key = 'screen'")$t
  after <- ui_state_get(h$con, "screen"); lt1 <- screen_state_light(h$con, "P01_a"); one1 <- jsonlite::fromJSON(as.character(ui_state_screen_one(h$con, "P01_a")), simplifyVector = FALSE)
  ok1 <- identical(ty, "object") && identical(before, after) && identical(lt0, lt1) && identical(one0, one1) && identical(after$P01_a$choices[[1]]$name, "keep me") && length(after$P01_a$choices[[1]]$drop) == 50L &&
    identical(DBI::dbGetQuery(h$con, "SELECT updated_at FROM ui_state WHERE key = 'screen'")$updated_at, "2026-12-01T00:00:00Z") && isFALSE(screen_store_migrate(h$con)); DBI::dbDisconnect(h$con)
  # a failed move leaves the old form untouched, and the study still reads it
  d2 <- mk("S119migfail"); con <- db_open(file.path(d2, ".engine")); DBI::dbExecute(con, "CREATE VIEW screen_hit_cols AS SELECT 1 AS x"); r <- screen_store_migrate(con)
  ok2 <- isFALSE(r) && identical(DBI::dbGetQuery(con, "SELECT value_json FROM ui_state WHERE key = 'screen'")$value_json, txt_old) && identical(ui_state_get(con, "screen"), before) &&
    (!nrow(DBI::dbGetQuery(con, "SELECT * FROM sqlite_master WHERE name = 'screen_hits' AND type = 'table'")) || identical(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM screen_hits")$n, 0L))
  DBI::dbDisconnect(con)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); sc <- paste(deparse(studio_open), collapse = " ")
  expect("Round 119 I-166: opening a study moves screens saved the old way to the tables (hits copied as stored, choices kept, readers unchanged, once); a failed move changes nothing and the study reads the old form",
    ok1 && ok2 && grepl("screen_store_migrate(con)", sc, fixed = TRUE) && grepl("ui_state_get(h$con, \"screen\", attach = FALSE)", ap, fixed = TRUE))
})
local({
  x <- list(list(base = "P1_scatter", w_mm = 180, body = quote(.draw_scatter(cx$kept, ln)), data = list(cx = list(kept = data.frame(id = c("rs1", "rs2"), f = factor(c("a", "b")), b = 1:2, stringsAsFactors = FALSE), scripts = c("/tmp/S x/03_pairs/P1/02_scripts/00_run_all.R", NA, "C:\\Users\\a\\S x\\03_pairs\\P1\\x.R"), name = c(k = "/elsewhere/y")), ln = list(1, "two"))))
  same <- identical(.fig_rel(x, "/nonexistent/root"), x)
  y <- .fig_rel(x, "/tmp/S x"); z <- .fig_rel(x, "C:/Users/a/S x")
  rel <- identical(y[[1]]$data$cx$scripts, c("03_pairs/P1/02_scripts/00_run_all.R", NA, "C:\\Users\\a\\S x\\03_pairs\\P1\\x.R")) && identical(z[[1]]$data$cx$scripts[3], "03_pairs/P1/x.R") &&
    identical(y[[1]]$data$cx$kept, x[[1]]$data$cx$kept) && identical(y[[1]]$body, x[[1]]$body) && identical(y[[1]]$data$cx$name, c(k = "/elsewhere/y"))
  h <- studio_new("S119paths"); r <- studio_run(h, "expA", "outA", pair_input("expA", "outA")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outA", exName = "A (x-1)", outName = "A (y-1)", folder = r$pair_folder, methods = list("ivw_mre", "egger"))))
  pk <- build_package(h, c("figs", "scripts"), 140); f <- list.files(pk$dir, "figure_inputs.rds", recursive = TRUE, full.names = TRUE)
  s <- unlist(lapply(f, function(g) unlist(rapply(readRDS(g), function(v) v[grepl(normalizePath(h$dir, winslash = "/"), v, fixed = TRUE) | grepl("S119paths", v, fixed = TRUE)], classes = "character", how = "unlist"))))
  DBI::dbDisconnect(h$con)
  expect("Round 119 I-168: the package's figure inputs hold paths relative to the study folder (no path of the analyst's computer, no study name); everything else is unchanged",
    same && rel && length(f) > 0 && !length(s))
})
local({
  h <- studio_new("S119newer"); d <- h$dir; DBI::dbExecute(h$con, "INSERT OR REPLACE INTO meta(key, value) VALUES ('screen_store_version', '2')"); DBI::dbDisconnect(h$con)
  e <- tryCatch(studio_open(basename(d)), error = function(e) conditionMessage(e))
  h2 <- studio_new("S119same"); d2 <- h2$dir; ui_state_set(h2$con, "screen", list()); DBI::dbDisconnect(h2$con); o <- tryCatch(studio_open(basename(d2)), error = function(e) NULL)
  if (!is.null(o)) DBI::dbDisconnect(o$con)
  expect("Round 119 I-166: a study whose screens were stored by a newer MR Studio is refused with a message to update; the current version opens", is.character(e) && grepl("newer MR Studio", e, fixed = TRUE) && !is.null(o))
})
local({
  h <- studio_new("S119orphan"); st <- list(P01 = list(res = list(p_used = 1e-5, hits = list(stored = "screen_hits", n = 5L)), choices = list()), bad = "x")
  r <- tryCatch({ ui_state_set(h$con, "screen", st); TRUE }, error = function(e) FALSE); g <- ui_state_get(h$con, "screen")
  ok <- r && identical(g$P01$res$hits, list()) && identical(g$bad, "x") && identical(DBI::dbGetQuery(h$con, "SELECT n FROM screen_hits WHERE skey = 'P01'")$n, 0L)
  DBI::dbDisconnect(h$con)
  expect("Round 119 I-166: a marker whose stored hits are missing is written as an empty screen (no count without hits); a non-list entry is kept as it is", ok)
})
local({
  hits <- data.frame(query_snp = sprintf("rs%d", 1:30), trait = "T", category = "Other", catalogue = "GWAS", dataset_id = "d", p = 1e-8, beta = 0.1, se = 0.01, n = 1e5, related = FALSE, stringsAsFactors = FALSE)
  txt <- as.character(jsonlite::toJSON(list(P01 = list(res = list(p_used = 1e-5, hits = hits), choices = list(list(name = "c")))), auto_unbox = TRUE, null = "null", digits = NA))
  mk <- function(nm) { h <- studio_new(nm); DBI::dbExecute(h$con, "INSERT INTO ui_state(key, value_json, updated_at) VALUES ('screen', ?, 'x')", params = list(txt)); d <- basename(h$dir); DBI::dbDisconnect(h$con); d }
  ty <- function(h) DBI::dbGetQuery(h$con, "SELECT json_type(value_json, '$.P01.res.hits') AS t FROM ui_state WHERE key = 'screen'")$t
  old <- SCREEN_MOVE_BG_BYTES; on.exit(assign("SCREEN_MOVE_BG_BYTES", old, envir = globalenv()), add = TRUE)
  assign("SCREEN_MOVE_BG_BYTES", 100, envir = globalenv()); d1 <- mk("S119bgmove"); h <- studio_open(d1, move_screens = "auto")
  big <- isTRUE(h$screen_move) && identical(ty(h), "array") && screen_store_pending(h$con) > 100 && nrow(screen_state_light(h$con, "P01")$res$hits) == 30L
  before <- ui_state_get(h$con, "screen"); mv <- screen_store_migrate(h$con)
  done <- isTRUE(mv) && identical(ty(h), "object") && identical(ui_state_get(h$con, "screen"), before) && identical(screen_store_pending(h$con), 0); DBI::dbDisconnect(h$con)
  assign("SCREEN_MOVE_BG_BYTES", 1e9, envir = globalenv()); d2 <- mk("S119smallmove"); h2 <- studio_open(d2, move_screens = "auto"); small <- isFALSE(h2$screen_move) && identical(ty(h2), "object"); DBI::dbDisconnect(h2$con)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  wired <- grepl('studio_open(a$name, move_screens = "auto")', ap, fixed = TRUE) && grepl('if (isTRUE(h$screen_move)) tryCatch(bg_go("screen_store_move"', ap, fixed = TRUE) && grepl("BG_ACTIONS$screen_store_move <- function(h, a, ev)", ap, fixed = TRUE)
  expect("Round 119 I-166: in the window a large move of saved screens is left to a background job (the study opens at once and reads the old form meanwhile); the job's move gives the same state; a small move is done on opening", big && done && small && wired)
})
local({
  src <- readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE); a <- grep("^phewas_filters <- function", src); b <- grep("Round 119 \\(I-166\\): the same table built from columns", src); c <- grep("^  hs <- if \\(nrow\\(h\\)\\) split\\(h,", src)
  old_pf <- eval(parse(text = src[a:(a + 200)][seq_len(grep("^}", src[a:(a + 200)])[1])][-((b - a + 1):(c - a))]))
  set.seed(7); ok <- length(a) == 1 && length(b) == 1 && length(c) == 1 && b < c
  for (r in 1:200) { nv <- sample(0:12, 1); ids <- sample(sprintf("rs%d", 1:15), nv, replace = TRUE)
    vars <- lapply(ids, function(i) list(id = i, bx = rnorm(1, 0, 0.05), sx = runif(1, 0.005, 0.02), eafx = if (runif(1) < 0.15) NULL else runif(1), nx = if (runif(1) < 0.1) NA else sample(c(1e4, 3e5), 1)))
    nh <- sample(c(0, 1, 40), 1); hits <- if (nh) data.frame(query_snp = sample(sprintf("rs%d", 1:15), nh, TRUE), trait = sample(c("A", "B", "C", NA), nh, TRUE), dataset_id = sample(c("ukb-a-1", "ieu-b-2", "ebi-a-3"), nh, TRUE),
      beta = ifelse(runif(nh) < 0.1, NA, rnorm(nh, 0, 0.1)), se = runif(nh, 0.001, 0.05), n = sample(c(2, 5e3, 4e5, NA), nh, TRUE), related = runif(nh) < 0.1, proxy_snp = ifelse(runif(nh) < 0.1, "rsX", NA), stringsAsFactors = FALSE) else list()
    b2 <- if (runif(1) < 0.3) c("ukb-a", "ebi-a") else NULL
    if (!identical(old_pf(vars, hits, 0.05, b2), phewas_filters(vars, hits, 0.05, b2))) { ok <- FALSE; break } }
  expect("Round 119 I-166: the PheWAS filters built from columns give exactly the table of the earlier per-variant code (200 random cases: missing frequency or N, no hits, repeated variants, related, proxies, batches)", ok)
})
local({
  h <- studio_new("S119reg"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); rel <- file.path("03_pairs", "P01_x", "09_instrument_screen"); d <- file.path(h$dir, rel); dir.create(d, recursive = TRUE)
  writeLines("a", file.path(d, "screen_hits.csv")); writeLines("b", file.path(d, "screen_settings.json"))
  .screen_register(h$dir, rel, list.files(d)); m1 <- manifest_read(h$dir)
  writeLines("b2", file.path(d, "screen_settings.json")); writeLines("c", file.path(d, "phewas_filters.csv")); .screen_register(h$dir, rel, list.files(d)); m2 <- manifest_read(h$dir)
  k <- function(m) m[order(m$relative_path, m$version), c("relative_path", "version", "sha256")]
  h2 <- studio_new("S119reg2"); on.exit(DBI::dbDisconnect(h2$con), add = TRUE); d2 <- file.path(h2$dir, rel); dir.create(d2, recursive = TRUE)
  writeLines("a", file.path(d2, "screen_hits.csv")); writeLines("b", file.path(d2, "screen_settings.json")); manifest_register(h2$dir, file.path(rel, list.files(d2)), role = "instrument_screen")
  writeLines("b2", file.path(d2, "screen_settings.json")); writeLines("c", file.path(d2, "phewas_filters.csv")); manifest_register(h2$dir, file.path(rel, list.files(d2)), role = "instrument_screen"); m3 <- manifest_read(h2$dir)
  expect("Round 119 I-166: the screen folder's files are registered as before (a changed or new file gets its version; an unchanged one is not hashed again)",
    nrow(m1) == 2L && identical(k(m2), k(m3)) && identical(max(m2$version[m2$relative_path == file.path(rel, "screen_settings.json")]), 2L))
})
local({
  h <- studio_new("S119retry"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); real <- .screen_state_store_tx; n <- 0L
  assign(".screen_state_store_tx", function(con, value, at) { n <<- n + 1L; if (n == 1L) stop("database is locked"); real(con, value, at) }, envir = globalenv())
  r1 <- tryCatch({ ui_state_set(h$con, "screen", list(P01 = list(res = list(hits = list()), choices = list(list(name = "c"))))); TRUE }, error = function(e) FALSE)
  m <- 0L; assign(".screen_state_store_tx", function(con, value, at) { m <<- m + 1L; stop("no such column: x") }, envir = globalenv())
  r2 <- tryCatch({ ui_state_set(h$con, "screen", list()); "no error" }, error = function(e) conditionMessage(e)); assign(".screen_state_store_tx", real, envir = globalenv())
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-166: a screen write that meets the other process's lock is tried again (other errors are not); the background move tries up to 3 times",
    r1 && n == 2L && identical(ui_state_get(h$con, "screen")$P01$choices[[1]]$name, "c") && grepl("no such column", r2) && m == 1L && grepl("for (i in 1:3) { ok <- screen_store_migrate(h$con)", ap, fixed = TRUE))
})
local({
  x <- list(list(data = list(m = matrix(c("/r/s/a.R", "b", "/elsewhere/c", NA), 2), f = factor("/r/s/x"), w = c("c:/Users/A/St/x.R", "C:\\Users\\A\\St\\y.R", "D:/other"))))
  y <- .fig_rel(x, "/r/s"); z <- .fig_rel(x, "C:/Users/A/St")
  v <- list(a = list(id = "rs1", bx = 0.1, sx = 0.01, eafx = 0.3, nx = 1e5)); hits <- data.frame(query_snp = "rs1", trait = "T", dataset_id = "ukb-a-1", beta = 0.5, se = 0.01, n = 1e5, related = FALSE, proxy_snp = NA, stringsAsFactors = FALSE)
  pf <- phewas_filters(v, hits)
  expect("Round 119 I-168: relative paths also inside character matrices and with another drive-letter case on Windows; factors and other paths kept; PheWAS filter results carry no names",
    identical(y[[1]]$data$m, matrix(c("a.R", "b", "/elsewhere/c", NA), 2)) && identical(y[[1]]$data$f, x[[1]]$data$f) && identical(z[[1]]$data$w, c("x.R", "y.R", "D:/other")) &&
    is.null(names(pf$table$variant)) && is.null(names(pf$tt)))
})
local({
  if (!exists("gate_loaded_119")) { source(file.path(args_dir, "gate.R")); gate_loaded_119 <<- TRUE }
  sec <- strrep("a", 64); key <- strrep("b", 64); old <- getOption("mrstudio.fonts_dir"); on.exit(options(mrstudio.fonts_dir = old), add = TRUE)
  options(mrstudio.fonts_dir = normalizePath(file.path(args_dir, "ui", "fonts"), winslash = "/"))
  rq <- function(host, path, cookie = NULL) list(HTTP_HOST = host, PATH_INFO = path, QUERY_STRING = "", HTTP_COOKIE = cookie)
  d <- install_gate(sec, key, 5000L, install = FALSE); g <- install_gate(sec, key, 8401L, lab = list(hosts = "labpc:8401"), install = FALSE)
  ok <- d$http(rq("127.0.0.1:5000", "/mrs-fonts/inter-latin.woff2", paste0("mrgui_s=", sec)))
  lb <- g$http(rq("labpc:8401", "/mrs-fonts/jetbrains-mono-latin.woff2", paste0("mrgui_s_8401=", sec)))
  st <- function(r) if (is.null(r)) 0L else r$status
  expect("Round 119 I-165: the gate serves the bundled fonts (desktop and lab) only with the session cookie and the right host, and only .woff2 files of ui/fonts by name",
    ok$status == 200L && identical(ok$content_type, "font/woff2") && length(ok$content) == file.size(file.path(args_dir, "ui", "fonts", "inter-latin.woff2")) && lb$status == 200L &&
    st(d$http(rq("127.0.0.1:5000", "/mrs-fonts/inter-latin.woff2"))) == 403L && st(d$http(rq("evil.example", "/mrs-fonts/inter-latin.woff2", paste0("mrgui_s=", sec)))) == 403L &&
    st(d$http(rq("127.0.0.1:5000", "/mrs-fonts/SOURCES.md", paste0("mrgui_s=", sec)))) == 404L && st(d$http(rq("127.0.0.1:5000", "/mrs-fonts/../app.R", paste0("mrgui_s=", sec)))) == 404L &&
    st(d$http(rq("127.0.0.1:5000", "/mrs-fonts/nope.woff2", paste0("mrgui_s=", sec)))) == 404L)
})
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); tl <- paste(readLines(file.path(rd, "THIRD_PARTY_LICENSES.md"), warn = FALSE), collapse = "\n")
  wf <- paste(readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n"); pm <- paste(readLines(file.path(rd, "prototype", "ci", "patch_mrraps.py"), warn = FALSE), collapse = "\n")
  doc <- grepl("MR-Studio-sources-<system>.tar.gz", tl, fixed = TRUE) && grepl("## Source code of the bundled components", tl, fixed = TRUE) && grepl("## Modified components", tl, fixed = TRUE) &&
    grepl("**mr.raps** (GPL-3) is modified. On 17 November 2026", tl, fixed = TRUE) && grepl("MODIFIED_BY_MR_STUDIO.txt", tl, fixed = TRUE)
  flow <- grepl("python prototype/ci/collect_sources.py --runtime prototype/runtime", wf, fixed = TRUE) && grepl('for S in upload/MR-Studio-sources-${{ matrix.id }}.tar.gz upload/MR-Studio-sources-${{ matrix.id }}.tar.gz.sha256', wf, fixed = TRUE) &&
    grepl("MODIFICATION NOTICE (GNU GPL version 3, section 5a)", pm, fixed = TRUE)
  py <- Sys.which(c("python3", "python")); py <- py[nzchar(py)][1]; run <- TRUE
  if (!is.na(py)) {
    w <- tempfile("cs"); dir.create(w); mk <- function(...) { p <- file.path(w, ...); dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE); p }
    writeLines("src a", mk("up", "a.tar.gz")); writeLines("int main(){}", mk("pl", "plink-ng-x", "1.9", "plink.c")); writeLines("other", mk("pl", "plink-ng-x", "2.0", "x.c"))
    old <- setwd(file.path(w, "pl")); utils::tar("plink.tgz", "plink-ng-x", compression = "gzip", tar = "internal"); setwd(old)
    sa <- digest::digest(file = file.path(w, "up", "a.tar.gz"), algo = "sha256"); u <- function(f) .file_url(normalizePath(f, winslash = "/"))
    writeLines(c("source:", paste0("  url: ", u(file.path(w, "up", "a.tar.gz"))), paste0("  sha256: ", sa)), mk("pkgs", "a-1-0", "info", "recipe", "meta.yaml")); writeLines("p", mk("pkgs", "a-1-0", "info", "recipe", "fix.patch"))
    writeLines(c("source:", paste0("  url: ", u(file.path(w, "up", "a.tar.gz"))), "  sha256: 00"), mk("pkgs", "c-1-0", "info", "recipe", "meta.yaml"))
    writeLines("x", mk("rt", "lib", "a.so")); jm <- function(n, lic, f) writeLines(sprintf('{"name":"%s","version":"1","fn":"%s-1-0.conda","license":"%s","files":["%s"]}', n, n, lic, f), mk("rt", "conda-meta", paste0(n, ".json")))
    jm("a", "GPL-2.0-or-later", "lib/a.so"); jm("m", "MIT", "lib/a.so"); jm("c", "GPL-3.0", "lib/gone.so"); writeLines(c("Package: mr.raps", "License: GPL-3"), mk("pinned", "mrraps", "DESCRIPTION"))
    out <- file.path(w, "o.tar.gz"); cs <- file.path(rd, "prototype", "ci", "collect_sources.py")
    st <- system2(py, c(shQuote(cs), "--runtime", shQuote(file.path(w, "rt")), "--pkgs", shQuote(file.path(w, "pkgs")), "--pinned", shQuote(file.path(w, "pinned")), "--system", "t", "--out", shQuote(out), "--plink-url", shQuote(u(file.path(w, "pl", "plink.tgz")))), stdout = FALSE, stderr = FALSE)
    fl <- if (file.exists(out)) suppressWarnings(utils::untar(out, list = TRUE, tar = "internal")) else character()   # Round 119 (I-198): Python writes pax headers
    jm("c", "GPL-3.0", "lib/a.so"); st2 <- system2(py, c(shQuote(cs), "--runtime", shQuote(file.path(w, "rt")), "--pkgs", shQuote(file.path(w, "pkgs")), "--system", "t", "--out", shQuote(file.path(w, "bad.tar.gz")), "--plink-url", shQuote(u(file.path(w, "pl", "plink.tgz")))), stdout = FALSE, stderr = FALSE)
    run <- identical(as.integer(st), 0L) && all(c("MR-Studio-sources-t/conda/a-1/a.tar.gz", "MR-Studio-sources-t/conda/a-1/recipe/fix.patch", "MR-Studio-sources-t/pinned/mrraps/DESCRIPTION", "MR-Studio-sources-t/pinned/patch_mrraps.py",
      "MR-Studio-sources-t/plink/1.9/plink.c", "MR-Studio-sources-t/INDEX.tsv") %in% fl) && !any(grepl("conda/m-|conda/c-|plink/2.0", fl)) && file.exists(paste0(out, ".sha256")) && identical(as.integer(st2), 1L)
  }
  expect("Round 119 I-169: THIRD_PARTY_LICENSES.md names the source archive published with each installer and the mr.raps modification notice; the workflow builds and uploads the archive; the collector takes the GPL/LGPL packages left in the runtime (source checked, recipe, pinned, PLINK 1.9 folder) and fails on a source it cannot check",
    doc && flow && run)
})
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); wf <- paste(readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  cs <- paste(readLines(file.path(rd, "prototype", "ci", "collect_sources.py"), warn = FALSE), collapse = "\n")
  py <- Sys.which(c("python3", "python")); py <- py[nzchar(py)][1]; run <- TRUE
  if (!is.na(py)) {
    ck <- function(lic) { f <- tempfile(fileext = ".json"); writeLines(sprintf('{"packages":[{"name":"x","version":"1","license":"%s"},{"name":"y","version":"1","license":"MIT OR Apache-2.0"}]}', lic), f)
      as.integer(system2(py, shQuote(file.path(rd, "prototype", "ci", "check_crate_licences.py")), stdin = f, stdout = FALSE, stderr = FALSE)) }
    run <- ck("GPL-3.0-only") == 1L && ck("AGPL-3.0") == 1L && ck("(MIT OR Apache-2.0) AND LGPL-3.0") == 1L && ck("LGPL-2.1 OR MIT") == 0L && ck("MIT/LGPL-2.1") == 0L && ck("Apache-2.0 WITH LLVM-exception") == 0L
  }
  expect("Round 119 I-169: the build fails on a shell crate under GPL, LGPL or AGPL only (a permissive choice passes), checks that the bundled PLINK is the build whose source is archived, and archives MPL packages too",
    run && grepl("cargo metadata --format-version 1 --locked | python ../ci/check_crate_licences.py", wf, fixed = TRUE) && grepl('grep -q "PLINK v1.9.0 .*(27 Sep 2026)"', wf, fixed = TRUE) && grepl("|Mozilla Public", cs, fixed = TRUE))
})
expect("Round 119: the harmonisation sentence's palindromic clause is rewritten by action 1 (kept count) and by the drop reasons for one or several variants", {
  m0 <- paste0("Harmonisation (action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous): ", .harm_counts(0, 0, 0, 10), ".")
  f1 <- .strand_forward_text(m0, list(dropped_palindromic = 0L, kept_palindromic = 3L)); f0 <- .strand_forward_text(m0, list(dropped_palindromic = 0L, kept_palindromic = 0L)); f2 <- .strand_forward_text(m0, list(dropped_palindromic = 0L, kept_palindromic = 1L))
  m1 <- paste0("x: ", .harm_counts(0, 1, 0, 10), "."); m2 <- paste0("x: ", .harm_counts(0, 2, 0, 10), ".")
  r1 <- .pal_reason_text(m1, list(dropped_palindromic = 1L, pal_no_eaf_x = 1L, pal_no_eaf_y = 0L, pal_maf = 0L)); r2 <- .pal_reason_text(m2, list(dropped_palindromic = 2L, pal_no_eaf_x = 0L, pal_no_eaf_y = 1L, pal_maf = 1L))
  grepl("3 palindromic variants were kept", f1, fixed = TRUE) && !grepl("palindromic variant was dropped", f1, fixed = TRUE) && grepl("no palindromic variant was among the instruments", f0, fixed = TRUE) && grepl("1 palindromic variant was kept", f2, fixed = TRUE) &&
    grepl("1 palindromic variant was dropped because the strand was ambiguous (1 because the exposure has no allele frequencies", r1, fixed = TRUE) &&
    grepl("2 palindromic variants were dropped because the strand was ambiguous (1 because the outcome has no allele frequency for them; 1 because their minor allele frequency was above 0.42)", r2, fixed = TRUE)
})
expect("Round 119 I-170 and I-174: a study created while the user moved to another screen keeps that screen (the sample takes a moment); without a move it opens at the Data step; a preparation result that reenters its screen is not a move",
  local({
    js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    a <- regexpr("case 'study_created':", js, fixed = TRUE); b <- regexpr("go('data'); } break;", substring(js, a), fixed = TRUE)
    body <- substring(js, a + nchar("case 'study_created':"), a + b - 2L + nchar("go('data'); }"))
    ok <- a > 0 && b > 0 && grepl("S.createNav = S._nav || 0; send('study_create'", js, fixed = TRUE) && grepl("case 'sample_study': S.createNav = S._nav || 0; send('sample_create'", js, fixed = TRUE) &&
      grepl("if (!internal) S._nav = (S._nav || 0) + 1;", js, fixed = TRUE) && lengths(regmatches(js, gregexpr("go(S.screen, true)", js, fixed = TRUE))) == 4L && !grepl("go(S.screen)", js, fixed = TRUE)
    if (ok && nzchar(Sys.which("node"))) {
      f <- tempfile(fileext = ".js")
      writeLines(c("let out = [];",
        "function run(nav0, moved) { const S = { pend: {}, _nav: nav0, createNav: nav0, screen: 'home' }; if (moved) S._nav = nav0 + 1;",
        "  const pendLoad = () => {}, pendSave = () => {}, applyStudy = () => { S.study = 'x'; }, render = () => out.push('render:' + S.screen), go = (s) => { S.screen = s; out.push('go:' + s); };",
        "  const m = { name: 'n', studies: [] };",
        paste0("  switch (1) { case 1:", body, " } return S.createNav; }"),
        "const c1 = run(3, false), c2 = run(3, true); out.push(String(c1), String(c2)); console.log(out.join(','));"), f)
      r <- system2("node", f, stdout = TRUE, stderr = TRUE)
      ok <- identical(r, "go:data,render:home,null,null")
    }
    ok
  }))
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); cs <- file.path(rd, "prototype", "ci", "collect_sources.py")
  wf <- paste(readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n"); src <- paste(readLines(cs, warn = FALSE), collapse = "\n")
  stat <- grepl("if 400 <= e.code < 500 and e.code not in (408, 429):", src, fixed = TRUE) && grepl("ThreadPoolExecutor(max_workers=6)", src, fixed = TRUE) && grepl("sys.stdout.reconfigure(line_buffering=True)", src, fixed = TRUE) &&
    grepl("compresslevel=1", src, fixed = TRUE) && grepl("- name: Collect the corresponding source of the GPL and LGPL components\n        # Round 119 (I-175)", wf, fixed = TRUE) && grepl("timeout-minutes: 30\n", wf, fixed = TRUE)
  py <- Sys.which(c("python3", "python")); py <- py[nzchar(py)][1]; run <- TRUE
  if (!is.na(py)) {
    w <- tempfile("cs175_"); f <- tempfile(fileext = ".py")
    writeLines(c(
      "import hashlib, http.server, json, pathlib, subprocess, sys, tarfile, threading, time",
      "w = pathlib.Path(sys.argv[1]); cs = sys.argv[2]",
      "for d in ('srv/Archive', 'rt/conda-meta', 'rt/lib', 'pkgs', 'pl/plink-ng-x/1.9'): (w / d).mkdir(parents=True, exist_ok=True)",
      "(w / 'rt/lib/a.so').write_text('x'); (w / 'pl/plink-ng-x/1.9/plink.c').write_text('int main(){}')",
      "with tarfile.open(w / 'srv/plink.tgz', 'w:gz') as t: t.add(w / 'pl/plink-ng-x', arcname='plink-ng-x')",
      "h = http.server.ThreadingHTTPServer(('127.0.0.1', 0), lambda *a, **k: http.server.SimpleHTTPRequestHandler(*a, directory=str(w / 'srv'), **k))",
      "h.RequestHandlerClass.log_message = lambda *a: None",
      "threading.Thread(target=h.serve_forever, daemon=True).start(); base = f'http://127.0.0.1:{h.server_port}'",
      "for i in range(30):",
      "    body = b'shared' if i in (1, 2) else f'src{i}'.encode(); f = f'p{i}_1.0.tar.gz'",
      "    (w / 'srv/Archive' / f).write_bytes(body); sha = hashlib.sha256(body).hexdigest()",
      "    rec = w / f'pkgs/p{i}-1-0/info/recipe'; rec.mkdir(parents=True)",
      "    (rec / 'meta.yaml').write_text('\\n'.join(['source:', '  url:', f'    - {base}/contrib/{f}', f'    - {base}/Archive/{f}'] + ([] if i == 3 else [f'  sha256: {sha}'])) + '\\n')",
      "    (w / f'rt/conda-meta/p{i}.json').write_text(json.dumps({'name': f'p{i}', 'version': '1', 'fn': f'p{i}-1-0.conda', 'license': 'GPL-3', 'files': ['lib/a.so']}))",
      "out = w / 'o.tar.gz'; t0 = time.time()",
      "r = subprocess.run([sys.executable, cs, '--runtime', str(w / 'rt'), '--pkgs', str(w / 'pkgs'), '--system', 't', '--out', str(out), '--plink-url', f'{base}/plink.tgz'], capture_output=True, text=True)",
      "dt = time.time() - t0; tf = tarfile.open(out); names = tf.getnames(); idx = tf.extractfile('MR-Studio-sources-t/INDEX.tsv').read().decode()",
      "dup = [l for l in idx.splitlines() if l.startswith('p2-1\\t')][0].split('\\t')[-1]",
      "print(r.returncode == 0, dt < 20, r.stdout.count('] p') == 29, sum(n.endswith('_1.0.tar.gz') for n in names) == 29, ('MR-Studio-sources-t/' + dup) in names)"), f)
    o <- suppressWarnings(system2(py, c("-I", shQuote(f), shQuote(w), shQuote(cs)), stdout = TRUE, stderr = FALSE))
    run <- identical(o, "True True True True True")
    unlink(c(w, f), recursive = TRUE)
  }
  expect("Round 119 I-175: the source collector skips a gone link (HTTP 404) at once and tries the next mirror, downloads six at a time with a per-file limit, prints one line per package, and the workflow step has a 30 minute limit (build-76 spent over an hour on that step)",
    stat && run)
})
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); ci <- file.path(rd, "prototype", "ci"); cs <- file.path(ci, "collect_sources.py")
  wf <- paste(readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n"); src <- paste(readLines(cs, warn = FALSE), collapse = "\n")
  flow <- grepl("        id: sources\n        continue-on-error: true\n", wf, fixed = TRUE) && grepl("--pkgs \"${MAMBA_ROOT_PREFIX:?}/pkgs\"", wf, fixed = TRUE) &&
    grepl("if [[ -f \"upload/MR-Studio-sources-${{ matrix.id }}.tar.gz.sha256\" && -f \"$S\" ]]; then gh release upload", wf, fixed = TRUE) && grepl("os.replace(part, a.out)", src, fixed = TRUE) && grepl("e.code not in (408, 429)", src, fixed = TRUE) && grepl("- name: Fail the build if the source archive is incomplete\n", wf, fixed = TRUE) &&
    grepl("if: always() && steps.sources.outcome == 'failure'", wf, fixed = TRUE) && grepl("raise IOError(f\"got {got} of {want} bytes\")", src, fixed = TRUE) &&
    grepl("://ftpmirror.gnu.org/", src, fixed = TRUE) && grepl("for attempt in (1, 2):", src, fixed = TRUE)
  py <- Sys.which(c("python3", "python")); py <- py[nzchar(py)][1]; run <- TRUE
  if (!is.na(py)) {
    w <- tempfile("cs178_"); f <- tempfile(fileext = ".py")
    writeLines(c(
      "import hashlib, json, pathlib, subprocess, sys, tarfile",
      "w = pathlib.Path(sys.argv[1]); ci = sys.argv[2]; sys.path.insert(0, ci); import collect_sources as c",
      "def rec(name, files):",
      "    d = w / 'pkgs' / name / 'info' / 'recipe'; d.mkdir(parents=True, exist_ok=True)",
      "    for k, v in files.items(): (d / k).write_text(v)",
      "    return d",
      "r1 = c.recipe_sources(rec('a-1-0', {'recipe.yaml': 'source:\\n  url: https://x.org/a-${{ version }}.tgz\\n', 'rendered_recipe.yaml': 'recipe:\\n  package:\\n    name: a\\n  source:\\n  - url: https://x.org/a-1.tgz\\n    sha256: aa\\n  build:\\n    number: 0\\nfinalized_sources: []\\n'}))",
      "r2 = c.recipe_sources(rec('b-1-0', {'recipe.yaml': 'source:\\n  url: https://x.org/b-${{ version }}.tgz\\n', 'rendered_recipe.yaml': 'recipe:\\n  package:\\n    name: b\\nfinalized_sources: []\\nfinalized_cache_sources:\\n- url: https://x.org/b-1.tgz\\n  sha256: bb\\nsystem_tools: {}\\n'}))",
      "r3 = c.recipe_sources(rec('c-1-0', {'meta.yaml': 'package:\\n  name: c\\nsource:\\n  - folder: src\\n    url: https://x.org/c-1.tgz\\n    sha256: c1\\n  - folder: data\\n    url:\\n      - https://x.org/d-1.zip\\n      - https://y.org/d-1.zip\\n    sha256: c2\\nbuild:\\n  number: 0\\n'}))",
      "ok = [r1[0]['urls'] == ['https://x.org/a-1.tgz'] and r1[0]['sha256'] == 'aa', r2[0]['urls'] == ['https://x.org/b-1.tgz'] and r2[0]['sha256'] == 'bb',",
      "      len(r3) == 2 and r3[0]['sha256'] == 'c1' and r3[1]['urls'] == ['https://x.org/d-1.zip', 'https://y.org/d-1.zip'] and r3[1]['sha256'] == 'c2']",
      "rec('t-1-0', {'recipe.yaml': 'source:\\n  url: https://x.org/t-${{ version }}.tgz\\n'}); rec('pandoc-3.1-0', {'meta.yaml': 'source:\\n  url: https://x.org/pandoc-3.1-macOS.zip\\n  sha256: pp\\n'})",
      "(w / 'rt' / 'conda-meta').mkdir(parents=True); (w / 'rt' / 'lib').mkdir(); (w / 'rt' / 'lib' / 'x.so').write_text('x')",
      "for n, v in (('t', '1'), ('pandoc', '3.1')): (w / 'rt' / 'conda-meta' / f'{n}.json').write_text(json.dumps({'name': n, 'version': v, 'fn': f'{n}-{v}-0.conda', 'license': 'GPL-2.0-or-later', 'files': ['lib/x.so']}))",
      "r = subprocess.run([sys.executable, '-I', ci + '/collect_sources.py', '--runtime', str(w / 'rt'), '--pkgs', str(w / 'pkgs'), '--system', 't', '--out', str(w / 'o.tar.gz'), '--dry-run'], capture_output=True, text=True)",
      "ok += [r.returncode == 1, 't-1: its recipe has an unfilled template in the source URL' in r.stdout, 'https://github.com/jgm/pandoc/archive/refs/tags/3.1.tar.gz' in r.stdout]",
      "body = b'good'; (w / 'up').mkdir(); (w / 'up' / 'g.tgz').write_bytes(body); u = (w / 'up' / 'g.tgz').as_uri()",
      "rec('g-1-0', {'meta.yaml': f'source:\\n  url: {u}\\n  sha256: {hashlib.sha256(b\"other\").hexdigest()}\\n'})",
      "(w / 'rt' / 'conda-meta' / 't.json').unlink(); (w / 'rt' / 'conda-meta' / 'pandoc.json').unlink()",
      "(w / 'rt' / 'conda-meta' / 'g.json').write_text(json.dumps({'name': 'g', 'version': '1', 'fn': 'g-1-0.conda', 'license': 'GPL-3.0', 'files': ['lib/x.so']}))",
      "pl = w / 'pl'; (pl / 'plink-ng-x' / '1.9').mkdir(parents=True); (pl / 'plink-ng-x' / '1.9' / 'p.c').write_text('x')",
      "with tarfile.open(w / 'plink.tgz', 'w:gz') as t: t.add(pl / 'plink-ng-x', arcname='plink-ng-x')",
      "out = w / 'm.tar.gz'",
      "r = subprocess.run([sys.executable, '-I', ci + '/collect_sources.py', '--runtime', str(w / 'rt'), '--pkgs', str(w / 'pkgs'), '--system', 't', '--out', str(out), '--plink-url', (w / 'plink.tgz').as_uri()], capture_output=True, text=True)",
      "names = tarfile.open(out).getnames() if out.exists() else []",
      "ok += [r.returncode == 1, 'MR-Studio-sources-t/MISSING.txt' in names, pathlib.Path(str(out) + '.sha256').exists(), '::warning::source missing: g-1' in r.stdout, r.stdout.count('checksum differs for the file received') == 1]   # Round 119 (I-185): the server gave the length, so the different file is not fetched again",
      "print(' '.join(str(x) for x in ok))"), f)
    o <- suppressWarnings(system2(py, c("-I", shQuote(f), shQuote(w), shQuote(ci)), stdout = TRUE, stderr = FALSE))
    run <- identical(o, paste(rep("True", 11), collapse = " "))
    unlink(c(w, f), recursive = TRUE); unlink(file.path(ci, "__pycache__"), recursive = TRUE)
  }
  expect("Round 119 I-177 and I-178: the collector reads the filled-in recipe (rendered_recipe.yaml: recipe.source, then finalized_cache_sources), reports a template URL as missing, keeps each source of a multi-source recipe with its own checksum, takes pandoc's own source, writes MISSING.txt and the SHA-256 when a source is missing; the workflow keeps building and marks the build failed at the end",
    flow && run)
})
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); wl <- readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE); wf <- paste(wl, collapse = "\n")
  at <- function(s) grep(s, wl, fixed = TRUE)[1]
  st <- at("- name: Start the screen logic and server tests (they run alongside the steps below)"); bi <- at("- name: Record the build number and commit for Settings and diagnostics")
  ct <- at("- name: Contract tests with the moved runtime"); bu <- at("- name: Build installers"); wt <- at("- name: Screen logic and server tests (study, pair, run, results)")
  nd <- at("- uses: actions/setup-node@v7")
  order <- all(!is.na(c(st, bi, ct, bu, wt, nd))) && bi < nd && nd < st && st < ct && ct < bu && bu < wt && length(grep("actions/setup-node", wl, fixed = TRUE)) == 1L &&
    grepl("command -v node > /dev/null || { echo \"Node is not on PATH, so the screen script tests could not run\"; exit 1; }", wf, fixed = TRUE)
  runs <- length(grep("--file=prototype/engine/test_studio.R", wl, fixed = TRUE)) == 1L && grepl("nohup bash -c 'MRGUI_GSMR_XMAT=\"$1\" MRGUI_CONFIG_DIR=\"$2\" OMP_NUM_THREADS=1 \"$RBIN\"", wf, fixed = TRUE)
  waits <- grepl("until [[ -f \"$RUNNER_TEMP/engine-tests.exit\" ]]; do\n            if ! kill -0 \"$(cat \"$RUNNER_TEMP/engine-tests.pid\")\" 2>/dev/null; then", wf, fixed = TRUE) && grepl("[[ \"$CODE\" == 0 && -n \"$SUMMARY\" ]] || exit 1", wf, fixed = TRUE) &&
    grepl("[[ \"$SUMMARY\" == \"$LINES passed, 0 failed\" ]]", wf, fixed = TRUE) && grepl("timeout-minutes: 100\n", wf, fixed = TRUE) &&
    grepl("echo $? > \"$RUNNER_TEMP/engine-tests.exit.tmp\" && mv \"$RUNNER_TEMP/engine-tests.exit.tmp\" \"$RUNNER_TEMP/engine-tests.exit\"' _ \"$XM\" \"$CFG\" < /dev/null > /dev/null 2>&1 &\n", wf, fixed = TRUE) &&
    grepl("echo $! > \"$RUNNER_TEMP/engine-tests.pid\"", wf, fixed = TRUE) && grepl("the engine tests stopped without a result", wf, fixed = TRUE) &&
    grepl("CODE=\"$(tr -d '\\r\\n' < \"$RUNNER_TEMP/engine-tests.exit\")\"", wf, fixed = TRUE) && grepl("SUMMARY=\"$(tr -d '\\r' < \"$RUNNER_TEMP/engine-tests.log\" | grep -E", wf, fixed = TRUE) &&
    grepl("if pgrep -f \"MR Studio.app/.*bin/exec/R\" >/dev/null; then", wf, fixed = TRUE) && !grepl("pgrep -f \"bin/exec/R\"", wf, fixed = TRUE) &&
    grepl("Where-Object { $_.Path -like \"$($exe.DirectoryName)*\" }", wf, fixed = TRUE) && grepl("export CARGO_BUILD_JOBS=$(( NCPU > 1 ? NCPU - 1 : 1 ))", wf, fixed = TRUE) && grepl("            always_copy: true\n", wf, fixed = TRUE)
  cache <- !grepl("cache-downloads:", wf, fixed = TRUE) && grepl("- uses: Swatinem/rust-cache@v2\n        with:\n          workspaces: prototype/shell -> target\n", wf, fixed = TRUE) &&
    grepl("        run: |\n          rm -rf target/release/bundle\n", wf, fixed = TRUE) && !grepl("cache-environment", wf, fixed = TRUE)
  expect("Round 119 I-176: the engine tests start in the background once the runtime and BUILD_INFO.json are final, run whole beside the contract tests and the installer build, and a later step waits and fails the build on any failure or unfinished run; compiled crates are cached (package downloads are not: I-187), the environment is solved fresh and the bundle folder is emptied before building",
    order && runs && waits && cache)
})
# Round 119 (I-180): build-77 failed on both Macs and the smoke test failed everywhere. gfortran and gfortran_osx-* are built only from
# their recipe files (symlinks and activation scripts; the compiler itself comes from gfortran_impl with its GCC source), so their recipe
# folder is their whole source and they are not missing. A comment with an apostrophe inside a single-quoted PowerShell block broke the
# bash script of the smoke test; every bash run block of the workflows is now checked with bash -n.
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); ci <- file.path(rd, "prototype", "ci")
  py <- Sys.which(c("python3", "python")); py <- py[nzchar(py)][1]; coll <- FALSE
  if (!is.na(py)) {
    w <- tempfile("cs180_"); f <- tempfile(fileext = ".py")
    writeLines(c(
      "import json, pathlib, subprocess, sys, tarfile",
      "w = pathlib.Path(sys.argv[1]); ci = sys.argv[2]; sys.path.insert(0, ci); import collect_sources as c",
      "def rec(name, files):",
      "    d = w / 'pkgs' / name / 'info' / 'recipe'",
      "    for k, v in files.items(): (d / k).parent.mkdir(parents=True, exist_ok=True); (d / k).write_text(v)",
      "    return d",
      "ok = [c.recipe_only(rec('w-1-0', {'meta.yaml': 'package:\\n  name: w\\nbuild:\\n  number: 0\\n', 'parent/meta.yaml': 'package:\\n  name: wp\\noutputs:\\n  - name: w\\n', 'install_symlink.sh': 'ln -s a b\\n'})),",
      "      not c.recipe_only(rec('p-1-0', {'meta.yaml': 'package:\\n  name: p\\n', 'parent/meta.yaml': 'package:\\n  name: pp\\nsource:\\n  url: https://x.org/p.tgz\\n'})),",
      "      not c.recipe_only(rec('q-1-0', {'meta.yaml': 'package:\\n  name: q\\nsource:  # [osx]\\n  path: ../src\\n'})),",
      "      not c.recipe_only(rec('r-1-0', {'rendered_recipe.yaml': 'recipe:\\n  package:\\n    name: r\\nfinalized_sources:\\n- path: src\\n'})),",
      "      c.recipe_only(rec('t-1-0', {'rendered_recipe.yaml': 'recipe:\\n  package:\\n    name: t\\nfinalized_sources: []\\n'})),",
      "      not c.recipe_only(rec('s-1-0', {'build.sh': 'make\\n'}))]",
      "(w / 'rt' / 'conda-meta').mkdir(parents=True); (w / 'rt' / 'lib').mkdir(); (w / 'rt' / 'lib' / 'x.so').write_text('x')",
      "(w / 'rt' / 'conda-meta' / 'w.json').write_text(json.dumps({'name': 'w', 'version': '1', 'fn': 'w-1-0.conda', 'license': 'GPL-3.0-or-later', 'files': ['lib/x.so']}))",
      "pl = w / 'pl'; (pl / 'plink-ng-x' / '1.9').mkdir(parents=True); (pl / 'plink-ng-x' / '1.9' / 'p.c').write_text('x')",
      "with tarfile.open(w / 'plink.tgz', 'w:gz') as t: t.add(pl / 'plink-ng-x', arcname='plink-ng-x')",
      "out = w / 'o.tar.gz'",
      "r = subprocess.run([sys.executable, '-I', ci + '/collect_sources.py', '--runtime', str(w / 'rt'), '--pkgs', str(w / 'pkgs'), '--system', 't', '--out', str(out), '--plink-url', (w / 'plink.tgz').as_uri()], capture_output=True, text=True)",
      "names = tarfile.open(out).getnames() if out.exists() else []",
      "ok += [r.returncode == 0, 'MR-Studio-sources-t/conda/w-1/recipe/install_symlink.sh' in names, 'MR-Studio-sources-t/MISSING.txt' not in names, 'w-1: built only from its recipe files, which are included' in r.stdout]",
      "(w / 'rt' / 'conda-meta' / 'q.json').write_text(json.dumps({'name': 'q', 'version': '1', 'fn': 'q-1-0.conda', 'license': 'GPL-2.0', 'files': ['lib/x.so']}))",
      "r = subprocess.run([sys.executable, '-I', ci + '/collect_sources.py', '--runtime', str(w / 'rt'), '--pkgs', str(w / 'pkgs'), '--system', 't', '--out', str(out), '--dry-run'], capture_output=True, text=True)",
      "ok += [r.returncode == 1, 'q-1: no source in its recipe' in r.stdout]",
      "print(' '.join(str(x) for x in ok))"), f)
    o <- suppressWarnings(system2(py, c("-I", shQuote(f), shQuote(w), shQuote(ci)), stdout = TRUE, stderr = FALSE))
    coll <- identical(o, paste(rep("True", 12), collapse = " "))
    unlink(c(w, f), recursive = TRUE); unlink(file.path(ci, "__pycache__"), recursive = TRUE)
  }
  run_blocks <- function(wl) {
    out <- list(); i <- 1L
    while (i <= length(wl)) {
      m <- regmatches(wl[i], regexec("^( *)(- )?run: *(.*)$", wl[i]))[[1]]
      if (length(m)) {
        ind <- nchar(m[2]) + nchar(m[3]); st <- max(which(grepl("^ *- ", wl[seq_len(i)]))); sh <- grep("^ *shell: *", wl[st:i], value = TRUE)
        if (m[4] %in% c("|", ">")) {
          j <- i + 1L; body <- character()
          while (j <= length(wl) && (!nzchar(trimws(wl[j])) || (nchar(wl[j]) - nchar(sub("^ +", "", wl[j]))) > ind)) { body <- c(body, wl[j]); j <- j + 1L }
          txt <- sub(paste0("^ {0,", ind + 2L, "}"), "", body)
        } else { txt <- m[4]; j <- i + 1L }
        if (!length(sh) || grepl("bash", sh[1])) out[[length(out) + 1L]] <- list(line = i, text = gsub("\\$\\{\\{[^}]*\\}\\}", "X", txt))
        i <- j
      } else i <- i + 1L
    }
    out
  }
  bash_bad <- function(blocks) {
    bad <- integer()
    for (b in blocks) {
      tf <- tempfile(fileext = ".sh"); writeBin(charToRaw(paste0(paste(b$text, collapse = "\n"), "\n")), tf)
      r <- suppressWarnings(system2(bash, c("-n", shQuote(normalizePath(tf, winslash = "/"))), stdout = TRUE, stderr = TRUE)); unlink(tf)
      if (!is.null(attr(r, "status"))) bad <- c(bad, b$line)
    }
    bad
  }
  # Round 119 (I-182): bash by its full path, checked to answer. On Windows a bare "bash" is looked up in System32 before PATH, where the
  # runner has the WSL launcher (no Linux installed), so every block failed there; Git for Windows' bash is the one the workflow uses
  cand <- c(if (.Platform$OS.type == "windows") file.path(Sys.getenv(c("ProgramFiles", "ProgramW6432")), "Git", "usr", "bin", "bash.exe"), unname(Sys.which("bash")))
  cand <- unique(cand[nzchar(cand) & file.exists(cand) & !grepl("[/\\\\]system32[/\\\\]", cand, ignore.case = TRUE)]); bash <- ""
  for (b in cand) if (identical(suppressWarnings(tryCatch(system2(b, c("-c", shQuote("echo ok")), stdout = TRUE, stderr = FALSE), error = function(e) "")), "ok")) { bash <- b; break }
  have_bash <- nzchar(bash); syn <- FALSE; nb <- 0L
  if (have_bash) {
    blocks <- unlist(lapply(Sys.glob(file.path(rd, ".github", "workflows", "*.yml")), function(p) run_blocks(readLines(p, warn = FALSE))), recursive = FALSE); nb <- length(blocks)
    broken <- c("jobs:", "  b:", "    steps:", "      - name: x", "        run: |", "          powershell -Command '", "            # the app's engine", "            if (1) { exit 1 }'", "      - name: y", "        shell: python", "        run: print('a')")
    bb <- bash_bad(blocks); syn <- nb >= 20L && !length(bb) && identical(bash_bad(run_blocks(broken)), 5L) && length(run_blocks(broken)) == 1L
    if (!syn) message("I-180 detail: bash ", bash, " | blocks ", nb, " | failing lines ", paste(utils::head(bb, 5), collapse = " "))
  } else { syn <- !identical(Sys.getenv("GITHUB_ACTIONS"), "true"); if (!syn) message("I-180 detail: no working bash among ", paste(cand, collapse = "; ")) }
  if (!isTRUE(coll)) message("I-180 detail: collector checks gave ", if (exists("o", inherits = FALSE)) paste(o, collapse = " ") else "no python")
  expect("Round 119 I-180: packages built only from their recipe files (gfortran) are covered by their recipe, a recipe that names a source it cannot give stays missing, and every bash run block of the workflows parses (a stray apostrophe in a quoted PowerShell block is caught)",
    isTRUE(coll) && isTRUE(syn))
})
# Round 119 (I-181): build-78. MKL (the Windows BLAS, threading through TBB) gets one thread in every script process, so a run and its
# replay sum in the same order under any load; the checksummed data files keep their bytes on a Windows checkout; no test needs a
# package the runtime lacks (xml2); the CAUSE checkout uses the same action version as the others.
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); sc <- paste(readLines(file.path(rd, "contracts", "r", "script.R"), warn = FALSE), collapse = "\n")
  wf <- paste(readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  ga <- readLines(file.path(rd, ".gitattributes"), warn = FALSE); ts <- readLines(file.path(args_dir, "test_studio.R"), warn = FALSE)
  pd <- tempfile("p181-"); dir.create(file.path(pd, "02_scripts"), recursive = TRUE); dir.create(file.path(pd, "03_console"))
  writeLines("cat('MKL=', Sys.getenv('MKL_NUM_THREADS'), ' LAYER=', Sys.getenv('MKL_THREADING_LAYER'), ' CBWR=', Sys.getenv('MKL_CBWR'), ' OMP=', Sys.getenv('OMP_NUM_THREADS'), '\\n', sep = '')", file.path(pd, "02_scripts", "00_run_all.R"))
  old <- Sys.getenv("MKL_NUM_THREADS", unset = NA); Sys.setenv(MKL_NUM_THREADS = "4")
  o <- tryCatch(run_in_dir(pd, run_pair_script(pd)), error = function(e) NULL)
  after <- Sys.getenv("MKL_NUM_THREADS"); if (is.na(old)) Sys.unsetenv("MKL_NUM_THREADS") else Sys.setenv(MKL_NUM_THREADS = old); unlink(pd, recursive = TRUE)
  child <- !is.null(o) && any(grepl("MKL=1 LAYER=SEQUENTIAL CBWR=COMPATIBLE OMP=1", o$console, fixed = TRUE)) && identical(after, "4")
  stat <- grepl("OPENBLAS_NUM_THREADS = \"1\", MKL_NUM_THREADS = \"1\", MKL_THREADING_LAYER = \"SEQUENTIAL\", MKL_CBWR = \"COMPATIBLE\")", sc, fixed = TRUE) && grepl("Sys.setenv(OMP_NUM_THREADS = \"1\", OPENBLAS_NUM_THREADS = \"1\", MKL_NUM_THREADS = \"1\", MKL_THREADING_LAYER = \"SEQUENTIAL\", MKL_CBWR = \"COMPATIBLE\", RHOME = R.home())", sc, fixed = TRUE) &&
    grepl("echo \"MKL_NUM_THREADS=1\" >> \"$GITHUB_ENV\"\n          echo \"MKL_THREADING_LAYER=SEQUENTIAL\" >> \"$GITHUB_ENV\"\n          echo \"MKL_CBWR=COMPATIBLE\" >> \"$GITHUB_ENV\"", wf, fixed = TRUE) &&
    all(vapply(c(".env(\"MKL_THREADING_LAYER\", \"SEQUENTIAL\")", ".env(\"MKL_CBWR\", \"COMPATIBLE\")"), grepl, TRUE, paste(readLines(file.path(rd, "prototype", "shell", "src", "engine.rs"), warn = FALSE), collapse = "\n"), fixed = TRUE)) && identical(unname(lab_engine_cmd("/x", r_home = "/r")$env[c("MKL_THREADING_LAYER", "MKL_CBWR")]), c("SEQUENTIAL", "COMPATIBLE")) && "prototype/engine/data/** -text" %in% ga && !grepl("actions/checkout@v[0-6]\\b", wf) &&
    !any(grepl("xml2::", ts, fixed = TRUE) & !grepl("grepl(\"xml2::", ts, fixed = TRUE)) && any(grepl("writeLines(\"x\", ro132); Sys.setenv(MRGUI_CONFIG_DIR = file.path(ro132, \"cfg\"))", ts, fixed = TRUE))
  expect("Round 119 I-181: script processes get one MKL thread (the Windows BLAS threads through TBB, which OMP_NUM_THREADS does not limit) and the caller's setting is restored; the CI sets it too; checksummed data files are kept byte for byte on Windows; no test needs xml2, which the runtime lacks",
    isTRUE(child) && isTRUE(stat))
})
# Round 119 (I-182): build-79. A root written one way and paths written the other way (on Windows RUNNER~1 against runneradmin, here a
# link to the folder) are both made relative; an absolute path never gets the current drive put before it.
local({
  td <- tempfile("r182-"); dir.create(td); ln <- paste0(td, "-link"); made <- isTRUE(file.symlink(td, ln)) || (.Platform$OS.type == "windows" && isTRUE(Sys.junction(td, ln)))
  real <- normalizePath(td, winslash = "/"); x <- list(list(data = list(s = c(paste0(real, "/03_pairs/a.R"), paste0(ln, "/03_pairs/b.R"), "/elsewhere/c.R"))))
  y <- .fig_rel(x, ln); z <- .fig_rel(x, real); unlink(c(ln, td), recursive = TRUE)
  expect("Round 119 I-182: a study root given through a link (or a Windows short name) and paths written in its full form are both made relative; an absolute file address keeps its form; the replay log names the CPU",
    made && identical(y[[1]]$data$s, c("03_pairs/a.R", "03_pairs/b.R", "/elsewhere/c.R")) && identical(z[[1]]$data$s[1], "03_pairs/a.R") &&
      identical(.file_url("/x y/z.html"), "file:///x%20y/z.html") && identical(.file_url("D:\\a b\\c.html"), "file:///D:/a%20b/c.html") &&
      any(grepl("message(\"cpu: \", if (is.na(cpu) || !nzchar(cpu)) \"not reported\" else cpu, \" | BLAS: \"", readLines(file.path(args_dir, "test_studio.R"), warn = FALSE), fixed = TRUE)))
})
# Round 119 (I-182): build-79 Intel. Two GNU sources were lost when the main server failed and the GNU mirror network sent the runner to
# a mirror without the files; three full GNU mirrors are now tried after them (checksum still required) and every failed address is printed.
local({
  ci <- file.path(normalizePath(file.path(args_dir, "..", "..")), "prototype", "ci"); src <- paste(readLines(file.path(ci, "collect_sources.py"), warn = FALSE), collapse = "\n")
  py <- Sys.which(c("python3", "python")); py <- py[nzchar(py)][1]; alt <- FALSE
  if (!is.na(py)) {
    f <- tempfile(fileext = ".py")
    writeLines(c("import sys; sys.path.insert(0, sys.argv[1]); import collect_sources as c",
      "a = c.gnu_alternatives(['https://ftp.gnu.org/pub/gnu/gettext/gettext-1.0.tar.xz', 'https://x.org/g.tgz'])",
      "b = c.gnu_alternatives(['http://ftp.gnu.org/gnu/libiconv/libiconv-1.18.tar.gz'])",
      "ok = [a[:2] == ['https://ftp.gnu.org/pub/gnu/gettext/gettext-1.0.tar.xz', 'https://x.org/g.tgz'], a[2] == 'https://ftpmirror.gnu.org/gnu/gettext/gettext-1.0.tar.xz',",
      "      a[3:] == [m + 'gettext/gettext-1.0.tar.xz' for m in c.GNU_MIRRORS], len(c.GNU_MIRRORS) == 3, b[-1] == c.GNU_MIRRORS[-1] + 'libiconv/libiconv-1.18.tar.gz',",
      "      c.gnu_alternatives(['https://cran.r-project.org/src/contrib/x.tar.gz']) == ['https://cran.r-project.org/src/contrib/x.tar.gz'], len(set(a)) == len(a),",
      "      len(c.gnu_alternatives(['https://ftpmirror.gnu.org/readline/readline-8.3.tar.gz'])) == 5, len(c.gnu_alternatives(['https://mirrors.ocf.berkeley.edu/gnu/gcc/gcc-16.2.0/gcc-16.2.0.tar.gz'])) == 4]",
      "print(' '.join(str(x) for x in ok))"), f)
    o <- suppressWarnings(system2(py, c("-I", shQuote(f), shQuote(ci)), stdout = TRUE, stderr = FALSE)); unlink(f); unlink(file.path(ci, "__pycache__"), recursive = TRUE)
    alt <- identical(o, paste(rep("True", 9), collapse = " "))
  } else alt <- !identical(Sys.getenv("GITHUB_ACTIONS"), "true")
  expect("Round 119 I-182: a GNU source is also tried on the GNU mirror network and three full GNU mirrors (checksum still required), and the failed addresses are printed when a source stays missing",
    isTRUE(alt) && grepl("urls = gnu_alternatives(cran_current_first(s[\"urls\"]))", src, fixed = TRUE) && grepl("res = fetch(u, dest, tries=1, deadline=300 if own else 120, timeout=quick, errors=errors, info=info)", src, fixed = TRUE) && !grepl("quiet=u != urls[-1]", src, fixed = TRUE))
})
# Round 119 (I-183 to I-211): build-80 log review. Each finding fixed at its cause; these tests check the fixes.
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); rdl <- function(...) paste(readLines(file.path(rd, ...), warn = FALSE), collapse = "\n")
  # I-189: the token scan searches bytes, so a token inside a binary file (invalid UTF-8, NUL bytes) is found; a clean folder is not flagged
  if (!exists("tok_ok")) assign("tok_ok", strrep("Ab1x", 12), envir = globalenv())   # a quick run of this block alone: a stand-in token
  d1 <- tempfile("tok189-"); dir.create(d1); writeBin(c(as.raw(c(0xff, 0xfe, 0x00, 0x01)), charToRaw(substr(tok_ok, 1, 40)), as.raw(c(0xff, 0x00))), file.path(d1, "x.sqlite"))
  d2 <- tempfile("tok189-"); dir.create(d2); writeBin(as.raw(c(0xff, 0xfe, 0x00, 0x41)), file.path(d2, "y.parquet"))
  if (!exists("scan_for_token")) eval(parse(text = grep("^scan_for_token <- ", readLines(file.path(args_dir, "test_studio.R"), warn = FALSE), value = TRUE)), globalenv())
  found <- withCallingHandlers(scan_for_token(d1), warning = function(w) invokeRestart("muffleWarning")); clean <- scan_for_token(d2); unlink(c(d1, d2), recursive = TRUE)
  expect("Round 119 I-189: the token scan finds a token inside a binary file (invalid UTF-8 and NUL bytes, as in sqlite and parquet files) and does not flag a clean one",
    isTRUE(found) && identical(clean, FALSE))
})
local({
  # I-201: the memory guard stops a background R process and writes why, on every system (the Round 66 test forks, so it is Unix-only;
  # this one uses a separate R process, which on Windows goes through tasklist and pskill)
  pf <- tempfile("pid201-"); code <- sprintf("writeLines(as.character(Sys.getpid()), %s); Sys.sleep(300)", deparse(normalizePath(pf, winslash = "/", mustWork = FALSE)))
  rscript_background(c("--vanilla", "-e", shQuote(code)))
  for (w in 1:240) { if (file.exists(pf) && length(readLines(pf, warn = FALSE))) break; Sys.sleep(0.5) }
  pid <- suppressWarnings(as.integer(readLines(pf, warn = FALSE)[1]))
  alive <- function(p) if (.Platform$OS.type == "windows") any(grepl(paste0(" ", p, " "), suppressWarnings(system2("tasklist", c("/FI", shQuote(paste("PID eq", p))), stdout = TRUE)), fixed = TRUE)) else isTRUE(tools::pskill(p, 0L))
  ok <- FALSE; st <- list()
  if (!is.na(pid) && alive(pid)) {
    sf <- tempfile(fileext = ".json"); writeLines('{"state":"running"}', sf); old <- Sys.getenv("MRSTUDIO_GUARD_FLOOR"); Sys.setenv(MRSTUDIO_GUARD_FLOOR = "2")
    mem_guard_start(pid, sf, every = 1, engine = args_dir, log = tempfile(fileext = ".log")); if (nzchar(old)) Sys.setenv(MRSTUDIO_GUARD_FLOOR = old) else Sys.unsetenv("MRSTUDIO_GUARD_FLOOR")
    for (w in 1:240) { st <- tryCatch(jsonlite::fromJSON(sf), error = function(e) list()); if (identical(st$state, "stopped")) break; Sys.sleep(0.5) }
    for (w in 1:60) { if (!alive(pid)) break; Sys.sleep(0.5) }
    ok <- identical(st$state, "stopped") && grepl("Stopped to protect the computer", st$msg %||% "") && !alive(pid)
    if (alive(pid)) tools::pskill(pid)
  }
  unlink(pf)
  expect("Round 119 I-201: the memory guard stops a separate R process and writes why when free memory falls below its floor, on every system (Windows included)", ok)
})
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); rdl <- function(...) paste(readLines(file.path(rd, ...), warn = FALSE), collapse = "\n")
  sc <- rdl("prototype", "engine", "studio_core.R"); rc <- rdl("prototype", "engine", "report_core.R"); mc <- rdl("prototype", "engine", "mediation_core.R")
  oc <- rdl("prototype", "engine", "opengwas_core.R"); vc <- rdl("prototype", "engine", "mv_core.R"); ts <- rdl("prototype", "engine", "test_studio.R")
  # I-191: the generated mediation script looks for the weighted median table where one() reads it (03_pairs/<pair>/04_tables, from the study folder)
  gl <- regmatches(mc, regexpr("aw <- if \\(file[.]exists\\([^\n]*?\\)\\)\\)", mc)); gx <- sub("^aw <- if \\(", "", sub("\\)$", "", gsub("\\\\\"", "\"", gl)))
  td191 <- tempfile("med191-"); dir.create(file.path(td191, "03_pairs", "P2", "04_tables"), recursive = TRUE); writeLines("x", file.path(td191, "03_pairs", "P2", "04_tables", "wm_estimates.csv"))
  o191 <- setwd(td191); wm_found <- tryCatch(isTRUE(eval(parse(text = gx), list(m = list(xm = "P2")))), error = function(e) FALSE); setwd(o191); unlink(td191, recursive = TRUE)
  # I-196: the bandwidth is given, so no warning, and the density is exactly the one drawn before
  set.seed(196); x <- rnorm(30); w <- runif(30); w <- w / sum(w)
  wn <- 0L; d_new <- withCallingHandlers(stats::density(x, weights = w, bw = stats::bw.nrd0(x)), warning = function(e) { wn <<- wn + 1L; invokeRestart("muffleWarning") })
  d_old <- suppressWarnings(stats::density(x, weights = w))
  # I-197: only the eaf warning is muffled
  e1 <- tryCatch(.no_eaf_warning({ warning("The following columns are not present but are helpful for harmonisation\n", "eaf", collapse = "\n"); 7 }), warning = function(w) "leaked")
  e2 <- c(tryCatch(.no_eaf_warning({ warning("something else"); 7 }), warning = function(w) "shown"),
    tryCatch(.no_eaf_warning({ warning("The following columns are not present but are helpful for harmonisation\n", c("eaf", "samplesize"), collapse = "\n"); 7 }), warning = function(w) "shown"),
    tryCatch(.no_eaf_warning({ warning("eaf column is not numeric. Coercing..."); 7 }), warning = function(w) "shown"))
  expect("Round 119 I-190 to I-200: namespace load warnings kept out of the diagnostics, the mediation script skips a weighted median that did not run, a pair without a SNP ledger is skipped quietly, a non-numeric sample size reads unknown, the analysis plan ends with a newline, the density panels and weights give no warnings with the same figures, only the eaf warning is muffled, and the comparison study closes its read connection",
    grepl("suppressWarnings(requireNamespace(p, quietly = TRUE))", sc, fixed = TRUE) &&
    wm_found && grepl("aw <- if (file.exists(file.path(\\\"03_pairs\\\", m$xm, \\\"04_tables\\\", \\\"wm_estimates.csv\\\"))) tryCatch(one(", mc, fixed = TRUE) &&
    grepl("fl <- snp_flow(cx$ledger, nrow(cx$kept)); if (is.null(fl)) return(NULL); data.frame(", rc, fixed = TRUE) &&
    grepl("nv <- suppressWarnings(as.numeric(r$facts$n %||% NA)); if (length(nv) == 1L && is.finite(nv)) format(nv, big.mark = \",\") else \"unknown\"", sc, fixed = TRUE) &&
    grepl("atomic_write_text(file.path(h$dir, md), paste0(paste(ln, collapse = \"\\n\"), \"\\n\"))", rc, fixed = TRUE) &&
    grepl("xd <- suppressMessages(cowplot::axis_canvas(", rc, fixed = TRUE) && grepl("yd <- suppressMessages(cowplot::axis_canvas(", rc, fixed = TRUE) &&
    wn == 0L && identical(d_new$y, d_old$y) && grepl("weights = w / sum(w), bw = stats::bw.nrd0(lf$wr[ok]))", rc, fixed = TRUE) &&
    identical(e1, 7) && identical(e2, rep("shown", 3)) && !grepl("suppressMessages(TwoSampleMR::format_data(", paste(sc, vc), fixed = TRUE) &&
    grepl("flags = RSQLite::SQLITE_RO)\n  on.exit(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con), add = TRUE)", oc, fixed = TRUE))
  # I-203: the MR-RAPS solver text is caught; the adapter version is raised because the script changed
  ad <- rdl("contracts", "r", "adapters", "reference_adapters_v11.R")
  # the Round 10 data of the contract tests: with the Tukey loss one starting point of the solver meets a singular matrix
  set.seed(77); k10 <- 14; bx10 <- runif(k10, 0.04, 0.12); sx10 <- runif(k10, 0.005, 0.01); sy10 <- runif(k10, 0.008, 0.015)
  by10 <- 0.3 * bx10 + rnorm(k10, 0, sy10); by10[c(3, 9)] <- by10[c(3, 9)] + 0.06
  in10 <- list(kind = "pair_iv", data = data.frame(variant_id = sprintf("rs%d", seq_len(k10)), ea = "A", oa = "G", beta_x = bx10, se_x = sx10, eaf_x = 0.3,
    beta_y = by10, se_y = sy10, eaf_y = 0.3, p_x = 1e-9, p_y = 0.5, n_x = 1e5, n_y = 1e5, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE),
    exposure_id = "x", outcome_id = "y", outcome_scale = "beta")
  pr <- resolve_params(ADAPTER_RAPS_V11, list(loss = "tukey"))
  old_text <- { set.seed(123456L); utils::capture.output(invisible(suppressWarnings(mr.raps::mr.raps(data.frame(beta.exposure = bx10, beta.outcome = by10, se.exposure = sx10, se.outcome = sy10),
    diagnostics = FALSE, over.dispersion = identical(pr$raps_dispersion, "balanced"), loss.function = "tukey", shrinkage = FALSE)))) }
  out <- utils::capture.output(rr <- ADAPTER_RAPS_V11$run(in10, pr, list(seed = 123456L)), type = "output")
  expect("Round 119 I-203: MR-RAPS runs without the solver's printed text (a skipped starting point becomes one note in the script), and its adapter version is 1.1.1 so saved results are not reused",
    identical(ADAPTER_RAPS_V11$adapter_version, "1.1.1") && any(grepl("diagonal element is zero", old_text, fixed = TRUE)) && length(out) == 0L &&
      is.finite(rr$estimates$estimate) && is.finite(rr$estimates$se) && rr$estimates$se > 0 && "raps_solver_start_skipped" %in% rr$diagnostics$name &&
      grepl("so <- utils::capture.output(fit <- suppressWarnings(mr.raps::mr.raps(", ad, fixed = TRUE) && grepl("\"solver_text <- utils::capture.output(fit <- suppressWarnings(mr.raps::mr.raps(\",", ad, fixed = TRUE) &&
      grepl("met a singular matrix and was skipped", ad, fixed = TRUE))
  # I-198, I-199, I-204, I-205: test log hygiene
  expect("Round 119 I-198, I-199, I-204, I-205: the test log has no stray printed values, no open connection warning, no pax warning, and names the processor and BLAS on every system",
    grepl("local({ he <- studio_new(\"Empty report\"); on.exit(DBI::dbDisconnect(he$con));", ts, fixed = TRUE) && grepl("invisible(imp19(\"out_full.csv\"", ts, fixed = TRUE) &&
      grepl("invisible(file.copy(pd_v, dirname(pd_alt), recursive = TRUE))", ts, fixed = TRUE) && grepl("invisible(ui_state_set(h19$con, \"sens\", list()))", ts, fixed = TRUE) &&
      grepl("suppressWarnings(utils::untar(out, list = TRUE, tar = \"internal\"))", ts, fixed = TRUE) && grepl("machdep.cpu.brand_string", ts, fixed = TRUE) && grepl("\"^libblas-.*[.]json$\"", ts, fixed = TRUE))
})
local({
  rd <- normalizePath(file.path(args_dir, "..", "..")); ci <- file.path(rd, "prototype", "ci"); src <- paste(readLines(file.path(ci, "collect_sources.py"), warn = FALSE), collapse = "\n")
  wf <- paste(readLines(file.path(rd, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  py <- Sys.which(c("python3", "python")); py <- py[nzchar(py)][1]; beh <- FALSE
  if (!is.na(py)) {
    w <- tempfile("cs183_"); dir.create(w); f <- tempfile(fileext = ".py")
    writeLines(c("import http.server, io, contextlib, pathlib, sys, threading; sys.path.insert(0, sys.argv[2]); import collect_sources as c",
      "w = pathlib.Path(sys.argv[1]); (w / 'f.tgz').write_bytes(b'abc')",
      "h = http.server.ThreadingHTTPServer(('127.0.0.1', 0), lambda *a, **k: http.server.SimpleHTTPRequestHandler(*a, directory=str(w), **k))",
      "h.RequestHandlerClass.log_message = lambda *a: None; threading.Thread(target=h.serve_forever, daemon=True).start(); base = f'http://127.0.0.1:{h.server_port}'",
      "errs = []; buf = io.StringIO()",
      "with contextlib.redirect_stdout(buf):",
      "    r1 = c.fetch(base + '/f.tgz', w / 'o1', timeout=20, errors=errs); r2 = c.fetch(base + '/gone.tgz', w / 'o2', tries=1, timeout=20, errors=errs)",
      "u = ['https://cran.r-project.org/src/contrib/Archive/abind/abind_1.4-8.tar.gz', 'https://cran.r-project.org/src/contrib/abind_1.4-8.tar.gz', 'https://x.org/y.tgz']",
      "ok = [r1 == 'checked', r2 is None, len(errs) == 1 and 'gone.tgz' in errs[0] and '404' in errs[0], buf.getvalue() == '',",
      "      c.cran_current_first(u) == [u[1], u[2], u[0]], c.cran_current_first(u[2:]) == u[2:]]",
      "import hashlib; good = hashlib.sha256(b'abc').hexdigest(); hits = {'n': 0}",
      "class H(http.server.BaseHTTPRequestHandler):",
      "    def log_message(self, *a): pass",
      "    def do_GET(self):",
      "        if self.path == '/flaky.tgz':",
      "            hits['n'] += 1",
      "            if hits['n'] == 1: self.send_error(503); return",
      "            body = b'abc'",
      "        elif self.path == '/other.tgz': body = b'xyz'",
      "        else: self.send_error(404); return",
      "        self.send_response(200); self.send_header('Content-Type', 'application/x-gzip'); self.send_header('Content-Length', str(len(body))); self.end_headers(); self.wfile.write(body)",
      "h2 = http.server.ThreadingHTTPServer(('127.0.0.1', 0), H); threading.Thread(target=h2.serve_forever, daemon=True).start(); b2 = f'http://127.0.0.1:{h2.server_port}'",
      "with contextlib.redirect_stdout(buf):",
      "    u1, g1, e1 = c.fetch_source({'urls': [b2 + '/gone.tgz', b2 + '/other.tgz', b2 + '/flaky.tgz'], 'sha256': good, 'md5': None}, w / 'o3', quick=5)",
      "ok += [u1 == b2 + '/flaky.tgz', g1 == good, hits['n'] == 2, sum('other.tgz' in x for x in e1) == 1, any('checksum differs' in x and 'application/x-gzip' in x for x in e1),",
      "       any('flaky.tgz' in x and '503' in x for x in e1), buf.getvalue() == '']",
      "h2.shutdown(); h.shutdown(); print(' '.join(str(x) for x in ok))"), f)
    o <- suppressWarnings(system2(py, c("-I", shQuote(f), shQuote(w), shQuote(ci)), stdout = TRUE, stderr = FALSE)); unlink(c(w, f), recursive = TRUE); unlink(file.path(ci, "__pycache__"), recursive = TRUE)
    beh <- identical(o, paste(rep("True", 13), collapse = " "))
  } else beh <- !identical(Sys.getenv("GITHUB_ACTIONS"), "true")
  at <- function(s) regexpr(s, wf, fixed = TRUE)[1]
  ord <- at("- name: Bundle PLINK 1.9") < at("- name: Record the build number") && at("- name: Record the build number") < at("- name: Start the screen logic and server tests") &&
    at("- name: Start the screen logic and server tests") < at("- name: Collect the corresponding source of the GPL and LGPL components") && at("- name: Collect the corresponding source of the GPL and LGPL components") < at("- name: Contract tests with the moved runtime")
  expect("Round 119 I-183 to I-188: each address gets one quick try before the patient retry, the current CRAN link comes before the Archive link, a complete file with another checksum is not fetched again, failed addresses are printed only when a source stays missing, a package with several sources says which, and the engine tests start before the source archive is collected",
    isTRUE(beh) && ord && grepl("for patient in (False, True):", src, fixed = TRUE) && grepl("if res == \"checked\":\n                        break", src, fixed = TRUE) &&
      grepl("label = f\"{tag} (source {k + 1})\" if tag in multi else tag", src, fixed = TRUE) && grepl("for e in errs:\n                        print(f\"  download failed: {e}\", flush=True)", src, fixed = TRUE))
  expect("Round 119 I-207, I-215: on macOS only the Fortran wrapper of the runtime's own compiler is added, with every package frozen and a check that none changed, and Makeconf points at that compiler's library folder",
    !grepl("fortran-compiler\n", wf, fixed = TRUE) && !grepl("c-compiler cxx-compiler", wf, fixed = TRUE) && grepl("micromamba install -y -p \"$RT\" -c conda-forge --freeze-installed \"gfortran_osx-$A=$GV\"", wf, fixed = TRUE) &&
      grepl("CHANGED=\"$(comm -23 \"$RUNNER_TEMP/meta_before.txt\" \"$RUNNER_TEMP/meta_after.txt\")\"", wf, fixed = TRUE) && grepl("if [[ -n \"$CHANGED\" ]]; then echo \"the compiler install changed packages of the runtime:\"; echo \"$CHANGED\"; exit 1; fi", wf, fixed = TRUE) &&
      grepl("GD=\"$(ls -d \"$RT\"/lib/gcc/*-apple-darwin*/\"$GV\" 2>/dev/null | head -n 1 || true)\"", wf, fixed = TRUE))
  expect("Round 119 I-187, I-202, I-206, I-211: no download cache that never fills, the Windows smoke output is printed, the MRCD build is not flooded with Eigen warnings, and pip does not announce new releases",
    !grepl("cache-downloads:", wf, fixed = TRUE) && grepl("-RedirectStandardOutput $so -RedirectStandardError $se", wf, fixed = TRUE) && grepl("Get-Content $so, $se", wf, fixed = TRUE) &&
      grepl("\" += -Wno-ignored-attributes\")), mk)", wf, fixed = TRUE) && grepl("PIP_DISABLE_PIP_VERSION_CHECK=1 python -m pip install --quiet websockets", wf, fixed = TRUE))
})
local({
  # Round 119 (I-216): on 14 Dec 2026 20:08 a test clean-up (pkill -f "R --no-echo --no-restore --vanilla") also killed the installed
  # app's engine; nothing was logged, the next start truncated engine.log, and "Try to reconnect" only reloaded a page whose engine was gone.
  rd <- normalizePath(file.path(args_dir, "..", "..")); rdl <- function(...) paste(readLines(file.path(rd, ...), warn = FALSE), collapse = "\n")
  mn <- rdl("prototype", "shell", "src", "main.rs"); en <- rdl("prototype", "shell", "src", "engine.rs"); js <- rdl("prototype", "engine", "ui", "studio.js")
  expect("Round 119 I-216: the shell watches the engine, writes when and how it ended (exit code or signal) to engine.log, restarts it (at most 3 times in 10 minutes) and reopens the window; the log of the previous session is kept; the CI smoke test kills the engine and checks the restart",
    grepl("fn supervise(handle: AppHandle", mn, fixed = TRUE) && grepl("e.child.try_wait()", mn, fixed = TRUE) && grepl("engine ended while the app was open: {how}", mn, fixed = TRUE) &&
      grepl("const MAX_RESTARTS: usize = 3;", mn, fixed = TRUE) && grepl("if restarts.len() >= MAX_RESTARTS {", mn, fixed = TRUE) && grepl("QUITTING.store(true, Ordering::SeqCst);", mn, fixed = TRUE) &&
      grepl("engine::rotate_log(&log_path);", mn, fixed = TRUE) && grepl("engine stopped from outside: the shell logs how it ended and restarts it", mn, fixed = TRUE) &&
      grepl("let _ = e.child.kill(); }", mn, fixed = TRUE) && grepl(".append(true).open(log_path)", en, fixed = TRUE) && !grepl("File::create(log_path)", en, fixed = TRUE) &&
      grepl("15 => \"SIGTERM\"", en, fixed = TRUE) && grepl("if let Some(sig) = status.signal()", en, fixed = TRUE) && grepl("engine.previous.log", en, fixed = TRUE) &&
      grepl("MR Studio starts it again by itself and reopens this window when it is ready", js, fixed = TRUE) && !grepl("Close MR Studio and open it again to continue.", js, fixed = TRUE) && !grepl(">Try to reconnect<", js, fixed = TRUE))
})
local({
  # Round 119 (I-218): in the multivariable diagram "A1" sat on the fork of the instrument arrows; in mediation "direct" touched the
  # arrowhead of the short direct arrow. Measured on the figure spec as fig_svg draws it: a label is centred on its y (dominant-baseline
  # central), 0.6 x size wide per character and 0.9 x size high; a line is lwd wide; an arrowhead is 6 x lwd long and 3 x lwd to each side.
  # Every label keeps at least 1.5 units from every solid line and arrowhead.
  gap <- function(f, lab) {
    tx <- Filter(function(i) i$t == "text" && identical(i$s, lab), f$items)[[1]]; w <- 0.6 * tx$size * nchar(lab); x0 <- tx$x - tx$adj * w
    bx <- c(x0, x0 + w); by <- c(tx$y - 0.45 * tx$size, tx$y + 0.45 * tx$size)
    pts <- function(it) { n <- length(it$x); do.call(rbind, lapply(seq_len(n - 1L), function(k) { s <- seq(0, 1, length.out = 60); cbind(it$x[k] + s * (it$x[k + 1] - it$x[k]), it$y[k] + s * (it$y[k + 1] - it$y[k])) })) }
    d <- vapply(Filter(function(i) i$t == "line" && !isTRUE(i$dash), f$items), function(it) { p <- pts(it); n <- length(it$x)
      tip <- c(it$x[n], it$y[n]); head <- isTRUE(it$arrow) & sqrt((p[, 1] - tip[1])^2 + (p[, 2] - tip[2])^2) <= 6 * it$lwd
      dx <- pmax(bx[1] - p[, 1], 0, p[, 1] - bx[2]); dy <- pmax(by[1] - p[, 2], 0, p[, 2] - by[2]); min(sqrt(dx^2 + dy^2) - ifelse(head, 3 * it$lwd, it$lwd / 2)) }, 0)
    min(d) }
  fm <- design_fig(design_spec("multi", c("Body mass index", "Age at menarche"), "Breast cancer")); fd <- design_fig(design_spec("mediation", "Age at menarche", "Breast cancer", "Body mass index"))
  fb <- design_fig(design_spec("basic", "Age at menarche", "Breast cancer"))
  expect("Round 119 I-218: in the study design diagrams no label touches a line or arrowhead (A1 of multivariable MR, direct and A1 of mediation, A1 of two-sample MR)",
    gap(fm, "A1") >= 1.5 && gap(fd, "direct") >= 1.5 && gap(fd, "A1") >= 1.5 && gap(fb, "A1") >= 1.5)
})
local({
  # Round 119 (I-219): the offline guide was written to the settings folder (macOS ~/Library/Preferences/org.R-project.R/R/MRStudio/guide)
  cd <- tempfile("cfg219-"); dir.create(cd); old <- Sys.getenv("MRGUI_CONFIG_DIR"); Sys.setenv(MRGUI_CONFIG_DIR = cd); on.exit(Sys.setenv(MRGUI_CONFIG_DIR = old), add = TRUE)
  in_test <- guide_dir(); Sys.unsetenv("MRGUI_CONFIG_DIR"); real <- guide_dir(); Sys.setenv(MRGUI_CONFIG_DIR = cd)
  data_dir <- tools::R_user_dir("MRStudio", "data"); cfg_dir <- tools::R_user_dir("MRStudio", "config")
  lab <- paste(deparse(lab_route), collapse = "\n")
  expect("Round 119 I-219: the offline guide is kept with the app's data (macOS: Application Support), not with the settings (macOS: Preferences); the lab server serves it from there, and a test keeps it in its own folder",
    identical(real, file.path(data_dir, "guide")) && !startsWith(real, cfg_dir) && identical(in_test, file.path(cd, "guide")) &&
      (Sys.info()[["sysname"]] != "Darwin" || (grepl("/Library/Application Support/", real, fixed = TRUE) && !grepl("Preferences", real, fixed = TRUE))) &&
      identical(formals(guide_offline)$out_dir, quote(guide_dir())) && grepl("file.path(guide_dir(), basename(path))", lab, fixed = TRUE))
})
local({
  # Round 119 (I-220, I-221, I-222): the live test of build 80 compared insomnia datasets. The catalogue gives a missing consortium or
  # author as the text "NA", so every dataset showed "Same consortium" with the library; a binary trait with unknown cases ranked on its
  # whole N; and the same long overlap line filled every column.
  cat <- data.frame(id = c("ebi-a-GCST90018869", "ebi-a-GCST90013934", "finn-b-F5_INSOMNIA", "ieu-b-9"), trait = "Insomnia", population = "European", sex = "Males and Females", build = "HG19/GRCh37",
    author = c("Sakaue S", "Mbatchou J", "NA", "not stated"), consortium = c("NA", "NA", NA, ""), category = "Disease", subcategory = NA, unit = c(NA, NA, NA, "SD"), note = NA, pmid = NA,
    ncase = c(1402, NA, 5000, NA), ncontrol = c(485225, NA, 200000, NA), sample_size = c(486627, 407746, 205000, 300000), nsnp = 1e7, year = c(2021, 2021, NA, 2020), mr = 1, stringsAsFactors = FALSE)
  lib <- list(list(trait = "Breast cancer", usable_in_runs = TRUE, facts = list(ukb = FALSE, ancestry = "EUR"), source = list(type = "opengwas", id = "ieu-a-1126", trait = "Breast cancer", consortium = "NA", author = "NA", year = NA)),
              list(trait = "Own file", usable_in_runs = TRUE, facts = list(ukb = FALSE, ancestry = "EUR"), original = list(file = "x.tsv"), source = list(type = "file", consortium = "not stated", author = "unknown")))
  r <- ogw_compare(cat, cat$id, lib); by <- setNames(r$rows, cat$id); risks <- unlist(lapply(r$rows, function(z) z$risks))
  ne <- vapply(r$rows, function(z) as.numeric(z$neff %||% NA), 0); names(ne) <- cat$id; rk <- vapply(r$rows, function(z) z$rank, 0L); names(rk) <- cat$id
  expect("Round 119 I-220: a missing consortium or author (NA, the text NA, empty, not stated, unknown) is never the same consortium or author; it is shown as not stated",
    !any(grepl("Same consortium|Same first author", risks)) && is.na(by[["ebi-a-GCST90018869"]]$consortium) && is.na(by[["finn-b-F5_INSOMNIA"]]$author) && identical(.cmp_known("NA"), "") &&
      identical(.cmp_auth("Sakaue S", NA), "") && identical(.cmp_known(" CTG "), "ctg"))
  lib2 <- list(list(trait = "BMI", usable_in_runs = TRUE, facts = list(ukb = FALSE, ancestry = "EUR"), source = list(type = "opengwas", id = "ieu-a-2", trait = "BMI", consortium = "GIANT", author = "Locke AE", year = 2015)))
  cat2 <- transform(cat[1:2, ], consortium = c("GIANT", "NA"), author = c("Locke AE", "NA"), year = c(2015, 2015))
  r2 <- unlist(lapply(ogw_compare(cat2, cat2$id, lib2)$rows, function(z) z$risks))
  expect("Round 119 I-220: a stated consortium and a stated first author and year still count as possible overlap", sum(grepl("Same consortium: BMI", r2)) == 1L && sum(grepl("Same first author and year: BMI", r2)) == 1L)
  expect("Round 119 I-221: for a case-control trait with unknown cases, or a trait of unknown kind, the effective N is unknown (not N) and ranks after every known value; a continuous trait keeps N",
    is.na(ne[["ebi-a-GCST90013934"]]) && ne[["ieu-b-9"]] == 300000 && ne[["ebi-a-GCST90018869"]] == round(4 / (1 / 1402 + 1 / 485225)) && rk[["ebi-a-GCST90013934"]] == 4L &&
      rk[["ieu-b-9"]] == 1L && grepl("ranks after every known value", r$rules[[4]], fixed = TRUE) && !grepl("Inf", paste(c(unlist(r$suggestion$reasons), r$suggestion$text), collapse = " ")))
  r3 <- ogw_compare(cat, cat$id, lib, other = "Breast cancer", other_role = "outcome")
  r4 <- ogw_compare(cat[1:2, ], cat$id[1:2], list(list(trait = "Breast cancer", usable_in_runs = TRUE, facts = list(ukb = TRUE, ancestry = "EUR"), source = list(type = "opengwas", id = "ukb-d-C50", trait = "Breast cancer"))), other = "Breast cancer")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-222: an overlap sign that every compared dataset shares is listed once above the table and left out of the cells; signs of one dataset stay in its cell; the ranking still counts every sign",
    length(r3$shared_risks) == 0L && length(r4$shared_risks) == 0L &&
      { cat5 <- transform(cat[1:2, ], id = c("ukb-b-1", "ukb-b-2")); r5 <- ogw_compare(cat5, cat5$id, list(list(trait = "Breast cancer", usable_in_runs = TRUE, facts = list(ukb = TRUE, ancestry = "EUR"), source = list(type = "opengwas", id = "ukb-d-C50", trait = "Breast cancer"))), other = "Breast cancer")
        length(r5$shared_risks) == 2L && all(lengths(lapply(r5$rows, function(z) z$risks_own)) == 0L) && all(lengths(lapply(r5$rows, function(z) z$risks)) == 2L) } &&
      grepl("Every dataset compared here:", js, fixed = TRUE) && grepl("const own = r.risks_own || r.risks || [];", js, fixed = TRUE) && grepl("only the signs above, shared by all", js, fixed = TRUE))
})
local({
  # Round 119 (I-224): build 80 shipped R's launcher naming the CI build folder, so every background job of the installed app died
  # ("ldpaths: No such file or directory"). relocate_macos.py must leave no build folder in R's launcher, ldpaths, Renviron or Makeconf,
  # also when it runs a second time on the runtime itself, and CI must start a job from a moved copy of the built app.
  py <- Sys.which("python3"); repo <- normalizePath(file.path(args_dir, "..", ".."))
  ok_py <- if (!nzchar(py)) TRUE else {
    td <- tempfile("reloc224-"); old <- file.path(td, "build", "prototype", "runtime"); new <- file.path(td, "moved place", "runtime")
    for (d in c("lib/R/bin", "lib/R/etc")) dir.create(file.path(new, d), recursive = TRUE)
    writeLines(c("#!/bin/sh", "# Shell wrapper for R executable.", paste0("R_HOME_DIR=", old, "/lib/R"), paste0(". \"", old, "/lib/R/etc/ldpaths\"")), file.path(new, "lib/R/bin/R"))
    writeLines(paste0("DYLD_FALLBACK_LIBRARY_PATH=", old, "/lib/R/lib:", old, "/lib"), file.path(new, "lib/R/etc/ldpaths"))
    writeLines(c("R_PAPERSIZE_USER=a4", paste0("R_BZIPCMD=${R_BZIPCMD-'", old, "/bin/bzip2'}")), file.path(new, "lib/R/etc/Renviron"))
    writeLines(paste0("LIBR = -L\"", old, "/lib/R/lib\" -lR -L", old, "/lib"), file.path(new, "lib/R/etc/Makeconf"))
    st <- system2(py, c(shQuote(file.path(repo, "prototype", "ci", "relocate_macos.py")), shQuote(old), shQuote(new)), stdout = TRUE, stderr = TRUE)
    st2 <- system2(py, c(shQuote(file.path(repo, "prototype", "ci", "relocate_macos.py")), shQuote(new), shQuote(new)), stdout = TRUE, stderr = TRUE)
    txt <- unlist(lapply(c("lib/R/bin/R", "lib/R/etc/ldpaths", "lib/R/etc/Renviron", "lib/R/etc/Makeconf"), function(f) readLines(file.path(new, f), warn = FALSE)))
    is.null(attr(st, "status")) && is.null(attr(st2, "status")) && !any(grepl(old, txt, fixed = TRUE)) && !any(grepl(new, txt, fixed = TRUE)) &&
      any(grepl("MRGUI_PREFIX", txt, fixed = TRUE)) && any(grepl("R_BZIPCMD-'bzip2'", txt, fixed = TRUE)) &&
      any(grepl("LIBR = -L\"$(R_HOME)/lib\" -lR -L$(R_HOME)/../../lib", txt, fixed = TRUE)) && sum(grepl("MR Studio: relocatable launcher", txt, fixed = TRUE)) == 1L }
  wf <- paste(readLines(file.path(repo, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  ck <- paste(readLines(file.path(repo, "prototype", "ci", "check_bundle_jobs.R"), warn = FALSE), collapse = "\n")
  i_again <- regexpr("Make the macOS runtime relocatable again, after the last change to it", wf, fixed = TRUE); i_build <- regexpr("- name: Build installers", wf, fixed = TRUE)
  i_last <- max(gregexpr("micromamba install -y -p", wf, fixed = TRUE)[[1]])
  expect("Round 119 I-224: the runtime is made relocatable again after its last change (launcher, ldpaths, Renviron, Makeconf, libraries), and CI starts a background job from a moved copy of the built app (macOS) and from the installed app (Windows), as the app does",
    isTRUE(ok_py) && i_again > i_last && i_again < i_build && grepl('python3 prototype/ci/relocate_macos.py "$RT" "$RT"', wf, fixed = TRUE) &&
      grepl('ditto "prototype/shell/target/release/bundle/macos/MR Studio.app" "$MOVED/MR Studio.app"', wf, fixed = TRUE) &&
      grepl('"$RH/bin/exec/R" --vanilla --no-echo --file=prototype/ci/check_bundle_jobs.R --args "$RES"', wf, fixed = TRUE) &&
      grepl('bin\\x64\\Rterm.exe") --vanilla --no-echo "--file=$((Resolve-Path "prototype/ci/check_bundle_jobs.R").Path)" --args $res', wf, fixed = TRUE) &&
      grepl('pick(file.path(res, "engine", "resource_core.R"), "rscript_background")', ck, fixed = TRUE) && grepl("ignoring environment value of R_HOME", ck, fixed = TRUE))
})
local({
  # Round 119 (I-225): in build 80 a prior_check job never started (broken launcher): no pid, no event, status "running" for ever, and the
  # screen said "Checking..." for ever. A job that does not start, or ends without a result, must be marked failed with its log tail and a Retry.
  sd <- tempfile("study225-"); jd <- file.path(sd, ".engine", "jobs"); dir.create(jd, recursive = TRUE)
  mk <- function(name, t, started, pid = NULL, log = character()) { j <- file.path(jd, name); dir.create(j); file.create(file.path(j, "events.jsonl"))
    saveRDS(list(t = t, a = list(key = "k1", ex = "lib:A"), act = t, study = sd), file.path(j, "args.rds")); writeLines(log, file.path(j, "job.log"))
    s <- list(state = "running", t = t, started = format(started, "%Y-%m-%d %H:%M:%S")); if (!is.null(pid)) s$pid <- pid
    writeLines(jsonlite::toJSON(s, auto_unbox = TRUE), file.path(j, "status.json")); j }
  dead_pid <- { p <- 999999L; while (.bg_alive(p)) p <- p - 1L; p }
  j1 <- mk("prior_check_old", "prior_check", Sys.time() - 600)
  j2 <- mk("prior_check_launcher", "prior_check", Sys.time() - 30, log = c("WARNING: ignoring environment value of R_HOME", "/x/bin/R: line 250: /Users/runner/work/x/etc/ldpaths: No such file or directory"))
  j3 <- mk("prior_check_starting", "prior_check", Sys.time() - 2)
  j4 <- mk("run_pair_gone", "run_pair", Sys.time() - 30, pid = dead_pid)
  j5 <- mk("prior_check_alive", "prior_check", Sys.time() - 600, pid = Sys.getpid())
  p1 <- bg_poll(j1); p2 <- bg_poll(j2); p3 <- bg_poll(j3); p4 <- bg_poll(j4); p5 <- bg_poll(j5)
  e1 <- jsonlite::parse_json(p1$lines[1]); e2 <- jsonlite::parse_json(p2$lines[1]); e4 <- jsonlite::parse_json(p4$lines[1])
  run <- bg_running(sd)
  expect("Round 119 I-225: a job that never started (no pid after 2 minutes, or a log showing R could not start) or whose process ended is marked failed at once, with its log tail and a Retry (run_pair: run again); a starting or live job keeps running",
    isTRUE(p1$done) && isTRUE(p2$done) && !isTRUE(p3$done) && isTRUE(p4$done) && !isTRUE(p5$done) && identical(e1$t, "error") && grepl("did not start", e1$msg) && isTRUE(e1$retry) &&
      identical(e1$job_t, "prior_check") && any(grepl("ldpaths: No such file", unlist(e2$log), fixed = TRUE)) && grepl("ended without a result", e4$msg) && isFALSE(e4$retry) &&
      grepl("Run the study again", e4$msg) && identical(.bg_status(j1)$state, "error") && identical(.bg_status(j2)$state, "error") && any(grepl('"live_end"', p1$lines)) &&
      setequal(basename(run), c("prior_check_starting", "prior_check_alive")))
  r1 <- tryCatch(bg_retry(sd, j1), error = function(e) e); r2 <- err_of(bg_retry(sd, j4)); r3 <- err_of(bg_retry(sd, file.path(tempdir(), "elsewhere"))); r4 <- err_of(bg_retry(sd, file.path(jd, "..", "jobs", "..", "x")))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-225: Retry starts the same action with the same arguments, only for a job folder of the open study (not run_pair); the notice shows the log tail and the Retry button, and the earlier-studies card stops Checking",
    identical(r1$t, "prior_check") && identical(r1$a$key, "k1") && grepl("Run the study again", r2) && grepl("cannot be started again", r3) && grepl("cannot be started again", r4) &&
      grepl("job_retry = { req(rv$h); x <- tryCatch(bg_retry(rv$h$dir, a$job)", app, fixed = TRUE) && grepl("else bg_go(x$t, x$a) }", app, fixed = TRUE) &&
      grepl("case 'error': if (m.job) {", js, fixed = TRUE) && grepl("if (jt === 'prior_check') S.prior = Object.assign(S.prior || {}, { busy: on, msg: on ? '' : (msg || '') });", js, fixed = TRUE) && grepl("jobBusy(m.job_t, false, m.msg);", js, fixed = TRUE) &&
      grepl('data-a="job_retry"', js, fixed = TRUE) && grepl("send('job_retry', { job: n.job })", js, fixed = TRUE) && grepl("The last lines of its log:", js, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-223): the earlier-studies card was shown only on Question and Publish, but it needs both datasets, chosen on Data, so a new
  # user never saw it when it was useful. Rendered with node: on Data it appears once both sides are chosen, and once per page.
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const real = { S: { q: '', kind: 'basic', pop: 'EUR', ex: [], out: [], med: [], cat: { exposures: [{ id: 'lib:A', name: 'Insomnia' }], outcomes: [{ id: 'lib:B', name: 'Alzheimer disease' }] } },
  esc: (s) => String(s), frame: (a, b, m) => m, sent: [], JSON: JSON, Object: Object, Number: Number, String: String, Array: Array, Math: Math, isFinite: isFinite, KINDS: [], STEPS: [], IC: {}, LIVE_START: [], document: { getElementById: () => null } };
real.send = (t, p) => real.sent.push(t);
const env = new Proxy(real, { has: (o, k) => typeof k === 'string' && ['fns', 'code', 'eval', 'dagNames', 'priorArgs', 'priorBlock', 'vData', 'vQuestion'].indexOf(k) < 0, get: (o, k) => k in o ? o[k] : (typeof k === 'string' && k in globalThis) ? globalThis[k] : (k === Symbol.unscopables ? undefined : (...x) => '') });
const code = grab('dagNames') + grab('priorArgs') + grab('priorBlock') + grab('vData') + grab('vQuestion') + '; [vData, vQuestion]';
let fns; with (env) { fns = eval(code); }
const n = (h) => h.split('aria-label="Earlier studies"').length - 1;
const none = n(fns[0]()); real.S.ex = ['lib:A']; const oneSide = n(fns[0]()); real.S.out = ['lib:B']; const both = n(fns[0]()); const q = n(fns[1]());
console.log(JSON.stringify([none, oneSide, both, q, real.sent.indexOf('prior_cached') >= 0]));
)---", f)
  o <- system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE)
  expect("Round 119 I-223: the earlier-studies card is on the Data step below the lists once an exposure and an outcome are chosen (not before), exactly once on the page; on Question it shows once, only when both are chosen",
    identical(tail(o, 1), "[0,0,1,1,true]"))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-226, I-227, I-228), from the live test of the sample study on Check: "The built-in demo traits are simulated" was shown on
  # every page (also in the sample study, which uses real OpenGWAS data); Direction of effect stayed REVIEW with no hint; the palindromic
  # variants were told in three cards. Rendered with node on sample-like facts.
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const own = ['checks', 'palRow', 'variantsRow', 'proxyRow', 'demoNote', 'selKinds'];
const real = { S: { facts: [], factErr: [], overlap: {}, ex: ['lib:Sample insomnia'], out: ['lib:Sample Alzheimer disease'], med: [], kind: 'basic', screen: 'check', study: { name: 'x' }, sample: true },
  STEPS: [['Question', 'question'], ['Data', 'data'], ['Check', 'check']], esc: (s) => String(s), tiesText: () => '', dsX: () => 'Sample insomnia', dsY: () => 'Sample Alzheimer disease', fmtThr: (v) => String(v), isLib: (id) => String(id).indexOf('lib:') === 0 };
const env = new Proxy(real, { has: (o, k) => typeof k === 'string' && own.concat(['fns', 'code', 'eval']).indexOf(k) < 0,
  get: (o, k) => k in o ? o[k] : (typeof k === 'string' && k in globalThis) ? globalThis[k] : (k === Symbol.unscopables ? undefined : (...x) => []) });
const code = own.map(grab).join('\n') + '; [checks, typeof demoNote === "function" ? demoNote : () => "(none)", selKinds]'; let fns; with (env) { fns = eval(code); }
const fact = { instruments: 38, n_weak: 0, mean_f: 40, palindromic: 0, simulated: false, og_x: true, og_y: true, ex_id: 'lib:Sample insomnia', i2gx: 0.95,
  ledger: { dropped_palindromic: 3, pal_maf: 3, candidates: 42, threshold: 5e-8, missing_in_outcome: 1, dropped_mismatch: 0 },
  pal_text: '3 palindromic (A/T or C/G): none kept, 3 dropped (allele frequency too close to 0.5).', pal_table: [{ id: 'rs1' }] };
real.S.facts = [fact];
const c = fns[0](), pal = c.filter((x) => /palindromic/.test(x[1])), titles = c.map((x) => x[0]);
const amb = c.find((x) => x[0] === 'Ambiguous variants') || [];
const notes = [fns[1]()]; real.S.sample = false; notes.push(fns[1]()); real.S.ex = ['simA']; real.S.out = ['simB']; notes.push(fns[1]()); real.S.screen = 'home'; notes.push(fns[1]());
console.log(JSON.stringify({ titles: titles, nAmb: titles.filter((x) => x === 'Ambiguous variants').length, nWhat: titles.filter((x) => x === 'What happened to the variants').length,
  ambText: amb[1], ambAct: amb[3] || null, notes: notes }));
)---", f)
  o <- jsonlite::fromJSON(paste(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), collapse = ""))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-226: the data note says what the study in view uses: real OpenGWAS data in the sample study, simulated traits only when a simulated trait is chosen, the general note on Home; the sidebar note only when a simulated trait is in use",
    grepl("real GWAS summary statistics from OpenGWAS", o$notes[1], fixed = TRUE) && !grepl("simulated", o$notes[2]) && grepl("uses the built-in simulated traits", o$notes[3], fixed = TRUE) &&
      grepl("The sample study uses real OpenGWAS data", o$notes[4], fixed = TRUE) && !grepl("Built-in traits are simulated", js, fixed = TRUE) && !grepl("DEMO_NOTE", js, fixed = TRUE) &&
      grepl("(mode === 'study' && S.study && selKinds().sim ? ", js, fixed = TRUE))
  expect("Round 119 I-227: the sample study's guide says why Direction of effect is REVIEW and where to enter the prevalence of Alzheimer disease (Customise on the IVW card, Direction test (Steiger))",
    grepl("Direction of effect shows REVIEW because the Steiger test needs the population prevalence of Alzheimer disease", js, fixed = TRUE) &&
      grepl("open Customise on the Inverse-variance weighted card and enter it under Direction test (Steiger)", js, fixed = TRUE) && grepl(">Direction test (Steiger)<", js, fixed = TRUE))
  expect("Round 119 I-228: the palindromic variants are told in one Check card (what happened to them, then only what that card adds), with the table button; no separate What happened to the variants card",
    o$nAmb == 1L && o$nWhat == 0L && identical(o$ambAct, "pal_open") && startsWith(o$ambText, "3 palindromic (A/T or C/G): none kept, 3 dropped") && !grepl("are among the 38 kept", o$ambText, fixed = TRUE))
})
local({
  # Round 119 (I-231): the Check step's narration said "keeping the variants below P NULL" for the sample study (no threshold sent, so
  # each exposure dataset's own threshold is used). The words name the threshold actually used.
  rt <- tempfile(); dir.create(rt); h <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); on.exit(try(DBI::dbDisconnect(h$con), silent = TRUE), add = TRUE)
  own <- lib_pthr(.lib_recipe0("Sample insomnia", rt)); w1 <- pthr_words(NULL, "lib:Sample insomnia", root = rt)
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-231: the narration names the P threshold actually used (the dataset's own when the screen sends none), never NULL",
    !grepl("NULL|NA", w1) && grepl(if (own >= 1) "no P threshold" else format(own), w1, fixed = TRUE) && identical(pthr_words(5e-8, "lib:x", root = rt), "keeping the variants below P 5e-08") &&
      identical(pthr_words(NULL, "sim_x", root = rt), "keeping the instruments the exposure dataset provides") && grepl("pthr_words(pt, p[[1]])", app, fixed = TRUE) && !grepl("keeping the variants below P %s", app, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-229, I-230), from the live test on Check: pressing Screen the instruments re-rendered the page and closed the open panel;
  # the live box's "elapsed 0:00" never ticked (a new start time at every render). Run with node on the real functions.
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
global.S = { screen: 'check', lives: {}, _pin: {} }; global.esc = (s) => String(s); global.mmss = (ms) => String(Math.floor(ms / 1000)); global.liveFollow = () => {};
const det = (txt, open, act) => ({ open: open, querySelector: () => ({ textContent: txt, hasAttribute: (a) => !!act }) });
const page = (ds) => ({ querySelectorAll: () => ds });
const out = {};
try { eval(grab('detKeys') + grab('detState') + grab('detRestore'));
  const before = page([det('Instrument screen', true), det('Instrument map Insomnia', true), det('Instrument map Insomnia', false), det('A toggled one', true, true)]);
  const m = detState(before); const after = page([det('Instrument screen', false), det('Instrument map Insomnia', false), det('Instrument map Insomnia', false), det('A toggled one', false, true)]);
  detRestore(after, m); out.det = after.querySelectorAll().map((d) => d.open);
} catch (e) { out.det = 'missing'; }
eval(grab('liveTick') + grab('vLive'));
const realNow = Date.now; let t = 1000000; Date.now = () => t;
vLive('Checking', null, false, 'valid'); const t0 = S.lives.valid && S.lives.valid.t0; t += 65000; const h2 = vLive('Checking', null, false, 'valid');
out.kept = !!S.lives.valid && S.lives.valid.t0 === t0; out.elapsed = /id="live_all_valid">65</.test(h2);
S.lives.valid.open = false; S.lives.valid.end = t; S.lives.valid.stopped = true; out.stopped = /STOPPED/.test(vLive('Checking', null, false, 'valid'));
Date.now = realNow; clearTimeout(S._liveT);
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-229: every <details> panel keeps its open or closed state across a render (matched by screen, summary text and order); a panel whose summary is an action keeps the state the code gives it",
    startsWith(o, '{"det":[true,true,false,false]') && grepl("const detOpen = detState(r);", js, fixed = TRUE) && grepl("detRestore(r, detOpen);", js, fixed = TRUE))
  expect("Round 119 I-230: a live box keeps its start time across renders, so the elapsed time counts on the client (65 s later it shows 65 s); a job that stopped shows STOPPED, not DONE",
    grepl('"kept":true,"elapsed":true,"stopped":true}', o, fixed = TRUE) && grepl("S._liveT = any ? setTimeout(liveTick, typing ? 28 : 1000) : null;", js, fixed = TRUE))
  expect("Round 119 I-233: the palindromic variants dialog fits the window (up to 96% of its width) and its What happened column wraps",
    grepl('aria-label="Palindromic variants" style="width:100%;max-width:min(1200px, 96vw);', js, fixed = TRUE) && grepl("(ci === 5 ? 'white-space:normal;min-width:160px;max-width:260px' : 'white-space:nowrap')", js, fixed = TRUE))
})
local({
  # Round 119 (I-232): the instrument map's kept points alternate two blues by chromosome; the legend showed one and did not say why
  set.seed(1); d <- data.frame(chr = rep(1:22, each = 2), pos = rep(c(2e7, 8e7), 22), p = 10^-runif(44, 6, 20), kept = TRUE, gene = "", id = paste0("rs", 1:44))
  f <- manhattan_fig(d); it <- f$items; tx <- Filter(function(i) i$t == "text" && grepl("^kept", i$s), it); rm <- Filter(function(i) i$t == "text" && identical(i$s, "removed"), it)
  pts <- unlist(lapply(Filter(function(i) i$t == "pts" && length(i$x) == 1L, it), function(i) i$col))
  expect("Round 119 I-232: the instrument map legend shows both blues of the kept points and says they mark alternate chromosomes, without running into the removed key",
    length(tx) == 1L && grepl("alternate chromosomes", tx[[1]]$s) && all(c("#2b6cb0", "#63a4e0") %in% pts) && length(rm) == 1L && tx[[1]]$x + 0.6 * tx[[1]]$size * nchar(tx[[1]]$s) < rm[[1]]$x - 8)
})
local({
  # Round 119 (I-234, I-235): the relocation pass makes bin/R a wrapper, drops the build machine's fontconfig cache, rewrites a launcher that
  # already has the relocatable header but names the runtime again (the build-80 case), and turns quoted Renviron defaults into tool names
  py <- Sys.which("python3"); repo <- normalizePath(file.path(args_dir, "..", ".."))
  ok <- if (!nzchar(py)) TRUE else {
    td <- tempfile("reloc235-"); new <- file.path(td, "moved place", "runtime"); for (d in c("lib/R/bin", "lib/R/etc", "bin", "etc/fonts")) dir.create(file.path(new, d), recursive = TRUE)
    writeLines(c("#!/bin/sh", "# Shell wrapper for R executable.", paste0("R_HOME_DIR=", new, "/lib/R")), file.path(new, "lib/R/bin/R"))
    writeLines(c("#!/bin/sh", "# Shell wrapper for R executable.", paste0("R_HOME_DIR=", new, "/lib/R")), file.path(new, "bin/R"))
    writeLines(c("R_BZIPCMD=${R_BZIPCMD-'${R_HOME}/../../bin/bzip2'}", "TAR=${TAR-'/usr/bin/tar'}", "R_TEXI2DVICMD=${R_TEXI2DVICMD-${TEXI2DVI-'/Users/runner/miniforge3/conda-bld/x/bin/texi2dvi'}}"), file.path(new, "lib/R/etc/Renviron"))
    writeLines(c("<fontconfig>", "<cachedir>/Users/runner/work/_temp/build_runtime/var/cache/fontconfig</cachedir>", "<cachedir prefix=\"xdg\">fontconfig</cachedir>", "</fontconfig>"), file.path(new, "etc/fonts/fonts.conf"))
    rl <- file.path(repo, "prototype", "ci", "relocate_macos.py")
    s1 <- system2(py, c(shQuote(rl), shQuote(new), shQuote(new)), stdout = TRUE, stderr = TRUE); s2 <- system2(py, c(shQuote(rl), shQuote(new), shQuote(new)), stdout = TRUE, stderr = TRUE)
    la <- readLines(file.path(new, "lib/R/bin/R")); top <- readLines(file.path(new, "bin/R")); re <- readLines(file.path(new, "lib/R/etc/Renviron")); fc <- readLines(file.path(new, "etc/fonts/fonts.conf"))
    is.null(attr(s1, "status")) && is.null(attr(s2, "status")) && !any(grepl(new, la, fixed = TRUE)) && sum(grepl("MR Studio: relocatable launcher", la, fixed = TRUE)) == 1L &&
      any(grepl('exec "$(cd "$(dirname "$0")/.." && pwd -P)/lib/R/bin/R" "$@"', top, fixed = TRUE)) && !any(grepl(new, top, fixed = TRUE)) &&
      identical(re, c("R_BZIPCMD=${R_BZIPCMD-'bzip2'}", "TAR=${TAR-'/usr/bin/tar'}", "R_TEXI2DVICMD=${R_TEXI2DVICMD-${TEXI2DVI-'texi2dvi'}}")) &&
      !any(grepl("runner", fc)) && any(grepl("prefix=\"xdg\"", fc)) }
  expect("Round 119 I-234/I-235: relocation repairs a launcher that already has the header but names the runtime, makes bin/R a wrapper, drops the build fontconfig cache and turns quoted Renviron defaults into tool names (R left ${R_HOME} there literal)", isTRUE(ok))
  ok2 <- if (!nzchar(py)) TRUE else {
    td <- tempfile("paths234-"); app <- file.path(td, "MR Studio.app"); for (d in c("runtime/lib/pkgconfig", "runtime/lib/R/etc", "runtime/bin", "engine")) dir.create(file.path(app, d), recursive = TRUE)
    writeLines("prefix=/Users/runner/work/x", file.path(app, "runtime/lib/pkgconfig/z.pc")); writeLines(": ${JAVA_HOME=/Users/runner/hostedtoolcache/jdk}", file.path(app, "runtime/lib/R/etc/ldpaths"))
    g <- file.path(repo, "prototype", "ci", "check_build_paths.py"); a1 <- system2(py, c(shQuote(g), shQuote(app)), stdout = TRUE, stderr = TRUE)
    writeLines(c(": ${JAVA_HOME=/Users/runner/hostedtoolcache/jdk}", "R_HOME_DIR=/Users/runner/work/x/lib/R"), file.path(app, "runtime/lib/R/etc/ldpaths"))
    writeLines("D:\\a\\mr\\runtime", file.path(app, "runtime/bin/thing.cmd")); a2 <- system2(py, c(shQuote(g), shQuote(app)), stdout = TRUE, stderr = TRUE)
    is.null(attr(a1, "status")) && identical(attr(a2, "status"), 1L) && any(grepl("BUILD PATH: /runtime/lib/R/etc/ldpaths", a2, fixed = TRUE)) && any(grepl("BUILD PATH: /runtime/bin/thing.cmd", a2, fixed = TRUE)) }
  wf <- paste(readLines(file.path(repo, ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
  e2e <- paste(readLines(file.path(repo, "prototype", "ci", "check_bundle_e2e.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-234: the final app is checked for build-folder paths (an allowed compile-only file passes, R's launcher files and a Windows D:\\a\\ path fail), and CI runs real work from a moved copy (macOS) and the installed app (Windows)",
    isTRUE(ok2) && grepl('python3 prototype/ci/check_build_paths.py "$MOVED/MR Studio.app"', wf, fixed = TRUE) && grepl('--file=prototype/ci/check_bundle_e2e.R --args "$RES"', wf, fixed = TRUE) &&
      grepl('python (Resolve-Path "prototype/ci/check_build_paths.py").Path $res', wf, fixed = TRUE) && grepl('Resolve-Path "prototype/ci/check_bundle_e2e.R").Path)" --args $res', wf, fixed = TRUE) &&
      all(vapply(c('"validate"', '"run_pair"', "sample_check(h)", "verify_pair(", '"build_package"', "\\\\.png$", "\\\\.pdf$", "Fontconfig", "plink_bin()"), function(k) grepl(k, e2e, fixed = TRUE), TRUE)))
})
local({
  # Round 119 (I-301, build-81): relocation turned Makeconf's first line R_HOME=<prefix>/lib/R into R_HOME=$(R_HOME), which make
  # refuses as a recursive variable, so mixtools would not compile on macOS arm64; the line must go (R CMD exports R_HOME).
  # The Windows build-path check flagged two helper scripts that the app never runs (OpenSSL c_rehash.pl, a gdb helper).
  py <- Sys.which("python3"); repo <- normalizePath(file.path(args_dir, "..", ".."))
  ok <- if (!nzchar(py)) TRUE else {
    td <- tempfile("reloc301-"); new <- file.path(td, "runtime"); for (d in c("lib/R/bin", "lib/R/etc")) dir.create(file.path(new, d), recursive = TRUE)
    writeLines(c("#!/bin/sh", "# Shell wrapper for R executable.", paste0("R_HOME_DIR=", new, "/lib/R")), file.path(new, "lib/R/bin/R"))
    writeLines(c(paste0("R_HOME=", new, "/lib/R"), "LIBR = -L\"$(R_HOME)/lib\" -lR"), file.path(new, "lib/R/etc/Makeconf"))
    rl <- file.path(repo, "prototype", "ci", "relocate_macos.py")
    s1 <- system2(py, c(shQuote(rl), shQuote(new), shQuote(new)), stdout = TRUE, stderr = TRUE); s2 <- system2(py, c(shQuote(rl), shQuote(new), shQuote(new)), stdout = TRUE, stderr = TRUE)
    mk <- readLines(file.path(new, "lib/R/etc/Makeconf"))
    app <- file.path(td, "app"); for (d in c("runtime/Library/bin", "runtime/Library/lib")) dir.create(file.path(app, d), recursive = TRUE)
    writeLines("my $d = 'D:\\a\\x';", file.path(app, "runtime/Library/bin/c_rehash.pl")); writeLines("p = 'D:/a/y'", file.path(app, "runtime/Library/lib/-gdb.py"))
    g <- system2(py, c(shQuote(file.path(repo, "prototype", "ci", "check_build_paths.py")), shQuote(app)), stdout = TRUE, stderr = TRUE)
    is.null(attr(s1, "status")) && is.null(attr(s2, "status")) && !any(grepl("^R_HOME[ \t]*=", mk)) && identical(mk, "LIBR = -L\"$(R_HOME)/lib\" -lR") &&
      is.null(attr(g, "status")) && any(grepl("0 text files name a build folder", g, fixed = TRUE)) }
  expect("Round 119 I-301: relocation drops Makeconf's own R_HOME line (no recursive R_HOME for make), and the build-path check allows the unused c_rehash.pl and gdb helper scripts", isTRUE(ok))
})
expect("Round 119 I-303: a saved instrument screen whose notes (or variants, regions) arrive as one string, not a list, still shows on Check (no R.notes.map crash, no endless Loading)", grepl("['notes', 'variants', 'regions'].forEach((q) => { if (r[q] != null && !Array.isArray(r[q])) r[q] = [r[q]]; })", js119, fixed = TRUE) && grepl("[].concat(L.notes || []).map(esc)", js119, fixed = TRUE))
expect("Round 119 I-307: a Word file with an optional block left out (NULL) is still written, so the palindromic-variant comparison no longer stops the package with EXPR must be a length 1 vector", { f307 <- tempfile(fileext = ".docx"); isTRUE(tryCatch({ docx_write(f307, list(list(type = "title", text = "a"), NULL, list(type = "p", text = "b"))); file.exists(f307) }, error = function(e) FALSE)) })
local({
  # Round 119 (I-236), watcher review of I-225: a launcher warning does not kill a starting job; a job that wrote done is never overwritten
  # with error; a job marked failed does not run after all; Retry only for a job of a study
  mk <- function(age, log = character(), state = "running", pid = NULL, study = "x") { j <- file.path(tempfile("j236-"), "jobs", "validate_1"); dir.create(j, recursive = TRUE)
    saveRDS(list(t = "validate", a = list(), study = study), file.path(j, "args.rds")); writeLines(log, file.path(j, "job.log"))
    .bg_write_status(j, state = state, t = "validate", started = format(Sys.time() - age, "%Y-%m-%d %H:%M:%S")); if (!is.null(pid)) .bg_write_status(j, pid = pid); j }
  w <- mk(30, "WARNING: ignoring environment value of R_HOME"); f <- mk(30, "/x/lib/R/etc/ldpaths: No such file or directory"); f5 <- mk(5, "Execution halted"); old <- mk(200)
  d <- mk(5, state = "done", pid = 999999L); s <- .bg_status(d); s$state <- "running"
  e <- mk(5, state = "error"); ns <- mk(5, study = "")
  expect("Round 119 I-236: a benign launcher warning does not mark a starting job dead, a fatal start message does after 10 s, a job without a process after 2 minutes does; a dead verdict never overwrites a result the job wrote; a job already failed does not run; Retry only for jobs of a study",
    !.bg_dead(w) && .bg_dead(f) && !.bg_dead(f5) && .bg_dead(old) && !.bg_mark_dead(d, s) && identical(.bg_status(d)$state, "done") && isFALSE(bg_job_run(args_dir, e)) &&
      is.null(.bg_status(e)$pid) && .bg_can_retry(f) && !.bg_can_retry(ns) && length(list.files(dirname(f), pattern = "\\.tmp$", recursive = TRUE)) == 0L)
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-236, I-238, I-240): node on the real functions
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
global.S = { prior: { busy: true }, rev: { busy: true }, cr: { busy: true }, ver: { busy: true }, grid: { f1: { busy: true } }, validBusy: true, valid: { rows: [{ level: 'INFO' }], msg: '' } };
const out = {};
const grabC = (n) => { const i = src.indexOf('const ' + n + ' = {'); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 2); };
try { eval(grabC('JOB_END').replace('const JOB_END', 'global.JOB_END') + grab('jobBusy'));
  jobBusy('reviewer_check', false, 'm'); jobBusy('compare_run', false); jobBusy('verify_run', false, 'v'); jobBusy('grid_run', false); jobBusy('validate', false, '');
  out.busy = [S.rev.busy, S.cr.busy, S.ver.busy, S.grid.f1.busy, S.validBusy, S.prior.busy];
  out.valid = S.valid.rows.length === 0 && /stopped before it finished/.test(S.valid.msg);
  jobBusy('prior_check', true); out.retry = S.prior.busy === true;
} catch (e) { out.busy = 'missing'; }
try { eval(grab('ancKnown') + grab('ancTxt'));
  const two = (x) => { const a = x.gpop_x || x.anc_x, b = x.gpop_y || x.anc_y; return ancKnown(a) && ancKnown(b) && a === b; };
  out.anc = [two({ anc_x: '?', anc_y: '?' }), two({ anc_x: '', anc_y: '' }), two({ gpop_x: 'not reported', gpop_y: 'not reported' }), two({ anc_x: 'EUR', anc_y: 'EUR' }), ancTxt('?', '', false)];
} catch (e) { out.anc = 'missing'; }
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-236/I-240: a failed background task ends the wait of the card that started it (reviewer, compare, verify, grid, data check), Retry starts the wait again, and the data check no longer shows the earlier results as passed",
    startsWith(o, '{"busy":[false,false,false,false,false,true],"valid":true,"retry":true') && grepl("jobBusy(m.job_t, false, m.msg);", js, fixed = TRUE) && grepl("jobBusy(n.job_t, true);", js, fixed = TRUE) &&
      grepl("Checking again; until it finishes, these are the results of the last check that finished.", js, fixed = TRUE))
  expect("Round 119 I-238: two unknown ancestries (?, empty, not reported) are not an Ancestry match, and an unknown one is shown as not reported",
    grepl('"anc":[false,false,false,true,"not reported (not declared at import)"]', o, fixed = TRUE) && grepl("return ancKnown(a) && ancKnown(b) && a === b;", js, fixed = TRUE))
  expect("Round 119 I-228 watcher fix: no 'They were kept' advice when no palindromic variant was kept", grepl("if (imp && fwd.length && fwdKept > 0) amb.advice", js, fixed = TRUE))
})
local({
  # Round 119 (I-237, I-238): missing values never shown as NA or matched as equal
  pm <- pop_match(list(id = "ebi-a-1", consortium = "NA", population = "European"), list(id = "ebi-a-2", consortium = "Not reported", population = "European"))
  pm2 <- pop_match(list(id = "a", consortium = "GIANT", population = "European"), list(id = "b", consortium = "NA", population = "European"))
  me <- .anc_of(list(population = "Greater Middle Eastern")); ea <- .anc_of(list(population = "East Asian"))
  expect("Round 119 I-238: two unstated consortia are neither the same cohort nor printed as NA; Middle Eastern is not East Asian; the Methods sentence keeps a missing setting as not recorded; the Steiger warning never says P = NA",
    identical(pm$grade, "population") && !grepl("NA", pm$text) && grepl("not stated", pm$text) && grepl("one is GIANT", pm2$text) && !identical(me, "EAS") && identical(ea, "EAS") &&
      identical(.fmt_or(NULL), "not recorded") && identical(.fmt_or(5e-8), "5e-08") && .is_placeholder("Not reported") && !.is_placeholder("EUR") &&
      identical(.eaf_anc(list(why = "Its ancestry () is not one of the five 1000 Genomes ancestries."), ""), "not reported") &&
      grepl("its P could not be computed", paste(readLines(file.path(args_dir, "feasibility_core.R"), warn = FALSE), collapse = " "), fixed = TRUE))
  expect("Round 119 I-237: a continuous trait with no unit keeps its N (catalogue category), a binary one without cases stays unknown, placeholders are NA for the screen",
    identical(.cmp_neff(NA, NA, 1000, NA, "Continuous"), 1000) && is.na(.cmp_neff(NA, NA, 1000, "NA", "Binary")) && is.na(.cmp_neff(NA, NA, 1000, NA, NA)) && is.na(.cmp_na("NA")) && identical(.cmp_na("kg"), "kg"))
  u <- data.frame(id = "u1", trait = "BMI", population = "NA", sample_size = 1e5, year = 2015, stringsAsFactors = FALSE); nw <- rbind(u, data.frame(id = "n1", trait = "BMI", population = "NA", sample_size = 9e5, year = 2022, stringsAsFactors = FALSE))
  nw$author <- NA; nw$consortium <- NA
  expect("Round 119 I-238: a dataset whose population is not stated is not offered a newer dataset of an unknown population", nrow(ogw_newer(u, nw, data.frame(study = "s", role = "exposure", lib = "x", id = "u1"))) == 0L)
})
local({
  # Round 119 (I-239): jobs whose R never started are no longer "running" for ever; a launch that fails is written into the log
  t0 <- format(Sys.time() - 300, "%Y-%m-%d %H:%M:%S"); lg <- tempfile(fileext = ".log"); writeLines("MR Studio could not start R: x", lg)
  expect("Round 119 I-239: a job with no process id after 2 minutes, or with a log saying R could not start, never started; a job with a process id or a recent start is left alone",
    job_never_started("running", NULL, t0) && job_never_started("running", NULL, format(Sys.time() - 30, "%Y-%m-%d %H:%M:%S"), lg) && !job_never_started("running", 123L, t0) &&
      !job_never_started("running", NULL, format(Sys.time() - 5, "%Y-%m-%d %H:%M:%S"), lg) && !job_never_started("done", NULL, t0) && grepl("could not start R", job_never_started_msg("The run", lg)))
  lg2 <- tempfile(fileext = ".log"); e <- new.env(); rb <- rscript_background; environment(rb) <- e; e$default_rscript <- function() file.path(tempdir(), "no such Rscript")
  st <- suppressWarnings(rb(c("-e", "1"), log = lg2)); Sys.sleep(1)
  h <- list(dir = tempfile("s239-")); pr <- list(folder = "P01"); sf <- .mrlap_status_file(h$dir, "P01"); dir.create(dirname(sf), recursive = TRUE)
  writeLines(jsonlite::toJSON(list(state = "running", msg = "", time = t0), auto_unbox = TRUE), sf)
  fg <- paste(readLines(file.path(args_dir, "fullgwas_core.R"), warn = FALSE), collapse = "
")
  expect("Round 119 I-239: a launch with no Rscript is logged; MRlap (like CAUSE, MR-APSS, LHC-MR, the LD scores and the downloads) reports a run that never started instead of running for ever; a resumed download forgets the old process id",
    (identical(st, 1L) || any(grepl("could not start R|No such file|not found", readLines(lg2, warn = FALSE)))) && identical(mrlap_job_read(h, pr)$state, "error") &&
      grepl('state = "running", pid = NULL,', fg, fixed = TRUE) && all(vapply(c("cause_core.R", "mrapss_core.R", "lhcmr_core.R", "ldsc_core.R", "ld_core.R"), function(x) grepl("job_never_started|JOB_FATAL", paste(readLines(file.path(args_dir, x), warn = FALSE), collapse = " ")), TRUE)))
})
local({
  # Round 119 (I-239): an LHC-MR fit that always fails was started again for ever while the status said "running"; now 3 tries, then the error
  e <- new.env(); source(file.path(args_dir, "lhcmr_runner.R"), local = e); eval(parse(text = e$LHCMR_RUNNER_SRC), envir = e)
  ck <- tempfile("ck-"); m <- tryCatch(e$lhcmr_schedule(list(1, 2), function(x) if (x == 2) stop("bad start value") else x, ck = ck, max_workers = 1L, poll = 0.1,
                                                        mem = function() list(total_gb = 16, available_gb = 8)), error = function(err) conditionMessage(err))
  expect("Round 119 I-239: a fit that keeps failing stops the LHC-MR run after 3 tries, with the worker's error (it was retried for ever)",
    .Platform$OS.type == "windows" || (is.character(m) && grepl("fit 2 of 2 failed 3 times", m) && grepl("bad start value", m)))
})
local({
  # Round 119 (I-241, I-242): timers and page state on the client
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-241/I-242: the waiting lines of a live box tick on the client, LHC-MR shows its start time, and a render keeps scroll positions and the text being typed",
    grepl("id=\"live_prep_' + g + '\"", js, fixed = TRUE) && grepl("id=\"live_quiet_' + g + '\"", js, fixed = TRUE) && grepl("job.started || job.time", js, fixed = TRUE) &&
      grepl("const keep = uiKeep(r);", js, fixed = TRUE) && grepl("uiRestore(r, keep); S._rScreen = S.screen;", js, fixed = TRUE) && grepl("e.value === e.defaultValue && e.defaultValue === v[1]", js, fixed = TRUE))
})
local({
  # Round 119 (I-245, I-254): the Home card counts the design pairs (a sensitivity set has a pair folder too); the run list has earlier runs
  h <- studio_new("R119 runs archive"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "A (x-1)", outName = "B (y-1)", folder = r$pair_folder)))
  ids <- pair_input("expA", "outB")$input$data$variant_id[1:3]
  r2 <- studio_run_without(h, "expA", "outB", ids, c("ivw_mre", "egger"), 0.95, idx = 2L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "sens", list(list(parent = r$pair_folder, remove = as.list(ids), folder = r2$pair_folder, label = r2$label)))
  ov <- studies_overview(); me <- ov[[which(vapply(ov, `[[`, "", "name") == "R119 runs archive")]]
  ad <- file.path(h$dir, "archive", "run_20261212-135317"); dir.create(ad, recursive = TRUE); file.copy(file.path(h$dir, "03_pairs", r$pair_folder), ad, recursive = TRUE)
  before <- tools::md5sum(list.files(ad, recursive = TRUE, full.names = TRUE))
  rl <- compare_runs_list(h); arc <- Filter(function(x) nzchar(x$archive %||% ""), rl); cur <- Filter(function(x) isTRUE(x$here) && !nzchar(x$archive %||% "") && identical(x$folder, r$pair_folder), rl)
  cmp <- if (length(arc) && length(cur)) compare_runs(h, cur[[1]], arc[[1]]) else NULL
  expect("Round 119 I-245: the Home card counts 1 pair and 1 sensitivity set for a study with a pair and its sensitivity set (it said 2 pairs)", identical(me$pairs, 1L) && identical(me$sens, 1L))
  expect("Round 119 I-254: the list of runs has the current run and the earlier run kept in archive/run_<time> (by name and time), and they compare without touching the archive",
    length(arc) == 1L && length(cur) == 1L && grepl("(earlier run, 2026-12-12 13:53)", arc[[1]]$label, fixed = TRUE) && arc[[1]]$archive == "run_20261212-135317" &&
      !is.null(cmp) && nrow(cmp$settings_diff) == 0L && isTRUE(all(abs(cmp$estimates$change[is.finite(cmp$estimates$change)]) < 1e-12)) && identical(before, tools::md5sum(names(before))) &&
      grepl("was not found", err_of(compare_runs(h, cur[[1]], utils::modifyList(arc[[1]], list(archive = "run_19990101-000000"))))))
})
local({
  # Round 119 (I-246, I-247, I-250): figures
  k <- data.frame(bx = c(.1, .2, .15, .3), sx = .02, by = c(.05, .09, .06, .14), sy = .03, id = paste0("rs", 1:4))
  mri <- MendelianRandomization::mr_input(bx = k$bx, bxse = k$sx, by = k$by, byse = k$sy, snps = k$id, exposure = "BMI Locke97", outcome = "Coronary heart disease")
  g <- tryCatch(.fig_wrap_labs(mrf_restyle(MendelianRandomization::mr_plot(mri, interactive = FALSE, labels = FALSE, line = "ivw", orientate = TRUE), 140), 140, 87), error = function(e) list(labels = list(x = "", y = "")))
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-246: a long axis title of a static figure is wrapped to fit (MendelianRandomization's y title was cut at \"Coronary heart diseas\"); a short one stays",
    grepl("\n", g$labels$y, fixed = TRUE) && gsub("\n", " ", g$labels$y, fixed = TRUE) == "Genetic association with Coronary heart disease" && !grepl("\n", g$labels$x, fixed = TRUE) &&
      lengths(regmatches(rc, gregexpr("put <- function(key, h, g, cap) { g <- .fig_wrap_labs(g, wmm, h);", rc, fixed = TRUE))) == 2L)
  expect("Round 119 I-247: the redrawn mr.plot, forest and funnel figures use plain-text axis and colour-bar titles (the plotmath hats and the fraction were garbled)",
    is.character(.KN_ZLAB) && is.character(.KN_CHILAB) && !grepl("x = expression(hat(beta)[exposure])", rc, fixed = TRUE) && !grepl("expression(sigma[beta[IV]])", rc, fixed = TRUE))
  expect("Round 119 I-250: the single-variant and leave-one-out plots take a fixed row range and a small top margin (an empty band stood above the IVW row)",
    grepl("categoryarray = fo_y, range = c(-0.6, length(fo_y) - 0.4), autorange = FALSE), margin = list(l = 60, r = 20, t = 32, b = 50)", rc, fixed = TRUE) &&
      grepl("range = c(-0.6, length(lo) + 0.6), autorange = FALSE)", rc, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-243 to I-255): the Results screen on the client
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const out = {};
try { eval(grab('sig4') + grab('fStat')); out.n = [sig4(0.123456), sig4(-0.00001234), sig4(12.3456), sig4(NaN), fStat(47.236)]; } catch (e) { out.n = 'missing'; }
global.S = { cat: { exposures: [{ id: 'a', unit: 'SD' }, { id: 'b', unit: '' }], outcomes: [] } };
try { eval(grab('unitOf') + grab('unitGap')); out.u = [unitGap('a'), unitGap('b'), unitGap(['a', 'b'])]; } catch (e) { out.u = 'missing'; }
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-249: a variant's numbers follow one rule (4 significant digits, scientific below 0.0001, F to one decimal)", startsWith(o, '{"n":["0.1235","-1.234e-5","12.35","NA","47.2"]'))
  expect("Round 119 I-252: an effect per unit of an exposure whose source states no unit says so; a stated unit adds nothing",
    grepl('"u":["",", unit not stated in the source",""]', o, fixed = TRUE) && grepl("perUnit(pair.ex) + ' of ' + esc(pair.exName) + unitGap(pair.ex)", js, fixed = TRUE))
  expect("Round 119 I-243: every hint names the one place where the direction test is switched on and its prevalence entered (three places named three different ones)",
    lengths(regmatches(js, gregexpr("STEIGER_WHERE", js, fixed = TRUE))) >= 4L && !grepl("entered on the Check step)", js, fixed = TRUE) && !grepl("' Enter it on the next step.'", js, fixed = TRUE) &&
      !grepl("direction test in the IVW card on the Methods screen", js, fixed = TRUE))
  expect("Round 119 I-244: Publication readiness says RE-RUN ADVISED, not READY, for results of an earlier build, a run that dropped methods, or data that fail the checks",
    grepl("if (staleWhy) { R.forEach((k) => { if (k[1] === 'READY') { k[1] = 'RE-RUN ADVISED'; k[2] = 0; }", js, fixed = TRUE) && grepl("(pay.earlier && pay.earlier.dropped && pay.earlier.dropped.length)", js, fixed = TRUE))
  expect("Round 119 I-245 card: the Home card names the sensitivity sets apart from the pairs", grepl("(s.sens ? ' ", js, fixed = TRUE) && grepl("' sensitivity set' + (s.sens === 1 ? '' : 's')", js, fixed = TRUE))
  expect("Round 119 I-248: the in-app scatter plot has tick values and both axis titles", grepl("const TX = niceTicks(0, xm), TY = niceTicks(ymin, ymax)", js, fixed = TRUE) && grepl(">Variant effect on ' + esc(pr.exName || 'the exposure')", js, fixed = TRUE) && grepl(">Effect on ' + esc(pr.outName || 'the outcome')", js, fixed = TRUE))
  expect("Round 119 I-251, I-254: the grid choices and the list of runs show a failure (the job's error) or a 3-minute timeout instead of waiting for ever; the run list says Loading and explains an empty list",
    grepl("if (!on && jt === 'grid_options' && G.open && !G.opt) G.msg =", js, fixed = TRUE) && grepl("The choices of the grid did not arrive within 3 minutes.", js, fixed = TRUE) &&
      grepl("if (jt === 'compare_list' && S.cr && !on) { S.cr.loading = false;", js, fixed = TRUE) && grepl("The list of runs did not arrive within 3 minutes.", js, fixed = TRUE) &&
      grepl("Loading the runs", js, fixed = TRUE) && grepl("so there is nothing to compare. Run a sensitivity set or another pair first", js, fixed = TRUE) && grepl("C.loading = false; C.runs = m.ok", js, fixed = TRUE))
  expect("Round 119 I-253: the clicked card (or the first one on screen) keeps its place across a render, set after the plotly figures are drawn",
    grepl("drawPly();   // Round 110: the interactive figures (plotly) are drawn into their boxes after every render\n  uiAnchor(r, keep);", js, fixed = TRUE) && grepl("S._lastActEl = e.target;", js, fixed = TRUE))
  expect("Round 119 I-255: the page still listens for typing and changes (a trailing comment had swallowed both listeners)",
    grepl("r.addEventListener('click', onClick); r.addEventListener('input', onInput); r.addEventListener('change', onChange);", js, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-256 to I-261): the Instrument review screen (live test of build 80) and the end of every background task's wait
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const grabC = (n) => { const i = src.indexOf('const ' + n + ' = {'); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 2); };
const out = {}; global.esc = (s) => String(s);
try { eval(grab('forestSvg')); const svg = forestSvg([{ label: 'Primary: ambiguous palindromic variants dropped', est: 0.37, lo: 0.24, hi: 0.5, n: 30, primary: true }, { label: 'All palindromic variants kept (action 1)', est: 0.46, lo: 0.15, hi: 0.78, n: 34 }], {});
  out.wrap = svg.indexOf('palindromic va...') < 0 && svg.indexOf('<tspan x="4" dy="12">variants dropped</tspan>') >= 0; } catch (e) { out.wrap = 'missing ' + e.message; }
global.S = { genesBusy: true, popBusy: true, pkgBusy: true, scrBusy: 'k', sensBusy: 'harm', outBusy: true, mvoBusy: 'a|b', mvoMsg: {}, ldsc: { P1: null }, bcml: null };
try { eval(grabC('JOB_END').replace('const JOB_END', 'global.JOB_END') + grab('jobBusy')); out.keys = Object.keys(JOB_END).sort();
  ['genes_lookup', 'pop_closest', 'build_package', 'screen_run', 'run_harm', 'run_outliers', 'mv_corr', 'ldsc', 'bidir_cml'].forEach((k) => jobBusy(k, false, 'it stopped'));
  out.ended = !S.genesBusy && !S.popBusy && !S.pkgBusy && !S.scrBusy && !S.sensBusy && !S.outBusy && !S.mvoBusy && S.mvoMsg['a|b'] === 'it stopped' && S.ldsc.P1.msg === 'it stopped' && !S.ldsc.P1.busy && Array.isArray(S.bcml);
} catch (e) { out.keys = 'missing ' + e.message; }
global.METHODS = [{ id: 'presso', built: true }]; global.notChecked = () => true; global.methodState = () => ({ st: 'locked', why: 'The data are not checked yet. Go back to Check first.' });
try { eval(grab('detWhy')); S.detOff = []; out.why = [detWhy({ estimates: [{}] }, 'presso'), detWhy(null, 'presso')]; } catch (e) { out.why = 'missing'; }
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  r <- tryCatch(jsonlite::fromJSON(o), error = function(e) list())
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  acts <- unique(c(regmatches(app, gregexpr('(?<=bg_go\\(")[a-z_]+', app, perl = TRUE))[[1]], regmatches(app, gregexpr("(?<=BG_ACTIONS\\$)[a-z_]+(?= <- function)", app, perl = TRUE))[[1]]))
  expect("Round 119 I-256: the palindromic comparison table has real space between its columns (the numbers ran together)",
    grepl('<table class="mono" style="font-size:11px;border-collapse:separate;border-spacing:14px 3px;', js, fixed = TRUE))
  expect("Round 119 I-257: a long label of the small forest plot wraps onto a second line instead of being cut", isTRUE(r$wrap))
  expect("Round 119 I-258: on Instrument review a detector of a pair that has results is not called locked because the checks are not loaded there; a real lock reads on in lower case",
    is.character(r$why) && length(r$why) == 2L && !grepl("not checked yet", r$why[1]) && identical(r$why[2], "Cannot run for this pair: the data are not checked yet. Go back to Check first."))
  expect("Round 119 I-259: the side column of Instrument review takes the full width when it wraps, and the palindromic card is a full-width section like its neighbours",
    grepl('<aside style="flex:1 1 300px;min-width:0;display:flex;flex-direction:column;gap:16px">', js, fixed = TRUE) &&
      grepl('<section style="box-sizing:border-box;width:100%;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:8px"><div style="font-weight:600">Palindromic variants</div>', js, fixed = TRUE))
  expect("Round 119 I-260: the nearest-gene lookup stops waiting when its task fails or after 3 minutes (it said Looking up for ever)",
    isTRUE(r$ended) && grepl("The nearest-gene lookup did not answer within 3 minutes.", js, fixed = TRUE))
  expect("Round 119 I-261: every background task of app.R (bg_go and BG_ACTIONS) has an entry in JOB_END that ends its wait on failure, and jobBusy runs it",
    length(acts) >= 22L && is.character(r$keys) && all(acts %in% r$keys) && grepl("if (!on && JOB_END[jt]) JOB_END[jt](msg);", js, fixed = TRUE))
  e2e <- tryCatch(paste(readLines(file.path(dirname(args_dir), "ci", "check_bundle_e2e.R"), warn = FALSE), collapse = "\n"), error = function(e) "")
  expect("Round 119 I-261: the moved-app test starts one of each kind of task the Results screens use (genes, outliers, a run without variants, grid choices, the run list, the reviewer check, the package)",
    all(vapply(c("genes_lookup", "run_outliers", "run_sens", "grid_options", "compare_list", "reviewer_check", "build_package", "validate", "run_pair"), function(x) grepl(sprintf('bg_start(h$dir, "%s"', x), e2e, fixed = TRUE), TRUE)))
})
local({
  # Round 119 (I-262 to I-267): Notes for the report (live test of build 80, Publish)
  ok <- list(sd = "4,5", un = "kg/m2", pe = "1", sc = "Locke 2015, Table 1", xu = "SD", br = "5", bc = "registry", ot = "OR", oe = "1.5", ci = "CI", ol = "1.3", oh = "1.7", opn = "5", opu = "kg/m2", os = "Smith 2019")
  c0 <- annot_pair_check(ok, unit_x = "")
  bad <- function(ch, ux = "") annot_pair_check(utils::modifyList(ok, ch), unit_x = ux)$errors
  expect("Round 119 I-264: each field is checked with its own message (SD and amount above 0, baseline 0 to 100, ratio above 0, lower < estimate < upper, numbers only, type and source required, a decimal comma read as a point)",
    !length(c0$errors) && identical(c0$rescale$sd, 4.5) && !is.null(bad(list(sd = "0"))$sd) && !is.null(bad(list(pe = "-1"))$pe) && !is.null(bad(list(br = "120"))$br) &&
      !is.null(bad(list(oe = "-0.2"))$oe) && !is.null(bad(list(ol = "1.6"))$ol) && !is.null(bad(list(sd = "abc"))$sd) && grepl("must be a number", bad(list(oe = "1.5x"))$oe) &&
      !is.null(bad(list(ot = ""))$ot) && !is.null(bad(list(os = ""))$os) && !is.null(bad(list(un = ""))$un) && !is.null(bad(list(xu = ""))$xu) && is.null(bad(list(xu = ""), ux = "SD")$xu))
  se <- annot_pair_check(utils::modifyList(ok, list(ci = "SE", ol = "", oh = "", ose = "0.07")))
  expect("Round 119 I-266: with an SE instead of a CI the interval is computed as exp(log(est) +/- 1.96 SE) and marked as computed; it is never filled without an SE",
    !length(se$errors) && abs(se$obs$lo - exp(log(1.5) - stats::qnorm(0.975) * 0.07)) < 1e-12 && grepl("computed from the SE", se$obs$ci_from) &&
      !is.null(annot_pair_check(utils::modifyList(ok, list(ci = "SE", ol = "", oh = "", ose = "")))$errors$ose) && !is.null(annot_pair_check(utils::modifyList(ok, list(ol = "", oh = "")))$errors$ol))
  cv <- obs_convert(list(type = "OR", est = 1.5, lo = 1.3, hi = 1.7, per_n = 5, per_unit = "kg/m2"), list(sd = 4.5, unit = "kg/m2"), TRUE)
  cv2 <- obs_convert(list(type = "OR", est = 1.5, lo = 1.3, hi = 1.7, per_n = 5, per_unit = "kg"), list(sd = 4.5, unit = "kg/m2"), TRUE)
  expect("Round 119 I-265: an observational OR of 1.5 per 5 kg/m2 is 1.44 per SD of 4.5 kg/m2 (OR^(SD/per)); with other units, or no SD, no conversion is made and the reason is given",
    isTRUE(cv$ok) && round(cv$est, 2) == 1.44 && isFALSE(cv2$ok) && grepl("differs", cv2$why) && isFALSE(obs_convert(list(type = "OR", est = 1.5, per_n = 5, per_unit = "kg/m2"), list(), TRUE)$ok))
  cx <- list(p = list(ex = "demo:x", folder = "P01_x", exName = "X", outName = "Y"), ce = data.frame(method = "ivw_mre", estimand = "causal_effect", estimate = 0.1, ci_lower = 0.05, ci_upper = 0.15, scale = "log_or", ci_level = 0.95, stringsAsFactors = FALSE))
  rsd <- rescale_facts(cx, list(rescale = list(P01_x = c0$rescale))); run <- rescale_facts(cx, list(rescale = list(P01_x = utils::modifyList(c0$rescale, list(xunit = "unknown")))))
  expect("Round 119 I-262: for a dataset that records no unit, the analyst's answer per SD applies the rescaling; not known leaves it out and says why",
    !is.null(rsd$rows) && any(grepl("per 1 kg/m2", rsd$rows$rescaling)) && (is.null(run$rows) || !any(grepl("kg/m2 of the exposure", run$rows$rescaling))) && any(grepl("was not applied", run$text)) &&
      length(annot_pair_check(utils::modifyList(ok, list(xu = "unknown")))$warn) == 1L)
  h <- studio_new("R119 notes pair"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  e1 <- tryCatch(annot_set(h, "pair", "P01_x", utils::modifyList(ok, list(os = ""))), error = function(e) e); a1 <- annot_get(h)
  annot_set(h, "pair", "P01_x", ok); a2 <- annot_get(h)
  expect("Round 119 I-263: a pair's notes with one bad field save nothing (the rescaling was kept while the observational estimate was dropped) and say which field; a good set saves both",
    inherits(e1, "annot_fields") && !is.null(e1$fields$os) && !length(a1$rescale) && !length(a1$obs) && identical(a2$rescale$P01_x$sd, 4.5) && identical(a2$obs$P01_x$per_unit, "kg/m2"))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); sc <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-263, I-266: the panel sends every field in one save, stays open with a message at each failed field, gives a guidance line per block and an Example that only sets placeholders",
    grepl("send('annot_save', { what: 'pair', key: p.folder, value: v });", js, fixed = TRUE) && grepl("const open = (S.anOpen || {})[f] || Object.keys(FE).length;", js, fixed = TRUE) &&
      grepl("Nothing was saved: ", js, fixed = TRUE) && grepl("cohort table or supplement", js, fixed = TRUE) && grepl("registry or GBD estimate", js, fixed = TRUE) &&
      grepl("same exposure unit", js, fixed = TRUE) && grepl("inp(id + '_' + k, val, ex && eph ? eph : ph, w)", js, fixed = TRUE) && grepl("if the paper gives an SE or a P value instead, choose that", js, fixed = TRUE))
  expect("Round 119 I-267: a dataset the earlier-evidence check skips is named with its reason (an imported file without a GWAS trait name is not called simulated); Instrument review shows the study's data note",
    grepl('"no GWAS trait name recorded; add it on Data to check it"', sc, fixed = TRUE) && !grepl("simulated or without a trait name", js, fixed = TRUE) && grepl("|| S.screen === 'outliers';", js, fixed = TRUE))
})
local({
  # Round 119 (I-268 to I-271): Publish (live test of build 80)
  h0 <- studio_new("R119 plan before"); on.exit(DBI::dbDisconnect(h0$con), add = TRUE)
  pr0 <- protocol_write(h0, list(list(ex = "expA", out = "outB", methods = list("ivw_mre"))))
  h1 <- studio_new("R119 plan after"); on.exit(DBI::dbDisconnect(h1$con), add = TRUE)
  r <- studio_run(h1, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre"), idx = 1L, params = list(ci_level = 0.95))
  pr1 <- protocol_write(h1, list(list(ex = "expA", out = "outB", methods = list("ivw_mre"))))
  md1 <- paste(readLines(file.path(h1$dir, unlist(pr1$files)[1]), warn = FALSE), collapse = "\n"); md0 <- paste(readLines(file.path(h0$dir, unlist(pr0$files)[1]), warn = FALSE), collapse = "\n")
  dt1 <- deviation_text(pr1, NULL); dt0 <- deviation_text(pr0, NULL); sc <- annot_screen(h1)
  expect("Round 119 I-268: a plan written once the study has results is labelled post hoc in its file, the report sentence and on the screen; one written before stays 'before any result'",
    isTRUE(pr1$post_hoc) && !isTRUE(pr0$post_hoc) && grepl("(written after the results, post hoc)", md1, fixed = TRUE) && grepl("not a pre-registered plan", md1, fixed = TRUE) &&
      !grepl("before any result", md1, fixed = TRUE) && grepl("before any result", md0, fixed = TRUE) && grepl("post hoc", dt1, fixed = TRUE) && grepl("before any result", dt0, fixed = TRUE) &&
      isTRUE(sc$has_results) && isTRUE(sc$protocol$post_hoc) &&
      grepl('if (isTRUE(plan$protocol$post_hoc)) "after the results (post hoc; not pre-registered)"', paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  gd <- tryCatch(paste(readLines(file.path(dirname(dirname(args_dir)), "docs", "USER_GUIDE.md"), warn = FALSE), collapse = "\n"), error = function(e) "")
  ei <- regmatches(js, regexpr("const EXPORT_ITEMS = \\[[^;]*;", js)); app_order <- regmatches(ei, gregexpr("(?<=\\[')[a-z]+(?=', ')", ei, perl = TRUE))[[1]]
  gl <- regmatches(gd, gregexpr("(?m)^\\| (Full report|Figures|Supplement workbook|Draft Methods, Results and Limitations|STROBE-MR checklist|Citations|Scripts and data tables|Palindromic-variant comparison|Instrument screen|Reproducibility capsule) \\|", gd, perl = TRUE))[[1]]
  expect("Round 119 I-268 screen: a study with results and no plan says that a plan written now is dated after the results",
    grepl("No plan was saved before this run. A plan written now is dated after the results and is labelled as such in the package.", js, fixed = TRUE))
  expect("Round 119 I-269: the Figures item names the study design diagram (Figure 1) and the items follow the guide's order (Full report first)",
    grepl("'The study design diagram (Figure 1), then forest and scatter plots for every pair", js, fixed = TRUE) && identical(app_order, c("report", "figs", "tables", "text", "strobe", "refs", "scripts", "pal", "screen", "capsule")) &&
      length(gl) == 10L && grepl("Full report", gl[1], fixed = TRUE) && grepl("Scripts and data tables", gl[7], fixed = TRUE))
  expect("Round 119 I-270: Build package is the filled main button and the folder button is secondary",
    grepl("'<button type=\"button\" class=\"cta\" data-a=\"build_package\" ' + (canBuild ? '' : 'disabled') + ' style=\"height:48px;border-radius:12px;border:0;background:' + (canBuild ? 'var(--accent)'", js, fixed = TRUE) &&
      grepl("'<button type=\"button\" data-a=\"folder\" style=\"' + BTN2 + ';height:40px\">'", js, fixed = TRUE) && !grepl("cta(S.lab ? 'Download the study (.tar.gz)' : 'Show study folder', 'folder')", js, fixed = TRUE))
  expect("Round 119 I-271: the plan, notes, deviation and preset buttons use the standard button and chip styles (no browser default)",
    all(vapply(c("data-a=\"an_prot\" ' + (S.pairs.length ? '' : 'disabled') + ' style=\"' + BTN2", "data-a=\"an_save\" data-v=\"' + k + '\" style=\"' + BTN2", "data-a=\"an_dev\" data-v=\"' + i + '\" style=\"' + BTN2",
      "data-a=\"jp_new\" style=\"' + CHIP", "data-a=\"jp_edit\" data-v=\"' + esc(jp.name) + '\" style=\"' + BTN2"), function(x) grepl(x, js, fixed = TRUE), TRUE)))
})
local({
  # Round 119 (I-272): Run diagnostics starts a real background job (build 80 said "Rscript found" while every job died at start, I-224)
  op <- options(mrgui.engine_dir = args_dir); on.exit(options(op), add = TRUE); real <- default_rscript; on.exit(assign("default_rscript", real, envir = globalenv()), add = TRUE)
  g <- diag_job_check(timeout = 60)
  assign("default_rscript", function() file.path(tempdir(), "no such Rscript"), envir = globalenv()); b1 <- diag_job_check(timeout = 20)
  b2 <- list(ok = FALSE, detail = "ldpaths: No such file or directory")
  if (.Platform$OS.type == "unix") { fk <- tempfile("Rscript-"); writeLines(c("#!/bin/sh", "echo '/Users/runner/work/x/lib/R/etc/ldpaths: No such file or directory' >&2", "exit 127"), fk); Sys.chmod(fk, "755")
    assign("default_rscript", function() fk, envir = globalenv()); b2 <- diag_job_check(timeout = 20) }
  assign("default_rscript", real, envir = globalenv())
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); fc <- diag_font_check()
  expect("Round 119 I-272: the diagnostics job check passes when a job really starts, and fails with the log when the launcher is missing or R dies at start (build 80's ldpaths error)",
    isTRUE(g$ok) && grepl("finished in", g$detail) && isFALSE(b1$ok) && grepl("background tasks", b1$detail) && grepl("no such Rscript", b1$detail, fixed = TRUE) &&
      isFALSE(b2$ok) && grepl("ldpaths: No such file or directory", b2$detail, fixed = TRUE))
  expect("Round 119 I-272: Settings runs the deep checks (job and fonts); the start-up check stays fast; the font check draws a PDF",
    grepl("run_diagnostics(net = !isTRUE(settings_read()$offline), deep = TRUE)", ap, fixed = TRUE) && !any(vapply(run_diagnostics(fast = TRUE), function(z) z$name, "") %in% c("Background tasks start", "Figure fonts")) &&
      isTRUE(fc$ok) && grepl("test PDF was drawn", fc$detail) && grepl("case 'diag': S.diagRun = null; S.diagBusy = true;", paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"), fixed = TRUE))
})
local({
  # Round 119 (I-273 to I-275): Home cards and the complete-GWAS card (live test of build 80)
  rt <- file.path(tempfile("r273-"), "MR Studio"); dir.create(rt, recursive = TRUE)
  mk <- function(name, folders, sens = character(), planned = length(folders), job = FALSE) {
    h <- studio_new(name, root = rt); on.exit(DBI::dbDisconnect(h$con))
    for (f in folders) { d <- file.path(h$dir, "03_pairs", f, "04_tables"); dir.create(d, recursive = TRUE); writeLines("method,estimate", file.path(d, "ivw_estimates.csv")) }
    ui_state_set(h$con, "pairs", lapply(seq_len(planned), function(i) list(ex = paste0("lib:X", i), out = "lib:Y", exName = paste0("X", i), outName = "Y")))
    ui_state_set(h$con, "sens", lapply(sens, function(s) list(folder = s)))
    if (job) { j <- file.path(h$dir, ".engine", "jobs", "screen_run_20261215-102501_9036"); dir.create(j, recursive = TRUE); file.create(file.path(j, "job.log"))
      writeLines(sprintf('{"state":"running","t":"screen_run","started":"%s"}', format(Sys.time() - 600, "%Y-%m-%d %H:%M:%S")), file.path(j, "status.json")) }
  }
  mk("Three pairs", c("P01_a__to__y", "P02_b__to__y", "P03_c__to__y"))
  mk("One pair two sets", c("P01_a__to__y", "P02_a-without-1__to__y", "P03_a-without-2__to__y"), sens = c("P02_a-without-1__to__y", "P03_a-without-2__to__y"), planned = 1L)
  mk("Set up only", character(), planned = 1L, job = TRUE)
  ov <- studies_overview(rt); g <- function(n) ov[[which(vapply(ov, function(s) s$name, "") == n)]]
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-273: a study with three pairs shows three; one pair with two runs without chosen variants shows 1 pair and 2 sensitivity sets (build 80 said 3 pairs), and more than one run pair offers Benjamini-Hochberg",
    g("Three pairs")$pairs == 3L && g("Three pairs")$sens == 0L && g("One pair two sets")$pairs == 1L && g("One pair two sets")$sens == 2L &&
      grepl("(S.pairs.filter((p) => p.folder).length > 1 ? '<label style=\"display:flex;gap:8px;align-items:center;margin-top:10px\"><input type=\"checkbox\" id=\"an_bh\"", js, fixed = TRUE))
  expect("Round 119 I-274: a study whose job died before starting is not RUNNING, and its card says the pair is set up but not run (build 80: RUNNING, 0 pairs)",
    identical(g("Set up only")$status, "DRAFT") && g("Set up only")$pairs == 0L && g("Set up only")$planned == 1L &&
      grepl("(!s.pairs && s.planned ? s.planned + ' pair' + (s.planned === 1 ? '' : 's') + ' set up, not run yet'", js, fixed = TRUE))
  nj <- tempfile(fileext = ".js"); writeLines(c(
    "const src = require('fs').readFileSync(process.argv[2], 'utf8');",
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const i0 = src.indexOf('const BTN2 = '); eval(src.slice(i0, src.indexOf(String.fromCharCode(39) + ';', i0) + 2).replace('const BTN2', 'global.BTN2'));",
    "global.S = { cat: { exposures: [{ id: 'lib:A', src: 'imported' }], outcomes: [{ id: 'lib:B', src: 'OpenGWAS' }] }, fgjobs: [] }; global.esc = (x) => String(x); global.send = () => {};",
    "eval(grab('ogCount') + ';' + grab('fullGwasSections') + '; global.F = fullGwasSections;');",
    "const need = (id) => [{ role: 'exposure', name: 'A', id: null, trait: 'A' }, { role: 'outcome', name: 'B', id: id, trait: 'B' }];",
    "S.fullst = { P1: { ok: false, why: 'opengwas', need: need('ieu-a-7'), linked: [] }, P2: { ok: false, why: 'opengwas', need: need(null), linked: [] } };",
    "const a = F({ folder: 'P1', ex: ['lib:A'], out: ['lib:B'] }), b = F({ folder: 'P2', ex: ['lib:A'], out: ['lib:B'] });",
    "console.log(JSON.stringify([/data-a=\"fg_open\" data-v=\"ieu-a-7\"/.test(a), /with the button below/.test(a), /data-a=\"fg_open\"/.test(b), /data-a=\"nav\" data-v=\"library\"/.test(b), /here;/.test(a + b)]));"), nj)
  o <- tryCatch(system2("node", c(nj, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), error = function(e) "")
  expect("Round 119 I-275: the complete-GWAS card always gives its action: a download button when the OpenGWAS dataset is known, else a button to the Data library (never 'here' with nothing to press)",
    identical(paste(o, collapse = ""), "[true,true,false,true,false]"))
  unlink(dirname(rt), recursive = TRUE)
})
local({
  # Round 119 (I-276): sweep of engine messages whose fields the screen dropped (I-275 root cause: full_status kept only ok and why)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-276: the screen keeps what the engine sends: the traits to download and linked GWAS (full_status), the MR-cML reason, a failed guide opening with its address, a reused sensitivity result",
    grepl("S.fullst[m.folder] = { ok: !!m.ok, why: m.why || '', need: [].concat(m.need || []), linked: [].concat(m.linked || []) };", js, fixed = TRUE) &&
      grepl("S.bcmlMsg = m.msg || '';", js, fixed = TRUE) && grepl("(S.bcmlMsg ? '<div style=\"font-size:13px;color:var(--warn)\">Bidirectional MR-cML: ' + esc(S.bcmlMsg)", js, fixed = TRUE) &&
      grepl("m.ok === false ? { kind: 'warn', msg: 'The user guide could not be opened in a browser. Open this address yourself: ' + (m.url", js, fixed = TRUE) &&
      grepl('ev("guide_opened", ok = !inherits(r, "error"), url = url)', ap, fixed = TRUE) && grepl("(m.reused ? ' (the same settings had been run before, so the saved result was used)' : '')", js, fixed = TRUE))
})
local({
  # Round 119 (I-277, I-278): same-class sweep of the live-test bugs (pair counts; promised controls)
  rt <- file.path(tempfile("r277-"), "MR Studio"); dir.create(rt, recursive = TRUE)
  h <- studio_new("One pair two sets", root = rt); for (f in c("P01_a__to__y", "P02_a-without-1__to__y", "P03_a-without-2__to__y")) dir.create(file.path(h$dir, "03_pairs", f), recursive = TRUE)
  ui_state_set(h$con, "sens", list(list(folder = "P02_a-without-1__to__y"), list(folder = "P03_a-without-2__to__y"))); DBI::dbDisconnect(h$con)
  ri <- tryCatch(remove_preview("studies", list("One pair two sets"), rt), error = function(e) NULL)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-277: every place that counts a study's pairs leaves sensitivity sets apart (Home card, last-study card, Studies list, the remove dialog)",
    !is.null(ri) && identical(ri[[1]]$pairs, 1L) && grepl("const pairsTxt = (s) =>", js, fixed = TRUE) && grepl("' + pairsTxt(last) + ' in this study folder. '", js, fixed = TRUE) &&
      length(gregexpr("+ pairsTxt(s) +", js, fixed = TRUE)[[1]]) == 2L && !grepl("plural(s.pairs, 'pair')", js, fixed = TRUE) && !grepl("last.pairs + ' pair'", js, fixed = TRUE))
  nj <- tempfile(fileext = ".js"); writeLines(c(
    "const src = require('fs').readFileSync(process.argv[2], 'utf8');",
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const i0 = src.indexOf('const POPN = '); eval(src.slice(i0, src.indexOf('};', i0) + 2).replace('const POPN', 'global.POPN'));",
    "global.S = { ldscRef: { official: false, computed: [] }, ldacc: {} }; global.esc = (x) => String(x); global.send = () => {};",
    "eval(grab('ldscFetchUi') + ';' + grab('ldrefState') + '; global.L = ldrefState;');",
    "const run = (pop, panel, needs) => L('mrlap', { folder: 'P1' }, { anc: { pop: pop, fixed: true, needs: needs, avail: { [pop]: { panel: panel } } } }).html;",
    "const a = run('EUR', false, { scores: true }), b = run('EUR', true, { scores: true }), c = run('EAS', false, { scores: true }), d = run('EAS', true, { scores: true });",
    "console.log(JSON.stringify([/data-a=\"ldsc_fetch\"/.test(a), /ldsc_compute/.test(a), /needs the 1000 Genomes European panel/.test(a), /data-a=\"ldsc_fetch\"/.test(b) && /ldsc_compute/.test(b), /panel is not installed/.test(c), /ldsc_compute/.test(d), /download or compute them below/.test(a + b + c + d)]));"), nj)
  o <- tryCatch(system2("node", c(nj, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), error = function(e) "")
  expect("Round 119 I-278: the LD reference line always has its control: the European scores can be downloaded without the panel, computing them says the panel is needed, other ancestries get Compute or the panel message",
    identical(paste(o, collapse = ""), "[true,false,true,true,true,true,false]"))
  unlink(dirname(rt), recursive = TRUE)
})
local({
  # Round 119 (I-279 to I-281): sweep of stale flags, readiness labels and labels derived from dataset metadata
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  nj <- tempfile(fileext = ".js"); writeLines(c(
    "const src = require('fs').readFileSync(process.argv[2], 'utf8');",
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "global.S = { facts: null, factsBusy: true }; eval(grab('notChecked') + '; global.nc = notChecked;');",
    "const i0 = src.indexOf(\"  if (m.built && notChecked()) return\"); const line = src.slice(i0, src.indexOf('\\n', i0));",
    "const f = new Function('m', 'notChecked', 'S', line + ' return null;'); const a = f({ built: true }, nc, S); S.factsBusy = false; const b = f({ built: true }, nc, S);",
    "console.log(JSON.stringify([a.why, b.why]));"), nj)
  o <- tryCatch(system2("node", c(nj, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), error = function(e) "")
  expect("Round 119 I-279: while a study opened from the list is being checked, Methods says so instead of 'not checked yet, go back to Check'",
    identical(paste(o, collapse = ""), '["The data are being checked; this opens when the check is done.","The data are not checked yet. Go back to Check first."]') &&
      grepl("(S.factsBusy ? '<div role=\"status\" style=\"padding:14px 16px;border-radius:14px;background:var(--panel2);border:1px solid var(--line);color:var(--mute)\">Checking the data of this study again", js, fixed = TRUE))
  expect("Round 119 I-280: the Units check is for review, not a pass, when a real exposure has no stated unit, and it says where to give it",
    grepl("!unitOf(x.ex_id)) ? 'REVIEW' : 'PASS']);", js, fixed = TRUE) && grepl("give it, or say what the effects are per, in Notes for the report on Publish.", js, fixed = TRUE))
  expect("Round 119 I-281: a multivariable pair of library datasets is not taken for simulated data (its exposure ids are a list)",
    grepl('simulated = isTRUE(p$simulated) || !all(startsWith(as.character(unlist(p$ex %||% "")), "lib:")),', rc, fixed = TRUE) &&
      isFALSE(isTRUE(FALSE) || !all(startsWith(as.character(unlist(list("lib:A", "lib:B"))), "lib:"))) && isTRUE(!all(startsWith(as.character(unlist(list("lib:A", "demo:b"))), "lib:"))))
})
expect("Round 119 I-285/I-286 (walk-through): a plan written on Publish records the methods each pair ran (not the locked Methods step), the deviation list names methods, and the screen row reads Planned / Done",
  { dv <- deviation_rows(h119, list(list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger", "wm"), pthr = 5e-8, ci = 0.95))), list())
    js <- js119; ps <- regmatches(js, regexpr("function planSpec\\(i\\) \\{[^\\n]*\\n[^\\n]*\\n[^\\n]*\\n[^\\n]*\\n\\}", js, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(c("let S = { pairs: [{ ex: 'a', out: 'b', folder: 'P1' }], payloads: { P1: { methods_run: ['ivw_mre', 'egger', 'loo', 'nope'] } } };",
      "const METHODS = [{ id: 'ivw_mre', built: true }, { id: 'egger', built: true }];", "function pairSpec(i) { return { i: i, methods: ['loo'] }; }", ps,
      "const a = planSpec(0).methods; S.payloads.P1.methods_run = []; const b = planSpec(0).methods; console.log(JSON.stringify([a, b]));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    nrow(dv) >= 1L && grepl("IVW (multiplicative random effects)", dv$planned[1], fixed = TRUE) && !grepl("ivw_mre", dv$done[1], fixed = TRUE) && grepl("Weighted median", dv$done[1], fixed = TRUE) &&
      identical(sort(o[[1]]), c("egger", "ivw_mre", "loo")) && identical(o[[2]], "loo") &&
      grepl("send('protocol_write', { pairs: S.pairs.map((p, i) => planSpec(i)) })", js, fixed = TRUE) && grepl("'. Planned: ' + esc(d.planned) + '. Done: '", js, fixed = TRUE) })
expect("Round 119 I-283/I-284 (walk-through): the leave-one-out tile takes a full row, and Results names the sensitivity sets of the pair with their IVW estimates",
  grepl("looTile(pay, tile).replace('<div style=\"', '<div style=\"grid-column:1 / -1;') + '</div>' + sensNote(pair);", js119, fixed = TRUE) &&
  grepl("function sensNote(pair) {", js119, fixed = TRUE) && grepl("Sensitivity sets of this pair (", js119, fixed = TRUE) && grepl("Compare them in Review instruments", js119, fixed = TRUE))
expect("Round 119 I-287 (walk-through): the leave-one-out plot fits its left margin to the widest label, so 'without rs12049261 (pal.)' is not cut at the image edge",
  { lf <- data.frame(id = c("rs12049261", "rs1", "rs22"), loo_b = c(0.9, 1, 1.1), loo_se = c(0.4, 0.4, 0.4)); attr(lf, "pal") <- "rs12049261"
    f <- tempfile(fileext = ".png"); grDevices::png(f, width = 174, height = 60, units = "mm", res = 150, type = "cairo")
    r <- tryCatch({ .draw_loo(lf, list(b = 1, lo = 0.3, hi = 1.7), 1.96, "odds ratio (log scale)", ratio = TRUE); TRUE }, error = function(e) FALSE); grDevices::dev.off()
    img <- png::readPNG(f); edge <- img[, 1:3, 1:3, drop = FALSE]
    r && min(edge) > 0.6 && any(grepl("labels = lab, tick = FALSE, cex.axis = 0.85", readLines(file.path(args_dir, "report_core.R"), warn = FALSE), fixed = TRUE)) })
expect("Round 119 I-288/I-289 (walk-through): two pairs left out with the same reason stay two entries named by pair, and the data validation line does not read as a count of the items above it",
  { lo <- regmatches(js119, regexpr("function leftOutTitle\\(\\) \\{[^\\n]*\\n[^\\n]*\\}", js119, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("let S = { factErr: [] };", lo, "S.factErr = Array.from(new Set(['A \\u2192 B: Offline mode is on.', 'C \\u2192 D: Offline mode is on.']));",
      "console.log(JSON.stringify([S.factErr.length, leftOutTitle()]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    o[[1]] == 2 && grepl("^2 pairs left out: A .+ B; C .+ D$", o[[2]]) &&
      lengths(regmatches(js119, gregexpr("S.revErr.push(p.exName + ' ", js119, fixed = TRUE))) == 3L &&
      grepl("plural(i.length, 'information note') + ' (not listed here; Show all checks lists them). '", js119, fixed = TRUE) &&
      !grepl("plural(i.length, 'note') + ' for the report.", js119, fixed = TRUE) })
expect("Round 119 I-290 (walk-through): MR-Egger (SIMEX) added by the I2GX rule is stated in the plan and is not reported as a deviation with no reason; another added method still is",
  { d0 <- deviation_rows(h119, list(list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger", "egger_simex"), pthr = 5e-8, ci = 0.95))), list())
    d1 <- deviation_rows(h119, list(list(p = list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger", "egger_simex", "wm"), pthr = 5e-8, ci = 0.95))), list())
    pl <- protocol_lines(h119, list(list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "egger"))), list(), "now")
    pl2 <- protocol_lines(h119, list(list(ex = "lib:Insom alzh", out = "lib:Alzh Insom noproxy", methods = list("ivw_mre", "wm"))), list(), "now")
    nrow(d0) == 0L && nrow(d1) == 1L && grepl("Weighted median", d1$done[1], fixed = TRUE) && !grepl("SIMEX", d1$done[1], fixed = TRUE) &&
      any(grepl("SIMEX correction is added to every pair with MR-Egger whose I2GX is below 0.9", pl, fixed = TRUE)) && !any(grepl("SIMEX", pl2, fixed = TRUE)) })
expect("Round 119 I-291 (walk-through): a binary GWAS with effects on the 0/1 scale (BOLT-LMM style) is flagged from its case counts; log odds ratios of the same design are not, and OpenGWAS case counts reach the check",
  { set.seed(7); m <- 60; f <- runif(m, 0.05, 0.5); N <- 480000; kc <- 6900; kn <- N - kc; k <- kc / N
    se_lin <- sqrt(k * (1 - k)) / sqrt(2 * f * (1 - f) * N); se_lor <- 1 / sqrt(k * (1 - k) * 2 * f * (1 - f) * N)
    mk <- function(se) data.frame(snp = paste0("rs", 1:m), chr = "1", pos = 1:m, ea = "A", oa = "G", eaf = f, beta = rnorm(m, 0, se), se = se, p = 0.5, stringsAsFactors = FALSE)
    fa <- list(kind = "binary", ncase = kc, ncontrol = kn)
    r1 <- dataset_validate(mk(se_lin), fa); r2 <- dataset_validate(mk(se_lor), fa); r3 <- dataset_validate(mk(se_lin), list(kind = "binary"))
    any(r1$code == "B10" & r1$level == "REVIEW") && grepl("0/1 (linear) scale", r1$found[r1$code == "B10"], fixed = TRUE) && grepl("Lloyd-Jones", r1$action[r1$code == "B10"], fixed = TRUE) &&
      !any(r2$code == "B10") && !any(r3$code == "B10") &&
      grepl("f$ncase <- f$ncase %||% ds$recipe$source$ncase", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 119 I-292 (walk-through): a study opened straight on Results explains a Steiger test skipped for a missing prevalence, not 'Turn on the direction test'",
  { fn <- regmatches(js119, regexpr("function steigerNotRun\\(\\) \\{[\\s\\S]*?\\n\\}", js119, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const STEIGER_WHERE = 'on the Methods step'; const prevOk = (v) => v != null && v > 0; const steigerPair = () => ({ ok: true });",
      "let P = { folder: 'P1', ex: 'a', out: 'b', outName: 'CHD' }; const curPair = () => P;",
      "let S = { facts: null, steiger: false, methods: ['ivw_mre'], prev: {}, payloads: { P1: { estimates: [{ method: 'ivw_mre', scale: 'log_or' }] } } };", fn,
      "const a = steigerNotRun(); S.payloads.P1.estimates[0].scale = 'beta'; const b = steigerNotRun(); S.facts = [{ ex_id: 'a', out_id: 'b' }]; const c = steigerNotRun();",
      "console.log(JSON.stringify([a, b, c]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    grepl("^Needs the population prevalence of CHD", o[1]) && grepl("^It was not part of this run. The Check step", o[2]) && grepl("^Turn on the direction test", o[3]) })
expect("Round 119 I-291 option 3: the conversion formula on a known case (k = 0.2: beta 0.01 and SE 0.002 give log OR 0.0625 and SE 0.0125); the counts give k only when both are recorded",
  { cv <- scale_to_logodds(c(0.01, -0.02), c(0.002, 0.004), 0.2)
    isTRUE(all.equal(cv$beta, c(0.0625, -0.125))) && isTRUE(all.equal(cv$se, c(0.0125, 0.025))) &&
      isTRUE(all.equal(scale_counts(list(facts = list(ncase = 100, ncontrol = 400)))$k, 0.2)) && isTRUE(all.equal(scale_counts(list(facts = list(), source = list(ncase = "50", ncontrol = "150")))$k, 0.25)) &&
      is.null(scale_counts(list(facts = list(ncase = 100)))) && is.null(scale_counts(list(facts = list(ncase = 0, ncontrol = 10)))) })
s291 <- local({ set.seed(11); m <- 60; f <- runif(m, 0.05, 0.5); N <- 400000; kc <- 20000; kn <- N - kc; k <- kc / N
  se <- sqrt(k * (1 - k)) / sqrt(2 * f * (1 - f) * N)
  d <- data.frame(snp = paste0("rs", 1:m), chr = "1", pos = 1:m, ea = "A", oa = "G", eaf = f, beta = rnorm(m, 0, se), se = se, p = 0.5, n = N, stringsAsFactors = FALSE)
  mkds <- function(name, facts) { dir <- file.path(library_dir(), name); dir.create(dir, recursive = TRUE, showWarnings = FALSE); lib_table_write(d, dir, "standardised")
    rec <- list(trait = name, facts = facts, source = list(type = "import"), original = list(sha256 = paste0("sha-", name)), usable_as_outcome = TRUE)
    atomic_write_text(file.path(dir, "recipe.json"), jsonlite::toJSON(rec, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)); dir }
  list(d = d, k = k, kc = kc, kn = kn, dirA = mkds("Bin01 A", list(kind = "binary", ncase = kc, ncontrol = kn)), dirB = mkds("Bin01 B", list(kind = "binary"))) })
expect("Round 119 I-291 option 3: the 0/1 scale is found without the counts too; with the counts the row offers Convert, without them the offer is off and says why (and Convert refuses)",
  { rA <- dataset_validate(s291$d, list(kind = "binary", ncase = s291$kc, ncontrol = s291$kn)); rB <- dataset_validate(s291$d, list(kind = "binary"))
    hA <- rA$code == "B10" & rA$level == "REVIEW"; hB <- rB$code == "B10" & rB$level == "REVIEW"
    rows <- list(transform(rA, dataset = "A"), transform(rB, dataset = "B"))
    off <- scale_offers(c("lib:Bin01 A", "lib:Bin01 B"), list(`lib:Bin01 A` = library_recipe("Bin01 A"), `lib:Bin01 B` = library_recipe("Bin01 B")), rows, function(i) if (identical(i, "lib:Bin01 A")) "A" else "B")
    e <- err_of(library_scale_convert("Bin01 B"))
    any(hA) && grepl("Convert to log odds ratios", rA$action[hA], fixed = TRUE) && grepl("PMID 29429966", rA$action[hA], fixed = TRUE) &&
      any(hB) && grepl("Enter both counts with their source under Scale of binary effects", rB$action[hB], fixed = TRUE) &&
      length(off) == 2L && isTRUE(off[[1]]$can) && identical(off[[1]]$state, "flagged") && identical(off[[2]]$can, FALSE) && grepl("not recorded", off[[2]]$why, fixed = TRUE) &&
      grepl("not recorded", e, fixed = TRUE) && !file.exists(lib_table_path(s291$dirB, "standardised_scale01")) })
expect("Round 119 I-291 option 3: Convert writes log OR = beta / (k (1 - k)) into the library copy, keeps the original values, records the provenance, changes the cache key, and the check then says it is converted",
  { k0 <- ds_key(library_recipe("Bin01 A")); library_scale_convert("Bin01 A", confirmed = TRUE)
    rec <- library_recipe("Bin01 A"); dd <- lib_table_read(s291$dirA, "standardised"); orig <- lib_table_read(s291$dirA, "standardised_scale01"); a <- s291$k * (1 - s291$k)
    cv <- rec$scale_conversion; v <- dataset_validate_cached("Bin01 A")
    isTRUE(all.equal(dd$beta, s291$d$beta / a)) && isTRUE(all.equal(dd$se, s291$d$se / a)) && isTRUE(all.equal(orig$beta, s291$d$beta)) && identical(dd$p, s291$d$p) &&
      isTRUE(all.equal(as.numeric(cv$k), s291$k)) && grepl("PMID 29429966", cv$reference, fixed = TRUE) && grepl("beta / (k (1 - k))", cv$formula, fixed = TRUE) && nzchar(cv$date) &&
      identical(rec$scale_history[[1]]$action, "converted") && !identical(ds_key(rec), k0) && identical(k0, "sha-Bin01 A") &&
      any(v$code == "B10" & v$level == "INFO" & v$what == "Converted to log odds ratios") && !any(v$code == "B10" & v$level == "REVIEW") &&
      grepl("already converted", err_of(library_scale_convert("Bin01 A")), fixed = TRUE) })
expect("Round 119 I-291 option 3: results saved before the conversion are not touched (files the same, their record says as reported), a prepared complete-GWAS file is made again, and the screen marks the pair SCALE CHANGED until it runs again",
  { sd <- file.path(dirname(root), "st291"); pf <- file.path(sd, "03_pairs", "P01_x__to__y"); dir.create(file.path(pf, "01_data"), recursive = TRUE); dir.create(file.path(pf, "04_tables"))
    writeLines("method,b\nivw_mre,0.0021", file.path(pf, "04_tables", "estimates.csv")); h0 <- tools::md5sum(file.path(pf, "04_tables", "estimates.csv"))
    atomic_write_text(file.path(pf, "01_data", "dataset_scale.json"), '{"lib:Bin01 A":""}')
    pr <- file.path(sd, "02_datasets", "cause"); dir.create(pr, recursive = TRUE); writeLines("x", file.path(pr, "bin01_a.tsv.gz"))
    atomic_write_text(file.path(pr, "bin01_a_preparation.json"), '{"trait":"Bin01 A","dataset_sha256":"sha-Bin01 A"}')
    pc <- prep_current(sd, file.path("02_datasets", "cause", "bin01_a.tsv.gz"), library_recipe("Bin01 A"))
    pc0 <- prep_current(sd, file.path("02_datasets", "cause", "bin01_a.tsv.gz"), list(original = list(sha256 = "sha-Bin01 A")))
    sc <- pair_scale_read(sd, "P01_x__to__y"); now <- library_recipe("Bin01 A")$scale_conversion$date
    fn <- paste(regmatches(js119, regexpr("function scaleStale\\(pay, pair\\) \\{[\\s\\S]*?\\nfunction earlierNote", js119, perl = TRUE)), collapse = "")
    fn <- sub("\\nfunction earlierNote$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const esc = (s) => String(s);",
      sprintf("let S = { cat: { exposures: [], outcomes: [{ id: 'lib:Bin01 A', name: 'Bin01 A', conv: '%s' }] } };", now), fn,
      "const P = { folder: 'P01', ex: 'lib:Other', out: 'lib:Bin01 A' };",
      "const a = scaleNote({ ds_scale: { 'lib:Bin01 A': '' } }, P), b = scaleNote({ ds_scale: { 'lib:Bin01 A': S.cat.outcomes[0].conv } }, P), c = scaleNote({}, P);",
      "S.cat.outcomes[0].conv = ''; const d = scaleNote({ ds_scale: { 'lib:Bin01 A': '2026-12-15 10:00:00' } }, P), e = scaleNote({}, P);",
      "console.log(JSON.stringify([a, b, c, d, e]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    identical(unname(tools::md5sum(file.path(pf, "04_tables", "estimates.csv"))), unname(h0)) && identical(sc[["lib:Bin01 A"]], "") && isFALSE(pc) && isTRUE(pc0) &&
      grepl("SCALE CHANGED", o[1], fixed = TRUE) && grepl("after this pair ran, so these results still use the 0/1-scale values", o[1], fixed = TRUE) && grepl("Run the pair again", o[1], fixed = TRUE) &&
      identical(o[2], "") && grepl("SCALE CHANGED", o[3], fixed = TRUE) && grepl("the conversion was undone", o[4], fixed = TRUE) && identical(o[5], "") })
expect("Round 119 I-291 option 3: the report states the conversion and its formula with the reference, the limitation calls it an approximation, STROBE 6a and the package record it, as each pair ran it",
  { now <- library_recipe("Bin01 A")$scale_conversion$date
    cx1 <- list(list(pay = list(ds_scale = list(`lib:Bin01 A` = now)))); cx0 <- list(list(pay = list(ds_scale = list(`lib:Bin01 A` = ""))))
    m1 <- scale_methods_text(cx1); l1 <- scale_limitations(cx1); s1 <- scale_strobe_text(cx1)
    rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    grepl("converted to log odds ratios before the analysis, as log OR = beta / (k (1 - k)) and SE = se / (k (1 - k))", m1, fixed = TRUE) && grepl("[Lloyd-Jones 2018]", m1, fixed = TRUE) &&
      grepl("20,000 cases and 380,000 controls", m1, fixed = TRUE) && grepl("approximation", l1, fixed = TRUE) && grepl("share of cases is small and the effects are modest", l1, fixed = TRUE) &&
      grepl("PMID 29429966", s1, fixed = TRUE) && is.null(scale_methods_text(cx0)) && is.null(scale_limitations(cx0)) && identical(scale_strobe_text(cx0), "") &&
      identical(unname(cite_labels("lloydjones2018")), "Lloyd-Jones 2018") && identical(REFS$lloydjones2018$pmid, "29429966") &&
      grepl("scale_conversions.csv", rc, fixed = TRUE) && grepl("scale_limitations(ctxs)", rc, fixed = TRUE) && grepl("txt$methods <- c(txt$methods, scale_methods_text(ctxs))", rc, fixed = TRUE) })
expect("Round 119 I-291 option 3: Undo restores the original values exactly, keeps the history, and a pair that ran on the conversion is still reported as it ran",
  { cdate <- library_recipe("Bin01 A")$scale_conversion$date; library_scale_undo("Bin01 A")
    rec <- library_recipe("Bin01 A"); dd <- lib_table_read(s291$dirA, "standardised")
    u <- scale_used(list(list(pay = list(ds_scale = list(`lib:Bin01 A` = cdate))))); v <- dataset_validate_cached("Bin01 A")
    identical(dd$beta, s291$d$beta) && identical(dd$se, s291$d$se) && is.null(rec$scale_conversion) && !file.exists(lib_table_path(s291$dirA, "standardised_scale01")) &&
      identical(vapply(rec$scale_history, `[[`, "", "action"), c("converted", "undone")) && identical(ds_key(rec), "sha-Bin01 A") &&
      length(u) == 1L && isTRUE(all.equal(u[[1]]$k, s291$k)) && any(v$code == "B10" & v$level == "REVIEW") &&
      grepl("nothing to undo", err_of(library_scale_undo("Bin01 A")), fixed = TRUE) })
expect("Round 119 I-291 option 3: the Check step offers the button per dataset (off with its reason without counts), Undo for a converted one, and both go to the engine as a background task",
  { fn <- regmatches(js119, regexpr("function fmtK\\(k\\) \\{[\\s\\S]*?\\nfunction valRows", js119, perl = TRUE)); fn <- sub("\\nfunction valRows$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const esc = (s) => String(s); const BTN2 = 'b';",
      "let S = { valid: { scale: [{ id: 'lib:A', name: 'A', state: 'flagged', can: true, k: 0.05 }, { id: 'lib:B', name: 'B', state: 'flagged', can: false, why: 'The numbers of cases and controls are not recorded.' }, { id: 'lib:C', name: 'C', state: 'converted', date: '2026-12-15 10:00:00', k: 0.2 }] } };", fn,
      "console.log(JSON.stringify(scaleHtml()));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    grepl('data-a="scale_conv" data-v="lib:A" style="b;opacity:.5;cursor:not-allowed" disabled title="Tick that you checked the counts first">Convert to log odds ratios', o, fixed = TRUE) &&
      grepl('data-a="scale_conv" data-v="lib:B" style="b;opacity:.5;cursor:not-allowed" disabled title="The numbers of cases and controls are not recorded."', o, fixed = TRUE) &&
      grepl('data-a="scale_undo" data-v="lib:C"', o, fixed = TRUE) && grepl("k = 0.0500", o, fixed = TRUE) &&
      grepl("case 'scale_conv': case 'scale_undo': if (!v || S.scaleBusy) break;", js119, fixed = TRUE) && grepl('scale_convert = bg_go("scale_convert", a)', app119, fixed = TRUE) &&
      grepl("pair_scale_record(h$dir, r$pair_folder", app119, fixed = TRUE) })
expect("Round 119 I-291 option 3: a converted dataset makes a new joint set (MVMR) and the joint-set lookups are converted the same way; Undo gives the old key back",
  { k0 <- .mv_key("Bin01 A", root); library_scale_convert("Bin01 A", confirmed = TRUE); k1 <- .mv_key("Bin01 A", root); library_scale_undo("Bin01 A"); k2 <- .mv_key("Bin01 A", root)
    mv <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n")
    identical(k0, "sha-Bin01 A") && !identical(k1, k0) && identical(k2, k0) &&
      grepl("cvx <- ds[[k]]$recipe$scale_conversion; if (!is.null(cvx)) { cv <- scale_to_logodds(", mv, fixed = TRUE) && grepl("cvy <- od$recipe$scale_conversion; if (!is.null(cvy))", mv, fixed = TRUE) })
expect("Round 119 I-293: every reference cited in the report text is in the reference list (the Lloyd-Jones citation of a scale conversion had no entry); alone or in a group, only when bracketed, a GWAS reference without authors does not stop the package, and the BibTeX and RIS files are written for every reference (the new entry lacked its DOI)",
  { a <- cited_ref_ids("were converted to log odds ratios [Lloyd-Jones 2018].")
    b <- cited_ref_ids(c("x [Bowden 2015; Lloyd-Jones 2018] y", "z"))
    c0 <- cited_ref_ids("Lloyd-Jones 2018 wrote about it without a bracket.")
    rc <- readLines(file.path(args_dir, "report_core.R"), warn = FALSE)
    i1 <- grep("used <- unique(c(used, tryCatch(cited_ref_ids(unlist(txt)), error = function(e) character())))", rc, fixed = TRUE); i2 <- grep('if ("refs" %in% items) { .say("Collecting the citations', rc, fixed = TRUE)
    r0 <- REFS; REFS$gwas_noauthor <- list(title = "A GWAS without authors", year = "2020"); d0 <- tryCatch(cited_ref_ids("x [Lloyd-Jones 2018]"), error = function(e) "error"); REFS <- r0
    ids <- names(REFS)[!startsWith(names(REFS), "gwas_")]; bib <- tryCatch(refs_bibtex(ids), error = function(e) NULL); ris <- tryCatch(refs_ris(ids), error = function(e) NULL)
    !is.null(bib) && !is.null(ris) && any(grepl("10.1534/genetics.117.300360", bib, fixed = TRUE)) &&
    identical(d0, "lloydjones2018") && identical(a, "lloydjones2018") && setequal(b, c("bowden2015", "lloydjones2018")) && !length(c0) &&
      length(i1) == 1L && length(i2) == 1L && i1 < i2 && !startsWith(rc[i1], "    ") })
expect("Round 119 I-291 tick: Convert refuses until the counts are confirmed and changes nothing; once confirmed it records the date and the source of the counts; z (beta / se), P and direction are unchanged; the report says the user confirmed the counts and that P, direction and significance do not change",
  { e <- err_of(library_scale_convert("Bin01 A")); un <- is.null(library_recipe("Bin01 A")$scale_conversion) && !file.exists(lib_table_path(s291$dirA, "standardised_scale01"))
    kk <- scale_counts(library_recipe("Bin01 A"))
    k1 <- scale_counts(list(facts = list(ncase = 10, ncontrol = 90, pmid = "30054458"))); k2 <- scale_counts(list(facts = list(), source = list(ncase = 10, ncontrol = 90, pmid = "abc")))
    library_scale_convert("Bin01 A", confirmed = TRUE); rec <- library_recipe("Bin01 A"); cv <- rec$scale_conversion
    dd <- lib_table_read(s291$dirA, "standardised"); z0 <- s291$d$beta / s291$d$se; z1 <- dd$beta / dd$se
    m <- scale_methods_text(list(list(pay = list(ds_scale = list(`lib:Bin01 A` = cv$date)))))
    library_scale_undo("Bin01 A"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    grepl("I checked these counts against the original study", e, fixed = TRUE) && un && kk$src %in% c("entered when the dataset was imported", "from OpenGWAS", "from the file") &&
      identical(k1$src, "entered when the dataset was imported") && identical(k1$pmid, "30054458") && identical(k2$src, "from OpenGWAS") && identical(k2$pmid, "") &&
      identical(cv$counts_confirmed, format(Sys.Date())) && identical(cv$counts_source, kk$src) && identical(rec$scale_history[[length(rec$scale_history)]]$counts_confirmed, format(Sys.Date())) &&
      isTRUE(all.equal(z1, z0)) && identical(sign(dd$beta), sign(s291$d$beta)) && identical(dd$p, s291$d$p) &&
      grepl(sprintf("The case and control counts of %s were checked against the original study and confirmed by the user on %s.", rec$trait, format(Sys.Date())), m, fixed = TRUE) &&
      grepl("their P values, directions and significance are unchanged", m, fixed = TRUE) && grepl("counts_confirmed_by_user = x$confirmed", rc, fixed = TRUE) })
expect("Round 119 I-291 tick: the Check step shows the counts, k, their source and the PubMed link; Convert stays off until the tick, and only a ticked Convert reaches the engine, marked confirmed",
  { fn <- regmatches(js119, regexpr("function fmtK\\(k\\) \\{[\\s\\S]*?\\nfunction valRows", js119, perl = TRUE)); fn <- sub("\\nfunction valRows$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(enc2utf8(c("const esc = (s) => String(s); const BTN2 = 'b';",
      "let S = { valid: { scale: [{ id: 'lib:A', name: 'A', state: 'flagged', can: true, k: 0.05, ncase: 1000, ncontrol: 19000, src: 'entered when the dataset was imported', pmid: '30054458' }] } };", fn,
      "const a = scaleHtml(); S.scaleTick = { 'lib:A': true }; const b = scaleHtml(); console.log(JSON.stringify([a, b]));")), f, useBytes = TRUE)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    grepl("1,000 cases and 19,000 controls, so k = 0.0500 (source: entered when the dataset was imported).", o[1], fixed = TRUE) && grepl('href="https://pubmed.ncbi.nlm.nih.gov/30054458/"', o[1], fixed = TRUE) &&
      grepl('data-a="scale_tick" data-v="lib:A"> I checked these counts against the original study', o[1], fixed = TRUE) && grepl('disabled title="Tick that you checked the counts first"', o[1], fixed = TRUE) &&
      grepl('data-a="scale_tick" data-v="lib:A" checked>', o[2], fixed = TRUE) && grepl('data-a="scale_conv" data-v="lib:A" style="b">Convert to log odds ratios', o[2], fixed = TRUE) &&
      grepl("P values, directions and significance do not change", o[2], fixed = TRUE) &&
      grepl("if (a === 'scale_conv' && !(S.scaleTick || {})[v]) break;", js119, fixed = TRUE) && grepl("confirmed: a === 'scale_conv'", js119, fixed = TRUE) &&
      grepl("library_scale_convert(tr, confirmed = isTRUE(a$confirmed))", app119, fixed = TRUE) })
expect("Round 119 I-302: the build stops when an optional package that built on every system is missing (a failed compile only warns; build-81 shipped without cause, MRCD, BiDirectCausal, haploR, GRAPPLE and PPMR on macOS Intel)",
  { wf <- paste(readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE), collapse = "\n")
    i1 <- regexpr('opt <- c("RJSONIO", "bitops", "RUnit", "DT", "haploR", "GRAPPLE", "PPMR", "MVMR", "RMVMR", "MRCD", "BiDirectCausal", "cause")', wf, fixed = TRUE)
    i0 <- regexpr('tryCatch(install.packages(Sys.getenv("PK_CAUSE")', wf, fixed = TRUE); i2 <- regexpr("- name: Size breakdown and safe trimming of the runtime", wf, fixed = TRUE)
    i1 > i0 && i0 > 0 && i1 < i2 && grepl('if (length(miss)) stop("I-302: optional packages that built on every system before are missing now: "', wf, fixed = TRUE) })
expect("Round 119 I-312: the power box shows its example as 'for example 1.2' (the grey '1.2' looked like an entered value), and Calculate with an empty effect box says what to enter instead of sending nothing",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    grepl("P.effect, bin ? 'for example 1.2' : 'for example 0.1')", js, fixed = TRUE) && !grepl("P.effect, bin ? '1.2' : '0.1')", js, fixed = TRUE) &&
      regexpr("if (!P.effect) { P.msg = x.scale === 'log_or' ? 'Enter the odds ratio per SD of the exposure to detect first, for example 1.2.'", js, fixed = TRUE) > 0 &&
      regexpr("if (!P.effect) {", js, fixed = TRUE) < regexpr("send('power', { ex: x.ex_id", js, fixed = TRUE) })
expect("Round 119 I-310: Results shows the pairs in the order of their folders and the capsule (the study 'A test1' showed P02 BMI as Pair 1); pairs not run yet keep their order after them",
  { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    fn <- regmatches(js, regexpr("function pairsByFolder\\(L\\) \\{[\\s\\S]*?\\n", js, perl = TRUE)); fn2 <- regmatches(js, regexpr("  return L\\.map\\(\\(p, i\\) => \\[p, i\\]\\)[^\\n]*", js, perl = TRUE))
    f <- tempfile(fileext = ".js"); writeLines(c(fn, fn2,
      "const a = pairsByFolder([{ folder: 'P02_BMI__to__CHD' }, { folder: 'P01_LDL__to__CHD' }, { folder: null, x: 1 }, { folder: 'P10_A__to__B' }, { x: 2 }, { folder: 'P03_C__to__D' }]);",
      "console.log(JSON.stringify(a.map((p) => p.folder || ('new' + p.x))));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    identical(o, c("P01_LDL__to__CHD", "P02_BMI__to__CHD", "P03_C__to__D", "P10_A__to__B", "new1", "new2")) &&
      grepl("S.pairs = pairsByFolder(S.pairs);", js, fixed = TRUE) })
expect("Round 119 I-294: the counts behind k come first from OpenGWAS, then from the file's per-variant columns (their medians), then from import, then from the analyst with a source; each names its source",
  { og <- list(type = "opengwas", ncase = 1000, ncontrol = 9000); fc <- list(ncase = 2000, ncontrol = 8000); mc <- list(ncase = 30, ncontrol = 70, source = "Smith 2020, Table 1")
    a <- scale_counts(list(source = og, file_counts = fc, facts = list(ncase = 5, ncontrol = 5), manual_counts = mc)); b <- scale_counts(list(file_counts = fc, manual_counts = mc))
    cc <- scale_counts(list(manual_counts = mc)); d <- scale_counts(list(facts = list(), manual_counts = list(ncase = 30, ncontrol = 70)))
    dd <- data.frame(beta = 1:6, ncase = c(100, 110, 120, 100, NA, 0), ncontrol = c(900, 890, 880, 900, 5, 5), n = 1000); s <- file_counts_summary(dd)
    g <- import_suggest(c("SNP", "N_CASES", "N_CONTROLS", "BETA"), list(list(SNP = "rs1", N_CASES = "10", N_CONTROLS = "90", BETA = "0.1"))); g2 <- import_suggest(c("SNP", "NCASE_X"), list(list(SNP = "rs1", NCASE_X = "1")))
    ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
    identical(a$src, "from OpenGWAS") && isTRUE(all.equal(a$k, 0.1)) && identical(b$src, "from the file") && isTRUE(all.equal(b$k, 0.2)) &&
      identical(cc$src, "entered by you: Smith 2020, Table 1") && isTRUE(all.equal(cc$k, 0.3)) && identical(d$src, "entered by you: ") && identical(names(a$all), c("opengwas", "file", "import", "manual")) &&
      s$variants == 4L && s$ncase == 105 && s$ncontrol == 895 && s$n_median == 1000 && is.null(file_counts_summary(data.frame(ncase = 1))) &&
      identical(g$ncase$column, "N_CASES") && identical(g$ncontrol$column, "N_CONTROLS") && is.null(g2$ncase) &&
      grepl("fcn <- file_counts_summary(d); d$ncase <- NULL; d$ncontrol <- NULL", ic, fixed = TRUE) && grepl("if (!is.null(fcn)) rec$file_counts <- fcn", ic, fixed = TRUE) })
expect("Round 119 I-294: counts entered by the analyst need two positive whole numbers and a source; they are saved with the dataset and then used for k, the Methods and STROBE item 6a",
  { ld <- file.path(library_dir(), "Man294 A"); dir.create(ld, recursive = TRUE, showWarnings = FALSE)
    writeLines(jsonlite::toJSON(list(trait = "Man294 A", facts = list(kind = "binary", role = "outcome")), auto_unbox = TRUE), file.path(ld, "recipe.json"))
    e1 <- err_of(library_scale_counts_set("Man294 A", "0", "1.5", "")); e2 <- err_of(library_scale_counts_set("Man294 A", "40", "60", "  "))
    library_scale_counts_set("Man294 A", "40", "60", "Smith 2020, Table 1"); r <- library_recipe("Man294 A"); kk <- scale_counts(r)
    u <- list(list(name = "Man294 A", k = 0.4, ncase = 40, ncontrol = 60, date = "2026-12-16 10:00:00", confirmed = "2026-12-16", src = kk$src))
    m <- local({ scale_used <- function(ctxs) u; environment(scale_methods_text) <- environment(); scale_methods_text(list()) })
    st <- local({ scale_used <- function(ctxs) u; f <- scale_strobe_text; environment(f) <- environment(); f(list()) })
    grepl("The number of cases must be a positive whole number.", e1, fixed = TRUE) && grepl("The number of controls must be a positive whole number.", e1, fixed = TRUE) &&
      grepl("Give the source of the counts", e1, fixed = TRUE) && grepl("Give the source of the counts", e2, fixed = TRUE) && !grepl("whole number", e2, fixed = TRUE) &&
      r$manual_counts$ncase == 40 && identical(r$manual_counts$source, "Smith 2020, Table 1") && identical(kk$src, "entered by you: Smith 2020, Table 1") && isTRUE(all.equal(kk$k, 0.4)) &&
      grepl("(40 cases and 60 controls; counts entered by you: Smith 2020, Table 1)", m, fixed = TRUE) &&
      grepl("Man294 A (k = 0.4; counts entered by you: Smith 2020, Table 1; counts confirmed against the original study on 2026-12-16)", st, fixed = TRUE) })
expect("Round 119 I-295: warnings next to the counts, never a block: N off the recorded sample size, OpenGWAS and file counts disagreeing, a per-variant N that is the effective N, more cases than controls, k outside 0.001 to 0.5, k varying between variants",
  { w1 <- scale_warnings(list(source = list(type = "opengwas", ncase = 1000, ncontrol = 9000, sample_size = 12000), file_counts = list(ncase = 1200, ncontrol = 9000)), scale_counts(list(source = list(type = "opengwas", ncase = 1000, ncontrol = 9000, sample_size = 12000), file_counts = list(ncase = 1200, ncontrol = 9000))))
    r2 <- list(file_counts = list(ncase = 1000, ncontrol = 9000, k_p5 = 0.05, k_p95 = 0.15, n_median = 3600)); w2 <- scale_warnings(r2, scale_counts(r2))
    r3 <- list(facts = list(ncase = 600, ncontrol = 400, n = 1000)); w3 <- scale_warnings(r3, scale_counts(r3))
    r4 <- list(facts = list(ncase = 5, ncontrol = 9995, n = 10000)); w4 <- scale_warnings(r4, scale_counts(r4))
    r5 <- list(facts = list(ncase = 100, ncontrol = 900, n = 1000)); w5 <- scale_warnings(r5, scale_counts(r5))
    any(grepl("differ from the recorded sample size (12,000) by 17%", w1, fixed = TRUE)) && any(grepl("The OpenGWAS counts (1,000 cases, 9,000 controls) and the file's counts (1,200 cases, 9,000 controls) differ by more than 5%", w1, fixed = TRUE)) &&
      any(grepl("looks like the effective sample size 4 / (1/cases + 1/controls) = 3,600", w2, fixed = TRUE)) && any(grepl("k from 0.05 to 0.15", w2, fixed = TRUE)) &&
      any(grepl("more cases than controls", w3, fixed = TRUE)) && any(grepl("is above 0.5", w3, fixed = TRUE)) && any(grepl("is below 0.001", w4, fixed = TRUE)) &&
      !length(w5) && !length(scale_warnings(list(), NULL)) })
expect("Round 119 I-294, I-295: the Check step asks for the counts with their source when none is recorded (Use these counts stays off until both counts are whole numbers and a source is given, and shows k first), and lists the warnings under the counts",
  { fn <- regmatches(js119, regexpr("function fmtK\\(k\\) \\{[\\s\\S]*?\\nfunction valRows", js119, perl = TRUE)); fn <- sub("\\nfunction valRows$", "", fn)
    f <- tempfile(fileext = ".js"); writeLines(c("const esc = (s) => String(s); const BTN2 = 'b';",
      "let S = { valid: { scale: [{ id: 'lib:A', name: 'A', state: 'flagged', can: false, why: 'Not recorded.' }, { id: 'lib:B', name: 'B', state: 'flagged', can: true, k: 0.6, ncase: 600, ncontrol: 400, src: 'from the file', warn: ['There are more cases than controls.'] }] } };", fn,
      "const a = scaleHtml(); S.scaleMan = { 'lib:A': { ncase: '40', ncontrol: '60' } }; const b = scaleHtml(); S.scaleMan['lib:A'].src = 'Smith 2020'; const c = scaleHtml(); S.scaleMan['lib:A'].ncase = '4.5'; const d = scaleHtml();",
      "console.log(JSON.stringify([a, b, c, d]));"), f)
    o <- jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))
    off <- 'data-a="scale_counts" data-v="lib:A" style="b;opacity:.5;cursor:not-allowed" disabled>Use these counts'
    grepl(off, o[1], fixed = TRUE) && grepl("Enter both counts as positive whole numbers.", o[1], fixed = TRUE) && grepl(off, o[2], fixed = TRUE) && grepl("k = 0.400. Give the source of the counts to save them.", o[2], fixed = TRUE) &&
      grepl('data-a="scale_counts" data-v="lib:A" style="b">Use these counts', o[3], fixed = TRUE) && grepl(">k = 0.400</div>", o[3], fixed = TRUE) && grepl(off, o[4], fixed = TRUE) &&
      grepl("<li>There are more cases than controls.</li>", o[1], fixed = TRUE) && grepl("(source: from the file)", o[1], fixed = TRUE) &&
      grepl("case 'scale_counts': { if (!v || S.scaleBusy) break; const V = scaleManualVals(v); if (!V.ok) break;", js119, fixed = TRUE) &&
      grepl("scale_counts = { r <- tryCatch(library_scale_counts_set(", paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"), fixed = TRUE) })
expect("Round 119 I-296: an analysis across pairs (mediation, bidirectional MR-cML) knows which datasets its pairs ran on at different scales (mixed) and which changed after all of them ran (stale); the key records the scales",
  { sd <- file.path(tempdir(), "s296"); for (f in c("P01_a", "P02_b", "P03_c")) dir.create(file.path(sd, "03_pairs", f, "01_data"), recursive = TRUE, showWarnings = FALSE)
    wr <- function(f, v) writeLines(jsonlite::toJSON(v, auto_unbox = TRUE), file.path(sd, "03_pairs", f, "01_data", "dataset_scale.json"))
    for (nm in c("Sc296 Y", "Sc296 Z")) { ld <- file.path(library_dir(), nm); dir.create(ld, recursive = TRUE, showWarnings = FALSE)
      writeLines(jsonlite::toJSON(list(trait = nm, facts = list(kind = "binary"), scale_conversion = if (nm == "Sc296 Y") list(date = "2026-12-16 09:00:00", k = 0.2)), auto_unbox = TRUE, null = "null"), file.path(ld, "recipe.json")) }
    wr("P01_a", list(`lib:Sc296 Y` = "2026-12-16 09:00:00", `lib:Sc296 Z` = "")); wr("P02_b", list(`lib:Sc296 Y` = "", `lib:Sc296 Z` = "")); wr("P03_c", list(`lib:Sc296 Y` = "2026-12-16 09:00:00", `lib:Sc296 Z` = "2026-12-01 08:00:00"))
    a <- pairs_scale_state(sd, c("P01_a", "P02_b")); b <- pairs_scale_state(sd, c("P01_a", "P03_c")); cc <- pairs_scale_state(sd, c("P01_a"))
    identical(a$mixed, "Sc296 Y") && !length(a$stale) && identical(b$mixed, "Sc296 Z") && !length(cc$mixed) && !length(cc$stale) &&
      identical(pairs_scale_state(sd, "P03_c")$stale, "Sc296 Z") && grepl("lib:Sc296 Y=2026-12-16 09:00:00/", a$key, fixed = TRUE) })
expect("Round 119 I-296: mediation stops on mixed scales and says which dataset, and its text names a binary mediator (product of coefficients approximate) and a scale changed since; bidirectional MR-cML refuses mixed scales and puts the scales into its script, so a saved result is not reused after a conversion",
  { mc <- paste(readLines(file.path(args_dir, "mediation_core.R"), warn = FALSE), collapse = "\n"); bc <- paste(readLines(file.path(args_dir, "bidir_core.R"), warn = FALSE), collapse = "\n")
    res <- data.frame(mediator = c("(none)", "M"), method = c("univariable", "MVMR"), quantity = c("total", "direct"), estimate = c(0.2, 0.1), ci_lower = c(0.1, 0.0), ci_upper = c(0.3, 0.2))
    tx <- mediation_results_text(res, list(scale = "log_or", x_label = "X", y_label = "Y", bin_med = list("M"), scale_stale = list("Y data")))
    tx0 <- mediation_results_text(res, list(scale = "log_or", x_label = "X", y_label = "Y"))
    any(grepl("M is binary: the effect of the exposure on it is on the log odds scale, so the product of coefficients is approximate", tx, fixed = TRUE)) &&
      any(grepl("The scale of Y data changed after the pairs of this mediation ran", tx, fixed = TRUE)) && any(grepl("odds ratios are not collapsible across paths", tx0, fixed = TRUE)) && !any(grepl("is binary:", tx0, fixed = TRUE)) &&
      grepl("if (length(st$mixed)) stop(sprintf(\"The pairs of this mediation ran on different scales of %s", mc, fixed = TRUE) &&
      regexpr("st <- pairs_scale_state(h$dir, fo)", mc, fixed = TRUE) < regexpr("sf <- file.path(h$dir, rel, \"mediation.R\")", mc, fixed = TRUE) &&
      grepl("ran on different scales of %s: it was converted to log odds ratios (or the conversion was undone) between their runs. Run both pairs again.", bc, fixed = TRUE) &&
      regexpr("if (nzchar(st$key)) code <- c(paste0(\"# Dataset scales the two pairs ran on: \", st$key), code)", bc, fixed = TRUE) < regexpr("if (reuse && file.exists(rf)", bc, fixed = TRUE) })
expect("Round 119 I-296: a conversion used only by multivariable pairs gets the Methods sentence and limitation, without repeating one the univariable text gives, and each binary exposure of the model gets the caution",
  { ld <- file.path(library_dir(), "Sc296 X"); dir.create(ld, recursive = TRUE, showWarnings = FALSE)
    writeLines(jsonlite::toJSON(list(trait = "Sc296 X", facts = list(kind = "binary")), auto_unbox = TRUE), file.path(ld, "recipe.json"))
    yv <- library_recipe("Sc296 Y"); yv$scale_conversion$ncase <- 200; yv$scale_conversion$ncontrol <- 800; yv$scale_conversion$counts_source <- "from OpenGWAS"; .scale_recipe_write(file.path(library_dir(), "Sc296 Y"), yv)
    mv <- list(list(mv = TRUE, p = list(ex = list("lib:Sc296 X", "ieu-a-2"), exNames = list("Binary X", "BMI")), pay = list(ds_scale = list(`lib:Sc296 Y` = "2026-12-16 09:00:00"))))
    t1 <- mv_scale_text(list(methods = character(), limitations = character()), mv, list())
    t2 <- mv_scale_text(list(methods = character(), limitations = character()), mv, list(list(pay = list(ds_scale = list(`lib:Sc296 Y` = "2026-12-16 09:00:00")))))
    rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    any(grepl("The effects of Sc296 Y were reported on the 0/1 (linear) scale", t1$methods, fixed = TRUE)) && any(grepl("(200 cases and 800 controls; counts from OpenGWAS)", t1$methods, fixed = TRUE)) &&
      any(grepl("The conversion of Sc296 Y from the 0/1 scale", t1$limitations, fixed = TRUE)) && any(grepl("In the multivariable analysis Binary X is binary: its direct effect is per unit increase in the log odds", t1$limitations, fixed = TRUE)) &&
      !length(t2$methods) && sum(grepl("The conversion of", t2$limitations, fixed = TRUE)) == 0L && any(grepl("Binary X is binary", t2$limitations, fixed = TRUE)) &&
      grepl("  if (length(mvx)) txt <- mv_scale_text(txt, mvx, uni)", rc, fixed = TRUE) })
expect("Round 119 I-296: the screens say it for every type: SCALE CHANGED and the other data notes on multivariable Results, on the mediation and bidirectional MR-cML cards, and on Publish; a mediation that could not be combined says why; every role reads the dataset through one reader, so a converted dataset is used converted as exposure, outcome, mediator, reverse direction and MVMR exposure",
  { ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); ic <- paste(readLines(file.path(args_dir, "import_core.R"), warn = FALSE), collapse = "\n")
    mvf <- regmatches(js119, regexpr("function vResultsMV\\(pair, pay\\) \\{[\\s\\S]*?\\n\\}", js119, perl = TRUE))
    rd <- unlist(lapply(list.files(args_dir, pattern = "_core\\.R$", full.names = TRUE), function(f) grep("lib_table_read\\([^)]*\"standardised(_scale01)?\"\\)", readLines(f, warn = FALSE), value = TRUE)))
    grepl("dataNote(pay, pair) + '<section", mvf, fixed = TRUE) && grepl("const scl = (sp.scale_stale || []).length ?", js119, fixed = TRUE) && grepl("SCALE CHANGED</span> The scale of ' + esc([].concat(rows[0].scale_stale)", js119, fixed = TRUE) &&
      grepl("const sc = S.pairs.filter((p) => p.folder && scaleStale(S.payloads[p.folder], p).length);", js119, fixed = TRUE) &&
      grepl("mediation: (msg) => { S.medErr = msg || 'The mediation could not be combined.'; }", js119, fixed = TRUE) && grepl("scale_stale = as.list(attr(r, \"scale_stale\") %||% character())", ap, fixed = TRUE) &&
      length(rd) == 1L && grepl("list(recipe = rec, data = lib_table_read(dir, \"standardised\"), dir = dir)", rd, fixed = TRUE) &&
      grepl("SCALE_TABLES <- c(\"standardised\", \"candidates\", \"instrument_selection\", \"instrument_selection_ties\")", ic, fixed = TRUE) })
expect("Round 119 I-314: R_PACKAGES.csv names every package a chosen method needs, also one not installed where the package is built (marked so, and the capsule check then reports a version difference); an MVMR-GRAPPLE capsule left out GRAPPLE",
  { pl <- r_package_list(list(list(methods = c("mvivw", "mvgrapple")))); g <- pl[pl$package == "GRAPPLE", , drop = FALSE]
    inst <- nzchar(system.file(package = "GRAPPLE"))
    f <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(package = "GRAPPLE", version = "not installed when this package was built", source = "unknown", repository = "", commit = ""), f, row.names = FALSE)
    vv <- verify_versions(list(pkgs = f, session = ""))
    nrow(g) == 1L && (if (inst) identical(g$version, as.character(utils::packageDescription("GRAPPLE")$Version)) else identical(g$version, "not installed when this package was built")) &&
      identical(pl$package, sort(pl$package, method = "radix")) && isFALSE(vv$same[vv$item == "GRAPPLE"]) })
expect("Round 119 I-315: an x-axis title wider than the plot is wrapped to the plot width with a bottom margin line and a lower title line per extra line (the MVMR forest title ran past the image edge), and a volcano label points toward the middle with clipping off",
  { f <- tempfile(fileext = ".png"); grDevices::png(f, width = 600, height = 400); graphics::par(mar = c(3.4, 8.6, 1.4, 1.2), mgp = c(1.9, 0.6, 0))
    m0 <- graphics::par("mar")[1]; long <- "odds ratio of Coronary heart disease per unit of each exposure, as labelled (log scale)"; s <- .xlab_fit(long)
    ln <- strsplit(s, "\n", fixed = TRUE)[[1]]; fits <- all(vapply(ln, function(x) graphics::strwidth(x, units = "inches") <= graphics::par("pin")[1], TRUE))
    m1 <- graphics::par("mar")[1]; g1 <- graphics::par("mgp")[1]; short <- .xlab_fit("beta"); m2 <- graphics::par("mar")[1]; grDevices::dev.off()
    rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
    length(ln) >= 2L && fits && identical(paste(ln, collapse = " "), long) && m1 == m0 + length(ln) - 1 && g1 == 1.9 + length(ln) - 1 && identical(short, "beta") && m2 == m1 &&
      sum(gregexpr("xlb <- .xlab_fit(", rc, fixed = TRUE)[[1]] > 0) == 2L && grepl("pos = ifelse(d$estimate[sig] > mid, 2, 4), cex = 0.6, xpd = NA)", rc, fixed = TRUE) })
expect("Round 119 I-313: a new sample study (also when both sample datasets are already in the Data library) saves one exposure and one outcome that the catalogue lists, and the Data step keeps the outcome selected (flattened like the exposures)",
  { rt <- tempfile(); dir.create(rt); h1 <- sample_study_create(root = rt, src = file.path(args_dir, "sample")); h2 <- sample_study_create(root = rt, src = file.path(args_dir, "sample"))
    on.exit({ try(DBI::dbDisconnect(h1$con), silent = TRUE); try(DBI::dbDisconnect(h2$con), silent = TRUE) }, add = TRUE)
    C <- catalogue_all(rt); ids <- function(k) vapply(C[[k]], function(r) as.character(r$id), "")
    d <- ui_state_get(h2$con, "design")[[1]]; m <- jsonlite::fromJSON(as.character(shiny:::toJSON(list(design = ui_state_get(h2$con, "design")))), simplifyVector = FALSE)$design[[1]]
    js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    is.character(d$ex) && length(d$ex) == 1 && is.character(d$out) && length(d$out) == 1 && d$ex %in% ids("exposures") && d$out %in% ids("outcomes") &&
      is.character(m$out) && length(m$out) == 1 && grepl("S.out = Array.from(new Set([].concat.apply([], S.pairs.filter((p) => !p.rev).map((p) => [].concat(p.out)))));", js, fixed = TRUE) })
cat(sprintf("\n%d passed, %d failed\n", n_pass, n_fail)); if (n_fail) quit(status = 1)
