# UNTESTED draft, never run. Shared helpers of the Phase 8 R tests: guard, loading of the engine, counting of the comparisons.
# Every test ends with two lines: "expected e, run n, passed p, failed k, skipped s" and "n compared, k failed". The exit code is 0 only
# when something ran, k is 0 and n is the fixed expected number, so a skipped comparison is a failure. An R error ends the test with code 1.
p8 <- new.env(); p8$n <- 0L; p8$k <- 0L
options(error = function() { cat(sprintf("FAIL an R error ended the test after %d comparisons, %d of them failed; the rest was not run\n", p8$n, p8$k)); quit(save = "no", status = 1L) })
p8_stop <- function(...) { cat("STOPPED, NOT RUN: ", ..., "\n", sep = ""); quit(save = "no", status = 2L) }
err_of <- function(expr) tryCatch({ force(expr); "" }, error = function(e) conditionMessage(e))
ok <- function(what, cond, seen = "") { p8$n <- p8$n + 1L
  if (isTRUE(tryCatch(cond, error = function(e) FALSE))) cat("PASS ", what, "\n", sep = "") else { p8$k <- p8$k + 1L; cat("FAIL ", what, if (length(seen) && nzchar(seen[1])) paste0("  [seen: ", substr(seen[1], 1, 300), "]"), "\n", sep = "") } }
near <- function(what, got, want, tol) ok(sprintf("%s: %s, expected %s, tolerance %s", what, format(got, digits = 8), format(want, digits = 8), format(tol, digits = 3)), length(got) == 1L && is.finite(got) && is.finite(tol) && abs(got - want) <= tol)
p8_end <- function(expected) { expected <- as.integer(expected); wrong <- p8$n != expected
  if (p8$n == 0L) cat("FAIL nothing was compared\n"); if (wrong) cat(sprintf("FAIL the number of comparisons must be %d\n", expected))
  cat(sprintf("expected %d, run %d, passed %d, failed %d, skipped %d\n", expected, p8$n, p8$n - p8$k, p8$k, max(0L, expected - p8$n)))
  cat(sprintf("%d compared, %d failed\n", p8$n, p8$k)); quit(save = "no", status = if (p8$n == 0L || p8$k > 0L || wrong) 1L else 0L) }
p8_guard <- function(path) { bad <- tolower(normalizePath("~/MR Studio", winslash = "/", mustWork = FALSE)); o <- sub("/$", "", tolower(normalizePath(path, winslash = "/", mustWork = FALSE)))
  if (o == bad || startsWith(o, paste0(bad, "/")) || startsWith(bad, paste0(o, "/"))) p8_stop("the output folder is, holds or is inside the real studies folder") }
#' The build that is tested: 121 or 122. It is an argument of every script whose expected result is not the same for both. The engine is asked
#' too, so the numbers of one build are never judged by the expectation of the other.
p8_build <- function(x) { if (!(x %in% c("121", "122"))) p8_stop("BUILD must be 121 or 122"); is122 <- exists(".status_swap", mode = "function")
  if ((x == "122") != is122) p8_stop("the engine is not that of build-", x); p8$build <- x; cat("expected results of build-", x, "\n", sep = ""); invisible(x) }
#' One comparison with two expected results: `good` is right and expected from build-122 on; `fault` is the known fault of build-121. When build-121
#' does not show the fault, the finding was wrong: that is a failure of the plan, and it is not hidden.
by_build <- function(what, good, fault, seen = "") if (identical(p8$build, "121")) ok(paste0(what, " (known fault of build-121: it must be seen here)"), fault, seen) else ok(what, good, seen)
#' The two reference folders (LD panels, LD scores): the one the caller names, else a new empty one in `work`. Never the folder of the
#' installed app, because a test can download, calculate or move files there. A test folder may hold links to the files of a panel.
p8_refs <- function(work) { low <- function(x) sub("/$", "", tolower(normalizePath(x, winslash = "/", mustWork = FALSE))); real <- c(low(tools::R_user_dir("MRStudio", "data")), low("~/MR Studio"))
  for (v in c("MRGUI_LD_DIR", "MRGUI_LDSC_DIR")) { d <- Sys.getenv(v, "")
    if (!nzchar(d)) { d <- file.path(work, if (v == "MRGUI_LD_DIR") "ld_empty" else "ldsc_empty"); dir.create(d); do.call(Sys.setenv, stats::setNames(list(d), v)) }
    o <- low(d); if (any(o == real | startsWith(o, paste0(real, "/")) | startsWith(real, paste0(o, "/")))) p8_stop(v, " is, holds or is inside the reference folder of the installed app or the real studies folder; give a test folder")
    do.call(Sys.setenv, stats::setNames(list(normalizePath(d, winslash = "/", mustWork = FALSE)), v)) } }
#' Loads the engine (the order of main.R, without the page and without bg_core.R unless asked) on a new studies and settings folder inside `work`.
p8_engine <- function(engine, work, more = character()) {
  p8_guard(work); if (dir.exists(work)) p8_stop("already there, nothing was changed: ", work)
  root <- file.path(work, "studies"); cfg <- file.path(work, "config"); dir.create(root, recursive = TRUE); dir.create(cfg)
  root <- normalizePath(root, winslash = "/"); cfg <- normalizePath(cfg, winslash = "/")   # whole paths, so a script may change its working folder
  engine <- normalizePath(engine, winslash = "/", mustWork = TRUE); p8_refs(work)
  Sys.setenv(MRGUI_STUDIES_DIR = root, MRGUI_CONFIG_DIR = cfg, MRGUI_PUBMED = "off"); options(mrgui.engine_dir = engine); set.seed(20270101)
  s <- function(f) sys.source(file.path(engine, f), envir = globalenv())
  suppressMessages({ s("studio_core.R"); load_contracts(find_contracts_dir(engine))
    for (f in c("import_core.R", "liftover_core.R", "opengwas_core.R", "ld_core.R", "report_core.R", "pdf_core.R", "strobe_core.R", "feasibility_core.R", "outlier_core.R", "mv_core.R", "mediation_core.R",
                "bidir_core.R", "resource_core.R", "ldsc_core.R", "lhcmr_runner.R", "lhcmr_core.R", "mrlap_core.R", "mrapss_core.R", "cause_core.R", "fullgwas_core.R", "live_core.R", "verify_core.R", more)) s(f) })
  if (!identical(normalizePath(studies_root(), winslash = "/"), normalizePath(root, winslash = "/"))) p8_stop("the engine does not use the test folder")
  list(engine = engine, root = root, cfg = cfg)
}
P8_MAP <- list(snp = "SNP", ea = "effect_allele", oa = "other_allele", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "N")
p8_facts <- function(name, role, independent, scope = "selected", ...) utils::modifyList(list(name = name, role = role, kind = "continuous", scale = "beta", ea_ok = "yes", frq = "eaf", p_scale = "p", eaf_fill = "none",
  strand = "unknown", build = "unknown", ancestry = "EUR", n = "", scope = scope, sex = "both", ukb = FALSE, independent = independent, unit_kind = "sd", unit = "SD"), list(...))
p8_import <- function(f, facts, root) { h <- import_read_head(f, basename(f)); import_save(h$path, basename(f), h$sep, h$columns, P8_MAP, facts, root = root, orig_path = f) }
p8_sha <- function(f) vapply(f, function(x) digest::digest(file = x, algo = "sha256"), "", USE.NAMES = FALSE)
p8_args <- function(n, usage) { a <- commandArgs(TRUE); if (length(a) < n) p8_stop("usage: ", usage); a }
