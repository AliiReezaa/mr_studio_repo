# Ten test blocks for the engine suite (prototype/engine/test_studio.R), to be put before its last line.
# Each block stands alone: it needs only the set-up of the suite (the lines up to err_of).

# ---- Round 136 T1: the sample size of the outcome of an imported pair (fault 7) ----
# Reason: no test read n_y after harmonisation, so the sample size of the exposure could stand on the side of the outcome.
local({
  rt <- tempfile("r136-"); dir.create(rt); m <- list(snp = "snp", ea = "ea", oa = "oa", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "n")
  fc <- function(nm, role) list(name = nm, role = role, kind = "continuous", scale = "beta", ea_ok = "yes", frq = "eaf", build = "37", ancestry = "EUR", n = "", scope = "selected", sex = "both", ukb = FALSE, independent = if (role == "exposure") "yes" else "no", strand = "unknown")
  X <- data.frame(snp = paste0("rs", 1:5), ea = "A", oa = "G", eaf = c(.2, .25, .3, .35, .4), beta = c(.1, .11, .12, .13, .14), se = .01, n = 100000 + 1:5); X$p <- 2 * stats::pnorm(-abs(X$beta / X$se))
  Y <- X; Y$beta <- c(.02, .03, .02, .04, .03); Y$n <- 250000 + 1:5; Y$p <- 2 * stats::pnorm(-abs(Y$beta / Y$se))
  put <- function(d, nm, role) { f <- tempfile(fileext = ".csv"); utils::write.csv(d, f, row.names = FALSE); import_save(f, basename(f), ",", names(d), m, fc(nm, role), root = rt) }
  put(X, "X136", "exposure"); put(Y, "Y136", "outcome"); d <- library_pair_input("lib:X136", "lib:Y136", 5e-8, rt)$input$data; i <- match(d$variant_id, X$snp)
  expect("Round 136 T1: each side of an imported pair keeps its own sample size", nrow(d) == 5L && !anyNA(i) && isTRUE(all.equal(as.numeric(d$n_x), X$n[i], tolerance = 1e-12)) && isTRUE(all.equal(as.numeric(d$n_y), Y$n[i], tolerance = 1e-12)))
})

# ---- Round 136 T2: the default cut-off for palindromic variants is 0.42 (fault 11) ----
# Reason: the one test that sees another cut-off does so by chance (a frequency of 0.45); 0.43 or 0.44 would pass.
local({
  d <- data.frame(variant_id = c("rs1", "rs2"), ea = "A", oa = "T", beta_x = .1, se_x = .01, eaf_x = c(.419, .421), beta_y = .02, se_y = .01, eaf_y = c(.419, .421), p_x = 1e-10, p_y = .1, n_x = 1, n_y = 1, harmonise_action = "dropped_palindromic", mr_keep = FALSE, stringsAsFactors = FALSE)
  w <- vapply(pal_table(d, c(TRUE, TRUE)), `[[`, "", "what")
  fq <- data.frame(SNP = c("rs1", "rs2", "rs11", "rs12"), A1 = "A", A2 = c("G", "G", "T", "T"), MAF = c(.419, .421, .419, .421), stringsAsFactors = FALSE)
  b <- pal_proxy_bad(data.frame(key = c("rs1", "rs2"), ea = "A", oa = "G", eaf = c(.419, .421), proxy_snp = c("rs11", "rs12"), stringsAsFactors = FALSE), fq)
  expect("Round 136 T2: the default cut-off for palindromic variants and palindromic proxies lies between 0.419 and 0.421", identical(unname(w), c("drop_disagree", "drop_maf")) && identical(as.logical(b), c(FALSE, TRUE)))
})

# ---- Round 136 T3: the indirect effect by difference (fault 17) ----
# Reason: the test of Round 57 checks the product and the proportions, not the sign, size and error of total minus direct.
local({
  st <- tempfile("med136-"); dir.create(st); q <- function(f, m, d) { p <- file.path(st, "03_pairs", f, "04_tables"); dir.create(p, recursive = TRUE); utils::write.csv(d, file.path(p, paste0(m, "_estimates.csv")), row.names = FALSE) }
  q("P01", "ivw_mre", data.frame(estimand = "causal_effect", exposure_id = "x", estimate = .5, se = .05, scale = "beta")); q("P02", "ivw_mre", data.frame(estimand = "causal_effect", exposure_id = "x", estimate = .4, se = .03, scale = "beta"))
  q("P03", "mvivw", data.frame(estimand = "direct_effect", exposure_id = c("x", "m"), estimate = c(.3, .45), se = c(.06, .04), scale = "beta"))
  s <- mediation_script(list(x_id = "x", y_id = "y", x_label = "X", y_label = "Y", scale = "beta", ci_level = .95, uni_method = "ivw_mre", total = "P01", mediators = list(list(id = "m", label = "M", xm = "P02", direct = "P03")), joint = NULL))
  f <- file.path(st, "mediation.R"); writeLines(s, f); old <- setwd(st); on.exit(setwd(old), add = TRUE); sys.source(f, envir = new.env(parent = globalenv()))
  r <- utils::read.csv(file.path(st, "04_across_pairs", "mediation", "mediation_results.csv"), stringsAsFactors = FALSE); g <- function(k) r[r$mediator == "M" & r$method == k & r$quantity == "indirect", ]; a <- g("difference"); b <- g("product"); se <- sqrt(.05^2 + .06^2)
  expect("Round 136 T3: the indirect effect by difference is total minus direct, with the error and the interval of the two together", nrow(a) == 1L && abs(a$estimate - .2) < 1e-12 && abs(a$se - se) < 1e-12 && abs(a$ci_lower - (.2 - stats::qnorm(.975) * se)) < 1e-10 && nrow(b) == 1L && abs(b$estimate - .18) < 1e-12)
})

# ---- Round 136 T4: the numbers drawn in the leave-one-out figure of a binary outcome (fault 20) ----
# Reason: other tests see only that the figure is drawn and how high it is, not where the intervals lie.
local({
  lf <- data.frame(id = c("rs1", "rs2", "rs3"), loo_b = c(.45, .5, .55), loo_se = c(.1, .12, .3), stringsAsFactors = FALSE); full <- list(b = .5, lo = .3, hi = .7); z <- stats::qnorm(.975)
  seg <- function(ratio) { grDevices::pdf(NULL, width = 5.5, height = 3.5); on.exit(grDevices::dev.off()); grDevices::dev.control(displaylist = "enable"); .draw_loo(lf, full, z, "odds ratio of B per SD of A (log scale)", ratio = ratio); r <- grDevices::recordPlot()[[1]]
    s <- Filter(function(k) identical(k[[2]][[1]]$name, "C_segments"), r); k <- as.list(s[[1]][[2]])[-1]; list(n = length(s), lo = as.numeric(k[[1]]), hi = as.numeric(k[[3]])) }
  lo <- c(lf$loo_b - z * lf$loo_se, full$lo); hi <- c(lf$loo_b + z * lf$loo_se, full$hi); a <- seg(TRUE); b <- seg(FALSE)
  expect("Round 136 T4: the leave-one-out figure draws the limits as odds ratios for a binary outcome and as they are for a continuous one", a$n == 1L && isTRUE(all.equal(a$lo, exp(lo), tolerance = 1e-10)) && isTRUE(all.equal(a$hi, exp(hi), tolerance = 1e-10)) && isTRUE(all.equal(b$lo, lo, tolerance = 1e-10)) && isTRUE(all.equal(b$hi, hi, tolerance = 1e-10)))
})

# ---- Round 136 T5: the odds ratio columns of the supplement workbook (fault 22) ----
# Reason: the workbook test compares the estimate, the error and the limits on the log scale; nobody read the three odds ratio columns.
local({
  h <- studio_new("T136 workbook"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); u <- pair_input("expA", "outA")$input; u$outcome_scale <- "log_or"; m <- c("ivw_mre", "wm"); b <- studio_run(h, "A", "O", u, m, idx = 1L)
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outA", exName = "A", outName = "O", folder = b$pair_folder, methods = as.list(m), ci = .95, pthr = 5e-8, simulated = TRUE)))
  pk <- build_package(h, c("report", "tables"), 180); x <- as.data.frame(readxl::read_excel(file.path(pk$dir, "supplement_tables.xlsx"), sheet = "Estimates")); x <- x[x$method_id %in% m, ]; n <- function(k) suppressWarnings(as.numeric(x[[k]])); near <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-3))
  s <- do.call(rbind, lapply(m, function(k) utils::read.csv(file.path(h$dir, "03_pairs", b$pair_folder, "04_tables", paste0(k, "_estimates.csv")))[, c("estimate", "ci_lower", "ci_upper")])); o <- match(x$method_id, m)
  expect("Round 136 T5: the odds ratio and its two limits in the workbook are exp of the saved estimate and limits, the lower one below the upper one", nrow(x) == 2L && !anyNA(o) && near(n("or"), exp(s$estimate[o])) && near(n("or_ci_lower"), exp(s$ci_lower[o])) && near(n("or_ci_upper"), exp(s$ci_upper[o])) && all(n("or_ci_lower") < n("or")) && all(n("or") < n("or_ci_upper")))
})

# ---- Round 136 T6: the factor for a doubling of the odds in the report (fault 23) ----
# Reason: tests asked only whether the sentence exists, or read the number on the screen and not in the report.
local({
  o1 <- library_recipe; o2 <- .eff_scale; on.exit({ assign("library_recipe", o1, envir = globalenv()); assign(".eff_scale", o2, envir = globalenv()) }, add = TRUE)
  assign("library_recipe", function(name, ...) list(trait = name, facts = list(kind = "binary")), envir = globalenv()); assign(".eff_scale", function(rec, ...) "log_or", envir = globalenv())
  t <- paste(binary_exposure_limitations(list(list(p = list(ex = "lib:T136", exName = "Trait A")))), collapse = " ")
  expect("Round 136 T6: the limitations of a binary exposure give log(2) as the factor for a doubling of its odds", grepl(sprintf("multiply by %.3f for a doubling of its odds", log(2)), t, fixed = TRUE))
})

# ---- Round 136 T7: the clumping window is in kilobases (fault 24) ----
# Reason: in the panel of the tests the linked variants are so close together that a window 1,000 times too small gives the same answer.
local({ pl <- plink_bin(); if (is.na(pl)) return(skip("SKIP  Round 136 T7 (clumping window): PLINK is not available here\n"))
  set.seed(136); n <- 400; g1 <- stats::rbinom(n, 2, .4); g2 <- ifelse(stats::runif(n) < .95, g1, stats::rbinom(n, 2, .4)); g3 <- stats::rbinom(n, 2, .3); al <- function(g, a, b) paste(ifelse(g >= 1, a, b), ifelse(g == 2, a, b))
  dr <- tempfile("ped136"); dir.create(dr); writeLines(paste(seq_len(n), seq_len(n), 0, 0, 1, 1, al(g1, "A", "G"), al(g2, "C", "T"), al(g3, "A", "C")), file.path(dr, "x.ped")); writeLines(sprintf("1 rs%d 0 %d", 1:3, c(1000000, 1100000, 9000000)), file.path(dr, "x.map"))
  invisible(system2(pl, c("--file", shQuote(file.path(dr, "x")), "--make-bed", "--out", shQuote(file.path(dr, "EUR"))), stdout = TRUE, stderr = TRUE)); cl <- function(kb) ld_clump_here(paste0("rs", 1:3), c(1e-20, 1e-12, 1e-10), .001, kb, "EUR", dir = dr, bin = pl)$status
  expect("Round 136 T7: a linked variant 100 kb away goes with a window of 250 kb and stays with a window of 50 kb", stats::cor(g1, g2)^2 > .5 && stats::cor(g1, g3)^2 < .05 && identical(cl(250)[1:2], c("index", "clumped")) && identical(cl(50)[1:2], c("index", "index"))) })

# ---- Round 136 T8: a variant whose F equals the minimum F stays (fault S1) ----
# Reason: the scripts keep it (F >= minimum); no test had an F exactly at the limit, so the screen and the figures could leave it out.
local({
  d <- data.frame(variant_id = c("a", "b", "c", "e"), beta_x = c(.4375, .5, .5625, .625), se_x = .125, mr_keep = TRUE, stringsAsFactors = FALSE); e <- new.env(parent = globalenv()); e$dat <- d; e$min_f <- 16
  invisible(utils::capture.output(eval(parse(text = .script_lines_minf(2L)), e)))
  expect("Round 136 T8: the screen and the figures keep a variant whose F equals the minimum, as the scripts do", identical(.low_f(d, 16), c(TRUE, FALSE, FALSE, FALSE)) && identical(.used_data(d, 16)$variant_id, c("b", "c", "e")) && identical(as.character(e$dat$variant_id), c("b", "c", "e")))
})

# ---- Round 136 T9: the P value itself after a -log10(P) column (fault 14) ----
# Reason: the existing test fails only because the check of P against effect and error refuses the file; no test read the converted P.
local({
  d <- .import_transform(data.frame(ea = "A", oa = "G", beta = c("0.2", "0.1", "0.01"), se = c("0.02", "0.03", "0.02"), p = c("7.3", "2", "0.3"), stringsAsFactors = FALSE), list(scale = "beta", p_scale = "mlog10"))$d
  expect("Round 136 T9: a -log10(P) column becomes 10 to the power of minus its value", length(d$p) == 3L && isTRUE(all.equal(as.numeric(d$p), c(10^-7.3, 10^-2, 10^-0.3), tolerance = 1e-12)))
})

# ---- Round 136 T10: effect and standard error from Z, N and the frequency (fault S2) ----
# Reason: the existing test reads them after saving a whole file; when the import refuses that file, the block stops and no test fails.
local({
  z <- c(4, -6, 0.5); f <- c(.3, .5, .1); n <- c(10000, 20000, 50000); d <- .import_transform(data.frame(ea = "A", oa = "G", z = as.character(z), eaf = as.character(f), n = as.character(n), stringsAsFactors = FALSE), list(scale = "z", frq = "eaf", p_scale = "p"))$d
  s <- 1 / sqrt(2 * f * (1 - f) * (n + z^2))
  expect("Round 136 T10: the standard error from a Z score is 1 / sqrt(2 f (1 - f) (n + z^2)) and the effect is z times that", length(d$se) == 3L && isTRUE(all.equal(as.numeric(d$se), s, tolerance = 1e-10)) && isTRUE(all.equal(as.numeric(d$beta), z * s, tolerance = 1e-10)))
})
