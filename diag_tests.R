expect("ARM: the difference comes from reading the numbers of the file, not from the method", {
  ad <- param_adapters()[["raps"]]; data("bmi.sbp", package = "mr.raps", envir = environment()); b <- bmi.sbp[bmi.sbp$pval.selection < 5e-8, ]; n <- nrow(b); ok <- TRUE
  D <- data.frame(variant_id = sprintf("1:%d:a:g", seq_len(n) * 1000), snp = as.character(b$SNP), ea = "A", oa = "G", beta_x = b$beta.exposure, se_x = b$se.exposure, beta_y = b$beta.outcome, se_y = b$se.outcome, pval_x = .5, pval_y = .5, eaf_x = .3, eaf_y = .3, n_x = 1e5, n_y = 1e5, mr_keep = TRUE, stringsAsFactors = FALSE)
  I <- list(kind = "pair_iv", data = D, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta")
  cat("machine", R.version$arch, "long double", capabilities("long.double"), .Machine$sizeof.longdouble, "\n")
  for (fn in c("mr.raps.mle", "mr.raps")) for (L in c("l2", "huber", "tukey")) { dp <- lapply(ad$params, `[[`, "default"); dp$loss <- L; dp$raps_function <- fn; dp$min_f <- 0; e <- ad$run(I, dp, list(seed = 1L))$estimates
    f <- tempfile("p2"); dir.create(f); i <- materialise_pair(f, list(list(adapter = ad, input = I, params = dp)), 1L); run_in_dir(f, invisible(utils::capture.output(suppressMessages(sys.source(file.path("02_scripts", i[["raps"]]$script_file), envir = new.env(parent = globalenv()))))))
    h <- as.data.frame(lapply(D[c("beta_x", "se_x", "beta_y", "se_y")], function(v) utils::type.convert(sprintf("%.17g", v), as.is = TRUE))); cc <- c("beta_x", "se_x", "beta_y", "se_y"); dif <- sum(vapply(cc, function(k) sum(h[[k]] != D[[k]]), 0)); rel <- max(vapply(cc, function(k) max(abs(h[[k]] / D[[k]] - 1)), 0))
    J <- I; J$data <- D; for (k in cc) J$data[[k]] <- h[[k]]; e2 <- ad$run(J, dp, list(seed = 1L))$estimates; r <- read_method_results(f, "raps")$estimates
    u1 <- max(abs(c(r$estimate - e$estimate, r$se - e$se))); u2 <- max(abs(c(r$estimate - e2$estimate, r$se - e2$se))); cat("  ", fn, L, "numbers that changed by reading:", dif, "of", 4 * n, "largest relative change", rel, "| script against app in memory", u1, "| script against app on the numbers as read", u2, "\n"); if (!(u2 <= 1e-12)) ok <- FALSE }
  ok })
