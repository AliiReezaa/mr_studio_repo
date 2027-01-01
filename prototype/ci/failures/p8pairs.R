# UNTESTED draft, never run. Shared by run_error_rates.R, run_correlated.R and run_package_headers.R: one method through the app's own path
# (the exported script, run in the pair folder, and its result table read back). Source it after p8_engine().
AD <- param_adapters()
p8_pair <- function(bx, sx, by, sy, n = 1e5, ld = NULL, id = sprintf("rs%d", 700000000 + seq_along(bx))) { k <- length(bx); sx <- rep_len(sx, k); sy <- rep_len(sy, k)
  d <- data.frame(variant_id = id, ea = "A", oa = "G", beta_x = bx, se_x = sx, eaf_x = 0.3, beta_y = by, se_y = sy, eaf_y = 0.3, p_x = 2 * stats::pnorm(-abs(bx / sx)), p_y = 2 * stats::pnorm(-abs(by / sy)), n_x = n, n_y = n, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  I <- list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = "beta", data = d); if (!is.null(ld)) { dimnames(ld) <- list(d$variant_id, d$variant_id); I$ld <- ld }; I }
p8_multi <- function(BX, SX, by, sy, n = 1e5) { k <- length(by); d <- data.frame(variant_id = sprintf("rs%d", 700000000 + seq_len(k)), ea = "A", oa = "G", stringsAsFactors = FALSE)
  for (j in seq_len(ncol(BX))) { d[[paste0("beta_x_", j)]] <- BX[, j]; d[[paste0("se_x_", j)]] <- SX[, j]; d[[paste0("n_x_", j)]] <- n }
  d$beta_y <- by; d$se_y <- sy; d$n_y <- n; d$mr_keep <- TRUE; d$harmonise_action <- "aligned"; list(kind = "multi_iv", data = d, exposure_ids = paste0("x", seq_len(ncol(BX))), outcome_id = "y", outcome_scale = "beta") }
p8_method <- function(id, input, params = list(), seed = 1L) { d <- tempfile("pair"); dir.create(d); on.exit(unlink(d, recursive = TRUE)); info <- materialise_pair(d, list(list(adapter = AD[[id]], input = input, params = params)), seed)
  utils::capture.output(run_in_dir(d, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", info[[id]]$script_file), envir = new.env(parent = globalenv())))))); e <- read_method_results(d, id)$estimates; e[e$estimand == "causal_effect", ][1, ] }
# one data set: estimate, standard error, P, lower and upper limit; NA when the method gave no result
p8_row <- function(id, input, params = list(), seed = 1L) { e <- tryCatch(p8_method(id, input, params, seed), error = function(z) NULL); if (is.null(e) || is.na(e$estimate)) rep(NA_real_, 5) else as.numeric(unlist(e[c("estimate", "se", "p", "ci_lower", "ci_upper")])) }
# inverse-variance weighted estimate, multiplicative random effects, standard error never below the fixed-effect one; written from the formula
p8_ivw <- function(bx, by, sy) { w <- 1 / sy^2; sxx <- sum(w * bx^2); b <- sum(w * bx * by) / sxx; s <- max(1, sqrt(sum(w * (by - b * bx)^2) / (length(bx) - 1))) / sqrt(sxx); c(b, s, 2 * stats::pnorm(-abs(b / s))) }
