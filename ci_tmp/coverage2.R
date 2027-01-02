# known effect with unequal standard errors: bias, stated against real standard error, and coverage of the 95 % interval
# V valid variants; P directional pleiotropy; O 30 % of the variants pleiotropic in one direction; W weak variants; M three correlated exposures; Q the same with directional pleiotropy
#   coverage_known.R run <scenario> <methods> <first data set> <last> <seed> <output.csv>     coverage_known.R sum <folder> <expected number of results>
a <- commandArgs(TRUE)
if (a[1] == "run") {
args_dir <- normalizePath("prototype/engine")
suppressMessages({source(file.path(args_dir, "studio_core.R")); load_contracts(find_contracts_dir(args_dir))}); AD <- param_adapters()
pair_in <- function(bx, sx, by, sy, nx = 1e5, ny = 1e5, eaf = 0.3, px = 2 * pnorm(-abs(bx / sx)), py = 2 * pnorm(-abs(by / sy)), id = sprintf("1:%d:A:G", seq_along(bx) * 1000), scale = "log_or")
  list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = scale, data = data.frame(variant_id = id, ea = "A", oa = "G", beta_x = bx, se_x = sx, eaf_x = eaf, beta_y = by, se_y = sy, eaf_y = eaf, p_x = px, p_y = py, n_x = nx, n_y = ny, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE))
multi_in <- function(BX, SX, by, sy, nx = 1e5, ny = 1e5) { d <- data.frame(variant_id = sprintf("1:%d:A:G", seq_along(by) * 1000), ea = "A", oa = "G", stringsAsFactors = FALSE)
  for (j in seq_len(ncol(BX))) { d[[paste0("beta_x_", j)]] <- BX[, j]; d[[paste0("se_x_", j)]] <- SX[, j]; d[[paste0("n_x_", j)]] <- rep(nx, length.out = ncol(BX))[j] }
  d$beta_y <- by; d$se_y <- sy; d$n_y <- ny; d$mr_keep <- TRUE; d$harmonise_action <- "aligned"; list(kind = "multi_iv", data = d, exposure_ids = paste0("x", seq_len(ncol(BX))), outcome_id = "y", outcome_scale = "log_or") }
app <- function(id, input, params = list(), seed = 1L) {   # the app's own path: the generated script, sourced in the pair folder, and its result tables read back
  d <- tempfile("pair"); dir.create(d); on.exit(unlink(d, recursive = TRUE)); info <- materialise_pair(d, list(list(adapter = AD[[id]], input = input, params = params)), seed)
  con <- file(nullfile(), "w"); sink(con); on.exit({ sink(); close(con); unlink(d, recursive = TRUE) }, add = FALSE)
  run_in_dir(d, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", info[[id]]$script_file), envir = if (id == "egger_simex") globalenv() else new.env(parent = globalenv())))))
  read_method_results(d, id) }
dgv <- function(r, name, i = 1L) { d <- r$diagnostics; z <- d$value[d$name == name]; if (length(z) >= i) z[i] else NA_real_ }
sc <- a[2]; ids <- strsplit(a[3], ",")[[1]]; s0 <- as.integer(a[6]); th <- .3
small <- list(cml_pert = 100, cml_pert_starts = 1, cml_starts = 10, mv_cml_pert = 100, mv_iter = 1000, eb_nboot = 1000, nbdist = 1000); R <- list(); T0 <- Sys.time(); mv <- sc %in% c("M", "Q"); lu <- function(k, a, b) exp(runif(k, log(a), log(b)))
for (r in as.integer(a[4]):as.integer(a[5])) { set.seed(1000 * s0 + r); k <- if (sc == "W") 100 else if (mv) 50 else if ("hetpen" %in% ids) 14 else 40; sy <- lu(k, .004, .02)
  if (mv) { tr <- c(.3, -.2, 0); L <- chol(matrix(c(1, .4, .2, .4, 1, .3, .2, .3, 1), 3)); B <- matrix(rnorm(3 * k, 0, .05), k) %*% L; SX <- matrix(lu(3 * k, .003, .008), k)
    al <- if (sc == "Q") sign(B[, 1]) * .015 else 0; I <- multi_in(B + rnorm(3 * k, 0, SX), SX, as.vector(B %*% tr) + al + rnorm(k, 0, sy), sy, 1e5, 1e5)
  } else { tr <- th; sx <- lu(k, .003, .008); b <- if (sc == "W") rnorm(k, 0, .014) else runif(k, .03, .12) * sample(c(-1, 1), k, TRUE); al <- switch(sc, P = sign(b) * rnorm(k, .015, .003), O = ifelse(seq_len(k) <= round(.3 * k), sign(b) * runif(k, .03, .06), 0), 0)
    I <- pair_in(b + rnorm(k, 0, sx), sx, th * b + al + rnorm(k, 0, sy), sy, 1e5, 1e5, px = 1e-20, scale = "beta"); I$ld <- diag(k); dimnames(I$ld) <- list(I$data$variant_id, I$data$variant_id) }
  for (id in ids) { t1 <- Sys.time(); er <- ""; e <- tryCatch(app(id, I, small[intersect(names(small), names(AD[[id]]$params))])$estimates, error = function(z) { er <<- conditionMessage(z); NULL }); cat(sprintf("time %s %.2f s %s\n", id, as.numeric(Sys.time() - t1, units = "secs"), substr(er, 1, 120)))
    if (is.null(e) || !NROW(e)) { for (j in seq_along(tr)) { n <- paste0(id, if (mv) j); R[[n]] <- rbind(R[[n]], c(r, NA, NA, NA)) }; next }
    e <- e[!grepl("intercept|pleio|Q_A|cond", e$estimand), ]; for (j in seq_along(tr)) { n <- paste0(id, if (mv) j); R[[n]] <- rbind(R[[n]], c(r, e$estimate[j] - tr[j], e$se[j], e$ci_lower[j] <= tr[j] && tr[j] <= e$ci_upper[j])) } } }
O <- do.call(rbind, lapply(names(R), function(n) data.frame(scenario = sc, method = n, data_set = R[[n]][, 1], error = R[[n]][, 2], se = R[[n]][, 3], covered = R[[n]][, 4]))); write.csv(O, a[7], row.names = FALSE); cat(nrow(O), "results\n")
} else {
O <- do.call(rbind, lapply(list.files(a[2], "[.]csv$", full.names = TRUE, recursive = TRUE), read.csv)); bad <- 0L
if (anyDuplicated(O[, 1:3])) { cat("a data set was counted twice\n"); bad <- bad + 1L }
for (z in split(O, paste(O$scenario, O$method))) { ok <- is.finite(z$error); x <- z[ok, ]; m <- nrow(x); if (m < 3) { cat(z$scenario[1], z$method[1], "no result in", sum(!ok), "data sets\n"); bad <- bad + 1L; next }
  s <- sd(x$error); cv <- mean(x$covered, na.rm = TRUE); q <- sqrt(.95 * .05 / m); low <- !is.finite(cv) || cv < .95 - 3 * q; off <- abs(mean(x$error)) > 2 * s / sqrt(m) + .2 * s
  cat(sprintf("%s %-8s bias %+.4f = %+.2f SE | SE stated %.4f, real %.4f | coverage %.3f (MC %.3f) | none %d of %d%s\n", z$scenario[1], z$method[1], mean(x$error), mean(x$error) / s, mean(x$se, na.rm = TRUE), s, cv, q, sum(!ok), length(ok), if (low || off) "  <<<" else "")); if (low || off) bad <- bad + 1L }
if (nrow(O) != as.integer(a[3])) { cat("expected", a[3], "results\n"); bad <- bad + 1L }
cat(sprintf("%d compared, %d failed\n", nrow(O), bad)); if (bad) quit(status = 1) }
