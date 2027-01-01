# usage: source after setting args_dir. Runs the adapters of MR Studio on data given as vectors.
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
