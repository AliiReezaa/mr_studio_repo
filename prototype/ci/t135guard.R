expect("Round 135 A-435: a sensitivity analysis that ends while another one was saved keeps both records, and a repeat replaces its own only", {
  d <- tempfile("sens-"); dir.create(file.path(d, ".engine"), recursive = TRUE); dir.create(file.path(d, "03_pairs", "P01_a__to__b"), recursive = TRUE)
  con <- db_open(file.path(d, ".engine")); rec <- function(ids, kind = NULL, folder) c(list(parent = "P01_a__to__b", remove = as.list(ids), folder = folder), if (!is.null(kind)) list(kind = kind))
  en <- new.env(parent = globalenv()); ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); i <- grep("^BG_ACTIONS\\$run_sens <- ", ap); j <- grep("^BG_ACTIONS\\$run_outliers <- ", ap)
  en$BG_ACTIONS <- list(); en$req <- function(...) TRUE; en$as_main_run <- function(h, a) a; en$run_params <- function(p) list(ci_level = 0.95); en$pair_inp_h <- en$pair_prev_h <- function(...) NULL; en$.ui_pthr <- function(p) 5e-8
  en$.main_md5 <- function(...) "m"; en$pair_payload <- function(...) list(); got <- NULL
  en$studio_run_without <- function(h, ex, out, rem, ms, ci, idx, ...) { sens_add(h$con, list(rec(c("rs3", "rs4"), "outlier", "P09_other"))); got <<- idx; list(results = list(ivw = list(status = "ok")), pair_folder = "P02_mine", label = "a [without 1]", kept = 9L, not_run = list()) }
  e <- parse(text = ap[i:(j - 1L)]); for (x in e) if (grepl("run_sens", paste(deparse(x)[1], collapse = ""))) eval(x, en)
  en$BG_ACTIONS$run_sens(list(dir = d, con = con), list(folder = "P01_a__to__b", ex = "x", out = "y", remove = list("rs1"), methods = list("ivw_mre")), function(...) NULL)
  f <- function() vapply(ui_state_get(con, "sens"), function(x) x$folder, ""); both <- identical(f(), c("P09_other", "P02_mine"))
  sens_add(con, list(rec(list(), "ties", "P03"), rec(list(), "harm1", "P04"))); sens_add(con, list(rec("rs1", "eaf", "P05"), rec(list(), "ties", "P06")))
  ok <- both && identical(got, 2L) && identical(f(), c("P09_other", "P04", "P05", "P06")); DBI::dbDisconnect(con); unlink(d, recursive = TRUE); ok })
expect("Round 135 A-435: two processes that prepare a new pair at the same time get different numbers; a number left by a stopped process is used again", {
  d <- tempfile("num-"); dir.create(file.path(d, "03_pairs", "P01_a__to__b"), recursive = TRUE); cl <- file.path(d, ".engine", "pair_numbers", "P2")
  a <- next_pair_idx(d); b <- next_pair_idx(d)
  sl <- tempfile(fileext = ".R"); writeLines(c("writeLines(as.character(Sys.getpid()), commandArgs(TRUE)[1]); Sys.sleep(20)"), sl); pf <- tempfile()
  system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(sl), shQuote(pf)), wait = FALSE, stdout = FALSE, stderr = FALSE)
  for (k in 1:100) { if (file.exists(pf) && length(readLines(pf, warn = FALSE))) break; Sys.sleep(0.1) }; q <- readLines(pf)
  writeLines(c(q, format(Sys.time(), "%Y-%m-%d %H:%M:%S")), file.path(cl, "pid")); other <- next_pair_idx(d)
  tools::pskill(as.integer(q)); for (k in 1:50) { if (!.bg_alive(q)) break; Sys.sleep(0.1) }
  again <- next_pair_idx(d); dir.create(file.path(d, "03_pairs", "P02_c__to__d")); dir.create(file.path(d, "03_pairs", "P04_e__to__f")); nx <- next_pair_idx(d); unlink(d, recursive = TRUE)
  identical(c(a, b, other, again, nx), c(2L, 2L, 3L, 2L, 5L)) })
expect("Round 135 A-435: the engine refuses a second sensitivity analysis of the study while one is running, and says so", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); i <- grep("^    set_go <- function", ap); if (length(i) != 1L) stop("set_go is missing"); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }
  en <- new.env(parent = globalenv()); en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); en$SET_JOBS <- c("run_sens", "run_outliers", "run_ties", "run_harm"); en$busy_with <- function(d, ts) intersect(on, ts); en$conv_on <- function() ""; out <- list(); en$ev <- function(t, ...) out[[length(out) + 1L]] <<- list(t = t, ...); en$bg_go <- function(t, a) out[[length(out) + 1L]] <<- list(t = "started", a = t)
  on <- character(); en$bg_running <- function(d) on; en$.bg_status <- function(j) list(t = j); eval(e, en)
  on <- c("figs", "screen_run"); en$set_go("run_sens", list()); on <- c("figs", "run_outliers"); en$set_go("run_harm", list()); on <- "run_sens"; en$set_go("run_outliers", list(folder = "P01"))
  identical(vapply(out, `[[`, "", "t"), c("started", "sens_done", "outliers_done")) && isFALSE(out[[2]]$ok) && identical(out[[3]]$parent, "P01") && grepl("still running. Nothing was started", out[[3]]$msg, fixed = TRUE) &&
    all(vapply(c("run_sens", "run_outliers", "run_ties", "run_harm"), function(t) any(grepl(sprintf("%s = set_go(\"%s\", a)", t, t), ap, fixed = TRUE)), TRUE)) && !any(grepl("length(studio_pair_folders(h$dir)) + 1L", ap, fixed = TRUE)) })
expect("Round 135 A-435: the screen does not offer the outlier analysis during another sensitivity analysis, nor the reverse", {
  js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"); h <- function(x) any(grepl(x, js, fixed = TRUE))
  h("S.outBusy = true; S.sensBusy = 'outliers'; render(); send('run_outliers'") && h("case 'outliers_done': S.outBusy = false; S.sensBusy = false;") && h("run_outliers: () => { S.outBusy = false; S.sensBusy = false; }") &&
    h("data-a=\"run_outliers\" ' + (wait ? BZ : ran && !busy ? '' : 'disabled')") && h("const busy = !!S.sensBusy, b = (a, v, txt) =>") && !h("/^harm|^pal/.test(S.sensBusy") })
expect("Round 135 A-442: a dataset read while its scale is converted or the conversion is undone never has the old values under the new scale; a swap that was cut off is completed", local({
  r442 <- file.path(tempfile("st442-"), "MR Studio"); d442 <- file.path(library_dir(r442), "Sw"); dir.create(d442, recursive = TRUE)
  g442 <- data.frame(snp = paste0("rs", 1:5), ea = "A", oa = "G", eaf = .3, beta = (1:5) / 100, se = .002, p = .01, n = 1000)
  lib_table_write(g442, d442, "standardised"); lib_table_write(g442, d442, "candidates")
  .scale_recipe_write(d442, list(trait = "Sw", facts = list(kind = "binary", ncase = 200, ncontrol = 800), source = list(type = "import"), original = list(sha256 = "x")))
  good <- function(x) isTRUE(all.equal(x$data$beta, g442$beta / if (is.null(x$recipe$scale_conversion)) 1 else .16)); w442 <- .scale_recipe_write; seen <- list()
  spy <- function(dir, rec) { w442(dir, rec); seen[[length(seen) + 1L]] <<- library_dataset("Sw", r442) }   # a reader between the description and the tables
  on.exit({ assign(".scale_recipe_write", w442, envir = globalenv()); unlink(dirname(r442), recursive = TRUE) }, add = TRUE)
  assign(".scale_recipe_write", spy, envir = globalenv()); try(library_scale_convert("Sw", r442, confirmed = TRUE), silent = TRUE)
  assign(".scale_recipe_write", w442, envir = globalenv()); a442 <- length(seen) == 1L && good(seen[[1]])
  x1 <- library_dataset("Sw", r442); if (is.null(x1$recipe$scale_conversion)) library_scale_convert("Sw", r442, confirmed = TRUE)
  # cut off after the description was written: the tables are still waiting, the process is gone
  rc <- library_recipe("Sw", r442); for (t in c("standardised", "candidates")) { file.rename(lib_table_path(d442, t), lib_table_path(d442, paste0(t, "_logodds"))); file.copy(lib_table_path(d442, paste0(t, "_scale01")), lib_table_path(d442, t)) }
  writeLines(c("convert", "999999", "2026-01-01 00:00:00"), file.path(d442, ".scale_swap")); x2 <- library_dataset("Sw", r442)
  c2 <- good(x2) && !is.null(x2$recipe$scale_conversion) && isTRUE(all.equal(lib_table_read(d442, "candidates")$beta, g442$beta / .16)) && !file.exists(file.path(d442, ".scale_swap"))
  # cut off while the conversion was undone: one table is back, the other is not
  file.copy(lib_table_path(d442, "standardised_scale01"), lib_table_path(d442, "standardised"), overwrite = TRUE); writeLines(c("undo", "999999", "2026-01-01 00:00:00"), file.path(d442, ".scale_swap"))
  x3 <- library_dataset("Sw", r442); c3 <- good(x3) && is.null(x3$recipe$scale_conversion) && isTRUE(all.equal(lib_table_read(d442, "candidates")$beta, g442$beta)) && !length(list.files(d442, "_scale01|_logodds|scale_swap", all.files = TRUE))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ln <- strsplit(ap, "\n", fixed = TRUE)[[1]]; en <- new.env(parent = globalenv()); for (nm in c("SET_JOBS", "busy_with", "lib_in_use", "scale_go")) { i <- grep(sprintf("^    %s <- ", nm), ln); if (length(i) != 1L) return(FALSE); n <- i; repeat { e <- tryCatch(parse(text = ln[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); en$rq <- list(pairs = NULL); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok, list(...)$msg)); en$bg_go <- function(t, a) out <<- c(out, t)
  en$studies_list <- function(...) c("One", "Two"); on <- character(); en$bg_running <- function(d) if (basename(d) == "Two") on else character(); en$.bg_status <- function(j) list(t = j); en$library_list <- en$catalogue_all <- function(...) list()
  en$scale_go(list()); on <- "run_pair"; en$scale_go(list()); on <- "screen_run"; en$scale_go(list()); en$rq <- list(pairs = list(1), dir = "/x/Three"); en$scale_go(list())
  c4 <- identical(out[c(1, 3)], rep("scale_convert", 2)) && grepl('scale_done FALSE An analysis of "Two" is still running', out[2], fixed = TRUE) && grepl('"Three"', out[4], fixed = TRUE)
  a442 && c2 && c3 && c4 && grepl("eaf_fill_panel = { if (nzchar(mu <- lib_in_use())) stop(mu)", ap, fixed = TRUE) && grepl("scale_convert = scale_go(a)", ap, fixed = TRUE) && grepl("if (nzchar(mc <- conv_on())) stop(mc)   # Round 135 (A-442)", ap, fixed = TRUE) }))
expect("Round 135 A-438: no package is built while an analysis of the study writes its results, and no analysis starts while a package is built", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"); h <- function(x) any(grepl(x, js, fixed = TRUE)); en <- new.env(parent = globalenv()); en$conv_on <- function() ""
  for (nm in c("SET_JOBS", "busy_with", "pkg_go", "set_go")) { i <- grep(sprintf("^    %s <- ", nm), ap); if (length(i) != 1L) stop(nm, " is missing"); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); en$rq <- list(pairs = NULL); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok)); en$bg_go <- function(t, a) out <<- c(out, t)
  on <- character(); en$bg_running <- function(d) on; en$.bg_status <- function(j) list(t = j); en$pkg_go(list()); on <- "screen_run"; en$pkg_go(list()); on <- "run_pair"; en$pkg_go(list()); on <- "run_harm"; en$pkg_go(list())
  on <- character(); en$rq <- list(pairs = list(1), dir = "D", pause = FALSE); en$pkg_go(list()); en$rq$dir <- "other"; en$pkg_go(list()); en$rq <- list(pairs = list(1), dir = "D", pause = TRUE); en$pkg_go(list()); on <- "build_package"; en$set_go("run_ties", list())
  identical(out, c("build_package", "build_package", "package_done FALSE", "package_done FALSE", "package_done FALSE", "build_package", "package_done FALSE", "sens_done FALSE")) &&
    any(grepl("build_package = pkg_go(a)", ap, fixed = TRUE)) && any(grepl("if (length(busy_with(rv$h$dir, \"build_package\"))) stop(", ap, fixed = TRUE)) && h("(pkWait ? BZ : canBuild ? '' : 'disabled')") && h("const canBuild = !S.pkgBusy && !pkWait &&") && h("if (S.pkgBusy) { S.notice = { kind: 'err'") })
