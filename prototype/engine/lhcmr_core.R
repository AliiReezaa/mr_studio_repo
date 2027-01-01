# ---- Round 65: LHC-MR, latent heritable confounder MR (Darrous et al. 2021, Nat Commun 12:7274) -----------------------------------
# lhcMR (GitHub LizaDarrous/lhcMR, MIT), pinned. Estimates the causal effect in both directions together with the effects of a latent
# heritable confounder, the direct heritabilities and the cross-trait intercept, from genome-wide summary statistics of both traits.
# Needs, besides the full GWAS, the authors' LD scores (UK10K, 4.65 million variants) and local-LD parameters, and the LD scores
# and HapMap3 list of LDSC (ldsc_core.R) for the cross-trait intercept used as a starting point. The authors' files are fetched
# from the links in the package README and checked by MD5.
# One correction to the package, applied by preparing the inputs: merge_sumstats() builds the LD table without the HLA region
# (chr6:28.5-33.5 Mb, as the paper and README state) but then joins the unfiltered table, so HLA variants stay in. MR Studio
# leaves them out of both traits' files before the call, which gives the documented behaviour.
PIN_LHCMR <- "aee7f348744dc7be8b4e7cd52d645ee225cd8b95"
LHCMR_REF <- list(
  ld = list(url = "https://drive.usercontent.google.com/download?id=1_B8DsGejRpeiW3XxNERWpmSQH2a8NWqS&export=download&confirm=t", file = "LDscores_filtered.csv", bytes = 301084034, md5 = "2e8bffd59f56bfbfadf074222f54ecd1"),
  rho = list(url = "https://drive.usercontent.google.com/download?id=1PwsJ2KiCR2VDVOodEXnQu6Tec54a0HC1&export=download&confirm=t", file = "LD_GM2_2prm.csv", bytes = 222741781, md5 = "75f5309d4dd58180cd610816073b5a59"))
LHCMR_M <- 1e7   # number of variants behind the authors' LD scores, the package default for their files
LHCMR_HLA <- c(28.5e6, 33.5e6)

lhcmr_ref_dir <- function() file.path(ldsc_ref_dir(), "lhcmr")
#' Round 136 (A-445): a file counts as installed only with the size of the authors' file (a cut one counted too); its MD5 is checked before a run.
.lhcmr_whole <- function(w, dir) isTRUE(file.size(file.path(dir, LHCMR_REF[[w]]$file)) == LHCMR_REF[[w]]$bytes)
lhcmr_ref_status <- function(dir = lhcmr_ref_dir()) list(dir = dir, ld = .lhcmr_whole("ld", dir), rho = .lhcmr_whole("rho", dir),
                                                         package = nzchar(system.file(package = "lhcMR")))   # Round 84: installed? (loading it took 1.7 s on the first Results page)
#' Round 100: one LD file, with time for 300 MB (R's default timeout of 60 s ended it) and up to three tries; plain words on failure.
.lhcmr_download <- function(url, f, tries = 3L) {
  old <- options(timeout = max(7200, getOption("timeout"))); on.exit(options(old))
  for (i in seq_len(tries)) { ok <- tryCatch({ utils::download.file(url, f, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok && file.exists(f) && file.size(f) > 0) return(invisible(TRUE)); unlink(f); if (i < tries) Sys.sleep(5) }
  stop(sprintf("The LD file %s of the LHC-MR authors could not be downloaded from Google Drive after %d tries. Check the internet connection and press Download again. If it keeps failing, Google Drive may be limiting downloads of this file for a while; try again later.", basename(f), tries), call. = FALSE)
}
lhcmr_ref_fetch <- function(dir = lhcmr_ref_dir(), files = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (w in c("ld", "rho")) { r <- LHCMR_REF[[w]]; f <- file.path(dir, r$file)
    if (!is.null(files[[w]])) file.copy(files[[w]], f, overwrite = TRUE) else if (!(file.exists(f) && identical(unname(tools::md5sum(f)), r$md5))) { .lhcmr_download(r$url, paste0(f, ".part")); file.rename(paste0(f, ".part"), f) }   # Round 119 (I-239): a stopped download leaves only a .part file, never a file that counts as installed
    if (!identical(unname(tools::md5sum(f)), r$md5)) { unlink(f); stop(sprintf("The downloaded %s is not the authors' pinned file (MD5 differs).", r$file)) } }
  lhcmr_ref_status(dir)
}

#' Summary statistics of one trait in the form lhcMR reads (SNP CHR POS A1 A2 BETA SE TSTAT P N [MAF]): variants of the authors'
#' LD file (chromosome and position taken from it when the dataset has none), HLA left out. Returns the table with a ledger.
lhcmr_prepare <- function(d, ldpos) {
  led <- list(rows = nrow(d))
  if (!("snp" %in% names(d))) stop("LHC-MR needs rsIDs; this dataset identifies variants by position only.")
  if (!("n" %in% names(d)) || all(is.na(d$n))) stop("LHC-MR needs the sample size; give it when importing the dataset.")
  i <- match(d$snp, ldpos$RSID); d <- d[!is.na(i), , drop = FALSE]; i <- i[!is.na(i)]; led$in_ld_file <- nrow(d)
  chr <- ldpos$CHR[i]; pos <- ldpos$POS[i]; hla <- chr == 6 & pos >= LHCMR_HLA[1] & pos <= LHCMR_HLA[2]
  d <- d[!hla, , drop = FALSE]; chr <- chr[!hla]; pos <- pos[!hla]; led$hla_removed <- sum(hla)
  z <- d$beta / d$se
  out <- data.frame(SNP = d$snp, CHR = chr, POS = pos, A1 = d$ea, A2 = d$oa, BETA = d$beta, SE = d$se, TSTAT = z, P = 2 * stats::pnorm(-abs(z)), N = d$n, stringsAsFactors = FALSE)
  if ("eaf" %in% names(d) && any(is.finite(d$eaf))) out$MAF <- pmin(d$eaf, 1 - d$eaf)
  out <- out[is.finite(out$TSTAT) & is.finite(out$N), , drop = FALSE]; led$kept <- nrow(out); attr(out, "ledger") <- led; out
}

#' Script for one pair. `cores` > 1 uses parallel::mclapply (not on Windows).
lhcmr_script <- function(folder, files, labels, ldf, rhof, ldsc_dir, hm3, seed, cores, sp_pair = 50L, nblock = 200L, bfile = "", plink = "", per_worker_gb = 1) {
  q <- function(s) encodeString(s, quote = "\"")
  c("# MR Studio: LHC-MR, latent heritable confounder Mendelian randomisation (Darrous et al. 2021, Nat Commun 12:7274).",
    sprintf("# Package: lhcMR commit %s (GitHub LizaDarrous/lhcMR); cross-trait intercept with GenomicSEM commit %s.", PIN_LHCMR, PIN_GENOMICSEM),
    "# Run from the study folder. The summary statistics in 02_datasets/lhcmr were prepared by MR Studio from the Data library files",
    "# (variants of the authors' LD file, HLA chr6:28.5-33.5 Mb left out as the paper states); each has a record of what was removed.",
    sprintf("PAIR <- %s", q(folder)), sprintf("TRAITS <- c(%s)   # X = %s, Y = %s", paste(vapply(files, q, ""), collapse = ", "), labels[1], labels[2]),
    sprintf("LD_FILE <- %s; RHO_FILE <- %s   # authors' LD scores and local-LD parameters", q(ldf), q(rhof)),
    sprintf("LDSC_LD <- %s; HM3 <- %s", q(ldsc_dir), q(hm3)),
    sprintf("seed <- %dL; CORES <- %dL; SP_PAIR <- %dL; N_BLOCK <- %dL", as.integer(seed), as.integer(cores), as.integer(sp_pair), as.integer(nblock)),
    "if (!requireNamespace(\"lhcMR\", quietly = TRUE)) stop(\"Package lhcMR is not installed (GitHub LizaDarrous/lhcMR).\")",
    "suppressPackageStartupMessages(library(lhcMR))   # the package calls fread, inner_join and %>% without prefixes",
    sprintf("BFILE <- %s; PLINK <- %s   # 1000 Genomes EUR panel and PLINK of MR Studio", q(bfile), q(plink)),
    "# The IVW starting points clump instruments with TwoSampleMR::clump_data, which by default asks the OpenGWAS server (a token is",
    "# needed). Here the same function clumps locally with PLINK against the same 1000 Genomes EUR panel (its bfile and plink_bin arguments).",
    "options(mrstudio.bfile = BFILE, mrstudio.plink = PLINK)   # read at call time, so a second run in the same session uses its own paths",
    "if (nzchar(BFILE) && nzchar(PLINK) && !isTRUE(attr(TwoSampleMR::clump_data, \"mrstudio_local\"))) {   # wrapped once per session",
    "  cd <- TwoSampleMR::clump_data; f <- function(dat, ...) cd(dat, ..., bfile = getOption(\"mrstudio.bfile\"), plink_bin = getOption(\"mrstudio.plink\"))",
    "  attr(f, \"mrstudio_local\") <- TRUE; utils::assignInNamespace(\"clump_data\", f, \"TwoSampleMR\") }",
    "od <- normalizePath(file.path(\"04_across_pairs\", \"lhcmr\", PAIR), mustWork = FALSE); dir.create(od, recursive = TRUE, showWarnings = FALSE)",
    "inp <- lapply(TRAITS, function(f) as.data.frame(data.table::fread(f)))",
    "old <- setwd(od)   # lhcMR writes its tables into the working directory (restored at the end; on.exit would fire at once under sys.source)",
    "invisible(loadNamespace(\"ieugwasr\"))   # it draws a random number when it first loads; loaded before the seed, every run (also a second one in the same session) gets the same starting points",
    "RNGkind(\"L'Ecuyer-CMRG\", \"Inversion\", \"Rejection\"); set.seed(seed)   # also reproducible with parallel::mclapply",
    "df <- merge_sumstats(inp, c(\"X\", \"Y\"), LD_FILE, RHO_FILE)",
    "sp <- calculate_SP(df, c(\"X\", \"Y\"), run_ldsc = TRUE, run_MR = TRUE, saveRFiles = TRUE, hm3 = HM3, ld = LDSC_LD, nStep = 2, SP_single = 3, SP_pair = SP_PAIR, SNP_filter = 10, nCores = CORES)",
    "# Adaptive, resumable runner (MR Studio): the statements of the installed lhc_mr(), in order, with its two parallel steps",
    "# (50 starting-point fits, 200 jackknife fits) scheduled a batch at a time by the memory free now (at most CORES workers), each",
    "# finished fit saved in units/, so a stopped run resumes. Results equal lhc_mr()'s exactly (validation/darrous2021_lhcmr).",
    paste(".num1 <-", paste(deparse(.num1), collapse = "\n")), paste("mem_info <-", paste(deparse(mem_info), collapse = "\n")),
    strsplit(LHCMR_RUNNER_SRC, "\n", fixed = TRUE)[[1]],
    sprintf("PER_WORKER_GB <- %s   # estimated memory of one worker for these data", format(signif(per_worker_gb, 3))),
    "STATUS <- normalizePath(file.path(old, \"04_across_pairs\", \"lhcmr\", paste0(PAIR, \"_status.json\")), mustWork = FALSE)",
    "lhcmr_adaptive(sp, c(\"X\", \"Y\"), nBlock = N_BLOCK, ck = \"units\", max_workers = CORES, per_worker_gb = PER_WORKER_GB, status = STATUS, mem = mem_info, seed = seed)",
    "s <- utils::read.csv(\"SummarisedResults_X-Y.csv\", row.names = 1, check.names = FALSE)",
    "out <- data.frame(parameter = colnames(s), estimate = as.numeric(s[1, ]), se = as.numeric(s[2, ]), p = as.numeric(s[3, ]), stringsAsFactors = FALSE)",
    "out$ci_lower <- out$estimate - 1.96 * out$se; out$ci_upper <- out$estimate + 1.96 * out$se; out$variants <- nrow(df); out$variants_used <- nrow(sp$input.df_filtered)",
    "jk <- utils::read.csv(sprintf(\"%dblockJK_summary_X-Y.csv\", N_BLOCK)); out$bimodal <- jk$bimod[match(out$parameter, jk$Parameter)] %in% c(TRUE, \"TRUE\")",
    "out$axy_ivw <- sp$axy_MR; out$ayx_ivw <- sp$ayx_MR",
    "setwd(old); utils::write.csv(out, file.path(\"04_across_pairs\", \"lhcmr\", paste0(PAIR, \"_results.csv\")), row.names = FALSE)",
    "out")
}

# Each parallel worker holds a copy of the merged data (several GB with full GWAS), so the default stays gentle: at most 2 workers,
# fewer on small machines, 1 on Windows (no forking). MRSTUDIO_LHCMR_CORES overrides it. The run is also given low priority.
lhcmr_cores <- function() { e <- suppressWarnings(as.integer(Sys.getenv("MRSTUDIO_LHCMR_CORES", ""))); if (is.finite(e) && e >= 1L) return(e)
  if (.Platform$OS.type == "windows") 1L else max(1L, min(2L, parallel::detectCores() %/% 4L)) }

#' Prepare both datasets, write and run the LHC-MR script of a pair (long: one to several hours on the default 2 workers).
lhcmr_pair_run <- function(h, pair, root = studies_root(), dir = lhcmr_ref_dir(), ldsc = ldsc_ref_dir(), cores = lhcmr_cores(), sp_pair = 50L, nblock = 200L) {
  if (isTRUE(pair$mv) || is.null(pair$folder)) stop("LHC-MR is for a pair with one exposure.")
  ids <- full_gwas_ids(c(pair$ex, pair$out), root); if (!all(startsWith(ids, "lib:"))) stop("LHC-MR needs the full summary statistics of both traits, imported into the Data library.")
  st <- lhcmr_ref_status(dir); if (!st$ld || !st$rho) stop("The LD files of the LHC-MR authors are not installed yet, or one of them is not complete. Press Download to fetch them.")
  for (w in c("ld", "rho")) if (!identical(unname(tools::md5sum(file.path(dir, LHCMR_REF[[w]]$file))), LHCMR_REF[[w]]$md5)) stop(sprintf("The LD file %s is not the file of the LHC-MR authors (its MD5 differs). Press Download to fetch it again.", LHCMR_REF[[w]]$file), call. = FALSE)
  if (!ldsc_ref_status(ldsc)$official) stop("LHC-MR uses the European LD scores of LDSC for the cross-trait intercept; install them first.")
  ds <- lapply(ids, function(i) library_dataset(sub("^lib:", "", i), root))
  i <- ldref_info(lapply(ds, `[[`, "recipe"), "lhcmr", ldsc); if (nzchar(i$refused)) stop(i$refused, call. = FALSE)   # Round 81: European only, with the reason
  ldpos <- NULL; rel <- file.path("02_datasets", "lhcmr"); dir.create(file.path(h$dir, rel), recursive = TRUE, showWarnings = FALSE); files <- character(2)
  for (k in 1:2) { tr <- ds[[k]]$recipe$trait; f <- file.path(rel, paste0(.ldsc_slug(tr), ".tsv.gz")); files[k] <- f
    if (!prep_current(h$dir, f, ds[[k]]$recipe)) {
      if (is.null(ldpos)) { ldpos <- as.data.frame(data.table::fread(file.path(dir, LHCMR_REF$ld$file), select = c("chr", "pos", "rs"))); names(ldpos) <- c("CHR", "POS", "RSID") }   # the authors' file: chr, pos, rs
      m <- lhcmr_prepare(ds[[k]]$data, ldpos)
      if (nrow(m) < 500000L) stop(sprintf("\"%s\" has %s variants in the LHC-MR LD file; LHC-MR needs genome-wide summary statistics.", tr, format(nrow(m), big.mark = ",")))
      data.table::fwrite(m, file.path(h$dir, f), sep = "\t")
      jf <- sub("\\.tsv\\.gz$", "_preparation.json", f); atomic_write_text(file.path(h$dir, jf), jsonlite::toJSON(c(list(trait = tr, dataset_sha256 = ds[[k]]$recipe$original$sha256, dataset_key = ds_key(ds[[k]]$recipe)), attr(m, "ledger")), auto_unbox = TRUE, pretty = TRUE))
      manifest_register(h$dir, c(f, jf), role = "lhcmr_input") } }
  rd <- file.path("04_across_pairs", "lhcmr"); dir.create(file.path(h$dir, rd), recursive = TRUE, showWarnings = FALSE); sf <- file.path(h$dir, rd, paste0(pair$folder, ".R"))
  writeLines(lhcmr_script(pair$folder, files, c(pair$exName, pair$outName), normalizePath(file.path(dir, LHCMR_REF$ld$file), winslash = "/"), normalizePath(file.path(dir, LHCMR_REF$rho$file), winslash = "/"),
                          normalizePath(ldsc_ld_folder("official", ldsc), winslash = "/"), normalizePath(file.path(ldsc, "w_hm3.snplist"), winslash = "/"), .across_seed("lhcmr", pair$folder, sf), cores, sp_pair, nblock, per_worker_gb = LHCMR_CAL$per_worker_gb_per_mvar * lhcmr_variants_bound(pair, root) / 1e6,
                          bfile = if (file.exists(file.path(ld_panel_dir(), "EUR.bed"))) normalizePath(file.path(ld_panel_dir(), "EUR"), winslash = "/", mustWork = FALSE) else "", plink = if (is.na(plink_bin())) "" else plink_bin()), sf)
  old <- setwd(h$dir); res <- tryCatch({ utils::capture.output(sys.source(sf, envir = new.env(parent = globalenv()), keep.source = FALSE))
    utils::read.csv(file.path(rd, paste0(pair$folder, "_results.csv")), stringsAsFactors = FALSE) }, finally = setwd(old))
  manifest_register(h$dir, c(file.path(rd, paste0(pair$folder, c(".R", "_results.csv"))), file.path(rd, pair$folder, setdiff(list.files(file.path(h$dir, rd, pair$folder), recursive = TRUE), list.files(file.path(h$dir, rd, pair$folder), recursive = TRUE, pattern = "^stage[0-9]+_[0-9]+\\.rds$")))), role = "lhcmr")
  attr(res, "labels") <- c(x = pair$exName, y = pair$outName); res
}

lhcmr_pair_read <- function(h, pair) { f <- file.path(h$dir, "04_across_pairs", "lhcmr", paste0(pair$folder, "_results.csv"))
  if (!file.exists(f)) return(NULL); r <- utils::read.csv(f, stringsAsFactors = FALSE); attr(r, "labels") <- c(x = pair$exName, y = pair$outName); r }

LHCMR_METHODS_TEXT <- "Causal effects in both directions were also estimated with LHC-MR, which models a latent heritable confounder of the two traits and uses genome-wide summary statistics rather than instruments only; standard errors are from a 200-block jackknife [Darrous 2021]. The model has one confounder, and its authors did not report results for exposures with a heritability below 2.5%."
lhcmr_text <- function(res) {
  if (!is.data.frame(res) || !nrow(res)) return(character())
  l <- attr(res, "labels"); g <- function(p) res[res$parameter == p, ][1, ]
  f <- function(r) sprintf("%s (95%% CI %s to %s; P %s)", .fnum(r$estimate), .fnum(r$ci_lower), .fnum(r$ci_upper), .peq(r$p))
  tx <- g("tX"); ty <- g("tY")
  sprintf("LHC-MR (%s variants, every tenth used): %s on %s %s, and %s on %s %s; latent confounder effects %s on %s and %s on %s (P %s and %s); cross-trait intercept %s.%s",
          format(res$variants[1], big.mark = ","), l[["x"]], l[["y"]], f(g("axy")), l[["y"]], l[["x"]], f(g("ayx")), .fnum(tx$estimate), l[["x"]], .fnum(ty$estimate), l[["y"]], .peq(tx$p), .peq(ty$p), .fnum(g("iXY")$estimate),
          if (any(res$bimodal)) " The jackknife distribution of at least one parameter was bimodal, which the authors read as two competing solutions; interpret with care." else "")
}

# ---- Background run (one to two hours): separate R process, status in 04_across_pairs/lhcmr/<pair>_status.json ----------------------
.lhcmr_status_file <- function(dir, folder) file.path(dir, "04_across_pairs", "lhcmr", paste0(folder, "_status.json"))
lhcmr_job_read <- function(h, pair) { f <- .lhcmr_status_file(h$dir, pair$folder); if (!file.exists(f)) return(NULL); j <- tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
  # a run whose process is gone (app or computer closed) is reported as stopped: starting it again continues from the saved fits
  if (!is.null(j) && j$state %in% c("running", "paused") && !is.null(j$pid) && !.pid_alive(j$pid, j$time))
    j <- list(state = "stopped", msg = "The run stopped (the app or the computer was closed). Run it again to continue from the fits already saved.", time = j$time)
  # Round 119 (I-239): a run whose R process never started (no process id long after it was started, or a log saying R could not start)
  lg <- file.path(dirname(f), paste0(pair$folder, "_job.log")); t0 <- sub("_status\\.json$", "_started.txt", f)
  if (!is.null(j) && job_never_started(j$state, j$pid, if (file.exists(t0)) log_read(t0, n = 1L)[1] else j$time, lg)) j <- list(state = "error", msg = job_never_started_msg("LHC-MR", lg), time = j$time)
  if (!is.null(j) && file.exists(t0)) j$started <- log_read(t0, n = 1L)[1]
  j }
#' Round 136 (A-448): the process of a saved status (since: its time). Only the number was compared, so after a restart of the computer another
#' program with that number made a stopped run look as if it went on.
.pid_alive <- function(pid, since = NULL) .bg_alive(pid, since)
#' Upper bound of the variants LHC-MR will use for a pair (the smaller dataset, capped at the authors' LD file), read from the recipes.
lhcmr_variants_bound <- function(pair, root = studies_root()) {
  r <- vapply(full_gwas_ids(c(pair$ex, pair$out), root), function(i) tryCatch(as.numeric(library_recipe(sub("^lib:", "", i), root)$rows_kept %||% NA), error = function(e) NA_real_), 0)
  min(c(r[is.finite(r)], 4.65e6))
}
#' The settings offered for a pair now (only safe ones), with the memory read.
lhcmr_pair_options <- function(pair, root = studies_root()) { v <- lhcmr_variants_bound(pair, root); o <- lhcmr_options(v); attr(o, "variants") <- v; o }

lhcmr_pair_start <- function(h, pair, root = studies_root(), engine = getOption("mrgui.engine_dir", ""), cores = NULL) {
  if (is.null(cores)) cores <- lhcmr_cores()
  ok <- lhcmr_pair_options(pair, root); if (!(as.integer(cores) %in% ok$workers)) {
    mi <- attr(ok, "memory"); stop(if (!nrow(ok)) sprintf("Not enough free memory for LHC-MR now (%.1f GB free of %.0f GB; one worker needs about %.1f GB free). Close other programs, then try again.", mi$available_gb, mi$total_gb, lhcmr_estimate(attr(ok, "variants"), 1L)$memory_gb / RES_SAFE_SHARE)
         else sprintf("%d workers would not fit safely in the memory free now; choose one of the settings offered (%s).", as.integer(cores), paste(ok$workers, collapse = ", ")), call. = FALSE) }
  j <- lhcmr_job_read(h, pair); if (!is.null(j) && identical(j$state, "running")) stop("LHC-MR is already running for this pair.")
  sf <- .lhcmr_status_file(h$dir, pair$folder); dir.create(dirname(sf), recursive = TRUE, showWarnings = FALSE)
  pj <- file.path(dirname(sf), paste0(pair$folder, "_job.json")); writeLines(jsonlite::toJSON(pair[c("folder", "ex", "out", "exName", "outName")], auto_unbox = TRUE), pj)
  job <- file.path(dirname(sf), paste0(pair$folder, "_job.R"))
  writeLines(c("a <- commandArgs(TRUE); engine <- a[1]; sdir <- a[2]; root <- a[3]; pj <- a[4]; sf <- a[5]; cores <- as.integer(a[6])",
    "st <- function(state, msg = '') writeLines(jsonlite::toJSON(list(state = state, msg = msg, pid = Sys.getpid(), time = format(Sys.time(), '%Y-%m-%d %H:%M:%S')), auto_unbox = TRUE), sf)",
    "invisible(tools::psnice(value = 15L))   # low priority, so the computer stays responsive during the one to two hours",
    "tryCatch({ options(mrgui.engine_dir = engine); source(file.path(engine, 'studio_core.R')); load_contracts(find_contracts_dir(engine))",
    "  for (f in c('bg_core.R', 'resource_core.R', 'import_core.R', 'fullgwas_core.R', 'ld_core.R', 'ldsc_core.R', 'lhcmr_runner.R', 'lhcmr_core.R')) source(file.path(engine, f))",
    "  mem_guard_start(Sys.getpid(), sf)   # a separate process stops the run if free memory falls too low",
    "  st('running', 'Preparing the data and the starting points.')   # records this process, so a closed app is noticed later",
    "  pair <- jsonlite::fromJSON(pj); lhcmr_pair_run(list(dir = sdir), pair, root = root, cores = cores); st('done')",
    "}, error = function(e) st('error', conditionMessage(e)))"), job)
  writeLines(jsonlite::toJSON(list(state = "running", msg = "", time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")), auto_unbox = TRUE), sf)
  writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), sub("_status\\.json$", "_started.txt", sf))   # Round 119 (I-241): "Running since" is the start, not the last progress write
  rscript_background(c("--vanilla", shQuote(job), shQuote(engine), shQuote(h$dir), shQuote(root), shQuote(pj), shQuote(sf), cores),
                     log = file.path(dirname(sf), paste0(pair$folder, "_job.log")), vars = list(MRGUI_LDSC_DIR = ldsc_ref_dir(), MRGUI_STUDIES_DIR = root))
  invisible(lhcmr_job_read(h, pair))
}

#' Download the authors' two LD files (about 500 MB) in a separate R process; progress is the size of the files.
lhcmr_fetch_start <- function(dir = lhcmr_ref_dir(), engine = getOption("mrgui.engine_dir", "")) {
  if (isTRUE(settings_read()$offline)) stop("Offline mode is on in Settings, so nothing is downloaded. Turn it off to download the reference files.", call. = FALSE)   # Round 138 (A-587)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE); sf <- file.path(dir, "fetch_status.json")
  # Round 119 (I-239): with its time, a log and its process id, so a download whose R never started, or that was stopped, is noticed
  writeLines(jsonlite::toJSON(list(state = "running", msg = "", time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")), auto_unbox = TRUE), sf)
  code <- sprintf("sf <- %s; j <- jsonlite::fromJSON(sf); j$pid <- Sys.getpid(); writeLines(jsonlite::toJSON(j, auto_unbox = TRUE), sf); tryCatch({ for (f in c('bg_core.R', 'ldsc_core.R', 'lhcmr_core.R')) source(file.path(%s, f)); lhcmr_ref_fetch(%s); writeLines(jsonlite::toJSON(list(state = 'done', msg = ''), auto_unbox = TRUE), sf) }, error = function(e) writeLines(jsonlite::toJSON(list(state = 'error', msg = conditionMessage(e)), auto_unbox = TRUE), sf))",
                  deparse(sf), deparse(engine), deparse(dir))
  rscript_background(c("--vanilla", "-e", shQuote(code)), log = file.path(dir, "fetch.log")); invisible(TRUE)
}
lhcmr_status <- function(h = NULL, pair = NULL, dir = lhcmr_ref_dir()) {
  f <- file.path(dir, "fetch_status.json"); fj <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f), error = function(e) NULL) else NULL
  if (!is.null(fj) && identical(fj$state, "running")) {   # Round 119 (I-239): a download that never started, or whose process is gone
    lg <- file.path(dir, "fetch.log")
    if (exists("job_never_started", mode = "function") && job_never_started(fj$state, fj$pid, fj$time %||% format(file.mtime(f), "%Y-%m-%d %H:%M:%S"), lg)) fj <- list(state = "error", msg = job_never_started_msg("The download", lg))
    else if (!is.null(fj$pid) && !.pid_alive(fj$pid, fj$time)) fj <- list(state = "error", msg = "The download stopped (the app or the computer was closed). Click Download to try again.") }
  mb <- sum(file.size(file.path(dir, c(LHCMR_REF$ld$file, LHCMR_REF$rho$file, paste0(c(LHCMR_REF$ld$file, LHCMR_REF$rho$file), ".part")))), na.rm = TRUE) / 1e6
  if (identical(fj$state, "error") && grepl("^download from '", fj$msg %||% "")) fj$msg <- "The LD files of the LHC-MR authors could not be downloaded from Google Drive. Check the internet connection and press Download again; a partly downloaded file is checked and replaced."   # Round 101: an error saved by an earlier version showed R's raw message
  c(lhcmr_ref_status(dir), list(fetch = fj, fetched_mb = round(mb), ldsc_official = ldsc_ref_status()$official, job = if (!is.null(h) && !is.null(pair)) lhcmr_job_read(h, pair) else NULL))
}
