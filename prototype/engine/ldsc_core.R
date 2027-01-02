# ---- Round 64: LD scores and cross-trait LD score regression (Bulik-Sullivan et al. 2015, Nat Genet 47:291 and 47:1236) ----------
# LD score regression needs LD scores of the HapMap3 variants. Two sources:
#   1. the official European LD scores of the LDSC authors (eur_w_ld_chr: 1000 Genomes Europeans, 1 cM windows, sum of r2 over
#      HapMap3 variants), from the copy on Zenodo (CC BY 4.0) since the Broad Institute links went offline; pinned by MD5;
#   2. LD scores computed here from the 1000 Genomes Phase 3 panel the app already uses for clumping (any of the five
#      super-populations), with the estimator of the LDSC software (bulik/ldsc 2fdeeb3, ldscore/ldscore.py): genotypes centred
#      with missing values set to the mean, scaled by their standard deviation, r2 corrected for sample size as r2 - (1 - r2)/(n - 2),
#      summed over the HapMap3 variants within the window (both sides, the variant itself included).
# The regression itself is GenomicSEM::ldsc (Grotzinger et al. 2019, Nat Hum Behav 3:513), which reimplements LDSC in R.
LDSC_REF <- list(
  w_ld = list(url = "https://zenodo.org/api/records/8182036/files/eur_w_ld_chr.tar.gz/content", md5 = "e2f16343c4cfaa76caa7d0c03d26b489",
              bytes = 33357890, doi = "10.5281/zenodo.8182036", what = "LD scores of the LDSC authors (eur_w_ld_chr), 1000 Genomes Europeans"),
  hm3 = list(url = "https://zenodo.org/api/records/7773502/files/w_hm3.snplist.gz/content", md5 = "153ecc2bcfa740afafe656e6a384d769",
             bytes = 5221397, doi = "10.5281/zenodo.7773502", what = "HapMap3 variant list of the LDSC authors (w_hm3.snplist)"))
LDSC_PIN <- "2fdeeb3b44379408794154993dbd6101b8946b7e"   # bulik/ldsc commit whose estimator is reproduced

ldsc_ref_dir <- function() { d <- Sys.getenv("MRGUI_LDSC_DIR", ""); if (nzchar(d)) d else file.path(tools::R_user_dir("MRStudio", "data"), "ldsc") }
.ldsc_md5 <- function(f) unname(tools::md5sum(f))

#' Download and check the official files (each is checked against its pinned MD5 before use). Returns the status.
ldsc_ref_fetch <- function(what = c("hm3", "w_ld"), dir = ldsc_ref_dir(), files = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (w in what) {
    r <- LDSC_REF[[w]]; f <- files[[w]] %||% file.path(dir, basename(dirname(r$url)))
    if (is.null(files[[w]]) && !(file.exists(f) && identical(.ldsc_md5(f), r$md5))) utils::download.file(r$url, f, mode = "wb", quiet = TRUE)
    if (!identical(.ldsc_md5(f), r$md5)) stop(sprintf("The downloaded %s is not the pinned file (MD5 differs).", r$what))
    if (w == "hm3") { x <- utils::read.table(gzfile(f), header = TRUE, stringsAsFactors = FALSE); pt <- file.path(dir, "w_hm3.snplist.part"); utils::write.table(x, pt, sep = "\t", quote = FALSE, row.names = FALSE); if (!file.rename(pt, file.path(dir, "w_hm3.snplist"))) stop("The HapMap3 variant list could not be put in its folder.") }
    else {
      up <- file.path(dir, "unpack_w_ld"); unlink(up, recursive = TRUE); dir.create(up); utils::untar(f, exdir = up)
      if (!.ldsc_complete(file.path(up, "eur_w_ld_chr"))) { unlink(up, recursive = TRUE); stop("The LD scores could not be unpacked completely. Check the free space of the disk, then try again.") }
      unlink(file.path(dir, "eur_w_ld_chr"), recursive = TRUE)
      if (!file.rename(file.path(up, "eur_w_ld_chr"), file.path(dir, "eur_w_ld_chr"))) stop("The LD scores could not be put in their folder.")
      unlink(up, recursive = TRUE)
    }
    writeLines(c(paste("source:", r$url), paste("DOI:", r$doi), paste("MD5:", r$md5), "licence: CC BY 4.0", paste("installed:", format(Sys.Date()))), file.path(dir, paste0("SOURCE_", w, ".txt")))
  }
  ldsc_ref_status(dir)
}

.ldsc_complete <- function(d) dir.exists(d) && all(file.exists(file.path(d, paste0(1:22, ".l2.ldscore.gz")))) && all(file.exists(file.path(d, paste0(1:22, ".l2.M_5_50"))))
ldsc_ref_status <- function(dir = ldsc_ref_dir()) {
  pops <- if (dir.exists(file.path(dir, "computed"))) Filter(function(p) .ldsc_complete(file.path(dir, "computed", p)), list.files(file.path(dir, "computed"))) else character()
  list(dir = dir, hm3 = file.exists(file.path(dir, "w_hm3.snplist")), official = .ldsc_complete(file.path(dir, "eur_w_ld_chr")), computed = as.list(pops))
}
#' Folder of the LD scores for a source: "official" (European) or a super-population code of the computed scores.
ldsc_ld_folder <- function(source = "official", dir = ldsc_ref_dir()) if (identical(source, "official")) file.path(dir, "eur_w_ld_chr") else file.path(dir, "computed", source)

# PLINK .bed decoding: 2 bits per person, first person in the lowest bits; codes 00, 01, 10, 11 = 2, NA, 1, 0 copies of the A1 allele.
.BED_LUT <- local({ v <- c(2, NA, 1, 0); t(vapply(0:255, function(b) v[bitwAnd(bitwShiftR(b, c(0L, 2L, 4L, 6L)), 3L) + 1L], numeric(4))) })
.bed_cols <- function(raw, j, n) { g <- .BED_LUT[as.integer(raw[, j, drop = FALSE]) + 1L, , drop = FALSE]
  matrix(t(g), ncol = length(j))[seq_len(n), , drop = FALSE] }   # people x variants (byte rows interleave 4 people each)
.ldsc_std <- function(g) { m <- colMeans(g, na.rm = TRUE); i <- which(is.na(g), arr.ind = TRUE); if (nrow(i)) g[i] <- m[i[, 2]]
  g <- sweep(g, 2, m); s <- sqrt(colMeans(g^2)); s[s == 0] <- 1; sweep(g, 2, s, "/") }

#' LD scores of one PLINK fileset (variants already restricted to HapMap3), as in ldsc --l2: returns CHR SNP BP CM MAF L2.
#' `coord` is the position used for the window (cM with `wind` = 1, or base pairs with `wind` = 1e6).
ldsc_l2_bfile <- function(prefix, coord = NULL, wind = 1e6, block = 1000L) {
  bim <- utils::read.table(paste0(prefix, ".bim"), stringsAsFactors = FALSE, col.names = c("CHR", "SNP", "CM", "BP", "A1", "A2"))
  n <- length(readLines(paste0(prefix, ".fam"))); nb <- ceiling(n / 4); m <- nrow(bim)
  con <- file(paste0(prefix, ".bed"), "rb"); sig <- readBin(con, "raw", 3); raw <- matrix(readBin(con, "raw", nb * m), nb, m); close(con)
  if (!identical(sig, as.raw(c(0x6c, 0x1b, 0x01)))) stop("Not a variant-major PLINK .bed file: ", prefix)
  # SNP filter of ldsc (__filter_snps_maf__): keep polymorphic variants with fewer than n heterozygous-or-missing people
  keep <- logical(m); frq <- numeric(m)
  for (s in split(seq_len(m), ceiling(seq_len(m) / 5000))) { g <- .bed_cols(raw, s, n)
    f <- colMeans(g, na.rm = TRUE) / 2; hm <- colSums(is.na(g) | g == 1); frq[s] <- f; keep[s] <- pmin(f, 1 - f) > 0 & hm < n }
  bim <- bim[keep, ]; raw <- raw[, keep, drop = FALSE]; frq <- frq[keep]; m <- nrow(bim)
  x <- if (is.null(coord)) bim$BP else coord[keep]
  lo <- findInterval(x - wind, x, left.open = TRUE) + 1L; hi <- findInterval(x + wind, x)   # window: |x_j - x_i| <= wind
  l2 <- numeric(m)
  for (a in split(seq_len(m), ceiling(seq_len(m) / block))) {
    b <- seq.int(lo[a[1]], hi[a[length(a)]]); za <- .ldsc_std(.bed_cols(raw, a, n)); zb <- .ldsc_std(.bed_cols(raw, b, n))
    r2 <- (crossprod(za, zb) / n)^2; u <- r2 - (1 - r2) / (n - 2)
    u[abs(outer(x[a], x[b], "-")) > wind] <- 0; l2[a] <- rowSums(u)
  }
  data.frame(CHR = bim$CHR, SNP = bim$SNP, BP = bim$BP, CM = if (is.null(coord)) bim$CM else x, MAF = pmin(frq, 1 - frq), L2 = l2, stringsAsFactors = FALSE)
}

#' Compute LD scores in LDSC format (<chr>.l2.ldscore.gz, <chr>.l2.M, <chr>.l2.M_5_50) from the 1000 Genomes panel of `pop`.
#' Window 1 cM when a genetic map is given (`cm`: named vector rsID -> cM, e.g. the map positions of the official files), else 1 Mb.
ldsc_ldscores_compute <- function(pop = "EUR", out = ldsc_ld_folder(pop), hm3 = file.path(ldsc_ref_dir(), "w_hm3.snplist"), panel = ld_panel_dir(),
                                  bin = plink_bin(), cm = NULL, chroms = 1:22, progress = function(chr, done) NULL) {
  if (!file.exists(hm3)) stop("The HapMap3 variant list is missing; download it first.")
  if (is.na(bin)) stop("PLINK is not available.")
  bf <- file.path(panel, pop); if (!file.exists(paste0(bf, ".bed"))) stop("The 1000 Genomes panel for ", pop, " is not installed.")
  dir.create(out, recursive = TRUE, showWarnings = FALSE); tmp <- tempfile("ldsc"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  snps <- utils::read.table(hm3, header = TRUE, stringsAsFactors = FALSE)$SNP; ex <- file.path(tmp, "hm3.txt"); writeLines(snps, ex)
  for (k in seq_along(chroms)) { ch <- chroms[k]; pre <- file.path(tmp, paste0("c", ch))
    st <- system2(bin, c("--bfile", shQuote(bf), "--chr", ch, "--extract", shQuote(ex), "--make-bed", "--out", shQuote(pre), "--silent"), stdout = FALSE, stderr = FALSE)
    if (st != 0 || !file.exists(paste0(pre, ".bed"))) stop("PLINK could not extract chromosome ", ch, ".")
    bim <- utils::read.table(paste0(pre, ".bim"), stringsAsFactors = FALSE)
    if (anyDuplicated(bim$V2)) { writeLines(bim$V2[!duplicated(bim$V2) & !duplicated(bim$V2, fromLast = TRUE)], file.path(tmp, "u.txt"))
      system2(bin, c("--bfile", shQuote(pre), "--extract", shQuote(file.path(tmp, "u.txt")), "--make-bed", "--out", shQuote(paste0(pre, "u")), "--silent"), stdout = FALSE, stderr = FALSE); pre <- paste0(pre, "u"); bim <- utils::read.table(paste0(pre, ".bim"), stringsAsFactors = FALSE) }
    coord <- if (!is.null(cm)) unname(cm[bim$V2]) else NULL
    if (!is.null(coord)) { if (anyNA(coord)) { ok <- !is.na(coord); writeLines(bim$V2[ok], file.path(tmp, "m.txt"))
        system2(bin, c("--bfile", shQuote(pre), "--extract", shQuote(file.path(tmp, "m.txt")), "--make-bed", "--out", shQuote(paste0(pre, "m")), "--silent"), stdout = FALSE, stderr = FALSE)
        pre <- paste0(pre, "m"); bim <- utils::read.table(paste0(pre, ".bim"), stringsAsFactors = FALSE); coord <- unname(cm[bim$V2]) }
      if (is.unsorted(coord)) stop("The genetic map is not in the order of the positions on chromosome ", ch, ".") }
    d <- ldsc_l2_bfile(pre, coord, wind = if (is.null(coord)) 1e6 else 1)
    if (ch == 6) d <- d[!(d$BP >= 25e6 & d$BP <= 34e6), ]   # HLA rows left out after computing, as in the official 6.l2 files (other scores unchanged)
    con <- gzfile(file.path(out, paste0(ch, ".l2.ldscore.gz")), "w"); utils::write.table(d, con, sep = "\t", quote = FALSE, row.names = FALSE); close(con)
    writeLines(as.character(nrow(d)), file.path(out, paste0(ch, ".l2.M"))); writeLines(as.character(sum(d$MAF > 0.05)), file.path(out, paste0(ch, ".l2.M_5_50")))
    progress(ch, k / length(chroms))
  }
  writeLines(c(sprintf("LD scores computed by MR Studio from the 1000 Genomes Phase 3 panel (%s) with the estimator of ldsc %s.", pop, LDSC_PIN),
               "Sum of the sample-size corrected r2 over HapMap3 variants (w_hm3.snplist), the variant itself included. HLA (chr6 25-34 Mb) left out.",
               if (is.null(cm)) "Window: 1 Mb on each side." else "Window: 1 cM on each side (genetic map positions of the official LD score files).",
               paste("computed:", format(Sys.Date()))), file.path(out, "README"))
  invisible(out)
}

# ---- Summary statistics for LDSC (as munge_sumstats.py with --merge-alleles w_hm3.snplist) -----------------------------------------
# Kept: HapMap3 variants whose two alleles are those of the list (strand-ambiguous A/T and C/G never are), MAF >= 0.01 when the
# allele frequency is known, N >= 90th percentile / 1.5 when N varies by variant. Z = beta / SE, signed for the A1 allele of the list.
PIN_GENOMICSEM <- "da95d431a4709693d07eae55e172ade55526948b"   # GitHub GenomicSEM/GenomicSEM, version 0.0.5
LDSC_MIN_SNPS <- 200000L   # fewer HapMap3 variants than this means the file is not genome-wide (LDSC needs the whole genome)

ldsc_munge <- function(d, hm3 = file.path(ldsc_ref_dir(), "w_hm3.snplist")) {
  h <- if (is.data.frame(hm3)) hm3 else utils::read.table(hm3, header = TRUE, stringsAsFactors = FALSE)
  led <- list(rows = nrow(d))
  if (!("snp" %in% names(d))) stop("LD score regression needs rsIDs; this dataset identifies variants by position only.")
  if (!("n" %in% names(d)) || all(is.na(d$n))) stop("LD score regression needs the sample size; give it when importing the dataset.")
  i <- match(d$snp, h$SNP); d <- d[!is.na(i), , drop = FALSE]; h <- h[i[!is.na(i)], , drop = FALSE]; led$hapmap3 <- nrow(d)
  same <- d$ea == h$A1 & d$oa == h$A2; swap <- d$ea == h$A2 & d$oa == h$A1
  ok <- same | swap; d <- d[ok, , drop = FALSE]; h <- h[ok, , drop = FALSE]; same <- same[ok]; led$alleles_match <- nrow(d)
  if ("eaf" %in% names(d) && any(is.finite(d$eaf))) { k <- !is.finite(d$eaf) | pmin(d$eaf, 1 - d$eaf) >= 0.01; d <- d[k, , drop = FALSE]; h <- h[k, , drop = FALSE]; same <- same[k] }
  led$maf <- nrow(d)
  if (length(unique(stats::na.omit(d$n))) > 1L) { k <- is.finite(d$n) & d$n >= stats::quantile(d$n, 0.9, na.rm = TRUE) / 1.5; d <- d[k, , drop = FALSE]; h <- h[k, , drop = FALSE]; same <- same[k] }
  z <- d$beta / d$se; k <- is.finite(z) & is.finite(d$n)
  out <- data.frame(SNP = h$SNP, A1 = h$A1, A2 = h$A2, N = d$n, Z = ifelse(same, z, -z), stringsAsFactors = FALSE)[k, , drop = FALSE]
  led$kept <- nrow(out); attr(out, "ledger") <- led; out
}

.ldsc_slug <- function(trait) slugify(trait, 60L)

#' Write the script for one pair: LDSC of the exposure and the outcome (heritability of each, genetic correlation, intercepts).
ldsc_script <- function(folder, files, labels, ld, ld_what, sprev, pprev) {
  q <- function(s) encodeString(s, quote = "\""); v <- function(x) paste0("c(", paste(ifelse(is.na(x), "NA", format(x, digits = 15)), collapse = ", "), ")")
  c("# MR Studio: LD score regression (Bulik-Sullivan et al. 2015, Nat Genet 47:291 and 47:1236) with GenomicSEM::ldsc.",
    sprintf("# Package: GenomicSEM commit %s (GitHub GenomicSEM/GenomicSEM).", PIN_GENOMICSEM),
    "# Run from the study folder. The summary statistics in 02_datasets/ldsc were prepared by MR Studio from the Data library files",
    "# (HapMap3 variants, alleles matched to w_hm3.snplist, Z signed for its A1 allele); each has a record of the variants removed.",
    sprintf("PAIR <- %s", q(folder)), sprintf("TRAITS <- c(%s)", paste(vapply(files, q, ""), collapse = ", ")), sprintf("NAMES <- c(%s)", paste(vapply(labels, q, ""), collapse = ", ")),
    sprintf("LD_SCORES <- %s   # %s", q(ld), ld_what),
    sprintf("SAMPLE_PREV <- %s; POPULATION_PREV <- %s   # case proportion and population prevalence of a binary trait (liability scale), NA otherwise", v(sprev), v(pprev)),
    "if (!requireNamespace(\"GenomicSEM\", quietly = TRUE)) stop(\"Package GenomicSEM is not installed (GitHub GenomicSEM/GenomicSEM).\")",
    "od <- file.path(\"04_across_pairs\", \"ldsc\"); dir.create(od, recursive = TRUE, showWarnings = FALSE)",
    "r <- GenomicSEM::ldsc(traits = TRAITS, sample.prev = SAMPLE_PREV, population.prev = POPULATION_PREV, ld = LD_SCORES, wld = LD_SCORES,",
    "                      trait.names = c(\"X\", \"Y\"), stand = TRUE, ldsc.log = file.path(od, PAIR))",
    "lg <- readLines(file.path(od, paste0(PAIR, \"_ldsc.log\")))   # intercept standard errors are printed in the log only (4 digits)",
    "num <- function(pat) { x <- regmatches(lg, regexpr(pat, lg)); m <- regmatches(x, gregexpr(\"-?[0-9.]+(e-?[0-9]+)?\", x)); t(vapply(m, function(y) as.numeric(utils::tail(y, 2)), numeric(2))) }",
    "ic <- num(\"^Intercept: .*\"); cx <- num(\"^Cross trait Intercept: .*\"); mc <- as.numeric(sub(\".*: \", \"\", grep(\"^Mean Chi\\\\^2\", lg, value = TRUE)))",
    "se <- sqrt(diag(r$V)); ses <- sqrt(diag(r$V_Stand)); p <- function(b, s) 2 * stats::pnorm(-abs(b / s))",
    "out <- data.frame(quantity = c(\"h2\", \"h2\", \"rg\", \"genetic_covariance\", \"intercept\", \"intercept\", \"cross_trait_intercept\"),",
    "  trait = c(NAMES, \"both\", \"both\", NAMES, \"both\"),",
    "  estimate = c(r$S[1, 1], r$S[2, 2], r$S_Stand[2, 1], r$S[2, 1], r$I[1, 1], r$I[2, 2], r$I[2, 1]),",
    "  se = c(se[1], se[3], ses[2], se[2], ic[1, 2], ic[2, 2], cx[1, 2]), stringsAsFactors = FALSE)",
    "out$p <- c(p(out$estimate[1:4], out$se[1:4]), p(out$estimate[5:6] - 1, out$se[5:6]), p(out$estimate[7], out$se[7]))   # intercepts tested against 1 (own) and 0 (cross-trait)",
    "out$ci_lower <- out$estimate - 1.96 * out$se; out$ci_upper <- out$estimate + 1.96 * out$se",
    "out$scale <- c(ifelse(is.na(POPULATION_PREV), \"observed\", \"liability\"), \"\", \"\", \"\", \"\", \"\")",
    "out$mean_chi2 <- c(mc[1], mc[length(mc)], NA, NA, mc[1], mc[length(mc)], NA); out$snps <- r$m",
    "utils::write.csv(out, file.path(od, paste0(PAIR, \"_results.csv\")), row.names = FALSE)",
    "out")
}

#' Prepare both datasets of a pair, write and run its LDSC script. `source` = "official" or a super-population of computed scores.
ldsc_pair_run <- function(h, pair, source = NULL, pprev = c(NA_real_, NA_real_), root = studies_root(), dir = ldsc_ref_dir(), accept = NULL) {
  if (isTRUE(pair$mv) || is.null(pair$folder)) stop("LD score regression is for a pair with one exposure.")
  ids <- full_gwas_ids(c(pair$ex, pair$out), root); if (!all(startsWith(ids, "lib:"))) stop("LD score regression needs the full summary statistics of both traits, imported into the Data library.")
  rows <- vapply(ids, function(i) tryCatch(as.numeric(library_dataset(sub("^lib:", "", i), root)$recipe$rows_kept %||% NA), error = function(e) NA_real_), 0)
  if (exists("mem_check")) { mc <- mem_check(ldsc_memory_gb(rows), "LD score regression"); if (!mc$ok) stop(mc$msg, call. = FALSE) }   # Round 66
  ds <- lapply(ids, function(i) library_dataset(sub("^lib:", "", i), root))
  lr <- ldref_resolve(lapply(ds, `[[`, "recipe"), "ldsc", if (is.null(source) || identical(source, "official")) accept else utils::modifyList(list(ok = accept$ok), list(pop = source)), dir)   # Round 81
  source <- lr$source; ld <- lr$scores; if (!.ldsc_complete(ld)) stop(if (identical(source, "official")) "The European LD scores are not installed yet." else sprintf("LD scores for %s have not been computed yet.", source))
  hm3 <- utils::read.table(file.path(dir, "w_hm3.snplist"), header = TRUE, stringsAsFactors = FALSE)
  rel <- file.path("02_datasets", "ldsc"); dir.create(file.path(h$dir, rel), recursive = TRUE, showWarnings = FALSE); files <- character(2); led <- list()
  for (k in 1:2) { tr <- ds[[k]]$recipe$trait; f <- file.path(rel, paste0(.ldsc_slug(tr), ".sumstats.gz")); files[k] <- f
    if (!prep_current(h$dir, f, ds[[k]]$recipe)) { m <- ldsc_munge(ds[[k]]$data, hm3); led[[tr]] <- attr(m, "ledger")
      if (nrow(m) < LDSC_MIN_SNPS) stop(sprintf("\"%s\" has %s HapMap3 variants after preparation; LD score regression needs genome-wide summary statistics (at least %s).", tr, format(nrow(m), big.mark = ","), format(LDSC_MIN_SNPS, big.mark = ",")))
      con <- gzfile(file.path(h$dir, f), "w"); utils::write.table(m, con, sep = "\t", quote = FALSE, row.names = FALSE); close(con)
      atomic_write_text(file.path(h$dir, sub("\\.sumstats\\.gz$", "_preparation.json", f)), jsonlite::toJSON(c(list(trait = tr, dataset_sha256 = ds[[k]]$recipe$original$sha256, dataset_key = ds_key(ds[[k]]$recipe)), attr(m, "ledger")), auto_unbox = TRUE, pretty = TRUE))
      manifest_register(h$dir, c(f, sub("\\.sumstats\\.gz$", "_preparation.json", f)), role = "ldsc_input") } }
  sp <- vapply(ds, function(x) { f <- x$recipe$facts; if (!identical(f$kind, "binary")) return(NA_real_); a <- suppressWarnings(as.numeric(f$ncase)); b <- suppressWarnings(as.numeric(f$ncontrol)); if (length(a) && length(b) && is.finite(a) && is.finite(b)) a / (a + b) else NA_real_ }, 0)
  pprev <- as.numeric(pprev); pprev[is.na(sp)] <- NA_real_; sp[is.na(pprev)] <- NA_real_   # liability scale only with both proportions
  what <- if (identical(source, "official")) sprintf("LDSC authors' European LD scores (Zenodo %s, MD5 of archive %s)", LDSC_REF$w_ld$doi, LDSC_REF$w_ld$md5) else sprintf("computed by MR Studio from the 1000 Genomes Phase 3 %s panel", source)
  rd <- file.path("04_across_pairs", "ldsc"); dir.create(file.path(h$dir, rd), recursive = TRUE, showWarnings = FALSE); sf <- file.path(h$dir, rd, paste0(pair$folder, ".R"))
  writeLines(ldsc_script(pair$folder, files, c(pair$exName, pair$outName), normalizePath(ld, winslash = "/"), what, sp, pprev), sf)
  old <- setwd(h$dir); res <- tryCatch({ utils::capture.output(sys.source(sf, envir = new.env(parent = globalenv()), keep.source = FALSE))
    utils::read.csv(file.path(rd, paste0(pair$folder, "_results.csv")), stringsAsFactors = FALSE) }, finally = setwd(old))
  manifest_register(h$dir, file.path(rd, paste0(pair$folder, c(".R", "_results.csv", "_ldsc.log"))), role = "ldsc"); ldref_save(h, pair, lr)
  attr(res, "labels") <- c(x = pair$exName, y = pair$outName); attr(res, "source") <- what; res
}

#' Results already written for a pair (NULL when LDSC has not been run).
ldsc_pair_read <- function(h, pair) { f <- file.path(h$dir, "04_across_pairs", "ldsc", paste0(pair$folder, "_results.csv"))
  if (!file.exists(f)) return(NULL); r <- utils::read.csv(f, stringsAsFactors = FALSE); attr(r, "labels") <- c(x = pair$exName, y = pair$outName); r }

LDSC_METHODS_TEXT <- "SNP heritability, genetic correlation and the LD score regression intercepts were estimated by LD score regression [Bulik-Sullivan 2015a, Bulik-Sullivan 2015b] with GenomicSEM [Grotzinger 2019], on HapMap3 variants with alleles matched to the LDSC reference list; the cross-trait intercept reflects sample overlap and shared confounding between the two GWAS."
ldsc_text <- function(res) {
  if (!is.data.frame(res) || !nrow(res)) return(character())
  l <- attr(res, "labels"); g <- function(q, t = NULL) { k <- res$quantity == q; if (!is.null(t)) k <- k & res$trait == t; res[k, ][1, ] }
  f <- function(r, d = 3) sprintf("%s (SE %s)", .fnum(r$estimate, d), .fnum(r$se, d))
  rg <- g("rg"); ci <- g("cross_trait_intercept")
  sprintf("LD score regression (%s variants): SNP heritability %s for %s and %s for %s; genetic correlation %s (95%% CI %s to %s; P %s). Intercepts %s and %s; cross-trait intercept %s%s.",
          format(res$snps[1], big.mark = ","), f(g("h2", l[["x"]])), l[["x"]], f(g("h2", l[["y"]])), l[["y"]], f(rg), .fnum(rg$ci_lower), .fnum(rg$ci_upper), .peq(rg$p),
          f(g("intercept", l[["x"]])), f(g("intercept", l[["y"]])), f(ci), if (ci$p < 0.05) ", which suggests overlapping samples or shared confounding" else "") |>
    paste0(.ldsc_low_intercept(g, l))
}
#' Round 100: an intercept clearly below 1 usually means the GWAS applied genomic control, which deflates its test statistics.
.ldsc_low_intercept <- function(g, l) {
  low <- Filter(function(t) { r <- g("intercept", t); is.finite(r$estimate) && is.finite(r$se) && r$estimate + 1.96 * r$se < 1 }, c(l[["x"]], l[["y"]]))
  if (!length(low)) return("")
  sprintf(" The intercept below 1 for %s usually means that genomic control was applied to %s, which deflates the test statistics; the genetic correlation is little affected, but the SNP heritability is then underestimated.",
          paste(low, collapse = " and "), if (length(low) == 1L) "that GWAS" else "those GWAS")
}

# ---- Background computation (separate R process, progress in a file), so the app stays usable for the 10 to 30 minutes it takes ----
.ldsc_job_file <- function(dir) file.path(dir, "compute_status.json")
ldsc_job_read <- function(dir = ldsc_ref_dir()) { f <- .ldsc_job_file(dir); if (!file.exists(f)) return(NULL); j <- tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
  # Round 119 (I-239): the computation's status said "running" for ever when its R never started, or when the app was closed while it ran;
  # a new computation was then refused ("already being computed") and the screen polled for ever
  if (!is.null(j) && identical(j$state, "running")) { lg <- file.path(dir, "compute.log")
    if (exists("job_never_started", mode = "function") && job_never_started(j$state, j$pid, j$time, lg)) j$msg <- job_never_started_msg("Computing the LD scores", lg)
    else if (!is.null(j$pid) && !.ldsc_alive(j$pid, j$time)) j$msg <- "Computing the LD scores stopped (the app or the computer was closed). Compute them again."
    if (nzchar(j$msg %||% "")) j$state <- "error" }
  j }
ldsc_status <- function(dir = ldsc_ref_dir()) c(ldsc_ref_status(dir), list(job = ldsc_job_read(dir), fetch = if (exists("ldsc_fetch_read")) ldsc_fetch_read(dir), genomicsem = nzchar(system.file(package = "GenomicSEM"))))
#' Map positions (cM) of the official files, used for 1 cM windows when they are installed.
ldsc_official_cm <- function(dir = ldsc_ref_dir()) { d <- ldsc_ld_folder("official", dir); if (!.ldsc_complete(d)) return(NULL)
  unlist(lapply(1:22, function(c) { o <- utils::read.table(gzfile(file.path(d, paste0(c, ".l2.ldscore.gz"))), header = TRUE, stringsAsFactors = FALSE); stats::setNames(o$CM, o$SNP) })) }
ldsc_compute_start <- function(pop = "EUR", dir = ldsc_ref_dir(), engine = getOption("mrgui.engine_dir", "")) {
  j <- ldsc_job_read(dir); if (!is.null(j) && identical(j$state, "running")) stop("LD scores are already being computed.")
  if (exists("mem_check")) { mc <- mem_check(LDSCORE_MEMORY_GB, "Computing LD scores"); if (!mc$ok) stop(mc$msg, call. = FALSE) }   # Round 66
  if (!file.exists(file.path(dir, "w_hm3.snplist"))) { r <- LDSC_REF$hm3; f <- file.path(dir, basename(dirname(r$url)))   # 5 MB; resumable, never hangs (Round 82)
    if (!(file.exists(f) && identical(.ldsc_md5(f), r$md5))) { ldsc_download_resume(r$url, paste0(f, ".part"), tries = 3L, stall = 30); file.rename(paste0(f, ".part"), f) }
    ldsc_ref_fetch("hm3", dir, files = list(hm3 = f)) }
  job <- file.path(dir, "compute_job.R")
  writeLines(c("a <- commandArgs(TRUE); engine <- a[1]; dir <- a[2]; pop <- a[3]",
    "st <- function(state, pct = 0, chr = NA, msg = '') writeLines(jsonlite::toJSON(list(state = state, pop = pop, pct = pct, chr = chr, msg = msg, pid = Sys.getpid(), time = format(Sys.time(), '%Y-%m-%d %H:%M:%S')), auto_unbox = TRUE), file.path(dir, 'compute_status.json'))",
    "st('running')   # Round 119 (I-239): records this process at once, so a computation that never started is told apart",
    "tryCatch({ `%||%` <- function(a, b) if (is.null(a)) b else a; for (f in c('bg_core.R', 'ld_core.R', 'ldsc_core.R')) source(file.path(engine, f)); options(mrgui.engine_dir = engine)",
    "  out <- ldsc_ld_folder(pop, dir); tmp <- paste0(out, '.part'); unlink(tmp, recursive = TRUE)",
    "  ldsc_ldscores_compute(pop, out = tmp, hm3 = file.path(dir, 'w_hm3.snplist'), cm = ldsc_official_cm(dir), progress = function(ch, f) st('running', round(100 * f), ch))",
    "  unlink(out, recursive = TRUE); file.rename(tmp, out); st('done', 100)",
    "}, error = function(e) st('error', msg = conditionMessage(e)))"), job)
  writeLines(jsonlite::toJSON(list(state = "running", pop = pop, pct = 0, chr = NA, msg = "", time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")), auto_unbox = TRUE), .ldsc_job_file(dir))
  rscript_background(c("--vanilla", shQuote(job), shQuote(engine), shQuote(dir), pop), log = file.path(dir, "compute.log"), vars = list(MRGUI_PLINK = plink_bin(), MRGUI_LD_DIR = ld_panel_dir()))
  invisible(ldsc_status(dir))
}


# Round 82: the download of the LDSC authors' files runs in a separate R process, like the computation above. Before, it ran inside
# the app with no time limit: a connection that stalled (seen on 2026-11-21, at 18 of 34 MB for over 35 minutes) froze the app with
# no sign of progress. Now the screen shows the megabytes received; a connection slower than 1 kB/s for 60 s is dropped and tried
# again (5 attempts, each continuing where the last one stopped, with an HTTP Range request); what arrived is kept in a .part file,
# so clicking Download again after an error, or after the app was closed, continues from there. The MD5 is checked before install.
.ldsc_fetch_file <- function(dir) file.path(dir, "fetch_status.json")
.ldsc_fetch_write <- function(dir, ...) { f <- .ldsc_fetch_file(dir); s <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) else list()
  s[names(list(...))] <- list(...); s$time <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  tmp <- paste0(f, ".tmp"); .status_swap(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null", digits = NA), tmp, f); invisible(s) }
.ldsc_alive <- function(pid, since = NULL) if (is.null(pid)) TRUE else if (exists(".fg_alive", mode = "function")) .fg_alive(pid, since) else TRUE
#' State of the reference download: NULL when none was started; state running, done, error or stopped; done_bytes and bytes.
ldsc_fetch_read <- function(dir = ldsc_ref_dir()) {
  f <- .ldsc_fetch_file(dir); if (!file.exists(f)) return(NULL)
  s <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL); if (is.null(s)) return(NULL)
  if (identical(s$state, "running") && !is.null(s$pid) && !.ldsc_alive(s$pid, s$time))
    s <- modifyList(s, list(state = "stopped", msg = "The download stopped when MR Studio or the computer was closed. Click Download to continue where it stopped."))
  if (exists("job_never_started", mode = "function") && job_never_started(s$state, s$pid, s$time, file.path(dir, "fetch.log")))   # Round 119 (I-239)
    s <- modifyList(s, list(state = "stopped", msg = job_never_started_msg("The download", file.path(dir, "fetch.log"))))
  s
}
#' Download `url` into `part`, continuing where an earlier attempt stopped. A connection below 1 kB/s for `stall` seconds is dropped
#' and tried again, up to `tries` attempts. A server that ignores the Range request (status 200) gives the whole file again: the part
#' is then started over. Returns TRUE, or stops with the last error.
ldsc_download_resume <- function(url, part, progress = NULL, tries = 5L, wait = 5, stall = 60) {
  last <- ""
  for (k in seq_len(tries)) {
    have <- if (file.exists(part)) file.size(part) else 0
    h <- curl::new_handle(followlocation = TRUE, connecttimeout = 30, low_speed_limit = 1000, low_speed_time = stall)
    if (have > 0) curl::handle_setheaders(h, Range = sprintf("bytes=%.0f-", have))
    con <- NULL; out <- NULL
    r <- tryCatch({
      con <- curl::curl(url, handle = h); open(con, "rb"); code <- curl::handle_data(h)$status_code
      if (code == 416 && have > 0) TRUE else {                       # nothing left to send: the part is complete
        if (code >= 400) stop("the server answered ", code)
        if (have > 0 && code != 206) have <- 0                       # Range ignored: start over
        out <- file(part, if (have > 0) "ab" else "wb")
        repeat { b <- readBin(con, "raw", 262144L); if (!length(b)) break; writeBin(b, out); have <- have + length(b); if (!is.null(progress)) progress(have) }
        TRUE }
    }, error = function(e) conditionMessage(e), finally = { if (!is.null(out)) try(close(out), silent = TRUE); if (!is.null(con)) try(close(con), silent = TRUE) })
    if (isTRUE(r)) return(invisible(TRUE))
    last <- r; if (k < tries) Sys.sleep(wait * k)
  }
  stop(sprintf("The download stopped after %d attempts (%s). What arrived is kept: click Download again to continue where it stopped.", tries, last), call. = FALSE)
}
#' The job itself (background R process): downloads what is missing (HapMap3 list, European LD scores), checks, installs.
ldsc_fetch_job_run <- function(dir, what = c("hm3", "w_ld"), tries = 5L, wait = 5, stall = 60) {
  .ldsc_fetch_write(dir, pid = Sys.getpid())
  tryCatch({
    st0 <- ldsc_ref_status(dir); need <- what[!c(hm3 = isTRUE(st0$hm3), w_ld = isTRUE(st0$official))[what]]
    total <- sum(vapply(need, function(w) LDSC_REF[[w]]$bytes, 0)); base <- 0; t0 <- 0
    .ldsc_fetch_write(dir, state = "running", step = "downloading", bytes = total, done_bytes = 0, msg = "")
    for (w in need) {
      r <- LDSC_REF[[w]]; f <- file.path(dir, basename(dirname(r$url))); part <- paste0(f, ".part")
      if (!(file.exists(f) && identical(.ldsc_md5(f), r$md5))) {
        ldsc_download_resume(r$url, part, tries = tries, wait = wait, stall = stall, progress = function(n) {
          if (as.numeric(Sys.time()) - t0 >= 1) { t0 <<- as.numeric(Sys.time()); .ldsc_fetch_write(dir, done_bytes = base + n) } })
        if (!identical(.ldsc_md5(part), r$md5)) { unlink(part); stop(sprintf("The downloaded %s is not the pinned file (MD5 differs); it was removed. Click Download to try again.", r$what), call. = FALSE) }
        file.rename(part, f)
      }
      base <- base + r$bytes; .ldsc_fetch_write(dir, step = "installing", done_bytes = base)
      ldsc_ref_fetch(w, dir, files = stats::setNames(list(f), w))
    }
    .ldsc_fetch_write(dir, state = "done", step = "done", done_bytes = total, msg = "")
  }, error = function(e) .ldsc_fetch_write(dir, state = "error", msg = conditionMessage(e)))
  invisible(ldsc_fetch_read(dir))
}
#' Start the download in the background (the app stays usable). Stops when one is already running.
ldsc_fetch_start <- function(dir = ldsc_ref_dir(), engine = getOption("mrgui.engine_dir", "")) {
  if (isTRUE(settings_read()$offline)) stop("Offline mode is on in Settings, so nothing is downloaded. Turn it off to download the reference files.", call. = FALSE)   # Round 138 (A-587)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  j <- ldsc_fetch_read(dir); if (!is.null(j) && identical(j$state, "running")) stop("The LD scores are already being downloaded.", call. = FALSE)
  unlink(.ldsc_fetch_file(dir)); .ldsc_fetch_write(dir, state = "running", step = "starting", bytes = NULL, done_bytes = 0, msg = "")
  code <- sprintf("`%%||%%` <- function(a, b) if (is.null(a)) b else a; for (f in c('bg_core.R', 'ldsc_core.R')) source(file.path(%s, f)); ldsc_fetch_job_run(%s)", deparse(engine), deparse(normalizePath(dir, winslash = "/")))
  rscript_background(c("--vanilla", "-e", shQuote(code)), log = file.path(dir, "fetch.log"))
  invisible(ldsc_status(dir))
}

# Round 81: the LD reference of a pair for the genome-wide methods (LD score regression, MRlap, MR-APSS, CAUSE; LHC-MR is European
# only). Each needs LD from the same population as the GWAS. A GWAS of one ancestry uses the 1000 Genomes panel of that ancestry
# (LD scores computed by MR Studio from it when they are not the official European ones). A GWAS that OpenGWAS labels Mixed, or
# whose ancestry is not reported, has no matching panel: the method runs only when the analyst picks an installed panel (European
# proposed) and accepts the possible bias; that choice is saved with its date beside the result and stated in the Limitations.
LDREF_METHODS <- list(ldsc = list(name = "LD score regression", scores = TRUE, panel = FALSE), mrlap = list(name = "MRlap", scores = TRUE, panel = FALSE),
                      mrapss = list(name = "MR-APSS", scores = TRUE, panel = TRUE), cause = list(name = "CAUSE", scores = FALSE, panel = TRUE),
                      lhcmr = list(name = "LHC-MR", scores = TRUE, panel = FALSE))
LDREF_PEOPLE <- c(EUR = 503, EAS = 504, AFR = 661, AMR = 347, SAS = 489)   # 1000 Genomes Phase 3 super-populations
LDREF_POP_NAMES <- c(EUR = "European", EAS = "East Asian", AFR = "African", AMR = "Admixed American", SAS = "South Asian")
LDREF_BIAS <- c(ldsc = "the heritabilities, the genetic correlation and the intercepts", mrlap = "the corrected effect", mrapss = "the effect and its interval",
                cause = "the effect and the comparison of the causal and sharing models", lhcmr = "the estimates")

#' The ancestry of a dataset for an LD reference: list(trait, code = panel code or NA, label = what the source says).
.ldref_anc <- function(rec) {
  a <- toupper(rec$facts$ancestry %||% ""); code <- if (a %in% names(LDREF_PEOPLE)) a else NA_character_
  pop <- rec$source$population %||% if (nzchar(a)) rec$facts$ancestry else NULL
  lab <- if (!is.na(code)) code else if (length(pop) && !is.na(pop[1]) && !(tolower(trimws(pop[1])) %in% c("", "na", "n/a", "nan", "null", "none", "not stated", "not reported", "unknown", "-", "?"))) as.character(pop[1]) else "not reported"   # Round 119 (I-238): "NA" text too
  list(trait = rec$trait, code = code, label = lab, unknown = is.na(code) && (grepl("^mix", lab, ignore.case = TRUE) || identical(lab, "not reported") || identical(toupper(lab), "NR")))
}
#' Which LD references are on this computer: per ancestry, the panel and the LD scores (official European ones or computed).
ldref_avail <- function(dir = ldsc_ref_dir(), panel = ld_panel_dir()) {
  st <- ldsc_ref_status(dir)
  lapply(stats::setNames(names(LDREF_PEOPLE), names(LDREF_PEOPLE)), function(p) list(panel = file.exists(file.path(panel, paste0(p, ".bed"))),
    scores = (identical(p, "EUR") && isTRUE(st$official)) || p %in% unlist(st$computed), official = identical(p, "EUR") && isTRUE(st$official)))
}
#' What a method needs for a pair, before it runs. `recs` = the two recipes (exposure, outcome). Never stops.
ldref_info <- function(recs, method, dir = ldsc_ref_dir(), panel = ld_panel_dir()) {
  m <- LDREF_METHODS[[method]]; an <- lapply(recs, .ldref_anc); codes <- unique(stats::na.omit(vapply(an, `[[`, "", "code")))
  unk <- Filter(function(x) isTRUE(x$unknown), an); other <- Filter(function(x) is.na(x$code) && !isTRUE(x$unknown), an)
  refused <- ""
  if (length(other)) refused <- sprintf("\"%s\" is of %s ancestry, which has no 1000 Genomes panel, so %s cannot use a matching LD reference.", other[[1]]$trait, other[[1]]$label, m$name)
  else if (length(codes) > 1) refused <- sprintf("The two GWAS are of different ancestries (%s and %s); %s needs one LD reference for both.", codes[1], codes[2], m$name)
  else if (identical(method, "lhcmr") && (length(unk) || !identical(codes, "EUR")))
    refused <- "LHC-MR uses its authors' LD files, computed from Europeans (UK10K), which cannot be replaced by another panel; it needs two GWAS of European ancestry."
  list(method = method, name = m$name, pop = if (length(codes)) codes[1] else "EUR", fixed = length(codes) == 1L,
       unknown = lapply(unk, function(x) list(trait = x$trait, label = x$label)), needs_accept = length(unk) > 0L && !nzchar(refused),
       refused = refused, needs = list(scores = m$scores, panel = m$panel), avail = ldref_avail(dir, panel), bias = LDREF_BIAS[[method]])
}
#' The LD reference a method uses (stops with the reason when it cannot run). `accept` = list(pop, ok) from the screen.
ldref_resolve <- function(recs, method, accept = NULL, dir = ldsc_ref_dir(), panel = ld_panel_dir()) {
  i <- ldref_info(recs, method, dir, panel); if (nzchar(i$refused)) stop(i$refused, call. = FALSE)
  pop <- if (i$fixed || is.null(accept$pop)) i$pop else toupper(as.character(accept$pop))
  if (!pop %in% names(LDREF_PEOPLE)) stop("Choose one of the 1000 Genomes panels (EUR, EAS, AFR, AMR, SAS).", call. = FALSE)
  if (i$needs_accept && !isTRUE(as.logical(accept$ok %||% FALSE)))
    stop(sprintf("%s: there is no LD reference for %s. %s \"I accept this and take responsibility for it\" to run %s.",   # Round 116 (I-41): "these ancestries"
                 paste(vapply(i$unknown, function(x) sprintf("\"%s\" is labelled %s", x$trait, x$label), ""), collapse = "; "), if (length(i$unknown) == 1) paste(i$unknown[[1]]$label, "ancestry") else "these ancestries",
                 if (i$fixed) sprintf("MR Studio uses the %s panel, the ancestry of the other GWAS; tick", pop) else "Choose a panel and tick", i$name), call. = FALSE)
  av <- i$avail[[pop]]
  if (i$needs$scores && !av$scores) stop(sprintf("LD scores for %s have not been computed yet. Compute them in the LD score regression section (about 30 minutes, once for this computer).", pop), call. = FALSE)
  if (i$needs$panel && !av$panel) stop(sprintf("%s clumps with PLINK and the 1000 Genomes %s panel; install that panel first (Settings, LD reference panel).", i$name, pop), call. = FALSE)
  src <- if (av$official) "official" else pop
  what <- if (!i$needs$scores) sprintf("the 1000 Genomes Phase 3 %s panel (%d people)", pop, LDREF_PEOPLE[[pop]]) else if (identical(src, "official")) "the LDSC authors' European LD scores" else
    sprintf("LD scores computed by MR Studio from the 1000 Genomes Phase 3 %s panel (%d people)", pop, LDREF_PEOPLE[[pop]])
  list(method = method, pop = pop, source = src, scores = if (i$needs$scores) ldsc_ld_folder(src, dir) else NULL, bfile = file.path(panel, pop), what = what,
       unknown = i$unknown, accepted = if (i$needs_accept) list(ok = TRUE, pop = pop, at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
         statement = "I accept this and take responsibility for it") else NULL)
}
.ldref_file <- function(h, pair, method) file.path(h$dir, "04_across_pairs", method, paste0(pair$folder, "_ld_reference.json"))
#' Save the LD reference of a run (and the analyst's acceptance, when one was needed) next to its results.
ldref_save <- function(h, pair, r) {
  f <- .ldref_file(h, pair, r$method); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  atomic_write_text(f, jsonlite::toJSON(list(method = r$method, pair = pair$folder, pop = r$pop, reference = r$what, unknown_ancestry = r$unknown, accepted = r$accepted),
                                        auto_unbox = TRUE, pretty = TRUE, null = "null"))
  if (exists("manifest_register")) manifest_register(h$dir, file.path("04_across_pairs", r$method, basename(f)), role = "ld_reference")
  invisible(f)
}
ldref_read <- function(h, pair, method) { f <- .ldref_file(h, pair, method); if (!file.exists(f)) NULL else jsonlite::fromJSON(f, simplifyVector = FALSE) }
# Round 101: accepted LD panels of the same pair, ancestry and day make one sentence instead of one near-identical sentence per method
ldref_limitations <- function(recs) {
  if (!length(recs)) return(character())
  acc <- vapply(recs, function(r) length(r$accepted) > 0, TRUE)
  key <- vapply(recs, function(r) if (length(r$accepted)) paste(paste(unlist(r$labels), collapse = "|"), paste(vapply(r$unknown_ancestry, function(x) paste(x$trait, x$label), ""), collapse = "|"), substr(r$accepted$at, 1, 10), sep = "#") else "", "")
  out <- character(); seen <- character()
  for (i in seq_along(recs)) {
    if (!acc[i] || sum(key == key[i]) < 2L) { out <- c(out, ldref_limitation(recs[[i]], recs[[i]]$labels)); next }
    if (key[i] %in% seen) next; seen <- c(seen, key[i]); g <- recs[key == key[i]]; r <- g[[1]]
    refs <- unique(vapply(g, `[[`, "", "reference")); nm <- function(x) LDREF_METHODS[[x$method]]$name
    used <- vapply(refs, function(ref) { ms <- vapply(Filter(function(x) identical(x$reference, ref), g), nm, ""); sprintf("%s used %s", .ldref_and(ms), ref) }, "")
    un <- vapply(r$unknown_ancestry, function(x) sprintf("%s (%s)", x$trait, x$label), "")
    bias <- vapply(g, function(x) sprintf("%s (%s)", LDREF_BIAS[[x$method]], nm(x)), "")
    out <- c(out, sprintf("For %s and %s, %s, although the ancestry of %s has no matching LD reference; the analyst chose %s and accepted on %s that LD in these samples may differ from %s, which can bias %s.",
                          r$labels[[1]], r$labels[[2]], .ldref_and(used), paste(un, collapse = " and "), if (length(refs) > 1) "these panels" else "this panel",
                          substr(r$accepted$at, 1, 10), if (length(refs) > 1) "them" else "it", .ldref_and(bias)))
  }
  out
}
.ldref_and <- function(x) if (length(x) < 3L) paste(x, collapse = " and ") else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
#' The Limitations sentence for one method and pair (empty for the official European scores or a panel of the GWAS's own ancestry).
ldref_limitation <- function(rec, labels) {
  if (is.null(rec)) return(character())
  nm <- LDREF_METHODS[[rec$method]]$name; pr <- sprintf("%s for %s and %s", nm, labels[[1]], labels[[2]])   # Round 100: plain words, as in the Results
  if (length(rec$accepted)) {
    un <- vapply(rec$unknown_ancestry, function(x) sprintf("%s (%s)", x$trait, x$label), "")
    return(sprintf("%s used %s, although the ancestry of %s has no matching LD reference; the analyst chose this panel and accepted on %s that LD in these samples may differ from it, which can bias %s.",
                   pr, rec$reference, paste(un, collapse = " and "), substr(rec$accepted$at, 1, 10), LDREF_BIAS[[rec$method]]))
  }
  if (grepl("computed by MR Studio", rec$reference))
    return(sprintf("%s used %s; only the European scores computed this way were compared with the official LDSC scores, and scores from a panel of a few hundred people are less precise.", pr, rec$reference))
  character()
}
