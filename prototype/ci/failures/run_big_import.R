# UNTESTED draft, never run. Tests K1 and K2: import of a big file by the engine, against the file itself.
#   Rscript --vanilla run_big_import.R ENGINE_DIR OUT WORK FILE
#     OUT = folder of make_big_gwas.py; FILE = for example BIG_Y_1000000.tsv, .tsv.gz or .vcf.gz; WORK = a new folder
# Expected number of comparisons: 304 (100 known variants x beta, se, alleles; rows kept; rows in the file; no variant with a missing effect;
# the saved table read back). beta and se must be equal to the text of the file (tolerance 1e-12: only the reading of decimals).
# Prints the time and the largest memory of R. The estimate of the code is 0.8 + 0.6 GB per million variants for a VCF (fullgwas_core.R 17 to 20). It is
# only used for a note before a download: no build refuses an import for lack of memory. When the system ends this script (no last line, often exit
# code 137), the test has FAILED and the size is written down as a limit of the app; it is never counted as a refusal. The same for both builds.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(4L, "run_big_import.R ENGINE_DIR OUT WORK FILE"); f <- normalizePath(file.path(a[2], a[4]), winslash = "/", mustWork = TRUE)
m <- regmatches(a[4], regexec("^BIG_([XY])_([0-9]+)[.](tsv|tsv[.]gz|vcf[.]gz)$", a[4]))[[1]]; if (length(m) != 4L) p8_stop("FILE must be a file of make_big_gwas.py")
n <- as.numeric(m[3]); k <- utils::read.csv(file.path(a[2], sprintf("BIG_%s_%s_%s.csv", m[2], m[3], if (m[2] == "X") "instruments" else "known")), stringsAsFactors = FALSE, colClasses = c(effect_allele = "character", other_allele = "character"))
E <- p8_engine(a[1], a[3]); invisible(gc(reset = TRUE)); t0 <- Sys.time()
if (endsWith(a[4], ".vcf.gz")) { r <- vcf_read_gwas(f); rows <- r$stats$rows_read; kept <- r$stats$rows_kept; lib_table_write(r$data, E$root, "standardised"); rm(r); d <- lib_table_read(E$root, "standardised")
} else { rec <- p8_import(f, p8_facts("Big", "outcome", "no", scope = "genomewide", build = "37"), E$root); rows <- rec$rows_in_file; kept <- rec$rows_kept; d <- library_dataset("Big", E$root)$data }
cat(sprintf("%.0f s, largest memory of R %.2f GB\n", as.numeric(difftime(Sys.time(), t0, units = "secs")), sum(gc()[, 6]) / 1024))
near("rows in the file", rows, n, 0); near("rows kept", kept, n, 0); near("rows of the saved table", nrow(d), n, 0); ok("every saved effect and standard error is a number", all(is.finite(d$beta)) && all(is.finite(d$se)))
i <- match(k$SNP, d$snp); for (j in seq_len(nrow(k))) { near(paste(k$SNP[j], "beta"), d$beta[i[j]], k$beta[j], 1e-12); near(paste(k$SNP[j], "se"), d$se[i[j]], k$se[j], 1e-12)
  ok(paste(k$SNP[j], "alleles"), identical(c(d$ea[i[j]], d$oa[i[j]]), c(k$effect_allele[j], k$other_allele[j]))) }
p8_end(304L)
