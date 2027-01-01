# UNTESTED draft, never run. Tests I9 to I12: the 13 files of make_bad_imports.py through the import functions of the app.
#   Rscript --vanilla run_bad_imports.R ENGINE_DIR OUT WORK        (OUT = folder of make_bad_imports.py, WORK = a new folder)
# Expected number of comparisons: 26, two for each file: (1) it is imported or refused as planned, with the planned text; (2) no wrong number:
# nothing was saved, or every saved effect, standard error and frequency is that of good.csv (tolerance 1e-12).
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(3L, "run_bad_imports.R ENGINE_DIR OUT WORK"); src <- file.path(a[2], "bad_imports"); E <- p8_engine(a[1], a[3])
ref <- utils::read.csv(file.path(src, "good.csv"), stringsAsFactors = FALSE); gz <- "compressed file is (damaged|incomplete)"; xl <- "workbook cannot be opened"
# file, rows that must be kept (NA = must be refused), text that must be in the message or in the warnings ("" = none asked)
plan <- list(list("good.csv", 60, ""), list("gz_damaged.csv.gz", NA, gz), list("gz_cut.csv.gz", NA, gz), list("xlsx_good.xlsx", 60, ""), list("xlsx_cut.xlsx", NA, xl), list("xlsx_is_html.xlsx", NA, xl),
  list("xlsx_password.xlsx", NA, xl), list("binary.csv", NA, ""), list("eaf_one_bad.csv", NA, "1 allele frequency is outside 0 to 1"), list("eaf_three_bad.csv", NA, "3 allele frequencies are outside 0 to 1"),
  list("short_rows.csv", 55, "5 variants have a missing or non-positive standard error and will be dropped"), list("duplicate_ids.csv", 60, "2 rows repeat a variant"), list("comma_decimal.csv", 60, ""))
for (q in plan) { nm <- gsub("[^A-Za-z0-9]+", " ", q[[1]]); rec <- NULL
  msg <- err_of(rec <- p8_import(file.path(src, q[[1]]), p8_facts(nm, "exposure", "yes"), E$root)); txt <- paste(c(msg, unlist(rec$warnings), unlist(rec$changes)), collapse = " | "); kept <- if (is.null(rec)) NA else rec$rows_kept
  right <- if (is.na(q[[2]])) is.na(kept) && nzchar(msg) else isTRUE(kept == q[[2]])
  ok(paste(q[[1]], "is", if (is.na(q[[2]])) "refused" else "imported", "as planned"), right && (!nzchar(q[[3]]) || grepl(q[[3]], txt)), paste0(kept, " rows; ", txt))
  there <- dir.exists(file.path(library_dir(E$root), nm)); d <- if (there) library_dataset(nm, E$root)$data else NULL; i <- match(d$snp, ref$SNP)
  ok(paste(q[[1]], "gives no wrong number"), if (is.null(rec)) !there else nrow(d) > 0 && !anyNA(i) && max(abs(d$beta - ref$beta[i]), abs(d$se - ref$se[i]), abs(d$eaf - ref$eaf[i])) < 1e-12) }
p8_end(26L)
