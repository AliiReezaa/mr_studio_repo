# MR GUI contracts v1.1 (DRAFT) - script emission, execution and replay check (C6.2, C6.5)
#
# Engine-side code. The delivered scripts never source this file: they call public
# package functions directly and read/write only files inside the pair folder.

# ---- number and string formatting for generated code --------------------------
.q <- function(x) encodeString(as.character(x), quote = "\"")      # R string literal
.num <- function(x, read = as.numeric) {                           # R number literal, must round-trip
  s <- as.character(x)                                             # up to 15 digits, else 17
  if (!identical(read(s), as.numeric(x))) s <- sprintf("%.17g", as.numeric(x))
  # Round 134 (A-125): without long doubles (Apple silicon) R does not always read 17 digits back to the same number; the hexadecimal form is exact everywhere
  if (!identical(read(s), as.numeric(x))) s <- sprintf("%a", as.numeric(x))
  if (!identical(read(s), as.numeric(x))) stop("A setting could not be written into the script exactly: ", x)
  s
}

# ---- analysis-data CSV: doubles written with 17 significant digits ------------
ANALYSIS_QUOTED_COLS <- c("variant_id", "ea", "oa", "harmonise_action")
write_analysis_csv <- function(data, path) {
  d <- data
  for (nm in names(d)) if (is.double(d[[nm]]))
    d[[nm]] <- ifelse(is.na(d[[nm]]), NA_character_, sprintf("%.17g", d[[nm]]))
  q <- which(names(d) %in% ANALYSIS_QUOTED_COLS)
  utils::write.table(d, path, sep = ",", row.names = FALSE, quote = q, na = "NA", qmethod = "double")
  invisible(path)
}

# ---- Round 119 (I-397): one analysis-data workbook per pair, one sheet per method ------------------------------
# The scripts read their own sheet with readxl. Numbers are stored with 17 significant digits and read back exactly;
# read_analysis_sheet() then gives the same table utils::read.csv gave from the former CSV copy (same values and types),
# so the results do not change. The zip entries carry a fixed date, so the same data always gives the same bytes.
ANALYSIS_WORKBOOK <- "analysis_data.xlsx"
ANALYSIS_READER_LINES <- c(
  "# Reads this method's sheet exactly as utils::read.csv read the former CSV copy (numbers are stored with 17 significant digits)",
  "read_analysis_sheet <- function(file, sheet) {",
  "  d <- as.data.frame(readxl::read_excel(file, sheet = sheet, guess_max = 1048576, na = character(), trim_ws = FALSE))",
  "  for (j in seq_along(d)) {",
  "    v <- d[[j]]",
  "    v <- if (is.double(v)) ifelse(is.na(v), NA_character_, sprintf(\"%.17g\", v)) else as.character(v)",
  "    d[[j]] <- utils::type.convert(v, as.is = TRUE, na.strings = \"NA\")",
  "  }",
  "  names(d) <- make.names(names(d), unique = TRUE)",
  "  d",
  "}")
eval(parse(text = ANALYSIS_READER_LINES))
.wb_xe <- function(s) { s <- gsub("&", "&amp;", s, fixed = TRUE); s <- gsub("<", "&lt;", s, fixed = TRUE); gsub(">", "&gt;", s, fixed = TRUE) }
.wb_col <- function(i) { s <- ""; while (i > 0) { r <- (i - 1L) %% 26L; s <- paste0(intToUtf8(65L + r), s); i <- (i - 1L) %/% 26L }; s }
.wb_raw <- function(x) charToRaw(enc2utf8(paste(x, collapse = "")))
.wb_u16 <- function(x) writeBin(as.integer(x), raw(), size = 2L, endian = "little")
.wb_u32 <- function(x) writeBin(as.integer(x), raw(), size = 4L, endian = "little")
.wb_crc <- function(x) { v <- as.numeric(paste0("0x", digest::digest(x, algo = "crc32", serialize = FALSE))); as.integer(if (v >= 2^31) v - 2^32 else v) }
.wb_zip <- function(path, entries) {
  con <- file(path, "wb"); on.exit(close(con)); off <- 0L; cen <- list(); tm <- 0L; dt <- 33L   # 1 January 1980, 00:00
  for (nm in names(entries)) {
    data <- entries[[nm]]; nmr <- charToRaw(enc2utf8(nm)); crc <- .wb_crc(data); n <- length(data)
    hdr <- c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), .wb_u16(20L), .wb_u16(2048L), .wb_u16(0L), .wb_u16(tm), .wb_u16(dt), .wb_u32(crc), .wb_u32(n), .wb_u32(n), .wb_u16(length(nmr)), .wb_u16(0L), nmr)
    writeBin(hdr, con); writeBin(data, con)
    cen[[length(cen) + 1L]] <- c(as.raw(c(0x50, 0x4b, 0x01, 0x02)), .wb_u16(20L), .wb_u16(20L), .wb_u16(2048L), .wb_u16(0L), .wb_u16(tm), .wb_u16(dt), .wb_u32(crc), .wb_u32(n), .wb_u32(n),
                                 .wb_u16(length(nmr)), .wb_u16(0L), .wb_u16(0L), .wb_u16(0L), .wb_u16(0L), .wb_u32(0L), .wb_u32(off), nmr)
    off <- off + length(hdr) + n
  }
  cd <- do.call(c, cen); writeBin(cd, con)
  writeBin(c(as.raw(c(0x50, 0x4b, 0x05, 0x06)), .wb_u16(0L), .wb_u16(0L), .wb_u16(length(cen)), .wb_u16(length(cen)), .wb_u32(length(cd)), .wb_u32(off), .wb_u16(0L)), con)
  invisible(path)
}
#' One column as worksheet cells: finite doubles with 17 significant digits, integers, TRUE/FALSE, text; NA is an empty cell.
#' NaN is NA, as in the CSV copy. A double column holding Inf is stored as text ("Inf", the text the CSV copy held), so readxl
#' keeps the column whole. readxl reads an empty text value as NA (these tables have none: variant, alleles and action are set or NA).
.wb_cells <- function(v, j) {
  col <- .wb_col(j); r <- seq_along(v) + 1L; ref <- paste0(col, r); out <- sprintf("<c r=\"%s\"/>", ref)
  if (is.factor(v)) v <- as.character(v)
  if (is.double(v) && any(is.infinite(v))) v <- ifelse(is.na(v), NA_character_, sprintf("%.17g", v))
  ok <- !is.na(v)
  if (is.double(v)) out[ok] <- sprintf("<c r=\"%s\"><v>%s</v></c>", ref[ok], sprintf("%.17g", v[ok]))
  else if (is.integer(v)) out[ok] <- sprintf("<c r=\"%s\"><v>%d</v></c>", ref[ok], v[ok])
  else if (is.logical(v)) out[ok] <- sprintf("<c r=\"%s\" t=\"b\"><v>%d</v></c>", ref[ok], as.integer(v[ok]))
  else out[ok] <- sprintf("<c r=\"%s\" t=\"inlineStr\"><is><t xml:space=\"preserve\">%s</t></is></c>", ref[ok], .wb_xe(as.character(v[ok])))
  out
}
#' sheets: named list of data frames (the name is the sheet name, at most 31 characters).
write_analysis_workbook <- function(sheets, path) {
  nm <- names(sheets); if (any(nchar(nm) > 31L) || anyDuplicated(nm)) stop("Sheet names must be unique and at most 31 characters.")
  sheet_xml <- function(d) {
    if (nrow(d) > 1048575L) stop("The analysis data has more rows than an Excel sheet holds.")
    head <- paste0("<row r=\"1\">", paste(sprintf("<c r=\"%s1\" t=\"inlineStr\"><is><t xml:space=\"preserve\">%s</t></is></c>", vapply(seq_along(d), .wb_col, ""), .wb_xe(names(d))), collapse = ""), "</row>")
    body <- if (nrow(d) && ncol(d)) { cl <- lapply(seq_along(d), function(j) .wb_cells(d[[j]], j)); paste0("<row r=\"", seq_len(nrow(d)) + 1L, "\">", do.call(paste0, cl), "</row>") } else character()
    c("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetViews><sheetView workbookViewId=\"0\"><pane ySplit=\"1\" topLeftCell=\"A2\" activePane=\"bottomLeft\" state=\"frozen\"/></sheetView></sheetViews><sheetData>",
      head, body, "</sheetData></worksheet>")
  }
  n <- length(sheets); i <- seq_len(n)
  ct <- c("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Override PartName=\"/xl/workbook.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml\"/>",
          sprintf("<Override PartName=\"/xl/worksheets/sheet%d.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml\"/>", i), "</Types>")
  rr <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"xl/workbook.xml\"/></Relationships>"
  wb <- c("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\"><sheets>",
          sprintf("<sheet name=\"%s\" sheetId=\"%d\" r:id=\"rId%d\"/>", .wb_xe(nm), i, i), "</sheets></workbook>")
  wr <- c("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
          sprintf("<Relationship Id=\"rId%d\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet\" Target=\"worksheets/sheet%d.xml\"/>", i, i), "</Relationships>")
  ent <- c(list(`[Content_Types].xml` = .wb_raw(ct), `_rels/.rels` = .wb_raw(rr), `xl/workbook.xml` = .wb_raw(wb), `xl/_rels/workbook.xml.rels` = .wb_raw(wr)),
           stats::setNames(lapply(sheets, function(d) .wb_raw(sheet_xml(d))), sprintf("xl/worksheets/sheet%d.xml", i)))
  .wb_zip(path, ent)
}
#' The analysis data of a pair folder: the method's sheet of the workbook (the first sheet when method is NULL); for a pair
#' saved before Round 119, its analysis_data_<method>.csv (the first such file when method is NULL). NULL when there is none.
read_analysis_data <- function(pair_dir, method = NULL) {
  wb <- file.path(pair_dir, "01_data", ANALYSIS_WORKBOOK)
  if (file.exists(wb)) { sh <- readxl::excel_sheets(wb); s <- if (is.null(method)) sh[1] else if (method %in% sh) method else NA_character_
    return(if (is.na(s)) NULL else read_analysis_sheet(wb, s)) }
  f <- if (is.null(method)) Sys.glob(file.path(pair_dir, "01_data", "analysis_data_*.csv"))[1] else file.path(pair_dir, "01_data", paste0("analysis_data_", method, ".csv"))
  if (is.na(f) || !file.exists(f)) NULL else utils::read.csv(f, stringsAsFactors = FALSE)
}

# ---- pieces shared by every generated method script ----------------------------
.script_lines_head <- function(adapter, spec) c(
  "# ==============================================================================",
  "# MR Studio generated script (contracts v1.1)",
  sprintf("# Method   : %s  [%s %s]", adapter$label, adapter$id, adapter$adapter_version),
  sprintf("# Package  : %s", paste(sprintf("TwoSampleMR commit %s", adapter$packages$TwoSampleMR), collapse = "; ")),
  sprintf("# Exposure : %s", spec$exposure_id),
  sprintf("# Outcome  : %s   (effects on the %s scale)", spec$outcome_id, spec$outcome_scale),
  if (length(spec$instruments_note)) sprintf("# Instruments: %s", spec$instruments_note),
  "# Run from the pair folder (the folder that contains 01_data). In RStudio, open the .Rproj file.",
  "# Every argument below is written out, including defaults, so results do not depend on package defaults.",
  "# ==============================================================================",
  "")

.script_lines_guard <- function(spec) c(
  "# ---- 1. Working directory check ----------------------------------------------",
  .script_lines_datafile(spec),
  "if (!requireNamespace(\"TwoSampleMR\", quietly = TRUE))",
  "  stop(\"Package TwoSampleMR is not installed. See README_RERUN.md (section R packages).\")",
  ANALYSIS_READER_LINES,
  "")
# Round 119 (I-397): the data file is the pair's workbook and the method's sheet; readxl reads it
.script_lines_datafile <- function(spec) c(
  sprintf("DATA_FILE <- file.path(\"01_data\", %s)", .q(spec$data_file)),
  sprintf("DATA_SHEET <- %s   # this method's sheet of the workbook", .q(spec$data_sheet)),
  "if (!file.exists(DATA_FILE))",
  "  stop(\"Wrong working directory. Set it to the pair folder (the folder that contains 01_data). In RStudio, open the .Rproj file.\")",
  "if (!requireNamespace(\"readxl\", quietly = TRUE))",
  "  stop(\"Package readxl is not installed. See README_RERUN.md (section R packages).\")")

.script_lines_repro <- function(seed) c(
  "# ---- 3. Reproducibility ------------------------------------------------------",
  "RNGkind(\"Mersenne-Twister\", \"Inversion\", \"Rejection\")",
  sprintf("set.seed(%d)", as.integer(seed)),
  "")

.script_lines_data <- c(
  "# ---- 4. Data (the exact table the calculation uses) ----------------------------",
  "dat <- read_analysis_sheet(DATA_FILE, DATA_SHEET)",
  "use <- dat$mr_keep & is.finite(dat$beta_x) & is.finite(dat$beta_y) &",
  "       is.finite(dat$se_x) & is.finite(dat$se_y) & dat$se_y > 0",
  "dat <- dat[use, , drop = FALSE]   # variants kept after harmonisation",
  "")

.script_lines_write <- function(spec) c(
  "# ---- 6. Write results (read back by MR Studio; also your final result tables) --",
  "fmt <- function(x) if (is.double(x)) ifelse(is.na(x), NA_character_, sprintf(\"%.17g\", x)) else x",
  "dir.create(\"04_tables\", showWarnings = FALSE)",
  sprintf("utils::write.csv(as.data.frame(lapply(estimates, fmt)), file.path(\"04_tables\", %s), row.names = FALSE, na = \"NA\")", .q(spec$estimates_file)),
  sprintf("utils::write.csv(as.data.frame(lapply(diagnostics, fmt)), file.path(\"04_tables\", %s), row.names = FALSE, na = \"NA\")", .q(spec$diagnostics_file)),
  "print(estimates)",
  "print(diagnostics)",
  "",
  "# ---- 7. Session information --------------------------------------------------",
  "print(sessionInfo())",
  "")

.param_comment_lines <- function(adapter, params) {
  unlist(lapply(names(adapter$params), function(p) {
    sp <- adapter$params[[p]]; v <- params[[p]]
    c(sprintf("# %s: %s", if (!is.null(sp$label)) sp$label else p, if (!is.null(sp$hint)) sp$hint else ""),
      if (identical(sp$type, "enum")) sprintf("#   choices: %s", paste(sp$values, collapse = ", ")),
      sprintf("%s <- %s", p, if (is.character(v)) encodeString(v, quote = "\"") else .num(v)))
  }))
}

#' Bundle returned by emit_script (C6.2).
script_bundle <- function(method_script, packages, outputs, seed, data_file) {
  list(method_script = method_script, packages = packages, outputs = outputs, seed = seed, data_file = data_file)
}

#' Master script that runs every method script in order (00_run_all.R).
#' Each method runs on its own (contracts v1.1, Round 70c): an error in one script is reported and recorded in
#' 03_console/failed_scripts.txt, the other scripts still run, and the script ends with an error naming the failed ones.
emit_master_script <- function(method_files) {
  paste0(paste(c(
    "# MR Studio: run all methods for this pair, in order. Run from the pair folder.",
    "# Each method runs on its own: if one stops with an error, the error is shown and the others still run.",
    "if (!dir.exists(\"01_data\") || !dir.exists(\"02_scripts\"))",
    "  stop(\"Wrong working directory. To check these results in R, open VERIFY_IN_R.R in the pair folder and click Source.\")",
    "dir.create(\"03_console\", showWarnings = FALSE); unlink(file.path(\"03_console\", c(\"failed_scripts.txt\", \"failed_messages.txt\")))",
    unlist(lapply(method_files, function(f) { q <- encodeString(f, quote = "\""); c(
      sprintf("cat(\"\\n=== %s ===\\n\")", f),
      sprintf("tryCatch(source(file.path(\"02_scripts\", %s), echo = FALSE, print.eval = FALSE),", q),
      sprintf("  error = function(e) { message(\"FAILED %s: \", conditionMessage(e)); cat(%s, \"\\n\", sep = \"\", file = file.path(\"03_console\", \"failed_scripts.txt\"), append = TRUE); cat(%s, \"\\t\", gsub(\"[\\r\\n\\t]+\", \" \", conditionMessage(e)), \"\\n\", sep = \"\", file = file.path(\"03_console\", \"failed_messages.txt\"), append = TRUE) })", f, q, q)) })),
    "if (file.exists(file.path(\"03_console\", \"failed_scripts.txt\")))",
    "  stop(\"These method scripts stopped with an error (the others finished): \", paste(readLines(file.path(\"03_console\", \"failed_scripts.txt\")), collapse = \", \"), call. = FALSE)",
    ""), collapse = "\n"))
}


# ---- files that let a user check the results in their own R (VERIFY_IN_R.R, .Rproj, README) -----
# The text is the same for every pair: the script finds its own folder and reads the packages from the method scripts.
VERIFY_SCRIPT_TEXT <- r"---(# ==============================================================================
# MR Studio: check these results in your own copy of R
#
# HOW TO USE
#   1. Open this file in RStudio.
#   2. Click the "Source" button at the top right of this editor. Nothing else is needed.
#
# WHAT IT DOES
#   - Copies the data and the scripts of this pair into a NEW folder: 09_verification/run_<date and time>
#   - Runs the scripts there, in a fresh R process.
#   - Compares every number with the results MR Studio saved in 04_tables.
#   Your original results are never changed or overwritten.
# ==============================================================================

local({
  lines <- character()
  say <- function(...) { x <- paste0(..., collapse = "\n"); lines <<- c(lines, x); cat(x, "\n", sep = "") }

  # ---- 1. Find the pair folder (the folder that holds this file) -----------------
  find_here <- function() {
    for (i in seq_len(sys.nframe())) {                       # sourced (the Source button in RStudio)
      of <- sys.frame(i)$ofile
      if (is.character(of) && length(of) == 1L) return(dirname(normalizePath(of, mustWork = FALSE)))
    }
    a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
    f <- gsub("~+~", " ", f, fixed = TRUE)                  # Rscript writes spaces in the path as ~+~
    if (length(f)) return(dirname(normalizePath(f[1], mustWork = FALSE)))
    if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {   # lines run one by one
      p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
      if (nzchar(p)) return(dirname(normalizePath(p, mustWork = FALSE)))
    }
    getwd()
  }
  here <- find_here()
  if (!dir.exists(file.path(here, "01_data")) || !dir.exists(file.path(here, "02_scripts")))
    stop("Cannot find the pair folder. Open VERIFY_IN_R.R from inside the pair folder and click Source.", call. = FALSE)
  here <- normalizePath(here, winslash = "/")

  # ---- 2. Check the R packages the scripts need ----------------------------------
  scripts <- sort(list.files(file.path(here, "02_scripts"), pattern = "^[0-9]+_.*\\.R$"))
  scripts <- scripts[!grepl("^00_", scripts)]
  if (!length(scripts)) stop("There are no method scripts in 02_scripts.", call. = FALSE)
  pins <- list(); cran <- list()   # cran: packages pinned by a CRAN version instead of a GitHub commit (Round 37)
  for (s in scripts) {
    h <- grep("^# Package  :", readLines(file.path(here, "02_scripts", s), n = 12, warn = FALSE), value = TRUE)
    if (length(h)) for (part in trimws(strsplit(sub("^# Package  :\\s*", "", h[1]), ";")[[1]])) {
      m <- regmatches(part, regexec("^(\\S+) (commit|version) (\\S+)$", part))[[1]]
      if (length(m) == 4) { pins[[m[2]]] <- m[4]; if (m[3] == "version") cran[[m[2]]] <- m[4] }
    }
  }
  repo <- c(BWMR = "jiazhao97/BWMR", MRMix = "gqi/MRMix", TwoSampleMR = "MRCIEU/TwoSampleMR", MRPRESSO = "rondolab/MR-PRESSO", RadialMR = "WSpiller/RadialMR", mr.raps = "qingyuanzhao/mr.raps",
            gsmr2 = "JianYang-Lab/gsmr2", mrclust = "cnfoley/mrclust", GRAPPLE = "jingshuw/GRAPPLE", GenomicSEM = "GenomicSEM/GenomicSEM", MRcML = "xue-hr/MRcML", MRCD = "xue-hr/MRCD",
            BiDirectCausal = "xue-hr/BiDirectCausal", lhcMR = "LizaDarrous/lhcMR", MRlap = "n-mounier/MRlap", MRAPSS = "YangLabHKUST/MR-APSS", cause = "jean997/cause")
  # readxl reads the data of every script; any version of it will do
  if (is.null(pins$readxl)) { pins$readxl <- "any"; cran$readxl <- "any" }
  absent <- names(pins)[!vapply(names(pins), requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) {
    say("Some packages are missing. Asking cloud.r-project.org for the current versions; only the request itself is sent.")
    cur <- tryCatch(utils::available.packages(repos = "https://cloud.r-project.org")[, "Version"], error = function(e) character())   # CRAN's current versions
    say("These R packages are not installed in your R yet: ", paste(absent, collapse = ", "))
    say("Install them once by running these lines in the Console, then click Source again:")
    say("  install.packages(\"remotes\")")
    for (p in absent) if (p %in% names(cran)) {
      if (identical(cran[[p]], "any")) say("  install.packages(\"", p, "\")")
      else if (identical(unname(cur[p]), cran[[p]])) say("  install.packages(\"", p, "\")   # ", cran[[p]], " is CRAN's current version: a ready-made build, no compiler needed")
      else say("  remotes::install_version(\"", p, "\", version = \"", cran[[p]], "\")")
    } else {
      if (p == "GRAPPLE") say("  remotes::install_version(\"haploR\", version = \"4.0.7\")   # GRAPPLE needs haploR, which CRAN has archived")
      say("  remotes::install_github(\"", if (p %in% names(repo)) repo[[p]] else p, "@", pins[[p]], "\")")
    }
    stop("Missing packages. See the lines above.", call. = FALSE)
  }

  # ---- 3. Copy data and scripts into a new folder --------------------------------
  run <- file.path(here, "09_verification", paste0("run_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  k <- 1L; base_run <- run; while (dir.exists(run)) { k <- k + 1L; run <- paste0(base_run, "_", k) }
  dir.create(run, recursive = TRUE)
  for (d in c("01_data", "02_scripts")) file.copy(file.path(here, d), run, recursive = TRUE)
  dir.create(file.path(run, "03_console")); dir.create(file.path(run, "04_tables"))

  # ---- 4. Run the scripts in a fresh R process (same way MR Studio runs them) ------
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  say("Running ", length(scripts), " method script(s) in a fresh R process. Slow methods can take a few minutes.")
  old <- setwd(run); on.exit(setwd(old), add = TRUE)
  # RHOME: Rscript finds this R even when it was moved. MKL (the BLAS of the Windows runtime) threads through TBB,
  # which OMP_NUM_THREADS does not limit (nor, per Intel, MKL_NUM_THREADS), so MKL is also switched to its sequential layer. Build-79:
  # even then a run and its replay differed on some Windows runners, because MKL picks its code path by CPU and by the alignment of
  # the data in memory; MKL_CBWR=COMPATIBLE fixes one path on every CPU and for any alignment
  env_new <- c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep), RHOME = R.home(), OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1", MKL_THREADING_LAYER = "SEQUENTIAL", MKL_CBWR = "COMPATIBLE")
  env_old <- Sys.getenv(names(env_new), unset = NA)    # the same on every operating system; restored afterwards
  do.call(Sys.setenv, as.list(env_new))
  on.exit(for (n in names(env_old)) if (is.na(env_old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, stats::setNames(list(env_old[[n]]), n)), add = TRUE)
  out <- suppressWarnings(system2(rscript, c("--vanilla", shQuote(file.path("02_scripts", "00_run_all.R"))), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status"); if (is.null(status)) status <- 0L
  writeLines(out, file.path(run, "03_console", "verify_console.txt"))
  if (status != 0L) {
    say("The scripts stopped with an error. Last lines of the output:")
    say(paste0("  ", utils::tail(out, 12)))
    stop("The run failed. The full output is in ", file.path(run, "03_console", "verify_console.txt"), call. = FALSE)
  }

  # ---- 5. Compare every number with the results MR Studio saved ---------------------
  tol <- 1e-8
  rd <- function(p) utils::read.csv(p, stringsAsFactors = FALSE)
  files <- list.files(file.path(here, "04_tables"), pattern = "_(estimates|diagnostics)\\.csv$")
  worst <- 0; n <- 0L; bad <- character(); badcol <- character(); headline <- list()
  for (f in files) {
    pa <- file.path(here, "04_tables", f); pb <- file.path(run, "04_tables", f)
    if (!file.exists(pb)) { bad <- c(bad, paste0(f, " (not produced by this run)")); next }
    a <- rd(pa); b <- rd(pb)
    if (!identical(dim(a), dim(b)) || !identical(names(a), names(b))) { bad <- c(bad, paste0(f, " (different layout)")); next }
    for (nm in names(a)) {
      x <- a[[nm]]; y <- b[[nm]]
      if (is.numeric(x) && is.numeric(y)) {
        if (any(is.na(x) != is.na(y))) { bad <- c(bad, paste0(f, ", column ", nm, " (missing values differ)")); next }
        k <- !is.na(x)
        if (any(k)) {
          dif <- abs(x[k] - y[k])
          d <- dif / pmax(abs(x[k]), abs(y[k]), 1e-300); d[dif <= 1e-14] <- 0
          worst <- max(worst, d); n <- n + sum(k)
          if (any(d > tol)) { bad <- c(bad, sprintf("%s, column %s (relative difference %.2e)", f, nm, max(d))); badcol <- c(badcol, nm) }
        }
      } else if (!identical(as.character(x), as.character(y))) {
        bad <- c(bad, paste0(f, ", column ", nm, " (text differs)"))
      }
    }
    if (grepl("_estimates\\.csv$", f) && "estimand" %in% names(a)) {
      r <- which(a$estimand == "causal_effect")
      if (length(r)) headline[[f]] <- data.frame(method = sub("_estimates\\.csv$", "", f),
                                                 MR_Studio = a$estimate[r], This_run = b$estimate[r])
    }
  }

  # ---- 6. Report ----------------------------------------------------------------------
  say("")
  say("==================== RESULT ====================")
  say(R.version.string)
  for (p in names(pins)) say(p, " version in your R: ", as.character(utils::packageVersion(p)))
  if (length(headline)) {
    say("")
    say("Causal effect estimates (MR Studio against this run):")
    say(paste0("  ", utils::capture.output(print(do.call(rbind, headline), row.names = FALSE, digits = 10))))
  }
  say("")
  if (!length(files)) {
    say("RESULT: no saved result tables were found in 04_tables, so there is nothing to compare.")
  } else if (!length(bad)) {
    say("RESULT: ALL ", n, " NUMBERS MATCH THE RESULTS SAVED BY MR STUDIO.")
    say("Largest relative difference: ", format(worst, digits = 3), "  (0 means bit for bit identical; the allowed limit is ", format(tol), ")")
  } else {
    # when every estimate matches, the headline says so first, so a small P or SE difference does not read as a wrong result
    if (!any(badcol %in% c("estimate", "b", "beta"))) say("RESULT: THE ESTIMATES MATCH. MINOR DIFFERENCES FOUND in other numbers, which do not match the results saved by MR Studio:")
    else say("RESULT: DIFFERENCES FOUND. These do not match the results saved by MR Studio:")
    say(paste0("  - ", bad))
    # the estimates matched but the SE, CI and P of the mode and radial methods did not, and the
    # result gave no reason. The R and package versions of this R are now compared with the ones MR Studio used, and the cause is named.
    vd <- character()
    con <- list.files(file.path(here, "03_console"), pattern = "[.]txt$", full.names = TRUE)
    rv <- unique(unlist(lapply(con, function(x) grep("^R version [0-9]", readLines(x, warn = FALSE), value = TRUE))))
    if (length(rv) && !identical(sub("^(R version \\S+).*$", "\\1", rv[1]), sub("^(R version \\S+).*$", "\\1", R.version.string)))
      vd <- c(vd, paste0("R: MR Studio used ", sub("^R version (\\S+).*$", "\\1", rv[1]), ", this R is ", sub("^R version (\\S+).*$", "\\1", R.version.string)))
    for (p in names(pins)) {
      iv <- as.character(utils::packageVersion(p)); sha <- utils::packageDescription(p)$RemoteSha
      if (p %in% names(cran)) { if (!identical(iv, cran[[p]])) vd <- c(vd, paste0(p, ": MR Studio used version ", cran[[p]], ", this R has ", iv)) }
      else if (is.null(sha) || !(startsWith(sha, pins[[p]]) || startsWith(pins[[p]], sha)))
        vd <- c(vd, paste0(p, ": MR Studio used commit ", pins[[p]], ", this R has version ", iv, if (is.null(sha)) " (installed without a commit record, for example from CRAN)" else paste0(" (commit ", substr(sha, 1, 7), ")")))
    }
    est_ok <- !any(badcol %in% c("estimate", "b", "beta"))
    say("")
    if (est_ok) say("The estimates themselves match. Only standard errors, confidence intervals or P values differ.")
    if (length(vd)) {
      say("Why: this R is not set up like the R MR Studio used:")
      say(paste0("  - ", vd))
      say("Standard errors from resampling (bootstrap; for example the mode and median estimators) and some P value formulas")
      say("depend on the R and package versions, so they can differ slightly while the estimates are the same. This does not")
      say("mean that a result is wrong. To reproduce every number exactly, install the versions MR Studio used (R_PACKAGES.csv")
      say("in the publication package lists them; for packages from GitHub: remotes::install_github(\"owner/repo@commit\")).")
    } else {
      say("The R and package versions match the ones MR Studio used, so these differences are not expected.")
      say("Please send us this folder: ", run)
    }
  }
  say("")
  say("This run is saved in: ", run)
  writeLines(lines, file.path(run, "verification_result.txt"))
  invisible(list(match = length(files) > 0 && !length(bad), folder = run))
})
)---"

RPROJ_TEXT <- "Version: 1.0\n\nRestoreWorkspace: No\nSaveWorkspace: No\nAlwaysSaveHistory: No\n\nEncoding: UTF-8\n"

RERUN_README_TEXT <- paste(c(
  "How to check this pair in your own R",
  "====================================",
  "",
  "1. Open VERIFY_IN_R.R in RStudio (or double-click the .Rproj file, then open VERIFY_IN_R.R).",
  "2. Click Source. If R packages are missing, the script prints the exact lines to install them once.",
  "3. The script runs the saved scripts on a copy, in 09_verification/run_<date and time>,",
  "   and compares every number with 04_tables. Your original results are never changed.",
  "",
  "You do not need to set a working folder or copy anything.",
  "",
  "Figures: when the publication package is made, 05_figures/make_figures.R is added. Run it (Rscript make_figures.R",
  "in that folder) to redraw the same figures of this pair from the saved data. Rendering (anti-aliasing, fonts) may differ",
  "slightly between R installations, so the files need not be byte-identical.",
  "",
  "R packages",
  "----------",
  "The scripts read their data from 01_data/analysis_data.xlsx (one sheet per method) with the readxl package, so install readxl too.",
  "R_PACKAGES.csv in the publication package and in reproducibility_capsule.zip lists every package the analysis used,",
  "with its version and, for packages installed from GitHub, the commit. Install those versions (for example with",
  "remotes::install_version() or remotes::install_github(\"owner/repo@commit\")) before running the scripts.",
  ""), collapse = "\n")

#' Write the verification files at the top of a pair folder when they are missing. Existing files are never rewritten
#' (they are listed in the manifest, and a pair keeps the check it was delivered with). Older pair folders get them when opened.
ensure_verify_files <- function(pair_dir) {
  w <- function(name, text) if (!file.exists(file.path(pair_dir, name))) writeBin(charToRaw(enc2utf8(text)), file.path(pair_dir, name))
  w("VERIFY_IN_R.R", paste0(VERIFY_SCRIPT_TEXT, "\n"))
  w("README_RERUN.md", RERUN_README_TEXT)
  w("MR_Studio_pair.Rproj", RPROJ_TEXT)
  invisible(file.path(pair_dir, "VERIFY_IN_R.R"))
}

# ---- materialise a pair folder, run it in a fresh R, read results back --------
PAIR_DIRS <- c("01_data", "02_scripts", "03_console", "04_tables")

materialise_pair <- function(pair_dir, methods, seed) {
  # methods: list of list(adapter, input, params)
  for (d in PAIR_DIRS) dir.create(file.path(pair_dir, d), recursive = TRUE, showWarnings = FALSE)
  files <- character(); info <- list(); sheets <- list()
  for (i in seq_along(methods)) {
    m <- methods[[i]]; a <- m$adapter
    spec <- list(exposure_id = m$input$exposure_id, outcome_id = m$input$outcome_id,
                 outcome_scale = m$input$outcome_scale, exposure_scale = m$input$exposure_scale %||% "beta",
                 data_file = ANALYSIS_WORKBOOK, data_sheet = a$id,
                 estimates_file = sprintf("%s_estimates.csv", a$id),
                 diagnostics_file = sprintf("%s_diagnostics.csv", a$id))
    sheets[[a$id]] <- m$input$data
    if (!is.null(m$input$ld)) { spec$ld_file <- sprintf("ld_matrix_%s.csv", a$id); utils::write.csv(m$input$ld, file.path(pair_dir, "01_data", spec$ld_file)) }   # Round 109: GSMR's LD matrix
    if (!is.null(m$input$ld_label)) spec$ld_label <- m$input$ld_label   # Round 134 (A-160)
    if (length(m$input$instruments_note)) spec$instruments_note <- m$input$instruments_note
    params <- resolve_params(a, m$params)
    b <- a$emit_script(spec, params, seed)
    fname <- sprintf("%02d_%s.R", i, a$id)
    writeBin(charToRaw(enc2utf8(b$method_script)), file.path(pair_dir, "02_scripts", fname))
    files <- c(files, fname); info[[a$id]] <- c(spec, list(script_file = fname, bundle = b))
  }
  write_analysis_workbook(sheets, file.path(pair_dir, "01_data", ANALYSIS_WORKBOOK))   # Round 119 (I-397): one workbook, one sheet per method
  writeBin(charToRaw(emit_master_script(files)), file.path(pair_dir, "02_scripts", "00_run_all.R"))
  ensure_verify_files(pair_dir)
  invisible(info)
}

#' Run 00_run_all.R in a fresh R process (--vanilla) with the pair folder as working directory.
default_rscript <- function() {
  p <- file.path(R.home("bin"), "Rscript")
  if (.Platform$OS.type == "windows" && file.exists(paste0(p, ".exe"))) paste0(p, ".exe") else p
}

run_pair_script <- function(pair_dir, rscript = default_rscript(), console_name = "run_all_console.txt") {
  pair_dir <- normalizePath(pair_dir)
  # one thread for the numerical libraries (same on every operating system); restored afterwards
  # RHOME tells Rscript where this R lives (a moved runtime has no valid built-in location)
  # Round 119 (I-181): MKL (the BLAS of the Windows runtime) threads through TBB, which OMP_NUM_THREADS does not limit; with several
  # threads its sums depend on the machine's load, so a replay beside other work differed in the 14th digit; its sequential layer has no threads
  old <- Sys.getenv(c("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "MKL_THREADING_LAYER", "MKL_CBWR", "RHOME"), unset = NA)
  Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1", MKL_THREADING_LAYER = "SEQUENTIAL", MKL_CBWR = "COMPATIBLE", RHOME = R.home())
  on.exit(for (n in names(old)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, setNames(list(old[[n]]), n)), add = TRUE)
  progress <- getOption("mrstudio.script_progress")
  if (is.function(progress)) return(.run_pair_script_watched(pair_dir, rscript, console_name, progress))
  out <- suppressWarnings(system2(rscript, c("--vanilla", shQuote(file.path("02_scripts", "00_run_all.R"))),
                                  stdout = TRUE, stderr = TRUE, wait = TRUE))
  status <- attr(out, "status"); if (is.null(status)) status <- 0L
  writeLines(out, file.path(pair_dir, "03_console", console_name))
  list(status = status, console = out)
}

# Round 75e: the same run, watched. The scripts run in a small wrapper R process that writes the console and the exit status to
# files, while this process calls progress(pair_dir, console_name) once a second (the app narrates which method is running). The
# result is the same as the blocking run: the same scripts, the same console, the same status.
.run_pair_script_watched <- function(pair_dir, rscript, console_name, progress) {
  cdir <- file.path(pair_dir, "03_console"); dir.create(cdir, showWarnings = FALSE)
  cf <- file.path(cdir, console_name); stf <- paste0(cf, ".status"); pidf <- paste0(cf, ".pid"); unlink(c(stf, pidf))
  code <- sprintf("writeLines(as.character(Sys.getpid()), %s); o <- suppressWarnings(system2(%s, c('--vanilla', %s), stdout = TRUE, stderr = TRUE)); writeLines(o, %s); writeLines(as.character(if (is.null(attr(o, 'status'))) 0L else attr(o, 'status')), %s)",
                  deparse(pidf), deparse(rscript), deparse(shQuote(file.path("02_scripts", "00_run_all.R"))), deparse(cf), deparse(stf))
  system2(rscript, c("--vanilla", "-e", shQuote(code)), stdout = FALSE, stderr = FALSE, wait = FALSE)
  alive <- function(pid) if (.Platform$OS.type == "windows") any(grepl(paste0(" ", pid, " "), suppressWarnings(system2("tasklist", c("/FI", shQuote(paste("PID eq", pid))), stdout = TRUE, stderr = FALSE)))) else isTRUE(tools::pskill(pid, 0L))
  t0 <- Sys.time(); gone <- 0L
  repeat {
    Sys.sleep(1); tryCatch(progress(pair_dir, console_name), error = function(e) NULL)
    if (file.exists(stf)) break
    pid <- if (file.exists(pidf)) suppressWarnings(as.integer(readLines(pidf, warn = FALSE)[1])) else NA_integer_
    if (is.na(pid)) { if (difftime(Sys.time(), t0, units = "secs") > 60) { gone <- 99L; break } else next }
    if (!alive(pid)) { gone <- gone + 1L; if (gone >= 3L) break } else gone <- 0L
  }
  Sys.sleep(0.2)
  if (!file.exists(stf)) { out <- c(if (file.exists(cf)) readLines(cf, warn = FALSE), "The R process running the scripts ended unexpectedly."); writeLines(out, cf); unlink(pidf); return(list(status = 1L, console = out)) }
  status <- suppressWarnings(as.integer(readLines(stf, warn = FALSE)[1])); if (is.na(status)) status <- 1L
  out <- readLines(cf, warn = FALSE); unlink(c(stf, pidf))
  list(status = status, console = out)
}

# run_pair_script must execute with the pair folder as the working directory
run_in_dir <- function(dir, expr) { old <- setwd(dir); on.exit(setwd(old)); force(expr) }

read_method_results <- function(pair_dir, method_id) {
  rd <- function(f) utils::read.csv(file.path(pair_dir, "04_tables", f), stringsAsFactors = FALSE)
  list(estimates = rd(sprintf("%s_estimates.csv", method_id)),
       diagnostics = rd(sprintf("%s_diagnostics.csv", method_id)))
}

# ---- C6.5 replay check -------------------------------------------------------
.max_rel_diff <- function(a, b) {
  stopifnot(identical(dim(a), dim(b)))
  num <- vapply(a, is.numeric, logical(1))
  d <- 0
  for (nm in names(a)[num]) {
    x <- a[[nm]]; y <- b[[nm]]
    both_na <- is.na(x) & is.na(y)
    if (any(is.na(x) != is.na(y))) return(Inf)
    ok <- !both_na & !(is.infinite(x) & is.infinite(y) & sign(x) == sign(y))   # Round 131 (A-037): equal infinite values are identical (Inf - Inf is not a number and stopped the check)
    if (any(ok & (is.infinite(x) | is.infinite(y)))) return(Inf)
    if (any(ok)) d <- max(d, abs(x[ok] - y[ok]) / pmax(abs(y[ok]), .Machine$double.xmin))
  }
  d
}

#' Copy the delivered files to a temporary folder, run the master script in a fresh R,
#' and compare every numeric output with the stored values (FR-59). Returns the C7 `replay` object.
replay_check <- function(pair_dir, method_ids, stored, rscript = default_rscript(),
                         same_machine_digits = 15L) {
  tmp <- tempfile("replay-"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  for (d in c("01_data", "02_scripts")) file.copy(file.path(pair_dir, d), tmp, recursive = TRUE)
  dir.create(file.path(tmp, "03_console")); dir.create(file.path(tmp, "04_tables"))   # outputs start empty
  run <- run_in_dir(tmp, run_pair_script(tmp, rscript, "replay_console.txt"))
  # Round 119 (I-364, Windows package 21 Dec): a fresh R on Windows stopped in 06_cook.R with "Mingw-w64 runtime failure: 32 bit pseudo
  # relocation ... out of range" while loading a compiled package; the same scripts had run in the analysis. Where Windows places the DLLs
  # changes with every process, so this can happen in one process and not the next: the replay is started again (at most twice more) from
  # empty outputs, and if it still stops so, the result says it is a loading failure on this computer, not a difference in the numbers.
  dll_fail <- function(r) any(grepl("pseudo relocation|Mingw-w64 runtime failure", as.character(r$console)))
  tries <- 1L
  while (run$status != 0L && dll_fail(run) && tries < 3L) {
    tries <- tries + 1L
    for (d in c("03_console", "04_tables")) { unlink(file.path(tmp, d), recursive = TRUE); dir.create(file.path(tmp, d)) }
    run <- run_in_dir(tmp, run_pair_script(tmp, rscript, "replay_console.txt"))
  }
  # Round 70c: a method that failed in the run fails again in the replay; only the methods compared must have finished.
  # A compared method fails the replay if its script is listed as failed (even when it wrote its tables first) or wrote nothing.
  ff <- file.path(tmp, "03_console", "failed_scripts.txt")
  failed_ids <- if (file.exists(ff)) sub("^[0-9]+_(.*)\\.R$", "\\1", trimws(readLines(ff, warn = FALSE))) else character()
  have <- vapply(method_ids, function(id) all(file.exists(file.path(tmp, "04_tables", sprintf("%s_%s.csv", id, c("estimates", "diagnostics"))))), TRUE)
  if (run$status != 0L && !(length(method_ids) && all(have) && file.exists(ff) && !any(method_ids %in% failed_ids))) return(list(status = "failed", checked_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                                    r_version = paste(R.version$major, R.version$minor, sep = "."), os = os_family_id(),
                                    max_rel_diff = NA_real_, tolerance = 10^-(same_machine_digits - 1L),
                                    n_values_compared = 0L, console_tail = utils::tail(run$console, 15), tries = tries,
                                    reason = if (dll_fail(run)) "A compiled R package could not be loaded by a new R process on this computer (Windows DLL error: pseudo relocation out of range), so the scripts stopped before the numbers could be compared. This is not a difference in the results. Use Check again; if it keeps failing, please send us the log." else NULL))
  worst <- 0; n <- 0L
  for (id in method_ids) {
    now <- read_method_results(tmp, id)
    for (part in c("estimates", "diagnostics")) {
      worst <- max(worst, .max_rel_diff(now[[part]], stored[[id]][[part]]))
      n <- n + sum(vapply(now[[part]], is.numeric, logical(1))) * nrow(now[[part]])
    }
  }
  bitwise <- identical(worst, 0)
  tol <- 10^-(same_machine_digits - 1L)           # 15 significant digits
  status <- if (bitwise) "identical" else if (worst <= tol) "within_tolerance" else "differs"
  list(status = status, checked_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
       r_version = paste(R.version$major, R.version$minor, sep = "."), os = os_family_id(),
       max_rel_diff = worst, tolerance = tol, n_values_compared = as.integer(n))
}
