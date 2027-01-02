# Data import (FR-71 to FR-78): read a GWAS summary file, suggest the column roles, check it, save a standard copy, remember the layout.
# Plain base R on purpose, so the bundled runtime needs nothing extra. Individual-level data is refused (S-06).

IMPORT_ROLES <- c(snp = "Variant ID (rsID)", chr = "Chromosome", pos = "Position", ea = "Effect allele", oa = "Other allele", eaf = "Effect allele frequency",
                  beta = "Effect size", se = "Standard error", p = "P value", n = "Sample size", z = "Z score",
                  ci_lower = "Lower confidence limit", ci_upper = "Upper confidence limit", test = "Test (PLINK 2, REGENIE)", oa_alt = "Second other-allele column (PLINK 2 REF and ALT)",
                  ncase = "Number of cases (per variant)", ncontrol = "Number of controls (per variant)")   # Round 119 (I-294)
IMPORT_REQUIRED <- c("snp", "ea", "oa", "beta", "se")   # Round 77: the effect or the SE may be derived (see import_missing)

# Round 136 (A-570)
.sd_num <- function(x) if (is.finite(x) && x >= 0.1 && x < 1000) sprintf("%.2f", x) else format(signif(x, 2), big.mark = ",")
.norm_col <- function(x) gsub("[^a-z0-9]", "", tolower(x))

IMPORT_SYNONYMS <- list(
  snp = c("snp", "rsid", "rsids", "rs", "markername", "marker", "variantid", "variant", "snpid", "id", "rsnumber", "rsnum", "markerid"),
  chr = c("chr", "chrom", "chromosome", "chrcode", "chromosomenumber", "hgchr"),
  pos = c("pos", "position", "bp", "basepair", "basepairposition", "bppos", "bpposition", "genpos", "chrpos", "hgpos", "basepairlocation", "bplocation"),
  ea = c("ea", "effectallele", "a1", "allele1", "alt", "testedallele", "eallele", "effallele", "codedallele", "tested"),
  oa = c("oa", "otherallele", "a2", "allele2", "ref", "nea", "noneffectallele", "reference", "refallele", "nonefallele", "othalle", "allele0", "a0", "nonea"),
  eaf = c("eaf", "effectallelefreq", "effectallelefrequency", "freq", "frq", "af", "a1freq", "freq1", "afreq", "af1", "effectaf", "a1frq", "afalt", "altfreq", "afallele2", "a2freq", "freqtestedallele", "testedallelefreq", "frqa1", "freqa1", "eafa1",
          "maf", "minorallelefreq", "minorallelefrequency"),   # Round 77: a MAF heading is matched here but marked as a minor allele frequency (import_hints)
  beta = c("beta", "b", "effect", "effectsize", "es", "logor", "logodds", "estimate", "betahat", "or", "oddsratio"),
  se = c("se", "stderr", "stderror", "standarderror", "sebeta", "sebetahat", "selogor", "logorse", "orse", "selnor", "selogodds"),
  p = c("p", "pval", "pvalue", "pvalu", "pvalues", "pvalueassoc", "plrt", "pwald", "pbolt", "pboltlmminf", "pboltlmm",
        "negativelog10p", "neglog10p", "mlog10p", "minuslog10p", "log10p", "neglogp", "mlogp", "logp", "lp", "neglog10pval", "mlog10pval", "log10pvalue", "neglog10pvalue"),   # Round 77: -log10(P) headings are converted (import_hints)
  n = c("n", "samplesize", "neff", "totaln", "nsamples", "ntotal", "nsample", "weight", "nobs", "ncompletesamples", "obsct"),
  z = c("z", "zscore", "zstat", "zstatistic", "zvalue", "zval"),
  # Round 79: a confidence interval instead of an SE (papers, GWAS Catalog), and the PLINK 2 / REGENIE test column
  ci_lower = c("cilower", "lci", "lowerci", "lower95", "l95", "lower95ci", "ci95lower", "cilow", "lowerlimit", "orlower95", "orlci", "lowerbound", "orl95", "betalower", "betal95", "lcl"),
  ci_upper = c("ciupper", "uci", "upperci", "upper95", "u95", "upper95ci", "ci95upper", "cihigh", "upperlimit", "orupper95", "oruci", "upperbound", "oru95", "betaupper", "betau95", "ucl"),
  test = c("test"),
  # Round 119 (I-294): per-variant case and control counts (matched by exact heading only), summarised into the recipe for the 0/1-scale conversion
  ncase = c("ncase", "ncases", "numcases", "ncas", "casesn", "ncasesall"), ncontrol = c("ncontrol", "ncontrols", "numcontrols", "nco", "ncont", "ncontrl", "controlsn", "ncontrolsall"))

#' Layers 1 and 2 of FR-78: normalised synonyms (high) and fuzzy matches (medium, with a score). Layer 3 looks at the values (low).
import_suggest <- function(cols, rows) {
  nc <- sub("(hg19|hg38|grch37|grch38|b37|b38|build37|build38)$", "", .norm_col(cols)); out <- list(); used <- character()   # Round 77: POS_hg38 is a position
  nc <- ifelse(grepl("^hm.", nc), sub("^hm", "", nc), nc)   # Round 79: GWAS Catalog harmonised columns (hm_beta, hm_rsid, ...)
  pick <- function(role, col, conf, why) { if (!(col %in% used)) { out[[role]] <<- list(column = col, confidence = conf, why = why); used <<- c(used, col) } }
  # Round 77: when several headings match, the earliest synonym wins (a plain P before a -log10 P, an EAF before a MAF)
  for (role in names(IMPORT_SYNONYMS)) { h <- which(nc %in% IMPORT_SYNONYMS[[role]]); h <- h[!(cols[h] %in% used)]; if (length(h)) pick(role, cols[h[order(match(nc[h], IMPORT_SYNONYMS[[role]]))[1]]], "high", "Matches a known heading") }
  for (role in setdiff(names(IMPORT_SYNONYMS), c(names(out), "ncase", "ncontrol"))) {   # Round 119 (I-294): the count columns only by their exact heading
    free <- setdiff(seq_along(cols), match(used, cols)); if (!length(free)) break
    syn <- IMPORT_SYNONYMS[[role]]; best <- NULL; bs <- 1
    for (i in free) { d <- min(utils::adist(nc[i], syn) / pmax(nchar(nc[i]), nchar(syn))); if (d < bs) { bs <- d; best <- i } }
    if (!is.null(best) && bs <= 0.3 && nchar(nc[best]) >= 3) pick(role, cols[best], "medium", sprintf("Looks similar to a known heading (score %.2f)", 1 - bs))
  }
  vals <- function(col) { v <- vapply(rows, function(r) as.character(r[[col]] %||% ""), ""); v[nzchar(v) & v != "NA"] }
  free <- setdiff(cols, used)
  for (role in setdiff(c("snp", "ea", "oa", "pos", "p", "eaf"), names(out))) {
    for (col in free) {
      v <- vals(col); if (length(v) < 3) next; num <- suppressWarnings(as.numeric(v))
      ok <- switch(role, snp = all(grepl("^rs[0-9]+$", v)), ea = , oa = all(grepl("^[ACGTacgt]$", v)),
                   pos = all(!is.na(num)) && all(num == round(num)) && all(num > 1000), p = all(!is.na(num)) && all(num >= 0 & num <= 1) && any(num < 0.01) && stats::median(num) > 0.1,
                   eaf = all(!is.na(num)) && all(num > 0 & num < 1) && grepl("fr|af", .norm_col(col)), FALSE)   # Round 79: an interval column is not a frequency
      if (ok) { pick(role, col, "low", "Guessed from the values, please confirm"); free <- setdiff(free, col); break }
    }
  }
  # Round 79: a variant column without rsIDs (chr:pos:ref:alt, chr_pos_a1_a2) is not an rsID column when chromosome and position are there
  if (!is.null(out$snp) && !is.null(out$chr) && !is.null(out$pos)) { v <- vals(out$snp$column); if (length(v) && !any(grepl("^rs[0-9]", v))) out$snp <- NULL }
  # Round 79: SAIGE reports the effect of Allele2 (AF_Allele2), not Allele1
  hn <- function(r) if (is.null(out[[r]])) "" else .norm_col(out[[r]]$column)
  if (grepl("allele2|a2freq", hn("eaf")) && hn("ea") %in% c("allele1", "a1") && hn("oa") %in% c("allele2", "a2")) {
    e <- out$ea; out$ea <- out$oa; out$oa <- e
    out$ea$why <- "The frequency column is for Allele2, so Allele2 is the effect allele (as in SAIGE output)"; out$oa$why <- "Allele1 is the reference allele (as in SAIGE output)"
  }
  # Round 79: PLINK 2 --glm: A1 is the effect allele and is either REF or ALT; the other allele is the one of REF and ALT that is not A1
  if (hn("ea") == "a1" && all(c("ref", "alt") %in% nc)) {
    out$oa <- list(column = cols[match("ref", nc)], confidence = "high", why = "PLINK 2: the other allele is REF, or ALT where A1 is REF")
    out$oa_alt <- list(column = cols[match("alt", nc)], confidence = "high", why = "PLINK 2: used where A1 is the REF allele")
  }
  out
}

IMPORT_MAF_HEADS <- c("maf", "minorallelefreq", "minorallelefrequency")
IMPORT_MLOG10_HEADS <- c("negativelog10p", "neglog10p", "mlog10p", "minuslog10p", "log10p", "neglogp", "mlogp", "logp", "lp", "neglog10pval", "mlog10pval", "log10pvalue", "neglog10pvalue")

#' Round 77: what the headings and first rows say about the answers on the facts step (each one is shown and can be changed).
import_hints <- function(cols, rows, sug, build_check = TRUE) {
  hc <- function(r) if (is.null(sug[[r]])) "" else { x <- .norm_col(sug[[r]]$column); if (grepl("^hm.", x)) sub("^hm", "", x) else x }
  vals <- function(col) suppressWarnings(as.numeric(vapply(rows, function(r) as.character(r[[col]] %||% NA), "")))
  out <- list()
  if (!is.null(sug$eaf)) out$frq <- if (hc("eaf") %in% IMPORT_MAF_HEADS) "maf" else "eaf"
  if (!is.null(sug$p)) { v <- vals(sug$p$column); out$p_scale <- if (hc("p") %in% IMPORT_MLOG10_HEADS || any(v > 1, na.rm = TRUE)) "mlog10" else "p" }
  if (!is.null(sug$beta) && hc("beta") %in% c("or", "oddsratio")) out$scale <- "or"
  if (!is.null(sug$beta) && is.null(out$scale)) { v <- vals(sug$beta$column); v <- v[is.finite(v)]; if (length(v) >= 3 && all(v > 0) && stats::median(v) > 0.7 && stats::median(v) < 1.4 && grepl("or|odds|hr|hazard", hc("beta"))) out$scale <- "or" }
  if (is.null(sug$beta) && !is.null(sug$z)) out$scale <- "z"
  if (identical(out$scale, "z") && is.null(sug$eaf) && !is.null(sug$snp) && !is.na(tryCatch(.panel_pop_any(), error = function(e) NA))) out$eaf_fill <- "panel"   # Round 79: Z scores need a frequency
  all_h <- tolower(paste(cols, collapse = " "))
  if (grepl("hg38|grch38|b38|build38", all_h)) out$build <- "38" else if (grepl("hg19|grch37|b37|build37", all_h)) out$build <- "37"
  if (build_check) { bg <- tryCatch(import_build_guess(rows, sug), error = function(e) NULL); if (!is.null(bg)) { out$build <- bg$build; out$build_why <- bg$why } }   # Round 79
  out
}

#' Round 77: files that need a cleaned copy before reading: Excel workbooks (.xlsx, .xls), text files with comment or note lines before the
#' heading, a byte-order mark, or decimal commas. The copy is a tab-separated file in the session's temporary folder; the user's file is
#' not changed. Returns the path to read and what was done.
#' Round 132 (A-052): files that are not text tables, told apart by their first bytes, so that no technical message is shown.
.text_check <- function(path) {
  con <- if (.gz_file(path)) gzfile(path, "rb") else file(path, "rb"); on.exit(close(con)); dam <- FALSE
  x <- withCallingHandlers(tryCatch(readBin(con, "raw", 65536L), error = function(e) { dam <<- TRUE; as.raw(0) }), warning = function(w) { if (grepl("compressed", conditionMessage(w))) dam <<- TRUE; invokeRestart("muffleWarning") })
  if (dam && .gz_file(path)) stop("The compressed file is damaged and cannot be read. Download it again.", call. = FALSE)   # Round 136 (A-473)
  if (length(x) > 1L && (identical(as.integer(x[1:2]), c(255L, 254L)) || identical(as.integer(x[1:2]), c(254L, 255L)))) stop("The file is saved as \"Unicode text\" (UTF-16). Save it again as CSV UTF-8 or as tab-delimited text, then import that file.", call. = FALSE)
  if (any(x == as.raw(0)) || mean(as.integer(x) < 9L | (as.integer(x) > 13L & as.integer(x) < 32L)) > 0.02) stop("This is not a text table: the file holds binary data. If it is compressed, use .gz or .bgz; if it is an Excel workbook, its name must end in .xlsx or .xls.", call. = FALSE)
  invisible(TRUE)
}
#' One line split into its cells: a separator inside quotes belongs to the cell, and an empty last cell counts (Round 132, A-049, A-053).
.split_line <- function(l, sep) {
  if (sep == " ") { l <- gsub("\"[^\"]*\"", "\"q\"", l0 <- trimws(l)); if (identical(l, l0) || !grepl("\"[^\"]* [^\"]*\"", l0)) return(strsplit(l0, "[ ]+")[[1]]); return(regmatches(l0, gregexpr("\"[^\"]*\"|[^ ]+", l0))[[1]]) }
  if (grepl("\"", l, fixed = TRUE)) l <- gsub(paste0(if (sep == "\t") "\\t" else sep, "(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)"), "\001", l, perl = TRUE) else l <- gsub(sep, "\001", l, fixed = TRUE)
  r <- strsplit(paste0(l, "\001q"), "\001", fixed = TRUE)[[1]]; r[-length(r)]
}
.lines_utf8 <- function(x) { b <- !validUTF8(x); if (any(b)) x[b] <- iconv(x[b], "latin1", "UTF-8"); x }   # older files hold accented letters in Latin-1
import_prepare <- function(path, name = basename(path), sheet = NULL) {
  if (grepl("\\.xlsx?$", name, ignore.case = TRUE)) return(.prepare_excel(path, name, sheet))
  if (!isTRUE(file.size(path) > 0)) stop("The file is empty.")
  .text_check(path)
  con <- .open_any(path); on.exit(close(con))
  top <- tryCatch(.lines_utf8(suppressWarnings(readLines(con, n = 60L, warn = FALSE))), error = function(e) if (.gz_file(path)) stop("The compressed file is damaged and cannot be read. Download it again.", call. = FALSE) else stop(e))   # Round 136 (A-473)
  if (!length(top)) stop("The file is empty.")
  notes <- character(); bom <- startsWith(top[1], "\ufeff") || grepl("^\xef\xbb\xbf", top[1], useBytes = TRUE)
  if (bom) top[1] <- sub("^\ufeff", "", sub("^\xef\xbb\xbf", "", top[1], useBytes = TRUE))
  skip <- 0L; while (skip < length(top) && (grepl("^##", top[skip + 1L]) || !nzchar(trimws(top[skip + 1L])) || (grepl("^#", top[skip + 1L]) && skip + 2L <= length(top) && grepl("^#", top[skip + 2L])))) skip <- skip + 1L
  nf <- function(l) { sp <- .detect_sep(l); length(if (sp == " ") strsplit(trimws(l), "[ ]+")[[1]] else strsplit(l, sp, fixed = TRUE)[[1]]) }
  hash_head <- FALSE
  if (skip < length(top) && grepl("^#", top[skip + 1L])) {   # "#CHROM POS ..." is a heading; "# a note" before an ordinary heading is skipped
    h1 <- sub("^#", "", top[skip + 1L]); nxt <- if (skip + 2L <= length(top)) top[skip + 2L] else ""
    if (nf(h1) >= 4 && nf(h1) == nf(nxt)) hash_head <- TRUE else { skip <- skip + 1L; while (skip < length(top) && !nzchar(trimws(top[skip + 1L]))) skip <- skip + 1L }
  }
  if (skip >= length(top)) stop("The file has no table: only empty or comment lines were found at its start.")
  rest <- top[-seq_len(skip + 1L)]; sep <- .detect_sep(sub("^#", "", top[skip + 1L]))
  if (!any(nzchar(trimws(rest)))) stop("The file has a heading but no rows of data.")
  dec_comma <- sep != "," && length(rest) && mean(grepl("(^|[\t;]) *-?[0-9]+,[0-9]+([eE][-+]?[0-9]+)? *($|[\t;])", rest)) > 0.5
  # Round 132 (A-046): 100,000 next to numbers with a decimal point is one hundred thousand, not 100.000
  if (isTRUE(dec_comma)) { ce <- trimws(unlist(strsplit(rest, "[\t;]"))); cm <- ce[grepl("^-?[0-9]+,[0-9]+([eE][-+]?[0-9]+)?$", ce)]
    if (all(grepl("^[1-9][0-9]{0,2},[0-9]{3}$", cm)) && any(grepl("^[-+]?[0-9]*[.][0-9]+([eE][-+]?[0-9]+)?$", ce))) dec_comma <- FALSE }
  # Round 79: a chr:pos:ref:alt variant column with no position columns, and combined columns of a published table (a sample of rows)
  spl <- function(l) gsub('^"|"$', "", .split_line(l, sep))
  hdr <- spl(sub("^#", "", top[skip + 1L])); smp <- lapply(utils::head(rest[nzchar(trimws(rest))], 40), spl)
  # Round 132 (A-049): every row has one cell more than the heading: a separator at the end of the rows, or row names as R writes them
  ncell <- function(l) vapply(l, function(x) length(.split_line(x, sep)), 0L, USE.NAMES = FALSE)
  full <- rest[nzchar(trimws(rest))]; one_more <- length(hdr) >= 3L && all(ncell(full) == ncell(top[skip + 1L]) + 1L)
  trail <- one_more && sep != " " && all(endsWith(full, sep)); rown <- one_more && !trail && identical(suppressWarnings(as.numeric(vapply(smp, `[`, "", 1L))), as.numeric(seq_along(smp)))   # R numbers its rows 1, 2, 3
  if (rown) { hdr <- c("row_name", hdr) }
  sdf <- as.data.frame(lapply(seq_along(hdr), function(j) vapply(smp, function(r) if (j <= length(r)) r[j] else "", "")), stringsAsFactors = FALSE, col.names = make.unique(hdr))
  vj <- if (nrow(sdf)) .split_varid(hdr, sdf) else NULL
  comb <- nrow(sdf) > 0 && !identical(.split_combined(hdr, sdf)$head, hdr)
  if (comb && file.size(path) > 50e6) { comb <- FALSE; notes <- c(notes, "Some columns seem to hold two values (for example an estimate with its interval). The file is too large to split them here; split them first or choose the columns by hand.") }
  if (!bom && !skip && !hash_head && !dec_comma && !trail && !rown && is.null(vj) && !comb) return(list(path = path, notes = notes))
  if (bom) notes <- c(notes, "A byte-order mark at the start of the file was removed.")
  if (skip) notes <- c(notes, sprintf("%d comment or empty line%s before the heading %s skipped.", skip, if (skip > 1) "s" else "", if (skip > 1) "were" else "was"))
  if (hash_head) notes <- c(notes, "The heading line starts with #; the # was removed.")
  if (dec_comma) notes <- c(notes, "Numbers use a decimal comma (for example 0,05); they were read as decimal points.")
  if (trail) notes <- c(notes, "The empty cell at the end of every row was removed.")
  if (rown) notes <- c(notes, "The rows have one cell more than the heading, as when R writes row names; the first column was named \"row_name\".")
  out <- tempfile("import-", fileext = ".tsv"); oc <- file(out, "w"); odd <- 0
  close(con); con <- .open_any(path); first <- TRUE; n_skip <- skip; n_head_done <- FALSE
  repeat {
    L <- readLines(con, n = 200000L, warn = FALSE); if (!length(L)) break
    if (n_skip) { k <- min(n_skip, length(L)); L <- L[-seq_len(k)]; n_skip <- n_skip - k; if (!length(L)) next }
    if (trail) { e <- endsWith(L, sep); if (first) e[1] <- FALSE; L[e] <- substr(L[e], 1L, nchar(L[e], allowNA = TRUE) - 1L) }
    hd0 <- first
    if (first) { L[1] <- sub("^\ufeff", "", sub("^\xef\xbb\xbf", "", L[1], useBytes = TRUE)); if (hash_head) L[1] <- sub("^#", "", L[1]); if (rown) L[1] <- paste0("row_name", sep, L[1]); first <- FALSE }
    if (sep != "\t") L <- if (sep == " ") { iq <- grepl("\"", L, fixed = TRUE); L[!iq] <- gsub("[ ]+", "\t", trimws(L[!iq])); L[iq] <- vapply(L[iq], function(x) paste(.split_line(x, " "), collapse = "\t"), "", USE.NAMES = FALSE); L } else { iq <- grepl('"', L, fixed = TRUE); L[!iq] <- gsub(sep, "\t", L[!iq], fixed = TRUE)
      if (any(iq)) L[iq] <- gsub(paste0(sep, '(?=(?:[^"]*"[^"]*")*[^"]*$)'), "\t", L[iq], perl = TRUE); L }   # Round 132 (A-053): a separator inside quotes belongs to the cell
    if (sep == " ") { nt <- lengths(regmatches(L, gregexpr("\t", L, fixed = TRUE))); if (hd0) n_tab <- nt[1]; b <- nzchar(L) & nt != n_tab; odd <- odd + sum(b); L <- L[!b] }   # Round 132 (A-050)
    if (dec_comma) L <- gsub("(^|\t) *(-?[0-9]+),([0-9]+([eE][-+]?[0-9]+)?) *(?=\t|$)", "\\1\\2.\\3", L, perl = TRUE)
    if (!is.null(vj)) {   # Round 79: chromosome, position and alleles appended from the variant column
      hd1 <- !n_head_done; v <- vapply(strsplit(L, "\t", fixed = TRUE), function(r) if (length(r) >= vj) gsub('^"|"$', "", r[vj]) else "", "")
      vc <- .varid_cols(v); L <- paste(L, vc$CHR, vc$POS, vc$REF, vc$ALT, sep = "\t"); if (hd1) L[1] <- paste(sub("(\t[^\t]*){4}$", "", L[1]), "CHR", "POS", "REF", "ALT", sep = "\t")
    }
    n_head_done <- TRUE
    writeLines(L, oc)
  }
  close(oc); on.exit(close(con)); oc <- NULL
  if (odd) notes <- c(notes, sprintf("Rows without the same number of cells as the heading were left out (%s in all): in a file separated by spaces an empty cell cannot be seen, so their values could be in the wrong column.", format(odd, big.mark = ",")))
  if (!is.null(vj)) notes <- c(notes, varid_note(hdr, vj, ", as in Neale lab and most pipelines"))
  if (comb) {   # a published table: read whole, split the combined columns, write again
    d <- utils::read.table(out, header = TRUE, sep = "\t", quote = "\"", colClasses = "character", check.names = FALSE, comment.char = "", fill = TRUE, na.strings = character())
    sc <- .split_combined(names(d), d); notes <- c(notes, sc$notes); names(sc$body) <- make.unique(sc$head)
    .write_tsv_bytes(rbind(names(sc$body), as.matrix(sc$body)), out)
  }
  list(path = out, notes = notes)
}

# Round 79: a table written byte for byte, so typeset or accented characters are not turned into <U+00D7> text in a non-UTF-8 locale
.write_tsv_bytes <- function(m, path) {
  m <- as.matrix(m); m[is.na(m)] <- ""; m[] <- .ascii_typeset(m)
  con <- file(path, "wb"); on.exit(close(con)); writeLines(apply(m, 1, paste, collapse = "\t"), con, useBytes = TRUE)
}
# Round 79: numbers as papers and spreadsheets print them: "1.2 × 10−8", "1.2x10^-8", "1.2E-08", a Unicode minus sign, "< 1e-300"
# Typeset characters become ASCII first, byte by byte, so the patterns below are plain ASCII and work in any locale (Windows included)
.ascii_typeset <- function(x) {
  x <- as.character(x)   # no enc2utf8: in a non-UTF-8 locale it turns these characters into text such as <c3><97>
  # built with intToUtf8: a "\\u2212" written in the code becomes the text <U+2212> when R loads it in a non-UTF-8 locale
  rp <- list(c(0x2212, "-"), c(0x2013, " to "), c(0x2014, " to "), c(0x00d7, "x"), c(0x00b7, "x"), c(0x2264, "<"), c(0x2265, ">"), c(0x00a0, " "))
  for (k in rp) x <- gsub(rawToChar(charToRaw(intToUtf8(as.integer(k[1])))), k[2], x, fixed = TRUE, useBytes = TRUE)   # compared as bytes
  x
}
.num_parse <- function(x) {
  x <- trimws(.ascii_typeset(x)); x <- sub("^[<>]\\s*", "", x)
  x <- sub("^([-+]?[0-9]*\\.?[0-9]+)\\s*[xX*]\\s*10\\s*\\^?\\s*([-+]?[0-9]+)$", "\\1e\\2", x, perl = TRUE)   # Round 136 (A-467): also a capital X, as in the GWAS Catalog style 8X10-9
  x <- sub("^10\\s*\\^\\s*([-+]?[0-9]+)$", "1e\\1", x)
  suppressWarnings(as.numeric(x))
}

# Round 79: combined columns of published tables, split into one value per column:
#   "T/C" (effect/other allele), "0.15 (0.01)" (estimate and SE), "1.12 (1.05–1.19)" (estimate and 95% CI), "1:109814880" (chromosome and position)
.NUM <- "[-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?"
# Round 136 (A-489): the effect is for ALT only when the file has no effect allele column of its own
varid_note <- function(heads, j, more = "") { own <- tryCatch(import_suggest(c(heads, "REF", "ALT"), list())$ea$column, error = function(e) NULL); own <- if (length(own) && own %in% heads) own
  if (length(own)) sprintf("Chromosome, position and alleles were read from the column \"%s\" (chr:pos:ref:alt); the effect allele is the one in the column \"%s\" of the file.", heads[j], own)
  else sprintf("Chromosome, position and alleles were read from the column \"%s\" (chr:pos:ref:alt); the effect is taken to be for ALT, the last allele%s.", heads[j], more) }
.split_combined <- function(head, body) {
  notes <- character(); out_h <- character(); out <- list()
  share <- function(v, re) { v <- v[nzchar(v)]; length(v) >= 1 && mean(grepl(re, v, perl = TRUE)) >= 0.8 }
  for (j in seq_along(head)) {
    h <- head[j]; v <- trimws(.ascii_typeset(body[[j]])); hl <- tolower(.ascii_typeset(h))
    re_al <- "^[ACGTacgt]+\\s*/\\s*[ACGTacgt]+$"
    re_se <- sprintf("^(%s)\\s*[\\(\\[]\\s*(%s)\\s*[\\)\\]]$", .NUM, .NUM)
    re_ci <- sprintf("^(%s)\\s*[\\(\\[]\\s*(%s)\\s*(?:to|,|;|\\s-\\s|-)\\s*(%s)\\s*[\\)\\]]$", .NUM, .NUM, .NUM)
    re_cp <- "^(chr)?([0-9]{1,2}|X|Y|MT):[0-9,]+$"
    if (share(v, re_al)) {
      second <- grepl("^(other|non|ref|a2|allele 2)", hl); a <- toupper(sub("\\s*/.*$", "", v)); b <- toupper(sub("^.*/\\s*", "", v))
      out_h <- c(out_h, "Effect allele", "Other allele"); out <- c(out, list(if (second) b else a, if (second) a else b))
      notes <- c(notes, sprintf("The column \"%s\" holds two alleles (for example %s); it was split into the effect allele (%s) and the other allele.", h, v[nzchar(v)][1], if (second) "the second" else "the first"))
    } else if (share(v, re_ci)) {
      e <- if (grepl("\\bor\\b|odds", hl)) "OR" else if (grepl("\\bhr\\b|hazard", hl)) "HR" else "Beta"
      out_h <- c(out_h, e, paste(e, "CI lower"), paste(e, "CI upper")); out <- c(out, list(sub(re_ci, "\\1", v, perl = TRUE), sub(re_ci, "\\2", v, perl = TRUE), sub(re_ci, "\\3", v, perl = TRUE)))
      notes <- c(notes, sprintf("The column \"%s\" holds an estimate with its confidence interval (for example %s); it was split into the estimate and the two limits, from which the standard error is derived.", h, v[nzchar(v)][1]))
    } else if (share(v, re_se) && grepl("se|standard error|s\\.e\\.", hl)) {
      e <- if (grepl("\\bor\\b|odds", hl)) "OR" else "Beta"
      out_h <- c(out_h, e, "SE"); out <- c(out, list(sub(re_se, "\\1", v, perl = TRUE), sub(re_se, "\\2", v, perl = TRUE)))
      notes <- c(notes, sprintf("The column \"%s\" holds an estimate with its standard error (for example %s); it was split into the two.", h, v[nzchar(v)][1]))
    } else if (share(v, re_cp)) {
      bs <- regmatches(hl, regexpr("hg19|hg38|grch37|grch38|b37|b38", hl)); sfx <- if (length(bs)) paste0(" (", bs, ")") else ""
      out_h <- c(out_h, "Chromosome", paste0("Position", sfx)); out <- c(out, list(sub("^(chr)?([^:]+):.*$", "\\2", v), gsub(",", "", sub("^[^:]+:", "", v))))
      notes <- c(notes, sprintf("The column \"%s\" holds chromosome and position together (for example %s); it was split into the two.", h, v[nzchar(v)][1]))
    } else { out_h <- c(out_h, h); out <- c(out, list(body[[j]])) }
  }
  list(head = out_h, body = as.data.frame(stats::setNames(out, make.unique(out_h)), stringsAsFactors = FALSE, check.names = FALSE), notes = notes)
}

# Round 79: a variant column of the form chr:pos:ref:alt (Neale lab UK Biobank, many pipelines) with no separate chromosome, position or allele
# columns: these are read from it. The effect is for ALT (the last allele), as in those sources; the allele question on the facts step checks it.
.RE_VARID <- "^(chr)?([0-9]{1,2}|X|Y|MT)[:_]([0-9]+)[:_]([ACGT]+)[:_]([ACGT]+)$"
.split_varid <- function(head, body) {
  nh <- sub("^hm(.)", "\\1", .norm_col(head)); if (any(nh %in% c(IMPORT_SYNONYMS$chr, IMPORT_SYNONYMS$pos))) return(NULL)   # positions already there
  for (j in seq_along(head)) { v <- trimws(body[[j]]); v <- v[nzchar(v)]
    if (length(v) && mean(grepl(.RE_VARID, v, perl = TRUE)) >= 0.8 && !any(grepl("^rs[0-9]", v))) return(j) }
  NULL
}
.varid_cols <- function(v) { v <- trimws(v); ok <- grepl(.RE_VARID, v, perl = TRUE)
  f <- function(k) ifelse(ok, sub(.RE_VARID, paste0("\\", k), v, perl = TRUE), "")
  data.frame(CHR = f(2), POS = f(3), REF = f(4), ALT = f(5), stringsAsFactors = FALSE) }

.prepare_excel <- function(path, name, sheet = NULL) {
  if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading Excel files needs the readxl package, which is not in this installation.")
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) stop("The workbook cannot be opened. It is damaged, protected by a password, or not an Excel file. Open it in Excel, save it as .xlsx or CSV, and import that file.", call. = FALSE)); if (!length(sheets)) stop("The workbook has no sheets.")
  if (is.null(sheet) || !(sheet %in% sheets)) {   # the first sheet with a table of at least 4 columns
    sheet <- sheets[1]; for (sh in sheets) { x <- tryCatch(readxl::read_excel(path, sh, col_names = FALSE, col_types = "text", n_max = 30, .name_repair = "minimal"), error = function(e) NULL); if (!is.null(x) && ncol(x) >= 4) { sheet <- sh; break } }
  }
  x <- as.data.frame(readxl::read_excel(path, sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal"), stringsAsFactors = FALSE)
  if (!nrow(x)) stop(sprintf("The sheet \"%s\" is empty.", sheet))
  filled <- rowSums(!is.na(x) & nzchar(trimws(as.matrix(x))))
  numish <- function(r) { v <- trimws(unlist(r)); v <- v[!is.na(v) & nzchar(v)]; if (!length(v)) 0 else mean(!is.na(suppressWarnings(as.numeric(v)))) }
  hr <- which(filled >= 4 & vapply(seq_len(nrow(x)), function(i) numish(x[i, ]) < 0.5, TRUE))[1]   # the heading: 4 or more cells, mostly words
  if (is.na(hr)) stop(sprintf("No heading row with at least 4 columns was found on the sheet \"%s\".", sheet))
  keep_c <- which(!is.na(unlist(x[hr, ])) & nzchar(trimws(unlist(x[hr, ]))))
  body <- x[seq_len(nrow(x)) > hr, keep_c, drop = FALSE]; head <- trimws(unlist(x[hr, keep_c]))
  full <- rowSums(!is.na(body) & nzchar(trimws(as.matrix(body)))) >= max(2, ceiling(length(keep_c) / 2))   # notes and footnotes are dropped
  notes <- c(if (length(sheets) > 1) sprintf("The workbook has %d sheets; read: \"%s\".", length(sheets), sheet),
             if (hr > 1) sprintf("%d line%s above the heading (titles or notes) %s skipped.", hr - 1, if (hr > 2) "s" else "", if (hr > 2) "were" else "was"),
             if (sum(!full)) sprintf("%d row%s with mostly empty cells (notes or footnotes) %s left out.", sum(!full), if (sum(!full) > 1) "s" else "", if (sum(!full) > 1) "were" else "was"))
  body <- body[full, , drop = FALSE]; body[is.na(body)] <- ""
  for (j in seq_along(body)) body[[j]] <- gsub("[\t\r\n]+", " ", body[[j]])
  sc <- .split_combined(head, body); head <- sc$head; body <- sc$body; notes <- c(notes, sc$notes)   # Round 79
  vj <- .split_varid(head, body); if (!is.null(vj)) { body <- cbind(body, .varid_cols(body[[vj]])); head <- c(head, "CHR", "POS", "REF", "ALT")
    notes <- c(notes, varid_note(head, vj)) }
  out <- tempfile("import-", fileext = ".tsv")
  .write_tsv_bytes(rbind(head, as.matrix(body)), out)
  list(path = out, notes = notes, sheets = as.list(sheets), sheet = sheet)
}

.detect_sep <- function(line) { cands <- c("\t", ",", ";", " "); cnt <- vapply(cands, function(s) lengths(regmatches(line, gregexpr(s, line, fixed = TRUE))), 0L); cands[which.max(cnt)] }
.read_tbl <- function(path, ...) { con <- .open_any(path); on.exit(close(con)); utils::read.table(con, ...) }
.open_any <- function(path) if (grepl("\\.b?gz$", path, ignore.case = TRUE)) gzfile(path, "rt") else file(path, "rt")   # Round 79: .bgz (block gzip) reads as gzip

#' The start of a file: separator, headings and the first rows. Refuses formats and layouts that are not supported.
import_read_head <- function(path, name = basename(path), nrows = 8L, sheet = NULL) {
  if (grepl("\\.(zip|vcf)(\\.b?gz)?$", name, ignore.case = TRUE)) stop("This file type is not supported here. Supported: text tables (TSV, CSV, space or semicolon separated, optionally compressed as .gz or .bgz) and Excel workbooks (.xlsx, .xls); GWAS-VCF files have their own import.")
  orig_size <- file.size(path); pr <- import_prepare(path, name, sheet); path <- pr$path   # Round 77: Excel, comment lines, byte-order mark, decimal commas
  con <- .open_any(path); on.exit(close(con))
  lines <- .lines_utf8(readLines(con, n = nrows + 1L, warn = FALSE))
  if (!length(lines)) stop("The file is empty.")
  sep <- .detect_sep(lines[1])
  split <- function(l) .split_line(l, sep)
  cols <- trimws(gsub('^"|"$', "", split(lines[1]))); cols[!nzchar(cols)] <- paste0("column_", seq_along(cols))[!nzchar(cols)]
  if (anyDuplicated(cols)) stop("Two columns have the same heading: ", paste(unique(cols[duplicated(cols)]), collapse = ", "), ".")
  if (length(cols) < 4) stop("The file has fewer than 4 columns. A GWAS summary file needs at least a variant, alleles, an effect and its standard error.")
  nm <- .norm_col(cols)
  if (any(nm %in% c("iid", "fid", "individualid", "sampleid")) || sum(grepl("^(gt|genotype|geno)", nm)) >= 2)
    stop("This looks like individual-level data (one row per person). MR Studio only accepts summary statistics, so nothing was read. Individual-level data stays out of the app by design.")
  rows <- lapply(lines[-1], function(l) { v <- gsub('^"|"$', "", split(l)); length(v) <- length(cols); as.list(setNames(v, cols)) })
  list(name = name, size = orig_size, sep = sep, columns = cols, rows = rows, fingerprint = sort(unique(nm)), path = path, notes = as.list(pr$notes), sheets = pr$sheets, sheet = pr$sheet)
}

#' Round 77: what the file must have, given the answers. The effect and its SE can be given, or derived: the SE from the effect and its P
#' value, or both from a Z score with the sample size and an allele frequency. Positions without rsIDs need a known genome build.
import_missing <- function(mp, facts) {
  has <- function(r) r %in% names(mp); err <- character()
  z <- identical(facts$scale, "z")
  if (!has("snp") && !(has("chr") && has("pos"))) err <- c(err, "Choose the variant ID (rsID) column, or the chromosome and position columns.")
  if (!has("snp") && has("chr") && has("pos") && !(facts$build %||% "unknown") %in% c("37", "38")) err <- c(err, "The file has positions but no rsIDs, so the genome build must be known: choose GRCh37 or GRCh38.")
  if (identical(facts$build, "38") && !(has("chr") && has("pos"))) err <- c(err, "To convert GRCh38 positions to GRCh37, choose the chromosome and position columns.")
  for (r in c("ea", "oa")) if (!has(r)) err <- c(err, sprintf("No column chosen for \"%s\". It is required.", IMPORT_ROLES[[r]]))
  if (z) {
    if (!has("z")) err <- c(err, "The effect size is a Z score: choose the Z score column.")
    if (identical(facts$kind, "binary")) err <- c(err, "Effect sizes cannot be derived from Z scores for a binary trait (they would not be log odds ratios). Please supply the log odds ratios or odds ratios and their standard errors.")
    nn <- suppressWarnings(as.numeric(facts$n %||% NA))
    if (!has("n") && !(length(nn) == 1L && is.finite(nn) && nn > 0)) err <- c(err, "Deriving the effect size from a Z score needs the sample size: choose the sample size column or enter the total sample size.")
    if (!has("eaf") && !identical(facts$eaf_fill, "panel")) err <- c(err, "Deriving the effect size from a Z score needs an allele frequency: choose the frequency column, or take the frequencies from the 1000 Genomes panel.")
  } else {
    if (!has("beta")) err <- c(err, sprintf("No column chosen for \"%s\". It is required (or choose Z score as the effect size).", IMPORT_ROLES[["beta"]]))
    if (!has("se") && !has("p")) err <- c(err, "No standard error column. Choose it, or choose the P value column so that the standard error can be derived from the effect and its P value.")
  }
  if (identical(facts$eaf_fill, "panel")) {
    pop <- toupper(facts$ancestry %||% "")
    if (!pop %in% c("EUR", "EAS", "AFR", "AMR", "SAS")) err <- c(err, "Frequencies from the 1000 Genomes panel need one ancestry (European, East Asian, African, Admixed American or South Asian).")
    else if (!has("snp")) err <- c(err, "Frequencies from the 1000 Genomes panel are matched by rsID, and the file has no rsID column.")
    else if (!.panel_ready(pop)) err <- c(err, sprintf("The 1000 Genomes %s panel is not installed. Install it in Settings (LD reference panel) first.", pop))
  }
  err
}
.panel_ready <- function(pop) isTRUE(tryCatch(all(file.exists(file.path(ld_panel_dir(), paste0(pop, c(".bed", ".bim", ".fam"))))) && { b <- plink_bin(); length(b) == 1L && !is.na(b) && nzchar(b) }, error = function(e) FALSE))

# Round 79: the 1000 Genomes panel (GRCh37) as a reference for rsIDs and positions, read by PLINK (the variant list is about 250 MB per
# ancestry, so it is never loaded into R). Any installed ancestry serves: positions and rsIDs are the same in all of them.
.panel_pop_any <- function(pref = "EUR") { for (p in unique(c(toupper(pref), "EUR", "EAS", "AFR", "AMR", "SAS"))) if (.panel_ready(p)) return(p); NA_character_ }
.panel_bim <- function(snps = NULL, ranges = NULL, pop = .panel_pop_any()) {
  if (is.na(pop)) return(NULL)
  tmp <- tempfile("bim-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  ex <- if (!is.null(snps)) { writeLines(unique(snps[!is.na(snps)]), file.path(tmp, "x.txt")); c("--extract", shQuote(file.path(tmp, "x.txt"))) }
        else { utils::write.table(ranges, file.path(tmp, "r.txt"), sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE); c("--extract", "range", shQuote(file.path(tmp, "r.txt"))) }
  # Round 119 (I-239): a PLINK that failed gave an empty panel (no variant found), silently; it now counts as no panel, like a missing one
  st <- suppressWarnings(system2(plink_bin(), c("--bfile", shQuote(file.path(ld_panel_dir(), pop)), ex, "--make-just-bim", "--threads", "1", "--out", shQuote(file.path(tmp, "o"))), stdout = FALSE, stderr = FALSE))
  if (!identical(as.integer(st), 0L) && !file.exists(file.path(tmp, "o.bim")) && !any(grepl("No variants remaining|0 variants", tryCatch(readLines(file.path(tmp, "o.log"), warn = FALSE), error = function(e) "")))) return(NULL)
  f <- file.path(tmp, "o.bim"); if (!file.exists(f)) return(data.frame(chr = character(), snp = character(), pos = numeric(), a1 = character(), a2 = character()))
  b <- utils::read.table(f, colClasses = c("character", "character", "NULL", "numeric", "character", "character"), col.names = c("chr", "snp", "cm", "pos", "a1", "a2"))
  b$chr <- .chr_norm(b$chr); b
}
#' Round 79: the genome build of a file with rsIDs and positions: where its first rsIDs sit in the panel (GRCh37), directly or after
#' converting the file's positions from GRCh38. NULL when it cannot be told (no panel, no rsIDs or positions, too few matches).
import_build_guess <- function(rows, sug) {
  if (is.null(sug$snp) || is.null(sug$chr) || is.null(sug$pos)) return(NULL)
  g <- function(col) vapply(rows, function(r) as.character(r[[col]] %||% NA), "")
  rs <- g(sug$snp$column); chr <- .chr_norm(g(sug$chr$column)); pos <- suppressWarnings(as.numeric(gsub(",", "", g(sug$pos$column))))
  ok <- grepl("^rs[0-9]+$", rs) & is.finite(pos); if (sum(ok) < 3) return(NULL)
  b <- tryCatch(.panel_bim(snps = rs[ok]), error = function(e) NULL); if (is.null(b) || nrow(b) < 3) return(NULL)
  i <- match(rs[ok], b$snp); k <- !is.na(i); if (sum(k) < 3) return(NULL)
  same37 <- mean(chr[ok][k] == b$chr[i[k]] & pos[ok][k] == b$pos[i[k]])
  l <- liftover_38_to_37(chr[ok][k], pos[ok][k]); same38 <- mean(!is.na(l$pos) & l$chr == b$chr[i[k]] & l$pos == b$pos[i[k]])
  why <- sprintf("Detected: %d of the first rsIDs in the file sit at the same %s positions in the 1000 Genomes panel.", sum(k), "%s")
  if (same37 >= 0.8) return(list(build = "37", why = sprintf(why, "GRCh37"))) else if (same38 >= 0.8) return(list(build = "38", why = sprintf(why, "GRCh38 (converted)")))
  NULL
}
#' Round 79: rsIDs for a file with positions only (GRCh37 after any conversion), from the panel by chromosome, position and alleles
.rsid_from_panel <- function(d) {
  ok <- !is.na(d$chr) & is.finite(d$pos); if (!any(ok)) return(list(snp = rep(NA_character_, nrow(d)), n = 0L))
  ps <- format(d$pos[ok], scientific = FALSE, trim = TRUE)   # PLINK reads 1e+06 as no position
  b <- .panel_bim(ranges = data.frame(chr = d$chr[ok], s = ps, e = ps, l = seq_len(sum(ok))))
  if (is.null(b)) return(NULL)
  kd <- paste(d$chr, format(d$pos, scientific = FALSE, trim = TRUE)); kb <- paste(b$chr, format(b$pos, scientific = FALSE, trim = TRUE))
  al <- function(x, y) paste(pmin(x, y), pmax(x, y)); m <- match(paste(kd, al(toupper(d$ea), toupper(d$oa))), paste(kb, al(b$a1, b$a2)))
  list(snp = b$snp[m], n = sum(!is.na(m)))
}

IMPORT_NA_TOKENS <- c("", "NA", "NAN", ".", "-", "NULL", "NONE", "N/A", "INF", "-INF", "+INF")

#' A-634: importing a text table holds the whole table in memory. Measured: 1.2 GB for 1 million rows, 9.2 GB for 10 million. Without this check
#' a file that is far too large for the computer ended the app without a word. block: it cannot be read here; note: it will be slow.
IMPORT_MEM <- function(rows) 0.3 + 0.9 * max(rows, 0, na.rm = TRUE) / 1e6
import_memory <- function(rows, info = mem_info()) {
  need <- IMPORT_MEM(rows); if (rows < 1e6) return(list(need = need, block = "", note = ""))   # the memory is measured for large files only
  tot <- info$total_gb; av <- info$available_gb; n <- format(rows, big.mark = ",", scientific = FALSE)
  if (isTRUE(is.finite(tot)) && need > 1.25 * tot) return(list(need = need, note = "", block = sprintf("This file has %s rows. Importing it as a text table needs about %.0f GB of memory, and this computer has %.0f GB, so it was not read. Keep only the rows you need (for example the variants with an rsID and a frequency above 1%%), use a GWAS-VCF file if the source offers one, which needs less, or import it on a computer with more memory.", n, need, tot)))
  list(need = need, block = "", note = if (isTRUE(is.finite(av)) && need > av) sprintf("This file has %s rows. Importing it needs about %.1f GB of memory, and about %.1f GB is free now. Close other programs before you save it; otherwise the computer can become very slow.", n, need, av) else "")
}
.import_read <- function(path, sep, columns, mp, max_rows = Inf) {
  ff <- .file_facts(path); if (nzchar(ff$problem)) stop(ff$problem, call. = FALSE)   # Round 132 (A-045)
  mem <- import_memory(ff$lines_any - 1); if (nzchar(mem$block)) stop(mem$block, call. = FALSE)
  use <- columns %in% unlist(mp); if (sep == " ") use[length(use)] <- TRUE   # the last column shows which rows are short (A-050)
  cc <- ifelse(use, "character", "NULL")
  # Round 132 (A-048, A-049): the columns are taken by position, so neither a space in a heading nor a longer row can move them
  rd <- function(quote) tryCatch(withCallingHandlers(.read_tbl(path, header = FALSE, skip = 1L, sep = if (sep == " ") "" else sep, quote = quote, comment.char = "", col.names = columns, colClasses = cc, nrows = if (is.finite(max_rows)) max_rows else -1L, fill = TRUE, stringsAsFactors = FALSE, check.names = FALSE, na.strings = character()),
      warning = function(w) if (grepl("EOF within quoted|incomplete final line", conditionMessage(w))) invokeRestart("muffleWarning")),
    error = function(e) stop(if (grepl("more columns than column names", conditionMessage(e))) "Some rows have more cells than the heading. Give every column a heading, or remove the extra cells, and import the file again." else conditionMessage(e), call. = FALSE))
  d <- rd("\""); n <- (if (sep == " ") ff$lines else ff$lines_any) - 1
  if (nrow(d) < max_rows && nrow(d) != n) {   # Round 132 (A-047): every line with content must have become one row
    if (nrow(d) < n) { con <- .open_any(path); nc <- tryCatch(utils::count.fields(con, sep = if (sep == " ") "" else sep, quote = "", comment.char = ""), finally = close(con))
      if (all(nc == length(columns))) { d <- rd(""); for (j in seq_along(d)) d[[j]] <- gsub('^"|"$', "", d[[j]]) } }   # each line is a complete row, so the quotation marks are ordinary characters
    if (nrow(d) > n) stop(sprintf("Some rows have more cells than the heading (%s in all), so their values would be read as further rows. Correct those rows and import the file again.", format(nrow(d) - n, big.mark = ",")), call. = FALSE)
    if (nrow(d) < n && ff$quotes %% 2 == 1) stop(sprintf("A quotation mark that is opened and never closed hides %s of the %s rows. Remove the stray quotation mark (often in a gene or trait name) and import the file again.", format(n - nrow(d), big.mark = ","), format(n, big.mark = ",")), call. = FALSE)
    if (nrow(d) < n) attr(d, "lines_note") <- sprintf("The file has %s lines but %s rows, because some quoted cells span several lines. If no cell should do so, look for a stray quotation mark.", format(n, big.mark = ","), format(nrow(d), big.mark = ","))
  }
  ln <- attr(d, "lines_note"); names(d) <- columns[use]
  if (sep == " ") { sh <- !nzchar(d[[ncol(d)]]); if (any(sh)) { d <- d[!sh, , drop = FALSE]
    ln <- c(ln, sprintf("Rows with fewer cells than the heading were left out (%s in all): in a file separated by spaces an empty cell cannot be seen, so their values could be in the wrong column.", format(sum(sh), big.mark = ","))) } }
  d <- d[, columns[use] %in% unlist(mp), drop = FALSE]; rn <- setNames(names(mp), unlist(mp)); names(d) <- unname(rn[names(d)]); rownames(d) <- NULL; attr(d, "lines_note") <- ln; if (nzchar(mem$note)) attr(d, "memory_note") <- mem$note; d
}

#' Round 77: every change made to the values, in order, each counted (shown on the check step and kept in the recipe). The same function
#' runs for the check and for the save, so what the user approves is what is saved.
.import_transform <- function(d, facts, final = FALSE, ds_dir = NULL) {
  ch <- character(); warn <- character(); err <- character(); fm <- function(x) format(x, big.mark = ","); vv <- function(x) paste(fm(x), if (x == 1) "variant" else "variants")
  # Round 79: rows of other tests (PLINK 2 and REGENIE write covariate rows such as AGE or SEX next to ADD)
  if ("test" %in% names(d)) { tt <- toupper(trimws(d$test)); add <- tt %in% c("ADD", "ADDITIVE")
    if (any(add) && !all(add)) { ch <- c(ch, sprintf("%s rows of other tests (%s) left out; the additive test (ADD) is kept.", fm(sum(!add)), paste(utils::head(unique(tt[!add]), 4), collapse = ", "))); d <- d[add, , drop = FALSE] }
    d$test <- NULL }
  for (r in intersect(c("eaf", "beta", "se", "p", "n", "pos", "z", "ci_lower", "ci_upper", "ncase", "ncontrol"), names(d))) {
    raw <- trimws(d[[r]]); if (r %in% c("n", "pos", "ncase", "ncontrol")) { th <- grepl("^[1-9][0-9]{0,2}(,[0-9]{3})+$", raw); if (any(th)) { raw[th] <- gsub(",", "", raw[th], fixed = TRUE)   # Round 132 (A-046)
      ch <- c(ch, sprintf("Thousands separators removed from \"%s\" (for example 100,000).", IMPORT_ROLES[[r]])) } }
    tok <- toupper(raw) %in% IMPORT_NA_TOKENS; v <- .num_parse(raw)   # Round 79: typeset numbers (1.2 x 10-8)
    bad <- sum(is.na(v) & !tok); if (bad) warn <- c(warn, sprintf("%s in \"%s\" %s and will be dropped.", if (bad == 1) "1 value" else paste(fm(bad), "values"), IMPORT_ROLES[[r]], if (bad == 1) "is not a number" else "are not numbers"))
    v[!is.finite(v)] <- NA_real_
    # Round 136 (A-467): 8E-365 is too small for a number of this computer and became 0; its logarithm is taken from the text, so the variant keeps a standard error
    if (identical(r, "p")) { m0 <- regmatches(tx <- .ascii_typeset(raw), regexec("^([0-9]*[.]?[0-9]+)\\s*(?:[eE]|[xX*]\\s*10\\s*\\^?)\\s*-([0-9]{1,6})$", tx, perl = TRUE)); k0 <- which(v %in% 0 & lengths(m0) == 3L)
      if (length(k0)) { d$.ln_p <- NA_real_; d$.ln_p[k0] <- vapply(m0[k0], function(x) log(as.numeric(x[2])) - as.numeric(x[3]) * log(10), 0); d$.ln_p[!is.finite(d$.ln_p)] <- NA_real_ } }
    d[[r]] <- v
  }
  # Round 79: a cell with several rsIDs (FinnGen rsids "rs1,rs2") keeps the first one
  if ("snp" %in% names(d)) { d$snp <- sub("^RS([0-9]+)", "rs\\1", trimws(d$snp)); ml <- grepl("[,;]", d$snp); if (any(ml)) { d$snp[ml] <- sub("\\s*[,;].*$", "", d$snp[ml]); ch <- c(ch, sprintf("%s listed several variant IDs; the first one was kept.", if (sum(ml) == 1) "1 cell" else paste(fm(sum(ml)), "cells"))) }
    d$snp[d$snp %in% c(".", "", "NA")] <- NA_character_ }
  if ("oa_alt" %in% names(d)) {   # Round 79: PLINK 2: where A1 is REF, the other allele is ALT
    sw <- toupper(trimws(d$ea)) == toupper(trimws(d$oa)); d$oa[sw] <- d$oa_alt[sw]; d$oa_alt <- NULL
    if (any(sw)) ch <- c(ch, sprintf("For %s where the effect allele A1 is the REF allele, the other allele is ALT (PLINK 2).", vv(sum(sw)))) }
  # Round 79: a "beta" column that holds odds ratios (all positive, centred on 1) would give wrong results without the right answer
  if ("beta" %in% names(d) && identical(facts$scale %||% "beta", "beta")) { b <- d$beta[is.finite(d$beta)]
    if (length(b) >= 5 && all(b > 0) && stats::median(b) > 0.7 && stats::median(b) < 1.4) warn <- c(warn, "Every effect size is positive and close to 1, as odds ratios are. If the column holds odds ratios, choose Odds ratio under \"Effect size is\"; otherwise the results will be wrong.") }
  if ("chr" %in% names(d)) { c0 <- d$chr; d$chr <- .chr_norm(d$chr); nch <- sum(c0 != d$chr, na.rm = TRUE); if (nch) ch <- c(ch, sprintf("Chromosome names written in one form (1 to 22, X, Y, MT) in %s rows (for example chr1 or 23).", fm(nch))) }
  # P values: -log10(P) is converted; the log P is kept so that very small P values (which round to 0) still give a standard error
  lp <- NULL
  if ("p" %in% names(d)) {
    if (identical(facts$p_scale, "mlog10")) {
      neg <- sum(d$p < 0, na.rm = TRUE); if (neg) err <- c(err, if (neg == sum(!is.na(d$p)) || all(d$p <= 0, na.rm = TRUE)) "The values of the P value column are negative, so it holds log10(P), not -log10(P). Change their sign in the file, then import it again." else sprintf("%s in the -log10(P) column %s negative, so it is not -log10(P). Choose \"P value\" for that column instead.", if (neg == 1) "1 value" else paste(fm(neg), "values"), if (neg == 1) "is" else "are")); if (neg) d$p[d$p < 0] <- NA_real_
      lp <- -d$p * log(10); d$p <- 10^(-d$p); ch <- c(ch, "P values converted from -log10(P).")
    } else {
      bp <- sum(d$p < 0 | d$p > 1, na.rm = TRUE)
      if (bp) { if (mean(d$p > 1, na.rm = TRUE) > 0.01) err <- c(err, sprintf("%s above 1. If this column holds -log10(P), choose \"-log10(P)\" for the P value column.", if (bp == 1) "1 P value is" else paste(fm(bp), "P values are"))) else warn <- c(warn, sprintf("%s outside 0 to 1.", if (bp == 1) "1 P value is" else paste(fm(bp), "P values are"))) }
      lp <- log(d$p); if (".ln_p" %in% names(d)) { k0 <- !is.na(d$.ln_p); lp[k0] <- d$.ln_p[k0] }
    }
  }
  # Round 79: SE from a 95% confidence interval: (upper - lower) / (2 × 1.96), on the log scale for odds ratios
  if (all(c("ci_lower", "ci_upper") %in% names(d)) && "beta" %in% names(d)) {
    if (!("se" %in% names(d))) d$se <- NA_real_
    zc <- stats::qnorm(0.975); orl <- identical(facts$scale, "or")
    sec <- if (orl) suppressWarnings((log(d$ci_upper) - log(d$ci_lower)) / (2 * zc)) else (d$ci_upper - d$ci_lower) / (2 * zc)
    fill <- is.na(d$se) & is.finite(sec) & sec > 0; d$se[fill] <- sec[fill]
    if (any(fill)) ch <- c(ch, sprintf("Standard errors derived from the 95%% confidence interval for %s (%s).", vv(sum(fill)), if (orl) "log(upper / lower) / (2 \u00d7 1.96)" else "(upper - lower) / (2 \u00d7 1.96)"))
    d$ci_lower <- NULL; d$ci_upper <- NULL }
  if (identical(facts$scale, "or") && "beta" %in% names(d)) {
    if (any(d$beta <= 0, na.rm = TRUE)) err <- c(err, "Odds ratios must be positive, but zero or negative values were found. If the column holds log odds ratios, choose \"Beta or log odds\" instead.")
    else { d$beta <- log(d$beta); ch <- c(ch, "Odds ratios converted to log odds ratios.") }
  }
  # GRCh38 to GRCh37 (MR Studio works on GRCh37)
  if (identical(facts$build, "38") && all(c("chr", "pos") %in% names(d))) {
    m <- liftover_38_to_37(d$chr, d$pos); why <- table(m$why[is.na(m$pos)])
    rev <- !is.na(m$strand) & m$strand == "-"
    d$chr <- m$chr; d$pos <- m$pos
    if (any(rev)) { d$ea[rev] <- .complement(d$ea[rev]); d$oa[rev] <- .complement(d$oa[rev]) }
    ch <- c(ch, sprintf("Positions converted from GRCh38 to GRCh37 for %s (Ensembl chain file)%s.", vv(sum(!is.na(m$pos))), if (any(rev)) sprintf("; %s on reverse-strand blocks got complemented alleles", fm(sum(rev))) else ""))
    if (length(why)) warn <- c(warn, sprintf("%s could not be converted to GRCh37 and will be dropped (%s).", vv(sum(why)), paste(sprintf("%s: %s", names(why), fm(as.integer(why))), collapse = "; ")))
  }
  d$ea <- toupper(trimws(d$ea)); d$oa <- toupper(trimws(d$oa))
  # Round 132 (A-051): single rows that no analysis can use are left out here with their number; one of them used to block the whole dataset later
  d$.ln_p <- NULL   # Round 136 (A-467)
  if ("snp" %in% names(d)) { nid <- is.na(d$snp); if (any(nid) && !all(nid)) { d <- d[!nid, , drop = FALSE]; if (!is.null(lp)) lp <- lp[!nid]; warn <- c(warn, sprintf("%s rows have no variant ID and will be dropped.", fm(sum(nid)))) } }
  same <- !is.na(d$ea) & d$ea == d$oa & grepl("^[ACGT]$", d$ea); if (any(same) && mean(same) <= 0.5) { d <- d[!same, , drop = FALSE]; if (!is.null(lp)) lp <- lp[!same]; warn <- c(warn, sprintf("%s with the same effect and other allele will be dropped.", vv(sum(same)))) }
  if ("n" %in% names(d)) { nz <- is.finite(d$n) & d$n <= 0; if (any(nz)) { d$n[nz] <- NA_real_; warn <- c(warn, sprintf("%s with a sample size of 0 or less; their sample size is treated as missing.", vv(sum(nz)))) } }
  if (identical(facts$ea_ok, "swap")) { tmp <- d$ea; d$ea <- d$oa; d$oa <- tmp }
  # Round 128 (A-013): eaf_side says which of the two allele columns the frequency is for; it is turned when that is not the effect allele
  if ("eaf" %in% names(d) && identical(facts$frq, "eaf") && !identical(facts$eaf_fill, "panel") && identical(facts$eaf_side, if (identical(facts$ea_ok, "swap")) "ea" else "oa")) {
    d$eaf <- 1 - d$eaf; ch <- c(ch, sprintf("Allele frequencies turned to those of the effect allele (1 - frequency) for %s, because the column gives the frequency of the other allele.", vv(sum(!is.na(d$eaf))))) }
  # Z scores to effect and SE: b = z / sqrt(2 f (1 - f) (n + z^2)), se = 1 / sqrt(2 f (1 - f) (n + z^2)) (Zhu et al. 2016), per SD of the trait.
  # 2 f (1 - f) is the same for either allele, so a minor allele frequency serves as well.
  if (identical(facts$scale, "z") && "z" %in% names(d)) {
    nv <- if ("n" %in% names(d)) d$n else rep(suppressWarnings(as.numeric(facts$n)), nrow(d))
    f <- if ("eaf" %in% names(d) && !identical(facts$frq, "none")) d$eaf else rep(NA_real_, nrow(d))
    if (all(is.na(f)) && !final) ch <- c(ch, "Effect sizes and standard errors will be derived from the Z scores once the frequencies are taken from the 1000 Genomes panel (when saving).")
    else {
      den <- sqrt(2 * f * (1 - f) * (nv + d$z^2)); okz <- is.finite(den) & den > 0
      d$beta <- ifelse(okz, d$z / den, NA_real_); d$se <- ifelse(okz, 1 / den, NA_real_)
      ch <- c(ch, sprintf("Effect sizes and standard errors derived from the Z scores, the sample size and the allele frequency for %s (Zhu et al. 2016; per standard deviation of the trait).", vv(sum(okz))))
      if (sum(!okz)) warn <- c(warn, sprintf("%s without a usable Z score, sample size or frequency will be dropped.", vv(sum(!okz))))
    }
  }
  # SE from the effect and its P value: se = |b| / z, with z the normal quantile of P / 2 (Altman and Bland 2011)
  sem <- if ("se" %in% names(d)) is.na(d$se) else rep(TRUE, nrow(d))   # Round 79: also rows whose SE is missing, not only a missing column
  if (any(sem) && "beta" %in% names(d) && !is.null(lp) && !identical(facts$scale, "z")) {
    zz <- stats::qnorm(lp - log(2), lower.tail = FALSE, log.p = TRUE); se <- abs(d$beta) / zz
    if (!("se" %in% names(d))) d$se <- NA_real_
    oks <- sem & is.finite(se) & se > 0; d$se[oks] <- se[oks]; left <- sem & !oks
    if (any(oks)) ch <- c(ch, sprintf("Standard errors derived from the effect and its P value for %s (Altman and Bland 2011). The P values must be two-sided and from the same test as the effect; rounded P values give approximate standard errors.", vv(sum(oks))))
    p0 <- left & is.infinite(lp) & lp < 0; left <- left & !p0   # Round 134 (A-200): the strongest variants were dropped with a reason that is not true of them
    if (sum(p0)) warn <- c(warn, sprintf("%s with P = 0 will be dropped. Such a P value was too small for the file, so these are the strongest signals of the GWAS, and no standard error can be derived from them. Use a file with standard errors, or with -log10(P).", vv(sum(p0))))
    if (sum(left)) warn <- c(warn, sprintf("%s with an effect of 0, a P value of 1 or no P value will be dropped (no standard error can be derived).", vv(sum(left))))
  }
  list(d = d, changes = ch, warnings = warn, errors = err)
}

#' Read the mapped columns completely and report what is wrong. errors block the import; warnings are passed on to the user.
#' Round 116 (I-21): values that cannot be right in a summary statistics table. block: the table must not be used; review: shown and
#' reported. Used for imports and for every OpenGWAS download or lookup before it is saved. P outside 0 to 1, frequencies outside 0 to
#' 1, a binary trait whose effects look like odds ratios (all positive around 1), and effects whose z = beta / SE disagrees with the
# ---- Round 116 (I-23): one validator for every dataset, whatever its source ----------------------------------------------------
# Used for imported files, OpenGWAS downloads and lookups, complete GWAS, the joint sets and the simulated traits, at the Check step
# before every run (the result of a dataset is cached next to it and recomputed when its data file changes). Levels: BLOCK (the
# run cannot start), REVIEW (reported as a limitation), INFO (reported). Each row says what was found, why it matters and what to do.
VALID_COLS <- c("level", "code", "what", "found", "action")
.vrow <- function(level, code, what, found, action = "") data.frame(level = level, code = code, what = what, found = found, action = action, stringsAsFactors = FALSE)
#' Round 136 (A-537): one standard error for every variant is no wrong column when it agrees with the P values (or, without them, gives z values of
#' a usual size): a published table can round all its standard errors to the same value, and such a file could never be analysed.
.se_const_ok <- function(d) { f <- function(k) if (k %in% names(d)) suppressWarnings(as.numeric(d[[k]])) else rep(NA_real_, nrow(d)); b <- f("beta"); s <- f("se"); p <- f("p"); z <- abs(b / s)
  ok <- is.finite(z) & is.finite(p) & p > 1e-300 & p < 1; if (sum(ok) >= 3L) { zp <- stats::qnorm(p[ok] / 2, lower.tail = FALSE); return(stats::median(abs(z[ok] - zp) / pmax(zp, 1)) < 0.25) }
  z <- z[is.finite(z)]; length(z) > 0L && stats::median(z) >= 1 && stats::median(z) < 100 }
dataset_validate <- function(d, facts = list(), label = "", ogw = FALSE) {
  out <- list(); add <- function(...) out[[length(out) + 1L]] <<- .vrow(...); fm <- function(x) format(x, big.mark = ",", scientific = FALSE)
  binary <- identical(facts$kind, "binary") || identical(facts$scale, "log_or")
  if (!is.data.frame(d) || !nrow(d)) { add("BLOCK", "A2", "Empty table", "The dataset has no rows.", "Import or download it again."); return(do.call(rbind, out)) }
  need <- c("ea", "oa", "beta", "se"); miss <- setdiff(need, names(d)); if (!("snp" %in% names(d)) && !all(c("chr", "pos") %in% names(d))) miss <- c(miss, "variant ID (rsID or chromosome and position)")
  if (length(miss)) add("BLOCK", "A1", "Required columns", sprintf("Missing: %s.", paste(miss, collapse = ", ")), "Map the columns again when importing.")
  num <- function(k) if (k %in% names(d)) suppressWarnings(as.numeric(d[[k]])) else NULL
  b <- num("beta"); se <- num("se"); n <- num("n"); f <- num("eaf")
  for (k in intersect(c("beta", "se"), names(d))) { x <- num(k); if (all(!is.finite(x))) add("BLOCK", "A1", "Required columns", sprintf("The %s column has no numbers.", k), "Map the right column.")
    else if (length(unique(x[is.finite(x)])) == 1L && sum(is.finite(x)) > 10) { if (k == "se" && .se_const_ok(d)) add("REVIEW", "A2", "Constant column", sprintf("Every standard error is %s. It fits the effects, so the column is probably right and the values were rounded in the source.", format(x[is.finite(x)][1])), "Use the values with all their decimals when the source gives them: rounded standard errors change the weights and the intervals.")
      else add("BLOCK", "A2", "Constant column", sprintf("Every %s value is %s.", k, format(x[is.finite(x)][1])), "Map the right column.") } }
  if ("chr" %in% names(d)) { ch <- sub("^chr", "", toupper(as.character(d$chr))); bad <- sum(!(ch %in% c(as.character(1:22), "X", "Y", "MT", "M", "23", "24", "25", "26")) & !is.na(d$chr))
    if (bad) add("REVIEW", "A3", "Chromosome names", sprintf("%s variants have a chromosome that is not 1 to 22, X, Y or MT.", fm(bad)), "Check the chromosome column.") }
  if ("snp" %in% names(d)) { rs <- mean(grepl("^rs[0-9]+$", as.character(d$snp)))
    if (rs < 0.5) add("INFO", "A3", "Variant IDs", sprintf("%.0f%% of the variant IDs are rsIDs.", 100 * rs), "Clumping on this computer and proxies need rsIDs.")
    dup <- sum(duplicated(d$snp) & !is.na(d$snp)); if (dup) add("REVIEW", "A4", "Repeated variants", sprintf("%s (multi-allelic or repeated rows); the first row of each is used.", if (dup == 1) "1 row repeats a variant ID" else paste(fm(dup), "rows repeat a variant ID")), "Check the file if this is unexpected.") }
  if (all(c("ea", "oa") %in% names(d))) { ea <- toupper(as.character(d$ea)); oa <- toupper(as.character(d$oa))
    indel <- sum(!(grepl("^[ACGT]$", ea) & grepl("^[ACGT]$", oa))); same <- sum(ea == oa, na.rm = TRUE); pal <- sum(paste0(ea, oa) %in% c("AT", "TA", "CG", "GC"))
    if (same) add("BLOCK", "A5", "Alleles", sprintf("%s variants have the same effect and other allele.", fm(same)), "Map the two allele columns again.")
    if (indel) add("INFO", "A5", "Alleles", if (indel == 1) "1 variant is not a single-letter SNP (insertion, deletion); it is left out of harmonisation." else sprintf("%s variants are not single-letter SNPs (insertions, deletions); they are left out of harmonisation.", fm(indel)))
    if (pal) {   # Round 119 (I-126b): whether the frequencies needed to align them are there, and what harmonisation will do with them
      pi <- paste0(ea, oa) %in% c("AT", "TA", "CG", "GC"); fq <- if ("eaf" %in% names(d)) suppressWarnings(as.numeric(d$eaf[pi])) else numeric(0); nf <- sum(is.finite(fq) & fq > 0 & fq < 1)
      add("INFO", "A5", "Palindromic variants", paste0(sprintf("%s A/T or C/G variants. ", fm(pal)),
        if (nf == pal) "Allele frequencies are present for all of them, so harmonisation aligns each by frequency and drops only those too close to 0.5 to tell the strand (minor allele frequency above 0.42)."
        else if (nf == 0) "This dataset has no allele frequencies for them, so harmonisation (action 2) drops any that are instruments; the other dataset's frequencies cannot be used for this."
        else sprintf("Allele frequencies are present for %s of them; harmonisation aligns those by frequency (dropping those too close to 0.5) and drops the rest when they are instruments.", fm(nf)),
        " What happened to the instruments of each pair is shown on the Check step (What happened to the variants)."))
    } }
  # Round 134 (A-248): a file that the analyst declared to hold independent variants is not clumped, so variants close together and the special regions are named
  if (identical(facts$independent, "yes") && !identical(facts$role, "outcome") && all(c("chr", "pos") %in% names(d))) { h <- .chr_num(d$chr); q <- suppressWarnings(as.numeric(d$pos)); o <- order(h, q); o <- o[is.finite(h[o]) & is.finite(q[o])]
    if (length(o) > 1L) { g <- diff(h[o]) == 0 & diff(q[o]) < 1e6; nr <- length(unique(c(o[-1][g], o[-length(o)][g]))); if (nr) add("REVIEW", "D14", "Variants close together", if (ogw) sprintf("%s of the %s downloaded instruments lie within 1 Mb of another one.", fm(nr), fm(length(o))) else sprintf("The file was declared to hold independent variants, but %s of its %s variants lie within 1 Mb of another one.", fm(nr), fm(length(o))),
      paste("Correlated variants count one signal several times, and the intervals become too narrow.", if (ogw) "A list of chosen SNPs is not clumped, and a clumping window below 1,000 kb keeps such variants; download the instruments again with the usual window if you are not sure." else "Check how the file was clumped. If you are not sure, import the file again and let MR Studio clump it.")) }
    k <- sum(h %in% 6 & q >= 28.5e6 & q <= 33.5e6, na.rm = TRUE); if (k) add("REVIEW", "D15", "MHC region", sprintf("%s variant%s in the MHC region.", fm(k), if (k == 1L) " lies" else "s lie"), MHC_TXT)
    k <- sum(h %in% 23); if (k) add("INFO", "D16", "Chromosome X", sprintf("%s variant%s on chromosome X.", fm(k), if (k == 1L) " lies" else "s lie"), CHRX_TXT) }
  vc <- values_check(d, binary)
  for (x in vc$block) add("BLOCK", "B11", "Impossible or inconsistent values", x, "Choose another copy of this GWAS or fix the columns.")
  for (x in vc$review) add("REVIEW", "B11", "Effect, SE and P agreement", x, "Check the columns; a few disagreements can come from rounding.")
  if (!is.null(se)) { bad <- sum(!is.finite(se) | se <= 0); if (bad) add(if (bad > 0.01 * length(se)) "BLOCK" else "REVIEW", "B7", "Standard errors", sprintf("%s standard errors are missing, zero or negative.", fm(bad)), "Those variants cannot be used.") }
  if (!is.null(b) && binary) { big <- sum(abs(b) > 5, na.rm = TRUE); if (big) add("REVIEW", "B8", "Very large log odds ratios", sprintf("%s variants have |log OR| above 5 (odds ratio above 148).", fm(big)), "Check that the effects are log odds ratios.") }
  # Round 119 (I-291): a binary GWAS whose effects are on the 0/1 scale (a linear model such as BOLT-LMM in UK Biobank), not log odds.
  # SE x sqrt(2 f (1 - f) N) is about 1 / sqrt(k (1 - k)) for log odds ratios and sqrt(k (1 - k)) on the 0/1 scale (k: share of cases),
  # so it is above 1 for log odds ratios and below 1 on the 0/1 scale whatever k is
  kc <- suppressWarnings(as.numeric(facts$ncase %||% NA)[1]); kn <- suppressWarnings(as.numeric(facts$ncontrol %||% NA)[1]); has_k <- isTRUE(kc > 0 && kn > 0)
  if (!is.null(se) && !is.null(f) && binary && is.null(facts$scale_conv) && (has_k || !is.null(n))) {
    nn <- if (is.null(n)) rep(kc + kn, length(se)) else ifelse(is.finite(n) & n > 0, n, if (has_k) kc + kn else NA_real_)
    ok <- is.finite(se) & se > 0 & is.finite(f) & f > 0.01 & f < 0.99 & is.finite(nn) & nn > 0
    if (sum(ok) >= 5) { s <- stats::median(se[ok] * sqrt(2 * f[ok] * (1 - f[ok]) * nn[ok]))
      # Round 119 (I-291, option 3): the scale is told apart without the counts (at least 2 for log odds ratios, at most 0.5 on the 0/1
      # scale); converting needs k, so without the counts the row says why the conversion is not offered
      if (s < 1 && has_k) { k <- kc / (kc + kn)
        add("REVIEW", "B10", "Effects on the 0/1 scale", sprintf("With %s cases and %s controls, log odds ratios would give SE x sqrt(2 f (1 - f) N) near %s; this dataset gives %s, as effects on the 0/1 (linear) scale do, for example from BOLT-LMM in UK Biobank. Read as log odds ratios, its odds ratios are far too close to 1.", fm(kc), fm(kn), format(signif(1 / sqrt(k * (1 - k)), 2)), format(signif(s, 2))),
          sprintf("Convert it to log odds ratios with Convert to log odds ratios (log OR = beta / (k (1 - k)), SE = se / (k (1 - k)), k = %s; Lloyd-Jones et al. 2018, PMID 29429966), or use a GWAS that reports log odds ratios. Report the scale.", format(signif(k, 3)))) }
      else if (s < 1) add("REVIEW", "B10", "Effects on the 0/1 scale", sprintf("This dataset gives SE x sqrt(2 f (1 - f) N) = %s; log odds ratios give at least 2 and effects on the 0/1 (linear) scale at most 0.5 (for example from BOLT-LMM in UK Biobank). Read as log odds ratios, its odds ratios are far too close to 1.", format(signif(s, 2))),
          "Unless OpenGWAS or the file records the numbers of cases and controls, k (the share of cases) is unknown. Enter both counts with their source under Scale of binary effects on the Check step to convert, or use a GWAS that reports log odds ratios.") } }
  if (!is.null(facts$scale_conv)) { cv <- facts$scale_conv
    add("INFO", "B10", "Converted to log odds ratios", sprintf("The effects and standard errors were on the 0/1 (linear) scale and were converted on %s: log OR = beta / (k (1 - k)), SE = se / (k (1 - k)), with k = %s (%s cases, %s controls; Lloyd-Jones et al. 2018, PMID 29429966). The conversion is an approximation, best when k is small and the effects are modest.", cv$date %||% "", format(signif(as.numeric(cv$k), 3)), fm(as.numeric(cv$ncase)), fm(as.numeric(cv$ncontrol))),
      "Undo conversion restores the original values; pairs run since then are marked until they are run again.") }
  if (is.null(f) || all(!is.finite(f))) add("INFO", "B9", "Allele frequencies", "The dataset has no effect allele frequencies.", "Palindromic variants cannot be aligned by frequency, and R2 and power use the panel or are not available.")
  else { mf <- sum(!is.finite(f)); if (mf) add("INFO", "B9", "Allele frequencies", sprintf("%s variants have no allele frequency.", fm(mf))) }
  if (!is.null(n)) { bad <- sum(is.finite(n) & n <= 0); if (bad) add("BLOCK", "B10", "Sample size", sprintf("%s variants have a sample size of 0 or less.", fm(bad)), "Map the right column or give the total sample size.")
    ok <- n[is.finite(n) & n > 0]; if (length(ok) > 10 && stats::quantile(ok, 0.95) > 2 * stats::quantile(ok, 0.05)) add("REVIEW", "B10", "Sample size per variant", sprintf("N per variant ranges from %s to %s (median %s).", fm(round(min(ok))), fm(round(max(ok))), fm(round(stats::median(ok)))), "Variants measured in fewer people have weaker associations; methods that use N per variant take this into account.")
    if (!is.null(se) && !is.null(f) && !binary) { k <- is.finite(se) & se > 0 & is.finite(f) & f > 0.01 & f < 0.99 & is.finite(n) & n > 0
      # Round 123 (I-506): datasets in SD units give 0.94 to 1.25 here, UK Biobank answer scales recorded as SD 0.67 to 0.75 (body size, coffee, insomnia); 20 variants are enough for the unit. Lean mass (ukb-a-266) is per SD but gives 0.63, because sex explains most of it (I-509)
      if (sum(k) >= 20) { sdy <- se[k] * sqrt(2 * f[k] * (1 - f[k]) * n[k]); md <- stats::median(sdy); spread <- stats::IQR(sdy) / md
        if (spread > 0.5) { if (sum(k) > 50) add("REVIEW", "C13", "One unit across variants", sprintf("The trait standard deviation implied by SE, frequency and N varies a lot between variants (median %.2f, interquartile range %.0f%% of it).", md, 100 * spread), "The effects may not all be on one scale; check the source.") }
        else if (grepl("sd|standard deviation", tolower(facts[["unit"]] %||% "")) && (md < 0.8 || md > 1.3)) add("REVIEW", "C13", "Per SD units", sprintf("The recorded unit is SD, but SE, frequency and N imply a trait standard deviation of %s, not near 1.", .sd_num(md)),
          paste0(if (md < 0.8) "There are two common reasons. The effects may be per SD of a trait of which covariates such as sex and age explain a large part, for example lean mass: then per SD is right. Or they may be per another unit, for example one category of an answer scale (common in UK Biobank)."
            else "The effects may be per another unit.", " Check the source paper before you write that the estimate is per SD. The numbers are not changed."))
        # Round 122 (I-435): the other way round. ieu-a-1239 is recorded in "years", but its effects are per SD (implied SD 1.05; one SD is about 4.2 years)
        else if (spread <= 0.2 && md > 0.9 && md < 1.1 && nzchar(facts[["unit"]] %||% "") && !grepl("sd|standard dev|std|z.?score|log|odds|inverse.normal|rank|^na$", tolower(facts[["unit"]])))
          add("REVIEW", "C13", "Unit of the effects", sprintf("The recorded unit is %s, but SE, frequency and N imply a trait standard deviation of %s, so the effects may be per SD.", facts[["unit"]], .sd_num(md)), "Check the unit in the source paper before you write that the estimate is per that unit. The numbers are not changed.")
        # Round 123 (I-508): ieu-b-5118 (adult body size, three categories) is recorded in kg/m^2 with an implied SD of 0.65; body mass index in kg/m^2 has an SD of 4 to 5
        else if (spread <= 0.5 && md < 2 && grepl("^kg ?/ ?m(\\^?2|\u00b2)", trimws(tolower(facts[["unit"]] %||% ""))))
          add("REVIEW", "C13", "Unit of the effects", sprintf("The recorded unit is %s, but SE, frequency and N imply a trait standard deviation of %s; body mass index in kg/m^2 has a standard deviation of about 4 to 5.", facts[["unit"]], .sd_num(md)),
            "The effects may be per another unit, for example one category of body size. Check the source paper before you write that the estimate is per kg/m^2. The numbers are not changed.") } } }
  if (!nzchar(facts[["unit"]] %||% "") && !binary) add("INFO", "C12", "Units", "The unit of the effects is not recorded.", "Estimates are reported per unit of the exposure as stored.")
  r <- do.call(rbind, out); if (is.null(r)) r <- data.frame(level = character(), code = character(), what = character(), found = character(), action = character(), stringsAsFactors = FALSE)
  if (nzchar(label) && nrow(r)) r$dataset <- label; r
}
# values_check() is in fullgwas_core.R, which the background GWAS-VCF job loads on its own (Round 133, A-055)
import_validate <- function(path, sep, columns, mapping, facts, max_rows = 5e6) {
  facts <- tryCatch(import_unit_fact(facts), error = function(e) facts)   # Round 118 (I-65): the chosen unit, for the C12 and C13 checks
  err <- character(); warn <- character(); mp <- mapping[nzchar(unlist(mapping))]
  err <- c(err, import_missing(mp, facts))
  if (!all(unlist(mp) %in% columns)) err <- c(err, "A chosen column is not in the file.")
  if (anyDuplicated(unlist(mp))) err <- c(err, "The same column is used for two different roles.")
  if (length(err)) return(list(ok = FALSE, errors = err, warnings = warn, changes = list(), stats = list()))
  d <- .import_read(path, sep, columns, mp, max_rows); nr <- nrow(d); warn <- c(warn, attr(d, "lines_note"), attr(d, "memory_note"))
  num <- function(x) suppressWarnings(as.numeric(x))
  tr <- .import_transform(d, facts); d <- tr$d; err <- c(err, tr$errors); warn <- c(warn, tr$warnings)
  if (nr >= max_rows) warn <- c(warn, sprintf("This check looked at the first %s rows only; saving reads the whole file.", format(max_rows, big.mark = ",", scientific = FALSE)))   # Round 99: the whole file is saved
  if ("se" %in% names(d)) { bad_se <- sum(d$se <= 0 | is.na(d$se)); if (bad_se) warn <- c(warn, sprintf("%s variants have a missing or non-positive standard error and will be dropped.", format(bad_se, big.mark = ","))) }
  ok_al <- grepl("^[ACGT]$", toupper(d$ea)) & grepl("^[ACGT]$", toupper(d$oa)); nin <- sum(!ok_al)
  if (nin) warn <- c(warn, sprintf("%s single-letter SNP%s (for example insertions or deletions) and will be dropped.", if (nin == 1) "1 variant is not a" else paste(format(nin, big.mark = ","), "variants are not"), if (nin == 1) "" else "s"))
  if (mean(!ok_al) > 0.5) err <- c(err, "More than half of the rows do not have single-letter alleles in the chosen allele columns. Check that the effect allele and other allele columns are not swapped with another column.")
  pal <- sum(ok_al & ((toupper(d$ea) == "A" & toupper(d$oa) == "T") | (toupper(d$ea) == "T" & toupper(d$oa) == "A") | (toupper(d$ea) == "C" & toupper(d$oa) == "G") | (toupper(d$ea) == "G" & toupper(d$oa) == "C")))
  key <- if ("snp" %in% names(d)) d$snp else paste(d$chr, d$pos, d$ea, d$oa); dup <- sum(duplicated(key)); if (dup) warn <- c(warn, sprintf("%s a variant. The first usable row of each is kept, or another one when only that one has the alleles of the instrument.", if (dup == 1) "1 row repeats" else paste(format(dup, big.mark = ","), "rows repeat")))
  if ("eaf" %in% names(d)) {
    f <- d$eaf[!is.na(d$eaf)]
    if (length(f) && any(f < 0 | f > 1)) err <- c(err, "Frequencies outside 0 to 1 were found in the frequency column.")
    if (length(f) > 100 && max(f) <= 0.5 + 1e-9 && identical(facts$frq, "eaf")) warn <- c(warn, "All frequencies are 0.5 or less, which suggests a minor allele frequency, but you said it is the effect allele frequency. A minor allele frequency cannot be used as effect allele frequency. Please check.")
    if (identical(facts$frq, "maf")) warn <- c(warn, "You said the frequency column is a minor allele frequency. It will not be used as an effect allele frequency.")
  }
  vc <- values_check(d, identical(facts$kind, "binary")); if (length(vc$block) && identical(facts$p_scale, "mlog10")) vc$block <- sub("so the effect, SE or P column is wrong[.]", "so the effect, SE or P column is wrong, or the P value column does not hold -log10(P) as chosen.", vc$block)
  err <- c(err, vc$block); warn <- c(warn, vc$review)   # Round 116 (I-21)
  if (pal > 0 && !("eaf" %in% names(d) && identical(facts$frq, "eaf"))) warn <- c(warn, sprintf("%s palindromic variants (A/T or C/G) and no usable effect allele frequency. %s", format(pal, big.mark = ","), if (identical(facts$strand, "forward")) "You declared the forward strand: they will be kept when the other file of a pair is declared forward strand too, and left out otherwise." else "Palindromic variants cannot be aligned to another dataset by alleles alone, so they will be left out when the datasets are harmonised, unless both files are declared to be on the forward strand."))
  one <- function(x) { v <- if (is.null(x)) NA_real_ else num(x); if (length(v) == 1L && is.finite(v)) v else NA_real_ }
  cases_ok <- isTRUE(one(facts$ncase) >= 1 && one(facts$ncontrol) >= 1)
  given <- nzchar(paste0(if (is.null(facts$ncase)) "" else facts$ncase, if (is.null(facts$ncontrol)) "" else facts$ncontrol))
  if (identical(facts$kind, "binary") && given && !cases_ok) err <- c(err, "The numbers of cases and controls must both be whole numbers of 1 or more.")
  if (!("n" %in% names(d)) && !(is.finite(num(facts$n)) && num(facts$n) > 0) && !(identical(facts$kind, "binary") && cases_ok)) warn <- c(warn, "No sample size column and no total sample size given. Methods that need N (for example the Steiger test) will not be offered.")
  if (identical(facts$kind, "binary") && !cases_ok) warn <- c(warn, "Binary trait without the numbers of cases and controls. The Steiger direction test cannot use this dataset until they are known (import it again with them).")
  if (identical(facts$scope, "genomewide") && nr < 100000) warn <- c(warn, sprintf("You said the file is genome-wide but it has only %s rows. If it holds only selected variants, change that answer.", format(nr, big.mark = ",")))
  if (identical(facts$independent, "clump") && !identical(facts$role, "outcome")) {
    if (!("snp" %in% names(d)) || !any(grepl("^rs[0-9]+$", d$snp))) err <- c(err, "Clumping on this computer needs rsIDs (for example rs12345), and this file has none in the chosen column.")
    r2 <- suppressWarnings(as.numeric(facts$clump_r2 %||% 0.001)); kb <- suppressWarnings(as.numeric(facts$clump_kb %||% 10000))
    if (length(r2) != 1L || !is.finite(r2) || r2 <= 0 || r2 >= 1) err <- c(err, "The LD threshold r2 must be between 0 and 1.")
    if (length(kb) != 1L || !is.finite(kb) || kb < 1 || kb > 100000) err <- c(err, "The clumping window must be between 1 and 100,000 kb.")
    cp <- suppressWarnings(as.numeric(facts[["clump_p"]] %||% 5e-8))   # Round 113 (exact name: facts$clump_p would match clump_pop)
    if (length(cp) != 1L || !is.finite(cp) || cp <= 0 || cp > 1) err <- c(err, "The instrument P-value threshold must be above 0 and at most 1, for example 5e-8.")
    if (!(toupper(facts$clump_pop %||% facts$ancestry %||% "") %in% c("EUR", "EAS", "AFR", "AMR", "SAS"))) err <- c(err, "Choose the 1000 Genomes ancestry to clump with (European, East Asian, African, Admixed American or South Asian).")
  }
  bse <- if (all(c("beta", "se") %in% names(d))) !is.na(d$beta) & !is.na(d$se) & d$se > 0 else rep(TRUE, nr)   # Z scores waiting for panel frequencies
  keep <- ok_al & bse & (if ("pos" %in% names(d) && identical(facts$build, "38")) !is.na(d$pos) else TRUE)
  keep[keep] <- !duplicated(key[keep])   # Round 128 (A-011): the first usable row, not the first row
  if (!length(err) && !any(keep)) err <- c(err, paste("No row can be used, so nothing would be saved.", if (!any(ok_al)) "No row has single-letter alleles." else if (!any(bse)) "No row has both an effect and a standard error above 0: check that the right columns are chosen and that they hold numbers." else ""))   # Round 132 (A-051)
  if (exists("grammar_counts", mode = "function")) { warn <- grammar_counts(warn); err <- grammar_counts(err) }
  list(ok = !length(err), errors = err, warnings = warn, changes = as.list(tr$changes), stats = list(rows = nr, kept = sum(keep), palindromic = pal, snps = if ("snp" %in% names(d)) sum(grepl("^rs[0-9]+$", d$snp)) else 0L, has_eaf = "eaf" %in% names(d) && identical(facts$frq, "eaf")))
}

#' Where imported datasets, with their recipe, live.
library_dir <- function(root = studies_root()) file.path(root, "Data library")

# ---- Data library tables (Round 35) ---------------------------------------------------------------------------------
# Every table the Data library keeps for a dataset (the standard copy "standardised", and for OpenGWAS downloads
# "candidates", "instrument_selection" and "instrument_selection_ties") is one Parquet file (zstd), written with nanoparquet.
# Parquet keeps every number exactly and stays small and fast for full genome-wide files. Tables saved before Round 35 as
# CSV are converted the first time they are read: the CSV is removed only after the Parquet copy reads back identical.
# Files the analyst opens (study folders, analysis tables, exports) stay CSV.
LIB_CHAR_COLS <- c("snp", "chr", "ea", "oa", "variant_id", "status", "index_variant")
lib_table_path <- function(dir, name) file.path(dir, paste0(name, ".parquet"))
lib_table_exists <- function(dir, name) file.exists(lib_table_path(dir, name)) || file.exists(file.path(dir, paste0(name, ".csv")))
lib_table_write <- function(d, dir, name) {
  d <- as.data.frame(d, stringsAsFactors = FALSE); rownames(d) <- NULL
  tmp <- tempfile(paste0(".", name, "-"), dir, fileext = ".parquet")
  pq_save(d, tmp, lib_table_path(dir, name))   # with its checksum (A-470, fullgwas_core.R)
}
# Character columns read back as "" where empty, as the CSV copies were read before Round 35.
.lib_norm <- function(d) { d <- as.data.frame(d, stringsAsFactors = FALSE); rownames(d) <- NULL
  for (n in names(d)) if (is.character(d[[n]])) d[[n]][is.na(d[[n]])] <- ""
  d }
lib_table_read <- function(dir, name) {
  pq <- lib_table_path(dir, name)
  if (file.exists(pq)) { pq_check(pq); return(.lib_norm(nanoparquet::read_parquet(pq))) }
  cv <- file.path(dir, paste0(name, ".csv"))
  if (!file.exists(cv)) stop("The table \"", name, "\" of \"", basename(dir), "\" is not in the Data library any more.", call. = FALSE)
  hd <- names(utils::read.csv(cv, nrows = 1, check.names = FALSE)); ch <- intersect(LIB_CHAR_COLS, hd)
  d <- .lib_norm(utils::read.csv(cv, stringsAsFactors = FALSE, check.names = FALSE, colClasses = stats::setNames(rep("character", length(ch)), ch)))
  ok <- tryCatch({ lib_table_write(d, dir, name); isTRUE(all.equal(d, .lib_norm(nanoparquet::read_parquet(pq)), check.attributes = FALSE)) }, error = function(e) FALSE)
  if (ok) unlink(cv) else unlink(c(pq, paste0(pq, ".md5")))   # a copy that does not read back identical is dropped and the CSV kept
  d
}

#' Write the standard copy and the recipe (file name, size, sha256, mapping, facts, every change made: FR-75). The original file is never
#' changed. path is the file read (a cleaned copy for Excel and similar files); orig_path is the user's file, whose checksum is recorded.
import_save <- function(path, orig_name, sep, columns, mapping, facts, root = studies_root(), orig_path = path, prep_notes = character()) {
  v <- import_validate(path, sep, columns, mapping, facts); if (!v$ok) stop(paste(v$errors, collapse = " "))
  mp <- mapping[nzchar(unlist(mapping))]
  nm <- clean_study_name(facts$name); if (!nzchar(nm)) stop("Give the trait a name.")
  dest <- file.path(library_dir(root), nm)
  if (lib_taken(dest)) stop("A dataset named \"", nm, "\" already exists in the Data library. Choose another name.")
  p <- study_path_problem(library_dir(root)); if (!is.null(p)) stop(p)
  d <- .import_read(path, sep, columns, mp); n_all <- nrow(d)   # Round 99: the row count of the whole file, not of the check
  final <- dest; dest <- lib_partial(final); on.exit(unlink(dest, recursive = TRUE), add = TRUE)   # Round 134 (A-338)
  # Round 77: frequencies from the 1000 Genomes panel, matched by rsID and allele; palindromic variants only on the forward strand
  pan <- character()
  if (identical(facts$eaf_fill, "panel")) {
    dir.create(dest, recursive = TRUE, showWarnings = FALSE); pop <- toupper(facts$ancestry)
    fq <- ld_panel_freq_cached(dest, d$snp, pop); i <- match(d$snp, fq$SNP); ea <- toupper(trimws(d$ea)); oa <- toupper(trimws(d$oa))
    if (identical(facts$ea_ok, "swap")) { tmp <- ea; ea <- oa; oa <- tmp }
    f <- ifelse(!is.na(i) & ea == fq$A1[i] & oa == fq$A2[i], fq$MAF[i], ifelse(!is.na(i) & ea == fq$A2[i] & oa == fq$A1[i], 1 - fq$MAF[i], NA_real_))
    pal <- (ea == "A" & oa == "T") | (ea == "T" & oa == "A") | (ea == "C" & oa == "G") | (ea == "G" & oa == "C")
    if (!identical(facts$strand, "forward")) f[pal] <- NA_real_
    d$eaf <- as.character(f); mp$eaf <- "eaf"; facts$frq <- "eaf"
    pan <- sprintf("Effect allele frequencies taken from the 1000 Genomes %s panel for %s of %s variants (matched by rsID and alleles%s).", pop, format(sum(!is.na(f)), big.mark = ","), format(nrow(d), big.mark = ","), if (identical(facts$strand, "forward")) "" else "; palindromic variants left without a frequency because the strand is not known")
  }
  tr <- .import_transform(d, facts, final = TRUE); d <- tr$d; build_w <- NULL
  if (!("snp" %in% names(d)) && all(c("chr", "pos") %in% names(d))) {   # Round 79: position-only files get rsIDs where the panel has the variant
    rr <- tryCatch(.rsid_from_panel(d), error = function(e) NULL)
    if (!is.null(rr) && rr$n > 0) { n0 <- nrow(d); d$snp <- rr$snp; d <- d[!is.na(d$snp), , drop = FALSE]; mp$snp <- "rsID from the 1000 Genomes panel"
      tr$changes <- c(tr$changes, sprintf("rsIDs added from the 1000 Genomes panel for %s of %s variants, matched by chromosome, position (GRCh37) and alleles%s.", format(rr$n, big.mark = ","), format(n0, big.mark = ","), if (n0 > rr$n) sprintf("; the %s not in the panel are left out, because datasets are matched by rsID", format(n0 - rr$n, big.mark = ",")) else ""))
      if (n0 >= 10 && rr$n < n0 / 2) build_w <- sprintf("Only %s of %s positions (%.0f%%) were found with these alleles in the 1000 Genomes panel. This happens when the genome build is wrong: the file was read as GRCh%s. Check the build in the source; if it is the other one, import the file again.", format(rr$n, big.mark = ","), format(n0, big.mark = ","), 100 * rr$n / n0, facts$build %||% "37") }   # Round 134 (A-173)
    else tr$changes <- c(tr$changes, "No rsIDs: this dataset can be paired only with datasets that also identify variants by position. Install the 1000 Genomes panel (Settings) to add rsIDs when importing.")
  }
  key <- if ("snp" %in% names(d)) d$snp else paste(d$chr, d$pos, d$ea, d$oa)
  keep <- grepl("^[ACGT]$", d$ea) & grepl("^[ACGT]$", d$oa) & !is.na(d$beta) & !is.na(d$se) & d$se > 0 & (if (identical(facts$build, "38")) !is.na(d$pos) else TRUE)
  d <- d[keep, , drop = FALSE]; rpt <- duplicated(key[keep])   # Round 128 (A-011): the first usable row is the standard one; the others are kept aside
  if (!nrow(d)) { unlink(dest, recursive = TRUE); stop("No variant is left after the checks, so nothing was saved.") }
  if (!identical(facts$frq, "eaf")) d$eaf <- NULL
  d$z <- NULL; d$p_mlog10 <- NULL
  if (!("n" %in% names(d)) && is.finite(suppressWarnings(as.numeric(facts$n)))) d$n <- as.numeric(facts$n)
  nc <- suppressWarnings(as.numeric(if (is.null(facts$ncase)) NA else facts$ncase)); nn <- suppressWarnings(as.numeric(if (is.null(facts$ncontrol)) NA else facts$ncontrol))
  if (!("n" %in% names(d)) && identical(facts$kind, "binary") && length(nc) == 1L && length(nn) == 1L && is.finite(nc) && is.finite(nn)) d$n <- nc + nn   # total N of a case-control study
  if (identical(facts$scale, "z")) facts$scale_saved <- "beta"   # per SD of the trait
  fcn <- file_counts_summary(d); d$ncase <- NULL; d$ncontrol <- NULL   # Round 119 (I-294): kept in the recipe, not as columns
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  if (any(rpt)) lib_table_write(d[rpt, , drop = FALSE], dest, "repeated_rows")
  d <- d[!rpt, , drop = FALSE]; lib_table_write(d, dest, "standardised")
  facts <- import_unit_fact(facts)
  st_ <- trimws(as.character(facts$source_trait %||% "")[1]); facts$source_trait <- if (!is.na(st_) && nzchar(st_)) substr(st_, 1, 200) else NULL   # Round 119 (I-124): the trait as the GWAS names it
  if (length(facts$pmid) && nzchar(as.character(facts$pmid))) { facts$pmid <- sub("^PMID:? *", "", trimws(as.character(facts$pmid)), ignore.case = TRUE)   # Round 109: optional PubMed ID of the GWAS (item 10)
    if (!grepl("^[0-9]{1,9}$", facts$pmid)) stop("The PubMed ID must be digits only (for example 30054458), or empty.", call. = FALSE) } else facts$pmid <- NULL
  rec <- list(trait = nm, role = facts$role, facts = facts, mapping = mp, original = list(file = orig_name, bytes = file.size(orig_path), sha256 = sha256_file(orig_path)),
              rows_in_file = n_all, rows_kept = nrow(d), warnings = c(v$warnings[!startsWith(v$warnings, "This check looked at the first")], build_w), changes = as.list(c(prep_notes, pan, tr$changes)), saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
              build_saved = if ((facts$build %||% "unknown") %in% c("37", "38")) "GRCh37" else "as in the file (build not known)", liftover = if (identical(facts$build, "38")) LIFTOVER_CHAIN[c("file", "sha256", "source")] else NULL,
              usable_as_exposure = isTRUE(facts$role %in% c("exposure", "either")) && (identical(facts$independent, "yes") || identical(facts$independent, "clump")),
              usable_as_outcome = facts$role %in% c("outcome", "either"), usable_in_runs = TRUE, sample_size_note = IMPORT_N_NOTE)
  rec$n_file <- n_range(d$n)
  if (!is.null(fcn)) rec$file_counts <- fcn
  atomic_write_text(file.path(dest, "recipe.json"), jsonlite::toJSON(rec, auto_unbox = TRUE, pretty = TRUE, null = "null"))
  lib_dataset_place(dest, final)
  rec
}

#' Round 115: datasets removed from MR Studio with their folders kept are left out; hidden = TRUE lists only those, NA lists all.
library_list <- function(root = studies_root(), hidden = FALSE) {
  ld <- library_dir(root); if (!dir.exists(ld)) return(list())
  d <- list.dirs(ld, recursive = FALSE, full.names = TRUE); d <- d[!startsWith(basename(d), ".") & file.exists(file.path(d, "recipe.json"))]
  if (!is.na(hidden) && exists("hidden_read", mode = "function")) { hn <- hidden_read("library", root); h <- basename(d) %in% hn; if (isTRUE(hidden)) h <- basename(d) %in% setdiff(hn, rm_pending_trash("library")); d <- d[if (isTRUE(hidden)) h else !h] }
  recs <- lapply(d, function(x) tryCatch(recipe_read(file.path(x, "recipe.json")), error = function(e) NULL))   # Round 116 (I-38, I-45)
  Filter(Negate(is.null), recs)
}

#' Round 134 (A-298): dataset folders whose recipe.json is there but cannot be read; library_list() leaves them out.
library_damaged <- function(root = studies_root()) {
  ld <- library_dir(root); if (!dir.exists(ld)) return(character())
  d <- list.dirs(ld, recursive = FALSE, full.names = TRUE); d <- d[!startsWith(basename(d), ".") & file.exists(file.path(d, "recipe.json"))]
  basename(d)[!vapply(d, function(x) is.list(tryCatch(recipe_read(file.path(x, "recipe.json")), error = function(e) NULL)), logical(1))]
}

# ---- column-mapping templates (FR-77) ------------------------------------------------------------------------------------------
templates_dir <- function() file.path(settings_dir(), "templates")
template_list <- function() {
  d <- templates_dir(); if (!dir.exists(d)) return(list())
  f <- list.files(d, pattern = "\\.json$", full.names = TRUE)
  Filter(Negate(is.null), lapply(f, function(x) tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) NULL)))
}
template_save <- function(name, fingerprint, mapping, facts) {
  nm <- clean_study_name(name); if (!nzchar(nm)) stop("Give the template a name.")
  dir.create(templates_dir(), recursive = TRUE, showWarnings = FALSE)
  facts$name <- NULL
  atomic_write_text(file.path(templates_dir(), paste0(nm, ".json")), jsonlite::toJSON(list(name = nm, fingerprint = as.list(fingerprint), mapping = mapping[nzchar(unlist(mapping))], facts = facts), auto_unbox = TRUE, pretty = TRUE))
  nm
}
template_delete <- function(name) { f <- file.path(templates_dir(), paste0(clean_study_name(name), ".json")); if (file.exists(f)) unlink(f); invisible(TRUE) }
#' The saved template whose heading set is the same or nearly the same (Jaccard 0.8 or more). NULL when none fits.
template_match <- function(fingerprint) {
  best <- NULL; bs <- 0
  for (t in template_list()) { fp <- unlist(t$fingerprint); j <- length(intersect(fp, fingerprint)) / length(union(fp, fingerprint)); if (j > bs) { bs <- j; best <- t } }
  if (!is.null(best) && bs >= 0.8) c(best, list(similarity = bs)) else NULL
}

#' One imported dataset, read back from the Data library: its recipe and its standard copy.
library_dataset <- function(trait, root = studies_root()) {
  dir <- file.path(library_dir(root), basename(trait))
  rf <- file.path(dir, "recipe.json")
  if (!file.exists(rf) || !lib_table_exists(dir, "standardised")) stop("The dataset \"", trait, "\" is not in the Data library any more.")
  .scale_ready(dir); rec <- jsonlite::fromJSON(rf, simplifyVector = FALSE)   # Round 135 (A-442)
  d <- lib_table_read(dir, "standardised"); k <- suppressWarnings(as.numeric(rec$rows_kept %||% NA))[1]
  # Round 136 (A-453): a table that was cut or replaced outside MR Studio but can still be read was used without a word
  if (is.finite(k) && k != nrow(d)) stop("The saved table of \"", trait, "\" has ", format(nrow(d), big.mark = ",", trim = TRUE), if (nrow(d) == 1L) " variant" else " variants", ", but its description says ", format(k, big.mark = ",", scientific = FALSE, trim = TRUE), ". The dataset was changed or damaged outside MR Studio. Download or import it again.", call. = FALSE)
  list(recipe = rec, data = d, dir = dir)
}
#' Round 84: the recipe of a Data library dataset, without reading its table (a complete GWAS has millions of rows: reading one to know
#' its variant count held up the Results page for 10 to 14 s).
# Round 121 (I-431): the sample size of a dataset. One total from the source or the user; otherwise the file's own column, which gives N
# per variant. Before, only a typed total was read, so a file with an N column was shown as "N unknown" and its N was left out of the draft.
n_range <- function(n) { n <- suppressWarnings(as.numeric(n)); n <- n[is.finite(n) & n > 0]; if (length(n)) list(min = min(n), max = max(n)) else NULL }
.n_file_cache <- new.env(parent = emptyenv())
#' The range of N in the saved table of a dataset imported before the range was kept in its recipe. A table over 20 MB is not read for this.
n_range_saved <- function(trait, root = studies_root()) {
  f <- lib_table_path(file.path(library_dir(root), basename(trait)), "standardised"); i <- file.info(f)
  if (is.na(i$size) || i$size > 20e6) return(NULL)
  k <- paste(f, i$size, as.numeric(i$mtime))
  if (is.null(.n_file_cache[[k]])) .n_file_cache[[k]] <- list(r = tryCatch(n_range(lib_table_read(dirname(f), "standardised")$n), error = function(e) NULL))
  .n_file_cache[[k]]$r
}
#' "188,577", or "170,000 to 188,577 per variant"; "" when no sample size is known.
dataset_n_text <- function(rec, root = studies_root()) {
  num <- function(x) { x <- suppressWarnings(as.numeric(x %||% NA)); if (length(x) == 1L && is.finite(x) && x > 0) x else NA_real_ }
  fm <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
  n <- num(rec$facts$n); if (is.na(n)) n <- num(rec$facts$ncase) + num(rec$facts$ncontrol)
  if (is.finite(n)) return(fm(n))
  r <- rec$n_file %||% (if (length(rec$trait)) n_range_saved(rec$trait, root) else NULL)
  if (is.null(r)) "" else if (round(r$min) == round(r$max)) fm(r$max) else sprintf("%s to %s per variant", fm(r$min), fm(r$max))
}
#' The same text for a data source of the report; a source without it falls back to its total N.
src_n <- function(s) { if (length(s$n_txt)) return(as.character(s$n_txt)[1]); n <- as.character(s$n %||% "")[1]; if (is.na(n) || !nzchar(n)) "" else format(as.numeric(n), big.mark = ",", scientific = FALSE) }
library_recipe <- function(trait, root = studies_root()) {
  rf <- file.path(library_dir(root), basename(trait), "recipe.json")
  if (!file.exists(rf)) stop("The dataset \"", trait, "\" is not in the Data library any more.")
  recipe_read(rf)   # Round 116 (I-38, I-45)
}
#' Round 116 (I-45): read a recipe.json as UTF-8; text saved as "<U+00F6>" (a non-UTF-8 locale) is repaired in the file itself, once,
#' by replacing only those escapes in the JSON text (the structure and numbers stay exactly as saved).
recipe_read <- function(rf) {
  txt <- rawToChar(readBin(rf, "raw", file.info(rf)$size)); Encoding(txt) <- "UTF-8"
  if (grepl("<U+", txt, fixed = TRUE)) {   # as JSON escapes (\u00f6), so even a quote or a backslash stays valid JSON; beyond U+FFFF as the character
    fx <- fix_uesc(gsub("<U\\+([0-9A-Fa-f]{4})>", "\\\\u\\1", txt)); if (!identical(fx, txt)) { txt <- fx; try(atomic_write_text(rf, txt), silent = TRUE) } }
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

# ---- Round 119 (I-291): binary effects on the 0/1 (linear) scale, converted to log odds ratios only when the analyst asks ----------
# A linear (mixed) model on a 0/1 trait (BOLT-LMM in UK Biobank) gives effects on the 0/1 scale. They are converted per dataset, on the
# analyst's press: log OR = beta / (k (1 - k)) and SE = se / (k (1 - k)), k the share of cases (Lloyd-Jones et al. 2018). The original
# tables are kept next to the converted ones ("<table>_scale01") so the conversion can be undone; the recipe records what was done.
SCALE_REF <- "Lloyd-Jones LR, Robinson MR, Yang J, Visscher PM. Transformation of summary statistics from linear mixed model association on all-or-none traits to odds ratio. Genetics 2018;208:1397-1408. PMID 29429966"
SCALE_TABLES <- c("standardised", "candidates", "instrument_selection", "instrument_selection_ties", "repeated_rows")
scale_to_logodds <- function(beta, se, k) { a <- k * (1 - k); list(beta = beta / a, se = se / a) }
#' The case and control counts of a dataset (its import answers, else the OpenGWAS source), NULL when either is unknown.
scale_counts <- function(rec) {
  # Round 119 (I-294): the counts are taken in this order, and the source is named next to the button and in Methods: the OpenGWAS record,
  # the file's own per-variant columns (their medians, summarised at import), the counts entered at import, and last counts the analyst
  # entered here with their source (paper, table or supplement). NULL when there are none, so the screen asks for them.
  num <- function(x) suppressWarnings(as.numeric(x %||% NA)[1])
  ok <- function(a, b) isTRUE(num(a) > 0 && num(b) > 0)
  mc <- rec$manual_counts
  cand <- list(
    opengwas = if (identical(rec$source$type %||% "", "opengwas") && ok(rec$source$ncase, rec$source$ncontrol)) list(ncase = num(rec$source$ncase), ncontrol = num(rec$source$ncontrol), src = "from OpenGWAS"),
    file = if (ok(rec$file_counts$ncase, rec$file_counts$ncontrol)) list(ncase = num(rec$file_counts$ncase), ncontrol = num(rec$file_counts$ncontrol), src = "from the file"),
    import = if (ok(rec$facts$ncase, rec$facts$ncontrol)) list(ncase = num(rec$facts$ncase), ncontrol = num(rec$facts$ncontrol), src = "entered when the dataset was imported"),
    manual = if (ok(mc$ncase, mc$ncontrol)) list(ncase = num(mc$ncase), ncontrol = num(mc$ncontrol), src = paste0("entered by you: ", mc$source %||% "")))
  cand <- Filter(Negate(is.null), cand)
  if (!length(cand) && ok(rec$source$ncase, rec$source$ncontrol)) cand <- list(opengwas = list(ncase = num(rec$source$ncase), ncontrol = num(rec$source$ncontrol), src = "from OpenGWAS"))
  if (!length(cand)) return(NULL)
  b <- cand[[1]]; pm <- as.character(rec$facts$pmid %||% rec$source$pmid %||% "")[1]; if (is.na(pm) || !grepl("^[0-9]{1,9}$", pm)) pm <- ""
  list(ncase = b$ncase, ncontrol = b$ncontrol, k = b$ncase / (b$ncase + b$ncontrol), src = b$src, src_key = names(cand)[1], pmid = pm, all = cand)
}
#' Round 119 (I-294): the per-variant case and control columns of an imported file, summarised: their medians (used for k), the spread of
#' the per-variant k and the median per-variant N. NULL without both columns.
file_counts_summary <- function(d) {
  if (!all(c("ncase", "ncontrol") %in% names(d))) return(NULL)
  c1 <- suppressWarnings(as.numeric(d$ncase)); c0 <- suppressWarnings(as.numeric(d$ncontrol)); g <- is.finite(c1) & is.finite(c0) & c1 > 0 & c0 > 0
  if (!any(g)) return(NULL)
  kv <- c1[g] / (c1[g] + c0[g]); q <- unname(stats::quantile(kv, c(0.05, 0.95)))
  nm <- if ("n" %in% names(d)) suppressWarnings(stats::median(as.numeric(d$n), na.rm = TRUE)) else NA_real_
  list(ncase = stats::median(c1[g]), ncontrol = stats::median(c0[g]), k_p5 = q[1], k_p95 = q[2], variants = sum(g), n_median = if (is.finite(nm)) nm else NULL)
}
#' Round 119 (I-295): plausibility warnings for the counts behind k, shown next to them; they never block the conversion.
scale_warnings <- function(rec, kk) {
  if (is.null(kk)) return(character())
  num <- function(x) suppressWarnings(as.numeric(x %||% NA)[1]); fm <- function(x) format(round(x), big.mark = ","); out <- character()
  pct <- function(a, b) abs(a - b) / b; tot <- kk$ncase + kk$ncontrol; neff <- 4 / (1 / kk$ncase + 1 / kk$ncontrol)
  nrec <- num(rec$source$sample_size); if (!is.finite(nrec)) nrec <- num(rec$facts$n)
  if (is.finite(nrec) && nrec > 0 && pct(tot, nrec) > 0.05) out <- c(out, sprintf("Cases plus controls (%s) differ from the recorded sample size (%s) by %.0f%%.", fm(tot), fm(nrec), 100 * pct(tot, nrec)))
  nv <- num(rec$file_counts$n_median); if (!is.finite(nv)) nv <- nrec
  if (is.finite(nv) && nv > 0 && pct(nv, neff) <= 0.05 && pct(nv, tot) > 0.05) out <- c(out, sprintf("The sample size per variant (%s) looks like the effective sample size 4 / (1/cases + 1/controls) = %s, not the total. Check that the counts are the numbers of cases and controls.", fm(nv), fm(neff)))
  a <- kk$all$opengwas; f <- kk$all$file
  if (!is.null(a) && !is.null(f) && max(pct(f$ncase, a$ncase), pct(f$ncontrol, a$ncontrol)) > 0.05)
    out <- c(out, sprintf("The OpenGWAS counts (%s cases, %s controls) and the file's counts (%s cases, %s controls) differ by more than 5%%.", fm(a$ncase), fm(a$ncontrol), fm(f$ncase), fm(f$ncontrol)))
  fc <- rec$file_counts; if (identical(kk$src_key, "file") && isTRUE(num(fc$k_p95) > 1.1 * num(fc$k_p5)))
    out <- c(out, sprintf("The share of cases varies between variants (k from %.3g to %.3g, 5th to 95th percentile); the median counts are used.", num(fc$k_p5), num(fc$k_p95)))
  if (kk$ncase > kk$ncontrol) out <- c(out, "There are more cases than controls: check that the two counts were not swapped.")
  if (kk$k < 0.001 || kk$k > 0.5) out <- c(out, sprintf("k = %.3g is %s; check the counts.", kk$k, if (kk$k < 0.001) "below 0.001" else "above 0.5"))
  out
}
#' Round 119 (I-294): counts entered by the analyst when neither OpenGWAS nor the file has them: two positive whole numbers and the source
#' they come from (required). Saved with the dataset, so they are used again and recorded.
library_scale_counts_set <- function(trait, ncase, ncontrol, source, root = studies_root()) {
  dir <- file.path(library_dir(root), basename(trait)); rec <- library_recipe(trait, root)
  if (!is.null(rec$scale_conversion)) stop("\"", trait, "\" is converted already. Undo the conversion before changing its counts.", call. = FALSE)
  whole <- function(x) { v <- suppressWarnings(as.numeric(trimws(as.character(x %||% ""))[1])); if (isTRUE(is.finite(v) && v > 0 && v == round(v))) v else NA_real_ }
  a <- whole(ncase); b <- whole(ncontrol); s <- trimws(as.character(source %||% "")[1]); if (is.na(s)) s <- ""
  e <- c(if (is.na(a)) "The number of cases must be a positive whole number.", if (is.na(b)) "The number of controls must be a positive whole number.",
         if (!is.na(a) && !is.na(b) && !(a < a + b)) "The cases must be fewer than the total.",
         if (!nzchar(s)) "Give the source of the counts (paper, table or supplement).", if (nchar(s) > 300) "Keep the source under 300 characters.")
  if (length(e)) stop(paste(e, collapse = " "), call. = FALSE)
  rec$manual_counts <- list(ncase = a, ncontrol = b, source = s, date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  .scale_recipe_write(dir, rec); invisible(rec$manual_counts)
}
#' What a cache keyed by a dataset must change with: its checksum, and its conversion when it has one.
ds_key <- function(rec) { s <- rec$original$sha256 %||% ""; cv <- rec$scale_conversion; if (is.null(cv)) s else paste0(s, ";logodds ", cv$date %||% "") }
#' A prepared complete-GWAS file of a study is used again only while it was made from the dataset as it is now (before, a dataset
#' converted to log odds ratios would have kept its file prepared from the 0/1-scale values). Files of earlier builds record only the
#' checksum, which is the key of a dataset never converted.
prep_current <- function(study_dir, f, rec) {
  if (!file.exists(file.path(study_dir, f))) return(FALSE)
  jf <- file.path(study_dir, sub("\\.(tsv|sumstats)\\.gz$", "_preparation.json", f)); j <- if (file.exists(jf)) tryCatch(jsonlite::fromJSON(jf), error = function(e) NULL) else NULL
  if (is.null(j)) return(is.null(rec$scale_conversion))
  identical(as.character(j$dataset_key %||% j$dataset_sha256 %||% ""), ds_key(rec))
}
#' Round 146 (A-619): what the preparation for a method that reads the complete GWAS left out. The counts were only in a file of the study;
#' now they stand beside the result and in the Methods text. `folders` are pairs with a result; the datasets are those its script names.
PREP_METHODS <- c(ldsc = "LD score regression", mrlap = "MRlap", mrapss = "MR-APSS", cause = "CAUSE", lhcmr = "LHC-MR")
prep_note <- function(study_dir, folders, method) {
  out <- character(); moved <- character(); nm <- PREP_METHODS[[method]]; fm <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  for (fo in folders) { sf <- file.path(study_dir, "04_across_pairs", method, paste0(fo, ".R")); if (!file.exists(sf)) next
    tx <- paste(readLines(sf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    fs <- unique(regmatches(tx, gregexpr(sprintf("02_datasets/%s/[^\"]+[.](tsv|sumstats)[.]gz", method), tx))[[1]])
    for (f in fs) { jf <- file.path(study_dir, sub("\\.(tsv|sumstats)\\.gz$", "_preparation.json", f))
      j <- if (file.exists(jf)) tryCatch(jsonlite::fromJSON(jf), error = function(e) NULL) else NULL
      n <- function(k) { v <- suppressWarnings(as.numeric(j[[k]] %||% NA))[1]; if (length(v)) v else NA_real_ }
      tr <- as.character(j$trait %||% "")[1]; if (is.null(j) || !nzchar(tr) || tr %in% names(out) || !is.finite(n("rows")) || !is.finite(n("kept"))) next
      w <- switch(method,
        ldsc = c("not in the HapMap3 list" = n("rows") - n("hapmap3"), "with alleles that differ from that list" = n("hapmap3") - n("alleles_match"),
                 "with a minor allele frequency below 1%" = n("alleles_match") - n("maf"), "with a low or missing sample size or a missing effect" = n("maf") - n("kept")),
        mrlap = c("without a GRCh37 position" = n("no_position"), "with another missing value" = n("rows") - n("no_position") - n("kept")),
        lhcmr = c("not in the LD file of its authors" = n("rows") - n("in_ld_file"), "in the HLA region" = n("hla_removed"), "with a missing value" = n("in_ld_file") - n("hla_removed") - n("kept")),
        cause = c("with a missing value or a repeated rsID" = n("rows") - n("kept")), mrapss = c("with a missing value" = n("rows") - n("kept")))
      w <- w[is.finite(w) & w > 0]; lost <- n("rows") - n("kept")
      out[tr] <- if (lost <= 0) sprintf("%s, all %s", tr, fm(n("rows"))) else sprintf("%s, %s of %s (left out: %s)", tr, fm(n("kept")), fm(n("rows")), if (length(w)) paste(fm(w), names(w), collapse = ", ") else fm(lost))
      if (method == "mrlap" && startsWith(as.character(j$positions %||% "")[1], "from the 1000 Genomes")) moved <- c(moved, tr) } }
  if (!length(out)) return(character())
  paste0("Variants prepared for ", nm, ": ", paste(out, collapse = "; "), ".",
         if (length(moved)) sprintf(" The positions for %s were taken from the 1000 Genomes panel (GRCh37) by rsID, because the genome build of the data was not GRCh37 or was not stated.", paste(moved, collapse = " and ")) else "")
}
.scale_recipe_write <- function(dir, rec) atomic_write_text(file.path(dir, "recipe.json"), jsonlite::toJSON(rec, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA))
#' Round 135 (A-442): a conversion writes the description of the dataset and swaps its tables one after the other. A run that read the dataset
#' in between had the old numbers under the new scale, without a message. While the swap runs a mark is in the folder and readers wait for
#' it; when MR Studio was stopped in the middle of a swap, the next reader completes it.
.scale_mark <- function(dir) file.path(dir, ".scale_swap")
.scale_begin <- function(dir, what) atomic_write_text(.scale_mark(dir), paste(what, Sys.getpid(), format(Sys.time(), "%Y-%m-%d %H:%M:%S"), sep = "\n"))
.scale_ready <- function(dir, wait = 60) {
  f <- .scale_mark(dir); t1 <- Sys.time() + wait
  while (file.exists(f)) {
    m <- tryCatch(readLines(f, warn = FALSE), error = function(e) character(), warning = function(w) character())
    gone <- length(m) >= 3L && (identical(m[2], as.character(Sys.getpid())) || (exists(".bg_alive", mode = "function") && !.bg_alive(m[2], m[3])))
    if (gone) { .scale_finish(dir, m[1]); next }
    if (length(m) < 3L && isTRUE(difftime(Sys.time(), file.mtime(f), units = "secs") > 5)) { .scale_finish(dir, "unknown"); next }   # Round 136 (A-446): an empty mark (power failure) blocked the dataset for ever
    if (Sys.time() > t1) stop("The scale of \"", basename(dir), "\" is being converted. Try again when the conversion has ended.", call. = FALSE)
    Sys.sleep(0.1)
  }
  invisible(TRUE)
}
.scale_finish <- function(dir, what) {
  trait <- basename(dir); root <- dirname(dirname(dir)); rec <- library_recipe(trait, root)
  new <- lib_table_path(dir, paste0(SCALE_TABLES, "_logodds")); k <- file.exists(new)
  if (identical(what, "undo")) { unlink(.scale_mark(dir)); if (!is.null(rec$scale_conversion)) library_scale_undo(trait, root) else pq_drop(lib_table_path(dir, paste0(SCALE_TABLES, "_scale01"))); return(invisible()) }
  if (identical(what, "unknown")) {   # not known whether the values were converted or restored: the tables are made again from the original values, as the description says
    cv <- rec$scale_conversion; for (t in SCALE_TABLES) if (lib_table_exists(dir, paste0(t, "_scale01"))) { d <- lib_table_read(dir, paste0(t, "_scale01"))
      if (!is.null(cv)) { z <- scale_to_logodds(d$beta, d$se, cv$k); d$beta <- z$beta; d$se <- z$se }; lib_table_write(d, dir, t) }
    if (is.null(cv)) pq_drop(lib_table_path(dir, paste0(SCALE_TABLES, "_scale01"))); pq_drop(new); unlink(.scale_mark(dir)); return(invisible()) }
  if (is.null(rec$scale_conversion)) pq_drop(new[k]) else if (!all(mapply(pq_move, new[k], lib_table_path(dir, SCALE_TABLES[k])))) stop("Could not complete the conversion of \"", trait, "\".", call. = FALSE)
  unlink(.scale_mark(dir)); invisible()
}
#' Round 119 (I-291 tick): the conversion runs only after the analyst ticked "I checked these counts against the original study"
#' (confirmed = TRUE); the date of that confirmation is recorded with the conversion and reported.
library_scale_convert <- function(trait, root = studies_root(), confirmed = FALSE) {
  dir <- file.path(library_dir(root), basename(trait)); .scale_ready(dir); rec <- library_recipe(trait, root)
  if (!is.null(rec$scale_conversion)) stop("\"", trait, "\" is already converted to log odds ratios (", rec$scale_conversion$date, ").", call. = FALSE)
  if (!identical(rec$facts$kind, "binary")) stop("\"", trait, "\" is not a binary trait, so its effects are not converted to log odds ratios.", call. = FALSE)
  kk <- scale_counts(rec)
  if (is.null(kk)) stop("The numbers of cases and controls of \"", trait, "\" are not recorded in OpenGWAS or in the file, so k (the share of cases) is unknown. Enter both counts with their source on the Check step, or use a GWAS that reports log odds ratios.", call. = FALSE)
  if (!isTRUE(confirmed)) stop("Tick \"I checked these counts against the original study\" for \"", trait, "\" before converting: k comes from these counts.", call. = FALSE)
  tabs <- Filter(function(t) lib_table_exists(dir, t), SCALE_TABLES); done <- character()
  for (t in tabs) { d <- lib_table_read(dir, t); if (!all(c("beta", "se") %in% names(d))) next
    lib_table_write(d, dir, paste0(t, "_scale01")); cv <- scale_to_logodds(d$beta, d$se, kk$k); d$beta <- cv$beta; d$se <- cv$se
    lib_table_write(d, dir, paste0(t, "_logodds")); done <- c(done, t) }
  if (!length(done)) stop("\"", trait, "\" has no table with effects and standard errors to convert.", call. = FALSE)
  rec$scale_conversion <- list(from = "0/1 (linear) scale", to = "log odds ratio", k = kk$k, ncase = kk$ncase, ncontrol = kk$ncontrol,
    formula = "log OR = beta / (k (1 - k)); SE = se / (k (1 - k)); k = cases / (cases + controls)", reference = SCALE_REF,
    date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), tables = as.list(done), counts_source = kk$src, counts_confirmed = format(Sys.Date()))
  rec$scale_history <- c(rec$scale_history %||% list(), list(list(action = "converted", date = rec$scale_conversion$date, k = kk$k, ncase = kk$ncase, ncontrol = kk$ncontrol, counts_confirmed = rec$scale_conversion$counts_confirmed, counts_source = kk$src)))
  .scale_begin(dir, "convert"); .scale_recipe_write(dir, rec)
  for (t in done) if (!pq_move(lib_table_path(dir, paste0(t, "_logodds")), lib_table_path(dir, t))) stop("Could not save the converted ", t, " table of \"", trait, "\".", call. = FALSE)
  unlink(.scale_mark(dir)); invisible(rec$scale_conversion)
}
library_scale_undo <- function(trait, root = studies_root()) {
  dir <- file.path(library_dir(root), basename(trait)); .scale_ready(dir); rec <- library_recipe(trait, root); cv <- rec$scale_conversion
  if (is.null(cv)) stop("\"", trait, "\" is not converted, so there is nothing to undo.", call. = FALSE)
  tabs <- unlist(cv$tables); miss <- tabs[!file.exists(lib_table_path(dir, paste0(tabs, "_scale01")))]
  if (length(miss)) stop("The original values of \"", trait, "\" (", paste(miss, collapse = ", "), ") are missing, so the conversion cannot be undone. Download or import the dataset again.", call. = FALSE)
  .scale_begin(dir, "undo")
  for (t in tabs) if (!pq_move(lib_table_path(dir, paste0(t, "_scale01")), lib_table_path(dir, t), copy = TRUE)) stop("Could not restore the ", t, " table of \"", trait, "\".", call. = FALSE)
  rec$scale_conversion <- NULL; now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  rec$scale_history <- c(rec$scale_history %||% list(), list(list(action = "undone", date = now, converted = cv$date)))
  .scale_recipe_write(dir, rec); pq_drop(lib_table_path(dir, paste0(tabs, "_scale01"))); unlink(.scale_mark(dir))
  invisible(now)
}

#' Round 118 (I-65): the unit of the effect sizes, asked at import (SD, a stated unit, log odds, not stated) and kept in facts$unit
#' like the unit OpenGWAS gives. A Z-score import is per SD. Returns facts with unit set (or removed when not stated).
import_unit_fact <- function(facts) {
  uk <- as.character(facts$unit_kind %||% "")[1]; if (is.na(uk)) uk <- ""
  if (!nzchar(uk) && identical(facts$scale, "z")) uk <- "sd"
  u <- switch(uk, sd = "SD", logodds = "log odds", none = "", stated = trimws(as.character(facts[["unit"]] %||% "")[1]), trimws(as.character(facts[["unit"]] %||% "")[1]))   # exact name: $unit would match unit_kind
  if (identical(uk, "stated") && (is.na(u) || !nzchar(u))) stop("Write the unit of the effect sizes, for example years or mmol/L.", call. = FALSE)
  if (is.na(u) || !nzchar(u)) facts[["unit"]] <- NULL else facts[["unit"]] <- u
  facts
}

#' Round 118 (I-90): what the sample size is used for, the same words as the import screen and the Data library card (IMP_HELP.n_rule)
IMPORT_N_NOTE <- "A sample-size column gives N per variant. Without one, enter the total N (or cases and controls) from the paper. If unknown, leave it empty; F from variance explained, power, Steiger, Z-score conversion, LDSC and MRlap are not run."
