# Publication package for MR Studio (Round 9). Base R only: no packages beyond the ones the engine already needs.

# Round 96: folders an analysis did not use (figures, method reports, outlier analysis) are left out of the package
.rm_empty_dirs <- function(dir) { d <- list.dirs(dir, recursive = TRUE, full.names = TRUE); d <- d[order(-nchar(d))]
  for (x in d) if (!identical(normalizePath(x), normalizePath(dir)) && !length(list.files(x, all.files = TRUE, no.. = TRUE))) unlink(x, recursive = TRUE); invisible(dir) }
.mrs_ver <- function() if (exists("MRS_VERSION")) MRS_VERSION else "(version unknown)"
.mrs_ver_build <- function() if (exists("mrs_version_text")) mrs_version_text() else .mrs_ver()
# Everything written here is a DRAFT for the author to check: numbers come from the saved result tables of the study,
# texts are assembled from the settings recorded in the generated scripts, and every limitation that applies is stated.
# Nothing here is an estimator.

# ---------- small helpers ----------
.xe_sup <- function(s, rp = "") { s <- .xe(s); if (!any(grepl("\002", s, fixed = TRUE))) return(s)   # Round 119 (I-154): superscript citation numbers as their own runs, keeping bold or italic
  ri <- sub("^<w:rPr>(.*)</w:rPr>$", "\\1", rp)
  gsub("\003", sprintf("</w:t></w:r><w:r>%s<w:t xml:space=\"preserve\">", rp), gsub("\002", sprintf("</w:t></w:r><w:r><w:rPr>%s<w:vertAlign w:val=\"superscript\"/></w:rPr><w:t xml:space=\"preserve\">", ri), s, fixed = TRUE), fixed = TRUE) }
.xe <- function(s) { s <- as.character(s); s[is.na(s)] <- ""; s <- gsub("&", "&amp;", s, fixed = TRUE); s <- gsub("<", "&lt;", s, fixed = TRUE); s <- gsub(">", "&gt;", s, fixed = TRUE); gsub("\"", "&quot;", s, fixed = TRUE) }
# Round 117 (I-62): a value that is not zero never prints as 0.000; it gets two significant digits (0.00040, -0.00030)
# Round 134 (A-074): below 0.000001 and from 1,000,000 on in scientific form; the sign of a zero is not printed
#' Round 134 (A-255): at least two significant digits, as on the screen: an odds ratio of 0.0025 (0.0021 to 0.0030) read 0.002 (0.002 to 0.003).
.fnum <- function(x, d = 3) { x <- suppressWarnings(as.numeric(x)) + 0; vapply(x, function(v) if (is.na(v)) "NA" else if (is.finite(v) && v != 0 && (abs(v) < 1e-6 || abs(v) >= 1e6)) fixed_dec(v, if (abs(v) < 1) 1 else 2, "e") else fixed_dec(v, if (is.finite(v) && v != 0) min(10L, max(as.integer(d), as.integer(1 - floor(log10(abs(v)) + 1e-9)))) else d), "") }
.nth <- function(x, i) if (i <= length(x)) x[[i]] else NULL   # Round 50: lists that cover only the univariable pairs
.fp <- function(p) ifelse(is.na(p), "NA", ifelse(p < 1e-300, "< 1e-300", ifelse(p < 0.001, fixed_dec(p, 2, "e"), fixed_dec(p, 3))))   # Round 91: an underflowed P (0) is "< 1e-300", never "0.00e+00"
.fp_res <- function(p, res = NA_real_) { res <- rep_len(as.numeric(res %||% NA_real_), length(p)); out <- .fp(p); lo <- !is.na(p) & is.finite(res) & p < res; out[lo] <- paste("<", vapply(res[lo], format, "")); out }   # Round 103: a bootstrap P of 0 is "< 0.001" (1 / draws)
# Round 130 (A-024): "= 0.012" or "< 1e-300" for a sentence built outside the report as well; format(signif(0, 2)) printed "P = 0"
.peq <- function(p, f = .fp) vapply(suppressWarnings(as.numeric(p)), function(z) if (is.na(z)) "= NA" else if (z < 1e-300) "< 1e-300" else paste("=", f(z)), "")
# Round 130 (A-023): the methods of a forest plot that have no interval (PPMR) are named in its caption
.no_ci_txt <- function(ce) { m <- unique(ce$method[!(is.finite(suppressWarnings(as.numeric(ce$ci_lower))) & is.finite(suppressWarnings(as.numeric(ce$ci_upper))))]); if (!length(m)) return("")
  sprintf(" %s: no confidence interval is available, so only the estimate is drawn.", paste(ifelse(m %in% names(.short), .short[m], m), collapse = ", ")) }
.pfix <- function(x) if (is.character(x)) gsub("= < ", "< ", x, fixed = TRUE) else if (is.list(x)) lapply(x, .pfix) else x
# Round 42: the radial detectors' level, as written in their scripts.
.radial_level_txt <- function(st) if (identical(st$alpha_correction %||% "bonferroni", "none")) sprintf("alpha = %s per variant, no correction", format(st$alpha %||% 0.05)) else sprintf("alpha = %s divided by the number of variants (Bonferroni)", format(st$alpha %||% 0.05))
#' Round 131 (A-030): every setting that is not at its default and is not named in the sentence of its method, and every setting that
#' differs between the pairs (the sentences describe the first pair). Values are read back from the scripts.
.SETTINGS_IN_TEXT <- c("ci_level", "min_f", "ivw_model", "nboot", "phi", "nbdist", "signif", "alpha", "alpha_correction", "weights", "ml_model", "ml_psi", "mbe_weighting", "mbe_phi", "mbe_iter",
  "cml_dp", "cml_pert", "cml_starts", "cml_pert_starts", "rob_variant", "egr_variant", "piv_lambda", "piv_ci", "gr_loss", "gr_rho_xy", "gsmr_heidi", "mc_prob", "mc_min", "cook_mult", "stud_cut", "hp_prior", "dispersion", "raps_function", "raps_dispersion", "loss",
  "psi", "ci_step", "lasso_dist", "simex_b", "eb_nboot", "pwm_nboot", "pwm_penk", "smn_phi", "wmn_phi", "rk_variant", "rk_stat", "grip_variant", "lso_fraction", "lso_repeats", "r_xxo", "r_yyo",
  "mv_model", "mv_gmm_robust", "mv_iter", "mv_qhet_ci", "mv_qhet_iter", "mv_cml_dp", "mv_cml_pert", "mv_cml_starts")
#' Round 134 (A-241): the settings of a pair without those that belong only to methods that were not run.
.run_settings <- function(cx) { ad <- param_adapters(); own <- function(m) unique(unlist(lapply(ad[m], function(a) names(a$params)))); s <- cx$settings; s[!(names(s) %in% setdiff(own(names(ad)), own(intersect(unlist(cx$methods), names(ad)))))] }
#' Round 134 (A-243): the seed sentence only for methods that draw random numbers.
.seed_txt <- function(ctxs) { ad <- param_adapters(); m <- intersect(unique(unlist(lapply(ctxs, function(cx) unlist(cx$methods)))), names(ad)); if (any(vapply(ad[m], function(a) isTRUE(a$stochastic), TRUE))) "Methods that draw random numbers use a fixed seed recorded in their scripts, and every" else "Every" }
changed_settings_text <- function(ctxs) {
  ad <- param_adapters(); out <- character(); nm <- function(m) if (m %in% names(.short)) .short[[m]] else tryCatch(.short_mv(m), error = function(e) m)
  runs <- lapply(ctxs, function(cx) intersect(cx$methods, names(ad))); used <- unique(unlist(runs)); keys <- unique(unlist(lapply(used, function(m) names(ad[[m]]$params))))
  for (k in setdiff(keys[!grepl("^mv_r_[0-9]_[0-9]$", keys)], if (all(unlist(lapply(ctxs, function(cx) .n_ref_auto("gsmr_n_ref", 503L, cx$settings$gsmr_n_ref %||% 503L))))) "gsmr_n_ref")) {
    ms <- used[vapply(used, function(m) k %in% names(ad[[m]]$params), TRUE)]; sp <- ad[[ms[1]]]$params[[k]]
    on <- which(vapply(runs, function(r) any(ms %in% r), TRUE)); v <- lapply(ctxs[on], function(cx) cx$settings[[k]] %||% sp$default)
    lab <- vapply(v, function(x) if (identical(sp$type, "enum")) { z <- unname(sp$value_labels[as.character(x)]); if (length(z) && !is.na(z)) as.character(z) else as.character(x) } else format(as.numeric(x), digits = 6), "")
    same <- function(a, b) if (identical(sp$type, "enum")) identical(as.character(a), as.character(b)) else isTRUE(all.equal(as.numeric(a), as.numeric(b)))
    st <- ctxs[[1]]$settings[[k]] %||% sp$default; differ <- !all(vapply(v, same, TRUE, b = v[[1]])) || (k %in% .SETTINGS_IN_TEXT && !same(v[[1]], st))
    if (!differ && (k %in% .SETTINGS_IN_TEXT || same(v[[1]], sp$default))) next
    who <- if (k %in% c("ci_level", "min_f")) "" else sprintf(" (%s)", paste(vapply(ms, nm, ""), collapse = ", "))
    lb <- sp$label; if (grepl("^[A-Z][a-z]", lb)) lb <- paste0(tolower(substr(lb, 1, 1)), substr(lb, 2, nchar(lb)))
    out <- c(out, sprintf("%s%s: %s", lb, who, if (!differ) lab[1] else paste(vapply(unique(lab), function(l) sprintf("%s for %s", l, paste(vapply(ctxs[on][lab == l], function(cx) sprintf("%s on %s", paste(unlist(cx$labels %||% cx$p$exName), collapse = ", "), cx$p$outName), ""), collapse = " and ")), ""), collapse = ", ")))
  }
  if (!length(out)) character() else sprintf("Settings changed from the defaults or different between the analyses, not stated above: %s.", paste(out, collapse = "; "))
}
.lvl <- function(l) vapply(as.numeric(l), function(v) format(round(100 * v, 3)), "")   # Round 134 (A-284): 98.33 and 99.5 as they were chosen
.pct <- function(l) paste0(.lvl(l), "%")
#' Round 131 (A-027): the words "95% CI" for the confidence level(s) really used; "CI" alone when the rows have different levels
.ci_head <- function(level) { l <- suppressWarnings(as.numeric(unlist(level))); l <- unique(round(l[is.finite(l)], 6)); if (!length(l)) "95% CI" else if (length(l) == 1L) paste(.pct(l), "CI") else "CI" }

# ---------- minimal ZIP writer (stored, no compression) ----------
.crc_tab <- local({
  tab <- integer(256); poly <- -306674912L   # 0xEDB88320 as a signed 32-bit integer
  for (n in 0:255) { cc <- n; for (k in 1:8) cc <- if (bitwAnd(cc, 1L) != 0L) bitwXor(poly, bitwShiftR(cc, 1L)) else bitwShiftR(cc, 1L); tab[n + 1L] <- cc }
  tab })
#' Round 119 (Phase D): the CRC-32 of a zip entry from digest's compiled code (the same value as the loop below, which is
#' kept for a runtime without digest); the loop took about 30 s for the Word files of a 9-pair package.
crc32_raw <- function(x) {
  if (requireNamespace("digest", quietly = TRUE)) { v <- as.numeric(paste0("0x", digest::digest(x, algo = "crc32", serialize = FALSE))); return(as.integer(if (v >= 2^31) v - 2^32 else v)) }
  crc32_loop(x) }
crc32_loop <- function(x) {
  cc <- -1L; b <- as.integer(x)
  for (i in seq_along(b)) cc <- bitwXor(.crc_tab[bitwAnd(bitwXor(cc, b[i]), 255L) + 1L], bitwShiftR(cc, 8L))
  bitwXor(cc, -1L)
}
.u16 <- function(x) writeBin(as.integer(x), raw(), size = 2L, endian = "little")
.u32 <- function(x) writeBin(as.integer(x), raw(), size = 4L, endian = "little")
.dos <- function(t = Sys.time()) { lt <- as.POSIXlt(t); list(time = lt$hour * 2048L + lt$min * 32L + lt$sec %/% 2L, date = max(0L, (lt$year + 1900L - 1980L)) * 512L + (lt$mon + 1L) * 32L + lt$mday) }
#' entries: named list, name = path inside the archive, value = raw vector.
zip_write <- function(path, entries) {
  d <- .dos(); con <- file(path, "wb"); on.exit(close(con)); off <- 0L; cen <- list()
  for (nm in names(entries)) {
    data <- entries[[nm]]; nmr <- charToRaw(enc2utf8(nm)); crc <- crc32_raw(data); n <- length(data)
    hdr <- c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), .u16(20L), .u16(2048L), .u16(0L), .u16(d$time), .u16(d$date), .u32(crc), .u32(n), .u32(n), .u16(length(nmr)), .u16(0L), nmr)
    writeBin(hdr, con); writeBin(data, con)
    cen[[length(cen) + 1L]] <- c(as.raw(c(0x50, 0x4b, 0x01, 0x02)), .u16(20L), .u16(20L), .u16(2048L), .u16(0L), .u16(d$time), .u16(d$date), .u32(crc), .u32(n), .u32(n),
                                 .u16(length(nmr)), .u16(0L), .u16(0L), .u16(0L), .u16(0L), .u32(0L), .u32(off), nmr)
    off <- off + length(hdr) + n
  }
  cd <- do.call(c, cen); writeBin(cd, con)
  writeBin(c(as.raw(c(0x50, 0x4b, 0x05, 0x06)), .u16(0L), .u16(0L), .u16(length(cen)), .u16(length(cen)), .u32(length(cd)), .u32(off), .u16(0L)), con)
  invisible(path)
}
.txt <- function(x) charToRaw(enc2utf8(paste(x, collapse = "\n")))
.file_raw <- function(f) readBin(f, "raw", file.info(f)$size)

# ---------- minimal DOCX writer ----------
# Round 136 (A-532): column widths in twips; no column is narrower than its longest word or number when the page allows it ("1.88" and "e-74" stood on two lines)
.docx_widths <- function(d, wts, total = 9298) { w <- total * wts / sum(wts); lw <- function(x) max(0, nchar(unlist(strsplit(as.character(x[!is.na(x)]), "[ \n]+"))))
  need <- vapply(names(d), function(n) 230 + max(104 * min(26, lw(d[[n]])), 112 * min(26, lw(n))), 1); if (sum(need) >= total) { k <- length(need); f <- (total - 230 * k) / (sum(need) - 230 * k); z <- max(14, floor(18 * f)); return(structure(unname(round(230 + (need - 230) * f)), sz = z)) }   # Round 136 (A-565): a smaller letter instead of a broken word
  for (i in 1:20) { lo <- w < need; if (!any(lo)) break; w[lo] <- need[lo]; fr <- w > need; if (!any(fr)) break; w[fr] <- need[fr] + (w[fr] - need[fr]) * max(0, total - sum(need[!fr]) - sum(need[fr])) / sum(w[fr] - need[fr]) }
  unname(round(total * w / sum(w))) }
# blocks: list of list(type = "h1"|"h2"|"p"|"title"|"note"|"table"|"image", ...)
docx_write <- function(path, blocks) {
  media <- list(); rels <- character(); body <- character()
  para <- function(txt, style = NULL, bold = FALSE, italic = FALSE, keep = FALSE) { rp <- if (bold || italic) sprintf("<w:rPr>%s%s</w:rPr>", if (bold) "<w:b/>" else "", if (italic) "<w:i/>" else "") else ""
    sprintf("<w:p>%s<w:r>%s<w:t xml:space=\"preserve\">%s</w:t></w:r></w:p>", if (!is.null(style)) sprintf("<w:pPr><w:pStyle w:val=\"%s\"/></w:pPr>", style) else if (keep) "<w:pPr><w:keepLines/></w:pPr>" else "", rp, .xe_sup(txt, rp)) }
  blocks <- Filter(Negate(is.null), blocks); for (i in seq_along(blocks)) { b <- blocks[[i]]; if (b$type == "image" && i < length(blocks) && isTRUE(blocks[[i + 1L]]$type %in% c("p", "note"))) b$cap <- blocks[[i + 1L]]$text   # Round 136 (A-565): a figure and its caption stay on one page
    body <- c(body, switch(b$type,
      title = para(b$text, "Title"), h1 = para(b$text, "Heading1"), h2 = para(b$text, "Heading2"), p = para(b$text, keep = i > 1L && identical(blocks[[i - 1L]]$type, "image")), note = para(b$text, italic = TRUE),
      table = {
        d <- b$data; cell <- function(v, hdr = FALSE) sprintf("<w:tc><w:tcPr><w:tcW w:w=\"0\" w:type=\"auto\"/></w:tcPr><w:p><w:r>%s<w:t xml:space=\"preserve\">%s</w:t></w:r></w:p></w:tc>", if (hdr) "<w:rPr><w:b/></w:rPr>" else "", .xe(v))
        wts <- if (!is.null(b$widths)) b$widths else vapply(names(d), function(n) max(nchar(n) + 3, min(24, max(nchar(as.character(d[[n]])), na.rm = TRUE))), 1); wd <- .docx_widths(d, wts)   # widths: optional relative column widths
        cell <- function(v, w, hdr = FALSE) sprintf("<w:tc><w:tcPr><w:tcW w:w=\"%d\" w:type=\"dxa\"/></w:tcPr><w:p><w:pPr><w:spacing w:after=\"0\"/></w:pPr><w:r><w:rPr>%s<w:sz w:val=\"%d\"/></w:rPr><w:t xml:space=\"preserve\">%s</w:t></w:r></w:p></w:tc>", w, if (hdr) "<w:b/>" else "", as.integer(attr(wd, "sz") %||% 18), .xe(v))
        rows <- c(sprintf("<w:tr><w:trPr><w:cantSplit/><w:tblHeader/></w:trPr>%s</w:tr>", paste(vapply(seq_along(d), function(j) cell(names(d)[j], wd[j], TRUE), ""), collapse = "")),
                  vapply(seq_len(nrow(d)), function(i) sprintf("<w:tr>%s</w:tr>", paste(vapply(seq_along(d), function(j) cell(d[[j]][i], wd[j]), ""), collapse = "")), ""))
        paste0("<w:tbl><w:tblPr><w:tblStyle w:val=\"TableGrid\"/><w:tblW w:w=\"9298\" w:type=\"dxa\"/><w:tblLayout w:type=\"fixed\"/></w:tblPr><w:tblGrid>", paste(sprintf("<w:gridCol w:w=\"%d\"/>", wd), collapse = ""), "</w:tblGrid>", paste(rows, collapse = ""), "</w:tbl>", "<w:p/>")
      },
      image = {
        k <- length(media) + 1L; media[[sprintf("word/media/image%d.png", k)]] <- .file_raw(b$file); rid <- sprintf("rId%d", 100L + k)
        rels <- c(rels, sprintf("<Relationship Id=\"%s\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/image\" Target=\"media/image%d.png\"/>", rid, k))
        fit <- min(1, 164 / b$width_mm, (235 - min(110, if (is.null(b$cap)) 0 else 8 + 5.6 * ceiling(nchar(b$cap) / 95))) / b$height_mm); cx <- round(b$width_mm * fit * 36000); cy <- round(b$height_mm * fit * 36000)   # Round 134 (A-076): Word cuts what does not fit on the page
        sprintf("<w:p><w:pPr><w:keepNext/></w:pPr><w:r><w:drawing><wp:inline distT=\"0\" distB=\"0\" distL=\"0\" distR=\"0\"><wp:extent cx=\"%d\" cy=\"%d\"/><wp:docPr id=\"%d\" name=\"Figure %d\" descr=\"%s\"/><a:graphic xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:pic xmlns:pic=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:nvPicPr><pic:cNvPr id=\"%d\" name=\"image%d.png\"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed=\"%s\"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"%d\" cy=\"%d\"/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>", cx, cy, k, k, .xe(b$alt %||% "Figure"), k, k, rid, cx, cy)
      }, ""))
  }
  doc <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\" xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\"><w:body>", paste(body, collapse = ""), "<w:sectPr><w:pgSz w:w=\"11906\" w:h=\"16838\"/><w:pgMar w:top=\"1440\" w:right=\"1304\" w:bottom=\"1440\" w:left=\"1304\" w:header=\"708\" w:footer=\"708\" w:gutter=\"0\"/></w:sectPr></w:body></w:document>")
  sty <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\" w:cs=\"Calibri\"/><w:sz w:val=\"22\"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after=\"120\" w:line=\"276\" w:lineRule=\"auto\"/></w:pPr></w:pPrDefault></w:docDefaults><w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/></w:style><w:style w:type=\"paragraph\" w:styleId=\"Title\"><w:name w:val=\"Title\"/><w:basedOn w:val=\"Normal\"/><w:pPr><w:spacing w:after=\"240\"/></w:pPr><w:rPr><w:b/><w:sz w:val=\"40\"/></w:rPr></w:style><w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/><w:basedOn w:val=\"Normal\"/><w:pPr><w:keepNext/><w:spacing w:before=\"360\" w:after=\"120\"/><w:outlineLvl w:val=\"0\"/></w:pPr><w:rPr><w:b/><w:sz w:val=\"30\"/></w:rPr></w:style><w:style w:type=\"paragraph\" w:styleId=\"Heading2\"><w:name w:val=\"heading 2\"/><w:basedOn w:val=\"Normal\"/><w:pPr><w:keepNext/><w:spacing w:before=\"240\" w:after=\"80\"/><w:outlineLvl w:val=\"1\"/></w:pPr><w:rPr><w:b/><w:sz w:val=\"25\"/></w:rPr></w:style><w:style w:type=\"table\" w:styleId=\"TableGrid\"><w:name w:val=\"Table Grid\"/><w:tblPr><w:tblBorders><w:top w:val=\"single\" w:sz=\"4\" w:color=\"999999\"/><w:left w:val=\"single\" w:sz=\"4\" w:color=\"999999\"/><w:bottom w:val=\"single\" w:sz=\"4\" w:color=\"999999\"/><w:right w:val=\"single\" w:sz=\"4\" w:color=\"999999\"/><w:insideH w:val=\"single\" w:sz=\"4\" w:color=\"999999\"/><w:insideV w:val=\"single\" w:sz=\"4\" w:color=\"999999\"/></w:tblBorders><w:tblCellMar><w:left w:w=\"80\" w:type=\"dxa\"/><w:right w:w=\"80\" w:type=\"dxa\"/></w:tblCellMar></w:tblPr></w:style></w:styles>"
  ct <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Default Extension=\"png\" ContentType=\"image/png\"/><Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/><Override PartName=\"/word/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml\"/></Types>"
  rr <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/></Relationships>"
  dr <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles\" Target=\"styles.xml\"/>", paste(rels, collapse = ""), "</Relationships>")
  zip_write(path, c(list(`[Content_Types].xml` = .txt(ct), `_rels/.rels` = .txt(rr), `word/document.xml` = .txt(doc), `word/styles.xml` = .txt(sty), `word/_rels/document.xml.rels` = .txt(dr)), media))
}

# ---------- minimal XLSX writer ----------
.col_letter <- function(i) { s <- ""; while (i > 0) { r <- (i - 1L) %% 26L; s <- paste0(intToUtf8(65L + r), s); i <- (i - 1L) %/% 26L }; s }
xlsx_write <- function(path, sheets) {
  nm <- vapply(names(sheets), function(n) substr(gsub("[\\[\\]:*?/\\\\]", " ", n), 1, 31), ""); nm <- make.unique(nm, sep = " ")
  sheet_xml <- function(d) {
    cells <- function(vals, r) paste0("<row r=\"", r, "\">", paste(vapply(seq_along(vals), function(j) {
      v <- vals[[j]]; ref <- paste0(.col_letter(j), r)
      if (is.numeric(v) && length(v) == 1L && is.finite(v)) sprintf("<c r=\"%s\"><v>%s</v></c>", ref, sprintf("%.15g", v))
      else if (is.logical(v) && length(v) == 1L && !is.na(v)) sprintf("<c r=\"%s\" t=\"b\"><v>%d</v></c>", ref, as.integer(v))
      else if (length(v) == 1L && !is.na(v)) sprintf("<c r=\"%s\" t=\"inlineStr\"><is><t xml:space=\"preserve\">%s</t></is></c>", ref, .xe(v)) else sprintf("<c r=\"%s\"/>", ref)
    }, ""), collapse = ""), "</row>")
    # Round 130 (A-022): also p_A, p_B, ivw_p_without, p_bonferroni and q_bh; and a bootstrap P below its resolution is "< 0.001" (1 / draws), not "< 1e-300"
    pcol <- grepl("^(p|pval|p_value|q_bh|.*_p)(_A|_B|_without|_bonferroni)?$", names(d), ignore.case = TRUE) & vapply(d, is.numeric, TRUE)   # Round 118 (I-107): a P that underflowed to 0 is "< 1e-300", never 0
    for (j in which(pcol)) { x <- d[[j]]; rn <- sub("^p", "p_resolution", names(d)[j]); rs <- if (grepl("^p(_A|_B)?$", names(d)[j]) && rn %in% names(d)) suppressWarnings(as.numeric(d[[rn]])) else rep(NA_real_, length(x))
      lo <- !is.na(x) & is.finite(rs) & x < rs; z0 <- !is.na(x) & x == 0 & !lo
      if (any(lo | z0)) { y <- as.list(x); y[z0] <- "< 1e-300"; y[lo] <- paste("<", vapply(rs[lo], format, "")); d[[j]] <- I(y) } }
    rows <- c(cells(as.list(names(d)), 1L), vapply(seq_len(nrow(d)), function(i) cells(lapply(d, function(col) col[[i]]), i + 1L), ""))
    cw <- vapply(seq_along(d), function(j) min(60, max(10, nchar(names(d)[j]) + 3, suppressWarnings(max(nchar(as.character(d[[j]])), na.rm = TRUE)) + 2)), 1)
    colsxml <- paste0("<cols>", paste(sprintf("<col min=\"%d\" max=\"%d\" width=\"%.1f\" customWidth=\"1\"/>", seq_along(cw), seq_along(cw), cw), collapse = ""), "</cols>")
    paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetViews><sheetView workbookViewId=\"0\"><pane ySplit=\"1\" topLeftCell=\"A2\" activePane=\"bottomLeft\" state=\"frozen\"/></sheetView></sheetViews>", colsxml, "<sheetData>", paste(rows, collapse = ""), "</sheetData></worksheet>")
  }
  n <- length(sheets)
  ct <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Override PartName=\"/xl/workbook.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml\"/>", paste(sprintf("<Override PartName=\"/xl/worksheets/sheet%d.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml\"/>", seq_len(n)), collapse = ""), "</Types>")
  rr <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"xl/workbook.xml\"/></Relationships>"
  wb <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\"><sheets>", paste(sprintf("<sheet name=\"%s\" sheetId=\"%d\" r:id=\"rId%d\"/>", .xe(nm), seq_len(n), seq_len(n)), collapse = ""), "</sheets></workbook>")
  wr <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">", paste(sprintf("<Relationship Id=\"rId%d\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet\" Target=\"worksheets/sheet%d.xml\"/>", seq_len(n), seq_len(n)), collapse = ""), "</Relationships>")
  ent <- c(list(`[Content_Types].xml` = .txt(ct), `_rels/.rels` = .txt(rr), `xl/workbook.xml` = .txt(wb), `xl/_rels/workbook.xml.rels` = .txt(wr)),
           setNames(lapply(sheets, function(d) .txt(sheet_xml(d))), sprintf("xl/worksheets/sheet%d.xml", seq_len(n))))
  zip_write(path, ent)
}

# ---------- references (verified against PubMed records) ----------
REFS <- list(
  lloydjones2018 = list(pmid = "29429966", key = "LloydJones2018", authors = "Lloyd-Jones LR, Robinson MR, Yang J, Visscher PM.", title = "Transformation of summary statistics from linear mixed model association on all-or-none traits to odds ratio", journal = "Genetics", year = "2018", vol = "208", pages = "1397-1408", doi = "10.1534/genetics.117.300360"),
  hemani2018 = list(pmid = "29846171", key = "Hemani2018", authors = "Hemani G, Zheng J, Elsworth B, et al.", title = "The MR-Base platform supports systematic causal inference across the human phenome", journal = "eLife", year = "2018", vol = "7", pages = "e34408", doi = "10.7554/eLife.34408"),
  burgess2013 = list(pmid = "24114802", key = "Burgess2013", authors = "Burgess S, Butterworth A, Thompson SG.", title = "Mendelian randomization analysis with multiple genetic variants using summarized data", journal = "Genet Epidemiol", year = "2013", vol = "37", pages = "658-665", doi = "10.1002/gepi.21758"),
  bowden2015 = list(pmid = "26050253", key = "Bowden2015", authors = "Bowden J, Davey Smith G, Burgess S.", title = "Mendelian randomization with invalid instruments: effect estimation and bias detection through Egger regression", journal = "Int J Epidemiol", year = "2015", vol = "44", pages = "512-525", doi = "10.1093/ije/dyv080"),
  bowden2016 = list(pmid = "27061298", key = "Bowden2016", authors = "Bowden J, Davey Smith G, Haycock PC, Burgess S.", title = "Consistent estimation in Mendelian randomization with some invalid instruments using a weighted median estimator", journal = "Genet Epidemiol", year = "2016", vol = "40", pages = "304-314", doi = "10.1002/gepi.21965"),
  hartwig2017 = list(pmid = "29040600", key = "Hartwig2017", authors = "Hartwig FP, Davey Smith G, Bowden J.", title = "Robust inference in summary data Mendelian randomization via the zero modal pleiotropy assumption", journal = "Int J Epidemiol", year = "2017", vol = "46", pages = "1985-1998", doi = "10.1093/ije/dyx102"),
  burgess2023 = list(pmid = "32760811", key = "Burgess2023", authors = "Burgess S, Davey Smith G, Davies NM, et al.", title = "Guidelines for performing Mendelian randomization investigations: update for summer 2023", journal = "Wellcome Open Res", year = "2023", vol = "4", pages = "186", doi = "10.12688/wellcomeopenres.15555.3"),
  skrivankova2021 = list(pmid = "34698778", key = "Skrivankova2021", authors = "Skrivankova VW, Richmond RC, Woolf BAR, et al.", title = "Strengthening the reporting of observational studies in epidemiology using Mendelian randomization: the STROBE-MR statement", journal = "JAMA", year = "2021", vol = "326", pages = "1614-1621", doi = "10.1001/jama.2021.18236"))
METHOD_REFS <- list(ivw_steiger = "hemani2017", bwmr = "zhao2020bwmr", grip = "dudbridge2025", mrmix = "qi2019", egger_boot = "bowden2015", pwm = "bowden2016", smode_nome = "hartwig2017", wmode_nome = "hartwig2017", rucker = c("bowden2017", "bowden2018het"), sign = "hemani2018", maxlik = "burgess2013", mbe = "hartwig2017", cml = "xue2021", robust_ivw = "rees2019", pivw = "xu2023", cook = "cook1977", studres = "beckman1983", mrclust = "foley2021", gsmr = "zhu2018", grapple = "wang2021grapple", mvgrapple = "wang2021grapple", ppmr = "yuan2020", egger_rob = "rees2019", hetpen = "burgess2018hetpen", clr = "wang2022clr", mvivwme = "zhu2022mvme", mvgmm = "patel2023", mvcml = "lin2023", mvivw = c("sanderson2019", "sanderson2021"), mvegger = "rees2017", mvmedian = "grant2021", mvlasso = "grant2021", mvqhet = "sanderson2021", ivw_mre = c("burgess2013", "bowden2017"), divw = "ye2021", raps = "zhao2020", conmix = "burgess2020", lasso = "rees2019", egger_simex = c("bowden2016i2", "lederer2006"), egger = "bowden2015", wm = "bowden2016", smed = "bowden2016", mode = "hartwig2017", smode = "hartwig2017", presso = "verbanck2018", radial = "bowden2018", radegger = "bowden2018", steiger = "hemani2017")
REFS$burgess2016ov <- list(pmid = "27625185", key = "Burgess2016Overlap", authors = "Burgess S, Davies NM, Thompson SG.", title = "Bias due to participant overlap in two-sample Mendelian randomization", journal = "Genet Epidemiol", year = "2016", vol = "40", pages = "597-608", doi = "10.1002/gepi.21998")   # Round 117 (I-50)
REFS$bowden2016i2 <- list(pmid = "27616674", key = "Bowden2016I2", authors = "Bowden J, Del Greco M F, Minelli C, Davey Smith G, Sheehan NA, Thompson JR.", title = "Assessing the suitability of summary data for two-sample Mendelian randomization analyses using MR-Egger regression: the role of the I2 statistic", journal = "Int J Epidemiol", year = "2016", vol = "45", pages = "1961-1974", doi = "10.1093/ije/dyw220")
REFS$burgess2020 <- list(pmid = "31953392", key = "Burgess2020", authors = "Burgess S, Foley CN, Allara E, Staley JR, Howson JMM.", title = "A robust and efficient method for Mendelian randomization with hundreds of genetic variants", journal = "Nat Commun", year = "2020", vol = "11", pages = "376", doi = "10.1038/s41467-019-14156-4")
# Round 50: multivariable MR (PMIDs checked in PubMed on 2026-11-18).
REFS$sanderson2019 <- list(pmid = "30535378", key = "Sanderson2019", authors = "Sanderson E, Davey Smith G, Windmeijer F, Bowden J.", title = "An examination of multivariable Mendelian randomization in the single-sample and two-sample summary data settings", journal = "Int J Epidemiol", year = "2019", vol = "48", pages = "713-727", doi = "10.1093/ije/dyy262")
REFS$sanderson2021 <- list(pmid = "34338327", key = "Sanderson2021", authors = "Sanderson E, Spiller W, Bowden J.", title = "Testing and correcting for weak and pleiotropic instruments in two-sample multivariable Mendelian randomization", journal = "Stat Med", year = "2021", vol = "40", pages = "5434-5452", doi = "10.1002/sim.9133")
REFS$burgess2017 <- list(pmid = "28835472", key = "Burgess2017", authors = "Burgess S, Thompson DJ, Rees JMB, Day FR, Perry JR, Ong KK.", title = "Dissecting causal pathways using Mendelian randomization with summarized genetic data: application to age at menarche and risk of breast cancer", journal = "Genetics", year = "2017", vol = "207", pages = "481-487", doi = "10.1534/genetics.117.300191")   # Round 116 (I-22)
# Round 134 (A-153): the sources of Rucker's framework, the modified second-order weights and MVMR-IVW with measurement error (PubMed and Crossref, 31 December 2026)
REFS$bowden2017 <- list(pmid = "28114746", key = "Bowden2017", authors = "Bowden J, Del Greco M F, Minelli C, Davey Smith G, Sheehan N, Thompson J.", title = "A framework for the investigation of pleiotropy in two-sample summary data Mendelian randomization", journal = "Stat Med", year = "2017", vol = "36", pages = "1783-1802", doi = "10.1002/sim.7221")
REFS$bowden2019 <- list(pmid = "30561657", key = "Bowden2019", authors = "Bowden J, Del Greco M F, Minelli C, et al.", title = "Improving the accuracy of two-sample summary-data Mendelian randomization: moving beyond the NOME assumption", journal = "Int J Epidemiol", year = "2019", vol = "48", pages = "728-742", doi = "10.1093/ije/dyy258")
REFS$zhu2022mvme <- list(pmid = "", key = "Zhu2022", authors = "Zhu J, Burgess S, Grant AJ.", title = "Bias in multivariable Mendelian randomization studies due to measurement error on exposures", journal = "arXiv", year = "2022", vol = "", pages = "2203.08668", doi = "10.48550/arXiv.2203.08668")
# Round 134 (A-160): the population of the LD panel behind GSMR or PPMR, from the results themselves (" European (EUR)"); "" for results saved before
.ld_panel_txt <- function(ctxs, m) { n <- unique(unlist(lapply(ctxs, function(cx) vapply(Filter(function(d) identical(as.character(d$method), m) && identical(d$name, "ld_panel"), cx$pay$diagnostics %||% list()), function(d) as.character(d$note %||% ""), "")))); if (length(n)) paste0(" ", paste(n, collapse = " and ")) else "" }
REFS$carter2021 <- list(pmid = "33961203", key = "Carter2021", authors = "Carter AR, Sanderson E, Hammerton G, Richmond RC, Davey Smith G, Heron J, Taylor AE, Davies NM, Howe LD.", title = "Mendelian randomisation for mediation analysis: current methods and challenges for implementation", journal = "Eur J Epidemiol", year = "2021", vol = "36", pages = "465-478", doi = "10.1007/s10654-021-00757-1")
REFS$carter2019 <- list(pmid = "31122926", key = "Carter2019", authors = "Carter AR, Gill D, Davies NM, et al.", title = "Understanding the consequences of education inequality on cardiovascular disease: mendelian randomisation study", journal = "BMJ", year = "2019", vol = "365", pages = "l1855", doi = "10.1136/bmj.l1855")
REFS$bulik2015a <- list(pmid = "25642630", key = "BulikSullivan2015a", authors = "Bulik-Sullivan BK, Loh PR, Finucane HK, et al.", title = "LD Score regression distinguishes confounding from polygenicity in genome-wide association studies", journal = "Nat Genet", year = "2015", vol = "47", pages = "291-295", doi = "10.1038/ng.3211")
REFS$bulik2015b <- list(pmid = "26414676", key = "BulikSullivan2015b", authors = "Bulik-Sullivan B, Finucane HK, Anttila V, et al.", title = "An atlas of genetic correlations across human diseases and traits", journal = "Nat Genet", year = "2015", vol = "47", pages = "1236-1241", doi = "10.1038/ng.3406")
REFS$grotzinger2019 <- list(pmid = "30962613", key = "Grotzinger2019", authors = "Grotzinger AD, Rhemtulla M, de Vlaming R, et al.", title = "Genomic structural equation modelling provides insights into the multivariate genetic architecture of complex traits", journal = "Nat Hum Behav", year = "2019", vol = "3", pages = "513-525", doi = "10.1038/s41562-019-0566-x")
REFS$darrous2021 <- list(pmid = "34907193", key = "Darrous2021", authors = "Darrous L, Mounier N, Kutalik Z.", title = "Simultaneous estimation of bi-directional causal effects and heritable confounding from GWAS summary statistics", journal = "Nat Commun", year = "2021", vol = "12", pages = "7274", doi = "10.1038/s41467-021-26970-w")
REFS$mounier2023 <- list(pmid = "37036286", key = "Mounier2023", authors = "Mounier N, Kutalik Z.", title = "Bias correction for inverse variance weighting Mendelian randomization", journal = "Genet Epidemiol", year = "2023", vol = "47", pages = "314-331", doi = "10.1002/gepi.22522")
REFS$morrison2020 <- list(pmid = "32451458", key = "Morrison2020", authors = "Morrison J, Knoblauch N, Marcus JH, Stephens M, He X", title = "Mendelian randomization accounting for correlated and uncorrelated pleiotropic effects using genome-wide summary statistics", journal = "Nat Genet", year = "2020", vol = "52", pages = "740-747", doi = "10.1038/s41588-020-0631-4")
REFS$hu2022 <- list(pmid = "35787050", key = "Hu2022", authors = "Hu X, Zhao J, Lin Z, et al.", title = "Mendelian randomization for causal inference accounting for pleiotropy and sample structure using genome-wide summary statistics", journal = "Proc Natl Acad Sci U S A", year = "2022", vol = "119", pages = "e2106858119", doi = "10.1073/pnas.2106858119")
REFS$xue2022 <- list(pmid = "35576237", key = "Xue2022", authors = "Xue H, Pan W.", title = "Robust inference of bi-directional causal relationships in presence of correlated pleiotropy with GWAS summary data", journal = "PLoS Genet", year = "2022", vol = "18", pages = "e1010205", doi = "10.1371/journal.pgen.1010205")
REFS$zhao2020bwmr <- list(pmid = "31593215", key = "Zhao2020BWMR", authors = "Zhao J, Ming J, Hu X, Chen G, Liu J, Yang C.", title = "Bayesian weighted Mendelian randomization for causal inference based on summary statistics", journal = "Bioinformatics", year = "2020", vol = "36", pages = "1501-1508", doi = "10.1093/bioinformatics/btz749")
REFS$dudbridge2025 <- list(pmid = "41468517", key = "Dudbridge2025", authors = "Dudbridge F, Voller B, Woodward RM, Saxby KL, Frayling TM, Pilling LC, Bowden J.", title = "Getting to GRIPS with MR-Egger: modelling directional pleiotropy independently of allele coding", journal = "PLoS Genet", year = "2025", vol = "21", pages = "e1011967", doi = "10.1371/journal.pgen.1011967")
REFS$qi2019 <- list(pmid = "31028273", key = "Qi2019", authors = "Qi G, Chatterjee N.", title = "Mendelian randomization analysis using mixture models for robust and efficient estimation of causal effects", journal = "Nat Commun", year = "2019", vol = "10", pages = "1941", doi = "10.1038/s41467-019-09432-2")
REFS$burgess2017sens <- list(pmid = "27749700", key = "Burgess2017Sens", authors = "Burgess S, Bowden J, Fall T, Ingelsson E, Thompson SG.", title = "Sensitivity analyses for robust causal inference from Mendelian randomization analyses with multiple genetic variants", journal = "Epidemiology", year = "2017", vol = "28", pages = "30-42", doi = "10.1097/EDE.0000000000000559")
REFS$bowden2018het <- list(pmid = "30188969", key = "Bowden2018Het", authors = "Bowden J, Hemani G, Davey Smith G.", title = "Invited commentary: detecting individual and global horizontal pleiotropy in Mendelian randomization, a job for the humble heterogeneity statistic?", journal = "Am J Epidemiol", year = "2018", vol = "187", pages = "2681-2685", doi = "10.1093/aje/kwy185")
REFS$xue2021 <- list(pmid = "34214446", key = "Xue2021", authors = "Xue H, Shen X, Pan W.", title = "Constrained maximum likelihood-based Mendelian randomization robust to both correlated and uncorrelated pleiotropic effects", journal = "Am J Hum Genet", year = "2021", vol = "108", pages = "1251-1269", doi = "10.1016/j.ajhg.2021.05.014")
REFS$xu2023 <- list(pmid = "35942938", key = "Xu2023", authors = "Xu S, Wang P, Fung WK, Liu Z.", title = "A novel penalized inverse-variance weighted estimator for Mendelian randomization with applications to COVID-19 outcomes", journal = "Biometrics", year = "2023", vol = "79", pages = "2184-2195", doi = "10.1111/biom.13732")
REFS$burgess2018hetpen <- list(pmid = "29846613", key = "Burgess2018", authors = "Burgess S, Zuber V, Gkatzionis A, Foley CN.", title = "Modal-based estimation via heterogeneity-penalized weighting: model averaging for consistent and efficient estimation in Mendelian randomization when a plurality of candidate instruments are valid", journal = "Int J Epidemiol", year = "2018", vol = "47", pages = "1242-1254", doi = "10.1093/ije/dyy080")   # Round 109
REFS$wang2022clr <- list(pmid = "34213007", key = "Wang2022", authors = "Wang S, Kang H.", title = "Weak-instrument robust tests in two-sample summary-data Mendelian randomization", journal = "Biometrics", year = "2022", vol = "78", pages = "1699-1713", doi = "10.1111/biom.13524")   # Round 109
REFS$beckman1983 <- list(pmid = "", key = "Beckman1983", authors = "Beckman RJ, Cook RD.", title = "Outlier..........s", journal = "Technometrics", year = "1983", vol = "25", pages = "119-149", doi = "10.1080/00401706.1983.10487840")   # Round 118 (I-79, not in PubMed)
REFS$cook1977 <- list(pmid = "", key = "Cook1977", authors = "Cook RD.", title = "Detection of influential observation in linear regression", journal = "Technometrics", year = "1977", vol = "19", pages = "15-18", doi = "10.1080/00401706.1977.10489493")   # Round 109 (not in PubMed)
REFS$foley2021 <- list(pmid = "32915962", key = "Foley2021", authors = "Foley CN, Mason AM, Kirk PDW, Burgess S.", title = "MR-Clust: clustering of genetic variants in Mendelian randomization with similar causal estimates", journal = "Bioinformatics", year = "2021", vol = "37", pages = "531-541", doi = "10.1093/bioinformatics/btaa778")   # Round 109
REFS$zhu2018 <- list(pmid = "29335400", key = "Zhu2018", authors = "Zhu Z, Zheng Z, Zhang F, et al.", title = "Causal associations between risk factors and common diseases inferred from GWAS summary data", journal = "Nat Commun", year = "2018", vol = "9", pages = "224", doi = "10.1038/s41467-017-02317-2")   # Round 109
REFS$wang2021grapple <- list(pmid = "34157017", key = "Wang2021", authors = "Wang J, Zhao Q, Bowden J, et al.", title = "Causal inference for heritable phenotypic risk factors using heterogeneous genetic instruments", journal = "PLoS Genet", year = "2021", vol = "17", pages = "e1009575", doi = "10.1371/journal.pgen.1009575")   # Round 109
REFS$yuan2020 <- list(pmid = "32737316", key = "Yuan2020", authors = "Yuan Z, Zhu H, Zeng P, et al.", title = "Testing and controlling for horizontal pleiotropy with probabilistic Mendelian randomization in transcriptome-wide association studies", journal = "Nat Commun", year = "2020", vol = "11", pages = "3861", doi = "10.1038/s41467-020-17668-6")   # Round 109
REFS$patel2023 <- list(pmid = "37915953", key = "Patel2023", authors = "Patel A, Ye T, Xue H, et al.", title = "MendelianRandomization v0.9.0: updates to an R package for performing Mendelian randomization analyses using summarized data", journal = "Wellcome Open Res", year = "2023", vol = "8", pages = "449", doi = "10.12688/wellcomeopenres.19995.2")   # Round 109
REFS$lin2023 <- list(pmid = "36948188", key = "Lin2023", authors = "Lin Z, Xue H, Pan W.", title = "Robust multivariable Mendelian randomization based on constrained maximum likelihood", journal = "Am J Hum Genet", year = "2023", vol = "110", pages = "592-605", doi = "10.1016/j.ajhg.2023.02.014")
REFS$rees2017 <- list(pmid = "28960498", key = "Rees2017", authors = "Rees JMB, Wood AM, Burgess S.", title = "Extending the MR-Egger method for multivariable Mendelian randomization to correct for both measured and unmeasured pleiotropy", journal = "Stat Med", year = "2017", vol = "36", pages = "4705-4718", doi = "10.1002/sim.7492")
REFS$grant2021 <- list(pmid = "34342032", key = "Grant2021", authors = "Grant AJ, Burgess S.", title = "Pleiotropy robust methods for multivariable Mendelian randomization", journal = "Stat Med", year = "2021", vol = "40", pages = "5813-5830", doi = "10.1002/sim.9156")
REFS$slob2020 <- list(pmid = "32249995", key = "Slob2020", authors = "Slob EAW, Burgess S.", title = "A comparison of robust Mendelian randomization methods using summary data", journal = "Genet Epidemiol", year = "2020", vol = "44", pages = "313-329", doi = "10.1002/gepi.22295")
REFS$rees2019 <- list(pmid = "31545794", key = "Rees2019", authors = "Rees JMB, Wood AM, Dudbridge F, Burgess S.", title = "Robust methods in Mendelian randomization via penalization of heterogeneous causal estimates", journal = "PLoS One", year = "2019", vol = "14", pages = "e0222362", doi = "10.1371/journal.pone.0222362")
REFS$zhao2019 <- list(pmid = "31298269", key = "Zhao2019", authors = "Zhao Q, Chen Y, Wang J, Small DS.", title = "Powerful three-sample genome-wide design and robust statistical inference in summary-data Mendelian randomization", journal = "Int J Epidemiol", year = "2019", vol = "48", pages = "1478-1492", doi = "10.1093/ije/dyz142")
REFS$zhao2020 <- list(pmid = "", key = "Zhao2020", authors = "Zhao Q, Wang J, Hemani G, Bowden J, Small DS.", title = "Statistical inference in two-sample summary-data Mendelian randomization using robust adjusted profile score", journal = "Ann Stat", year = "2020", vol = "48", pages = "1742-1769", doi = "10.1214/19-AOS1866")
REFS$ye2021 <- list(pmid = "", key = "Ye2021", authors = "Ye T, Shao J, Kang H.", title = "Debiased inverse-variance weighted estimator in two-sample summary-data Mendelian randomization", journal = "Ann Stat", year = "2021", vol = "49", pages = "2079-2100", doi = "10.1214/20-AOS2027")
REFS$hemani2017 <- list(pmid = "29149188", key = "Hemani2017", authors = "Hemani G, Tilling K, Davey Smith G.", title = "Orienting the causal relationship between imprecisely measured traits using GWAS summary data", journal = "PLoS Genet", year = "2017", vol = "13", pages = "e1007081", doi = "10.1371/journal.pgen.1007081")
REFS$skrivankova2021ee <- list(pmid = "34702754", key = "Skrivankova2021EE", authors = "Skrivankova VW, Richmond RC, Woolf BAR, et al.", title = "Strengthening the reporting of observational studies in epidemiology using mendelian randomisation (STROBE-MR): explanation and elaboration", journal = "BMJ", year = "2021", vol = "375", pages = "n2233", doi = "10.1136/bmj.n2233")
REFS$chang2015 <- list(pmid = "25722852", key = "Chang2015", authors = "Chang CC, Chow CC, Tellier LC, Vattikuti S, Purcell SM, Lee JJ.", title = "Second-generation PLINK: rising to the challenge of larger and richer datasets", journal = "Gigascience", year = "2015", vol = "4", pages = "7", doi = "10.1186/s13742-015-0047-8")
REFS$kgp2015 <- list(pmid = "26432245", key = "1000Genomes2015", authors = "1000 Genomes Project Consortium, Auton A, Brooks LD, et al.", title = "A global reference for human genetic variation", journal = "Nature", year = "2015", vol = "526", pages = "68-74", doi = "10.1038/nature15393")
REFS$burgess2018 <- list(pmid = "30039250", key = "BurgessLabrecque2018", authors = "Burgess S, Labrecque JA.", title = "Mendelian randomization with a binary exposure variable: interpretation and presentation of causal estimates", journal = "Eur J Epidemiol", year = "2018", vol = "33", pages = "947-952", doi = "10.1007/s10654-018-0424-6")
REFS$lee2012 <- list(pmid = "22714935", key = "Lee2012", authors = "Lee SH, Goddard ME, Wray NR, Visscher PM.", title = "A better coefficient of determination for genetic profile analysis", journal = "Genet Epidemiol", year = "2012", vol = "36", pages = "214-224", doi = "10.1002/gepi.21614")
REFS$verbanck2018 <- list(pmid = "29686387", key = "Verbanck2018", authors = "Verbanck M, Chen CY, Neale B, Do R.", title = "Detection of widespread horizontal pleiotropy in causal relationships inferred from Mendelian randomization between complex traits and diseases", journal = "Nat Genet", year = "2018", vol = "50", pages = "693-698", doi = "10.1038/s41588-018-0099-7")
REFS$bowden2018 <- list(pmid = "29961852", key = "Bowden2018", authors = "Bowden J, Spiller W, Del Greco M F, et al.", title = "Improving the visualization, interpretation and analysis of two-sample summary data Mendelian randomization via the Radial plot and Radial regression", journal = "Int J Epidemiol", year = "2018", vol = "47", pages = "1264-1278", doi = "10.1093/ije/dyy101")
.has_pmid <- function(r) !is.null(r$pmid) && nzchar(r$pmid)   # Round 37: journals outside PubMed (for example Ann Stat) have no PMID
ref_text <- function(r) { nz <- function(x) length(x) == 1L && !is.na(x) && nzchar(as.character(x))   # Round 116 (I-13): GWAS entries may lack journal, volume, pages or DOI
  yv <- paste0(r$year, if (nz(r$vol)) paste0(";", r$vol) else "", if (nz(r$pages)) paste0(":", r$pages) else "")
  paste0(r$authors, " ", r$title, ".", if (nz(r$journal)) paste0(" ", r$journal, ".") else "", " ", yv, if (endsWith(yv, ".")) "" else ".", if (nz(r$doi)) paste0(" doi:", r$doi, ".") else "", if (.has_pmid(r)) sprintf(" PMID %s.", r$pmid) else "") }
#' Round 136 (A-538): "Hemani G, Zheng J, et al." as names of a reference manager: "Hemani, G." ("Hemani G" was read as the family name G)
.ref_names <- function(a) { a <- trimws(strsplit(gsub("\\.$", "", a), ", ", fixed = TRUE)[[1]]); et <- grepl("^et al", a); m <- regmatches(a, regexec("^(.*[a-z].*?) ([A-Z]{1,4}(?: [A-Z]{1,3})*)$", a, perl = TRUE))
  nm <- vapply(seq_along(a), function(i) if (length(m[[i]]) == 3L) sprintf("%s, %s", m[[i]][2], paste0(strsplit(gsub(" ", "", m[[i]][3]), "")[[1]], ".", collapse = " ")) else a[i], ""); list(names = nm[!et], person = lengths(m)[!et] == 3L, more = any(et)) }
.ref_has <- function(x) length(x) == 1L && !is.na(x) && nzchar(x) && !(x %in% "n.d.")
refs_bibtex <- function(ids) paste(vapply(ids, function(i) { r <- REFS[[i]]; n <- .ref_names(r$authors); au <- paste(c(ifelse(n$person, n$names, paste0("{", n$names, "}")), if (n$more) "others"), collapse = " and ")
  f <- c(author = au, title = r$title, journal = r$journal, year = r$year, volume = r$vol, pages = gsub("-", "--", r$pages %||% ""), doi = r$doi, note = if (.has_pmid(r)) paste("PMID", r$pmid)); f <- f[vapply(f, .ref_has, TRUE)]
  sprintf("@article{%s,\n%s\n}\n", r$key, paste(sprintf("  %s = {%s}", names(f), f), collapse = ",\n")) }, ""), collapse = "\n")
refs_ris <- function(ids) paste(vapply(ids, function(i) { r <- REFS[[i]]; n <- .ref_names(r$authors); ln <- function(k, v) if (.ref_has(v)) sprintf("%s  - %s", k, v)
  paste(c("TY  - JOUR", sprintf("AU  - %s", n$names), ln("TI", r$title), ln("JO", r$journal), ln("PY", r$year), ln("VL", r$vol), ln("SP", r$pages), ln("DO", r$doi), if (.has_pmid(r)) ln("AN", r$pmid), "ER  - ", ""), collapse = "\n") }, ""), collapse = "\n")

# ---------- figures: one drawing function, written as PDF, SVG and PNG so they cannot disagree ----------
# Round 113: the forest axis follows the bulk of the intervals; an interval that runs further ends in an arrow at the axis edge, so one
# very wide interval (MR-Egger with few variants) no longer squeezes every other method into the middle. Works on the drawn scale
# (log for odds ratios), with the no-effect line always inside.
# Round 119 (I-370, Windows package 21 Dec): base R draws the x axis line only from the first to the last tick, so on a log axis the
# intervals below the first tick seemed to run off the axis; the line now spans the whole plot width
.axis_full <- function() { u <- graphics::par("usr")[1:2]; if (graphics::par("xlog")) u <- 10^u; graphics::axis(1, at = u, labels = FALSE, lwd.ticks = 0) }
#' Round 134 (A-257): the axis of odds ratios. axis() leaves out numbers from left to right, so "1", the value of no effect, could be missing; it is written first.
#' Round 134 (A-266): the numbers of an axis with as many digits as its steps need: with three digits 1.002, 1.004 and 1.006 read 1, 1 and 1.01.
.tick_text <- function(at) { u <- sort(unique(at))
  vapply(at, function(v) { o <- abs(u - v); o <- o[o > 0]; g <- if (length(o)) min(o) else Inf; k <- 3L; while (k < 10L && abs(signif(v, k) - v) > 0.02 * g) k <- k + 1L; v <- signif(v, k); format(v, digits = 15, scientific = v != 0 && (abs(v) < 1e-4 || abs(v) >= 1e6), drop0trailing = TRUE, trim = TRUE) }, "") }
#' Round 134 (A-257, A-277): writes the numbers of an axis, the one at the value of no effect first, each only where it does not touch another.
.axis_named <- function(at, lb, first) { graphics::axis(1, at = at, labels = FALSE); x <- graphics::grconvertX(at, "user", "inches"); w <- graphics::strwidth(lb, units = "inches") / 2 + graphics::strwidth("m", units = "inches") / 2; o <- order(vapply(at, function(z) which(c(abs(z - first) <= 1e-9, TRUE))[1], 1L), seq_along(at)); on <- integer()
  for (i in o) if (!length(on) || all(abs(x[on] - x[i]) >= w[on] + w[i])) on <- c(on, i)
  for (i in on) graphics::axis(1, at = at[i], labels = lb[i], tick = FALSE); invisible(at[on]) }
#' Round 134 (A-344): with estimates on one side of 1 and no number there (the only tick was too close to "1"), the reader could not tell their size. The axis is made
#' a little longer, up to the first round number that has room beside "1". Gives the limits and the added ticks; e: the estimates drawn.
.ratio_room <- function(xl, e) {
  W <- graphics::par("pin")[1]; sw <- function(s) graphics::strwidth(s, units = "inches"); e <- e[is.finite(e) & e > 0]; add <- numeric()
  if (!length(e) || !all(is.finite(xl)) || W <= 0) return(list(xl = xl, add = add)); need <- function(z) sw(.tick_text(c(z, 1))[1]) / 2 + sw("1") / 2 + 1.1 * sw("m")
  fits <- function(z, x) abs(log(z)) / diff(log(x)) * W / 1.08 >= need(z)
  for (s in c(-1, 1)) { if (!any(s * log(e) > 0.04 * diff(log(xl)))) next
    at <- grDevices::axisTicks(log10(xl), TRUE, nint = graphics::par("lab")[1]); at <- at[s * log(at) > 1e-9 & at >= xl[1] & at <= xl[2]]; if (length(at) && any(vapply(at, fits, TRUE, x = xl))) next
    for (z in (if (s < 0) c(.99, .98, .95, .9, .8, .7, .6, .5, .2, .1, .01) else c(1.01, 1.02, 1.05, 1.1, 1.2, 1.5, 2, 5, 10, 100))) { x <- range(c(xl, z * (1 + s * 0.005))); if (fits(z, x)) { xl <- x; add <- c(add, z); break } } }
  list(xl = xl, add = add) }
.ratio_axis <- function(add = numeric()) { at <- graphics::axTicks(1); if (length(add)) at <- sort(unique(c(at[vapply(at, function(z) all(abs(z / add - 1) > 1e-6), TRUE)], add))); u <- 10^graphics::par("usr")[1:2]; if (u[1] <= 1 && u[2] >= 1 && !any(abs(at - 1) < 1e-9)) at <- sort(c(at, 1))
  lb <- .tick_text(at)
  .axis_named(at, lb, c(1, add)) }
.forest_axis <- function(est) {
  rt <- isTRUE(est$ratio[1]); tr <- if (rt) log else identity
  E <- tr(est$estimate); L <- tr(est$ci_lower); H <- tr(est$ci_upper)
  full <- range(c(L, H, E, 0), na.rm = TRUE); hw <- stats::median(pmax(E - L, H - E), na.rm = TRUE)
  if (!is.finite(hw) || hw <= 0) hw <- diff(full) / 4
  lim <- c(max(full[1], min(c(E, 0), na.rm = TRUE) - 3 * hw), min(full[2], max(c(E, 0), na.rm = TRUE) + 3 * hw))
  # Round 134 (A-342): an interval that ends just past this range is drawn to its end; its arrow stood inside the axis, although nothing was cut
  z <- c(L, H); z <- z[is.finite(z)]; g <- 0.15 * diff(lim)
  repeat { m <- range(c(lim, z[z >= lim[1] - g & z <= lim[2] + g])); if (identical(m, lim)) break; lim <- m }
  list(lim = lim, cut_lo = is.finite(L) & L < lim[1] - 1e-12, cut_hi = is.finite(H) & H > lim[2] + 1e-12, ratio = rt)
}
#' Round 134 (A-057): the global test of MR-PRESSO points to pleiotropy but its outlier test names no variant: said in words, with what it means.
presso_no_outlier_text <- function(p, signif = 0.05, coarse = FALSE) {
  p <- suppressWarnings(as.numeric(p))[1]; signif <- suppressWarnings(as.numeric(signif))[1]; if (!isTRUE(p < signif)) return("")
  paste0("The global test of MR-PRESSO points to horizontal pleiotropy, but its outlier test named no single variant, so MR-PRESSO gives no corrected estimate. ",
    if (coarse) "The number of simulated datasets was too small for the outlier test to reach its threshold, so an outlier may have been missed." else "The pleiotropy may be spread over many variants; estimates of methods that allow for it, such as MR-Egger, the weighted median or MR-RAPS, should be compared with the IVW estimate.")
}
#' Round 113: ConMix with few variants can give an interval that reaches its own estimate (P = 1), because the likelihood is flat or
#' its search range is too narrow, and says so.
.dg1 <- function(pay, m, nm) { d <- Filter(function(d) identical(d$method, m) && identical(d$name, nm), pay$diagnostics %||% list()); if (length(d)) d[[1]] else NULL }
.dnum <- function(x) { x <- suppressWarnings(as.numeric(x %||% NA)); if (length(x)) x[1] else NA_real_ }
# Round 136 (A-522): I2 beside Q; a fixed-effect interval that heterogeneity makes too narrow is shown with the random-effects one
.i2_txt <- function(q) { v <- .dnum(q$value); k <- .dnum(q$df); if (!is.finite(v) || !is.finite(k) || v <= 0) "" else sprintf("; I\u00b2 = %.0f%%", 100 * max(0, (v - k) / v)) }
.fixed_het_txt <- function(cx, q, sc) { w <- .ivw_row(cx); v <- .dnum(q$value); k <- .dnum(q$df); p <- .dnum(q$p); s <- .dnum(w$se)
  if (is.null(w) || !identical(as.character(unlist(cx$settings$ivw_model %||% "mre_floor"))[1], "fixed") || !isTRUE(p < 0.05) || !isTRUE(v > k) || !is.finite(s)) return("")
  f <- sqrt(v / k); r <- w; r$se <- s * f; z <- stats::qnorm(1 - (1 - .dnum(w$ci_level)) / 2); r$ci_lower <- w$estimate - z * r$se; r$ci_upper <- w$estimate + z * r$se; r$p <- 2 * stats::pnorm(-abs(w$estimate / r$se)); r$p_resolution <- NA_real_
  sprintf(" The chosen fixed-effect model assumes that all variants share one effect, which this heterogeneity contradicts, so its interval is too narrow. With multiplicative random effects the standard error is %.1f times as large: %s.", f, .ci_phrase(r, sc)) }
# Round 136 (A-524): agreement of direction alone overstated the evidence
.agree_range <- function(cd, ratio) { e <- cd$estimate[is.finite(cd$estimate)]; if (length(e) < 2L) return(""); f <- function(x) if (ratio) exp(x) else x; ok <- is.finite(cd$ci_lower) & is.finite(cd$ci_upper); n0 <- sum(ok & cd$ci_lower <= 0 & cd$ci_upper >= 0)
  sprintf("; the estimates range from %s to %s, and %s of the %d confidence intervals include%s no effect", .fnum(f(min(e))), .fnum(f(max(e))), if (n0) n0 else "none", sum(ok), if (n0 == 1L) "s" else "") }
# Round 136 (A-525): what else in the same run points to directional pleiotropy
.egger_other <- function(cx) { b <- cx$est[cx$est$estimand == "pleiotropy_intercept" & cx$est$method %in% "egger_boot", , drop = FALSE]; q <- .dg1(cx$pay, "rucker", "q_diff"); m <- as.character(.dg1(cx$pay, "rucker", "rucker_model")$note %||% "")
  z <- c(if (nrow(b) && isTRUE(.dnum(b$p[1]) < 0.05)) sprintf("the intercept of the bootstrap MR-Egger was %s (P = %s)", .fnum(b$estimate[1], 4), .fp(.dnum(b$p[1]))), if (m %in% c("C", "D") && isTRUE(.dnum(q$p) < 0.05)) sprintf("Rucker's model selection preferred the MR-Egger model (P = %s for the difference in heterogeneity)", .fp(.dnum(q$p))))
  if (length(z)) sprintf(", but the evidence is mixed: %s", paste(z, collapse = " and ")) else ", which does not rule it out" }
# Round 136 (A-523): tests without an estimate were described in the Methods, and their results were in no text
.test_results_txt <- function(pay) { out <- character(); g <- function(nm) .dg1(pay, "clr", nm); iv <- function(d) { z <- as.character(d$note %||% ""); sub(";.*$", "", z) }
  if (!is.null(g("clr_interval"))) { ar <- g("clr_ar_interval"); k <- g("clr_k_interval"); out <- c(out, sprintf("Weak-instrument robust intervals (scale of beta): conditional likelihood ratio %s%s%s.", if (grepl("^no value", iv(g("clr_interval")))) "empty (no value is compatible with the data)" else iv(g("clr_interval")), if (is.null(k)) "" else paste("; Kleibergen", iv(k)), if (is.null(ar)) "" else if (isTRUE(.dnum(ar$value) == 0)) "; the Anderson-Rubin interval is empty, which means that no single effect fits all variants and that the assumption that all of them are valid does not hold" else paste("; Anderson-Rubin", iv(ar)))) }
  ds <- .dg1(pay, "presso", "presso_distortion"); if (is.finite(.dnum(ds$value)) && is.finite(.dnum(ds$p))) out <- c(out, sprintf("MR-PRESSO distortion test: leaving out the outliers changed the estimate by %s%% (P = %s).", .fnum(.dnum(ds$value), 1), .fp(.dnum(ds$p))))
  n <- .dnum(.dg1(pay, "mrclust", "mrclust_n_clusters")$value)
  if (is.finite(n)) { cl <- Filter(function(d) identical(d$method, "mrclust") && grepl("^mrclust_cluster_[0-9]+$", d$name), pay$diagnostics %||% list()); nn <- .dnum(.dg1(pay, "mrclust", "mrclust_null")$value); un <- .dnum(.dg1(pay, "mrclust", "mrclust_unassigned")$value)
    out <- c(out, if (n < 1 || !length(cl)) "MR-Clust found no cluster of variants with the same effect." else sprintf("MR-Clust found %d cluster%s of variants with the same effect: %s%s.%s", length(cl), if (length(cl) == 1L) "" else "s", paste(vapply(cl, function(d) sprintf("%s (%d variants)", .fnum(.dnum(d$value)), as.integer(.dnum(d$df))), ""), collapse = ", "), if (isTRUE(nn > 0) || isTRUE(un > 0)) sprintf("; %d variants were in the group without an effect and %d were not assigned", as.integer(max(0, nn, na.rm = TRUE)), as.integer(max(0, un, na.rm = TRUE))) else "", if (length(cl) > 1L) " More than one cluster suggests that the variants act through different mechanisms, so one causal effect may not describe them." else "")) }
  if (length(out)) paste0(" ", paste(out, collapse = " ")) else "" }
# Round 136 (A-535): the text gave "SD per SD" as a fact although SE, frequency and N of the instruments imply other standard deviations
.sd_fit_txt <- function(cx) { if (isTRUE(cx$simulated) || isTRUE(cx$mv)) return(""); w <- .ivw_row(cx); if (is.null(w)) return(""); v <- Filter(function(z) isTRUE(z$keep), cx$pay$variants %||% list()); if (length(v) < 20L) return("")
  g <- function(k) vapply(v, function(z) .dnum(z[[k]]), 0); sd1 <- function(b, s, f, n) { z <- sqrt(2 * f * (1 - f) * (n * s^2 + b^2)); z <- z[is.finite(z) & f > 0.01 & f < 0.99]; if (length(z) < 20L || stats::IQR(z) / stats::median(z) > 0.5) NA_real_ else stats::median(z) }
  isd <- function(id) identical(toupper(tryCatch(ds_identity(as.character(unlist(id))[1])$unit, error = function(e) "") %||% ""), "SD") && !tryCatch(.is_01(library_recipe(sub("^lib:", "", ds_lib_id(as.character(unlist(id))[1])))), error = function(e) FALSE); cont <- !identical(as.character(w$scale), "log_or")
  a <- if (isd(cx$p$ex)) sd1(g("bx"), g("sx"), g("eafx"), g("nx")) else NA_real_; b <- if (cont && isd(cx$out_id %||% cx$p$out)) sd1(g("by"), g("sy"), g("eafy"), g("ny")) else NA_real_; off <- function(x) isTRUE(x < 0.8 || x > 1.3); if (!off(a) && !off(b)) return("")
  z <- c(if (is.finite(a)) sprintf("%.2f for %s", a, cx$p$exName), if (is.finite(b)) sprintf("%.2f for %s", b, cx$p$outName))
  sprintf(" The effects were declared to be per standard deviation, but SE, allele frequency and N of the instruments imply a standard deviation of %s, not 1.%s The units should be checked in the source before the size of the effect is interpreted.", paste(z, collapse = " and "), if (cont && is.finite(a) && is.finite(b)) sprintf(" If these values are right, the IVW estimate in standard deviation units is %s instead of %s.", .fnum(w$estimate * a / b), .fnum(w$estimate)) else "") }
.conmix_note <- function(ce, pay) {
  e <- ce[ce$method == "conmix", , drop = FALSE]; if (!nrow(e)) return("")
  st <- Filter(function(d) identical(d$method, "conmix") && identical(d$name, "conmix_grid_step"), pay$diagnostics %||% list()); step <- if (length(st)) suppressWarnings(as.numeric(st[[1]]$value)) else 0.01
  if (!isTRUE(is.finite(step)) || step <= 0) step <- 0.01
  edge <- isTRUE(abs(e$ci_lower[1] - e$estimate[1]) < step / 2) || isTRUE(abs(e$ci_upper[1] - e$estimate[1]) < step / 2)
  if (!edge) "" else " The contamination mixture (ConMix) interval reaches its own estimate. This happens when its likelihood is flat or its search range is too narrow, typically with few variants; this estimate should be read with caution."
}
#' The caption's note on the intervals the forest axis cuts (same rule as .forest_axis; ce on its own scale).
.forest_cut_txt <- function(ce) {
  ax <- .forest_axis(data.frame(estimate = ce$estimate, ci_lower = ce$ci_lower, ci_upper = ce$ci_upper, ratio = FALSE)); cu <- ax$cut_lo | ax$cut_hi
  if (!any(cu)) return("")
  sprintf(" The %s of %s %s past the end of the axis and end%s in an arrow; the limits are in the table of estimates.", if (sum(cu) == 1L) "interval" else "intervals", paste(.short[ce$method[cu]], collapse = ", "), if (sum(cu) == 1L) "runs" else "run", if (sum(cu) == 1L) "s" else "")
}
#' Round 122 (I-448): text wrapped to a width in inches (current device and cex), at most nmax lines; a word wider than the line is split, and
#' a text that needs more lines ends in "...". The left and right parts of a long label stay readable: nothing runs past the image edge.
.wrap_in <- function(s, w, nmax = 2L, cex = 1) vapply(as.character(s), function(z) { if (is.na(z) || !nzchar(z)) return(z); z <- trimws(gsub("[[:space:]\u200b]+", " ", z, perl = TRUE)); sw <- function(v) graphics::strwidth(v, units = "inches", cex = cex)
  ws <- strsplit(z, " ", fixed = TRUE)[[1]]
  ws <- unlist(lapply(ws, function(x) { o <- character(); while (sw(x) > w && nchar(x) > 1L) { k <- max(1L, sum(vapply(seq_len(nchar(x)), function(i) sw(substr(x, 1L, i)) <= w, TRUE))); o <- c(o, substr(x, 1L, k)); x <- substr(x, k + 1L, nchar(x)) }; c(o, x) }))
  out <- character(); cur <- ""; for (x in ws) { cand <- if (nzchar(cur)) paste(cur, x) else x; if (nzchar(cur) && sw(cand) > w) { out <- c(out, cur); cur <- x } else cur <- cand }
  out <- c(out, cur); if (length(out) > nmax) { l <- out[nmax]; while (nchar(l) > 1L && sw(paste0(l, "...")) > w) l <- substr(l, 1L, nchar(l) - 1L); out <- c(out[seq_len(nmax - 1L)], paste0(sub("[ ,(]+$", "", l), "...")) }
  paste(out, collapse = "\n") }, "", USE.NAMES = FALSE)
#' Round 134 (A-086): the names of the rows. Two lines cut the method off at 85 mm ("Simulated exposure A (per unit):..." on three rows), so a name gets up
#' to four lines; if that is still too short, the middle is shortened and the method after the last ": " stays.
.forest_labs <- function(s) { s <- trimws(gsub("[[:space:]\u200b]+", " ", as.character(s), perl = TRUE)); w <- .forest_lab_w(); cutoff <- function(z, l) !is.na(z) && nzchar(z) && gsub("[[:space:]]", "", l, perl = TRUE) != gsub("[[:space:]]", "", z, perl = TRUE)
  n <- 2L; o <- .wrap_in(s, w, n); while (n < 4L && any(mapply(cutoff, s, o))) { n <- n + 1L; o <- .wrap_in(s, w, n) }
  for (i in which(mapply(cutoff, s, o))) { if (!grepl(": ", s[i], fixed = TRUE)) next; h <- sub("^(.*): .*$", "\\1", s[i]); tl <- sub("^.*: ", "", s[i]); k <- regexpr(" ([(]per (?:[^()]|([(](?:[^()]|(?2))*[)]))*[)])$", h, perl = TRUE)   # Round 134 (A-290): the unit was cut off with the name; (A-292): the three dots stay on one line
    u <- if (k > 0L) substring(h, k) else ""; if (nzchar(u)) h <- substr(h, 1L, k - 1L)
    while (nchar(h) > 8L) { h <- substr(h, 1L, nchar(h) - 3L); z <- paste0(sub("[ ,(]+$", "", h), "...", u, ": ", tl); l <- .wrap_in(z, w, n); if (!cutoff(z, l) && !grepl("[.]\n[.]|\n[.]{3}", l)) { o[i] <- l; break } } }
  o }
#' The width of a label in inches: at most 42 percent of the figure, and with its distance from the axis not more than half (its first letter was cut at 85 mm).
.forest_lab_w <- function() min(graphics::par("din")[1] * 0.42, graphics::par("din")[1] * 0.5 - graphics::par("cin")[2] * (graphics::par("mgp")[2] + 1.05))
#' Round 134 (A-129): a page that is only measured on, closed by the function it returns. It is a Cairo page, as the figures are: on a PDF page the letters
#' are 3 to 4 percent narrower, so a row name had one line less there than in the figure, and at 75 mm the names of two rows ran into each other.
.measure_page <- function(w = 7, h = 7, png = FALSE) { force(w); force(h); cur <- grDevices::dev.cur(); .fig_metric_reset(); f <- tempfile()   # Round 134 (A-291): after a PNG page the letters of an SVG page were at times taken as 4 times as high
  if (isTRUE(unname(capabilities("cairo"))) && tryCatch({ if (png) grDevices::png(f, width = w, height = h, units = "in", res = FIG_OPTS$dpi %||% 300, type = "cairo") else grDevices::svg(f, width = w, height = h); TRUE }, error = function(e) FALSE)) NULL else grDevices::pdf(NULL, width = w, height = h)
  d <- grDevices::dev.cur(); function() { if (d %in% grDevices::dev.list()) grDevices::dev.off(d); unlink(f); if (cur > 1L && cur %in% grDevices::dev.list()) grDevices::dev.set(cur); invisible() } }
FOREST_PAGE_MM <- 230   # Round 136 (A-499): what fits on a page of a journal with its legend
#' Height in mm. Round 134 (A-073): two-line labels and the lines of the axis title are measured as .draw_forest sets them (one line is 4 mm); a title
#' of three lines took the room of the rows, so the names of two exposures ran into each other in the multivariable plot at 140 mm.
.forest_mm <- function(est, w = 160) {
  w <- w %||% 160; max(.forest_mm1(est, w, FALSE), .forest_mm1(est, w, TRUE))   # Round 134 (A-129): the PNG can need a line more than the SVG
}
.forest_mm1 <- function(est, w, png) {
  done <- .measure_page(w / 25.4, 20, png); on.exit(done())
  graphics::par(mar = c(3.4, 8.6, 1.4, 1.2), mgp = c(1.9, 0.6, 0), cex = 0.78)
  lb <- .forest_labs(est$label); ln <- pmax(1L, lengths(strsplit(lb, "\n", fixed = TRUE))); nl <- max(1L, ln)
  mi <- graphics::par("mai"); lw <- 1.05 * max(graphics::strwidth(lb, units = "inches")) + graphics::par("cin")[2] * (graphics::par("mgp")[2] + 1); if (lw > graphics::par("mar")[2] * .mar_line()) { mi[2] <- min(lw, graphics::par("din")[1] * 0.5); graphics::par(mai = mi) }
  .xlab_fit(est$unit[1])
  k <- nrow(est); mg <- 25.4 * sum(graphics::par("mai")[c(1, 3)]); H <- max(40, 22 + c(8, 11, 15, 19)[nl] * k, ceiling(mg + c(7, 10.5, 14.5, 18.5)[nl] * (k + 0.2))); if (H <= FOREST_PAGE_MM || k < 2L) return(H)
  # Round 136 (A-499): one name on two lines made all 30 rows taller, 352 mm at a width of 85 mm; a row needs the room of two neighbouring names (a line is 4 mm, the last one 2.3)
  min(H, max(FOREST_PAGE_MM, ceiling(mg + 1.08 * (2 * max(ln[-k] + ln[-1L]) - 0.9) * (k + 0.2))))
}
.draw_forest <- function(est, title = NULL) {
  op <- graphics::par(mar = c(3.4, 8.6, 1.4, 1.2), mgp = c(1.9, 0.6, 0), cex = 0.78, las = 1); on.exit(graphics::par(op))
  est$label <- .forest_labs(est$label)
  mi <- graphics::par("mai"); lw <- 1.05 * max(graphics::strwidth(est$label, units = "inches")) + graphics::par("cin")[2] * (graphics::par("mgp")[2] + 1)   # Round 113: with the label offset, so no label is cut
  # Round 134 (A-178): the margin is compared as it will be in the figure: par(mar, cex) shrinks it with the letters when the plot starts, par("mai") does not say so yet
  if (lw > graphics::par("mar")[2] * .mar_line()) { mi[2] <- min(lw, graphics::par("din")[1] * 0.5); graphics::par(mai = mi) }
  k <- nrow(est); ax <- .forest_axis(est); rt <- ax$ratio; itr <- if (rt) exp else identity
  xl <- itr(ax$lim); xl <- if (rt) xl * c(0.97, 1.03) else xl + c(-1, 1) * diff(xl) * 0.04
  xlb <- .xlab_fit(est$unit[1])   # Round 119 (I-315): a long axis title is wrapped to the plot width, not cut at the image edge
  rm_ <- if (rt) .ratio_room(xl, est$estimate) else list(xl = xl); xl <- rm_$xl
  graphics::plot(NA, xlim = xl, ylim = c(k + 0.6, 0.4), yaxt = "n", xaxt = if (rt) "n" else "s", xlab = xlb, ylab = "", bty = "n", log = if (rt) "x" else "")
  # Round 119 (I-366, Windows package 21 Dec): on the log axis every tick had one decimal ("1.0", "2.0", "200.0"); each now has its own digits
  if (rt) .ratio_axis(rm_$add)
  graphics::abline(v = if (rt) 1 else 0, lty = 2, col = "grey55"); .axis_full(); for (j in seq_len(k)) graphics::axis(2, at = j, labels = est$label[j], tick = FALSE)   # Round 122 (I-448): one call per row; axis() leaves out a label it finds too close to the next
  y <- seq_len(k); x0 <- pmax(est$ci_lower, itr(ax$lim[1])); x1 <- pmin(est$ci_upper, itr(ax$lim[2])); ok <- is.finite(x0) & is.finite(x1); cut <- ax$cut_lo | ax$cut_hi
  if (any(ok & !cut)) graphics::segments(x0[ok & !cut], y[ok & !cut], x1[ok & !cut], y[ok & !cut], lwd = 1.6, col = est$col[ok & !cut])
  for (j in which(ok & cut)) graphics::arrows(x0[j], y[j], x1[j], y[j], code = 1L * ax$cut_lo[j] + 2L * ax$cut_hi[j], length = 0.05, angle = 30, lwd = 1.6, col = est$col[j])
  graphics::points(est$estimate, y, pch = 16, cex = 1.1, col = est$col)
  if (!is.null(title)) graphics::mtext(title, 3, 0.2, adj = 0, font = 2, cex = 0.8)
}
# Round 113: with more than 4 lines the legend goes below the plot in columns (it covered the variants and the lines); the caller
# makes the figure taller by .scatter_legend_mm().
.scatter_legend_nc <- function(n) if (n > 12L) 3L else 2L
.scatter_legend_mm <- function(n) if (n <= 4L) 0 else round(10 * (ceiling(n / .scatter_legend_nc(n)) * 0.55 + 0.8))
#' Round 119 (I-127D): A/T or C/G variants, drawn with their own marker (orange triangle) in the scatter, funnel and leave-one-out plots.
is_pal <- function(ea, oa) { a <- toupper(as.character(ea %||% "")); b <- toupper(as.character(oa %||% "")); length(a) == 1L && length(b) == 1L && paste0(a, b) %in% c("AT", "TA", "CG", "GC") }
PAL_PCH <- 17; PAL_COL <- "#b8590b"
.pal_leg <- function(cx) { n <- sum(cx$kept$pal %in% TRUE); m <- sum(cx$kept$scr %in% TRUE)
  paste0(if (!n) "" else sprintf(" The %d palindromic (A/T or C/G) %s drawn as orange triangles.", n, if (n == 1L) "variant is" else "variants are"), if (!m) "" else sprintf(" The %d %s dropped by a saved instrument-screen choice %s drawn as open purple squares.", m, if (m == 1L) "variant" else "variants", if (m == 1L) "is" else "are")) }
#' Round 134 (A-064): the columns and the height (mm) of the legend below the scatter plot, for the figure width and the names shown; at one
#' journal column (85 to 90 mm) two columns were wider than the figure and IVW was cut off. The width is measured, because long names also overran a figure of 140 mm.
.scatter_leg <- function(v, lines, w_mm) { nm <- c(vapply(lines, `[[`, "", "name"), if (any(v$pal %in% TRUE)) "palindromic (A/T or C/G)", if (any(v$scr %in% TRUE)) "dropped by the instrument screen")
  if (length(lines) <= 4L) return(list(nc = 1L, mm = 0))
  fits <- function(k) .scatter_leg_w(nm, k, w_mm) <= 0.98; nc <- .scatter_legend_nc(length(lines)); while (nc > 1L && !fits(nc)) nc <- nc - 1L
  sw <- .scatter_leg_w(nm, nc, w_mm); cx <- 0.85 * min(1, 0.98 / sw)   # Round 134 (A-347): the room is that of the letters used; at 75 mm a third of the figure was empty under the key
  list(nc = nc, mm = min(max(.scatter_legend_mm(length(lines)), round(10 * (ceiling(length(nm) / nc) * 0.55 + 0.8))), ceiling(1.12 * attr(sw, "mm") * cx / 0.85) + 4), cex = as.numeric(cx)) }
# The width of that legend with k columns as a share of the figure width, laid out on a page that is not written.
.scatter_leg_w <- function(nm, k, w_mm) { done <- .measure_page(w_mm / 25.4, 4); on.exit(done())
  graphics::par(mar = c(0, 0.5, 0.2, 0.5), cex = 0.78); graphics::plot.new()
  r <- graphics::legend("top", legend = nm, lty = 1, lwd = 2, pch = NA, bty = "n", cex = 0.85, ncol = k, seg.len = 3, text.width = 1.15 * max(graphics::strwidth(nm, cex = 0.85)), plot = FALSE)$rect
  structure(r$w / diff(graphics::par("usr")[1:2]), mm = 25.4 * r$h / diff(graphics::par("usr")[3:4]) * graphics::par("pin")[2]) }
#' Round 134 (A-128): the names and the text size of a legend that is no wider than w inches: first smaller (down to 5.6 pt), then on more lines.
#' "Weighted median (overlaps IVW)" lost its end at 75 mm, and the funnel legend its beginning at 85 mm.
.leg_fit <- function(nm, w, cex = 0.85, low = 0.6) { force(w); nm <- as.character(nm); if (!length(nm)) return(list(nm = nm, cex = cex, w = 0, rows = 1L))
  # the letters are measured on the device they are drawn on (Cairo rounds their widths, so the same text is wider in the SVG than in the PDF);
  # the line, the gaps and the border of a legend take 4.5 character widths
  side <- 4.5 * 0.78 * graphics::par("cin")[1]; tw <- function(k) max(graphics::strwidth(nm, units = "inches", cex = k)); wd <- function(k) tw(k) + side * k; w <- w * 0.98
  while (cex > low && wd(cex) > w) cex <- max(low, cex - 0.025)
  if (wd(cex) > w) nm <- .wrap_in(nm, max(w - side * cex, 0.4), 3L, cex)
  list(nm = nm, cex = cex, w = wd(cex), rows = max(lengths(strsplit(nm, "\n", fixed = TRUE)))) }
#' Round 134 (A-127): the upper end of the y axis that keeps the legend inside the plot (up to 4 lines) above the error bars and the lines under it.
#' The legend is measured on a page that is not written; it never takes more than 45 percent of the height.
.scatter_top <- function(nm, x, top, lines, xr, yl, pin, cex = 0.85, w = 0) { force(pin); force(cex); force(w); done <- .measure_page(); on.exit(done())
  graphics::par(mar = c(0, 0, 0, 0), cex = 0.78, xaxs = "i", yaxs = "i"); graphics::plot.new(); graphics::plot.window(c(0, 7), c(0, 7))
  b <- graphics::legend("topleft", legend = nm, lty = 1, lwd = 2, pch = NA, bty = "n", cex = cex, plot = FALSE)$rect; b$w <- max(b$w, w); fr <- min(b$h / pin[2], 0.45); x0 <- xr[1] - 0.04 * diff(xr); x1 <- x0 + 1.08 * diff(xr) * min(1, b$w / pin[1])
  m <- max(yl[1], top[x <= x1], unlist(lapply(lines, function(l) l$a + l$b * c(x0, x1))), na.rm = TRUE); max(yl[2], yl[1] + (m - yl[1]) / (1.04 - 1.08 * fr)) }
#' Round 134 (A-289): the height of the scatter plot in mm. A trait name of eight lines left 27 mm for the points at 75 mm width, so the legend lay on them. The plot is
#' drawn on a page that is not written (SVG and PNG), and the figure is made higher until the legend takes at most 45 percent of the panel and the panel is at least 0.4 times the width.
.scatter_mm <- function(v, lines, xlab, ylab, w) { h <- round(w * 0.75) + .scatter_leg(v, lines, w)$mm + (if (w < 120) 25 else 0)
  one <- function(png, h) { done <- .measure_page(w / 25.4, h / 25.4, png); on.exit(done()); g <- .draw_scatter(v, lines, xlab, ylab); 25.4 * (max(g$leg / 0.45, 0.4 * w / 25.4) - g$panel) }
  for (k in 1:3) { a <- max(one(FALSE, h), one(TRUE, h)); if (!is.finite(a) || a <= 0.5) break; h <- h + ceiling(a) }; h }
.draw_scatter <- function(v, lines, xlab, ylab) {
  v <- v[order((if ("pal" %in% names(v)) v$pal %in% TRUE else FALSE) | (if ("scr" %in% names(v)) v$scr %in% TRUE else FALSE) | FALSE & seq_len(nrow(v))), , drop = FALSE]   # Round 134 (A-257): the marked variants last, so that no dot covers them
  n <- length(lines); big <- n > 4L; lg <- .scatter_leg(v, lines, graphics::par("din")[1] * 25.4)
  op <- graphics::par(mar = c(3.7, 4.9, 0.8, 0.8), mgp = c(2.3, 0.6, 0), cex = 0.78, las = 1); on.exit({ graphics::par(op); if (big) graphics::layout(1) })
  if (big) graphics::layout(matrix(1:2, 2), heights = c(1, graphics::lcm(lg$mm / 10))); if (big) graphics::par(cex = 0.78)   # Round 134 (A-064): layout() sets the text size back to 1, so the legend was wider than measured
  s <- ifelse(v$bx < 0, -1, 1); x <- v$bx * s; y <- v$by * s
  yl <- range(c(y - 1.96 * v$sy, y + 1.96 * v$sy, 0), na.rm = TRUE); ic <- unlist(lapply(lines, function(l) l$a)); ic <- ic[is.finite(ic)]; if (length(ic)) yl <- range(yl, pmin(pmax(ic, yl[1] - diff(yl) / 2), yl[2] + diff(yl) / 2)); yl <- yl + c(-1, 1) * diff(yl) * 0.04   # Round 118 (I-82): the error bars stay inside the panel
  pl <- if ("pal" %in% names(v)) v$pal %in% TRUE else rep(FALSE, nrow(v)); sd <- if ("scr" %in% names(v)) v$scr %in% TRUE else rep(FALSE, nrow(v))
  .tick_room(c(0, max(x) * 1.05)); xy <- .xy_fit(xlab, ylab, function() graphics::par("din")[2] - (if (big) lg$mm / 25.4 else 0) - sum(graphics::par("mai")[c(1, 3)]), yr = yl, grow = seq(1, 2, 0.05)); xlab <- xy$x; yf <- xy$y   # Round 122 (I-451): a long trait name is wrapped, not cut at the image edge
  dz <- .dense_scale(length(x))   # Round 119 (I-331)
  lf <- .leg_fit(c(vapply(lines, `[[`, "", "name"), if (any(pl)) "palindromic (A/T or C/G)", if (any(sd)) "dropped by the instrument screen"), graphics::par("pin")[1])   # Round 134 (A-128)
  if (!big && n) yl[2] <- .scatter_top(lf$nm, x, y + 1.96 * v$sy, lines, c(0, max(x) * 1.05), yl, graphics::par("pin"), lf$cex, lf$w)   # Round 134 (A-127)
  graphics::plot(x, y, pch = ifelse(sd, 0, ifelse(pl, PAL_PCH, 16)), cex = dz, col = ifelse(sd, "#6a3fb5", ifelse(pl, PAL_COL, "grey25")), xlim = c(0, max(x) * 1.05), ylim = yl, xlab = xlab, ylab = "", bty = "l"); graphics::title(ylab = yf$text, line = yf$line); pn <- graphics::par("pin")[2]; lh <- 0   # Round 134 (A-289)
  if (any(pl)) lines <- c(lines, list(list(name = "palindromic (A/T or C/G)", col = PAL_COL, lty = 0, pch = PAL_PCH)))
  if (any(sd)) lines <- c(lines, list(list(name = "dropped by the instrument screen", col = "#6a3fb5", lty = 0, pch = 0)))
  graphics::abline(h = 0, col = "grey75"); graphics::segments(x, y - 1.96 * v$sy, x, y + 1.96 * v$sy, col = grDevices::adjustcolor("grey60", alpha.f = 0.8 * dz), lwd = 0.6)
  for (l in lines) graphics::abline(a = l$a, b = l$b, col = l$col, lty = l$lty, lwd = 2)
  if (big) { graphics::par(mar = c(0, 0.5, 0.2, 0.5)); graphics::plot.new()
    graphics::legend("top", legend = vapply(lines, `[[`, "", "name"), col = vapply(lines, `[[`, "", "col"), lty = vapply(lines, `[[`, 1, "lty"), pch = vapply(lines, function(l) as.numeric(l$pch %||% NA), 1), lwd = 2, bty = "n", cex = lg$cex, ncol = lg$nc, seg.len = 3,
                     text.width = 1.15 * max(graphics::strwidth(vapply(lines, `[[`, "", "name"), cex = lg$cex)))   # Round 119 (I-369): room between the columns (the Windows PNG ran "(overlaps IVW)" into the next key)
  } else if (length(lines)) lh <- pn / diff(graphics::par("usr")[3:4]) * graphics::legend("topleft", legend = lf$nm, col = vapply(lines, `[[`, "", "col"), lty = vapply(lines, `[[`, 1, "lty"), pch = vapply(lines, function(l) as.numeric(l$pch %||% NA), 1), lwd = 2, bty = "n", cex = lf$cex)$rect$h
  invisible(list(panel = pn, leg = lh))
}
# Round 39: leave-one-out plot (IVW without each variant; above 60 variants, the 30 whose removal changes it most) and funnel plot.
LOO_PLOT_MAX <- 60L; LOO_PLOT_SHOWN <- 30L
#' Round 134 (A-076): the variants of a variant forest plot, by the rule of the leave-one-out plot; with 1,000 variants the plot was 3 to 4 metres high.
.forest_rows <- function(k) { n <- nrow(k); if (n <= LOO_PLOT_MAX) return(seq_len(n)); w <- 1 / k$sy^2; xy <- w * k$bx * k$by; xx <- w * k$bx^2; b <- sum(xy) / sum(xx)
  sort(order(-abs((sum(xy) - xy) / (sum(xx) - xx) - b))[seq_len(LOO_PLOT_SHOWN)]) }
.forest_rows_txt <- function(n) if (n > LOO_PLOT_MAX) sprintf(" Only the %d variants whose removal changes the IVW estimate most are shown; all %s are in the supplementary table, and the summary estimates use all of them.", LOO_PLOT_SHOWN, format(n, big.mark = ",")) else ""
.loo_rows <- function(lf, full_b) { d <- lf; if (nrow(d) > LOO_PLOT_MAX) d <- d[order(-abs(d$loo_b - full_b))[seq_len(LOO_PLOT_SHOWN)], , drop = FALSE]; d[order(d$loo_b), , drop = FALSE] }
#' Round 134 (A-141): the height of the leave-one-out plot in mm. The axis title takes its lines from the plot: with a long trait name the rows were pressed together
#' and R left out most of their names. The title is measured on the page of the figure, for the SVG and the PNG.
.loo_mm <- function(k, unit, w) { one <- function(png) { done <- .measure_page(w / 25.4, 20, png); on.exit(done()); graphics::par(mar = c(3.4, 8.6, 0.8, 1.2), mgp = c(1.9, 0.6, 0), cex = 0.72); .xlab_fit(unit); ceiling(25.4 * sum(graphics::par("mai")[c(1, 3)]) + 4.2 * (k + 0.2)) }
  max(50, round(18 + 4.2 * k), one(FALSE), one(TRUE)) }
.draw_loo <- function(lf, full, z, unit, ratio = FALSE) {   # Round 113: ratio = TRUE draws odds ratios on a log axis (the axis said odds ratio but showed log odds ratios)
  d <- .loo_rows(lf, full$b); k <- nrow(d) + 1L
  b <- c(d$loo_b, full$b); lo <- c(d$loo_b - z * d$loo_se, full$lo); hi <- c(d$loo_b + z * d$loo_se, full$hi)
  if (ratio) { b <- exp(b); lo <- exp(lo); hi <- exp(hi); full$b <- exp(full$b) }
  op <- graphics::par(mar = c(3.4, 8.6, 0.8, 1.2), mgp = c(1.9, 0.6, 0), cex = 0.72, las = 1); on.exit(graphics::par(op))
  lab <- c(paste0("without ", d$id, ifelse(d$id %in% (attr(lf, "pal") %||% character()), " (pal.)", "")), "All variants")
  # Round 119 (I-287): the left margin fits the widest label; a fixed 8.6 lines cut "without rs12049261 (pal.)" at the image edge
  lh <- graphics::par("cin")[2] * graphics::par("cex") * graphics::par("mex"); need <- max(graphics::strwidth(lab, units = "inches", cex = 0.85)) / lh + graphics::par("mgp")[2] + 0.8
  if (need > 8.6) graphics::par(mar = c(3.4, need, 0.8, 1.2))
  nul <- if (ratio) 1 else 0; xl <- range(c(lo, hi, nul), na.rm = TRUE); cols <- c(rep("grey25", k - 1L), "#2b3fc7")
  xl <- if (ratio) xl * c(0.97, 1.03) else xl + c(-1, 1) * diff(xl) * 0.06
  xlb <- .xlab_fit(unit)   # Round 119 (I-315)
  rm_ <- if (ratio) .ratio_room(xl, b) else list(xl = xl); xl <- rm_$xl
  graphics::plot(NA, xlim = xl, ylim = c(k + 0.6, 0.4), yaxt = "n", xaxt = if (ratio) "n" else "s", xlab = xlb, ylab = "", bty = "n", log = if (ratio) "x" else ""); if (ratio) .ratio_axis(rm_$add)
  graphics::abline(v = nul, lty = 2, col = "grey55"); graphics::abline(v = full$b, lty = 3, col = "#2b3fc7"); .axis_full()
  graphics::axis(2, at = seq_len(k), labels = lab, tick = FALSE, cex.axis = 0.85)
  graphics::segments(lo, seq_len(k), hi, seq_len(k), lwd = 1.2, col = cols); graphics::points(b, seq_len(k), pch = c(rep(16, k - 1L), 18), cex = c(rep(0.8, k - 1L), 1.4), col = cols)
}
.rad_leg <- function(pay) { rk <- tryCatch(radial_marks(pay), error = function(e) list()); n <- length(rk$ids)
  wt <- as.character(unlist((pay$settings %||% list())$weights %||% 1))[1]; wn <- if (wt %in% c("2", "3")) sprintf(" The points have first-order weights; %s used %s weights, as in the settings.", if (is.null(rk$egger)) "the search for outliers" else "the radial MR-Egger line and the search for outliers", if (wt == "2") "second-order" else "modified second-order") else ""   # Round 134 (A-088)
  c(if (!is.null(rk$egger)) " and the dashed line the radial MR-Egger fit (its intercept measures directional pleiotropy)" else "",
    paste0(wn, if (n) sprintf(" The %d %s flagged by radial IVW (contribution to Cochran's Q above the cut-off) %s in orange.", n, if (n == 1L) "variant" else "variants", if (n == 1L) "is" else "are") else "")) }
number_extra_figures <- function(figs, start) { k <- as.integer(start)
  for (i in seq_along(figs)) { if (is.null(figs[[i]])) next; for (j in seq_along(figs[[i]]$xtra %||% list())) { cp <- figs[[i]]$xtra[[j]]$caption %||% ""
    if (!grepl("^Supplementary Figure S[0-9]+\\.", cp)) figs[[i]]$xtra[[j]]$caption <- sprintf("Supplementary Figure S%d. %s", k, cp); k <- k + 1L } }
  figs }
.funnel_corner <- function(x, y) { ok <- is.finite(x) & is.finite(y); if (!any(ok)) return("topright"); x <- x[ok]; y <- y[ok]; hi <- y >= 0.6 * max(y)
  mid <- mean(range(x)); if (sum(hi & x > mid) <= sum(hi & x <= mid)) "topright" else "topleft" }
#' Round 134 (A-128): under 120 mm the two panels are drawn one above the other (side by side they left the axis titles and the legend no room at 85 mm).
.funnel_mm <- function(w_mm) round(w_mm * (if (w_mm < 120) 1.5 else 0.75))
.draw_funnel <- function(lf, lines, pal_ids = character(), lor = FALSE) {
  two <- graphics::par("din")[1] * 25.4 < 119.5; op <- graphics::par(mfrow = if (two) c(2, 1) else c(1, 2), mar = c(3.7, 4.9, 0.8, 0.8), mgp = c(2.3, 0.6, 0), cex = 0.78, las = 1); on.exit(graphics::par(op))
  lf <- lf[order((lf$id %||% rep("", length(lf$wr))) %in% pal_ids), , drop = FALSE]   # Round 134 (A-273): the marked variants last, so that no dot covers them
  pr <- 1 / lf$wr_se; top <- max(pr[is.finite(pr)], 0)   # Round 118 (I-82): headroom above the most precise variant for the legend, in the emptier top corner
  pl <- (lf$id %||% rep("", length(lf$wr))) %in% pal_ids; if (any(pl)) lines <- c(lines, list(list(name = "palindromic (A/T or C/G)", col = PAL_COL, lty = 0, b = NA, pch = PAL_PCH)))
  m0 <- graphics::par("mai"); g0 <- graphics::par("mgp"); xy <- .xy_fit(if (lor) "Single-variant estimate (Wald ratio, log odds ratio)" else "Single-variant estimate (Wald ratio)", "Precision (1 / standard error)", yr = c(0, top), grow = seq(1, 3, 0.05)); xl <- xy$x; yt <- xy$y; lg <- .leg_fit(vapply(lines, `[[`, "", "name"), graphics::par("pin")[1])
  # Round 134 (A-140): the estimates belong to the range of the axis; one more than twice that range away is named "(outside the plot)" in the key instead
  wr <- range(lf$wr[is.finite(lf$wr)]); b_ <- vapply(lines, function(l) as.numeric(l$b %||% NA), 0); far <- is.finite(b_) & diff(wr) > 0 & (b_ < wr[1] - 2 * diff(wr) | b_ > wr[2] + 2 * diff(wr))
  if (any(far)) { nm <- vapply(lines, `[[`, "", "name"); nm[far] <- paste(nm[far], "(outside the plot)"); lg <- .leg_fit(nm, graphics::par("pin")[1]) }
  # Round 122 (I-455): room above the points for every legend line, and the vertical lines end below the legend
  hd <- max(1.35, 1.1 / (1 - min(0.6, length(lines) * lg$rows * graphics::par("cin")[2] * 0.78 * lg$cex * 1.15 / graphics::par("pin")[2] + 0.03)))
  # Round 134 (A-258): both panels have the same x axis, so that the estimates stand at the same place when one is drawn under the other
  ok <- is.finite(lf$wr) & is.finite(lf$wr_se) & lf$wr_se > 0; dn <- NULL; if (sum(ok) >= 3) { w <- 1 / lf$wr_se[ok]^2; dn <- stats::density(lf$wr[ok], weights = w / sum(w), bw = stats::bw.nrd0(lf$wr[ok])) }
  xr2 <- range(c(wr, b_[is.finite(b_) & !far], if (!is.null(dn)) dn$x[dn$y > 0.005 * max(dn$y)]))
  graphics::plot(lf$wr, pr, pch = ifelse(pl, PAL_PCH, 16), col = ifelse(pl, PAL_COL, "grey25"), xlim = xr2, ylim = c(0, top * hd), xlab = xl, ylab = "", bty = "l"); graphics::title(ylab = yt$text, line = yt$line)
  graphics::segments(0, 0, 0, top * 1.08, col = "grey75"); for (l in lines) if (is.finite(l$b %||% NA)) graphics::segments(l$b, 0, l$b, top * 1.08, col = l$col, lty = l$lty, lwd = 2)
  if (length(lines)) graphics::legend(.funnel_corner(lf$wr, pr), legend = lg$nm, col = vapply(lines, `[[`, "", "col"), lty = vapply(lines, `[[`, 1, "lty"), pch = vapply(lines, function(l) as.numeric(l$pch %||% NA), 1), lwd = 2, bty = "n", cex = lg$cex)
  # Round 59: density of the single-variant estimates weighted by their precision (as TwoSampleMR::mr_density_plot)
  if (!is.null(dn)) {
    graphics::par(mai = m0, mgp = g0); xy <- .xy_fit(if (lor) "Single-variant estimate (Wald ratio, log odds ratio)" else "Single-variant estimate (Wald ratio)", "Density (weighted by precision)", yr = c(0, dn$y)); xl <- xy$x; yt <- xy$y
    graphics::plot(dn, main = "", xlim = xr2, xlab = xl, ylab = "", bty = "l"); graphics::title(ylab = yt$text, line = yt$line); graphics::rug(lf$wr[ok], col = "grey45")
    graphics::abline(v = 0, col = "grey75"); for (l in lines) if (is.finite(l$b %||% NA)) graphics::abline(v = l$b, col = l$col, lty = l$lty, lwd = 2) } else graphics::plot.new()
}
#' Leave-one-out and Wald ratio results of one pair, read from the loo diagnostics (NULL if the analysis did not run).
loo_facts <- function(cx) {
  dg <- Filter(function(d) identical(d$method, "loo"), cx$pay$diagnostics); if (!length(dg)) return(NULL)
  g <- function(n) { x <- Filter(function(d) identical(d$name, n), dg)
    data.frame(id = vapply(x, function(d) as.character(d$note), ""), v = vapply(x, function(d) as.numeric(d$value), 0), p = vapply(x, function(d) suppressWarnings(as.numeric(d$p %||% NA)), 0), stringsAsFactors = FALSE) }
  b <- g("loo_estimate"); if (!nrow(b)) return(NULL); se <- g("loo_se"); w <- g("wald_ratio"); ws <- g("wald_ratio_se")
  data.frame(id = b$id, loo_b = b$v, loo_se = se$v[match(b$id, se$id)], loo_p = b$p, wr = w$v[match(b$id, w$id)], wr_se = ws$v[match(b$id, ws$id)], wr_p = w$p[match(b$id, w$id)], stringsAsFactors = FALSE)
}
#' Round 136 (A-548): the Methods sentence on leaving out random subsets, which the Results report
.lso_methods <- function(ctxs) { z <- Filter(function(x) !is.null(x) && isTRUE(x$lso), lapply(ctxs, function(cx) subset_facts(cx$pay))); if (!length(z)) return("")
  n <- unique(vapply(z, function(x) as.integer(x$lso_n), 1L))
  # Round 142 (A-610): the size of the subset, the setting "Share of variants left out", was not in the text
  q <- lapply(z, function(x) suppressWarnings(as.integer(strsplit(sub("^([0-9]+) of ([0-9]+) variants.*$", "\\1 \\2", x$lso_note %||% ""), " ")[[1]]))); q <- unique(Filter(function(x) length(x) == 2L && !anyNA(x), q)); q <- q[order(vapply(q, `[`, 1L, 2L), vapply(q, `[`, 1L, 1L))]; w <- vapply(q, function(x) sprintf("%d of %d", x[1], x[2]), "")
  size <- if (!length(w)) "" else if (length(w) <= 3L) sprintf(" (%s)", .plain_and(w)) else sprintf(" (from %s to %s, depending on the pair)", w[1], w[length(w)])
  sprintf(" The stability of the IVW estimate was also examined by leaving out a random subset of the variants%s, %s times with a fixed seed%s.", size, .plain_and(as.character(n)), if (length(z) < length(ctxs)) " (only for the pairs where the Results report it)" else "") }
#' Round 43 (FR-105): the dominant-variant and leave-subset-out rows of the leave-one-out task, or NULL.
subset_facts <- function(pay) {
  dg <- Filter(function(d) identical(d$method, "loo"), pay$diagnostics); g <- function(n) { x <- Filter(function(d) identical(d$name, n), dg); if (length(x)) x[[1]] else NULL }
  dm <- g("dominant_share"); if (is.null(dm)) return(NULL)
  lb <- Filter(function(d) identical(d$name, "loo_estimate") && identical(as.character(d$note), as.character(dm$note)), dg)
  r <- g("lso_repeats"); v <- function(n) { x <- g(n); if (is.null(x)) NA_real_ else as.numeric(x$value) }
  list(dom_id = as.character(dm$note), dom_share = as.numeric(dm$value), dom_without = if (length(lb)) as.numeric(lb[[1]]$value) else NA_real_,
       lso = !is.null(r), lso_n = if (is.null(r)) NA_integer_ else as.integer(r$value), lso_note = if (is.null(r)) "" else as.character(r$note),
       lso_lo = v("lso_q025"), lso_med = v("lso_median"), lso_hi = v("lso_q975"), lso_min = v("lso_min"), lso_max = v("lso_max"))
}

.MCOL <- c(ivw_steiger = "#6b7f3a", bwmr = "#5a4a8a", grip = "#9a4f2a", mrmix = "#3a7a6b", egger_boot = "#c2703a", pwm = "#5f86c4", smode_nome = "#d98fb0", wmode_nome = "#b85c8a", rucker = "#6f7d3a", ivw_mre = "#2b3fc7", divw = "#5b6b8c", maxlik = "#3f6fb5", mbe = "#a0527a", cml = "#2f8a7a", robust_ivw = "#6b5b2e", pivw = "#4a5aa0", gsmr = "#2f7d6d", grapple = "#6a5a2f", ppmr = "#2f5a6a", egger_rob = "#b8743a", hetpen = "#7a5a9a", clr = "#4f7f8f", mvivwme = "#3b6fa0", mvgmm = "#8a6a3a", raps = "#7a5c2e", conmix = "#4f7a3a", lasso = "#7a3a6b", egger_simex = "#d4874f", egger = "#b5541c", wm = "#2f7fd6", smed = "#8c4fd6", mode = "#d6407a", smode = "#2a9d8f", presso = "#b8860b", radial = "#3d9a38", radegger = "#a04a3d")
.fig_cairo <- function() isTRUE(unname(capabilities("cairo")))
#' Clears R's cached height of "M" (used to centre text), keyed by the device address: a new device at the address of one just closed
#' could otherwise centre its text with the old device's units (labels about 11 px off at 300 dpi). A throwaway device measures "M" at an unusual size.
.fig_metric_reset <- function() tryCatch({ f <- tempfile(fileext = ".png"); grDevices::png(f, width = 60, height = 60, type = if (isTRUE(unname(capabilities("cairo")))) "cairo" else getOption("bitmapType")); on.exit({ grDevices::dev.off(); unlink(f) }); graphics::par(mar = c(0, 0, 0, 0)); graphics::plot.new(); graphics::strheight("M", cex = 0.0137); invisible(NULL) }, error = function(e) invisible(NULL))
FIG_OPTS <- new.env()   # Round 119 (I-154): dpi and TIFF from the journal preset, set by build_package for one build
.fig_write <- function(base, w_mm, h_mm, draw) {
  if (exists(".fig_record")) .fig_record(base, w_mm, h_mm, draw)   # Round 109: recorded for the figures script
  lc <- Sys.getlocale("LC_CTYPE"); if (!isTRUE(l10n_info()[["UTF-8"]])) { for (l in c("C.UTF-8", "en_US.UTF-8", "English_United States.utf8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break; on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", lc)), add = TRUE) }   # Round 109: symbols (phi, beta hat) drawn the same in every session
  w <- w_mm / 25.4; h <- h_mm / 25.4; out <- character()
  errs <- list()   # Round 119 (I-344): why a format failed, kept for the Results screen and the package notes (was dropped without a word)
  ok <- function(f, expr) { d0 <- grDevices::dev.cur(); r <- tryCatch({ expr; TRUE }, error = function(e) { errs[[tools::file_ext(f)]] <<- conditionMessage(e); FALSE })
    if (!r) { if (grDevices::dev.cur() != d0 && grDevices::dev.cur() > 1L) try(grDevices::dev.off(), silent = TRUE); if (file.exists(f)) unlink(f) } else errs[[tools::file_ext(f)]] <<- NULL
    if (r && !(f %in% out)) out <<- c(out, f); r }
  f <- paste0(base, ".pdf"); .fig_metric_reset(); ok(f, { if (.fig_cairo()) grDevices::cairo_pdf(f, width = w, height = h, family = "sans") else grDevices::pdf(f, width = w, height = h, useDingbats = FALSE); draw(); grDevices::dev.off() })   # Round 91: Cairo embeds the fonts, as journals ask
  svg_ok <- FALSE; png_ok <- FALSE
  if (isTRUE(unname(capabilities("cairo")))) {
    f <- paste0(base, ".svg"); .fig_metric_reset(); svg_ok <- ok(f, { grDevices::svg(f, width = w, height = h); draw(); grDevices::dev.off()
      x <- readLines(f, warn = FALSE); k <- grep("<svg ", x, fixed = TRUE)[1]; if (!is.na(k)) { x[k] <- sub(' height="([0-9.]+)"', ' height="\\1pt"', sub(' width="([0-9.]+)"', ' width="\\1pt"', x[k])); writeLines(x, f) } })   # Round 118 (I-87): the size in points on every cairo version
    f <- paste0(base, ".png"); .fig_metric_reset(); png_ok <- ok(f, { grDevices::png(f, width = w, height = h, units = "in", res = FIG_OPTS$dpi %||% 300, type = "cairo"); draw(); grDevices::dev.off() })
    if (isTRUE(FIG_OPTS$tiff)) { f <- paste0(base, ".tif"); .fig_metric_reset(); ok(f, { grDevices::tiff(f, width = w, height = h, units = "in", res = FIG_OPTS$dpi %||% 300, compression = "lzw", type = "cairo"); draw(); grDevices::dev.off() }) }   # Round 119 (I-154): a journal that asks for TIFF
  }
  # Round 119 (I-344): a figure is never lost to one graphics device. When Cairo is missing or fails (seen on Windows: some figures were
  # not shown on Results and nothing said why), the SVG is drawn with svglite and the PNG with ragg or R's own device, if they work here.
  if (!svg_ok && requireNamespace("svglite", quietly = TRUE)) { f <- paste0(base, ".svg"); .fig_metric_reset(); svg_ok <- ok(f, { svglite::svglite(f, width = w, height = h); draw(); grDevices::dev.off() }) }
  if (!png_ok && requireNamespace("ragg", quietly = TRUE)) { f <- paste0(base, ".png"); .fig_metric_reset(); png_ok <- ok(f, { ragg::agg_png(f, width = w, height = h, units = "in", res = FIG_OPTS$dpi %||% 300); draw(); grDevices::dev.off() }) }
  if (!png_ok) { f <- paste0(base, ".png"); .fig_metric_reset(); png_ok <- ok(f, { grDevices::png(f, width = w, height = h, units = "in", res = FIG_OPTS$dpi %||% 300); draw(); grDevices::dev.off() }) }
  if (length(errs)) attr(out, "err") <- errs
  out
}

# ---------- gathering what the report needs ----------
.est_df <- function(pay) {
  if (!length(pay$estimates)) return(NULL)
  d <- do.call(rbind, lapply(pay$estimates, function(e) data.frame(method = e$method, name = e$method_name, estimand = e$estimand, estimate = e$estimate, se = e$se, ci_lower = e$ci_lower, ci_upper = e$ci_upper, ci_level = e$ci_level, p = e$p, p_resolution = as.numeric(e$p_resolution %||% NA_real_), n_ivs = e$n_ivs_used, scale = e$scale %||% "beta", exposure_id = as.character(e$exposure_id %||% NA_character_), stringsAsFactors = FALSE)))
  d
}
NOT_ROBUST_KEYS <- c("ivw_mre", "divw", "pivw", "maxlik", "clr", "ivw_steiger", "steiger", "loo", "cook", "studres", "mrclust", "sign")   # Round 134 (A-068, A-214): estimators and checks that give no estimate robust to pleiotropy
.short <- c(loo = "Leave-one-out", steiger = "Steiger", ivw_steiger = "IVW (Steiger-filtered)", bwmr = "BWMR", grip = "MR-GRIP", mrmix = "MRMix", egger_boot = "MR-Egger (bootstrap)", pwm = "Penalised weighted median", smode_nome = "Simple mode (NOME)", wmode_nome = "Weighted mode (NOME)", rucker = "Rucker", sign = "Sign test", ivw_mre = "IVW", divw = "dIVW", maxlik = "Max. likelihood", mbe = "MBE", cml = "MR-cML", robust_ivw = "MR-Robust", pivw = "pIVW", cook = "Cook's distance", mrclust = "MR-Clust", gsmr = "GSMR", grapple = "GRAPPLE", ppmr = "PPMR", mvgrapple = "MVMR GRAPPLE", studres = "Studentized residuals", egger_rob = "MR-Egger (robust)", hetpen = "HetPen", clr = "CLR", mvivwme = "MVMR-IVW (ME)", mvgmm = "MVMR GMM", raps = "MR-RAPS", conmix = "ConMix", lasso = "MR-Lasso", egger_simex = "MR-Egger (SIMEX)", egger = "MR-Egger", wm = "Weighted median", smed = "Simple median", mode = "Weighted mode", smode = "Simple mode", presso = "MR-PRESSO", radial = "Radial IVW", radegger = "Radial MR-Egger")
# Round 136 (A-564): one order of the methods in the texts, tables and figures: the primary estimate, the usual sensitivity analyses, then the others by what they assume
.METHOD_ORDER <- c("ivw_mre", "egger", "wm", "mode", "presso", "loo", "steiger", "smed", "smode", "pwm", "smode_nome", "wmode_nome", "mbe", "conmix", "cml", "mrmix", "hetpen", "egger_rob", "egger_boot", "egger_simex", "radegger", "rucker", "grip",
  "radial", "robust_ivw", "lasso", "bwmr", "ivw_steiger", "raps", "grapple", "divw", "pivw", "maxlik", "gsmr", "ppmr", "clr", "mrclust", "sign", "cook", "studres")
.by_method <- function(m) order(match(m, .METHOD_ORDER, nomatch = 99L))
.METHOD_GROUPS <- list("Methods that need a majority or the largest group of the variants to be valid" = c("wm", "smed", "pwm", "mode", "smode", "wmode_nome", "smode_nome", "mbe", "conmix", "cml", "mrmix", "hetpen"),
  "Methods that allow for directional pleiotropy" = c("egger", "egger_rob", "egger_boot", "egger_simex", "radegger", "rucker", "grip"), "Methods that remove or down-weight variants" = c("presso", "radial", "lasso", "robust_ivw", "bwmr", "ivw_steiger"),
  "Methods that allow for weak instruments" = c("raps", "grapple", "divw", "pivw", "maxlik"), "Methods that use correlated variants" = c("gsmr", "ppmr"))
.synthesis_txt <- function(ce, sc) { ce <- ce[ce$method != "ivw_mre" & is.finite(ce$estimate), , drop = FALSE]
  g <- c(.METHOD_GROUPS, list("Other methods" = setdiff(ce$method, unlist(.METHOD_GROUPS))))
  out <- vapply(names(g), function(n) { d <- ce[ce$method %in% g[[n]], , drop = FALSE]; if (!nrow(d)) return(""); one <- function(i) sprintf("%s, %s", .short[[d$method[i]]], .ci_phrase(d[i, ], sc))
    if (nrow(d) == 1L) return(sprintf("%s: %s.", n, one(1L)))
    a <- which.min(d$estimate); b <- which.max(d$estimate); ok <- is.finite(d$ci_lower) & is.finite(d$ci_upper); k <- sum(ok & d$ci_lower <= 0 & d$ci_upper >= 0)
    sprintf("%s (%d): the lowest estimate was that of %s, and the highest that of %s; %s of the %d confidence intervals include%s no effect.", n, nrow(d), one(a), one(b), if (k) as.character(k) else "none", sum(ok), if (k == 1L) "s" else "") }, "")
  paste(out[nzchar(out)], collapse = " ") }
.LONG_RESULTS <- 6L
.TABLE1 <- "Table 1. Mendelian randomization estimates of every method."
# at most six lines in the scatter plot, so that each has its own line type
.scatter_show <- function(m) { m <- setdiff(m, "radegger"); if (length(m) <= 6L) m else utils::head(unique(c(intersect(c("ivw_mre", "egger", "wm", "mode", "raps", "presso", "cml", "conmix", "smed", "smode"), m), m)), 6L) }
.ABBR <- c(BIC = "Bayesian information criterion", BMI = "body mass index", BWMR = "Bayesian weighted Mendelian randomization", CI = "confidence interval", CLR = "conditional likelihood ratio", ConMix = "contamination mixture method", dIVW = "debiased inverse-variance weighted", EAF = "effect allele frequency", Fst = "fixation index (genetic distance between two populations)",
  GMM = "generalised method of moments", GRAPPLE = "genome-wide MR analysis under pervasive pleiotropy", GSMR = "generalised summary-data-based Mendelian randomization", GWAS = "genome-wide association study", HEIDI = "heterogeneity in dependent instruments", HetPen = "heterogeneity-penalised model averaging", InSIDE = "instrument strength independent of direct effect", IVW = "inverse-variance weighted",
  LD = "linkage disequilibrium", MBE = "mode-based estimate", "MR-cML" = "constrained maximum likelihood", "MR-GRIP" = "Mendelian randomization with genotype recoding invariance", "MR-PRESSO" = "Mendelian randomization pleiotropy residual sum and outlier", "MR-RAPS" = "robust adjusted profile score", MR = "Mendelian randomization", MVMR = "multivariable Mendelian randomization", NOME = "no measurement error in the exposure associations",
  OR = "odds ratio", pIVW = "penalised inverse-variance weighted", PPMR = "probabilistic Mendelian randomization", SD = "standard deviation", SE = "standard error", SIMEX = "simulation extrapolation", SNP = "single-nucleotide polymorphism", "STROBE-MR" = "Strengthening the Reporting of Observational Studies in Epidemiology using Mendelian Randomization")
.abbr_text <- function(x) { x <- paste(unlist(x), collapse = " "); a <- .ABBR; k <- vapply(names(a), function(n) grepl(sprintf("(^|[^A-Za-z0-9-])%s([^A-Za-z0-9]|$)", n), x), TRUE); a <- a[k]; a <- a[order(tolower(names(a)))]
  if (!length(a)) "" else paste0(paste(sprintf("%s, %s", names(a), a), collapse = "; "), ".") }
.tab_method <- function(method, name) { s <- unname(.short[method]); f <- function(x) gsub("[^a-z0-9]", "", tolower(x)); ifelse(is.na(s) | vapply(seq_along(s), function(i) is.na(s[i]) || grepl(f(s[i]), f(name[i]), fixed = TRUE), TRUE), name, sprintf("%s (%s)", name, s)) }
# which figures and tables the text has to name: from the legends as they stand in the package
.fig_cite <- function(legends, supp) { num <- function(x, r) as.integer(sub(r, "\\1", x[grepl(r, x)])); lg <- unlist(legends); lg <- lg[!is.na(lg) & nzchar(lg)]
  f <- num(lg[grepl("^Figure [0-9]+\\. (Forest plot of the Mendelian|Direct effects of)", lg)], "^Figure ([0-9]+)\\..*$"); sc <- num(lg[grepl("^Figure [0-9]+\\. Scatter plot", lg)], "^Figure ([0-9]+)\\..*$"); sp <- sort(unique(num(unlist(supp), "^Supplementary Figure S([0-9]+)\\..*$")))
  nn <- function(w, v) sprintf("%s%s %s", w, if (length(v) > 1L) "s" else "", .and_join(v)); rg <- if (length(sp) > 2L && identical(sp, seq(sp[1], sp[length(sp)]))) sprintf("Supplementary Figures S%d to S%d", sp[1], sp[length(sp)]) else if (length(sp)) paste0("Supplementary Figure", if (length(sp) > 1L) "s" else "", " ", .and_join(paste0("S", sp))) else ""
  paste0("The estimates of all methods are given in Table 1", if (length(f)) sprintf(" and shown in %s", nn("Figure", f)) else "", if (length(sc)) sprintf("; the variant effects are shown in %s", nn("Figure", sc)) else "", if (nzchar(rg)) sprintf("; further plots are in %s", rg) else "", ".") }
# Round 119 (I-125b): the harmonisation counts as full sentences, with "no variant" for zero and the right number for one
#' Round 119: the palindromic clause of the harmonisation sentence, shared with .strand_forward_text and .pal_reason_text, which rewrite it.
.pal_drop_txt <- function(pl) if (pl == 0L) "no palindromic variant was dropped" else sprintf("%d palindromic variant%s %s dropped because the strand was ambiguous", pl, if (pl == 1L) "" else "s", if (pl == 1L) "was" else "were")
.harm_counts <- function(flipped, pal, mism, kept) {
  n <- function(x) { x <- suppressWarnings(as.integer(x %||% 0)); if (!length(x) || is.na(x)) 0L else x }
  f <- n(flipped); pl <- n(pal); m <- n(mism); k <- n(kept)
  a <- if (f == 0L) "no variant needed its alleles swapped or its strand flipped to match the exposure" else sprintf("%d variant%s had %s alleles swapped or %s strand flipped to match the exposure", f, if (f == 1L) "" else "s", if (f == 1L) "its" else "their", if (f == 1L) "its" else "their")
  b <- .pal_drop_txt(pl)
  c <- if (m == 0L) "no variant was dropped for mismatched alleles" else sprintf("%d variant%s %s dropped because the alleles did not match", m, if (m == 1L) "" else "s", if (m == 1L) "was" else "were")
  sprintf("%s, %s and %s. %d instrument%s %s used.", a, b, c, k, if (k == 1L) "" else "s", if (k == 1L) "was" else "were")
}
# Round 119 (I-125f): odds ratio with its confidence interval for estimates on the log odds scale ("" otherwise)
.or_cell <- function(ce) {
  sc <- if (!is.null(ce$scale)) as.character(ce$scale) else rep("", nrow(ce)); lv <- if (!is.null(ce$ci_level)) suppressWarnings(as.numeric(ce$ci_level)) else rep(0.95, nrow(ce))
  ifelse(sc %in% "log_or" & is.finite(ce$estimate), sprintf("%s (%s to %s)%s", .fnum(exp(ce$estimate)), ifelse(is.finite(ce$ci_lower), .fnum(exp(ce$ci_lower)), "\u2013"), ifelse(is.finite(ce$ci_upper), .fnum(exp(ce$ci_upper)), "\u2013"),
         ifelse(is.finite(lv) & abs(lv - 0.95) > 1e-9, sprintf(", %s%% CI", .lvl(lv)), "")), "")
}
pair_context <- function(h, p) {
  pay <- pair_payload(h$dir, p$folder); est <- .est_df(pay); ce <- est[est$estimand == "causal_effect", , drop = FALSE]; ce <- ce[.by_method(ce$method), , drop = FALSE]   # Round 136 (A-564)
  v <- do.call(rbind, lapply(pay$variants, function(x) data.frame(id = x$id, bx = x$bx, by = x$by, sx = x$sx, sy = x$sy, keep = x$keep, lowf = isTRUE(x$lowf), pal = is_pal(x$ea, x$oa), stringsAsFactors = FALSE)))   # Round 119 (I-127D): palindromic marker
  n_out <- sum(v$lowf); v$lowf <- NULL; kept <- v[v$keep, , drop = FALSE]; Fs <- (kept$bx / kept$sx)^2
  fstats <- tryCatch({ dd <- read_analysis_data(file.path(h$dir, "03_pairs", p$folder))   # Round 109: from the analysis data (EAF, N); Round 119 (I-397): the workbook, or the CSV of an older pair
    if (!"beta_x" %in% names(dd)) NULL else instrument_f_stats(dd[as.logical(dd$mr_keep) & !.low_f(dd, (pay$settings %||% list())$min_f), , drop = FALSE], p$ledger$x_scale %||% "unknown") }, error = function(e) NULL)
  st <- pay$settings %||% list()
  if (n_out > 0L && !is.null(p$ledger)) { p$ledger$f_filter <- list(min = st$min_f, removed = n_out); if (!is.null(fstats)) p$ledger$fstats <- fstats }   # Round 134 (A-084): the counts and F statistics of the variants used
  dd <- tryCatch(read_analysis_data(file.path(h$dir, "03_pairs", p$folder)), error = function(e) NULL)
  nx <- if (!is.null(dd$n_x)) stats::median(dd$n_x, na.rm = TRUE) else NA_real_; ny <- if (!is.null(dd$n_y)) stats::median(dd$n_y, na.rm = TRUE) else NA_real_
  rc <- file.path(h$dir, "03_pairs", p$folder, "02_scripts", "00_run_all.R"); sc <- Sys.glob(file.path(h$dir, "03_pairs", p$folder, "02_scripts", "[0-9]*_*.R"))
  srcname <- function(id, role) if (startsWith(id, "lib:")) tryCatch({ r <- library_recipe(sub("^lib:", "", id)); list(file = r$original$file, pmid = r$facts$pmid %||% r$source$pmid %||% "", author = r$source$author %||% r$facts$author %||% "", year = r$source$year %||% r$facts$year %||% "", ancestry = .gwas_pop(r) %||% r$facts$ancestry %||% "unknown",   # Round 80: the GWAS population OpenGWAS gives, not the clumping panel
       n = r$facts$n %||% "", n_txt = dataset_n_text(r), ncase = r$facts$ncase %||% "", ncontrol = r$facts$ncontrol %||% "", build = r$facts$build %||% "", og = if (identical(r$source$type, "opengwas")) r$source else NULL, vcf = if (identical(r$source$type, "opengwas_vcf")) r$source else NULL,   # Round 100: complete GWAS downloaded from OpenGWAS
      
       mv = if (identical(r$source$type, "opengwas_mv")) r$source else NULL) }, error = function(e) list(file = "(file no longer in the library)", ancestry = "unknown", n = "")) else list(file = NA_character_, ancestry = "EUR", n = "")
  list(p = p, pay = pay, est = est, ce = ce, vars = v, kept = kept, mean_f = mean(Fs), min_f = min(Fs), n_weak = sum(Fs < 10), fstats = fstats, settings = st, nx = nx, ny = ny, nx_mv = if (!is.null(dd)) { k <- grep("^n_x_[0-9]+$", names(dd), value = TRUE); vapply(k, function(z) stats::median(dd[[z]], na.rm = TRUE), 0) } else numeric(), simex_in = simex_inputs(file.path(h$dir, "03_pairs", p$folder %||% "")),
       simulated = isTRUE(p$simulated) || !all(startsWith(as.character(unlist(p$ex %||% "")), "lib:")), ledger = p$ledger, pthr = p$pthr %||% 5e-8, src_x = srcname(p$ex, "exposure"), src_y = srcname(if (identical(p$med$role, "xm") && !is.null(p$med$m_out)) p$med$m_out else p$out, "outcome"), out_id = if (identical(p$med$role, "xm") && !is.null(p$med$m_out)) p$med$m_out else p$out, methods = .ran_methods(p, pay), scripts = sc,
       overlap = tryCatch(overlap_get(h)[[overlap_key(p$ex %||% "", p$out %||% "")]], error = function(e) NULL),
       ties_sens = tryCatch({ ts <- Filter(function(x) identical(x$kind, "ties") && identical(x$parent, p$folder), sens_now(h, p$folder))   # Round 134 (A-116): only the sets of the present run
         if (length(ts) && dir.exists(file.path(h$dir, "03_pairs", ts[[1]]$folder))) list(pay = pair_payload(h$dir, ts[[1]]$folder), regions = ts[[1]]$regions %||% p$ledger$ties$regions, n_out = length(unlist(p$ledger$ties$out)), n_in = length(unlist(p$ledger$ties[["in"]])), folder = ts[[1]]$folder) else NULL }, error = function(e) NULL),
       sens_all = tryCatch(.sens_sets(h, p$folder), error = function(e) list()),   # Round 118 (I-78)
       det_off = tryCatch(as.character(unlist(ui_state_get(h$con, "det_off"))), error = function(e) character()),   # Round 118 (I-72)
       sens_old = tryCatch({ s0 <- Filter(function(x) isTRUE(x$old), sens_marked(h, p$folder)); o0 <- Filter(function(x) isTRUE(x$old), outliers_marked(h, p$folder)); list(folders = vapply(s0, function(x) as.character(x$folder), ""), labels = vapply(s0, .sens_label, ""), outlier = length(o0) > 0L) }, error = function(e) NULL),
       outl = tryCatch({ o <- outliers_now(h, p$folder)   # Round 42
         if (length(o)) { o <- o[[1]]; ch <- Filter(function(x) identical(x$set, o$chosen), o$scenarios); o$chosen_row <- if (length(ch)) ch[[1]] else NULL
           rm <- sort(unlist(o$chosen_row$ids)); sn <- Filter(function(x) identical(x$parent, p$folder) && length(rm) && identical(sort(unlist(x$remove)), rm), sens_now(h, p$folder))
           if (length(sn) && dir.exists(file.path(h$dir, "03_pairs", sn[[1]]$folder))) { o$chosen_pay <- pair_payload(h$dir, sn[[1]]$folder); e <- .est_df(o$chosen_pay); o$chosen_ivw <- e[e$estimand == "causal_effect" & e$method == "ivw_mre", , drop = FALSE] }
           o } else NULL }, error = function(e) NULL),
       eaf_sens = tryCatch({ es <- Filter(function(x) identical(x$kind, "eaf"), sens_now(h, p$folder))   # Round 34
         if (length(es) && dir.exists(file.path(h$dir, "03_pairs", es[[length(es)]]$folder))) list(pay = pair_payload(h$dir, es[[length(es)]]$folder), remove = unlist(es[[length(es)]]$remove)) else NULL }, error = function(e) NULL),
       harm_sens = tryCatch({ hs <- Filter(function(x) grepl("^harm[123]$|^palcut$", x$kind %||% "") && identical(x$parent, p$folder) && dir.exists(file.path(h$dir, "03_pairs", x$folder)), sens_now(h, p$folder))   # Round 109
         lapply(hs, function(x) list(action = x$action, kind = x$kind, pal = x$pal, counts = x$counts, pay = pair_payload(h$dir, x$folder))) }, error = function(e) NULL))
}

#' Round 28: how equal P values were handled in local clumping, for the Methods sentence (inside its parenthesis).
# "6 of the primary instruments", "1 other": counts in the tie sentences (Round 29). A stronger lead can also remove its correlated
# neighbours, so the numbers left out and added can differ; they are not regions.
.n_inst <- function(n, plural, singular = sub("instruments", "instrument", plural)) sprintf("%d %s", as.integer(n), if (n == 1) singular else plural)
.tie_phrase <- function(C, T) {
  if (identical(C$tie_break, "equal P ordered by |beta/SE|")) return("; variants with equal P, such as P values too small to store, were ordered by the absolute value of beta/SE")
  if (is.null(T) || !isTRUE(T$tied > 0)) return("")
  sprintf("; %d candidates shared their P value with another (P values below the smallest value the source stores are equal), and among variants with equal P, PLINK kept the one that comes first in the reference panel, as in ieugwasr::ld_clump_local and OpenGWAS server clumping. %s",
    as.integer(T$tied), if (isTRUE(T$regions > 0)) sprintf("A sensitivity analysis that kept the variant with the larger |beta/SE| instead left out %s and added %s", .n_inst(length(unlist(T$out)), "of the primary instruments", "of the primary instruments"), .n_inst(length(unlist(T[["in"]])), "others", "other")) else "This changed no instrument")
}

# ---------- text ----------
.ci_phrase <- function(r, scale) { ratio <- scale %in% c("log_or"); f <- function(x) if (ratio) exp(x) else x   # Round 109: an OR keeps its log OR alongside
  ci <- if (is.finite(suppressWarnings(as.numeric(r$ci_lower))) && is.finite(suppressWarnings(as.numeric(r$ci_upper)))) sprintf("%s CI %s to %s", .pct(r$ci_level), .fnum(f(r$ci_lower)), .fnum(f(r$ci_upper))) else "no confidence interval"   # Round 110a: PPMR gives none
  pp <- if (is.na(suppressWarnings(as.numeric(r$p)))) "no P value" else paste("P =", .fp_res(r$p, r$p_resolution))   # Round 113: HetPen gives no P value (was "P = NA")
  # Round 119 (I-335): the SE next to every estimate (of the log OR for an odds ratio), where the method gives one
  se <- suppressWarnings(as.numeric(r$se %||% NA)); has <- length(se) == 1L && is.finite(se)
  sprintf("%s = %s (%s%s%s; %s)", if (ratio) "OR" else "beta", .fnum(f(r$estimate)), if (has && !ratio) sprintf("SE %s; ", .fnum(se)) else "", ci,
          if (ratio) sprintf("; log OR %s%s", .fnum(r$estimate), if (has) sprintf(", SE of log OR %s", .fnum(se)) else "") else "", pp) }
#' Round 103: the packages behind the methods that were run, from each method's adapter (a version number or a pinned commit),
#' and the methods MR Studio implements itself. Before, the text named TwoSampleMR for every estimate.
# Round 104: methods whose estimator MR Studio computes itself although their script loads a package (Q-minimisation uses
# MendelianRandomization only to read the data and boot only for bootstrap intervals).
OWN_IMPL <- c(mvqhet = "MVMR Q-minimisation")
.own_name <- function(m) if (m %in% names(OWN_IMPL)) OWN_IMPL[[m]] else if (m %in% names(.short)) .short[[m]] else if (exists(".short_mv") && !is.na(.short_mv(m))) .short_mv(m) else m
# Round 119 (I-364, Windows package 21 Dec): the Methods said "the replay check was failed"; each status is said in words, with the pairs it applies to
.replay_words <- function(st) { w <- c(identical = "identical to the first run", within_tolerance = "within the tolerance of the first run", differs = "different from the first run",
    failed = "not completed (the rerun stopped before the numbers could be compared; see 07_replay_check)", `not run` = "not run")
  u <- unique(st); if (length(u) == 1L) return(if (u %in% names(w)) w[[u]] else u)
  paste(vapply(u, function(x) sprintf("%s for %d of %d pairs", if (x %in% names(w)) w[[x]] else x, sum(st == x), length(st)), ""), collapse = "; ") }
software_pkgs <- function(used) {
  ad <- param_adapters(); ms <- intersect(used, names(ad)); pk <- list(); own <- character(0)
  for (m in ms) { pp <- ad[[m]]$packages %||% list(); if (!length(pp) || m %in% names(OWN_IMPL)) { own <- c(own, m); next }; for (n in names(pp)) if (is.null(pk[[n]])) pk[[n]] <- as.character(pp[[n]]) }
  list(ver = unname(vapply(names(pk), function(n) { v <- pk[[n]]; if (grepl("^[0-9a-f]{40}$", v)) sprintf("%s (commit %s)", n, substr(v, 1, 10)) else sprintf("%s (version %s)", n, v) }, "")), own = own)
}
software_sentence <- function(used) {
  sp <- software_pkgs(used); ver <- sp$ver; own <- sp$own
  if (!length(ver) && !length(own)) return("The estimates were computed")
  lst <- function(x) if (length(x) <= 1L) paste(x, collapse = "") else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  nm <- .own_name
  paste0("The estimates were computed with ", lst(ver), if (length(own)) sprintf("%s MR Studio's own implementation of %s", if (length(ver) > 1L) ", and with" else if (length(ver)) " and with" else "", lst(vapply(own, nm, ""))) else "")
}
#' Round 103: results of the methods that give no causal estimate (the sign concordance test) or that choose a model (Rucker),
#' which were run and described in the Methods but reported nowhere.
method_result_text <- function(cx) {
  dg <- cx$pay$diagnostics %||% list(); g <- function(m, n) { x <- Filter(function(d) identical(d$method, m) && identical(d$name, n), dg); if (length(x)) x[[1]] else NULL }
  out <- character(0); s <- g("sign", "sign_concordance"); v <- if (is.null(s)) NA_real_ else suppressWarnings(as.numeric(s$value)); k <- if (is.null(s)) NA_real_ else suppressWarnings(as.numeric(s$df))
  if (is.finite(v) && is.finite(k) && k > 0) { same <- as.integer(round((v / 2 + 0.5) * k))
    out <- c(out, sprintf("Sign concordance test: %d of %d variants (%s%%) had associations with %s and %s in the same direction (binomial test P = %s).", same, as.integer(k), format(round(100 * same / k)), cx$p$exName, cx$p$outName, .fp(suppressWarnings(as.numeric(s$p))))) }
  r <- g("rucker", "rucker_model"); qd <- g("rucker", "q_diff")
  lab <- c(A = "the fixed-effect IVW model", B = "the random-effects IVW model", C = "the fixed-effect MR-Egger model", D = "the random-effects MR-Egger model")
  if (!is.null(r) && !is.null(r$note) && !is.na(r$note) && r$note %in% names(lab)) out <- c(out, sprintf("Rucker's model selection chose %s (model %s)%s.", lab[[r$note]], r$note,
    if (!is.null(qd) && is.finite(suppressWarnings(as.numeric(qd$p)))) sprintf("; the fall in Q from adding the MR-Egger intercept was %.2f (P = %s)", as.numeric(qd$value), .fp(as.numeric(qd$p))) else ""))
  out
}
#' Round 102: the limitation sentence about heterogeneity, for pairs whose IVW Cochran's Q has P below 0.05.
heterogeneity_limitation <- function(ctxs) {
  het <- vapply(ctxs, function(cx) { d <- Filter(function(d) identical(d$method, "ivw_mre") && identical(d$name, "cochran_q"), cx$pay$diagnostics %||% list())
    length(d) > 0 && is.numeric(d[[1]]$p) && isTRUE(d[[1]]$p < 0.05) }, TRUE)
  if (!any(het)) return(NULL)
  who <- if (length(ctxs) == 1L) "Cochran's Q showed" else (if (sum(het) == length(ctxs)) (if (length(ctxs) == 2L) "In both single-exposure pairs, Cochran's Q showed" else sprintf("In all %d single-exposure pairs, Cochran's Q showed", length(ctxs))) else sprintf("In %d of %d single-exposure pairs, Cochran's Q showed", sum(het), length(ctxs)))   # Round 116 (I-31): multivariable models are reported in their own sentence
  # Round 134 (A-104): the sentence follows the IVW model of the settings and the methods that were run
  fx <- any(vapply(ctxs[het], function(cx) identical(as.character(unlist(cx$settings$ivw_model %||% "mre_floor"))[1], "fixed"), TRUE)); rb <- length(setdiff(unlist(lapply(ctxs[het], function(cx) cx$methods)), NOT_ROBUST_KEYS))
  paste0(who, " more heterogeneity between the variants than chance allows (P < 0.05), which usually reflects horizontal pleiotropy. ", if (fx) "The IVW estimate uses a fixed-effect model, so its confidence interval does not allow for this heterogeneity and may be too narrow" else "The IVW estimate uses multiplicative random effects to allow for it",
    if (rb) if (rb == 1L) ", and the robust method estimates the effect under other assumptions" else ", and the robust methods estimate the effect under other assumptions", "; heterogeneity was reported, not removed [Burgess 2023].")
}
OVERLAP_NO_METHOD <- " None of the methods run corrects for it; consider an outcome from a different cohort or a method that allows for overlapping samples (MRlap, or GRAPPLE with the correlation between the exposure and outcome estimates entered; with full summary statistics also MR-APSS, CAUSE or LHC-MR)."
#' Round 134 (A-106): the overlap limitation once methods that allow for sample overlap were run across the pairs (adj: their names).
overlap_across_text <- function(lim, adj) {
  z <- sprintf("%s, reported in the Results, allow%s for sample overlap; compare %s with the IVW estimate.", .and_join(adj), if (length(adj) == 1L) "s" else "", if (length(adj) == 1L) "its estimate" else "their estimates")
  vapply(lim, function(x) if (grepl(OVERLAP_NO_METHOD, x, fixed = TRUE)) sub(OVERLAP_NO_METHOD, paste0(" The IVW and the other estimates of the single analyses were not corrected for it; ", z), x, fixed = TRUE)
    else if (grepl("designed to allow for sample overlap; compare", x, fixed = TRUE)) paste0(x, " ", toupper(substr(z, 1, 1)), substr(z, 2, nchar(z))) else x, "", USE.NAMES = FALSE)
}
#' Round 134 (A-107): what the replay check says about the numbers, by its result (st: the status of every pair).
replay_limit_text <- function(st) {
  ok <- st %in% c("identical", "within_tolerance"); n <- length(st)
  a <- if (all(ok)) "The replay check shows that the saved scripts and data reproduce these numbers; it does not show that they reproduce a published study."
    else if (!any(ok)) sprintf("The replay check did not confirm these numbers: it was %s. They should not be reported before a rerun of the saved scripts reproduces them.", .replay_words(st))
    else sprintf("The replay check confirmed the numbers of %d of %d pairs; for the others it was %s, and those numbers should not be reported before a rerun reproduces them. It does not show that the numbers reproduce a published study.", sum(ok), n, .replay_words(st[!ok]))
  paste(a, "A comparison with earlier work needs the same instruments (variant list and source dataset IDs), the same exclusions (for example LD with traits that confound the exposure), proxy settings (r2 and minor allele frequency for palindromic variants), harmonisation rules, outlier removal and model (fixed or random effects); differences in any of these can change the estimate, its P value and the heterogeneity.")
}
#' The limitation sentences about sample overlap. Overlap is never calculated by MR Studio; the sentence says what the analyst declared.
overlap_limitations <- function(ctxs) {
  real <- Filter(function(cx) !isTRUE(cx$simulated), ctxs)
  bias <- "Overlap biases estimates toward the observational association, most strongly with weak instruments."
  untested <- "Sample overlap between the exposure and outcome studies was not tested. "
  if (!length(real)) return("The simulated exposure and outcome were generated independently, so their samples do not overlap. With real data, overlap biases estimates toward the observational association, most strongly with weak instruments.")
  # Round 116 (I-12): a multivariable set is "the exposure studies (A, B) and the outcome study C"; every sentence says which studies
  st_of <- function(cx) if (isTRUE(cx$mv)) nm(cx) else paste0("the studies of ", nm(cx))   # Round 118 (I-108): never "the studies of the exposure studies"
  nm <- function(cx) if (isTRUE(cx$mv)) paste0("the exposure studies (", paste(cx$labels %||% cx$p$exNames, collapse = ", "), ") and the outcome study ", cx$p$outName %||% "") else paste0(cx$p$exName %||% cx$p$ex %||% "exposure", " and ", cx$p$outName %||% cx$p$out %||% "outcome")
  ovr <- c(grapple = "GRAPPLE", mvgrapple = "MVMR GRAPPLE", mrlap = "MRlap")   # methods that allow for overlap with the outcome sample; GRAPPLE only when the correlation is entered (Round 134, A-213)
  ovr_used <- function(cxs) { u <- unique(unlist(lapply(cxs, function(cx) setdiff(c(cx$methods, as.character(cx$ce$method)), if (!isTRUE((cx$settings$gr_rho_xy %||% 0) != 0)) c("grapple", "mvgrapple"))))); unname(ovr[intersect(names(ovr), u)]) }
  ans <- vapply(real, function(cx) cx$overlap$answer %||% "unanswered", "")
  out <- character(0)
  none <- real[ans == "none"]; some <- real[ans == "some"]; rest <- real[!(ans %in% c("none", "some"))]
  det <- function(cx) paste0(nm(cx), if (!is.null(cx$overlap$pct)) sprintf(" (about %s%% of the people)", format(cx$overlap$pct)) else "", if (nzchar(cx$overlap$note %||% "")) paste0(" [", cx$overlap$note, "]") else "")
  if (length(none)) out <- c(out, paste0(untested, "The analyst stated that ", paste(vapply(none, function(cx) paste0(st_of(cx), if (nzchar(cx$overlap$note %||% "")) paste0(" [", cx$overlap$note, "]") else ""), ""), collapse = "; "), " do not share participants. This is a declaration and MR Studio did not verify it."))
  if (length(some)) { ou <- ovr_used(some)
    out <- c(out, paste0("The analyst stated that ", paste(vapply(some, function(cx) sub(nm(cx), st_of(cx), det(cx), fixed = TRUE), ""), collapse = "; "), " share participants. ", bias, if (length(ou)) sprintf(" Of the methods run, %s %s designed to allow for sample overlap; compare %s with the IVW estimate.", paste(ou, collapse = " and "), if (length(ou) == 1L) "is" else "are", if (length(ou) == 1L) "its estimate" else "their estimates") else OVERLAP_NO_METHOD)) }
  if (length(rest)) out <- c(out, paste0(untested, "The cohorts of ", paste(vapply(rest, nm, ""), collapse = "; "), " were not checked by the analyst. ", bias))
  out
}
#' Steiger test numbers of one pair, read from the saved diagnostics (NULL when the test was not run).
# ---- Round 45: bidirectional MR. Two ordinary pairs with the roles swapped; this only reads them side by side. ----
BIDIR_METHODS_TEXT <- "To assess the direction of effect, each analysis was repeated with the roles of exposure and outcome reversed (bidirectional MR), using instruments of the original outcome and the same methods and settings [Burgess 2023]."
#' Round 134 (A-091): the limitation on methods for both directions at once follows what was run (it always said "were not run").
bidir_limits_text <- function(ran = character()) if (!length(ran)) BIDIR_LIMITS_TEXT else
  sprintf("Bidirectional MR compares two separate analyses. It does not estimate the genetic correlation between the traits. The effects in both directions were also modelled at once with %s, which rests%s on assumptions of its own; its estimates should be compared with those of the two separate analyses. Variants associated with both traits, or pleiotropy shared by the two sets of instruments, can produce apparent effects in both directions.", .and_join(ran), if (length(ran) > 1L) " in each case" else "")
BIDIR_LIMITS_TEXT <- "Bidirectional MR compares two separate analyses. It does not estimate the genetic correlation between the traits, and methods that model effects in both directions at once (bidirectional MR-cML, LHC-MR) were not run. Variants associated with both traits, or pleiotropy shared by the two sets of instruments, can produce apparent effects in both directions."
bidir_pairs <- function(ctxs) { out <- list(); n <- length(ctxs); if (n < 2) return(out)
  tk <- function(id) .bidir_trait(id); X <- lapply(ctxs, function(cx) tk(cx$p$ex)); Y <- lapply(ctxs, function(cx) tk(cx$p$out))   # Round 134 (A-099): the two directions of an OpenGWAS study are separate downloads of the same two datasets
  for (i in seq_len(n - 1L)) for (j in (i + 1L):n) if (identical(X[[i]], Y[[j]]) && identical(Y[[i]], X[[j]])) out[[length(out) + 1L]] <- c(i, j)
  out }
.kept_ids <- function(cx) vapply(Filter(function(v) isTRUE(v$keep), cx$pay$variants %||% list()), function(v) as.character(v$id), "")
#' Round 134 (A-207): rows of ce that repeat the IVW estimate (MR-PRESSO without outliers, radial IVW with first-order weights). The interval is not compared: those methods take it from
#' a t distribution, so it never was the same and nothing was merged.
.ivw_repeats <- function(ce) { i0 <- which(ce$method %in% "ivw_mre")[1]; b <- suppressWarnings(as.numeric(ce$estimate)); if (is.na(i0)) return(rep(FALSE, nrow(ce)))
  d <- seq_len(nrow(ce)) != i0 & ce$method %in% c("presso", "radial", "ivw_steiger") & abs(b - b[i0]) <= 1e-7 * max(1e-3, abs(b[i0])); d[is.na(d)] <- FALSE; d }
bidir_verdict <- function(pf, pr) {
  sf <- isTRUE(pf < 0.05); sr <- isTRUE(pr < 0.05)
  if (sf && !sr) "forward" else if (!sf && sr) "reverse" else if (sf && sr) "both" else "neither" }
bidir_results_text <- function(a, b, lv = NULL) {
  iv <- function(cx) cx$ce[cx$ce$method == "ivw_mre", , drop = FALSE]; fa <- iv(a); fb <- iv(b)
  X <- a$p$exName; Y <- a$p$outName
  if (!nrow(fa) || !nrow(fb)) return(sprintf("Bidirectional analysis (%s and %s): the IVW estimate is missing in one direction, so the two directions cannot be compared.", X, Y))
  v <- bidir_verdict(fa$p[1], fb$p[1]); sh <- length(intersect(.kept_ids(a), .kept_ids(b)))
  vt <- switch(v, forward = sprintf("The evidence supports an effect of %s on %s. For %s on %s it is not clear, which does not show that there is no such effect: its confidence interval shows what remains possible.", X, Y, Y, X),
                  reverse = sprintf("The evidence supports an effect of %s on %s. For %s on %s it is not clear, which does not show that there is no such effect: its confidence interval shows what remains possible. An association between the two traits may reflect the reverse direction.", Y, X, X, Y),
                  both = "Both directions gave P below 0.05, which can reflect a feedback loop between the traits or pleiotropy shared by the two sets of instruments; neither direction can be taken as causal on this evidence alone.",
                  neither = "Neither direction gave P below 0.05.")
  if (!is.null(lv) && v != "neither") { nm <- c(sprintf("%s on %s", X, Y), sprintf("%s on %s", Y, X)); s0 <- c(fa$p[1], fb$p[1]) < SIG_LEVEL; s1 <- s0 & c(fa$p[1], fb$p[1]) < lv$a; s0[is.na(s0)] <- FALSE; s1[is.na(s1)] <- FALSE   # Round 134 (A-239)
    vt <- paste(vt, sprintf("At the level corrected for the %d tests of the study (P below %s), %s.", lv$m, format(signif(lv$a, 3)), if (!any(s1)) "neither direction is clear" else if (all(s1 == s0)) "this does not change" else sprintf("only the effect of %s remains clear", nm[s1]))) }
  st <- function(cx) { f <- steiger_facts(cx); if (is.null(f)) NULL else switch(steiger_state(f), supported = "supported", reversed = "spoke against", unclear = "was unclear about", failed = "could not be done for") }
  sa <- st(a); sb <- st(b)
  sprintf("Bidirectional analysis (%s and %s): IVW %s -> %s %s; %s -> %s %s. %s %s%s", X, Y, X, Y, .ci_phrase(fa[1, ], fa$scale[1]), Y, X, .ci_phrase(fb[1, ], fb$scale[1]), vt,
    if (sh) sprintf("%d variant%s %s instruments in both directions.", sh, if (sh == 1) "" else "s", if (sh == 1) "was an" else "were") else "No variant was an instrument in both directions.",
    if (!is.null(sa) && !is.null(sb)) sprintf(" The Steiger test %s the direction %s -> %s and %s %s -> %s.", sa, X, Y, sb, Y, X) else "")
}

SIG_LEVEL <- 0.05   # Round 134 (A-205): the level at which an effect is called clear. The setting "alpha" belongs to the radial outlier test and was used here by mistake
#' Round 134 (A-206): the three answers of the Steiger test, as on the screen: supported, reversed or unclear (P of 0.05 or more).
# Round 143 (A-611): a test without a P value was called "unclear" ("P = NA"); with 1,000 variants the sum of R2 was 1.438, which no set of independent variants can give
steiger_why_failed <- function(f) { r <- c("exposure", "outcome")[c(isTRUE(f$r2x >= 1), isTRUE(f$r2y >= 1))]
  if (length(r)) sprintf("the variants together would explain all or more than all of the variance of the %s, which is impossible; this happens when variants are not independent or when a sample size, effect or standard error is not right", paste(r, collapse = " and of the ")) else "its P value could not be computed from these data" }
steiger_state <- function(f) if (!is.finite(f$p)) "failed" else if (f$p >= 0.05) "unclear" else if (isTRUE(f$ok)) "supported" else "reversed"
steiger_facts <- function(cx) {
  dg <- Filter(function(d) identical(d$method, "steiger"), cx$pay$diagnostics); if (!length(dg)) return(NULL)
  g <- function(n) { x <- Filter(function(d) identical(d$name, n), dg); if (length(x)) x[[1]] else NULL }
  d <- g("steiger_direction"); if (is.null(d)) return(NULL)
  bx <- g("steiger_exposure_binary"); by <- g("steiger_outcome_binary")   # absent in studies saved before Round 16 (continuous only then)
  list(ok = isTRUE(as.numeric(d$value) == 1), p = as.numeric(d$p), r2x = as.numeric(g("steiger_r2_exposure")$value), r2y = as.numeric(g("steiger_r2_outcome")$value),
       wrong = as.numeric(g("steiger_variants_wrong_way")$value), n = as.numeric(g("steiger_variants")$value),
       bin_x = !is.null(bx) && isTRUE(as.numeric(bx$value) == 1), bin_y = !is.null(by) && isTRUE(as.numeric(by$value) == 1),
       note_x = if (is.null(bx)) "" else as.character(bx$note), note_y = if (is.null(by)) "" else as.character(by$note))
}
#' TRUE when any pair ran the Steiger test with a binary trait (liability-scale variance explained, Lee 2012).
steiger_any_binary <- function(ctxs) any(vapply(ctxs, function(cx) { f <- steiger_facts(cx); !is.null(f) && (f$bin_x || f$bin_y) }, TRUE))
# Round 136 (A-558): the R2 of the Steiger test (from beta, SE and N) beside another R2 for F (from EAF, which takes the exposure SD as 1)
.r2_note <- function(r2x, fs) { f <- suppressWarnings(as.numeric(fs$f_all$r2 %||% NA)); if (!length(f) || !is.finite(f) || !is.finite(r2x) || f <= 0 || abs(r2x / f - 1) < 0.05 || !grepl("^EAF", fs$f_r2$r2_from %||% "")) return("")
  sprintf(" This variance explained in the exposure (%s) differs from the %s behind the overall F statistic: here it comes from beta, SE and sample size, there from beta and allele frequency, which takes the exposure as having a standard deviation of 1.", .fnum(r2x, 3), trimws(formatC(f, digits = 3, format = "g"))) }
# Round 136 (A-560): menu paths and the advice of an R package to its user do not belong in a manuscript
.ms_clean <- function(x) { if (!length(x)) return(x)
  x <- gsub("[.]? *(Download it in|Download it under|Install it in) Settings > Data and access", "", x); x <- gsub(" *[(]Settings > Data and access[)]", "", x)
  x <- gsub("its R package warned: May not converge to minimums with some given start points and maximum number of iterations?,[^.]*[.] Could try increasing number of iterations [(]maxit[)] or try different start points([.] Note: If multiple random start points are used, this warning does not likely affect results?)?", "its R package warned that the fit may not have converged from every start point", x)
  gsub("; use more simulated datasets, for example ([0-9,]+), and compare with the estimate of all variants", ", so they may change when the analysis is repeated [Authors: run MR-PRESSO again with more simulated datasets, for example \\1]", x) }
.prev_of <- function(note) sub(".*prevalence ", "", note)
# Round 95: a bidirectional study, and pairs whose exposure is a binary trait (read per unit of its log odds)
.ctx_bidir <- function(ctxs) any(vapply(ctxs, function(cx) isTRUE(cx$p$rev), TRUE))
.ctx_bin_x <- function(ctxs) Filter(function(cx) { id <- cx$p$ex; if (!is.character(id) || length(id) != 1L) return(FALSE); startsWith(id, "lib:") && identical(tryCatch(.eff_scale(library_recipe(sub("^lib:", "", id))), error = function(e) NULL), "log_or") }, ctxs)
#' Round 119 (I-291, option 3): the datasets the pairs used converted from the 0/1 (linear) scale to log odds ratios, as each pair ran
#' them (the record kept with the pair; a conversion since undone is taken from the dataset's history).
scale_used <- function(ctxs) { out <- list()
  for (cx in ctxs) { sc <- cx$pay$ds_scale; if (is.null(sc) || !length(sc)) next
    for (id in names(sc)) { d <- as.character(sc[[id]] %||% "")[1]; if (is.na(d) || !nzchar(d) || !is.null(out[[id]])) next
      rec <- tryCatch(library_recipe(sub("^lib:", "", id)), error = function(e) NULL); if (is.null(rec)) next
      cv <- if (identical(rec$scale_conversion$date, d)) rec$scale_conversion else Find(function(x) identical(x$action, "converted") && identical(x$date, d), rec$scale_history %||% list())
      if (!is.null(cv)) out[[id]] <- list(name = rec$trait, k = as.numeric(cv$k), ncase = cv$ncase, ncontrol = cv$ncontrol, date = d, confirmed = cv$counts_confirmed %||% "", src = cv$counts_source %||% "") } }
  out }
#' Round 119 (I-296): the multivariable pairs get the conversion sentence and its limitation for the datasets only they used (the
#' univariable text covers the others), and the caution for each binary exposure of the model.
mv_scale_text <- function(txt, mvx, uni = list()) {
  un <- names(tryCatch(scale_used(uni), error = function(e) list()))
  mo <- lapply(mvx, function(cx) { sc <- cx$pay$ds_scale; if (length(sc)) cx$pay$ds_scale <- sc[setdiff(names(sc), un)]; cx })
  m <- tryCatch(scale_methods_text(mo), error = function(e) NULL); l <- tryCatch(scale_limitations(mo), error = function(e) NULL)
  isbin <- function(id) is.character(id) && length(id) == 1L && startsWith(id, "lib:") && identical(tryCatch(.eff_scale(library_recipe(sub("^lib:", "", id))), error = function(e) NULL), "log_or")
  bx <- unique(unlist(lapply(mvx, function(cx) { ids <- as.list(unlist(cx$p$ex)); nm <- unlist(cx$p$exNames); if (length(nm) != length(ids)) nm <- unlist(ids)
    nm[vapply(ids, isbin, TRUE)] })))
  b <- if (length(bx)) sprintf("In the multivariable analysis %s %s binary: %s direct effect is per unit increase in the log odds of the exposure and reflects the liability to the trait rather than having it, so it should be read with care [Burgess 2018a].",
    paste(bx, collapse = " and "), if (length(bx) == 1L) "is" else "are", if (length(bx) == 1L) "its" else "each") else NULL
  txt$methods <- c(txt$methods, m); txt$limitations <- c(txt$limitations, l, b); txt
}
scale_methods_text <- function(ctxs) { u <- scale_used(ctxs); if (!length(u)) return(NULL)
  fm <- function(x) format(as.numeric(x), big.mark = ",")
  s <- paste(vapply(u, function(x) sprintf("The effects of %s were reported on the 0/1 (linear) scale of a linear model and were converted to log odds ratios before the analysis, as log OR = beta / (k (1 - k)) and SE = se / (k (1 - k)), where k = %s is the share of cases%s [Lloyd-Jones 2018].",
    x$name, format(signif(x$k, 3)), if (!is.null(x$ncase) && !is.null(x$ncontrol)) sprintf(" (%s cases and %s controls%s)", fm(x$ncase), fm(x$ncontrol), if (nzchar(x$src %||% "")) paste0("; counts ", x$src) else "") else ""), ""), collapse = " ")   # Round 119 (I-294): where the counts came from
  cf <- vapply(u, function(x) if (nzchar(x$confirmed %||% "")) sprintf("The case and control counts of %s were checked against the original study and confirmed by the user on %s.", x$name, x$confirmed) else "", "")   # Round 119 (I-291 tick)
  paste(c(s, cf[nzchar(cf)], "The conversion changes the scale of the effects only: their P values, directions and significance are unchanged."), collapse = " ") }
scale_limitations <- function(ctxs) { u <- scale_used(ctxs); if (!length(u)) return(NULL)
  sprintf("The conversion of %s from the 0/1 scale to log odds ratios is an approximation [Lloyd-Jones 2018]: it is most accurate when the share of cases is small and the effects are modest, and less accurate for a common outcome or large effects.",
    paste(vapply(u, `[[`, "", "name"), collapse = " and ")) }
binary_exposure_limitations <- function(ctxs) { b <- .ctx_bin_x(ctxs); if (!length(b)) return(NULL)
  sprintf("%s %s binary: %s estimate is the change in the outcome per unit increase in the log odds of the exposure (multiply by 0.693 for a doubling of its odds), and it reflects the effect of the liability to the trait rather than of having it, so it should be read with care [Burgess 2018a].",
    paste(unique(vapply(b, function(cx) cx$p$exName %||% cx$p$ex, "")), collapse = " and "), if (length(unique(vapply(b, function(cx) cx$p$exName %||% cx$p$ex, ""))) == 1L) "is" else "are", if (length(b) == 1L) "its" else "each") }
steiger_limitations <- function(ctxs) {
  f <- lapply(ctxs, steiger_facts); ran <- !vapply(f, is.null, TRUE)
  if (!any(ran) && .ctx_bidir(ctxs)) return("The Steiger directionality test was not run. The direction of the effect was examined instead by estimating each pair in both directions (reverse MR).")
  if (!any(ran)) return("Directionality was not tested (the Steiger directionality test was not run), so reverse causation is not excluded by this analysis.")
  bad <- vapply(seq_along(f), function(i) ran[i] && !(f[[i]]$ok && is.finite(f[[i]]$p) && f[[i]]$p < 0.05), TRUE)
  c("The Steiger directionality test [Hemani 2017] compares the variance the variants explain in the exposure and in the outcome. It assumes the variants act on the outcome only through the exposure and is sensitive to measurement error and horizontal pleiotropy. It does not exclude confounding or reverse causation.",
    {
      pv <- unlist(lapply(ctxs[ran], function(cx) { fx <- steiger_facts(cx); c(if (fx$bin_x) sprintf("%s %s", cx$p$exName, .prev_of(fx$note_x)), if (fx$bin_y) sprintf("%s %s", cx$p$outName, .prev_of(fx$note_y))) }))
      if (length(pv)) sprintf("For binary traits the variance explained was computed on the liability scale [Lee 2012] and depends on the population prevalence entered by the analyst (%s); a different prevalence can change the result.", paste(pv, collapse = "; ")) else NULL
    },
    if (any(bad)) sprintf("For %s the test did not clearly support the assumed direction.", paste(vapply(ctxs[bad], function(cx) sprintf("%s -> %s", cx$p$exName, cx$p$outName), ""), collapse = "; ")),
    if (any(!ran)) sprintf("The test was not run for %s.", paste(vapply(ctxs[!ran], function(cx) sprintf("%s -> %s%s", cx$p$exName, cx$p$outName, .steiger_why_not(cx)), ""), collapse = "; ")))   # Round 118 (I-108): with the reason
}
AVAIL_SIM <- "No external data were used: the traits are simulated by MR Studio."
AVAIL_SCRIPTS <- "The analysis scripts, the harmonised data tables used in every calculation, all result tables and the replay check are provided in the reproducibility package of this study; every figure can be redrawn from the figures script of its pair (05_figures/make_figures.R)."
#' Round 99: the Data availability sentence; OpenGWAS dataset IDs and imported files are named separately when a study has both.
#' Round 123 (I-485): the listed variants that the exposure dataset does not have, named in the Methods text.
.listed_lost <- function(pr, ex) {
  r <- tryCatch(library_recipe(sub("^lib:", "", as.character(unlist(ex))[1])), error = function(e) NULL); a <- unlist(r$listed$absent); if (!length(a)) return("")
  sprintf(" (not in the dataset: %s)", paste(a, collapse = ", "))
}
.ogw_both <- function(sx, sy) (!is.null(sx$og) || !is.null(sx$vcf)) && (!is.null(sy$og) || !is.null(sy$vcf))   # Round 100
.avail_sentence <- function(src) {
  # Round 116 (I-31): one entry per dataset; the entry with its citation wins over a bare ID from a multivariable or mediation step
  key <- sub(" \\(.*$", "", src); src <- vapply(unique(key), function(k) { v <- src[key == k]; v[which.max(nchar(v))] }, "", USE.NAMES = FALSE)
  og <- grepl("^OpenGWAS:", src)
  sprintf("Summary statistics were %s.", paste(c(if (any(og)) sprintf("obtained from the public OpenGWAS database (api.opengwas.io), dataset IDs: %s", paste(sub("^OpenGWAS:", "", src[og]), collapse = "; ")),
    if (any(!og)) sprintf("read from the files %s [Add the public source, accession number or DOI of each file.]", paste(src[!og], collapse = "; "))), collapse = "; and ")) }
#' Round 50: univariable pairs go through the text below; multivariable ones get their own paragraphs (mv_add_text).
#' Round 123 (I-503): a dataset whose ancestry is mixed or not reported is a limitation, as the Check step says (known ancestries that differ
#' are described by pop_facts).
ancestry_limitations <- function(ctxs) { nm <- list()
  for (cx in ctxs) if (!isTRUE(cx$simulated)) { ex <- as.character(unlist(cx$p$ex)); lb <- if (isTRUE(cx$mv)) as.character(unlist(cx$labels)) else cx$p$exName
    if (length(lb) == length(ex)) nm[ex] <- lb; if (length(cx$p$out) == 1L && length(cx$p$outName) == 1L) nm[[cx$p$out]] <- cx$p$outName }
  a <- vapply(names(nm), function(i) if (!startsWith(i, "lib:")) "skip" else tryCatch({ r <- library_recipe(sub("^lib:", "", i)); v <- .gwas_pop(r) %||% r$facts$ancestry; if (.is_placeholder(v %||% "")) "none" else if (grepl("^mixed", v, ignore.case = TRUE)) "mixed" else "known" }, error = function(e) "skip"), "")
  w <- function(k) unique(unlist(nm[a == k])); n0 <- w("none"); mx <- w("mixed")
  c(if (length(n0)) sprintf("The ancestry of the GWAS of %s is not reported in %s, so whether the exposure and outcome samples come from the same population could not be established; a difference can bias two-sample MR estimates, usually toward the null [Li 2026].", .plain_and(n0), if (length(n0) == 1L) "its dataset record" else "their dataset records"),
    if (length(mx)) sprintf("The GWAS of %s pooled participants of more than one ancestry, so %s allele frequencies and linkage disequilibrium can differ from those of the other samples and of the reference panel.", .plain_and(mx), if (length(mx) == 1L) "its" else "their")) }
#' Round 129 (A-004): the chosen methods that a pair's data do not support, with the reason each method's own check gave.
left_out_text <- function(ctxs) {
  z <- unlist(lapply(ctxs, function(cx) vapply(cx$pay$left_out %||% list(), function(f) sprintf("%s%s (%s)", f$method_name, if (length(ctxs) > 1L) sprintf(" for %s -> %s", cx$p$exName %||% "", cx$p$outName %||% "") else "", sub("\\.$", "", f$reason)), "")))
  if (!length(z)) NULL else sprintf("The following chosen method%s could not be applied to the data and %s left out before the analysis: %s.", if (length(z) == 1L) "" else "s", if (length(z) == 1L) "was" else "were", paste(z, collapse = "; "))
}
#' The methods of a saved pair without those left out of its run, so no text describes a method that was never applied.
#' Round 131 (A-039): nor a method that stopped with an error.
.ran_methods <- function(p, pay) setdiff(as.character(unlist(p$methods)), vapply(c(pay$left_out %||% list(), pay$failed %||% list()), function(f) as.character(f$method), ""))
#' Round 131 (A-039): the chosen methods that stopped with an error, with the reason; one sentence for two-sample and multivariable pairs.
failed_text_report <- function(ctxs) {
  z <- unlist(lapply(seq_along(ctxs), function(i) vapply(ctxs[[i]]$pay$failed %||% list(), function(f) sprintf("%s%s (%s)", f$method_name %||% f$method, if (length(ctxs) > 1L) sprintf(" in pair %d", i) else "", f$reason %||% "it stopped with an error"), "")))
  if (!length(z)) NULL else sprintf("The following chosen method%s did not finish and %s not part of the results: %s.", if (length(z) == 1L) "" else "s", if (length(z) == 1L) "is" else "are", paste(z, collapse = "; "))
}
#' Round 134 (A-358): RadialMR, simex and MR-PRESSO take the standard error of their regression as it is, also when the variants vary less than expected by chance;
#' IVW and MR-Egger do not let it fall below that of a fixed-effect model. Without this sentence a narrower interval of radial IVW looked like a more precise result.
#' Round 136 (A-558): the Methods names the number of variants that MRMix needs; a pair with fewer is a limitation.
mrmix_few_text <- function(ctxs) { z <- Filter(function(cx) !isTRUE(cx$mv) && "mrmix" %in% as.character(cx$ce$method) && isTRUE(cx$ce$n_ivs[cx$ce$method == "mrmix"][1] < 100), ctxs); if (!length(z)) return(NULL)
  sprintf("MRMix was developed for about 100 or more variants and had %s here, so its estimate may be unstable.", .plain_and(vapply(z, function(cx) sprintf("%d for %s on %s", as.integer(cx$ce$n_ivs[cx$ce$method == "mrmix"][1]), cx$p$exName, cx$p$outName), ""))) }
under_text <- function(ctxs) {
  z <- lapply(ctxs, function(cx) { if (isTRUE(cx$mv) || is.null(cx$ce)) return(NULL); q <- Filter(function(d) identical(d$method, "ivw_mre") && identical(d$name, "cochran_q"), cx$pay$diagnostics %||% list())
    v <- if (length(q)) suppressWarnings(as.numeric(c(q[[1]]$value %||% NA, q[[1]]$df %||% NA))) else c(NA, NA); m <- intersect(c("radial", "radegger", "egger_simex", "presso"), as.character(cx$ce$method))
    if (length(v) == 2L && all(is.finite(v)) && v[1] < v[2] && length(m)) list(pair = sprintf("%s on %s", cx$p$exName, cx$p$outName), m = m) else NULL })
  z <- Filter(Negate(is.null), z); if (!length(z)) return(NULL); m <- unname(c(radial = "radial IVW", radegger = "radial MR-Egger", egger_simex = "MR-Egger (SIMEX)", presso = "MR-PRESSO")[unique(unlist(lapply(z, `[[`, "m")))])
  sprintf("The variants of %s varied less than expected by chance (Cochran's Q below its degrees of freedom). The standard error%s of %s %s of the original R package%s, which can then be smaller than in a fixed-effect model, whereas the default IVW and MR-Egger do not go below it; a narrower interval of %s here does not mean a more precise estimate.",
    .plain_and(unique(vapply(z, `[[`, "", "pair"))), if (length(m) == 1L) "" else "s", .plain_and(m), if (length(m) == 1L) "is that" else "are those", if (length(m) == 1L) "" else "s", if (length(m) == 1L) "this method" else "these methods")
}
# Round 146 (A-619): the variants each complete-GWAS method got and those left out, for the Methods text; only pairs with a result
.prep_notes <- function(h, pairs, method) { fo <- unique(unlist(lapply(Filter(function(p) !isTRUE(p$mv) && !is.null(p$folder), pairs), function(p) p$folder)))
  fo <- fo[file.exists(file.path(h$dir, "04_across_pairs", method, paste0(fo, "_results.csv")))]
  if (length(fo) && exists("prep_note")) prep_note(h$dir, fo, method) else character() }
report_text <- function(ctxs, study_name) {
  mvx <- Filter(function(cx) isTRUE(cx$mv), ctxs); uni <- Filter(function(cx) !isTRUE(cx$mv), ctxs)
  txt <- if (length(uni)) .report_text_uni(uni, study_name) else list(methods = sub("run in MR Studio,", sprintf("run in MR Studio %s,", .mrs_ver()), MV_INTRO_TEXT, fixed = TRUE), results = character(), limitations = "Of the three core MR assumptions, relevance was examined with the conditional strength of the instruments. Independence from confounders, and no effect of the variants on the outcome except through the exposures, cannot be proven from summary data.",
    availability = character(), legends = character(), supp = list(), supp_out = list())
  if (length(mvx)) txt <- mv_add_text(txt, mvx)
  if (length(mvx)) txt <- mv_scale_text(txt, mvx, uni)   # Round 119 (I-296)
  txt$limitations <- c(txt$limitations, ancestry_limitations(ctxs), under_text(ctxs), mrmix_few_text(ctxs))   # Round 123 (I-503); Round 134 (A-358); Round 136 (A-558)
  txt$methods <- c(txt$methods, left_out_text(ctxs))   # Round 129 (A-004)
  for (cx in uni) for (hs in cx$harm_sens %||% list()) { iv <- Filter(function(e) identical(e$method, "ivw_mre") && identical(e$estimand, "causal_effect"), hs$pay$estimates %||% list())   # Round 109: harmonisation action as a sensitivity analysis
    if (identical(hs$kind, "palcut")) next   # Round 119 (I-127F): described in the palindromic paragraph
    txt$methods <- c(txt$methods, sprintf("As a sensitivity analysis, %s -> %s was harmonised again with TwoSampleMR action %d (%s; primary analysis action %s): %s flipped, %s palindromic dropped, %s instruments kept%s.", cx$p$exName, cx$p$outName, as.integer(hs$action), HARM_ACTIONS[[as.character(hs$action)]], cx$ledger$harmonise_action %||% "2", hs$counts$flipped %||% "?", hs$counts$dropped_palindromic %||% "?", hs$counts$kept %||% "?",
      if (length(iv)) paste0("; IVW ", .ci_phrase(as.data.frame(iv[[1]][c("estimate", "ci_lower", "ci_upper", "ci_level", "p")]), iv[[1]]$scale)) else "")) }
  for (cx in uni) for (ss in Filter(function(x) !grepl("^harm[123]$", x$kind %||% ""), cx$sens_all %||% list())) txt$results <- c(txt$results, sens_sentence(cx, ss))   # Round 118 (I-78): every sensitivity set
  sa <- Filter(function(cx) "egger_simex" %in% (cx$methods %||% character()) && isTRUE(simex_i2gx(cx) < SIMEX_I2GX), uni)   # Round 109: SIMEX added by itself
  if (length(sa)) { bs <- vapply(sa, function(cx) i2gx_bias_text(cx$overlap$answer), ""); ov <- any(vapply(sa, function(cx) isTRUE(cx$overlap$answer %in% c("some", "unknown")), TRUE))   # Round 117 (I-50): by the overlap answer
    why <- if (length(unique(bs)) == 1L) paste0("Below this threshold ", bs[1], " (violation of the NOME assumption)") else paste(vapply(seq_along(sa), function(i) sprintf("For %s -> %s, %s", sa[[i]]$p$exName, sa[[i]]$p$outName, bs[i]), ""), collapse = ". ")
    txt$methods <- c(txt$methods, sprintf("MR-Egger with SIMEX correction is reported because I2GX was below 0.9 (%s). %s [Bowden 2016a%s].",
      paste(vapply(sa, function(cx) sprintf("%s -> %s: %.2f", cx$p$exName, cx$p$outName, simex_i2gx(cx)), ""), collapse = "; "), why, if (ov) "; Burgess 2016, Genet Epidemiol" else "")) }
  txt <- rapply(txt, function(z) gsub("I2GX", "I\u00b2GX", z, fixed = TRUE), classes = "character", how = "replace")   # Round 117 (I-50)
  sci_thr_text(grammar_counts(txt))   # Round 109: P cut points in scientific form (5e-6, not 0.000005 or 5e-06); Round 117 (I-49): 1 variant was
}
#' Round 127 (A-006): the data perturbation of MR-cML and MVMR-cML with its number of perturbations, which the standard error and P depend on.
#' Round 134 (A-161): from how many points the likelihood was searched. Results saved before have no such setting: one point, 0.
.cml_starts_txt <- function(main, pert = NULL) if (!isTRUE(as.numeric(main %||% 0) > 0) && !isTRUE(as.numeric(pert %||% 0) > 0)) "with the likelihood searched from one starting point (0)" else sprintf("with the likelihood searched from 0 and %s random starting points%s", format(main %||% 0L), if (is.null(pert)) "" else sprintf(" (%s for each perturbation)", format(pert)))
.cml_dp_txt <- function(dp, pert) if (identical(dp, "ma")) "" else sprintf(" and %s data perturbations", format(pert %||% 200L))
#' Round 127 (A-008): which P bootstrap MR-Egger gives. Results saved before Round 127 hold the package's one-sided P, and the text says so.
.egger_boot_p_txt <- function(ctxs) {
  nt <- unlist(lapply(ctxs, function(cx) lapply(Filter(function(d) identical(d$name, "egger_boot_nboot"), cx$pay$diagnostics %||% list()), function(d) d$note %||% "")))
  two <- grepl("two-sided", nt, fixed = TRUE); one <- "one-sided P values (the share of bootstrap estimates on the other side of zero)"; dbl <- "two-sided P values (twice the share of bootstrap estimates on the other side of zero)"
  if (!length(nt)) "" else if (all(two)) paste0(", with ", dbl, ",") else if (!any(two)) paste0(", with ", one, ",") else paste0(", with ", dbl, " for the pairs run most recently and ", one, " for the others,")
}
#' Round 134 (A-310): the regression behind bootstrap MR-Egger; results saved before used the function of TwoSampleMR, which is no weighted regression when the standard errors differ.
.egger_boot_w_txt <- function(ctxs) {
  nt <- unlist(lapply(ctxs, function(cx) lapply(Filter(function(d) identical(d$name, "egger_boot_nboot"), cx$pay$diagnostics %||% list()), function(d) d$note %||% ""))); new <- grepl("weighted regression", nt, fixed = TRUE)
  a <- ", and a regression with an intercept, weighted by the inverse variance of the outcome associations, is fitted to each draw; the function of TwoSampleMR multiplies both associations by the weights instead, which differs when the standard errors differ"
  if (!length(nt) || all(new)) a else if (!any(new)) ", with the function of TwoSampleMR [Hemani 2018], whose weighting is wrong when the standard errors of the outcome differ" else paste0(a, "; some pairs were run by an earlier version with that function [Hemani 2018]"); }
# Round 131 (A-034): the mode methods of TwoSampleMR take the interval from the normal and the P value from a t distribution
#' Round 134 (A-234): the pairs in which MR-RAPS took the estimate from the other function of the package. Round 136 (A-478): both directions.
.raps_why <- c("gave a variance of the pleiotropic effects that does not solve the equation of the method", "gave an effect that is far from the maximum of the robust likelihood", "gave no result")
.raps_fn_txt <- function(ctxs, fun = "mr.raps") paste0(vapply(1:3, function(k) .raps_fn_one(ctxs, k, .raps_why[k], fun), ""), collapse = "") |> paste0(.raps_fn_one(ctxs, 4, "", fun))
.raps_fn_one <- function(ctxs, k, why, fun) { L <- Filter(function(cx) "raps" %in% cx$methods, ctxs); u <- vapply(L, function(cx) any(vapply(cx$pay$diagnostics %||% list(), function(d) identical(d$method, "raps") && identical(d$name, "raps_function") && identical(as.numeric(d$value), as.numeric(k)), TRUE)), TRUE)
  if (!any(u)) return(""); wh <- if (all(u)) (if (length(u) == 1L) "Here" else "In every pair") else sprintf("For %s", .and_join(vapply(L[u], function(cx) sprintf("%s on %s", cx$p$exName, cx$p$outName), "")))
  if (k == 4) return(sprintf(" %s neither function of the package gave a result that solves the equations of the method, so this estimate should not be relied on.", wh))
  sprintf(" %s that function %s, so the estimate, its standard error and the overdispersion come from function %s of the same package%s.", wh, why, if (identical(fun, "mr.raps.mle")) "mr.raps" else "mr.raps.mle", if (identical(fun, "mr.raps.mle")) " [Zhao 2019]" else "") }
#' Round 136 (A-478): the later paper is cited when function mr.raps was chosen or gave an estimate.
.raps_refs <- function(ctxs) if (any(vapply(ctxs, function(cx) "raps" %in% cx$methods && (identical(cx$settings$raps_function, "mr.raps") || any(vapply(cx$pay$diagnostics %||% list(), function(d) identical(d$method, "raps") && identical(d$name, "raps_function"), TRUE))), TRUE))) "zhao2019"
.mode_ci_txt <- " As in the TwoSampleMR package, its confidence interval uses the normal distribution and its P value a t distribution with k - 1 degrees of freedom (k variants), so with few variants the two can disagree near the significance level."
.report_text_uni <- function(ctxs, study_name) {
  txt <- list(methods = character(), results = character(), limitations = character(), availability = character(), legends = character())
  used <- unique(unlist(lapply(ctxs, function(x) x$methods))); anysim <- any(vapply(ctxs, `[[`, TRUE, "simulated")); anyimp <- any(!vapply(ctxs, `[[`, TRUE, "simulated"))
  # Round 113: a method whose script stopped in every pair is not described as computed (the text said GRAPPLE "was computed"
  # when it had failed); the methods that did not finish are named with their reason after the descriptions
  fails <- lapply(ctxs, function(x) x$pay$failed %||% list()); fid <- lapply(fails, function(f) vapply(f, function(z) as.character(z$method), ""))
  used <- setdiff(used, Reduce(intersect, fid))
  mname <- c(ivw_steiger = "IVW after Steiger filtering", bwmr = "Bayesian weighted MR (BWMR)", grip = "MR-GRIP", mrmix = "MRMix", egger_boot = "MR-Egger with bootstrap standard errors", pwm = "penalised weighted median", smode_nome = "simple mode (NOME)", wmode_nome = "weighted mode (NOME)", rucker = "Rucker model selection", sign = "sign concordance test", ivw_mre = "inverse-variance weighted (IVW)", divw = "debiased inverse-variance weighted (dIVW)", maxlik = "two-sample maximum likelihood", mbe = "mode-based estimate (MBE)", cml = "constrained maximum likelihood (MR-cML)", robust_ivw = "robust IVW with penalised weights (MR-Robust)", pivw = "penalised inverse-variance weighted (pIVW)", mrclust = "MR-Clust clustering of the variants", gsmr = "generalised summary-data-based MR (GSMR)", grapple = "GRAPPLE", ppmr = "probabilistic MR (PPMR)", cook = "Cook's distance from the IVW regression", studres = "studentized residuals from the IVW regression", egger_rob = "MR-Egger with robust regression and penalised weights", hetpen = "heterogeneity-penalised model averaging", clr = "conditional likelihood ratio method", mvivwme = "MVMR-IVW allowing for measurement error in the exposure associations", mvgmm = "multivariable generalised method of moments (GMM)", raps = "MR-RAPS", conmix = "contamination mixture", lasso = "MR-Lasso", egger_simex = "MR-Egger with SIMEX correction", egger = "MR-Egger regression", wm = "weighted median", smed = "simple median", mode = "weighted mode", smode = "simple mode", presso = "MR-PRESSO", radial = "radial IVW", radegger = "radial MR-Egger")
  txt$methods <- c(
    paste0("We performed a two-sample Mendelian randomization (MR) analysis using summary-level genetic associations, run in MR Studio ", .mrs_ver(), ", an application that writes every analysis step and setting into R scripts that can be re-run. The analysis plan follows the structure recommended in current MR guidelines [Burgess 2023]; a draft STROBE-MR checklist [Skrivankova 2021b], filled from the recorded analysis, is provided for the authors to check and complete."))
  for (cx in ctxs) {
    p <- cx$p; st <- cx$settings
    if (cx$simulated) {
      txt$methods <- c(txt$methods, sprintf("The exposure was %s and the outcome was %s. The exposure and the outcome are simulated demonstration traits generated by MR Studio. They do not describe any real population, and no result from them may be reported as a finding.", p$exName, p$outName))
    } else {
      sx <- cx$src_x; sy <- cx$src_y
      nstr <- function(s) if (nzchar(src_n(s))) sprintf(", sample size %s", src_n(s)) else ""
      side <- function(s, what) if (!is.null(s$vcf)) sprintf("were taken from the complete summary statistics of OpenGWAS dataset %s (file %s, downloaded %s)", s$vcf$id, s$file, substr(s$vcf$downloaded %||% "", 1, 10))   # Round 100; Round 119 (I-122): the dataset facts follow in their own sentences
                                else if (!is.null(s$og)) sprintf("were obtained from the OpenGWAS database (dataset %s; accessed %s)", s$og$id, substr(s$og$downloaded_at %||% "", 1, 10))
                                else sprintf("were read from the file \"%s\" (ancestry declared as %s%s%s%s%s)", s$file, { an <- unname(LDREF_POP_NAMES[s$ancestry]); if (length(an) && !is.na(an)) an else if (.is_placeholder(s$ancestry %||% "")) "not reported" else s$ancestry }, nstr(s),
                                  if (nzchar(as.character(s$ncase %||% "")) && nzchar(as.character(s$ncontrol %||% ""))) sprintf(", %s cases and %s controls", format(as.numeric(s$ncase), big.mark = ",", scientific = FALSE), format(as.numeric(s$ncontrol), big.mark = ",", scientific = FALSE)) else "",
                                  if (as.character(s$build %||% "") %in% c("37", "38")) sprintf(", genome build GRCh%s", s$build) else "", if (nzchar(.ok_txt(s$pmid))) sprintf("; GWAS publication PMID %s, in the references", .ok_txt(s$pmid)) else "")   # Round 99; Round 118 (I-83): the paper entered at import
      ogx <- !is.null(sx$og) || !is.null(sx$vcf); ogy <- !is.null(sy$og) || !is.null(sy$vcf)
      txt$methods <- c(txt$methods, sprintf("The exposure was %s and the outcome was %s. Genetic associations with the exposure %s, and associations with the outcome %s. %s %s %s",
        p$exName, p$outName, side(sx, "were"), side(sy, "were"), ds_spec_sentence("Exposure dataset", p$ex[[1]] %||% p$ex), ds_spec_sentence("Outcome dataset", cx$out_id %||% p$out),
        if (ogx && ogy) "Ancestry, sex, sample sizes, units and genome build are as reported in the OpenGWAS metadata; MR Studio did not re-derive them from the summary statistics."
        else if (!ogx && !ogy) "Ancestry, genome build and the units of the effect sizes are as declared by the analyst when files were imported; they were not verified automatically."
        else "Facts of the OpenGWAS dataset are as reported in its metadata; those of the imported file are as declared by the analyst at import. Neither was re-derived from the summary statistics."))
      L <- cx$ledger
      if (!is.null(L) && !is.null(sx$og) && is.null(L$clump)) {
        pr <- sx$og$params; po <- if (!is.null(sy$og)) sy$og$params else NULL
        if (identical(pr$where, "list")) {   # Round 123 (I-485): the analyst's own list of variants
          txt$methods <- c(txt$methods, sprintf("Instruments were %d variants listed by the analyst%s, not selected by MR Studio. Their associations with the exposure were read from the exposure dataset (ieugwasr::associations without proxies; ieugwasr %s); %d of the %d listed variants could be used%s. No P-value threshold and no clumping was applied, so the independence of the instruments rests on the source of the list. %s Of %d instruments, %d %s absent from the outcome%s. Exposure and outcome alleles were aligned with TwoSampleMR::harmonise_data (action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous): %s",
            as.integer(pr$n_listed), .ogw_list_from(pr), sx$og$packages$ieugwasr %||% "unknown", as.integer(L$candidates), as.integer(pr$n_listed), .listed_lost(pr, cx$p$ex),
            if (!is.null(po)) sprintf("The same variants were extracted from the outcome dataset with TwoSampleMR::extract_outcome_data (%s; TwoSampleMR %s).", if (isTRUE(po$proxies)) sprintf("proxies allowed at r\u00b2 of at least %s, palindromic variants aligned by allele frequency only when the minor allele frequency was below %s", format(po$rsq), format(po$maf_threshold)) else "no proxies", sy$og$packages$TwoSampleMR %||% "unknown") else "The outcome associations were read from an imported file; instruments missing from it were not replaced by proxy variants.",
            as.integer(L$instruments), as.integer(L$missing_in_outcome), if (L$missing_in_outcome == 1) "was" else "were", if (!is.null(L$by_proxy) && L$by_proxy > 0) sprintf(" (a further %d %s found only through proxy variants)", L$by_proxy, if (L$by_proxy == 1) "was" else "were") else "", .harm_counts(L$flipped, L$dropped_palindromic, L$dropped_mismatch, L$kept)))
        } else
        txt$methods <- c(txt$methods, sprintf("Instruments were the %s of the exposure dataset (P < %s), %s (r\u00b2 < %s within %s kb, 1000 Genomes %s reference panel; ieugwasr %s). %s Of %d instruments, %d %s absent from the outcome%s. Exposure and outcome alleles were aligned with TwoSampleMR::harmonise_data (action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous): %s",
          if (isTRUE(as.numeric(pr$pval %||% 5e-8) <= 5e-8 * 1.0001)) "genome-wide significant variants" else "variants below a threshold less strict than genome-wide significance (5e-8)", .fmt_or(pr$pval), if (identical(pr$where, "server_live")) "clumped live on the OpenGWAS server with ieugwasr::tophits (force_server = TRUE)" else if (ogw_stored_clumps(pr)) "as returned by ieugwasr::tophits from the stored, pre-computed clumps of OpenGWAS (default settings, preclumped = 1)" else "clumped on the OpenGWAS server with ieugwasr::tophits",
          .fmt_or(pr$r2), .fmt_or(pr$kb, big.mark = ","), .fmt_or(pr$pop), sx$og$packages$ieugwasr %||% "unknown",
          if (!is.null(po)) sprintf("The same variants were extracted from the outcome dataset with TwoSampleMR::extract_outcome_data (%s; TwoSampleMR %s).", if (isTRUE(po$proxies)) sprintf("proxies allowed at r\u00b2 of at least %s, palindromic variants aligned by allele frequency only when the minor allele frequency was below %s", format(po$rsq), format(po$maf_threshold)) else "no proxies", sy$og$packages$TwoSampleMR %||% "unknown") else "The outcome associations were read from an imported file; instruments missing from it were not replaced by proxy variants.",
          L$instruments, L$missing_in_outcome, if (L$missing_in_outcome == 1) "was" else "were", if (!is.null(L$by_proxy) && L$by_proxy > 0) sprintf(" (a further %d %s found only through proxy variants)", L$by_proxy, if (L$by_proxy == 1) "was" else "were") else "", .harm_counts(L$flipped, L$dropped_palindromic, L$dropped_mismatch, L$kept)))
        if (isTRUE(L$ties$server) && isTRUE(L$ties$tied > 0)) txt$methods <- c(txt$methods, sprintf("%d instruments shared their P value with another instrument (%s). Because clumping was done on the OpenGWAS server, which of several variants with equal P was kept in a region could not be checked.", as.integer(L$ties$tied), p_store_phrase(L$ties)))
      } else       if (!is.null(L) && !is.null(L$clump)) {
        C <- L$clump
        og_local <- !is.null(sx$og); po <- if (og_local && !is.null(sy$og)) sy$og$params else NULL
        if (og_local) txt$methods <- c(txt$methods, sprintf("Every variant of the exposure dataset with P < %s was downloaded from OpenGWAS without clumping (ieugwasr::tophits with clump = 0; ieugwasr %s) and clumped on the analyst's computer at download, as described next. Variants with alleles other than single bases, a missing or non-positive standard error, or a repeated ID were removed before clumping.%s",
          .fmt_or(sx$og$params$pval), sx$og$packages$ieugwasr %||% "unknown",
          if (!is.null(po)) sprintf(" The independent instruments described next were looked up in the outcome dataset with TwoSampleMR::extract_outcome_data (%s; TwoSampleMR %s).", if (isTRUE(po$proxies)) sprintf("proxies allowed at r\u00b2 of at least %s, palindromic variants aligned by allele frequency only when the minor allele frequency was below %s", format(po$rsq), format(po$maf_threshold)) else "no proxies", sy$og$packages$TwoSampleMR %||% "unknown") else ""))
        txt$methods <- c(txt$methods, sprintf("Instruments were selected from the exposure summary statistics on the analyst's computer: the %d variants with P < %s were clumped with %s [Chang 2015] using the %s 1000 Genomes Phase 3 reference panel [1000 Genomes Project Consortium 2015] distributed by the MRC Integrative Epidemiology Unit%s (r\u00b2 < %s within %s kb, keeping the variant with the smallest P in each region%s). %d variants were removed as correlated with a stronger variant and %d were removed because they are not in the reference panel, leaving %d independent instruments, of which %d were absent from the outcome%s. Exposure and outcome alleles were aligned with TwoSampleMR::harmonise_data (action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous): %s Every candidate variant, kept or removed, is listed with its index variant in the pair's instrument_selection.csv.",
          as.integer(L$below_threshold), format(L$threshold), C$plink %||% "PLINK 1.9", C$pop, if (isTRUE(C$panel_matches_pin)) sprintf(" (files identical to its archive 1kg.v3.tgz, SHA-256 %s)", LD_PANEL$sha256) else if (isFALSE(C$panel_matches_pin)) " (a copy whose files differ from the published archive)" else "", format(C$r2), format(C$kb, big.mark = ","), .tie_phrase(C, L$ties), as.integer(C$clumped), as.integer(C$not_in_panel), as.integer(C$kept), as.integer(L$missing_in_outcome), if (!is.null(L$by_proxy) && L$by_proxy > 0) sprintf(" (a further %d %s found only through proxy variants)", L$by_proxy, if (L$by_proxy == 1) "was" else "were") else "", .harm_counts(L$flipped, L$dropped_palindromic, L$dropped_mismatch, L$kept)))
      } else if (!is.null(L)) txt$methods <- c(txt$methods, sprintf("Instruments were %s. The exposure file was declared by the analyst to contain only independent (clumped) variants; MR Studio did not perform clumping. Of %d candidate variants, %d were absent from the outcome file. Exposure and outcome alleles were aligned with TwoSampleMR::harmonise_data (action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous): %s", if (isTRUE(as.numeric(L$threshold) >= 1)) "all the variants in the exposure file" else paste0("the variants in the exposure file with P < ", format(L$threshold)), L$candidates, L$missing_in_outcome, .harm_counts(L$flipped, L$dropped_palindromic, L$dropped_mismatch, L$kept)), if (isTRUE(as.numeric(L$threshold) >= 1)) .weakest_p_txt(cx))
      if (!is.null(L) && nzchar(zero_effect_text(L$zero_effect))) txt$methods <- c(txt$methods, zero_effect_text(L$zero_effect))   # Round 131 (A-037)
      if (!is.null(L) && nzchar(proxy_strand_text(L$proxy_strand))) txt$methods <- c(txt$methods, trimws(proxy_strand_text(L$proxy_strand)))   # Round 128 (A-014)
      if (!is.null(L) && identical(L$strand, "forward")) txt$methods <- .strand_forward_text(txt$methods, L, .ogw_both(sx, sy))   # Round 26
      else if (!is.null(L)) { txt$methods <- .pal_reason_text(txt$methods, L)   # Round 116 (I-26)
        if (.ogw_both(sx, sy) && as.integer(L$dropped_palindromic %||% 0L) > 0L) txt$methods <- c(txt$methods, .og_action2_text()) }
      if (!is.null(L$eaf_check)) { E <- L$eaf_check; E <- .eaf_rename(E, cx$p$exName, cx$p$outName)   # Round 118 (I-80, I-108): the names used everywhere else in the report, also inside the reason
        txt$methods <- c(txt$methods, eaf_check_text(E, list(x = sx$ancestry, y = sy$ancestry))) }   # Round 33
    }
    if (!is.null(cx$ledger$f_filter)) { k0 <- nrow(cx$kept) + cx$ledger$f_filter$removed; wd <- function(k, w) sprintf("%d instrument%s %s %s.", k, if (k == 1L) "" else "s", if (k == 1L) "was" else "were", w)
      txt$methods <- gsub(wd(as.integer(k0), "used"), wd(as.integer(k0), "left before the minimum-F filter"), txt$methods, fixed = TRUE) }   # Round 134 (A-084)
    fsx <- cx$ledger$fstats %||% cx$fstats %||% tryCatch(instrument_f_stats(cx$kept, cx$ledger$x_scale %||% "unknown"), error = function(e) NULL)
    fx <- tryCatch(f_stats_prose(fsx, cx$n_weak, nrow(cx$kept), st$min_f %||% 0, cx$ledger$f_filter$removed %||% 0), error = function(e) "")   # I-64: one paragraph with the three F statistics
    if (!nzchar(fx)) fx <- sprintf("Instrument strength was assessed with the per-variant F statistic, (beta_x / se_x)^2, which had a mean of %.1f and a minimum of %.1f, with %d of %d variants below 10.%s", cx$mean_f, cx$min_f, cx$n_weak, nrow(cx$kept), if (isTRUE(st$min_f > 0)) sprintf(" Variants with a per-variant F below %s were left out.", st$min_f) else "")
    txt$methods <- c(txt$methods, fx)
    if (!is.null(cx$ledger$maf)) txt$methods <- c(txt$methods, maf_text(cx$ledger$maf))
  }
  txt$methods <- c(txt$methods, scale_methods_text(ctxs))   # Round 119 (I-291, option 3): a conversion from the 0/1 scale, as the pairs ran it
  ivw_model <- c(mre_floor = "multiplicative random effects, with the residual standard error not allowed below 1 so that the standard error is never smaller than that of a fixed-effect model (TwoSampleMR mr_ivw), the model the guidelines recommend as the default",
                 mre = "multiplicative random effects without a lower limit on the residual standard error (TwoSampleMR mr_ivw_mre)", fixed = "a fixed-effect model")
  st1 <- ctxs[[1]]$settings
  desc <- vapply(used, function(m) switch(m,
    ivw_mre = sprintf("The primary estimate was the %s estimator with %s [%s].", mname[["ivw_mre"]], ivw_model[[st1$ivw_model %||% "mre"]], if (identical(st1$ivw_model, "mre_floor")) "Burgess 2013, Bowden 2017, Burgess 2023, Hemani 2018" else "Burgess 2013, Bowden 2017, Hemani 2018"),
    egger = "MR-Egger regression was used to test for directional pleiotropy through its intercept and to estimate the effect allowing for it; variants were oriented to a positive exposure effect and confidence intervals use a t distribution with k - 2 degrees of freedom [Bowden 2015].",
    wm = sprintf("The weighted median estimator, which is consistent when at least half of the weight comes from valid instruments, was computed with second-order (delta method) inverse-variance weights, as in TwoSampleMR, and a bootstrapped standard error (%s replications) [Bowden 2016b, Hemani 2018]. First-order weights, as in the original paper, can give another estimate when the instruments are weak.", format(st1$nboot %||% 1000)),
    bwmr = "Bayesian weighted MR (BWMR), which allows for weak polygenic pleiotropic effects and down-weights outlying variants, was computed by variational Bayes [Zhao 2020a], with MR Studio's implementation of the published algorithm, run to convergence from ten starting points; the solution with the highest evidence lower bound was kept. In this model the weight of a variant depends on the unit of the outcome, so the result can differ somewhat when the outcome is expressed in another unit.",
    ivw_steiger = "As a sensitivity analysis, variants that explained more variance in the outcome than in the exposure (Steiger filtering) were removed and the IVW estimate was recomputed on the remaining variants (the direction test of [Hemani 2017] applied to each variant [Burgess 2023]); because filtering uses the outcome data to select instruments, this estimate is reported alongside, not instead of, the primary analysis.",
    grip = sprintf("MR-GRIP, a version of MR-Egger whose estimate and intercept do not depend on which allele is coded as the effect allele%s, was computed, with intervals and P values from a t distribution with k - 2 degrees of freedom; the TwoSampleMR package gives that P value but no interval, and a normal interval would not agree with it. It is valid when the variance a variant explains in the exposure is independent of its pleiotropic contribution to the covariance (the VICE assumption), which implies that variants with a stronger effect on the exposure have smaller pleiotropic effects [Dudbridge 2025].", if (identical(st1$grip_variant, "weak")) ", adjusted for weak instruments," else ""),
    mrmix = "MRMix, a mixture-model estimator that tolerates a majority of invalid variants when the valid ones form the largest group, and that needs many variants (in the simulations of its paper about 100 or more from large GWAS), was computed on standardised associations (using allele frequencies and sample sizes) and converted to the per-unit scale of the other methods with the median implied standard deviations [Qi 2019].",
    egger_boot = sprintf("MR-Egger regression with bootstrap standard errors (%s iterations; the associations of the variants are drawn again from their standard errors%s)%s was computed [Bowden 2015].", format(st1$eb_nboot %||% 1000, big.mark = ","), .egger_boot_w_txt(ctxs), .egger_boot_p_txt(ctxs)),
    pwm = sprintf("The penalised weighted median, which down-weights variants with heterogeneous ratio estimates (penalty constant %s, %s bootstrap iterations) and is consistent when at least half of the weight comes from valid instruments, was computed with second-order (delta method) inverse-variance weights, as in TwoSampleMR [Bowden 2016b, Hemani 2018].", format(st1$pwm_penk %||% 20), format(st1$pwm_nboot %||% 1000)),
    smode_nome = sprintf("The simple mode-based estimate with ratio standard errors assuming no measurement error in the exposure associations (NOME; bandwidth multiplier %s), which is consistent when the largest group of variants with the same ratio estimate is valid, was computed with a bootstrapped standard error (%s replications) [Hartwig 2017].%s", format(st1$smn_phi %||% 1), format(st1$smn_nboot %||% 1000), .mode_ci_txt),
    wmode_nome = sprintf("The weighted mode-based estimate with ratio standard errors assuming no measurement error in the exposure associations (NOME; bandwidth multiplier %s), which is consistent when the largest group of variants with the same ratio estimate is valid, was computed with a bootstrapped standard error (%s replications) [Hartwig 2017].%s", format(st1$wmn_phi %||% 1), format(st1$wmn_nboot %||% 1000), .mode_ci_txt),
    rucker = sprintf("Heterogeneity was compared between the IVW model (Cochran's Q) and the MR-Egger model (Rucker's Q'), and the model was selected within Rucker's framework%s [Bowden 2017, Bowden 2018b]; the standard error is that of the selected model and does not include the uncertainty of the selection. %s", switch(st1$rk_variant %||% "point", point = "", bootstrap = sprintf(", with the %s of bootstrap estimates", st1$rk_stat %||% "median"), jackknife = sprintf(", with the %s of jackknife estimates", st1$rk_stat %||% "median")), if (identical(st1$rk_variant %||% "point", "point")) " As in TwoSampleMR, its confidence interval is based on the normal distribution, and the P value is based on the t distribution when an MR-Egger model is selected." else ""),
    sign = "A sign concordance test assessed whether the variant-exposure and variant-outcome associations had the same direction more often than expected by chance (binomial test; function mr_sign of the TwoSampleMR package [Hemani 2018]).",
    maxlik = sprintf("The two-sample maximum likelihood estimator, which allows for uncertainty in the variant-exposure associations, was computed (model: %s%s; function mr_maxlik of the MendelianRandomization package with the BFGS optimiser, checked against the maximum of the profile likelihood) [Burgess 2013].", st1$ml_model %||% "default", if (isTRUE((st1$ml_psi %||% 0) != 0)) sprintf("; correlation between exposure and outcome associations %s", format(st1$ml_psi)) else ""),
    mbe = sprintf("The mode-based estimate (MendelianRandomization, %s mode, bandwidth multiplier %s, %s bootstrap iterations), which is consistent when the largest group of variants with the same ratio estimate is valid, was computed [Hartwig 2017].", st1$mbe_weighting %||% "weighted", format(st1$mbe_phi %||% 1), format(st1$mbe_iter %||% 10000)),
    cml = sprintf("Constrained maximum likelihood with model averaging by BIC%s (MR-cML), robust to correlated and uncorrelated pleiotropy when the valid variants form the largest group (plurality), was computed with the smaller of the exposure and outcome GWAS sample sizes, %s, assuming no overlap between the two samples [Xue 2021].", .cml_dp_txt(st1$cml_dp, st1$cml_pert), .cml_starts_txt(st1$cml_starts, if (identical(st1$cml_dp, "ma")) NULL else st1$cml_pert_starts)),
    robust_ivw = sprintf("MR-Robust, the inverse-variance weighted estimate %s, was used as a sensitivity analysis robust to outlying variants [Rees 2019].", switch(st1$rob_variant %||% "robust", both = "with robust regression (MM-estimation) and penalised weights (penalised robust IVW)", robust = "with robust regression (MM-estimation)", penalized = "with penalised weights")),
    pivw = sprintf("The penalised inverse-variance weighted (pIVW) estimator, robust to many weak instruments but not to unbalanced pleiotropy, was computed with penalty %s and %s [Xu 2023].", format(st1$piv_lambda %||% 1), if (identical(st1$piv_ci, "wald")) "normal intervals" else "bootstrap Fieller intervals"),
    grapple = sprintf("GRAPPLE, a profile-likelihood estimator robust to weak instruments and to balanced horizontal pleiotropy that is independent of the effects on the exposure (InSIDE), was computed with %s loss%s [Wang 2021].", st1$gr_loss %||% "tukey", if (isTRUE((st1$gr_rho_xy %||% 0) != 0)) sprintf(" and an exposure-outcome error correlation of %s, which allows for sample overlap", format(st1$gr_rho_xy)) else ", assuming no overlap between the exposure and outcome samples (error correlation 0)"),
    ppmr = paste0("Probabilistic MR (PPMR), a likelihood method that uses correlated instruments with their LD from the 1000 Genomes", .ld_panel_txt(ctxs, "ppmr"), " reference panel and tests and controls for horizontal pleiotropy, assuming that all variants have the same pleiotropic effect per effect allele as coded in the exposure data, was computed; its result can therefore depend on which allele of a variant is the effect allele; it gives likelihood-ratio P values but no confidence interval [Yuan 2020]. PPMR was developed for the variants around one gene; it is less well tested with instruments from the whole genome. PPMR fits the associations on the standardised scale (z / sqrt(n)); its estimate was converted to the scale of the other methods by multiplying by the median over the instruments of (se_y sqrt(n_y)) / (se_x sqrt(n_x)), which undoes the standardisation exactly when that ratio is the same for every instrument (the factor is in the supplementary tables, diagnostic ppmr_scale)."),
    gsmr = sprintf("Generalised summary-data-based MR (GSMR; gsmr2 %s), which uses the instruments together with their LD correlation from the 1000 Genomes%s reference panel (PLINK), leaves out one of two variants with an LD r\u00b2 above %s, and removes pleiotropic variants with the HEIDI-outlier test%s, was computed%s [Zhu 2018].", substr(PIN_GSMR2, 1, 7), .ld_panel_txt(ctxs, "gsmr"), format(st1$gsmr_ld_r2 %||% 0.05), if (identical(st1$gsmr_heidi, "off")) " switched off" else "", if (identical(st1$gsmr_std, "yes")) "; the exposure effects were standardised, and the estimate, which the package then gives per standard deviation of the exposure, was converted back to the unit of the other methods" else ""),
    mrclust = sprintf("Variants were clustered by their ratio estimates with MR-Clust (mixture model with null and junk clusters, number of clusters chosen by BIC; a variant was assigned when its allocation probability was at least %s and clusters with fewer than %s variants were not reported), to detect groups of variants with different causal estimates [Foley 2021].", format(st1$mc_prob %||% 0.8), format(st1$mc_min %||% 4)),
    cook = sprintf("Influential variants were identified with Cook's distance from the IVW regression (flagged above %s / k, k the number of variants) [Cook 1977].", format(st1$cook_mult %||% 4)),
    studres = sprintf("Outlying variants were identified with the externally studentized residuals of the IVW regression (flagged when |r| > %s; with no correction for the number of variants, about %s of variants exceed this by chance) [Beckman 1983].", st1$stud_cut %||% "2", if (identical(as.character(st1$stud_cut %||% "2"), "3")) "0.3%" else "5%"),
    egger_rob = sprintf("MR-Egger %s was used as a sensitivity analysis less affected by outlying variants [Rees 2019].", switch(st1$egr_variant %||% "both", both = "with robust regression (MM-estimation) and penalised weights", robust = "with robust regression (MM-estimation)", penalized = "with penalised weights")),
    hetpen = sprintf("Heterogeneity-penalised model averaging, which is consistent when a plurality of the variants are valid instruments, was computed with a prior probability of validity of %s; its confidence interval was found on a grid laid over the interval and can consist of several ranges [Burgess 2018b]. The weights of this method depend on the units of the effects, so its result can differ somewhat when the exposure or the outcome is expressed in another unit.", format(st1$hp_prior %||% 0.5)),
    clr = "Weak-instrument robust tests were computed with the conditional likelihood ratio method, giving Anderson-Rubin, Kleibergen and conditional likelihood ratio confidence intervals (no point estimate), using the median sample sizes of the exposure and outcome GWAS to convert the associations to those of a joint regression on all variants; these tests assume that all variants are valid instruments [Wang 2022].",
    divw = sprintf("The debiased inverse-variance weighted (dIVW) estimator, which removes the bias of IVW toward the null from weak instruments, was computed with %s [Ye 2021].", if (identical(st1$dispersion, "none")) "a standard error that assumes no pleiotropy" else "a standard error that allows for balanced pleiotropy"),
    raps = sprintf("The robust adjusted profile score (MR-RAPS) estimator, which accounts for weak instruments and limits the influence of outlying variants, was computed with function %s of the mr.raps package (version 0.4.3), %s loss and %s [Zhao 2020b].%s", if (identical(st1$raps_function, "mr.raps.mle")) "mr.raps.mle" else "mr.raps [Zhao 2019] (without shrinkage, as in TwoSampleMR)", c(huber = "Huber", tukey = "Tukey biweight", l2 = "squared-error")[[st1$loss %||% "huber"]], if (identical(st1$raps_dispersion, "none")) "no allowance for pleiotropy" else "a variance component for balanced pleiotropy that is independent of the effects on the exposure (InSIDE)", .raps_fn_txt(ctxs, if (identical(st1$raps_function, "mr.raps.mle")) "mr.raps.mle" else "mr.raps")),
    egger_simex = sprintf("As a sensitivity analysis for regression dilution of MR-Egger (NOME violation, measured by I2GX), the weighted MR-Egger regression was corrected by simulation extrapolation (SIMEX; simex package, quadratic extrapolation, %s simulations per step, jackknife standard errors, t interval with k - 2 degrees of freedom) [Bowden 2016a].", format(st1$simex_b %||% 100)),
    conmix = sprintf("The contamination mixture method, which is consistent when the largest group of variants with similar causal estimates consists of valid instruments, was computed by profile likelihood on a grid %s with %s for the spread of invalid estimates [Burgess 2020]; it gives an interval but no standard error, and the interval can consist of more than one range; its P value divides the likelihood ratio by the squared overdispersion, as its interval does, while the MendelianRandomization package multiplies by it, so the two P values differ when the variants are overdispersed (the P value of the package is kept in the diagnostics). In the simulated data sets with strong heterogeneity between the variants with which MR Studio was tested, the P value and the interval of this method were still too optimistic.", if (isTRUE((st1$ci_step %||% 0) > 0)) paste("of step", format(st1$ci_step)) else "whose step is set for each pair from its precision (the package uses 0.01 for every pair)", if (isTRUE((st1$psi %||% 0) > 0)) sprintf("psi = %s", format(st1$psi)) else "the package default (1.5 times the standard deviation of the ratio estimates); the authors advise repeating the analysis with other values"),
    lasso = sprintf("MR-Lasso, which gives each variant a penalised pleiotropy term of its own, was used to identify and exclude outlying variants [Rees 2019]; the post-lasso IVW estimate on the remaining variants is reported, with a %s interval. It is consistent when the variants that are not identified as outliers are valid instruments [Slob 2020]. This interval does not allow for the choice of the variants, so it can be too narrow.", if (identical(st1$lasso_dist, "t-dist")) "t-distribution" else "normal"),
    smed = sprintf("The simple median estimator, which is consistent when at least half of the variants are valid instruments, was computed with a bootstrapped standard error (%s replications) [Bowden 2016b].", format(st1$nboot %||% 1000)),
    mode = sprintf("The weighted mode estimator, which is consistent when the largest group of variants with similar ratio estimates is valid, was computed with a bandwidth multiplier phi = %s and a bootstrapped standard error (%s replications) [Hartwig 2017].%s", format(st1$phi %||% 1), format(st1$nboot %||% 1000), .mode_ci_txt),
    smode = sprintf("The simple mode estimator (the unweighted counterpart of the weighted mode) was computed with a bandwidth multiplier phi = %s and a bootstrapped standard error (%s replications) [Hartwig 2017].%s", format(st1$phi %||% 1), format(st1$nboot %||% 1000), .mode_ci_txt),
    presso = sprintf("MR-PRESSO (global test of horizontal pleiotropy, outlier test and distortion test) was run with %s simulated datasets and a significance threshold of %s. When it finds outliers, the MR-PRESSO estimate is the outlier-corrected one, without them; the other analyses keep these variants. The outlier-corrected estimate assumes that fewer than half of the variants are pleiotropic and that the pleiotropic effects balance out and are independent of the effects on the exposure (InSIDE) [Verbanck 2018]. Its interval does not allow for the choice of the variants, so it can be too narrow.", format(st1$nbdist %||% 1000), format(st1$signif %||% 0.05)),
    radial = sprintf("Radial IVW was used to flag outlying variants through their contribution to Cochran's Q statistic (outlier level %s, %s weights); flagged variants are reported but were not removed [Bowden 2018a%s].", .radial_level_txt(st1), c("1" = "first-order", "2" = "second-order", "3" = "modified second-order")[[as.character(st1$weights %||% "1")]], if (identical(as.character(st1$weights %||% "1"), "3")) ", Bowden 2019" else ""),
    loo = paste0("The influence of single variants was assessed with a leave-one-out analysis (the IVW estimate recomputed with each variant omitted in turn, with the same effects model), and the single-variant (Wald ratio) estimates were shown in a funnel plot, where asymmetry can indicate directional pleiotropy [Burgess 2023].", .lso_methods(ctxs)),
    steiger = paste0("The Steiger directionality test, run together with the IVW analysis, compared the variance the variants explain in the exposure with the variance they explain in the outcome, summed over variants (TwoSampleMR::mr_steiger; measurement reliability set to ", format(st1$r_xxo %||% 1), " for the exposure and ", format(st1$r_yyo %||% 1), " for the outcome). For a continuous trait the variance explained was computed from each variant's effect, standard error and sample size",
      if (steiger_any_binary(ctxs)) "; for a binary trait it was computed on the liability scale from the log odds ratio, the effect allele frequency, the numbers of cases and controls and the population prevalence (TwoSampleMR::get_r_from_lor, logit model) [Lee 2012]" else "",
      ". It gives no causal estimate [Hemani 2017]."),
    radegger = sprintf("Radial MR-Egger was used to flag outlying variants and to estimate the effect allowing for directional pleiotropy that is constant in units of the outcome standard error (outlier level %s, %s weights); flagged variants are reported but were not removed [Bowden 2018a%s].", .radial_level_txt(st1), c("1" = "first-order", "2" = "second-order", "3" = "modified second-order")[[as.character(st1$weights %||% "1")]], if (identical(as.character(st1$weights %||% "1"), "3")) ", Bowden 2019" else ""), ""), "")
  desc <- desc[.by_method(names(desc))]   # Round 136 (A-564): the primary estimate first
  if (any(vapply(ctxs, function(cx) !is.null(cx$outl), TRUE))) desc <- c(desc, outl = outlier_methods_text(Filter(Negate(is.null), lapply(ctxs, function(cx) cx$outl))), if (any(vapply(ctxs, function(cx) length(cx$outl$lookup$rows) > 0, TRUE))) c(outl_lookup = OUTLIER_LOOKUP_METHODS))   # Round 42
  if (!is.null(ft <- failed_text_report(ctxs))) desc <- c(desc, failed = ft)
  txt$methods <- c(txt$methods, unname(desc[nzchar(desc)]), changed_settings_text(ctxs), sprintf("Confidence intervals are %s intervals.%s %s in %s. Options of the package functions that are not named here were left at the defaults of the packages or are given in the scripts. %s pair was re-run from its saved scripts in a fresh R session; the replay check was %s.",
    .pct(ctxs[[1]]$ce$ci_level[1] %||% 0.95), .level_note(ctxs), software_sentence(used), R.version.string, .seed_txt(ctxs), .replay_words(vapply(ctxs, function(x) x$pay$replay$status %||% "not run", ""))))
  for (cx in ctxs) {
    ce <- cx$ce; if (!nrow(ce)) next; sc <- ce$scale[1]; ratio <- sc == "log_or"
    pu <- .ex_unit(cx$p$ex)   # Round 116 (I-28): the exposure's unit as its source states it
    unit <- if (ratio) sprintf("odds ratio of %s %s of %s%s", cx$p$outName, pu, cx$p$exName, if (identical(pu, "per unit")) " (the unit of the exposure is not stated by its source)" else "") else sprintf("%s %s of %s%s", .out_units(cx$p$out, cx$p$outName), pu, cx$p$exName, if (identical(pu, "per unit")) " (beta; the unit of the exposure is not stated by its source)" else "")
    lines <- vapply(seq_len(nrow(ce)), function(i) sprintf("%s: %s", .short[[ce$method[i]]], .ci_phrase(ce[i, ], sc)), "")
    ic <- utils::head(cx$est[cx$est$estimand == "pleiotropy_intercept" & cx$est$method %in% "egger" & is.finite(cx$est$estimate) & is.finite(cx$est$p), , drop = FALSE], 1)   # Round 136 (A-561): an intercept without numbers is not reported. Round 86: MR-Egger's own (radial MR-Egger, SIMEX and others have one too; with several the text stopped)
    dg <- Filter(function(d) d$method == "ivw_mre" && d$name == "cochran_q", cx$pay$diagnostics)
    ivp <- ce$p[ce$method == "ivw_mre"][1]; nullv <- is.finite(ivp) && ivp >= 0.05   # Round 116 (I-29): with no clear effect, agreement is on the conclusion
    # Round 119 (I-125g): methods that repeat the IVW fit (same estimate and interval, such as MR-PRESSO's raw estimate and radial IVW)
    # are counted once with IVW, so the agreement is over distinct estimators, and the text says which were merged
    dup <- .ivw_repeats(ce); cd <- ce[!dup, , drop = FALSE]
    if (nullv) cd <- cd[!is.na(cd$ci_lower) & !is.na(cd$ci_upper), , drop = FALSE]   # Round 134 (A-068): a method without an interval cannot include or exclude no effect
    same <- if (nullv) sum(cd$ci_lower <= 0 & cd$ci_upper >= 0, na.rm = TRUE) else sum(sign(cd$estimate) == sign(cd$estimate[cd$method == "ivw_mre"][1]), na.rm = TRUE)
    rep2 <- character(); if (!nullv) { d2 <- duplicated(signif(cd$estimate, 8)); rep2 <- unique(cd$method[d2]); cd <- cd[!d2, , drop = FALSE]; same <- sum(sign(cd$estimate) == sign(cd$estimate[cd$method == "ivw_mre"][1]), na.rm = TRUE) }   # Round 136 (A-524): two methods with the same estimate are one result
    agree <- paste0(if (any(dup) || length(rep2)) "distinct " else "", if (nullv) "methods have confidence intervals that include no effect, as the IVW estimate does" else "methods agree on the direction of the effect",
      if (any(dup)) sprintf(" (%s repeat%s the IVW estimate and %s counted once with it)", .and_join(vapply(ce$method[dup], function(m) .short[[m]] %||% m, "", USE.NAMES = FALSE)), if (sum(dup) == 1L) "s" else "", if (sum(dup) == 1L) "is" else "are") else "",
      if (length(rep2)) sprintf(" (%s repeat%s the estimate of another method and %s counted once with it)", .and_join(vapply(rep2, function(m) .short[[m]] %||% m, "")), if (length(rep2) == 1L) "s" else "", if (length(rep2) == 1L) "is" else "are") else "",
      if (!nullv) .agree_range(cd, ratio) else ""); agree <- sub("counted once with it) (", "counted once with it; ", agree, fixed = TRUE)
    lng <- sum(ce$method != "ivw_mre") > .LONG_RESULTS && any(ce$method == "ivw_mre"); brk <- if (lng) "\n" else " "   # Round 136 (A-564): with many methods the text gives the primary result, the range by group of methods and the tests; Table 1 has every estimate
    if (lng) lines <- lines[ce$method == "ivw_mre"]
    txt$results <- c(txt$results, strsplit(sprintf("%s -> %s (%d instruments, effect expressed as %s). %s.%s%s%s%s%s", cx$p$exName, cx$p$outName, ce$n_ivs[1], unit, paste(lines, collapse = "; "),
      if (length(dg)) paste0(sprintf(" Cochran's Q for the IVW estimate was %.1f (P = %s%s).", dg[[1]]$value, .fp(dg[[1]]$p), .i2_txt(dg[[1]])), .fixed_het_txt(cx, dg[[1]], sc)) else "", if (lng) paste0("\n", .synthesis_txt(ce, sc)) else "",
      if (nrow(ic)) sprintf(" The MR-Egger intercept was %s (%sP = %s)%s.", .fnum(ic$estimate, 4), if (is.finite(suppressWarnings(as.numeric(ic$se %||% NA)))) sprintf("SE %s; ", .fnum(ic$se, 4)) else "", .fp(ic$p), if (ic$p < 0.05) ", suggesting directional pleiotropy" else paste0(", giving no clear evidence of directional pleiotropy", .egger_other(cx))) else "", if (nrow(cd) > 1L) sprintf(" %d of %d %s.", same, nrow(cd), agree) else "", sub("^ ", brk, paste0(.sd_fit_txt(cx), .test_results_txt(cx$pay), .conmix_note(ce, cx$pay), .method_notes_txt(cx$pay)))), "\n", fixed = TRUE)[[1]])
    ts <- cx$ties_sens   # Round 28: the tie sensitivity analysis, when it was run
    if (!is.null(ts)) { te <- .est_df(ts$pay); te <- te[te$estimand == "causal_effect", , drop = FALSE]; ti <- te[te$method == "ivw_mre", , drop = FALSE]
      if (nrow(ti) && any(ce$method == "ivw_mre")) txt$results <- c(txt$results, sprintf("Sensitivity analysis for tied P values: with the variant of larger |beta/SE| kept among variants with equal P (%s left out, %s added; %d instruments used), the IVW estimate was %s, compared with %s in the primary analysis.",
        .n_inst(ts$n_out %||% 0, "primary instruments"), .n_inst(ts$n_in %||% 0, "others", "other"), as.integer(ti$n_ivs[1]), .ci_phrase(ti[1, ], ti$scale[1]), .ci_phrase(ce[ce$method == "ivw_mre", , drop = FALSE][1, ], sc))) }
    es <- cx$eaf_sens   # Round 34: the analysis without the variants flagged by the allele-frequency check
    if (!is.null(es)) { ee <- .est_df(es$pay); ee <- ee[ee$estimand == "causal_effect" & ee$method == "ivw_mre", , drop = FALSE]
      if (nrow(ee) && any(ce$method == "ivw_mre")) txt$results <- c(txt$results, sprintf("Sensitivity analysis without the %d variant%s whose effect-allele frequency differed from the reference panel by more than %s (%s; %d instruments used): the IVW estimate was %s, compared with %s in the primary analysis.",
        length(es$remove), if (length(es$remove) == 1L) "" else "s", format(EAF_FLIP_THRESHOLD), paste(es$remove, collapse = ", "), as.integer(ee$n_ivs[1]), .ci_phrase(ee[1, ], ee$scale[1]), .ci_phrase(ce[ce$method == "ivw_mre", , drop = FALSE][1, ], sc))) }
    ol <- cx$outl   # Round 42: outlier module (FR-103)
    if (!is.null(ol)) txt$results <- c(txt$results, outlier_results_text(ol, ce, sc))
    sf <- steiger_facts(cx)
    if (!is.null(sf) && steiger_state(sf) == "failed") txt$results <- c(txt$results, sprintf("The Steiger directionality test could not be done for %s and %s: %s (sum of R2 over the variants: %s for the exposure, %s for the outcome). The direction of the effect was therefore not tested.", cx$p$exName, cx$p$outName, steiger_why_failed(sf), .fnum(sf$r2x, 3), .fnum(sf$r2y, 3)))
    else if (!is.null(sf)) txt$results <- c(txt$results, paste0(sprintf("Steiger directionality test: the variants explained %s of the variance in %s and %s of the variance in %s (R2), %s (P = %s); %d of %d variants explained more variance in the outcome than in the exposure.",
      .fnum(sf$r2x, 3), cx$p$exName, .fnum(sf$r2y, 3), cx$p$outName, switch(steiger_state(sf), supported = "so the exposure explains more, as expected if it acts on the outcome", reversed = "so the outcome explains more, which does not match the assumed direction", unclear = "a difference that is not clear enough to support either direction"), .fp(sf$p), as.integer(sf$wrong), as.integer(sf$n)),
      if (isTRUE(sf$bin_x)) "" else .r2_note(sf$r2x, cx$ledger$fstats %||% cx$fstats %||% tryCatch(instrument_f_stats(cx$kept, cx$ledger$x_scale %||% "unknown"), error = function(e) NULL))))
    txt$results <- c(txt$results, method_result_text(cx))
    for (dm in intersect(c("presso", "radial", "radegger", "cook", "studres"), c(cx$ce$method, vapply(cx$pay$diagnostics %||% list(), function(d) as.character(d$method %||% ""), "")))) {   # Round 118 (I-79): every detector that ran
      dg <- Filter(function(d) d$method == dm, cx$pay$diagnostics); od <- Filter(function(d) grepl("_outliers$", d$name), dg)
      ids <- if (length(od) && !is.null(od[[1]]$note) && !is.na(od[[1]]$note) && nzchar(od[[1]]$note)) strsplit(od[[1]]$note, ";")[[1]] else character(0)
      gl <- Filter(function(d) d$name == "presso_global_test", dg); ql <- Filter(function(d) d$name == "radial_q", dg)
      txt$results <- c(txt$results, sprintf("%s flagged %s of %d variants%s%s. No variant was removed from the primary analysis.", .short[[dm]], if (length(ids)) length(ids) else "none", nrow(cx$kept), if (length(ids)) paste0(" (", paste(ids, collapse = ", "), ")") else "",
        if (length(gl)) sprintf("; the global test P was %s%s", if (!is.null(gl[[1]]$note) && !is.na(gl[[1]]$note)) "below " else "", .fp(gl[[1]]$p)) else if (length(ql)) sprintf("; the radial Q statistic was %.1f (P = %s)", ql[[1]]$value, .fp(ql[[1]]$p)) else ""))
      # Round 134 (A-150): the reader must know which variants the MR-PRESSO row rests on
      if (dm == "presso" && any(vapply(dg, function(d) grepl("outlier-corrected one", d$note %||% "", fixed = TRUE), TRUE))) txt$results <- c(txt$results, "The MR-PRESSO estimate in the tables and figures is the outlier-corrected one, computed without the variants it flagged.")
      if (dm == "presso" && !length(ids) && length(gl)) { t0 <- presso_no_outlier_text(gl[[1]]$p, cx$settings$signif %||% 0.05, any(vapply(dg, function(d) identical(d$name, "presso_precision"), TRUE))); if (nzchar(t0)) txt$results <- c(txt$results, t0) }
    }
  }
  mm <- intersect(c("wm", "smed", "mode", "smode"), used)   # Round 31: name only the robust estimators that were run
  lim <- c(paste0("Of the three core MR assumptions, relevance was examined with the strength of the instruments. Independence from confounders, and no effect of the variants on the outcome except through the exposure, cannot be proven from summary data.",
                  if (any(mm %in% c("wm", "smed")) && any(mm %in% c("mode", "smode"))) " The median and mode estimators relax the third assumption only under their own conditions (a majority or plurality of valid instruments)."
                  else if (length(mm) && all(mm %in% c("wm", "smed"))) " The median estimators relax the third assumption only if a majority of the instruments are valid."
                  else if (length(mm)) " The mode estimators relax the third assumption only if a plurality of the instruments are valid." else ""))
  # Round 119 (I-326): the replay check shows that the saved scripts reproduce this run; it was read as a replication of a published study
  lim <- c(lim, replay_limit_text(vapply(ctxs, function(x) x$pay$replay$status %||% "not run", "")))
  if (anysim) lim <- c(lim, "SIMULATED DATA: at least one pair uses simulated demonstration traits. These results illustrate the software and must not be presented as scientific findings.")
  anyog <- any(vapply(ctxs, function(cx) !cx$simulated && !is.null(cx$src_x$og), TRUE)); anyfile <- any(vapply(ctxs, function(cx) !cx$simulated && ((is.null(cx$src_x$og) && is.null(cx$src_x$vcf)) || (is.null(cx$src_y$og) && is.null(cx$src_y$vcf))), TRUE))   # Round 100: OpenGWAS complete GWAS are not analyst-declared files
  xfile <- any(vapply(ctxs, function(cx) !cx$simulated && is.null(cx$src_x$og) && is.null(cx$ledger$clump), TRUE))   # Round 100: not when MR Studio clumped the file itself   # Round 99: the clumping sentence only when an exposure is an imported file
  if (anyfile) lim <- c(lim, paste0(if (xfile) "For imported exposure files, clumping was not performed by MR Studio: the independence of the instruments rests on the analyst's statement at import. " else "",
    "Ancestry and genome build of imported files are as declared by the analyst and were not verified; exposure and outcome must come from the same genome build when variants are matched by position."))
  fw <- vapply(ctxs, function(cx) identical(cx$ledger$strand, "forward"), TRUE); fog <- fw & vapply(ctxs, function(cx) .ogw_both(cx$src_x, cx$src_y), TRUE)   # Round 26; Round 100: OpenGWAS files apart
  if (any(fog)) lim <- c(lim, sprintf("In %s, palindromic variants (A/T or C/G) were kept and aligned by their alleles alone because both datasets are OpenGWAS files, which OpenGWAS harmonises to the forward strand of the reference genome. A sensitivity analysis without them is still advisable.", if (sum(fog) == 1L) "one pair" else sprintf("%d pairs", sum(fog))))
  nfw <- sum(fw & !fog)
  if (nfw) lim <- c(lim, sprintf("In %s, palindromic variants (A/T or C/G) were kept because the analyst declared that both datasets report alleles on the forward strand. This was not verified: if either dataset uses another strand convention, these variants enter with the wrong sign. A sensitivity analysis without them is advisable.", if (nfw == 1L) "one pair" else sprintf("%d pairs", nfw)))
  if (anyog) {   # Round 119 (I-125e): what this analysis did (server or local clumping, proxies used or not), not conditional boilerplate
    og <- Filter(function(cx) !cx$simulated && !is.null(cx$src_x$og), ctxs); lst <- vapply(og, function(cx) identical(cx$src_x$og$params$where, "list"), TRUE)   # Round 123 (I-485)
    if (any(lst)) lim <- c(lim, paste0(if (all(lst)) "The instruments were" else sprintf("In %d of the pairs the instruments were", sum(lst)), " a list of variants given by the analyst. MR Studio did not clump them or test them against a P-value threshold; linkage disequilibrium between them was not checked, and correlated instruments make the confidence intervals too narrow."))
    og <- og[!lst]
    if (length(og)) {
    loc <- vapply(og, function(cx) !is.null(cx$ledger$clump), TRUE)
    npx <- sum(vapply(og, function(cx) as.integer(.px_used(cx)), 0L), na.rm = TRUE)
    where <- if (all(loc)) "on the analyst's computer with the 1000 Genomes reference panel" else if (!any(loc)) "on the OpenGWAS server against its 1000 Genomes reference panels" else "on the OpenGWAS server for some pairs and on the analyst's computer for others, both against 1000 Genomes reference panels"
    lim <- c(lim, paste0(sprintf("Instruments from OpenGWAS were clumped %s, so linkage disequilibrium was estimated in a reference sample and not in the study population.", where),
      if (npx > 0) sprintf(" %d instrument%s entered through proxy variants, which stand in for variants missing from the outcome and are listed in the harmonised data table.", npx, if (npx == 1L) "" else "s") else " No proxy variants were used."))
    }
  }
  { nf <- vapply(ctxs, function(cx) length(unique(unlist(lapply(cx$ledger$eaf_check %||% list(), function(e) if (isTRUE(e$run)) unlist(e$flagged_ids) else NULL)))), 0L)   # Round 33, distinct variants
    done <- all(vapply(ctxs[nf > 0], function(cx) !is.null(cx$eaf_sens), TRUE))   # Round 34: every affected pair has the analysis without them
    xc <- unique(unlist(lapply(ctxs, function(cx) lapply(cx$ledger$eaf_check %||% list(), function(e) if (isTRUE(e$exchanged)) e$trait))))   # Round 134 (A-172)
    if (length(xc)) lim <- c(lim, sprintf("%s: the effect and other allele may be exchanged in the whole dataset, which would turn the sign of every estimate; the results must not be used before this is settled.", paste(xc, collapse = " and ")))
    if (sum(nf)) lim <- c(lim, sprintf("In %s, %d variant%s had an effect-allele frequency that differed from the 1000 Genomes reference panel by more than %s, a possible allele or strand error. %s kept in the primary analysis; %s.",
      if (sum(nf > 0) == 1L) "one pair" else sprintf("%d pairs", sum(nf > 0)), sum(nf), if (sum(nf) == 1L) "" else "s", format(EAF_FLIP_THRESHOLD), if (sum(nf) == 1L) "It was" else "They were",
      if (done) sprintf("the Results report a sensitivity analysis without %s", if (sum(nf) == 1L) "it" else "them") else sprintf("a sensitivity analysis without %s is advisable", if (sum(nf) == 1L) "it" else "them"))) }
  if (any(vapply(ctxs, function(cx) !is.null(cx$outl), TRUE))) lim <- c(lim, "Outlier removal was a data-driven sensitivity analysis: the variants removed were chosen after seeing the data, so heterogeneity and pleiotropy P values after removal are optimistic and descriptive only. Heterogeneity can reflect real differences in the effects of valid variants and not only pleiotropy, and removing variants that act through the exposure pathway (vertical pleiotropy) can shift the estimate. The primary analysis used all instruments [Burgess 2023].")
  lim <- c(lim, overlap_limitations(ctxs),
           steiger_limitations(ctxs), binary_exposure_limitations(ctxs), scale_limitations(ctxs),
           { nfew <- sum(vapply(ctxs, function(x) "ivw_mre" %in% x$methods && !is.null(x$kept) && nrow(x$kept) < 4, TRUE))   # Round 30, rule R21b
             if (nfew) sprintf("In %s, fewer than 4 variants were used. With very few variants the heterogeneity between them cannot be estimated reliably [Burgess 2023], so the IVW confidence interval and P value are uncertain.", if (nfew == 1) "one pair" else paste(nfew, "pairs")) else NULL },
           heterogeneity_limitation(ctxs),
           if (any(c("egger", "egger_boot", "egger_simex", "egger_rob", "radegger") %in% used)) "The MR-Egger estimates are valid only if the pleiotropic effects of the variants are independent of their effects on the exposure (the InSIDE assumption), which cannot be tested." else NULL,   # Round 134 (A-152)
           if (any(vapply(ctxs, function(x) x$n_weak > 0, TRUE))) "Some variants have an F statistic below 10, which can bias estimates toward the null in two-sample MR without sample overlap." else NULL,
           if (any(c("presso", "radial", "radegger", "cook", "studres") %in% used)) "Variants flagged by the outlier detectors were reported but not removed from the primary analysis. Detectors flag variants by a statistical rule and cannot tell horizontal pleiotropy from valid heterogeneity; any analysis without flagged variants is a post-hoc sensitivity analysis and must be reported as one [Burgess 2023]." else paste0("Outlier detection (MR-PRESSO, radial MR) was not run for the single-exposure analyses.", if (length(setdiff(used, NOT_ROBUST_KEYS))) " Pleiotropy-robust estimators were compared with the IVW estimate; agreement in direction does not prove the assumptions hold." else " No pleiotropy-robust estimator was run, so the IVW estimate rests on the assumption that every variant is a valid instrument, or that pleiotropy is balanced."),
           "Also not examined here: bias from population structure, family effects or assortative mating in the source GWAS, bias from a GWAS that was adjusted for a heritable covariate, and effects that are not linear in the exposure.",   # Round 134 (A-212)
           { nm <- max(c(0L, vapply(ctxs, function(x) length(setdiff(unlist(x$methods), c("steiger", "loo", "cook", "studres", "mrclust"))), 0L)))   # Round 136 (A-464)
             if (nm > 1L) sprintf("Up to %d methods were applied to the same data of one pair. They estimate the same effect under different assumptions, so their P values are not independent, and they were not corrected for the number of methods.", nm) else NULL },
           if (length(ctxs) > 1L) "No correction for multiple testing was applied across pairs." else NULL)   # Round 99: not with a single pair
  txt$limitations <- lim
  doff <- intersect(unique(unlist(lapply(ctxs, function(x) x$det_off))), c("presso", "radial", "radegger", "cook", "studres"))   # Round 118 (I-72)
  if (length(doff)) txt$methods <- c(txt$methods, sprintf("MR Studio runs five outlier detectors by default (MR-PRESSO, radial IVW, radial MR-Egger, Cook's distance and studentized residuals); the analyst turned off %s.", .and_join(unname(METHOD_NAMES[doff]))))
  src <- unique(unlist(lapply(ctxs, function(cx) if (!cx$simulated) vapply(list(cx$src_x, cx$src_y), function(s) if (!is.null(s$vcf)) paste0("OpenGWAS:", s$vcf$id, gwas_cite(s$vcf, " "), " (complete summary statistics)") else if (!is.null(s$og)) paste0(s$file, gwas_cite(s$og, " ")) else paste0(s$file %||% NA_character_, gwas_cite(s, " ")), "")))); txt$src <- src   # Round 100: OpenGWAS complete GWAS by ID
  txt$availability <- c(if (length(src)) .avail_sentence(src) else AVAIL_SIM, AVAIL_SCRIPTS)
  fi <- 0L
  for (cx in ctxs) { ce <- cx$ce; if (!nrow(ce)) next; fi <- fi + 1L; sw <- ce$method[ce$method %in% .scatter_show(ce$method)]
    txt$legends <- c(txt$legends, sprintf("Figure %d. Forest plot of the Mendelian randomization estimates of %s on %s. Points are estimates and bars are %s confidence intervals for each method (%s). %d instruments were used.%s", 2L * fi - 1L, cx$p$exName, cx$p$outName, .pct(ce$ci_level[1]), if (nrow(ce) > 8L) sprintf("the %d methods of Table 1", nrow(ce)) else paste(.short[ce$method], collapse = ", "), ce$n_ivs[1], paste0(.forest_cut_txt(ce), .no_ci_txt(ce))),
                    sprintf("Figure %d. Scatter plot of variant effects. Each point is one variant: its effect on the exposure, %s (x), and on the outcome, %s (y), with %s intervals for the outcome effect. Variants are oriented so that the exposure effect is positive. Lines show the slope of %s, each with its own line type (%s); %s%s%s", 2L * fi, cx$p$exName, cx$p$outName, "95%", if (length(sw) < sum(ce$method != "radegger")) sprintf("%d methods", length(sw)) else "each method", paste(sprintf("%s, slope %s", .short[ce$method[ce$method %in% sw]], .fnum(ce$estimate[ce$method %in% sw])), collapse = "; "), { eg <- intersect(c("egger", "egger_simex", "egger_rob", "egger_boot", "rucker"), sw); gr <- "grip" %in% sw; ei <- vapply(eg, function(m) .line_intercept(cx, m), 0); no <- eg[!is.finite(ei)]; ye <- eg[is.finite(ei) & (eg != "rucker" | ei %in% 0 == FALSE)]   # Round 134 (A-252)
                      paste0(if (length(ye)) sprintf("the %s %s.", paste(.short[ye], collapse = ", "), if (length(ye) == 1L) "line includes its intercept" else "lines include their intercepts") else if (gr) "the other lines pass through the origin." else "all pass through the origin.",
                        if (gr) " The MR-GRIP line has its slope and stands at the weighted mean distance of the variants, as in the package TwoSampleMR, because its intercept is on another scale." else "",
                        if (length(no)) paste0(" ", paste(ifelse(no == "rucker", sprintf("The %s line is not drawn, because it has no single intercept or none was saved.", .short[no]), sprintf("The %s line is not drawn, because its intercept was not saved.", .short[no])), collapse = " ")) else "") }, paste0(if (length(sw) < sum(ce$method != "radegger")) sprintf(" To keep the lines apart, only %d of the %d methods are drawn; the estimates of all methods are in Table 1.", length(sw), nrow(ce)) else "", if ("radegger" %in% ce$method && nrow(ce) <= 7L) " The radial MR-Egger line is not drawn, because its slope and intercept are on the radial, weighted scale." else ""), .pal_leg(cx))) }
  # Round 39: leave-one-out results sentence per pair and the supplementary figure legends.
  sn <- 0L; txt$supp <- vector("list", length(ctxs))
  # Round 96: a radial plot for each pair that ran radial MR without an outlier analysis (which draws its own); figures are numbered in order
  .rad_ran <- function(cx) any(c("radial", "radegger") %in% cx$ce$method) && is.null(cx$outl)
  for (i in seq_along(ctxs)) { cx <- ctxs[[i]]; lf <- loo_facts(cx); iv <- cx$ce[cx$ce$method == "ivw_mre", , drop = FALSE]; if (is.null(lf) || !nrow(iv)) next
    s1 <- sn + 1L; s2 <- sn + 2L; s3 <- if (.rad_ran(cx)) sn + 3L else NA_integer_; sn <- if (is.na(s3)) s2 else s3; full <- iv$estimate[1]; ch <- lf$loo_b - full; j <- which.max(abs(ch)); flip <- lf$id[sign(lf$loo_b) != sign(full)]
    sig <- iv$p[1] < 0.05; if (!sig) flip <- character(0); se1 <- if ("se" %in% names(iv) && is.finite(iv$se[1]) && iv$se[1] > 0) iv$se[1] else (iv$ci_upper[1] - iv$ci_lower[1]) / 3.92   # Round 116 (I-29)
    gain <- if (!sig) lf$id[lf$loo_p < 0.05] else character(0); outci <- if (!sig) lf$id[lf$loo_b < iv$ci_lower[1] | lf$loo_b > iv$ci_upper[1]] else character(0)
    lost <- if (iv$p[1] < 0.05) lf$id[lf$loo_p >= 0.05] else character(0); nm <- function(x) if (length(x) <= 5) paste(x, collapse = ", ") else sprintf("%s and %d other variants", paste(x[1:5], collapse = ", "), length(x) - 5L)
    txt$results <- c(txt$results, sprintf("Leave-one-out analysis (%s -> %s): with each of the %d variants left out in turn, the IVW estimate ranged from %s to %s (all variants: %s); the largest change, %s, came from leaving out %s. %s%s The leave-one-out estimates are shown in Supplementary Figure S%d and the single-variant estimates in a funnel plot (Supplementary Figure S%d).",
      cx$p$exName, cx$p$outName, nrow(lf), .fnum(min(lf$loo_b)), .fnum(max(lf$loo_b)), .fnum(full), if (sig) sprintf("%s%% of the estimate", .fnum(100 * abs(ch[j]) / abs(full), 1)) else sprintf("%s standard errors", .fnum(abs(ch[j]) / se1, 2)), lf$id[j],
      if (sig) (if (length(flip)) sprintf("Leaving out %s reversed the direction of the estimate.", nm(flip)) else "No single variant reversed the direction of the estimate.") else
        paste0(if (length(gain)) sprintf("Leaving out %s made the estimate significant (P < 0.05).", nm(gain)) else "No single variant made the estimate significant.", if (length(outci)) sprintf(" Leaving out %s moved it outside the main confidence interval.", nm(outci)) else " Every leave-one-out estimate stayed inside the main confidence interval."),
      if (iv$p[1] < 0.05) (if (length(lost)) sprintf(" Leaving out %s raised the IVW P value to 0.05 or above.", if (length(lost) == 1L) lost else if (length(lost) == 2L) sprintf("either %s or %s", lost[1], lost[2]) else paste("any one of", nm(lost))) else " Its P value stayed below 0.05 whichever variant was left out.") else "",
      s1, s2))
    sf2 <- subset_facts(cx$pay)   # Round 43 (FR-105)
    if (!is.null(sf2)) txt$results <- c(txt$results, paste0(sprintf("The strongest variant, %s, carried %s%% of the total IVW weight; without it the estimate was %s.", sf2$dom_id, .fnum(100 * sf2$dom_share, 1), .fnum(sf2$dom_without)),
      if (sf2$lso) sprintf(" Leaving out random subsets (%s, %d repeats with a fixed seed), 95%% of the IVW estimates lay between %s and %s (median %s; range %s to %s) [Burgess 2023].", sf2$lso_note, sf2$lso_n, .fnum(sf2$lso_lo), .fnum(sf2$lso_hi), .fnum(sf2$lso_med), .fnum(sf2$lso_min), .fnum(sf2$lso_max)) else ""))
    ln <- intersect(c("ivw_mre", "egger"), cx$ce$method)
    txt$supp[[i]] <- c(sprintf("Supplementary Figure S%d. Leave-one-out analysis of %s on %s: the IVW estimate with each variant left out in turn, with %s confidence intervals; the bottom row uses all %d variants.%s", s1, cx$p$exName, cx$p$outName, .pct(iv$ci_level[1]), nrow(lf),
                         if (nrow(lf) > LOO_PLOT_MAX) sprintf(" Only the %d variants whose removal changed the estimate most are shown; all %d are in the supplementary table.", LOO_PLOT_SHOWN, nrow(lf)) else ""),
                       sprintf("Supplementary Figure S%d. Funnel plot of the single-variant (Wald ratio) estimates of %s on %s against their precision (1 / standard error). Vertical lines show the %s estimate%s using all variants. Asymmetry can indicate directional pleiotropy. Second panel (right, or below in a narrow figure): density of the same estimates weighted by their precision, with a tick for each variant; several peaks can indicate groups of variants with different effects.%s", s2, cx$p$exName, cx$p$outName, paste(.short[ln], collapse = " and "), if (length(ln) > 1) "s" else "", .pal_leg(cx)),
                       if (!is.na(s3)) sprintf("Supplementary Figure S%d. Radial plot of %s on %s: each point is one variant, its ratio estimate times the square root of its weight against the square root of its weight; the solid line is the IVW estimate%s.%s Points far from the IVW line contribute most to Cochran's Q [Bowden 2018a].", s3, cx$p$exName, cx$p$outName, .rad_leg(cx$pay)[1], .rad_leg(cx$pay)[2]) else NULL)
  }
  bd <- bidir_pairs(ctxs)   # Round 45: bidirectional MR
  if (length(bd)) { txt$methods <- c(txt$methods, BIDIR_METHODS_TEXT); txt$limitations <- c(txt$limitations, BIDIR_LIMITS_TEXT)
    for (ij in bd) txt$results <- c(txt$results, bidir_results_text(ctxs[[ij[1]]], ctxs[[ij[2]]], .mt_level(ctxs))) }
  txt$supp_out <- vector("list", length(ctxs)); so <- sn   # Round 44: outlier figures follow the leave-one-out ones
  for (i in seq_along(ctxs)) { ol <- ctxs[[i]]$outl; if (is.null(ol)) next
    ag <- outlier_agreement(ol); txt$supp_out[[i]] <- outlier_legends(ol, ctxs[[i]], so + 1L, ag, loo = outlier_has_loo(ctxs[[i]])); so <- so + length(txt$supp_out[[i]]) }
  txt$supp_next <- so + 1L   # Round 118 (I-81): the package and layout figures are numbered from here
  txt
}

# ---------- the package ----------
`%||%` <- function(a, b) if (is.null(a)) b else a
#' Round 136 (A-444): the number follows the highest one there is. It was the number of folders plus one, so after an older package had been
#' deleted the next one was written into the folder of a finished package.
package_dir <- function(h) {
  root <- file.path(h$dir, "05_publication"); dir.create(root, showWarnings = FALSE)
  n <- suppressWarnings(as.integer(sub("^package_([0-9]+).*$", "\\1", grep("^package_[0-9]", list.files(root), value = TRUE))))
  n <- max(0L, n[is.finite(n)]) + 1L; d <- file.path(root, sprintf("package_%03d", n))
  if (!dir.create(d)) stop("The folder for the package could not be made: ", d, call. = FALSE)
  # Round 136 (A-459): removed as the last step, so a package that was cut off says that it is not complete
  writeLines("This package was not finished: MR Studio was closed, the computer stopped, or an error ended the work. Do not use these files. Build the package again.", file.path(d, PKG_CUT))
  d
}
PKG_CUT <- "NOT_COMPLETE.txt"
# Round 138 (A-584): what a package must not show of the computer it was made on. The home folder (which holds the user name) is written as ~, the
# study folder as (study folder), and the lines with the time zone are left out. Only the copies in the package change, never the files of the study.
.private_subs <- function(dir = NULL) {
  v <- function(p) { p <- unique(c(p, path.expand(p), suppressWarnings(normalizePath(p, winslash = "/", mustWork = FALSE)))); p <- sub("[/\\\\]+$", "", p[!is.na(p) & nchar(p) > 4L]); f <- gsub("\\", "/", p, fixed = TRUE); b <- gsub("/", "\\", p, fixed = TRUE)
    unique(c(p, f, if (.Platform$OS.type == "windows") c(b, gsub("\\", "\\\\", b, fixed = TRUE)))) }
  d <- if (length(dir)) v(dir) else character(); h <- v(c("~", Sys.getenv("HOME"), Sys.getenv("USERPROFILE"))); t <- v(tempdir())
  x <- c(setNames(rep("(study folder)", length(d)), d), setNames(rep("(temporary folder)", length(t)), t), setNames(rep("~", length(h)), h)); x[order(-nchar(names(x)))]
}
.scrub_raw <- function(r, subs) {
  if (!length(r) || any(r == as.raw(0L))) return(r)
  s <- s0 <- rawToChar(r); w <- .Platform$OS.type == "windows"
  for (i in seq_along(subs)) s <- gsub(paste0(if (w) "(?i)", "\\Q", names(subs)[i], "\\E(?=[/\\\\\"'\\s:;,)]|$)"), subs[[i]], s, perl = TRUE, useBytes = TRUE)
  s <- gsub("(?m)^(time zone|tzcode source): [^\n]*\n", "", s, perl = TRUE, useBytes = TRUE)
  if (identical(s, s0)) r else charToRaw(s)
}
.PRIVATE_EXT <- "[.](R|r|txt|log|json|csv|tsv|md|html|out|Rout|Rproj)$"
.scrub_dir <- function(d, dir = NULL) { subs <- .private_subs(dir); for (f in list.files(d, .PRIVATE_EXT, recursive = TRUE, full.names = TRUE)) { r <- .file_raw(f); n <- .scrub_raw(r, subs); if (!identical(r, n)) writeBin(n, f) }; invisible(NULL) }
.pkg_copied <- function(from, to) { f <- list.files(from, recursive = TRUE, all.files = TRUE); n <- file.size(file.path(to, basename(from), f)); bad <- f[is.na(n) | n != file.size(file.path(from, f))]
  if (length(bad)) sprintf("%d of %d files of %s could not be copied into the package (for example %s), so this package is not complete. Free some space on the disk, or choose a shorter studies folder, and build it again.", length(bad), length(f), basename(from), bad[1]) else character() }

#' Round 146 (A-736): which scales the binary outcomes of a study are on, so no text speaks of odds ratios when the effects are on the 0/1 scale.
.out_scales <- function(ctxs) {
  lor <- any(vapply(ctxs, function(x) any(x$ce$scale %in% "log_or"), NA))
  p01 <- any(vapply(ctxs, function(x) { o <- as.character(unlist(x$p$out))[1]; !any(x$ce$scale %in% "log_or") && isTRUE(tryCatch(.is_01(library_recipe(sub("^lib:", "", o))), error = function(e) FALSE)) }, NA))
  list(lor = lor, p01 = p01)
}
#' Round 75b: the key under the summary table, naming each number: the estimate, its confidence level, the P value, the instruments.
.est_key <- function(ctxs) {
  lev <- unique(unlist(lapply(ctxs, function(x) x$ce$ci_level))); lev <- lev[is.finite(lev)]
  lv <- if (length(lev) == 1L) sprintf("%g%%", 100 * lev) else "the stated"; sc <- .out_scales(ctxs)
  sc <- paste0("", if (sc$lor) "; for a binary outcome the log odds ratio, whose exponential is the odds ratio", if (sc$p01) "; for a binary outcome on the 0/1 scale the difference in probability")
  sprintf("Estimate: the effect of the exposure on the outcome per unit of the exposure (\u03b2%s); for multivariable MR, the direct effect given the other exposures. Lower and upper confidence limits: the %s confidence interval. P value: two-sided. Instruments: the variants the method used.", sc, lv)
}
.and_join <- function(x) if (length(x) < 3L) paste(x, collapse = " and ") else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])   # Round 101: "A, B and C"
#' Round 116 (I-31): in a mediation study the total effect and the direct effects rest on different variants; say so with the counts.
.med_sets_note <- function(ctxs, spec) {
  uv <- Filter(function(cx) !isTRUE(cx$mv) && !is.null(cx$ce) && nrow(cx$ce) && as.character(unlist(cx$p$ex))[1] %in% c(spec$x_id, spec$x_lib) && as.character(unlist(cx$p$out))[1] %in% c(spec$y_id, spec$y_lib), ctxs)   # Round 136 (A-494): a pair names a library dataset by its library name, the mediation by its source ID
  mv <- Filter(function(cx) isTRUE(cx$mv) && !is.null(cx$ledger$mv$final), ctxs)   # Round 123 (I-483): the joint set is in ledger$mv
  if (!length(uv) || !length(mv)) return(character())
  if (!is.null(mv[[1]]$ledger$mv$main)) return(sprintf("The total effect used the %d instruments of the exposure itself; the direct effects used those of them that every exposure in the model also has (%d variants).", as.integer(uv[[1]]$ce$n_ivs[1]), as.integer(mv[[1]]$ledger$mv$final)))   # Round 122 (I-439)
  sprintf("The total effect used the %d instruments of the exposure itself; the direct effects used the %d joint instruments of the exposure and the mediator%s, so the two are estimated on different sets of variants.", as.integer(uv[[1]]$ce$n_ivs[1]), as.integer(mv[[1]]$ledger$mv$final), if (length(spec$mediators) > 1) "s" else "")
}
#' Round 116 (I-31): the mediation assumption of no sample overlap, against the analyst's answers.
.med_overlap_note <- function(ctxs) {
  some <- Filter(function(cx) identical(cx$overlap$answer, "some"), ctxs)
  if (!length(some)) return(character())
  "The analyst stated that some of these samples share participants (see the sample overlap limitation), so the assumption of no overlap does not fully hold."
}
#' Round 116 (I-13): a reference entry for the GWAS behind each OpenGWAS dataset of the study (author, year, PMID from the recipe; trait
#' from the saved catalogue), added to REFS under gwas_<id>; returns their keys in the order the datasets appear.
#' Round 117 (I-63): a field of a source record as text, or "" when it is missing, NA or "NA" (the catalogue gives "NA" for no consortium).
.ok_txt <- function(x) { x <- as.character(unlist(x %||% ""))[1]; if (length(x) != 1L || is.na(x) || trimws(x) %in% c("", "NA", "NULL", "None")) "" else trimws(x) }
#' Round 117 (I-63): the citation of a GWAS paper from PubMed (NCBI E-utilities esummary: authors, title, journal, year, volume, pages,
#' DOI), kept in the settings folder so each PubMed ID is looked up once; NULL when offline or unknown, and the dataset entry is used.
#' MRGUI_PUBMED=off turns the lookup off (the tests).
pubmed_cite <- function(pmid) {
  pmid <- .ok_txt(pmid); if (!grepl("^[0-9]{1,9}$", pmid)) return(NULL)
  cf <- tryCatch(file.path(settings_dir(), "pubmed_cache.json"), error = function(e) ""); cache <- if (nzchar(cf) && file.exists(cf)) tryCatch(jsonlite::fromJSON(cf, simplifyVector = FALSE), error = function(e) list()) else list()
  if (!is.null(cache[[pmid]])) return(cache[[pmid]])
  if (identical(tolower(Sys.getenv("MRGUI_PUBMED", "on")), "off") || isTRUE(tryCatch(settings_read()$offline, error = function(e) FALSE)) || !requireNamespace("httr", quietly = TRUE)) return(NULL)   # Round 138 (A-587)
  if (exists("ogw_ca_setup", mode = "function")) try(ogw_ca_setup(), silent = TRUE)   # Round 123 (I-482)
  x <- tryCatch({ r <- httr::GET("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi", query = list(db = "pubmed", id = pmid, retmode = "json"), httr::timeout(8))
    if (httr::status_code(r) != 200L) NULL else httr::content(r, as = "parsed", simplifyVector = FALSE)$result[[pmid]] }, error = function(e) NULL)
  if (is.null(x) || is.null(x$title) || !nzchar(.ok_txt(x$title))) return(NULL)
  au <- vapply(x$authors %||% list(), function(a) .ok_txt(a$name), ""); au <- au[nzchar(au)]
  doi <- vapply(x$articleids %||% list(), function(a) if (identical(a$idtype, "doi")) .ok_txt(a$value) else "", ""); doi <- doi[nzchar(doi)][1]
  rec <- list(authors = if (!length(au)) "Unknown authors." else paste0(paste(utils::head(au, 3), collapse = ", "), if (length(au) > 3) ", et al." else "."),
              title = sub("\\.\\s*$", "", .ok_txt(x$title)), journal = .ok_txt(x$source), year = substr(.ok_txt(x$pubdate), 1, 4), vol = .ok_txt(x$volume), pages = .ok_txt(x$pages), doi = if (is.na(doi)) "" else doi)
  if (nzchar(cf)) tryCatch({ cache[[pmid]] <- rec; dir.create(dirname(cf), recursive = TRUE, showWarnings = FALSE); atomic_write_text(cf, jsonlite::toJSON(cache, auto_unbox = TRUE)) }, error = function(e) NULL)
  rec
}
# ---- Round 119 (I-123): the resource each OpenGWAS batch comes from, cited next to the dataset's own paper (all checked on PubMed or the
# data repository, 13 Dec 2026). The batch is the ID prefix before the second hyphen (finn-b, ukb-b, ...).
GWAS_BATCH_REFS <- list(
  kurki2023 = list(pmid = "36653562", key = "Kurki2023", authors = "Kurki MI, Karjalainen J, Palta P, et al.", title = "FinnGen provides genetic insights from a well-phenotyped isolated population", journal = "Nature", year = "2023", vol = "613", pages = "508-518", doi = "10.1038/s41586-022-05473-8"),
  mitchell2019 = list(pmid = "", key = "Mitchell2019", authors = "Mitchell R, Elsworth B, Mitchell R, Raistrick CA, Paternoster L, Hemani G, Gaunt TR.", title = "MRC IEU UK Biobank GWAS pipeline version 2", journal = "University of Bristol data repository", year = "2019", vol = "", pages = "", doi = "10.5523/bris.pnoat8cxo0u52p6ynfaekeigi"),
  sudlow2015 = list(pmid = "25826379", key = "Sudlow2015", authors = "Sudlow C, Gallacher J, Allen N, et al.", title = "UK biobank: an open access resource for identifying the causes of a wide range of complex diseases of middle and old age", journal = "PLoS Med", year = "2015", vol = "12", pages = "e1001779", doi = "10.1371/journal.pmed.1001779"),
  neale2018 = list(pmid = "", key = "Neale2018", authors = "Neale Lab.", title = "UK Biobank GWAS results (rounds 1 and 2), http://www.nealelab.is/uk-biobank", journal = "", year = "2018", vol = "", pages = "", doi = ""),
  nagai2017 = list(pmid = "28189464", key = "Nagai2017", authors = "Nagai A, Hirata M, Kamatani Y, et al.", title = "Overview of the BioBank Japan Project: study design and profile", journal = "J Epidemiol", year = "2017", vol = "27", pages = "S2-S8", doi = "10.1016/j.je.2016.12.005"),
  vosa2021 = list(pmid = "34475573", key = "Vosa2021", authors = "V\u00f5sa U, Claringbould A, Westra HJ, et al.", title = "Large-scale cis- and trans-eQTL analyses identify thousands of genetic loci and polygenic scores that regulate blood gene expression", journal = "Nat Genet", year = "2021", vol = "53", pages = "1300-1310", doi = "10.1038/s41588-021-00913-z"),
  sun2018 = list(pmid = "29875488", key = "Sun2018", authors = "Sun BB, Maranville JC, Peters JE, et al.", title = "Genomic atlas of the human plasma proteome", journal = "Nature", year = "2018", vol = "558", pages = "73-79", doi = "10.1038/s41586-018-0175-2"),
  shin2014 = list(pmid = "24816252", key = "Shin2014", authors = "Shin SY, Fauman EB, Petersen AK, et al.", title = "An atlas of genetic influences on human blood metabolites", journal = "Nat Genet", year = "2014", vol = "46", pages = "543-550", doi = "10.1038/ng.2982"),
  kettunen2016 = list(pmid = "27005778", key = "Kettunen2016", authors = "Kettunen J, Demirkan A, W\u00fcrtz P, et al.", title = "Genome-wide study for circulating metabolites identifies 62 loci and reveals novel systemic effects of LPA", journal = "Nat Commun", year = "2016", vol = "7", pages = "11122", doi = "10.1038/ncomms11122"),
  elliott2018 = list(pmid = "30305740", key = "Elliott2018", authors = "Elliott LT, Sharp K, Alfaro-Almagro F, et al.", title = "Genome-wide association studies of brain imaging phenotypes in UK Biobank", journal = "Nature", year = "2018", vol = "562", pages = "210-216", doi = "10.1038/s41586-018-0571-7"))
for (.k in names(GWAS_BATCH_REFS)) REFS[[.k]] <- GWAS_BATCH_REFS[[.k]]
GWAS_BATCH <- list(`finn-b` = list(refs = "kurki2023", what = "FinnGen, release R5"), `ukb-b` = list(refs = c("mitchell2019", "sudlow2015"), what = "UK Biobank, MRC-IEU GWAS pipeline (PHESANT-derived phenotypes)"),
  `ukb-a` = list(refs = c("neale2018", "sudlow2015"), what = "UK Biobank, Neale lab round 1"), `ukb-d` = list(refs = c("neale2018", "sudlow2015"), what = "UK Biobank, Neale lab round 2"),
  `bbj-a` = list(refs = "nagai2017", what = "BioBank Japan"), `eqtl-a` = list(refs = "vosa2021", what = "eQTLGen consortium, cis-eQTL"), `prot-a` = list(refs = "sun2018", what = "INTERVAL plasma proteome"),
  `met-a` = list(refs = "shin2014", what = "KORA and TwinsUK blood metabolites"), `met-c` = list(refs = "kettunen2016", what = "circulating metabolites (Kettunen 2016)"), `ubm-a` = list(refs = "elliott2018", what = "UK Biobank brain imaging"))
gwas_batch <- function(id) { id <- as.character(id %||% ""); b <- sub("^([A-Za-z]+-[A-Za-z0-9]+)-.*$", "\\1", id); if (identical(b, id)) NULL else GWAS_BATCH[[b]] }
#' A personal name as "Surname I" (Vancouver): "Ben Elsworth" -> "Elsworth B"; a consortium or a name already in that form is kept.
au_vancouver <- function(a) { a <- trimws(as.character(a %||% "")); if (!nzchar(a) || a %in% c("NA", "NULL")) return("")
  w <- strsplit(a, "\\s+")[[1]]; if (length(w) < 2L || length(w) > 4L || grepl(",|consortium|group|lab|study|biobank|pipeline|initiative|collaboration|network|alliance|investigators|^[A-Z]{1,3}$", a, ignore.case = TRUE) || grepl("^[A-Z]{1,3}$", w[length(w)])) return(a)
  paste(w[length(w)], paste(substr(w[-length(w)], 1, 1), collapse = "")) }
#' Round 119 (I-122): every fact the source gives about a dataset, in one clause list, for Methods, STROBE items 5 and 6 and the
#' Settings sheet: resource, first author and year, ancestry, sex, cases and controls or sample size, trait type and unit, number of
#' variants and genome build, each with where it comes from.
ds_spec_text <- function(d) {
  if (is.null(d) || identical(d$type, "simulated")) return("simulated by MR Studio")
  f <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE); og <- d$type %in% c("opengwas", "opengwas_vcf"); bt <- if (og) gwas_batch(d$id) else NULL
  who <- if (!is.null(bt)) bt$what else d$consortium %||% ""
  if (nzchar(d$consortium %||% "") && !is.null(bt) && !grepl(d$consortium, bt$what, fixed = TRUE)) who <- paste0(bt$what, ", ", d$consortium)
  au <- au_vancouver(d$author); ay <- trimws(paste(if (nzchar(au)) paste0(au, if (grepl(" ", au)) ", et al." else "") else "", d$year %||% ""))
  nn <- if (is.finite(d$ncase %||% NA) && is.finite(d$ncontrol %||% NA)) sprintf("%s cases and %s controls (total %s)", f(d$ncase), f(d$ncontrol), f(d$ncase + d$ncontrol)) else if (is.finite(d$n %||% NA)) sprintf("sample size %s", f(d$n)) else { z <- if (nzchar(d$lib %||% "") && !identical(d$type, "simulated")) tryCatch(dataset_n_text(library_recipe(d$lib)), error = function(e) "") else ""; if (length(z) == 1L && nzchar(z)) paste("sample size", z) else "sample size not stated" }   # Round 136 (A-529): the N per variant of an imported file
  u <- trimws(d$unit %||% ""); bin <- identical(d$kind, "binary")
  ty <- if (bin && tryCatch(.is_01(library_recipe(d$lib)), error = function(e) FALSE)) "binary trait (effects on the 0/1 scale, differences in probability, not log odds ratios)" else if (bin) "binary trait (effects on the log-odds scale)" else if (nzchar(u)) sprintf("continuous trait (effects %s%s)", if (identical(toupper(u), "SD")) "per standard deviation" else paste("in units of", u),
          if (startsWith(d$id %||% "", "ukb-b-") && identical(toupper(u), "SD")) "; the MRC-IEU pipeline analyses ordered categorical UK Biobank fields as continuous, so one SD is one SD of the coded categories" else "") else "continuous trait (unit not stated)"
  pop <- if (nzchar(d$population %||% "")) d$population else if (nzchar(d$ancestry %||% "")) { an <- unname(LDREF_POP_NAMES[d$ancestry]); if (length(an) && !is.na(an)) an else d$ancestry } else ""
  bw <- if (nzchar(d$build %||% "")) sprintf("genome build %s %s", d$build, if (og) "as reported by OpenGWAS" else "as declared at import") else "genome build not stated"
  parts <- c(if (nzchar(who)) who, if (nzchar(ay)) ay, if (nzchar(pop)) paste(pop, if (og) "ancestry" else "ancestry (declared)"), if (nzchar(d$sex %||% "")) tolower(d$sex), nn, ty,
             if (is.finite(d$nsnp %||% NA)) sprintf("%s variants in the GWAS", f(d$nsnp)), bw, if (!og && nzchar(d$file %||% "")) sprintf("file %s", d$file))
  paste(parts, collapse = "; ")
}
ds_spec_sentence <- function(role, id) { d <- tryCatch(ds_identity(id), error = function(e) NULL); if (is.null(d)) return(""); sprintf("%s: %s (%s).", role, .trait_txt_in(d$label), ds_spec_text(d)) }
.ds_ids <- function(ids) { ids <- as.character(unlist(ids)); if (!length(ids)) return(""); paste(vapply(ids, function(i) tryCatch(ds_identity(i)$run_id, error = function(e) i), ""), collapse = "|") }
#' Round 119 (I-122): one row per dataset of every pair (each MVMR exposure, mediator paths and both directions are pairs of their own).
ds_sheet <- function(ctxs) {
  rows <- list()
  for (i in seq_along(ctxs)) { cx <- ctxs[[i]]; ex <- as.character(unlist(cx$p$ex)); ids <- c(ex, as.character(unlist(cx$out_id %||% cx$p$out))[1])
    roles <- c(if (length(ex) > 1) sprintf("exposure %d", seq_along(ex)) else "exposure", "outcome")
    for (j in seq_along(ids)) { d <- tryCatch(ds_identity(ids[j]), error = function(e) NULL); if (is.null(d)) next; g <- function(k) { v <- d[[k]]; if (is.null(v) || !length(v) || (is.numeric(v) && !is.finite(v))) NA else v }
      rows[[length(rows) + 1L]] <- data.frame(pair = i, role = roles[j], dataset_id = d$run_id, trait = d$trait, label = d$label, source = d$source, resource = if (!is.null(gwas_batch(d$id))) gwas_batch(d$id)$what else (g("consortium") %||% NA),
        author = au_vancouver(g("author") %||% ""), year = g("year"), ancestry = g("population") %||% g("ancestry"), sex = g("sex"), sample_size = g("n"), cases = g("ncase"), controls = g("ncontrol"), trait_type = g("kind"),
        unit = g("unit"), variants_in_gwas = g("nsnp"), genome_build = g("build"), file = g("file"), accessed = g("downloaded"), facts = ds_spec_text(d), stringsAsFactors = FALSE) } }
  if (!length(rows)) return(data.frame(pair = integer(), role = character(), label = character(), facts = character()))
  do.call(rbind, rows)
}
.gwas_refs <- function(ctxs) {
  ids <- unique(unlist(lapply(ctxs, function(cx) c(unlist(cx$p$ex), unlist(cx$p$med$ms), cx$p$out)))); ids <- ids[startsWith(ids %||% "", "lib:")]
  cat <- tryCatch(ogw_catalogue_read(), error = function(e) NULL); keys <- character()
  # Round 118 (I-83): a PubMed ID that PubMed did not answer for gives a plain entry naming the PMID, never an invented title
  none <- function(pm, au, yr, what) list(pmid = pm, authors = if (nzchar(au_vancouver(au))) paste0(au_vancouver(au), ", et al.") else "Unknown authors.", title = sprintf("%s%s", what, if (nzchar(pm)) "; title not retrieved, PubMed could not be reached when the package was built" else "; publication not identified"), journal = "", year = yr, vol = "", pages = "", doi = "")
  for (i in ids) { r <- tryCatch(library_recipe(sub("^lib:", "", i)), error = function(e) NULL); src <- r$source
    if (is.null(src) || !(src$type %in% c("opengwas", "opengwas_vcf")) || is.null(src$id)) {   # Round 118 (I-83): an imported file cites the paper whose PMID was entered at import
      pm <- .ok_txt(r$facts$pmid); if (!nzchar(pm)) next
      k <- paste0("gwas_pmid_", pm); if (k %in% keys) next
      pc <- pubmed_cite(pm); REFS[[k]] <<- c(list(key = paste0("GWAS_PMID", pm)), if (!is.null(pc)) c(list(pmid = pm), pc) else none(pm, "", "", sprintf("GWAS publication of %s", r$trait %||% r$name %||% "an imported dataset")))
      keys <- c(keys, k); next }
    bt <- gwas_batch(src$id); keys <- unique(c(keys, bt$refs))   # Round 119 (I-123): the batch's resource paper(s)
    k <- paste0("gwas_", gsub("[^A-Za-z0-9]", "_", src$id)); if (k %in% keys) next
    if (!nzchar(.ok_txt(src$pmid)) && !is.null(bt)) next   # no paper of its own: the resource citation is the reference, never "Unknown authors"
    tr <- if (!is.null(cat)) as.character(cat$trait[match(src$id, cat$id)]) else NA_character_; if (is.na(tr) || !nzchar(tr)) tr <- tryCatch(dataset_trait(r), error = function(e) "")   # Round 118 (I-108): the trait the source gives, not the library name
    if (length(tr) != 1L || is.na(tr) || !nzchar(tr)) tr <- r$trait
    pm <- .ok_txt(src$pmid); pc <- if (nzchar(pm)) pubmed_cite(pm) else NULL   # Round 117 (I-63): the paper itself when PubMed knows it
    if (is.null(pc) && nzchar(pm)) { Sys.sleep(1); pc <- pubmed_cite(pm) }   # one retry
    REFS[[k]] <<- c(list(key = paste0("GWAS_", gsub("[^A-Za-z0-9]", "", src$id))), if (!is.null(pc)) c(list(pmid = pm), pc)
      else none(pm, .ok_txt(src$author), .ok_txt(src$year), sprintf("GWAS of %s%s, OpenGWAS dataset %s", tr, if (nzchar(.ok_txt(src$consortium))) paste0(", ", .ok_txt(src$consortium)) else "", src$id)))
    keys <- c(keys, k) }
  keys
}
#' Round 116 (I-10): the name a text uses for a dataset. MR Studio's own default names ("LDL cholesterol (ieu-a-300) live clump",
#' "Coronary heart disease (ieu-a-7) for ieu-a-300 live clump") become the trait ("LDL cholesterol", "Coronary heart disease"); a name the
#' analyst chose is kept. The dataset IDs are given in the data availability statement.
# Round 134 (A-351): a name that already has its dataset (.ctx_apart) stays as it is
disp_name <- function(x) { x <- as.character(x); dn <- grepl(" (dataset ", x, fixed = TRUE); m <- regmatches(x, regexec("^(.+?) \\((?:ieu|ebi|ukb|finn|bbj|met|prot|eqtl|ubm|eqtl)-[A-Za-z0-9_.-]+\\)( live clump| clumped here| stored clumps| listed SNPs)?( for .+)?$", x, perl = TRUE))
  vapply(seq_along(x), function(i) if (!dn[i] && length(m[[i]]) >= 2L && nzchar(m[[i]][2])) m[[i]][2] else x[i], "") }
# Round 117 (I-56): the trait its GWAS source gives, whatever the analyst called the dataset in the Data library ("Glo Burgess Bidir" reads
# "Estimated glomerular filtration rate (creatinine)"); an import without a stated trait keeps its library name.
# Round 119 (I-124, replaces the Round 117 I-56 fallback): a dataset is named by the trait its source gives; when two datasets of one
# pair share that trait, both are named by trait and source ID (with consortium and year where known), never by Data library names.
#' Round 122 (I-449): a trait code written with underscores ("IDP_T1_FIRST_left_hippocampus_volume") is shown with spaces, so it can be wrapped.
.trait_txt <- function(x) ifelse(!grepl(" ", x, fixed = TRUE) & lengths(regmatches(x, gregexpr("_", x, fixed = TRUE))) >= 2L, gsub("_", " ", x, fixed = TRUE), x)
#' Round 122 (I-464): a long consortium list by its acronyms ("ADGC, EADI, CHARGE, GERAD/PERADES"); a stray comma at the end is dropped.
.cons_txt <- function(x) { x <- sub("[ ,;]+$", "", as.character(x %||% "")); if (nchar(x) <= 45L) return(x); a <- regmatches(x, gregexpr("(?<=\\()[A-Z][A-Za-z0-9/&-]{1,15}(?=\\))", x, perl = TRUE))[[1]]; if (length(a) >= 2L) paste(a, collapse = ", ") else x }
.trait_txt_in <- function(l) { m <- regmatches(l, regexec("^([^ ]+)(.*)$", l))[[1]]; if (length(m) == 3L) paste0(.trait_txt(m[2]), m[3]) else l }
#' Round 134 (A-348): two datasets of one trait in different pairs (BMI of two GWAS on one outcome) had the same name in every table and figure, and two mediators
#' of one trait became one. .disp_scope() looks at all pairs of the study; a trait that comes from more than one GWAS is then named with its source everywhere.
.DISP <- new.env(parent = emptyenv())
.disp_scope <- function(pairs) { old <- .DISP$dup; .DISP$dup <- NULL; ids <- unique(as.character(unlist(lapply(pairs, function(p) c(unlist(p$ex), unlist(p$out)))))); ids <- ids[startsWith(ids, "lib:")]
  tr <- vapply(ids, function(i) .disp_id(i, ""), ""); gw <- vapply(ids, function(i) { g <- tryCatch(ds_identity(i)$id, error = function(e) ""); if (length(g) == 1L && !is.na(g) && nzchar(g)) g else i }, "")   # Round 134 (A-356): one GWAS is one trait, as on the screen
  .DISP$dup <- names(which(vapply(split(gw, tr), function(z) length(unique(z)) > 1L, TRUE))) %||% character(); .DISP$dup <- setdiff(.DISP$dup, ""); invisible(old) }
#' Round 134 (A-350, A-368): the planned pairs that were left out, as saved with the run.
.left_pairs <- function(h, key = "left_out") lapply(Filter(is.list, tryCatch(ui_state_get(h$con, key) %||% list(), error = function(e) list())), function(p) {
  nm <- function(i) paste(sub("^lib:", "", as.character(unlist(i))), collapse = " + "); if (is.null(p$exName)) p$exName <- nm(p$ex); if (is.null(p$outName)) p$outName <- nm(p$out); p })
#' Round 136 (A-452): the pairs of the last run that have no result (the run failed or was stopped). The package left them out without a word.
.unfinished_pairs <- function(h, pairs) {
  key <- function(p) paste(c(sort(as.character(unlist(p$ex))), "->", as.character(unlist(p$out))), collapse = " | "); des <- tryCatch(ui_state_get(h$con, "design") %||% list(), error = function(e) list())
  des <- Filter(function(p) is.list(p) && !is.null(p$ex) && !is.null(p$out), des); have <- vapply(c(pairs, .left_pairs(h)), key, ""); k <- vapply(des, key, "")
  lapply(des[!(k %in% have) & !duplicated(k)], function(p) { nm <- function(i) paste(sub("^lib:", "", as.character(unlist(i))), collapse = " + "); p$exName <- p$exName %||% nm(p$ex); p$outName <- p$outName %||% nm(p$out); p$no_result <- TRUE; p })
}
#' The same GWAS saved twice in the Data library (other instruments) gives two pairs of one name; only the names of the library tell them apart.
.ctx_apart <- function(ctxs) { k <- vapply(ctxs, function(cx) paste(cx$p$exName, cx$p$outName, sep = " -> "), ""); lib <- function(i) paste(sub("^lib:", "", as.character(unlist(i))), collapse = " + ")
  for (g in split(seq_along(ctxs), k)) { if (length(g) < 2L) next; for (w in list(c("ex", "exName"), c("out", "outName"))) { if (!anyDuplicated(vapply(g, function(j) paste(ctxs[[j]]$p$exName, ctxs[[j]]$p$outName, sep = " -> "), ""))) next; l <- vapply(g, function(j) lib(ctxs[[j]]$p[[w[1]]]), ""); if (length(unique(l)) < 2L) next
    for (j in seq_along(g)) if (w[1] != "ex" || !isTRUE(ctxs[[g[j]]]$mv)) ctxs[[g[j]]]$p[[w[2]]] <- sprintf("%s (dataset %s)", ctxs[[g[j]]]$p[[w[2]]], l[j]) } }
  ctxs }
.disp_id <- function(id, name) { id <- as.character(unlist(id))[1] %||% ""; if (startsWith(id, "lib:")) { d <- tryCatch(ds_identity(id), error = function(e) NULL); if (!is.null(d) && nzchar(d$trait)) return(if (.trait_txt(d$trait) %in% .DISP$dup) .disp_full(id, name) else .trait_txt(d$trait)) }
  disp_name(name) }
.disp_full <- function(id, name) { id <- as.character(unlist(id))[1] %||% ""; if (!startsWith(id, "lib:")) return(disp_name(name)); d <- tryCatch(ds_identity(id), error = function(e) NULL); if (is.null(d)) return(disp_name(name))
  ex <- c(if (nzchar(d$consortium %||% "")) .cons_txt(d$consortium), if (nzchar(d$year %||% "")) d$year); sprintf("%s (%s%s)", .trait_txt(d$trait), d$source, if (length(ex)) paste0("; ", paste(ex, collapse = ", ")) else "") }
.ctx_display <- function(cx) { ex <- as.character(unlist(cx$p$ex)); ids <- c(ex, if (!is.null(cx$p$out)) as.character(unlist(cx$p$out))[1])
  trs <- vapply(ids, function(i) .disp_id(i, ""), ""); same <- is.null(.DISP$dup) && any(duplicated(trs[nzchar(trs)]))
  one <- function(i, nm) if (same) .disp_full(i, nm) else .disp_id(i, nm)
  nm <- function(ids, names) vapply(seq_along(names), function(i) one(ids[min(i, length(ids))] %||% "", names[i]), "")
  if (!is.null(cx$p$outName)) cx$p$outName <- one(cx$p$out %||% "", cx$p$outName)
  if (!is.null(cx$p$exName)) cx$p$exName <- paste(nm(ex, strsplit(cx$p$exName, " + ", fixed = TRUE)[[1]]), collapse = " + ")
  if (!is.null(cx$p$exNames)) cx$p$exNames <- as.list(nm(ex, unlist(cx$p$exNames)))
  if (!is.null(cx$labels) && length(cx$labels) == length(ex)) { old <- cx$labels; cx$labels <- nm(ex, old); if (!is.null(cx$ce$exposure_label)) cx$ce$exposure_label <- cx$labels[match(cx$ce$exposure_label, old)] }
  cx }
#' Round 119 (I-120): the title of every final document, from the datasets of the study (trait and source ID), never the study name.
#' One pair: "X (OpenGWAS a) and Y (OpenGWAS b)"; several: the distinct exposures and outcomes, shortened after three of each.
.strip_src <- function(s) sub(" \\((OpenGWAS|file) [^()]+\\)$", "", s)
.med_names <- function(med) { sp <- attr(med, "spec"); u <- unique(c(as.character(med$mediator), sp$x_label, sp$y_label)); v <- .trait_txt(.strip_src(u)); if (any(duplicated(v))) return(med)
  f <- function(s) .trait_txt(.strip_src(s)); med$mediator <- f(as.character(med$mediator)); if (!is.null(sp)) { sp$x_label <- f(sp$x_label); sp$y_label <- f(sp$y_label); sp$mediators <- lapply(sp$mediators %||% list(), function(m) { m$label <- f(as.character(m$label %||% "")); m }); if (length(unlist(sp$bin_med))) sp$bin_med <- f(as.character(unlist(sp$bin_med))); attr(med, "spec") <- sp }; med }
study_title_from <- function(ctxs) {
  ids <- function(f) unique(unlist(lapply(ctxs, function(cx) as.character(unlist(f(cx))))))
  ex <- ids(function(cx) cx$p$ex); ou <- ids(function(cx) cx$p$out)
  # Round 122 (I-463): with three or more datasets each is named by trait and source ID only; a trait that is exposure and outcome is named once
  # the same OpenGWAS dataset saved twice in the Data library is one dataset
  sid <- function(i) tryCatch({ d <- ds_identity(i); if (!is.null(d) && identical(d$type, "opengwas") && nzchar(d$id %||% "")) paste0("og:", d$id) else i }, error = function(e) i); se <- vapply(ex, sid, ""); so <- vapply(ou, sid, "")
  if (length(ex) && length(ou)) { k <- c(se, so); v <- c(ex, ou); ex <- unique(unname(v[match(se, k)])); ou <- unique(unname(v[match(so, k)])) }
  many <- length(unique(c(ex, ou))) > 2L; one <- function(i) { s <- .disp_full(i, sub("^(lib|demo):", "", i)); if (many) sub("(\\([^();]+); [^()]*\\)$", "\\1)", s) else s }
  lab <- function(v) { l <- vapply(v, one, ""); if (length(l) > 4) c(l[1:3], sprintf("%d others", length(l) - 3L)) else l }
  j <- function(v) if (length(v) <= 1) v else paste(paste(v[-length(v)], collapse = ", "), "and", v[length(v)])
  if (!length(ex) || !length(ou)) return("Mendelian randomization study")
  if (length(ex) && setequal(ex, ou)) return(sprintf("%s (both directions)", j(lab(ex))))
  if (length(intersect(ex, ou))) return(j(lab(unique(c(ex, ou)))))
  sprintf("%s and %s", j(lab(ex)), j(lab(ou)))
}
#' Round 116 (I-31): checks of the assembled texts against themselves before the package is written; returns the problems found.
#' Round 134 (A-355): names joined by "; ", without the "; " inside the brackets of a name ("Body mass index (OpenGWAS ieu-a-2; GIANT, 2015)").
.split_names <- function(x) unlist(lapply(x, function(s) { z <- strsplit(s, "; ", fixed = TRUE)[[1]]; if (!length(z)) return(character()); n <- function(ch) lengths(regmatches(z, gregexpr(ch, z, fixed = TRUE)))
  d <- cumsum(n("(") - n(")")); unname(vapply(split(z, cumsum(c(TRUE, utils::head(d, -1L) <= 0L))), paste, "", collapse = "; ")) }))
package_self_check <- function(txt) {
  out <- character(); all <- paste(unlist(txt), collapse = " ")
  av <- paste(unlist(txt$availability), collapse = " "); ids <- regmatches(av, gregexpr("\\b(?:ieu|ebi|ukb|finn|bbj|met|prot)-[A-Za-z0-9_.-]+", av, perl = TRUE))[[1]]
  if (any(duplicated(ids))) out <- c(out, sprintf("Data availability names %s more than once.", paste(unique(ids[duplicated(ids)]), collapse = ", ")))
  lim <- unlist(txt$limitations); no <- regmatches(lim, regexpr("studies of (.+?) do not share participants", lim, perl = TRUE)); yes <- regmatches(lim, regexpr("studies of (.+?) share participants", lim, perl = TRUE))
  nn <- sub(" do not share participants$", "", sub("^studies of ", "", no)); yy <- sub(" share participants$", "", sub("^studies of ", "", yes))
  both <- intersect(.split_names(nn), .split_names(yy)); if (length(both)) out <- c(out, sprintf("The limitations say both that %s share participants and that they do not.", paste(both, collapse = ", ")))
  if (length(txt$overlap_conflicts)) out <- c(out, txt$overlap_conflicts)   # Round 118 (I-106): the overlap declarations of every pair of GWAS, across all questions
  lgs <- unlist(c(txt$dag_legend, txt$legends)); fig <- as.integer(unlist(regmatches(lgs, gregexpr("(?<=^Figure )[0-9]+", lgs, perl = TRUE)))); if (length(fig) && !identical(fig, seq_along(fig))) out <- c(out, "The main figures are not numbered 1, 2, 3 in order.")
  out
}
#' Round 117 (I-61): the study design and the planned pairs that were not analysed. kind: the study kind ("bidir" names the design
#' bidirectional); lo: the pairs left out with the reason their data could not be prepared (recorded with the run). A bidirectional study
#' whose reverse pairs did not run says so even when no reason was recorded (a study run before this was recorded).
.lo_why <- function(w) { w <- sub("^.+? (->|\u2192) .+?: ", "", as.character(w %||% "")); w <- sub(" (On the Data step|Choose another copy|Go back to).*$", "", w); w <- sub("\\.?\\s*$", "", w); if (nzchar(w)) w else "its data could not be prepared" }
design_notes <- function(kind, ctxs, lo = list()) {
  kind <- as.character(kind %||% "")[1]; if (is.na(kind)) kind <- ""; bid <- identical(kind, "bidir"); out <- list(methods = character(), limitations = character(), strobe = character())
  nm <- function(id, name) tryCatch(.disp_id(as.character(unlist(id))[1] %||% "", name %||% ""), error = function(e) disp_name(name %||% ""))
  lab <- function(p) if (isTRUE(p$named)) sprintf("%s -> %s", p$exName, p$outName) else sprintf("%s -> %s", paste(vapply(seq_along(unlist(p$ex)), function(i) nm(unlist(p$ex)[i], if (length(unlist(p$ex)) > 1) strsplit(p$exName %||% "", " + ", fixed = TRUE)[[1]][i] else p$exName), ""), collapse = " + "), nm(p$out, p$outName))
  lo <- Filter(function(p) is.list(p) && !is.null(p$ex) && !is.null(p$out), lo %||% list())
  ran_rev <- any(vapply(ctxs, function(cx) isTRUE(cx$p$rev), TRUE))
  if (bid) out$methods <- c(out$methods, "The study was planned as a bidirectional two-sample MR: each pair of traits was to be analysed in both directions, each trait in turn as the exposure, with the same methods and settings [Burgess 2023].")
  # Round 136 (A-569): three or more pairs with the same reason share one sentence
  gk <- vapply(lo, function(p) if (bid && isTRUE(p$rev)) NA_character_ else if (isTRUE(p$no_result)) "1" else paste0("2", .lo_why(p$why)), ""); big <- names(which(table(gk) >= 3L))
  for (g in big) { i <- which(gk %in% g); q <- paste(vapply(lo[i], lab, ""), collapse = "; "); w <- if (identical(g, "1")) "their run failed or was stopped" else substring(g, 2L)
    out$methods <- c(out$methods, sprintf("The planned analyses of %d pairs %s: %s (%s).", length(i), if (identical(g, "1")) "have no result" else "were not run because their data could not be prepared", q, w))
    out$strobe <- c(out$strobe, sprintf("%d planned pairs without a result: %s (%s)", length(i), q, w)); out$limitations <- c(out$limitations, sprintf("The planned analyses of %d pairs gave no result (%s), so they are not reported; the Methods name them.", length(i), w)) }
  for (p in lo[!(gk %in% big)]) { w <- .lo_why(p$why)
    if (isTRUE(p$no_result)) { rv <- if (bid && isTRUE(p$rev)) " (the reverse direction)" else ""   # Round 136 (A-452)
      out$methods <- c(out$methods, sprintf("The planned analysis of %s%s has no result, because its run failed or was stopped.", lab(p), rv)); out$strobe <- c(out$strobe, sprintf("%s has no result (its run failed or was stopped)", lab(p)))
      out$limitations <- c(out$limitations, sprintf("The planned analysis of %s%s gave no result (its run failed or was stopped), so it is not reported.", lab(p), rv)); next }
    out$methods <- c(out$methods, sprintf("The planned analysis of %s%s was not run because its data could not be prepared: %s.", lab(p), if (bid && isTRUE(p$rev)) " (the reverse direction)" else "", w))
    out$strobe <- c(out$strobe, sprintf("%s not analysed (%s)", lab(p), w))
    out$limitations <- c(out$limitations, if (bid && isTRUE(p$rev)) sprintf("Only one direction could be analysed: the reverse analysis, %s, was left out (%s), so an effect in the reverse direction was not tested with MR; the Steiger test, where reported, gives only indirect evidence on the direction.", lab(p), w)
      else sprintf("The planned analysis of %s was left out (%s), so its result is not reported.", lab(p), w)) }
  if (bid && !ran_rev && !any(vapply(lo, function(p) isTRUE(p$rev), TRUE))) {
    out$methods <- c(out$methods, "The analyses in the reverse direction were not run, so only one direction is reported.")
    out$strobe <- c(out$strobe, "the reverse direction was not analysed")
    out$limitations <- c(out$limitations, "Only one direction was analysed, so an effect in the reverse direction was not tested with MR; the Steiger test, where reported, gives only indirect evidence on the direction.") }
  out
}
build_package <- function(h, items, width_mm = 180, pub = NULL, pairs = NULL, journal = NULL) {
  jp <- journal_preset(journal); cstyle <- jp$style %||% "default"   # Round 119 (I-154): the journal preset, if one was chosen
  if (!is.null(jp) && !is.na(jp$width_mm)) width_mm <- jp$width_mm
  if (!is.null(jp)) { FIG_OPTS$dpi <- max(300L, jp$dpi %|na|% 300L); FIG_OPTS$tiff <- "TIFF" %in% jp$formats; on.exit(rm(list = ls(FIG_OPTS), envir = FIG_OPTS), add = TRUE) }
  pairs <- pairs %||% (ui_state_get(h$con, "pairs") %||% list()); pairs <- Filter(function(p) !is.null(p$folder) && !is.null(pair_results(h$dir, p$folder)), pairs)
  if (!length(pairs)) stop("There are no saved results to put in a package. Run the analysis first.")
  bad <- Filter(function(p) !is.null(tryCatch(pair_payload(h$dir, p$folder)$data_check, error = function(e) NULL)), pairs)   # Round 118 (I-93)
  if (length(bad)) stop(sprintf("The saved data of %s fail the dataset checks, so no package is built. Run %s again with a checked dataset.", paste(vapply(bad, function(p) sprintf("%s -> %s", p$exName %||% "?", p$outName %||% "?"), ""), collapse = "; "), if (length(bad) == 1L) "it" else "them"))
  pairs <- c(Filter(function(p) !isTRUE(p$mv), pairs), Filter(function(p) isTRUE(p$mv), pairs))   # Round 50: univariable pairs first, so text and figures keep their numbering
  ctxs <- lapply(pairs, function(p) if (isTRUE(p$mv)) mv_context(h, p) else pair_context(h, p)); pk <- package_dir(h); lack <- character(); made <- character(); note <- character()
  od_ <- .disp_scope(c(pairs, .left_pairs(h))); on.exit(.DISP$dup <- od_, add = TRUE)   # Round 134 (A-348)
  unf <- .unfinished_pairs(h, pairs); loq <- c(Filter(function(p) !is.null(p$ex) && !is.null(p$out), .left_pairs(h)), unf); nc <- length(ctxs)
  if (length(unf)) note <- c(note, sprintf("%s of the last run ha%s no result, because the run failed or was stopped: %s. The package says so; run %s again to report %s.", if (length(unf) == 1L) "1 pair" else paste(length(unf), "pairs"), if (length(unf) == 1L) "s" else "ve", paste(vapply(unf, function(p) sprintf("%s -> %s", p$exName, p$outName), ""), collapse = "; "), if (length(unf) == 1L) "it" else "them", if (length(unf) == 1L) "it" else "them"))
  ctxs <- .ctx_apart(c(lapply(ctxs, .ctx_display), lapply(loq, function(p) .ctx_display(list(p = p))))); loq <- lapply(utils::tail(ctxs, length(ctxs) - nc), `[[`, "p"); ctxs <- utils::head(ctxs, nc)   # Round 116 (I-10): trait names in the texts, not the Data library labels
  add <- function(f) made <<- c(made, substring(f, nchar(h$dir) + 2L))
  txt <- report_text(ctxs, "")   # Round 119 (I-120): the study name never enters a text
  if (!("strobe" %in% items)) txt$methods <- sub("; a draft STROBE-MR checklist [Skrivankova 2021b], filled from the recorded analysis, is provided for the authors to check and complete.", ", which follows the STROBE-MR statement [Skrivankova 2021b].", txt$methods, fixed = TRUE)   # Round 134 (A-218)
  kind <- tryCatch((ui_state_get(h$con, "plan") %||% list())$kind %||% "", error = function(e) "")   # Round 117 (I-61)
  dag_on <- any(c("figs", "report", "text") %in% items) && length(ctxs) > 0; dsp <- if (dag_on) design_from_ctxs(kind, ctxs) else NULL   # Round 119 (I-133): the study design is Figure 1
  prk <- tryCatch(prior_package(h$dir, ui_state_get(h$con, "pairs") %||% list()), error = function(e) list(lines = character(), sheet = NULL, checked = FALSE)); txt$prior <- prk$lines   # Round 119 (I-146)
  if (!isTRUE(prk$checked) && any(c("report", "text", "tables") %in% items) && !all(vapply(ctxs, function(cx) isTRUE(cx$simulated), TRUE))) note <- c(note, "Earlier studies were not checked, so the package lists none. Press Check earlier studies at Publish (or at step 1) and build again to list them for the Discussion.")
  exl <- tryCatch(exposure_list_read(h$dir), error = function(e) NULL)   # Round 119 (I-137): exposures from a ready list: the list, its version and the ticked IDs
  if (!is.null(exl)) { txt$methods <- c(txt$methods, exposure_list_text(exl)); dir.create(pk, recursive = TRUE, showWarnings = FALSE); if (isTRUE(file.copy(file.path(h$dir, "01_study_plan", "exposure_list.json"), file.path(pk, "exposure_list.json"), overwrite = TRUE))) add(file.path(pk, "exposure_list.json")) }
  if (dag_on) { dtx <- design_text(dsp); dag_m <- dtx$methods; txt$methods <- append(txt$methods, dag_m, after = min(1L, length(txt$methods))); txt$dag_legend <- dtx$legend; txt$legends <- .fig_renumber(txt$legends, 1L) }
  dn <- design_notes(kind, ctxs, lapply(loq, function(p) c(p, list(named = TRUE))))   # Round 134 (A-365): the names the analysed pairs were told apart with
  # Round 119 (I-136, I-148, I-150, I-153): multiple testing, the analysis plan and its deviations, rescaled and observational estimates
  ann <- annot_get(h); mtd <- tryCatch(mt_table(ctxs), error = function(e) NULL); mtt <- if (!is.null(mtd)) mt_text(mtd, !identical(ann$mt$bh, FALSE)) else NULL
  if (!is.null(mtt)) { txt$methods <- c(txt$methods, mtt$methods); txt$results <- c(txt$results, mtt$results); txt$limitations <- setdiff(txt$limitations, "No correction for multiple testing was applied across pairs.") }
  rsf <- Filter(Negate(is.null), lapply(ctxs, function(cx) tryCatch(rescale_facts(cx, ann), error = function(e) NULL))); for (z in rsf) txt$results <- c(txt$results, z$text)
  obf <- Filter(Negate(is.null), lapply(ctxs, function(cx) tryCatch(obs_facts(cx, ann), error = function(e) NULL))); for (z in obf) { txt$results <- c(txt$results, z$text); txt$limitations <- c(txt$limitations, z$limits) }
  palx <- if ("pal" %in% items) Filter(Negate(is.null), lapply(ctxs, function(cx) tryCatch(pal_facts(cx), error = function(e) NULL))) else list()   # Round 119 (I-127F)
  pxf <- Filter(Negate(is.null), lapply(ctxs, function(cx) tryCatch(proxy_facts(cx), error = function(e) NULL)))   # Round 119 (I-116)
  pmx <- Filter(function(z) !is.null(z) && isTRUE(z$grade %in% c("population", "continent")), lapply(ctxs, function(cx) tryCatch(pop_facts(cx), error = function(e) NULL)))   # Round 119 (I-130)
  if (length(pmx)) { txt$limitations <- c(txt$limitations, unique(vapply(pmx, `[[`, "", "text"))); pmr <- vapply(pmx, `[[`, "", "result"); txt$results <- c(txt$results, pmr[nzchar(pmr)]) }
  scf <- if ("screen" %in% items) { sc <- tryCatch(ui_state_get(h$con, "screen") %||% list(), error = function(e) list()); Filter(Negate(is.null), lapply(ctxs, function(cx) tryCatch(screen_facts(cx, screen_state_for(sc, cx$p), Filter(function(x) identical(x$kind, "screen"), .sens_sets(h, cx$p$folder))), error = function(e) NULL))) } else list()   # Round 119 (I-118 P)
  for (i in seq_along(ctxs)) { z <- Filter(function(s) identical(s$settings$pair[1], ctxs[[i]]$p$folder %||% ""), scf); if (length(z) && !is.null(ctxs[[i]]$kept)) ctxs[[i]]$kept$scr <- ctxs[[i]]$kept$id %in% z[[1]]$drop }   # Round 119 (I-118 O): marker in the scatter plot
  if (length(scf)) { txt$methods <- c(txt$methods, vapply(scf, `[[`, "", "methods")); txt$results <- c(txt$results, vapply(scf, `[[`, "", "results")); txt$limitations <- c(txt$limitations, unique(vapply(scf, `[[`, "", "limits"))) }
  gnt <- tryCatch(genes_text(h$dir, ctxs), error = function(e) "")   # Round 119 (I-140)
  if (nzchar(gnt)) txt$methods <- c(txt$methods, gnt)
  if (length(pxf)) txt$results <- c(txt$results, vapply(pxf, `[[`, "", "results"))
  if (length(palx)) { txt$methods <- c(txt$methods, PAL_METHODS_TEXT, if (.pal_compared(palx)) PAL_COMPARE_TEXT, if (pal_nopanel(ctxs)) PAL_NO_PANEL_TEXT, unlist(lapply(palx, `[[`, "methods"))); txt$results <- c(txt$results, unlist(lapply(palx, `[[`, "results"))) }
  prot <- protocol_get(h); dvr <- tryCatch(deviation_rows(h, ctxs, unlist(lapply(ctxs, function(cx) cx$sens_all %||% list()), recursive = FALSE)), error = function(e) NULL)
  if (!is.null(prot)) txt$methods <- c(txt$methods, deviation_text(prot, dvr))
  rhx <- unlist(lapply(ctxs, function(cx) run_history_text(cx, tryCatch(pair_run_history(h$dir, cx$p$folder %||% ""), error = function(e) NULL)))); if (length(rhx)) txt$methods <- c(txt$methods, rhx)   # Round 136 (A-520)
  if (identical(kind, "bidir")) txt$methods <- sub("We performed a two-sample Mendelian randomization (MR) analysis", "We performed a bidirectional two-sample Mendelian randomization (MR) analysis", txt$methods, fixed = TRUE)
  if (length(dn$methods)) txt$methods <- append(txt$methods, dn$methods, after = 1L); if (length(dn$limitations)) txt$limitations <- c(txt$limitations, dn$limitations)
  oc <- tryCatch(overlap_conflicts(h, function(id) { r <- tryCatch(library_recipe(sub("^lib:", "", id)), error = function(e) NULL); t <- if (is.null(r)) "" else dataset_trait(r); if (nzchar(t)) t else sub("^lib:", "", id) }), error = function(e) character())   # Round 118 (I-106)
  if (length(oc)) { txt$limitations <- c(txt$limitations, paste(oc, "The analysis used each answer where it was given; check which is right and run again.")); txt$overlap_conflicts <- oc }
  mtab <- tryCatch(do.call(rbind, lapply(seq_along(ctxs), function(i) { cx <- ctxs[[i]]; if (isTRUE(cx$mv) || !any(c("mode", "smode", "smode_nome", "wmode_nome", "mbe") %in% (cx$ce$method %||% character()))) return(NULL)   # Round 109: item 9
      m <- mode_table(cx$kept, (cx$ce$ci_level %||% 0.95)[1]); if (is.null(m)) NULL else data.frame(pair = i, exposure = cx$p$exName, outcome = cx$p$outName, m, stringsAsFactors = FALSE) })), error = function(e) NULL)
  for (i in seq_along(ctxs)) { z <- .mode_band_txt(ctxs[[i]], if (is.null(mtab)) NULL else mtab[mtab$pair == i, , drop = FALSE]); if (nzchar(z)) txt$results <- c(txt$results, z) }   # Round 136 (A-534)
  if (!is.null(mtab) && nrow(mtab)) txt$methods <- c(txt$methods, "The mode-based estimates were repeated with bandwidth multipliers of 0.25, 0.5 and 1, because they can depend on this choice.")
  pwr <- .power_now(h, c(lapply(ctxs, `[[`, "p"), loq)); if (!is.null(pwr$text)) txt$methods <- c(txt$methods, .power_cited(pwr$text))   # Round 109: the power calculation
  med <- if (any(vapply(pairs, function(p) !is.null(p$med), TRUE))) tryCatch(mediation_run(h, pairs), error = function(e) NULL) else NULL   # Round 57: mediation
  if (!is.null(med)) { sp <- attr(med, "spec"); if (!is.null(sp)) { mid <- stats::setNames(vapply(sp$mediators %||% list(), function(m) as.character(m$id %||% ""), ""), vapply(sp$mediators %||% list(), function(m) as.character(m$label %||% ""), ""))   # Round 118 (I-108): trait names, as for the pairs
    sp$x_label <- .disp_id(sp$x_id %||% "", sp$x_label); sp$y_label <- .disp_id(sp$y_id %||% "", sp$y_label); attr(med, "spec") <- sp
    if ("mediator" %in% names(med)) med$mediator <- vapply(med$mediator, function(m) if (m %in% c("(none)", "(all together)")) m else .disp_id(if (m %in% names(mid)) mid[[m]] else "", m), "", USE.NAMES = FALSE) } }
  if (!is.null(med)) med <- .med_names(med)   # Round 122 (I-448)
  if (!is.null(med)) { txt$methods <- c(txt$methods, MEDIATION_METHODS_TEXT, "The steps of the mediation analysis estimate parts of one effect and are not separate hypotheses, so no correction for multiple testing was applied to them."); txt$results <- c(txt$results, mediation_results_text(med, attr(med, "spec"))); txt$limitations <- c(setdiff(txt$limitations, "No correction for multiple testing was applied across pairs."), MEDIATION_LIMITS_TEXT, .med_overlap_note(ctxs)); txt$methods <- c(txt$methods, .med_sets_note(ctxs, attr(med, "spec"))) }   # Round 116 (I-31)   # Round 98: the steps of one mediation analysis are not separate tests
  bcm <- if (exists("bidir_cml_run") && any(vapply(pairs, function(p) isTRUE(p$rev), TRUE)) && requireNamespace("BiDirectCausal", quietly = TRUE)) tryCatch(bidir_cml_run(h, pairs, reuse = TRUE, max_s = BIDIR_CML_AUTO_S), error = function(e) list()) else list()
  bcw <- names(Filter(function(x) !is.data.frame(x) && !is.null(x$wait), bcm)); bcm <- Filter(is.data.frame, bcm)   # Round 146 (A-733): a long joint fit is not started by a package
  if (length(bcw)) note <- c(note, sprintf("MR-cML in both directions was not calculated for %s, because it takes long with these instruments; the report does not mention it. To include it, press Calculate beside the two directions on Results and build the package again.", paste(vapply(bcw, function(k) { q <- Filter(function(p) identical(p$folder, k), pairs)[[1]]; paste(q$exName %||% q$ex, "and", q$outName %||% q$out) }, ""), collapse = "; ")))
  for (k in names(bcm)) { q <- Filter(function(p) identical(p$folder, k), pairs); if (length(q)) attr(bcm[[k]], "labels") <- c(x = .disp_id(q[[1]]$ex, q[[1]]$exName), y = .disp_id(q[[1]]$out, q[[1]]$outName)) }   # Round 122 (I-461): trait names, as everywhere else
    # Round 63; Round 95: the saved result is reused
  if (any(vapply(pairs, function(p) isTRUE(p$rev), TRUE))) txt$methods <- c(txt$methods, "The study was bidirectional: each pair was also analysed in the reverse direction as a separate two-sample MR, with the instruments of the outcome trait and their effects looked up in the exposure trait.")   # Round 95
  if (length(bcm)) { txt$methods <- c(txt$methods, BIDIR_CML_METHODS_TEXT); txt$results <- c(txt$results, unlist(lapply(bcm, bidir_cml_text))) }
  lds <- if (exists("ldsc_pair_read")) Filter(Negate(is.null), lapply(Filter(function(p) !isTRUE(p$mv) && !is.null(p$folder), pairs), function(p) tryCatch(ldsc_pair_read(h, p), error = function(e) NULL))) else list()   # Round 64
  if (length(lds)) { txt$methods <- c(txt$methods, LDSC_METHODS_TEXT, .prep_notes(h, pairs, "ldsc")); txt$results <- c(txt$results, unlist(lapply(lds, ldsc_text))) }
  lhc <- if (exists("lhcmr_pair_read")) Filter(Negate(is.null), lapply(Filter(function(p) !isTRUE(p$mv) && !is.null(p$folder), pairs), function(p) tryCatch(lhcmr_pair_read(h, p), error = function(e) NULL))) else list()   # Round 65
  if (length(lhc)) { txt$methods <- c(txt$methods, LHCMR_METHODS_TEXT, .prep_notes(h, pairs, "lhcmr")); txt$results <- c(txt$results, unlist(lapply(lhc, lhcmr_text))) }
  bj <- c(if (length(bcm)) "bidirectional MR-cML", if (length(lhc)) "LHC-MR")   # Round 134 (A-091)
  if (length(bj)) { txt$limitations[txt$limitations == BIDIR_LIMITS_TEXT] <- bidir_limits_text(bj)
    txt$limitations <- sub("by estimating each pair in both directions (reverse MR).", sprintf("by estimating each pair in both directions (reverse MR) and by %s.", .and_join(bj)), txt$limitations, fixed = TRUE) }
  mlp <- if (exists("mrlap_pair_read")) Filter(Negate(is.null), lapply(Filter(function(p) !isTRUE(p$mv) && !is.null(p$folder), pairs), function(p) tryCatch(mrlap_pair_read(h, p), error = function(e) NULL))) else list()   # Round 68
  if (length(mlp)) { txt$methods <- c(txt$methods, MRLAP_METHODS_TEXT, .prep_notes(h, pairs, "mrlap")); txt$results <- c(txt$results, unlist(lapply(mlp, mrlap_text))) }
  aps <- if (exists("mrapss_pair_read")) Filter(Negate(is.null), lapply(Filter(function(p) !isTRUE(p$mv) && !is.null(p$folder), pairs), function(p) tryCatch(mrapss_pair_read(h, p), error = function(e) NULL))) else list()   # Round 69
  if (length(aps)) { txt$methods <- c(txt$methods, MRAPSS_METHODS_TEXT, .prep_notes(h, pairs, "mrapss")); txt$results <- c(txt$results, unlist(lapply(aps, mrapss_text))) }
  cau <- if (exists("cause_pair_read")) Filter(Negate(is.null), lapply(Filter(function(p) !isTRUE(p$mv) && !is.null(p$folder), pairs), function(p) tryCatch(cause_pair_read(h, p), error = function(e) NULL))) else list()   # Round 70
  if (length(cau)) { txt$methods <- c(txt$methods, CAUSE_METHODS_TEXT, .prep_notes(h, pairs, "cause")); txt$results <- c(txt$results, unlist(lapply(cau, cause_text))); txt$limitations <- c(txt$limitations, unlist(lapply(cau, cause_ties_text))) }
  txt$methods <- gsub("of which 1 were absent", "of which 1 was absent", txt$methods, fixed = TRUE)   # Round 100: grammar
  # Round 100, Round 134 (A-106): the overlap limitation names the methods across pairs that allow for overlap (the old replacement looked for words that had changed)
  adj <- c(if (length(mlp)) "MRlap", if (length(aps)) "MR-APSS", if (length(cau)) "CAUSE", if (length(lhc)) "LHC-MR"); if (length(adj)) txt$limitations <- overlap_across_text(txt$limitations, adj)
  # Round 81: the LD reference of every genome-wide method that gave a result; non-European panels and the analyst's accepted choices for Mixed data
  if (exists("ldref_read")) {
    one <- Filter(function(p) !isTRUE(p$mv) && !is.null(p$folder), pairs); recs <- list()
    for (m in c("ldsc", "mrlap", "mrapss", "cause")) for (p in one) { rd <- get0(paste0(m, "_pair_read")); if (is.null(rd) || is.null(tryCatch(rd(h, p), error = function(e) NULL))) next
      r <- tryCatch(ldref_read(h, p, m), error = function(e) NULL); if (!is.null(r)) recs[[length(recs) + 1L]] <- c(r, list(labels = c(p$exName, p$outName))) }
    for (m in c("cause", "mrapss")) { pp <- unique(unlist(lapply(Filter(function(r) identical(r$method, m), recs), `[[`, "pop")))
      if (length(pp) && !identical(pp, "EUR")) { hit <- which(txt$methods == get(if (m == "cause") "CAUSE_METHODS_TEXT" else "MRAPSS_METHODS_TEXT"))
        if (length(hit)) txt$methods[hit] <- sub("the 1000 Genomes European panel", sprintf("the 1000 Genomes %s panel%s", paste(LDREF_POP_NAMES[pp], collapse = " or "), if (length(pp) > 1) ", as recorded for each pair in its LD reference file (04_across_pairs)" else ""), txt$methods[hit], fixed = TRUE) } }
    txt$limitations <- c(txt$limitations, ldref_limitations(recs))   # Round 101: one sentence per pair and panel choice
  }
  txt <- .pfix(txt)   # Round 91: "P = < 1e-300" reads "P < 1e-300"
  vsum <- tryCatch(study_validate(h), error = function(e) NULL)   # Round 116 (I-23): the validation of the datasets and the study, rerun now
  grids <- Filter(Negate(is.null), lapply(ctxs, function(cx) tryCatch({ if (isTRUE(cx$p$mv) || is.null(cx$p$folder)) NULL else { gr <- grid_read(h, cx$p); if (is.null(gr$selection)) NULL else {   # Round 119 (I-147): robustness grids of the pairs
    op <- grid_options(h, cx$p); g <- grid_combos(op, gr$selection); tb <- grid_table(h, cx$p, g); if (!any(tb$status == "ok")) NULL else {
      varied <- names(GRID_DIMS)[vapply(names(GRID_DIMS), function(k) length(unique(tb[[GRID_DIMS[[k]]]])) > 1, TRUE)]; s <- grid_summary(tb, SIG_LEVEL)
      list(cx = cx, tb = tb, s = s, varied = varied, text = grid_text(s, cx$p$exName, cx$p$outName, unname(unlist(GRID_DIMS[varied])), alpha = SIG_LEVEL, binary = identical(cx$ce$scale[1], "log_or"))) } } } }, error = function(e) { note <<- c(note, sprintf("The robustness grid of %s -> %s was left out: %s", cx$p$exName, cx$p$outName, conditionMessage(e))); NULL })))
  for (gd in grids) { txt$methods <- c(txt$methods, sprintf("As a sensitivity analysis, the IVW analysis of %s -> %s was repeated over %d combinations of instrument-selection choices (%s; a robustness grid, or multiverse analysis), each with its own data and R script%s; the main analysis is the one specified beforehand.",
      gd$cx$p$exName, gd$cx$p$outName, gd$s$ok, paste(vapply(gd$varied, function(k) sprintf("%s: %s", GRID_DIMS[[k]], paste(unique(gd$tb[[GRID_DIMS[[k]]]]), collapse = ", ")), ""), collapse = "; "), if (gd$s$n > gd$s$ok) sprintf(" (%d further combination%s of the selection %s)", gd$s$n - gd$s$ok, if (gd$s$n - gd$s$ok == 1L) "" else "s", if (gd$s$n - gd$s$ok == 1L) "did not finish or was not run" else "did not finish or were not run") else ""))
    txt$results <- c(txt$results, gd$text$results); txt$limitations <- c(txt$limitations, gd$text$limitations) }
  rvc <- tryCatch(reviewer_checks(ctxs, txt, vsum, pwr, if (!is.null(mtd) && nrow(mtd) > 1) (if (!identical(ann$mt$bh, FALSE)) "Bonferroni and Benjamini-Hochberg" else "Bonferroni") else "none", tests = if (!is.null(mtd) && nrow(mtd)) nrow(mtd)), error = function(e) NULL)   # Round 119 (I-139); Round 122 (I-467): every primary test, also those of a multivariable model
  txt$review <- if (!is.null(rvc) && nrow(rvc)) c(sprintf("MR Studio checked the points reviewers of MR studies often raise, by fixed rules: %d for review, %d not run, %d without concern. Each line gives the status, the numbers and a sentence to adapt in a reply; the full list is in the Reviewer self-check sheet.", sum(rvc$status == "REVIEW"), sum(rvc$status == "NOT RUN"), sum(rvc$status == "OK")),
    sprintf("%s (%s) [%s]: %s. %s", rvc$check, rvc$pair, rvc$status, rvc$numbers, rvc$reply)) else character()
  plain_err <- NULL; txt$plain <- tryCatch(plain_summary(ctxs, rvc, sum(!vapply(ctxs, function(cx) isTRUE(cx$p$mv) || !is.null(cx$p$med), TRUE)) + any(vapply(ctxs, function(cx) !is.null(cx$p$med), TRUE)), med), error = function(e) { plain_err <<- conditionMessage(e); character() })   # Round 119 (I-155)
  if (!is.null(plain_err) && any(c("report", "text") %in% items)) note <- c(note, paste("The plain-language summary could not be written:", plain_err))
  if (is.null(plain_err) && !length(txt$plain) && length(ctxs) && any(c("report", "text") %in% items)) note <- c(note, "No plain-language summary or graphical abstract was written: they cover single-exposure pairs with an IVW estimate, and this study has none.")
  if (is.data.frame(vsum) && nrow(vsum)) { rv <- vsum[vsum$level == "REVIEW", , drop = FALSE]
    if (nrow(rv)) txt$limitations <- c(txt$limitations, sprintf("Data checks before the analysis flagged %d point%s for review: %s.", nrow(rv), if (nrow(rv) == 1) "" else "s",
      .val_points(rv, ctxs))) }
  used <- unique(c("hemani2018", "burgess2023", "skrivankova2021", if (length(bcm)) "xue2022", if (length(lds)) c("bulik2015a", "bulik2015b", "grotzinger2019"), if (length(lhc)) "darrous2021", if (length(mlp)) "mounier2023", if (length(aps)) "hu2022", if (length(cau)) "morrison2020", if (!is.null(med)) c("carter2021", "carter2019", "sanderson2019", "burgess2017"), unlist(METHOD_REFS[unlist(lapply(ctxs, function(x) x$methods))]), if (steiger_any_binary(ctxs)) "lee2012", if (any(vapply(ctxs, function(cx) any(c("egger", "radegger", "egger_simex") %in% cx$methods) && isTRUE(simex_i2gx(cx) < SIMEX_I2GX) && isTRUE(cx$overlap$answer %in% c("some", "unknown")), TRUE))) "burgess2016ov", if (length(.ctx_bin_x(ctxs))) "burgess2018", if (any(vapply(ctxs, function(cx) !is.null(cx$ledger$clump), TRUE))) c("chang2015", "kgp2015")))
  used <- unique(c(used, .raps_refs(ctxs), .power_refs(txt$methods)))   # Round 136 (A-478, A-527)
  used <- c(used, .gwas_refs(ctxs))   # Round 116 (I-13): the GWAS each OpenGWAS dataset comes from
  used <- unique(c(used, if (!is.null(mtt) && !identical(ann$mt$bh, FALSE)) "benjamini1995", if (length(scf) && any(vapply(scf, function(z) isTRUE(z$filters), TRUE))) c("sutton2026", "darrous2024", "shim2015", "hemani2017"), if (length(pmx)) "li2026"))   # Round 119 (I-136, I-131, I-130)
  if (length(tryCatch(scale_used(ctxs), error = function(e) list()))) used <- unique(c(used, "lloydjones2018"))   # Round 119 (I-293): the conversion from the 0/1 scale is cited, so its reference is listed
  for (z in c("methods", "results", "limitations")) txt[[z]] <- .ms_clean(txt[[z]])   # Round 136 (A-560)
  figs <- list(); dagf <- character(); gaf <- character(); wmm <- as.numeric(width_mm); wmm <- if (is.finite(wmm)) min(max(wmm, FIG_MM[["min"]]), FIG_MM[["max"]]) else 180
  if (any(c("figs", "report", "text") %in% items)) {
    .say("Drawing the figures: forest and scatter plots of every pair, at the column width you chose", "Figures are written as PDF, SVG and PNG, so they can go straight into a manuscript.")
    dir.create(file.path(pk, "figures"), showWarnings = FALSE)
    for (ns in FIG_NAMESPACES) suppressWarnings(requireNamespace(ns, quietly = TRUE))   # Round 109: the same loaded packages for every figure, whatever ran before
    fig_warmup()
    dagf <- if (dag_on) tryCatch(fig_write_spec(file.path(pk, "figures", "study_design"), design_fig(dsp), .diagram_mm(wmm)), error = function(e) { note <<- c(note, paste("The study design figure was not drawn:", conditionMessage(e))); character() }) else character()   # Round 119 (I-133)
    for (f in dagf) add(f)
    gaf <- if (length(txt$plain)) tryCatch({ g <- graphical_abstract_fig(ctxs, rvc, if (dag_on) dsp else NULL, med = med); if (is.null(g)) character() else fig_write_spec(file.path(pk, "figures", "graphical_abstract"), g, .diagram_mm(wmm)) }, error = function(e) { note <<- c(note, paste("The graphical abstract was not drawn:", conditionMessage(e))); character() }) else character()   # Round 119 (I-155)
    for (f in gaf) add(f)
    if (dag_on && !length(dagf)) { dag_on <- FALSE; txt$methods <- txt$methods[txt$methods != dag_m]; txt$dag_legend <- NULL; txt$legends <- .fig_renumber(txt$legends, -1L) }   # Round 119 (I-133): no diagram drawn, so no Figure 1 is cited and the numbering goes back
    FIG_REC$on <- TRUE; FIG_REC$items <- list()   # Round 109: record the figures for the figures script of each pair
    for (i in seq_along(ctxs)) { cx <- ctxs[[i]]; ce <- cx$ce; if (!nrow(ce)) next; tag <- sprintf("P%d", i)
      est <- if (ce$scale[1] == "log_or") transform(ce, label = .short[method], col = .MCOL[method], estimate = exp(estimate), ci_lower = exp(ci_lower), ci_upper = exp(ci_upper), unit = .fig_unit(cx, TRUE), ratio = TRUE) else transform(ce, label = .short[method], col = .MCOL[method], unit = .fig_unit(cx, FALSE), ratio = FALSE)   # Round 109: OR for a binary outcome
      if (isTRUE(cx$mv)) {   # Round 50: one forest of direct effects, grouped by exposure; no scatter or variant-level plots
        est$label <- paste0(ce$exposure_label, " (", vapply(ce$exposure_id, .ex_unit, ""), "): ", .short_mv(ce$method)); est$col <- "#2b3fc7"   # Round 118 (I-108): each exposure with its unit
        est$unit <- if (isTRUE(est$ratio[1])) sprintf("odds ratio of %s per unit of each exposure, as labelled (log scale)", cx$p$outName) else sprintf("%s per unit of each exposure, as labelled", .out_units(cx$p$out, cx$p$outName)); est <- est[order(match(est$exposure_label, unique(est$exposure_label))), , drop = FALSE]
        fh <- .forest_mm(est, wmm); ff <- .fig_write(file.path(pk, "figures", paste0(tag, "_mvmr_forest")), wmm, fh, function() .draw_forest(est))
        figs[[i]] <- list(forest = ff, fh = fh); for (f in ff) add(f)
        xf <- tryCatch(mv_extra_figures(cx, pk, tag, wmm, (ce$ci_level %||% 0.95)[1]), error = function(e) structure(list(), failed = list(list(key = "all", msg = conditionMessage(e))))); note <- c(note, .fig_fail_note(cx, attr(xf, "failed"))); figs[[i]]$xtra <- xf; for (x in xf) for (f in x$files) add(f)   # Round 110: item 12
        next }
      fh <- .forest_mm(est, wmm); ff <- .fig_write(file.path(pk, "figures", paste0(tag, "_forest")), wmm, fh, function() .draw_forest(est))
      ceS <- ce[ce$method %in% .scatter_show(ce$method), , drop = FALSE]   # the radial Egger intercept is on a weighted scale, so it cannot be drawn as a line on this plot
      ln <- lapply(seq_len(nrow(ceS)), function(j) { m <- ceS$method[j]; list(name = .short[[m]], col = .MCOL[[m]], lty = if (m == "ivw_mre") 1 else if (m == "egger") 2 else c(3, 4, 5, 6)[(sum(!(ceS$method[seq_len(j)] %in% c("ivw_mre", "egger"))) - 1L) %% 4L + 1L], a = .line_intercept(cx, m), b = ceS$estimate[j]) }); ln <- Filter(function(l) is.finite(l$a) && is.finite(l$b), ln); ln <- .scatter_overlap(ln, c(max(abs(cx$kept$bx)), diff(range(c(cx$kept$by * sign(cx$kept$bx) - 1.96 * cx$kept$sy, cx$kept$by * sign(cx$kept$bx) + 1.96 * cx$kept$sy, 0)))))
      ax_ <- .fig_axis(cx, "x"); ay_ <- .fig_axis(cx, "y")   # Round 146 (A-743): fixed here, because the redraw script has no Data library to read the units from
      sh <- .scatter_mm(cx$kept, ln, ax_, ay_, wmm); sf <- .fig_write(file.path(pk, "figures", paste0(tag, "_scatter")), wmm, sh, function() .draw_scatter(cx$kept, ln, ax_, ay_))
      figs[[i]] <- list(forest = ff, scatter = sf, fh = fh, sh = sh); for (f in c(ff, sf)) add(f)
      xf <- tryCatch(extra_figures(cx, pk, tag, wmm, (ce$ci_level %||% 0.95)[1]), error = function(e) structure(list(), failed = list(list(key = "all", msg = conditionMessage(e))))); note <- c(note, .fig_fail_note(cx, attr(xf, "failed"))); figs[[i]]$xtra <- xf; for (x in xf) for (f in x$files) add(f)   # Round 109
      lf <- loo_facts(cx); iv <- ce[ce$method == "ivw_mre", , drop = FALSE]   # Round 39: supplementary leave-one-out and funnel plots
      if (!is.null(lf) && nrow(iv)) {
        z <- stats::qnorm(1 - (1 - iv$ci_level[1]) / 2); full <- list(b = iv$estimate[1], lo = iv$ci_lower[1], hi = iv$ci_upper[1])
        lh <- .loo_mm(nrow(.loo_rows(lf, full$b)) + 1L, est$unit[1], wmm)
        lo <- .fig_write(file.path(pk, "figures", paste0(tag, "_leave_one_out")), wmm, lh, function() .draw_loo(structure(lf, pal = cx$vars$id[cx$vars$pal %in% TRUE]), full, z, est$unit[1], ratio = isTRUE(est$ratio[1])))
        fl <- lapply(intersect(c("ivw_mre", "egger"), ce$method), function(m) list(name = .short[[m]], col = .MCOL[[m]], lty = if (m == "ivw_mre") 1 else 2, b = ce$estimate[ce$method == m][1]))
        fu <- .fig_write(file.path(pk, "figures", paste0(tag, "_funnel")), wmm, .funnel_mm(wmm), function() .draw_funnel(lf, fl, cx$vars$id[cx$vars$pal %in% TRUE], identical(as.character(ce$scale)[1], "log_or")))
        figs[[i]]$loo <- lo; figs[[i]]$funnel <- fu; figs[[i]]$lh <- lh; for (f in c(lo, fu)) add(f)
        if (any(c("radial", "radegger") %in% ce$method) && is.null(cx$outl) && exists("draw_outlier_radial")) { rd <- .fig_write(file.path(pk, "figures", paste0(tag, "_radial")), wmm, outlier_radial_mm(wmm), function() draw_outlier_radial(cx$pay, NULL, est$unit[1])); figs[[i]]$rad <- rd; for (f in rd) add(f) }   # Round 96
      }
      ol <- cx$outl   # Round 44: outlier comparison and agreement figures (FR-98)
      if (!is.null(ol) && exists("draw_outlier_comparison")) {
        oh <- outlier_comparison_h(ol, wmm)   # Round 134 (A-090)
        oc <- .fig_write(file.path(pk, "figures", paste0(tag, "_outlier_comparison")), wmm, oh, function() draw_outlier_comparison(ol, est$unit[1], isTRUE(est$ratio[1])))
        ag <- outlier_agreement(ol); ah <- if (is.null(ag)) 0 else max(45, round(30 + 4.2 * nrow(ag$m)), ceiling(37 + 3.2 * nrow(ag$m)))
        oa <- if (is.null(ag)) character() else .fig_write(file.path(pk, "figures", paste0(tag, "_outlier_agreement")), min(wmm, 120), ah, function() draw_outlier_agreement(ag))
        rr <- .fig_write(file.path(pk, "figures", paste0(tag, "_outlier_radial")), wmm, outlier_radial_mm(wmm), function() draw_outlier_radial(cx$pay, ol, est$unit[1]))   # Round 47
        lb <- loo_facts(cx); la <- if (outlier_has_loo(cx)) loo_facts(list(pay = ol$chosen_pay)) else NULL
        ob <- if (!is.null(la)) .fig_write(file.path(pk, "figures", paste0(tag, "_outlier_leave_one_out")), wmm, max(55, .loo_mm(2L, est$unit[1], wmm) + 25), function() draw_outlier_loo(lb, la, ce$estimate[ce$method == "ivw_mre"][1], ol$chosen_ivw$estimate[1], est$unit[1], isTRUE(est$ratio[1]))) else character()
        figs[[i]]$oc <- oc; figs[[i]]$oa <- oa; figs[[i]]$oh <- oh; figs[[i]]$ah <- ah; figs[[i]]$or <- rr; figs[[i]]$ol <- ob; figs[[i]]$olh <- max(55, .loo_mm(2L, est$unit[1], wmm) + 25); for (f in c(oc, oa, rr, ob)) add(f)
      } }
    i1 <- which(!vapply(figs, is.null, TRUE))[1]   # Round 119 (I-136, I-153): study-level figures follow the first pair's supplementary figures
    if (length(i1) && !is.na(i1)) { sx <- list()
      if (!is.null(mtd) && nrow(mtd) > 2) { vf <- .fig_write(file.path(pk, "figures", "study_volcano"), wmm, volcano_mm(wmm), function() draw_volcano(mtd))
        if (length(vf)) { sx[[length(sx) + 1L]] <- list(key = "study_volcano", files = vf, caption = sprintf("Volcano plot of the %d primary tests: IVW estimate against -log10(P). The dashed line is the Bonferroni threshold (0.05 / %d), the dotted line P = 0.05; tests below the Bonferroni threshold are orange and named where there is room, the smallest P values first; the supplement workbook (sheet Multiple testing) lists all tests.", nrow(mtd), nrow(mtd)), h = volcano_mm(wmm)); for (f in vf) add(f) } }
      for (z in palx) if (NROW(z$rows) > 1) { pf <- .fig_write(file.path(pk, "figures", paste0("palindromic_", gsub("[^A-Za-z0-9]", "_", z$folder))), wmm, max(40, 18 + 9 * nrow(z$rows)), function() draw_pal_forest(z$rows))
        if (length(pf)) { sx[[length(sx) + 1L]] <- list(key = paste0("pal_", z$folder), files = pf, caption = sprintf("IVW estimate of %s on %s with the palindromic variants handled in different ways: primary (%s) and each sensitivity set, with %s confidence intervals and the number of variants used.", z$ex, z$out, z$primary, "95%"), h = max(40, 18 + 9 * nrow(z$rows))); for (f in pf) add(f) } }
      for (gd in grids) { glv <- (gd$cx$ce$ci_level %||% 0.95)[1]; gf <- grid_figure(gd$tb, gd$varied, glv, identical(gd$cx$ce$scale[1], "log_or")); gw <- if (!is.null(gf)) fig_write_spec(file.path(pk, "figures", paste0("robustness_grid_", gsub("[^A-Za-z0-9]", "_", gd$cx$p$folder))), gf, .diagram_mm(wmm)) else character()   # Round 119 (I-147)
        if (length(gw)) { sx[[length(sx) + 1L]] <- list(key = paste0("grid_", gd$cx$p$folder), files = gw, h = fig_mm(gf)[["h"]], caption = sprintf("Robustness grid (specification curve) of %s on %s: the IVW estimate and its %s confidence interval for each of the %d combinations of instrument-selection choices that finished, sorted by the estimate; the main analysis is in red. Below, the choices used by each combination.", disp_name(gd$cx$p$exName), disp_name(gd$cx$p$outName), .pct(glv), gd$s$ok)); for (f in gw) add(f) } }
      gn_ <- tryCatch(genes_cached(h$dir), error = function(e) list())   # Round 119 (I-134, I-135): SNP flow and instrument Manhattan of every pair, from the figure-spec writer
      for (cx in ctxs) { if (isTRUE(cx$simulated)) next; fo <- gsub("[^A-Za-z0-9]", "_", cx$p$folder %||% "pair"); fl <- tryCatch(snp_flow(cx$ledger, nrow(cx$kept), og = cx$src_x$og$params, labels = cx$labels), error = function(e) { note <<- c(note, sprintf("The flow of the variants of %s -> %s was not drawn: %s", cx$p$exName, cx$p$outName, conditionMessage(e))); NULL })   # Round 143 (I-551): never left out without a word
        if (!is.null(fl)) { ff <- fig_write_spec(file.path(pk, "figures", paste0("snp_flow_", fo)), flow_fig(fl), .diagram_mm(wmm)); if (length(ff)) sx[[length(sx) + 1L]] <- list(key = paste0("flow_", fo), files = ff, w = fig_mm(flow_fig(fl))[["w"]], h = fig_mm(flow_fig(fl))[["h"]],
          caption = sprintf("Flow of the genetic variants from %s to the instruments used for %s -> %s, with the number removed and the reason at each step (STROBE-MR item 10a). The primary analysis keeps every final instrument; variants removed for sensitivity analyses are listed with those analyses.%s", disp_name(cx$p$exName), disp_name(cx$p$exName), disp_name(cx$p$outName), if (isFALSE(fl$ok)) " The counts recorded do not add up to the final instruments; see the SNP flow sheet." else "")); for (f in ff) add(f) }
        # Round 143 (I-551): the map shows one exposure, so a pair with several exposures has none; any other reason is a note of the package
        md <- if (isTRUE(cx$p$mv) || !is.null(cx$p$med)) NULL else tryCatch(manhattan_data(cx$pay$variants %||% list(), cx$ledger$pos, gn_), error = function(e) { note <<- c(note, sprintf("The map of the instruments of %s -> %s was not drawn: %s", cx$p$exName, cx$p$outName, conditionMessage(e))); NULL })
        if (!is.null(md) && nrow(md)) { b <- tryCatch(ds_identity(as.character(unlist(cx$p$ex))[1])$build %||% "GRCh37", error = function(e) "GRCh37"); b <- if (isTRUE(grepl("38", b))) "GRCh38" else "GRCh37"; mf <- manhattan_fig(md, b, cx$ledger$threshold %||% 5e-8)
          mw <- fig_write_spec(file.path(pk, "figures", paste0("instrument_map_", fo)), mf, .diagram_mm(wmm)); if (length(mw)) sx[[length(sx) + 1L]] <- list(key = paste0("manh_", fo), files = mw, h = fig_mm(mf)[["h"]],
            caption = sprintf("Instruments of %s by chromosome position (%s) and exposure P-value (-log10), chromosomes in alternating blues. Filled points were used for %s; open grey points were removed before the analysis. The red dashed line is the genome-wide threshold (P = 5e-8)%s.%s%s", disp_name(cx$p$exName), b, disp_name(cx$p$outName), if (abs(log10(cx$ledger$threshold %||% 5e-8) - log10(5e-8)) > 1e-6 && as.numeric(cx$ledger$threshold) < 1) sprintf("; the grey dashed line is the instrument threshold (P < %s)", format(cx$ledger$threshold)) else "",
              if (any(nzchar(md$gene))) " Italic labels give the nearest gene of each instrument (Ensembl VEP), strongest first where space allows: black kept, red removed." else "",
              if (any(md$p <= 1.01e-200)) " Points at 200 or above have P values at or below the smallest value the source stores (1e-200)." else "")); for (f in mw) add(f) } }
      for (z in obf) { of <- .fig_write(file.path(pk, "figures", paste0("obs_compare_", gsub("[^A-Za-z0-9]", "_", z$row$pair))), wmm, 46, function() draw_obs_compare(z))
        if (length(of)) { sx[[length(sx) + 1L]] <- list(key = paste0("obs_", z$row$pair), files = of, caption = sprintf("MR and observational estimates of %s on %s%s. Observational: %s.", z$row$exposure, z$row$outcome, if (z$same) "" else " (different scales; compare direction only)", z$row$obs_source), h = 46); for (f in of) add(f) } }
      figs[[i1]]$xtra <- c(figs[[i1]]$xtra %||% list(), sx) }
    fk <- unique(unlist(lapply(figs, function(f) vapply(f$xtra %||% list(), function(x) as.character(x$key %||% ""), ""))))   # Round 118 (I-83, I-108): the figure packages and layouts are named and cited
    fs <- figure_software_text(fk); if (nzchar(fs$text)) { txt$methods <- c(txt$methods, fs$text); used <- unique(c(used, fs$refs)) }
    figs <- number_extra_figures(figs, txt$supp_next %||% 1L)   # Round 118 (I-81): every figure has a number, in the order of the report
    FIG_REC$on <- FALSE; for (i in seq_along(ctxs)) if (!is.null(figs[[i]])) tryCatch({ ks <- attr(write_figures_script(h, ctxs[[i]], i, wmm, FIG_REC$items, vapply(figs[[i]]$xtra %||% list(), `[[`, "", "key")), "kept"); if (!is.null(ks)) note <<- c(note, sprintf("The figure files of %s (05_figures) had changed since they were saved; the earlier ones are kept in %s.", ctxs[[i]]$p$folder, ks)) }, error = function(e) note <<- c(note, paste("The figures script could not be written:", conditionMessage(e))))   # Round 109
    if (!is.null(med)) { md <- mediation_forest_df(med); if (nrow(md)) {   # Round 98: the mediation estimates as a figure
      lg <- txt$legends; length(lg) <- 2L * length(ctxs); lg[is.na(lg)] <- ""; k <- length(ctxs) + 1L; fh <- .forest_mm(md, wmm)
      mf <- .fig_write(file.path(pk, "figures", "mediation_forest"), wmm, fh, function() .draw_forest(md)); figs[[k]] <- list(forest = mf, fh = fh); for (f in mf) add(f)
      tryCatch(write_mediation_figure_script(h, md, wmm, fh), error = function(e) note <<- c(note, paste("The mediation figure script could not be written:", conditionMessage(e))))   # Round 118 (I-108)
      txt$legends <- c(lg, mediation_legend(attr(med, "spec"), sum(grepl("^Figure [0-9]+\\.", lg)) + 1L + as.integer(dag_on), md), "") } }
    if (!length(Filter(Negate(is.null), figs))) note <- c(note, "No figures could be drawn on this computer.")
    if (!isTRUE(unname(capabilities("cairo")))) note <- c(note, "SVG and PNG figures need the cairo graphics library, which this R does not have. The PDF figures were written.")
  }
  if ("scripts" %in% items) { dst <- file.path(pk, "scripts_and_tables"); dir.create(dst); for (d in list.dirs(file.path(h$dir, "03_pairs"), recursive = FALSE)) { file.copy(d, dst, recursive = TRUE); lack <- c(lack, .pkg_copied(d, dst)) }; for (d in file.path(h$dir, c("04_across_pairs", "05_grid"))) if (dir.exists(d)) { file.copy(d, dst, recursive = TRUE); lack <- c(lack, .pkg_copied(d, dst)) }; .rm_empty_dirs(dst); .scrub_dir(dst, h$dir); add(dst) }   # Round 96: every pair folder, as in the capsule (outlier reruns too)
  if ("tables" %in% items) {
    .say("Building the supplement workbook: estimates, settings and the instruments of every pair", "A supplement with every instrument and setting lets reviewers check the analysis.")
    est <- do.call(rbind, lapply(seq_along(ctxs), function(i) { e <- ctxs[[i]]$est; data.frame(pair = i, exposure = ctxs[[i]]$p$exName, outcome = ctxs[[i]]$p$outName, exposure_dataset = .ds_ids(ctxs[[i]]$p$ex), outcome_dataset = .ds_ids(ctxs[[i]]$out_id %||% ctxs[[i]]$p$out), e, check.names = FALSE, stringsAsFactors = FALSE) }))
    if (nrow(est) && "method" %in% names(est)) { mid <- as.character(est$method); est$method <- vapply(mid, .wb_method, "", USE.NAMES = FALSE); est <- data.frame(est[, seq_len(match("method", names(est))), drop = FALSE], method_id = mid, est[, -seq_len(match("method", names(est))), drop = FALSE], check.names = FALSE, stringsAsFactors = FALSE) }   # Round 118 (I-108): the method by name, its id beside it
    if (nrow(est) && "scale" %in% names(est)) { r <- est$scale %in% "log_or" & est$estimand %in% c("causal_effect", "direct_effect", "indirect_effect", "total_effect", "reverse_effect")   # Round 109: binary outcome as OR (95% CI) beside the log OR
      est$or <- ifelse(r, exp(est$estimate), NA_real_); est$or_ci_lower <- ifelse(r, exp(est$ci_lower), NA_real_); est$or_ci_upper <- ifelse(r, exp(est$ci_upper), NA_real_)
      est$se_of_log_or <- ifelse(r, est$se, NA_real_) }   # Round 119 (I-335): the SE of the log OR next to the OR
    dgs <- do.call(rbind, lapply(seq_along(ctxs), function(i) { d <- Filter(function(x) !identical(x$method, "loo"), ctxs[[i]]$pay$diagnostics %||% list()); if (!length(d)) return(NULL)   # Round 103: every method's diagnostics in one sheet
      f <- function(k, num = TRUE) vapply(d, function(x) { v <- x[[k]]; if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1]]) }, ""); nu <- function(x) suppressWarnings(as.numeric(x))
      data.frame(pair = i, method = vapply(d, function(x) .wb_method(x$method), ""), method_id = f("method"), name = f("name"), value = nu(f("value")), df = nu(f("df")), p = nu(f("p")), note = .wb_note(f("note"), ctxs[[i]]), stringsAsFactors = FALSE) }))   # Round 118 (I-108): names, not ids
    sheets <- list(Estimates = est, Datasets = ds_sheet(ctxs), Settings = do.call(rbind, lapply(seq_along(ctxs), function(i) { s <- .run_settings(ctxs[[i]]); dd <- ds_sheet(ctxs[i])   # Round 119 (I-122): the datasets head each pair's settings
      rbind(if (nrow(dd)) data.frame(pair = i, setting = paste(dd$role, "dataset"), value = sprintf("%s (%s)", dd$label, dd$facts), stringsAsFactors = FALSE),
            data.frame(pair = i, setting = names(s), value = vapply(s, function(v) paste(v, collapse = ","), ""), stringsAsFactors = FALSE)) })))
    if (!is.null(dgs) && nrow(dgs)) sheets <- c(sheets[1], list(Diagnostics = dgs), sheets[-1])
    if (!is.null(mtd) && nrow(mtd) > 1) sheets[["Multiple testing"]] <- as.data.frame(if (identical(ann$mt$bh, FALSE)) mtd[setdiff(names(mtd), "q_bh")] else mtd)   # Round 119 (I-136, I-150, I-153, I-148)
    if (length(rsf)) { rr <- do.call(rbind, lapply(rsf, `[[`, "rows")); if (!is.null(rr) && nrow(rr)) sheets[["Rescaled estimates"]] <- data.frame(rr, marked = "rescaling only, no new information", stringsAsFactors = FALSE) }
    if (length(obf)) sheets[["Observational comparison"]] <- do.call(rbind, lapply(obf, `[[`, "row"))
    if (length(pxf)) sheets[["Proxies"]] <- do.call(rbind, lapply(pxf, `[[`, "rows"))
    flw <- Filter(Negate(is.null), lapply(ctxs, function(cx) if (isTRUE(cx$simulated)) NULL else tryCatch({ fl <- snp_flow(cx$ledger, nrow(cx$kept), og = cx$src_x$og$params, labels = cx$labels); if (is.null(fl)) return(NULL); data.frame(pair = cx$p$folder %||% "", order = seq_len(nrow(fl$steps)), fl$steps, adds_up = fl$ok, stringsAsFactors = FALSE) }, error = function(e) NULL)))   # Round 119 (I-135)
    if (length(flw)) sheets[["SNP flow"]] <- do.call(rbind, flw)
    if (!is.null(prk$sheet)) sheets[["Earlier studies"]] <- prk$sheet   # Round 119 (I-146)
    if (!is.null(rvc) && nrow(rvc)) sheets[["Reviewer self-check"]] <- rvc   # Round 119 (I-139)
    if (length(grids)) sheets[["Robustness grid"]] <- do.call(rbind, lapply(grids, function(gd) data.frame(pair = sprintf("%s -> %s", gd$cx$p$exName, gd$cx$p$outName), gd$tb, check.names = FALSE, stringsAsFactors = FALSE)))   # Round 119 (I-147)
    if (length(scf)) { bind <- function(k) { d <- do.call(rbind, lapply(scf, `[[`, k)); if (is.null(d) || !nrow(d)) NULL else d }
      sheets[["Instrument screen settings"]] <- bind("settings"); m_ <- c(hits = "Instrument screen hits", annot = "Variant annotation", decisions = "Screen decisions", sets = "Screen sensitivity analyses", filter_table = "PheWAS filters"); for (k in names(m_)) { d <- bind(k); if (!is.null(d)) sheets[[m_[[k]]]] <- d } }
    if (length(palx)) { sheets[["Palindromic variants"]] <- do.call(rbind, lapply(palx, `[[`, "table")); pr_ <- Filter(function(z) nrow(z$rows) > 0, palx); if (length(pr_)) sheets[["Palindromic comparison"]] <- do.call(rbind, lapply(pr_, `[[`, "rows")) }
    if (!is.null(dvr)) sheets[["Deviations from plan"]] <- if (nrow(dvr)) dvr else data.frame(item = "none", planned = "", done = "", reason = "the analysis followed the plan")
    gns <- tryCatch(genes_cached(h$dir), error = function(e) list())   # Round 119 (I-140)
    for (i in seq_along(ctxs)) sheets[[sprintf("Pair %d variants", i)]] <- if (isTRUE(ctxs[[i]]$mv)) { d_ <- tryCatch(read_analysis_data(file.path(h$dir, "03_pairs", ctxs[[i]]$p$folder)), error = function(e) NULL); if (!is.null(d_)) .wb_mv_vars(d_, ctxs[[i]]) else data.frame() } else .wb_vars(ctxs[[i]], gns)
    for (i in seq_along(ctxs)) { lf <- loo_facts(ctxs[[i]]); if (!is.null(lf)) sheets[[sprintf("Pair %d leave-one-out", i)]] <- stats::setNames(lf, c("variant_left_out", "ivw_estimate_without", "ivw_se_without", "ivw_p_without", "wald_ratio", "wald_ratio_se", "wald_ratio_p")) }
    if (length(bcm)) sheets[["Bidirectional MR-cML"]] <- do.call(rbind, lapply(names(bcm), function(k) { d <- as.data.frame(bcm[[k]]); l <- attr(bcm[[k]], "labels"); data.frame(pair = k, trait_x = l[["x"]], trait_y = l[["y"]], d, check.names = FALSE, stringsAsFactors = FALSE) }))   # Round 122 (I-462)
    if (!is.null(med)) { ms <- as.data.frame(med); attr(ms, "spec") <- NULL; sheets[["Mediation"]] <- .wb_med(ms) }   # Round 98; Round 118 (I-108): not estimable flagged as in the report
    for (m in c(ldsc = "LDSC", mrlap = "MRlap", mrapss = "MR-APSS", cause = "CAUSE", lhcmr = "LHC-MR") |> names()) {   # Round 100: genome-wide methods in the supplement
      fs <- sort(Sys.glob(file.path(h$dir, "04_across_pairs", m, "*_results.csv"))); if (!length(fs)) next
      tb <- tryCatch(do.call(rbind, lapply(fs, function(f) { d <- utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE); data.frame(pair = sub("_results\\.csv$", "", basename(f)), d, check.names = FALSE, stringsAsFactors = FALSE) })), error = function(e) NULL)
      if (is.data.frame(tb) && nrow(tb)) sheets[[c(ldsc = "LDSC", mrlap = "MRlap", mrapss = "MR-APSS", cause = "CAUSE", lhcmr = "LHC-MR")[[m]]]] <- tb }
    st <- tryCatch(sens_table(ctxs), error = function(e) NULL); if (!is.null(st) && nrow(st)) sheets[["Sensitivity analyses"]] <- st   # Round 118 (I-78)
    if (!is.null(mtab) && nrow(mtab)) sheets$`Mode estimates` <- mtab   # Round 109: mode estimates at phi 0.25, 0.5 and 1, simple, weighted and NOME
    f <- file.path(pk, "supplement_tables.xlsx"); xlsx_write(f, sheets); add(f)
  }
  used <- unique(c(used, tryCatch(cited_ref_ids(unlist(txt)), error = function(e) character())))   # Round 119 (I-293): every reference cited in the text is listed
  used <- setdiff(used, setdiff(c("hemani2018", "burgess2023", "skrivankova2021"), c(tryCatch(cited_ref_ids(unlist(txt)), error = function(e) character()), unlist(METHOD_REFS[unlist(lapply(ctxs, function(x) x$methods))]))))   # Round 134 (A-242): never listed without a citation
  if ("refs" %in% items) { .say("Collecting the citations of every method and tool named in the text", "Each reference was checked against PubMed when MR Studio was built."); f1 <- file.path(pk, "references.bib"); writeLines(refs_bibtex(used), f1, useBytes = TRUE); f2 <- file.path(pk, "references.ris"); writeLines(refs_ris(used), f2, useBytes = TRUE); add(f1); add(f2) }
    est <- do.call(rbind, lapply(seq_along(ctxs), function(i) { ce <- ctxs[[i]]$ce; if (!nrow(ce)) return(NULL); data.frame(Pair = i, Exposure = if (!is.null(ce$exposure_label)) ce$exposure_label else ctxs[[i]]$p$exName, Outcome = ctxs[[i]]$p$outName, Method = .tab_method(ce$method, ce$name), `Estimate (BETA or log OR)` = .fnum(ce$estimate), `SE (of BETA or log OR)` = ifelse(is.finite(suppressWarnings(as.numeric(ce$se))), .fnum(ce$se), "\u2013"), `Lower confidence limit` = ifelse(is.finite(ce$ci_lower), .fnum(ce$ci_lower), "\u2013"), `Upper confidence limit` = ifelse(is.finite(ce$ci_upper), .fnum(ce$ci_upper), "\u2013"), `P value` = ifelse(is.na(ce$p), "\u2013", .fp_res(ce$p, ce$p_resolution)),   # Round 113: a method without a P value (HetPen) shows a dash, as a missing interval does
 `Odds ratio (95% CI)` = .or_cell(ce), `Instruments (variants used)` = ce$n_ivs, check.names = FALSE, stringsAsFactors = FALSE) }))
    if (!is.null(est)) { names(est) <- sub("BETA", "\u03b2", names(est), fixed = TRUE)   # Round 119 (I-162): the Greek letter as an escape, right in any locale
    if (all(est$`Odds ratio (95% CI)` == "")) est$`Odds ratio (95% CI)` <- NULL else names(est)[names(est) == "Odds ratio (95% CI)"] <- sprintf("Odds ratio (%s)", .ci_head(lapply(ctxs, function(x) x$ce$ci_level))) }   # Round 119 (I-125f): OR and its CI for a binary outcome, as in the Results text
  if (any(c("report", "text") %in% items) && !is.null(est)) txt$results <- c(txt$results, .fig_cite(c(txt$dag_legend, txt$legends), c(unlist(txt$supp), unlist(txt$supp_out), unlist(lapply(figs, function(f) lapply(f$xtra %||% list(), `[[`, "caption"))))))   # Round 136 (A-564)
  abb <- .abbr_text(c(txt$methods, txt$results, txt$limitations, if (!is.null(est)) est$Method))
  blocks_text <- function(with_figs = FALSE) {
    b <- list(); H <- function(t, l = 1) b[[length(b) + 1L]] <<- list(type = if (l == 1) "h1" else "h2", text = t); P <- function(t) for (x in t) b[[length(b) + 1L]] <<- list(type = "p", text = x)
    if (any(vapply(ctxs, `[[`, TRUE, "simulated"))) b[[1]] <- list(type = "note", text = "SIMULATED DATA: not for publication. At least one pair in this document uses simulated demonstration traits.")
    if (with_figs && length(txt$plain)) { H("Plain-language summary"); P(txt$plain); gp <- grep("graphical_abstract\\.png$", gaf, value = TRUE); if (length(gp)) { gg <- graphical_abstract_fig(ctxs, rvc, if (dag_on) dsp else NULL, med = med); .ga_alt <- gg$alt; m <- fig_mm(gg); b[[length(b) + 1L]] <- list(type = "image", file = gp[1], width_mm = min(m[["w"]], 160), height_mm = min(m[["w"]], 160) * m[["h"]] / m[["w"]], alt = .ga_alt) } }   # Round 119 (I-155)
    for (z in study_aim(h)) { H("Aim"); P(z) }
    H("Methods"); P(txt$methods); H("Results"); P(txt$results)
    if (!with_figs && !is.null(est)) { P(.TABLE1); b[[length(b) + 1L]] <- list(type = "table", data = est); b[[length(b) + 1L]] <- list(type = "note", text = .est_key(ctxs)) }   # Round 136 (A-564)
    if (with_figs && length(dagf)) { dp <- grep("\\.png$", dagf, value = TRUE); if (length(dp)) { m <- fig_mm(design_fig(dsp)); b[[length(b) + 1L]] <- list(type = "image", file = dp[1], width_mm = min(m[["w"]], 160), height_mm = min(m[["w"]], 160) * m[["h"]] / m[["w"]], alt = txt$dag_legend); P(txt$dag_legend) } }   # Round 119 (I-133): Figure 1
    if (with_figs) for (i in seq_along(figs)) { f <- figs[[i]]; if (is.null(f)) next; png <- grep("forest\\.png$", f$forest, value = TRUE); sp <- grep("scatter\\.png$", f$scatter, value = TRUE)
      if (length(png)) b[[length(b) + 1L]] <- list(type = "image", file = png, width_mm = min(wmm, 160), height_mm = min(wmm, 160) * f$fh / wmm, alt = txt$legends[2L * i - 1L]); P(txt$legends[2L * i - 1L])
      if (length(sp)) { b[[length(b) + 1L]] <- list(type = "image", file = sp, width_mm = min(wmm, 160), height_mm = min(wmm, 160) * f$sh / wmm, alt = txt$legends[2L * i]); P(txt$legends[2L * i]) } }
    if (with_figs && any(vapply(figs, function(f) !is.null(f$loo) || !is.null(f$oc), TRUE))) { H("Supplementary figures", 2)   # Round 39
      for (i in seq_along(figs)) { f <- figs[[i]]; if (is.null(f$loo) || is.null(.nth(txt$supp, i))) next
        lp <- grep("\\.png$", f$loo, value = TRUE); fp <- grep("\\.png$", f$funnel, value = TRUE)
        if (length(lp)) b[[length(b) + 1L]] <- list(type = "image", file = lp, width_mm = min(wmm, 160), height_mm = min(wmm, 160) * f$lh / wmm, alt = txt$supp[[i]][1]); P(txt$supp[[i]][1])
        if (length(fp)) b[[length(b) + 1L]] <- list(type = "image", file = fp, width_mm = min(wmm, 160), height_mm = min(wmm, 160) * .funnel_mm(wmm) / wmm, alt = txt$supp[[i]][2]); P(txt$supp[[i]][2])
        rp <- grep("\\.png$", f$rad, value = TRUE); if (length(rp) && length(txt$supp[[i]]) >= 3L) { b[[length(b) + 1L]] <- list(type = "image", file = rp, width_mm = min(wmm, 160), height_mm = min(wmm, 160) * outlier_radial_mm(wmm) / wmm, alt = txt$supp[[i]][3]); P(txt$supp[[i]][3]) } }
      for (i in seq_along(figs)) { f <- figs[[i]]; so <- .nth(txt$supp_out, i); if (is.null(f$oc) || is.null(so)) next   # Round 44
        im <- list(comparison = list(f$oc, f$oh / wmm), agreement = list(f$oa, NA), radial = list(f$or, outlier_radial_mm(wmm) / wmm), loo = list(f$ol, (f$olh %||% 55) / wmm))
        for (k in names(so)) { pn <- grep("\\.png$", im[[k]][[1]], value = TRUE); if (!length(pn)) next
          w <- if (k == "agreement") min(wmm, 120) else min(wmm, 160); hh <- if (k == "agreement") f$ah else w * im[[k]][[2]]
          b[[length(b) + 1L]] <- list(type = "image", file = pn, width_mm = w, height_mm = hh, alt = so[[k]]); P(so[[k]]) } } }
    if (with_figs) { xs <- unlist(lapply(figs, function(f) f$xtra %||% list()), recursive = FALSE)   # Round 118 (I-81): the package and layout figures in the PDF and Word reports too
      if (length(xs) && !any(vapply(figs, function(f) !is.null(f$loo) || !is.null(f$oc), TRUE))) H("Supplementary figures", 2)
      for (x in xs) { pn <- grep("\\.png$", x$files, value = TRUE); if (!length(pn)) next; w <- min(x$w %||% wmm, 160)   # Round 136 (A-531)
        b[[length(b) + 1L]] <- list(type = "image", file = pn[1], width_mm = w, height_mm = w * (x$h %||% round(wmm * 0.75)) / (x$w %||% wmm), alt = x$caption); P(x$caption) } }
    H("Limitations"); P(txt$limitations); if (length(txt$prior)) { H("Earlier studies (for the Discussion)"); P(txt$prior) }; if (with_figs && length(txt$review)) { H("Reviewer self-check"); P(txt$review) }; H("Data availability"); P(txt$availability); if (nzchar(abb)) { H("Abbreviations"); P(abb) }; H("References"); for (i in used) b[[length(b) + 1L]] <- list(type = "p", text = ref_text(REFS[[i]]), ref = i); b }
  if ("text" %in% items) { .say("Writing the draft Methods, Results and Limitations with your numbers and settings", "The draft names and cites every method; the limitations include every item the Check screen asked you to review."); f <- file.path(pk, "draft_methods_results_limitations.docx"); docx_write(f, .cite_blocks(c(list(list(type = "title", text = "Draft text: Methods, Results, Limitations")), list(list(type = "note", text = "Draft generated from the saved results and settings. Check every statement and edit it before use.")), blocks_text(FALSE)), used, cstyle)); add(f) }
  if (length(txt$plain) && any(c("report", "text") %in% items)) { f <- file.path(pk, "plain_language_summary.txt"); ga <- tryCatch(graphical_abstract_fig(ctxs, rvc, if (dag_on) dsp else NULL, med = med)$alt, error = function(e) NULL); writeLines(c("Plain-language summary (for patients and the press; fixed wording, to adapt with care)", sprintf("Draft written by MR Studio %s from fixed sentences; the author must check and complete it.", .mrs_ver()), "", enc2utf8(txt$plain), if (length(gaf) && length(ga)) c("", paste("Alt text for figures/graphical_abstract:", enc2utf8(ga)))), f, useBytes = TRUE); add(f) }   # Round 119 (I-155)
  if ("report" %in% items) {
    .say("Writing the full report (Word and PDF): summary table, methods, results, figures, limitations and references")
    bl <- c(list(list(type = "title", text = sprintf("Mendelian randomization report: %s", study_title_from(ctxs))), list(type = "note", text = sprintf("Generated by MR Studio %s on %s. A draft for the authors to check.", .mrs_ver_build(), format(Sys.Date())))), list(list(type = "h1", text = "Summary of estimates"), list(type = "p", text = .TABLE1), list(type = "table", data = est), list(type = "note", text = .est_key(ctxs))), sens_blocks(ctxs), blocks_text(TRUE))
    bl <- .cite_blocks(bl, used, cstyle)   # Round 119 (I-154)
    f <- file.path(pk, "report.docx"); docx_write(f, bl); add(f)
    fp <- file.path(pk, "report.pdf"); r46 <- tryCatch({ pdf_write(fp, .cite_plain_blocks(bl)); TRUE }, error = function(e) { if (file.exists(fp)) unlink(fp); note <<- c(note, paste("The PDF report could not be written:", conditionMessage(e))); FALSE }); if (r46) add(fp)   # Round 46
    esc <- function(x) .xe(x); svg_k <- 0L; svgs <- function(files) { s <- grep("\\.svg$", files, value = TRUE); if (!length(s)) return("<p><em>Figure not available on this computer.</em></p>"); svg_k <<- svg_k + 1L; p <- sprintf("f%d-", svg_k)
      x <- paste(sub("^<\\?xml[^>]*\\?>\\s*", "", readLines(s[1], warn = FALSE, encoding = "UTF-8")), collapse = "\n")
      gsub("url(#", paste0("url(#", p), gsub("href=\"#", paste0("href=\"#", p), gsub(" id=\"", paste0(" id=\"", p), x, fixed = TRUE), fixed = TRUE), fixed = TRUE) }
    sect <- function(t, ps) if (!length(ps)) "" else sprintf("<h2>%s</h2>%s", esc(t), paste(sprintf("<p>%s</p>", esc(ps)), collapse = "\n"))
    figh <- paste(vapply(seq_along(figs), function(i) { f <- figs[[i]]; if (is.null(f)) "" else if (is.null(f$scatter)) sprintf("<figure>%s<figcaption>%s</figcaption></figure>", svgs(f$forest), esc(txt$legends[2L * i - 1L])) else sprintf("<figure>%s<figcaption>%s</figcaption></figure><figure>%s<figcaption>%s</figcaption></figure>", svgs(f$forest), esc(txt$legends[2L * i - 1L]), svgs(f$scatter), esc(txt$legends[2L * i])) }, ""), collapse = "\n")
    if (length(dagf)) figh <- paste0(sprintf("<figure>%s<figcaption>%s</figcaption></figure>", svgs(dagf), esc(txt$dag_legend)), figh)   # Round 119 (I-133): Figure 1 first
    supph <- paste(vapply(seq_along(figs), function(i) { f <- figs[[i]]; if (is.null(f$loo) || is.null(.nth(txt$supp, i))) "" else sprintf("<figure>%s<figcaption>%s</figcaption></figure><figure>%s<figcaption>%s</figcaption></figure>", svgs(f$loo), esc(txt$supp[[i]][1]), svgs(f$funnel), esc(txt$supp[[i]][2])) |> paste0(if (length(f$rad) && length(txt$supp[[i]]) >= 3L) sprintf("<figure>%s<figcaption>%s</figcaption></figure>", svgs(f$rad), esc(txt$supp[[i]][3])) else "") }, ""), collapse = "\n")   # Round 39; Round 96: radial
    supph <- paste0(supph, paste(vapply(seq_along(figs), function(i) { f <- figs[[i]]; so <- .nth(txt$supp_out, i); if (is.null(f$oc) || is.null(so)) "" else   # Round 44
      paste(vapply(names(so), function(k) { fl <- switch(k, comparison = f$oc, agreement = f$oa, radial = f$or, loo = f$ol); if (!length(fl)) "" else sprintf("<figure>%s<figcaption>%s</figcaption></figure>", svgs(fl), esc(so[[k]])) }, ""), collapse = "") }, ""), collapse = ""))
    supph <- paste0(supph, paste(vapply(seq_along(figs), function(i) paste(vapply(figs[[i]]$xtra %||% list(), function(x) sprintf("<figure>%s<figcaption>%s</figcaption></figure>", svgs(x$files), esc(x$caption)), ""), collapse = ""), ""), collapse = ""))   # Round 109
    if (nzchar(supph)) supph <- paste0("<h2>Supplementary figures</h2>", supph)
    tab <- paste0("<table><thead><tr>", paste(sprintf("<th>%s</th>", esc(names(est))), collapse = ""), "</tr></thead><tbody>", paste(vapply(seq_len(nrow(est)), function(i) paste0("<tr>", paste(sprintf("<td>%s</td>", esc(unlist(est[i, ]))), collapse = ""), "</tr>"), ""), collapse = ""), "</tbody></table>")
    sim <- if (any(vapply(ctxs, `[[`, TRUE, "simulated"))) "<div class=\"warn\">SIMULATED DATA: not for publication. At least one pair uses simulated demonstration traits.</div>" else ""
    html <- paste0("<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>MR report: ", esc(study_title_from(ctxs)), "</title><style>body{font:16px/1.55 Georgia,'Times New Roman',serif;max-width:46rem;margin:2.5rem auto;padding:0 1.2rem;color:#1b1b1b}h1{font-size:1.9rem}h2{margin-top:2.2rem;font-size:1.3rem;border-bottom:1px solid #ccc;padding-bottom:.2rem}body{overflow-wrap:break-word}table{border-collapse:collapse;width:100%;font:14px/1.4 system-ui,sans-serif}th,td{border:1px solid #bbb;padding:.35rem .5rem;text-align:left}td:nth-child(2),td:nth-child(3){overflow-wrap:anywhere}th{background:#f1f1f1}figure{margin:1.5rem 0}figure svg{max-width:100%;height:auto}figcaption{font-size:.9rem;color:#444}.warn{border:2px solid #b5541c;background:#fff4ec;padding:.7rem 1rem;margin:1rem 0;font:600 15px system-ui,sans-serif}.note{color:#555;font-style:italic}@media print{body{margin:0;max-width:none}h2{break-after:avoid}figure,table{break-inside:avoid}}</style></head><body><h1>Mendelian randomization report: ", esc(study_title_from(ctxs)), "</h1><p class=\"note\">Generated by MR Studio ", esc(.mrs_ver_build()), " on ", format(Sys.Date()), ". A draft for the authors to check. The same report is in ", if (isTRUE(r46)) "report.pdf and report.docx" else "report.docx", ".</p>", sim, "<h2>Summary of estimates</h2><p>", esc(.TABLE1), "</p>", tab, if (nzchar(tab)) sprintf("<p class=\"key\">%s</p>", esc(.est_key(ctxs))) else "", sens_html(ctxs, esc), sect("Plain-language summary", txt$plain), if (length(txt$plain) && length(gaf)) sprintf("<figure>%s</figure>", svgs(gaf)), sect("Aim", study_aim(h)), sect("Methods", txt$methods), sect("Results", txt$results), "<h2>Figures</h2>", figh, supph, sect("Limitations", txt$limitations), if (length(txt$prior)) sect("Earlier studies (for the Discussion)", txt$prior) else "", if (length(txt$review)) sect("Reviewer self-check", txt$review) else "", sect("Data availability", txt$availability), if (nzchar(abb)) sect("Abbreviations", abb) else "", sprintf("<h2>References</h2><ol>%s</ol>", paste(sprintf("<li>%s</li>", esc(vapply(used, function(i) ref_text(REFS[[i]]), ""))), collapse = "")), "</body></html>")
    if (!identical(cstyle, "default")) { rh <- regmatches(html, regexpr("<h2>References</h2><ol>.*?</ol>", html, perl = TRUE)); body <- sub("<h2>References</h2><ol>.*?</ol>", "\001REFS\001", html, perl = TRUE)   # Round 119 (I-154)
      res <- cite_apply(body, used, cstyle); lab <- cite_labels(used); num <- isTRUE(CITE_STYLES[[cstyle]]$numbered)
      li <- vapply(res$order, function(i) sprintf("<li>%s</li>", esc(ref_style_text(i, cstyle, NULL, lab[[i]]))), "")
      html <- sub("\001REFS\001", sprintf("<h2>References</h2><%s>%s</%s>", if (num) "ol" else "ul", paste(li, collapse = ""), if (num) "ol" else "ul"), cite_html(res$x), fixed = TRUE) }
    f <- file.path(pk, "report.html"); writeLines(html, f, useBytes = TRUE); add(f)
  }
  if (length(palx)) { .say("Writing the palindromic-variant comparison", "Every palindromic variant, what happened to it, and the estimates with and without them.")   # Round 119 (I-127F)
    pr_ <- Filter(function(z) NROW(z$rows) > 0, palx); f <- file.path(pk, "palindromic_variants.xlsx")
    xlsx_write(f, c(list("Palindromic variants" = do.call(rbind, lapply(palx, `[[`, "table"))), if (length(pr_)) list("Palindromic comparison" = do.call(rbind, lapply(pr_, `[[`, "rows"))))); add(f)
    f <- file.path(pk, "palindromic_variants.docx"); docx_write(f, c(list(list(type = "title", text = "Palindromic variants: methods and results"), list(type = "p", text = sprintf("Draft written by MR Studio %s; the author must check and complete it.", .mrs_ver())), list(type = "h2", text = "Methods"), list(type = "p", text = PAL_METHODS_TEXT)), if (.pal_compared(palx)) list(list(type = "p", text = PAL_COMPARE_TEXT)), list(if (pal_nopanel(ctxs)) list(type = "p", text = PAL_NO_PANEL_TEXT), list(type = "h2", text = "Results")),
      lapply(palx, function(z) list(type = "p", text = z$results)))); add(f) }
  if ("capsule" %in% items) {
    .say("Packing the reproducibility capsule: every pair folder with its scripts, data, results and replay check, and the R version", "Anyone can rerun the whole analysis from the capsule and compare the numbers.")
    fs <- list.files(file.path(h$dir, c("03_pairs", "04_across_pairs", "05_grid")), recursive = TRUE, full.names = TRUE); rel <- substring(fs, nchar(h$dir) + 2L)   # Round 98: with the analyses across pairs
    sbs <- .private_subs(h$dir); ent <- setNames(lapply(fs, function(f) { r <- .file_raw(f); if (grepl(.PRIVATE_EXT, f)) .scrub_raw(r, sbs) else r }), rel)   # Round 138 (A-584)
    pkl <- r_package_list(ctxs, h$dir); tryCatch({ utils::write.csv(pkl, file.path(pk, "R_PACKAGES.csv"), row.names = FALSE); add(file.path(pk, "R_PACKAGES.csv")) }, error = function(e) NULL)
    ent[["SESSION.txt"]] <- .txt(c(sprintf("MR Studio reproducibility capsule, written %s", format(Sys.time())), sprintf("MR Studio version: %s", .mrs_ver_build()), R.version.string, sprintf("Platform: %s", R.version$platform), sprintf("TwoSampleMR commit pinned by the adapters: %s", ADAPTER_IVW_MRE_V11$packages$TwoSampleMR), "", "R packages used (version, and commit when installed from GitHub; also in R_PACKAGES.csv):", sprintf("  %s %s%s", pkl$package, pkl$version, ifelse(nzchar(pkl$commit), paste0(" (commit ", pkl$commit, ")"), "")), "", "Each pair folder holds its scripts (02_scripts), data (01_data), results (04_tables), console output and replay check. Open a pair folder and run 02_scripts/00_run_all.R from it.", if (any(vapply(ctxs, function(cx) !is.null(cx$p$med), TRUE))) c("", trimws(MED_RERUN_LINES)), ""))   # Round 118 (I-84): every package, and a final newline
    ent[["R_PACKAGES.csv"]] <- .csv_raw(pkl)
    ent[["SHA256SUMS.txt"]] <- .txt(sprintf("%s  %s", vapply(ent, function(x) digest::digest(x, algo = "sha256", serialize = FALSE), ""), names(ent)))   # Round 119 (I-149): the capsule checks itself in the replay viewer
    f <- file.path(pk, "reproducibility_capsule.zip"); zip_write(f, ent); add(f)
  }
  strobe <- NULL
  if ("strobe" %in% items) {
    .say("Filling the STROBE-MR checklist: each of the 20 items marked as filled from your study, partly filled, or for you to write")
    rows <- strobe_rows(ctxs, txt, c(tryCatch(ui_state_get(h$con, "plan") %||% list(), error = function(e) list()), list(left_out_text = dn$strobe, power_text = pwr$text, across = c(if (length(bcm)) "cml", if (length(lhc)) "lhcmr", if (length(mlp)) "mrlap", if (length(aps)) "mrapss", if (length(cau)) "cause", if (length(lds)) "ldsc"), mt = mtt, protocol = prot, deviations = dvr, obs = obf)), items)   # Round 117 (I-61): design and pairs left out
    f <- file.path(pk, "strobe_mr_checklist.docx"); n <- strobe_write(f, rows, study_title_from(ctxs), jp); add(f)
    strobe <- list(filled = n[["FILLED"]], partly = n[["PARTLY"]], author = n[["AUTHOR"]])
  }
  # Round 136 (A-558): the analysis plan that the text and the checklist name is in the package, under the same path
  if (!is.null(prot) && any(c("strobe", "report", "text") %in% items)) for (pf in unlist(prot$files)) { fr <- file.path(h$dir, pf); if (!file.exists(fr)) next
    f <- file.path(pk, "01_study_plan", "analysis_plan", basename(pf)); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); if (isTRUE(file.copy(fr, f, overwrite = TRUE, copy.date = TRUE))) add(f) }
  sc <- tryCatch(scale_used(ctxs), error = function(e) list())   # Round 119 (I-291, option 3): what was converted, as the pairs ran it
  if (length(sc)) { f <- file.path(pk, "scale_conversions.csv"); utils::write.csv(do.call(rbind, lapply(sc, function(x) data.frame(dataset = x$name, from = "0/1 (linear) scale", to = "log odds ratio", k = x$k, cases = x$ncase %||% NA, controls = x$ncontrol %||% NA, counts_confirmed_by_user = x$confirmed %||% "", counts_source = x$src %||% "",
    formula = "log OR = beta / (k (1 - k)); SE = se / (k (1 - k))", reference = SCALE_REF, converted_on = x$date, stringsAsFactors = FALSE))), f, row.names = FALSE); add(f) }
  vline <- if (is.data.frame(vsum)) { f <- file.path(pk, "validation_summary.csv"); utils::write.csv(vsum, f, row.names = FALSE); add(f)
    sprintf("Data validation (validation_summary.csv): %d to fix before the run, %d for review (in the limitations), %d notes.", sum(vsum$level == "BLOCK"), sum(vsum$level == "REVIEW"), sum(vsum$level == "INFO")) } else NULL
  if (!is.null(jp) && "TIFF" %in% jp$formats && dir.exists(file.path(pk, "figures"))) { fl <- list.files(file.path(pk, "figures"), recursive = TRUE); jp$tiff_ok <- !length(grep("\\.png$", fl)) || length(grep("\\.tif$", fl)) > 0L
    if (!jp$tiff_ok) note <- c(note, "TIFF figures were asked for by the journal preset but could not be written by this R (no TIFF support); convert the PNG files instead.") }
  if (!is.null(jp) && any(c("report", "text") %in% items)) { fdir <- file.path(pk, "figures"); nf <- length(unique(sub("\\.[A-Za-z]+$", "", list.files(fdir, recursive = TRUE))))   # Round 119 (I-154)
    f <- file.path(pk, "journal_check.txt"); writeLines(enc2utf8(journal_check_text(jp, txt, nf, if ("report" %in% items) 1L else 0L, .tall_figs(fdir))), f, useBytes = TRUE); add(f) }
  # Round 134 (A-116): sets of an earlier run are left out, and the package says so
  for (cx in ctxs) { n0 <- length(cx$sens_old$folders); if (n0 || isTRUE(cx$sens_old$outlier)) note <- c(note, sprintf("%s -> %s was run again with other data, settings or versions of the methods after %s. They belong to the earlier run and are left out of the texts, tables and figures; run them again under Review instruments to include them.",
    cx$p$exName, cx$p$outName, paste(c(if (n0) sprintf("%d sensitivity set%s", n0, if (n0 == 1L) "" else "s"), if (isTRUE(cx$sens_old$outlier)) "the outlier analysis"), collapse = " and "))) }
  if (nzchar(ab <- pkg_absent_note(items))) note <- c(note, ab)
  readme <- c("MR Studio publication package", sprintf("Datasets: %s", study_title_from(ctxs)), sprintf("Built: %s", format(Sys.time())), "", "Everything here is a draft for the authors to check. Numbers come from the saved result tables; texts are assembled from the recorded settings.",
              if (any(vapply(ctxs, `[[`, TRUE, "simulated"))) "At least one pair uses SIMULATED demonstration traits: do not report these results as findings." else NULL, "", "Files (paths within this folder):", pkg_file_lines(made, pk), "", pkg_pair_lines(ctxs, items), if (length(note)) c("", "Notes:", note) else NULL,
              if (!is.null(vline)) c("", vline) else NULL,
              { pc <- package_self_check(txt); if (length(pc)) c("", "Checks of the texts (fix these before submitting):", paste("-", pc)) else c("", "Checks of the texts: no contradiction found.") })   # Round 116 (I-31)
  rf <- file.path(pk, "README.txt"); writeLines(readme, rf, useBytes = TRUE)
  if (length(lack)) { note <- c(note, lack); writeLines(lack, file.path(pk, PKG_CUT)) } else unlink(file.path(pk, PKG_CUT))   # Round 136 (A-459)
  tryCatch(pkg_checksums(pk), error = function(e) NULL)   # Round 118 (I-85): SHA-256 of every file of the package
  list(dir = pk, folder = basename(pk), files = made, notes = note, simulated = any(vapply(ctxs, `[[`, TRUE, "simulated")), strobe = strobe, dpi = as.integer(FIG_OPTS$dpi %||% 300L), tiff = isTRUE(FIG_OPTS$tiff))
}

.eaf_rename <- function(E, xn, yn) { f <- function(e, n) { if (is.null(e)) return(e); old <- as.character(e$trait %||% ""); if (nzchar(old) && !is.null(e$why)) e$why <- gsub(sprintf("\"%s\" reports", old), "the dataset reports", e$why, fixed = TRUE); e$trait <- n; e }
  E$x <- f(E$x, xn); E$y <- f(E$y, yn); E }
.steiger_why_not <- function(cx) tryCatch({ fx <- steiger_facts(cx); b <- c(if (isTRUE(fx$bin_x)) cx$p$exName, if (isTRUE(fx$bin_y)) cx$p$outName)
  if (length(b) && !("steiger" %in% (cx$methods %||% character()))) sprintf(" (the binary trait %s needs its population prevalence, which was not entered)", paste(b, collapse = " and ")) else " (not chosen)" }, error = function(e) "")
# ---- Round 118 (I-108): the workbook names methods and datasets as the report does, labels the exposures of a multivariable pair, says
# why a variant was not used, and flags a proportion mediated that is not estimable (the total effect's CI includes 0)
.wb_method <- function(m) { m <- as.character(m); if (m %in% names(.short)) .short[[m]] else { v <- tryCatch(.short_mv(m), error = function(e) NA_character_); if (length(v) == 1L && !is.na(v)) v else m } }
.wb_note <- function(note, cx) { note <- as.character(note); ids <- unique(unlist(regmatches(note, gregexpr("lib:[^;,()]+?(?=$|[;,()]| [0-9-]+ )", note, perl = TRUE)))); ids <- trimws(ids)
  for (id in ids[nzchar(ids)]) note <- gsub(id, .disp_id(id, sub("^lib:", "", id)), note, fixed = TRUE)
  lb <- cx$labels %||% character(); if (length(lb) >= 2) note <- gsub("(^|; |\\b)([0-9]+)-([0-9]+) (-?[0-9.]+)", "\\1r(\\2,\\3) = \\4", note, perl = TRUE)
  if (length(lb) >= 2 && any(grepl("r\\([0-9]+,[0-9]+\\)", note))) note <- paste0(note, ifelse(grepl("r\\([0-9]+,[0-9]+\\)", note), sprintf(" (exposures: %s)", paste(sprintf("%d = %s", seq_along(lb), lb), collapse = ", ")), ""))
  note }
.wb_mv_vars <- function(d, cx) { lb <- cx$labels %||% character(); bx <- grep("^beta_x_[0-9]+$", names(d), value = TRUE)
  miss <- function(k) if (k %in% names(d)) !is.finite(suppressWarnings(as.numeric(d[[k]]))) else rep(FALSE, nrow(d))
  why <- vapply(seq_len(nrow(d)), function(r) { w <- c(vapply(seq_along(bx), function(k) if (miss(bx[k])[r]) sprintf("no association with %s", if (k <= length(lb)) lb[k] else paste("exposure", k)) else "", ""), if (miss("beta_y")[r]) "absent from the outcome" else "")
    w <- w[nzchar(w)]; if (isTRUE(as.logical(d$mr_keep[r]))) "" else if (length(w)) paste(w, collapse = "; ") else "not used" }, "")
  for (k in seq_along(lb)) for (p in c("beta_x_", "se_x_", "n_x_")) { o <- paste0(p, k); if (o %in% names(d)) names(d)[names(d) == o] <- sprintf("%s%d (%s)", p, k, lb[k]) }
  d$reason_not_used <- why; d }
.wb_med <- function(ms) { if (!nrow(ms)) return(ms); tt <- ms[ms$quantity == "total", , drop = FALSE][1, ]; weak <- isTRUE(tt$ci_lower <= 0 && tt$ci_upper >= 0)
  ms$flag <- ifelse(ms$quantity == "proportion mediated" & weak, "not estimable: the total effect's confidence interval includes 0", ""); ms }
#' Round 33: the Methods sentence of the allele-frequency check of both datasets of a pair.
EAF_EXCHANGED <- "The frequencies fit the other allele of the variants throughout, so either the effect allele and the other allele are exchanged in this dataset, and then every estimate has the wrong sign, or only its frequency is for the other allele. Check one variant with a known effect against the source, and correct the import before the results are used."
eaf_check_text <- function(E, anc = list()) {
  one <- function(e, a = NULL) {
    if (is.null(e)) return(NULL)
    if (!isTRUE(e$run)) { an <- .eaf_anc(e, a); if (!is.na(an)) return(sprintf("The effect-allele frequencies of %s were not compared with a reference panel, because its ancestry (%s) is not one of the five 1000 Genomes ancestries.", e$trait, an))   # Round 101: one plain sentence
      w <- sub("\\.?$", ".", e$why %||% "no reason was recorded."); return(sprintf("The effect-allele frequencies of %s were not compared with a reference panel (%s", e$trait, sub("\\.$", ").", paste0(tolower(substr(w, 1, 1)), substring(w, 2))))) }
    j <- as.integer(e$judged %||% 0L); f <- as.integer(e$flagged %||% 0L); mx <- suppressWarnings(as.numeric(e$max_difference %||% NA))
    sprintf("The effect-allele frequencies of %s were compared with the 1000 Genomes %s reference panel: of the %d variant%s that could be judged (not palindromic, panel minor allele frequency below %s), %s (largest difference %s).%s",
            e$trait, e$pop, j, if (j == 1L) "" else "s", format(e$maf_limit %||% EAF_FLIP_MAF_LIMIT),
            if (f) sprintf("%d differed by more than %s, which suggests an allele or strand error", f, format(e$threshold %||% EAF_FLIP_THRESHOLD)) else sprintf("none differed by more than %s", format(e$threshold %||% EAF_FLIP_THRESHOLD)),
            if (is.finite(mx)) sprintf("%.2f", mx) else "none",
            if (isTRUE(e$exchanged)) paste0(" WARNING: ", EAF_EXCHANGED) else if (f) " Flagged variants were kept in the analysis and are listed in allele_frequency_check.csv." else "")
  }
  ax <- if (!is.null(E$x) && !isTRUE(E$x$run)) .eaf_anc(E$x, anc$x) else NA; ay <- if (!is.null(E$y) && !isTRUE(E$y$run)) .eaf_anc(E$y, anc$y) else NA
  if (!is.na(ax) && identical(ax, ay)) return(sprintf("The effect-allele frequencies of %s and %s were not compared with a reference panel, because their ancestry (%s) is not one of the five 1000 Genomes ancestries.", E$x$trait, E$y$trait, ax))   # Round 101: both in one sentence
  paste(c(one(E$x, anc$x), one(E$y, anc$y)), collapse = " ")
}
# Round 101: the ancestry named in an "is not one of the five 1000 Genomes ancestries" reason (filled in when the ledger left it empty), else NA
#' Round 119 (I-238): a recorded setting for the Methods text; "not recorded" when an older download did not save it (sprintf with a NULL
#' argument returned nothing, so the whole sentence vanished).
.fmt_or <- function(x, ..., or = "not recorded") if (is.null(x) || !length(x) || all(is.na(x))) or else format(x, ...)
.eaf_anc <- function(e, a = NULL) { w <- e$why %||% ""; if (!grepl("is not one of the five 1000 Genomes ancestries", w, fixed = TRUE)) return(NA_character_)
  m <- regmatches(w, regexpr("\\(([^()]*)\\) is not one", w)); an <- if (length(m)) sub("^\\(([^()]*)\\).*$", "\\1", m) else ""; if (.is_placeholder(an)) an <- if (.is_placeholder(a %||% "")) "not reported" else a; an }

#' Round 26: the harmonisation sentence when both files were declared to report alleles on the forward strand (action 1).
.strand_forward_text <- function(m, L, og = FALSE) {   # Round 100: og, both datasets are OpenGWAS files
  m <- gsub("(action 2: palindromic variants are aligned using allele frequency and dropped when the strand is ambiguous)",
            if (og) "(action 1: both datasets are OpenGWAS files, which OpenGWAS harmonises to the forward strand of the reference genome, so palindromic variants were kept and aligned by their alleles alone, without a check of allele frequency)"
            else "(action 1: the analyst declared that both datasets report alleles on the forward strand, so palindromic variants were kept and aligned by their alleles alone, without a check of allele frequency)", m, fixed = TRUE)
  k <- as.integer(L$kept_palindromic %||% 0L)
  gsub(.pal_drop_txt(as.integer(L$dropped_palindromic %||% 0L)),
       if (k == 0L) "no palindromic variant was among the instruments" else sprintf("%d palindromic variant%s %s kept", k, if (k == 1L) "" else "s", if (k == 1L) "was" else "were"), m, fixed = TRUE)
}
#' Round 116 (I-28): "per year", "per SD" or "per unit" for a pair's exposure (id "lib:<name>"); simulated traits are per unit.
#' Round 117 (I-56): the outcome's unit as its GWAS states it ("units of eGFR (log eGFR)"), or that the source does not state it.
.out_units <- function(id, name) { u <- tryCatch({ i <- ds_lib_id(as.character(unlist(id))[1]); if (startsWith(i, "lib:")) dataset_unit(library_recipe(sub("^lib:", "", i))) else "" }, error = function(e) "")
  u <- trimws(gsub("^2", "2", u, fixed = TRUE)); if (!nzchar(u)) return(sprintf("units of %s (unit not stated by the outcome GWAS)", name))
  sd <- regmatches(u, regexec("^(?i)(SD|standard deviations?)\\b\\s*(?:\\((.*)\\))?\\s*$", u, perl = TRUE))[[1]]   # Round 118 (I-103): no nested brackets
  if (length(sd)) return(sprintf("SD of %s%s", name, if (nzchar(sd[3])) sprintf(" (%s)", sd[3]) else ""))
  if (grepl("[()]", u)) sprintf("units of %s: %s", name, u) else sprintf("units of %s (%s)", name, u) }
#' Round 118 (I-108): figure axes with the recorded units: "SD of Body mass index (kg/m2) per year of Age at menarche", "odds ratio of
#' Breast cancer per year of Age at menarche (log scale)"; scatter axes "Effect on Age at menarche (years per allele)".
.fig_unit <- function(cx, ratio) { ex <- cx$p$exName %||% "the exposure"; out <- cx$p$outName %||% "the outcome"; eu <- .ex_unit(cx$p$ex)
  if (isTRUE(ratio)) sprintf("odds ratio of %s %s of %s (log scale)", out, eu, ex) else sprintf("%s %s of %s", .out_units(cx$p$out, out), eu, ex) }
.unit_word <- function(u) { w <- sub("^per (unit of (?=(ln|log)))?", "", u, perl = TRUE); if (grepl("^[A-Za-z]+$", w) && !grepl("s$", w) && !identical(w, "SD")) paste0(w, "s") else w }
.fig_axis <- function(cx, which) {
  if (identical(which, "x")) return(sprintf("Effect on the exposure, %s (%s per allele)", cx$p$exName %||% "", .unit_word(.ex_unit(cx$p$ex))))   # Round 119 (I-330): the role before the name, so an alias is not read as the other trait
  lor <- identical((cx$ce$scale %||% "")[1], "log_or"); u <- tryCatch({ i <- as.character(unlist(cx$p$out))[1]; if (startsWith(i, "lib:")) dataset_unit(library_recipe(sub("^lib:", "", i))) else "" }, error = function(e) "")
  w <- if (lor) "log odds" else if (grepl("^(SD|standard deviation)", u, ignore.case = TRUE)) "SD" else if (nzchar(u)) gsub("^2", "2", u, fixed = TRUE) else "units"
  sprintf("Effect on the outcome, %s (%s per allele)", cx$p$outName %||% "", w) }
#' Round 118 (I-108): method lines of the scatter plot that lie on top of each other (same intercept, slopes within 3%) get their own
#' line types and say so in the legend, so a legend entry is never without a visible line.
#' Round 134 (A-252): the intercept of a line of the scatter plot. MR-Egger and its bootstrap version save it as an estimate, the SIMEX and robust versions
#' as a diagnostic; NA when it was not saved (the line is then left out), 0 for methods without an intercept. The intercept of MR-GRIP belongs to another scale.
.line_intercept <- function(cx, m) { if (identical(m, "grip")) { k <- cx$kept; b <- cx$ce$estimate[cx$ce$method == "grip"]   # Round 134 (A-274): as TwoSampleMR::mr_scatter_plot
    if (is.null(k) || !length(b) || !is.finite(b[1])) return(NA_real_); s <- ifelse(k$bx < 0, -1, 1); w <- 1 / k$sy^2; ok <- is.finite(w) & is.finite(k$bx) & is.finite(k$by); return(if (any(ok)) sum((w * s * (k$by - b[1] * k$bx))[ok]) / sum(w[ok]) else NA_real_) }
  dn <- c(egger_simex = "simex_intercept", egger_rob = "egger_rob_intercept", rucker = "rucker_intercept")
  v <- if (m %in% c("egger", "egger_boot")) cx$est$estimate[cx$est$estimand == "pleiotropy_intercept" & cx$est$method == m] else if (m %in% names(dn)) unlist(lapply(Filter(function(d) identical(d$method, m) && identical(d$name, dn[[m]]), cx$pay$diagnostics %||% list()), function(d) d$value)) else 0
  v <- suppressWarnings(as.numeric(v)); if (length(v) && is.finite(v[1])) v[1] else NA_real_ }
.scatter_overlap <- function(ln, span = NULL) { if (length(ln) < 2) return(ln); lt <- c(3, 4, 5, 6, 2, 1); used <- vapply(ln, function(l) as.numeric(l$lty), 0)
  for (j in 2:length(ln)) for (i in seq_len(j - 1)) { a <- ln[[i]]; b <- ln[[j]]
    # Round 134 (A-252): in the figure two lines overlap when they are nowhere further apart than 1 percent of its height (span: the largest x and the height)
    if (if (is.null(span)) isTRUE(abs(a$a - b$a) < 1e-12 && abs(a$b - b$b) <= 0.03 * max(abs(a$b), abs(b$b), 1e-12)) else isTRUE(max(abs(a$a - b$a), abs(a$a - b$a + (a$b - b$b) * span[1])) <= 0.01 * span[2])) {
      if (!grepl("overlaps", ln[[j]]$name, fixed = TRUE)) ln[[j]]$name <- sprintf("%s (overlaps %s)", b$name, sub(" \\(overlaps.*$", "", a$name))
      if (ln[[j]]$lty %in% used[seq_len(j - 1)]) { nx <- setdiff(lt, used)[1]; if (!is.na(nx)) { ln[[j]]$lty <- nx; used[j] <- nx } } ; break } }
  ln }
.ex_unit <- function(id) tryCatch({ i <- ds_lib_id(as.character(unlist(id))[1]); if (!startsWith(i, "lib:")) "per unit" else { rc <- library_recipe(sub("^lib:", "", i)); u <- dataset_unit(rc); unit_phrase(if (!nzchar(u) && identical(rc$facts$kind, "binary")) "log odds" else u) } }, error = function(e) "per unit")
#' Round 116 (I-26): why the palindromic variants were dropped, after the harmonisation sentence.
.pal_reason_text <- function(m, L) {
  n <- as.integer(L$dropped_palindromic %||% 0L); if (n < 1L || is.null(L$pal_no_eaf_x)) return(m)
  why <- c(if (L$pal_no_eaf_x > 0) sprintf("%d because the exposure has no allele frequencies, so their strand could not be told", as.integer(L$pal_no_eaf_x)),
           if (L$pal_no_eaf_y > 0) sprintf("%d because the outcome has no allele frequency for them", as.integer(L$pal_no_eaf_y)),
           if (L$pal_maf > 0) sprintf("%d because their minor allele frequency was above 0.42", as.integer(L$pal_maf)))
  if (!length(why)) return(m)
  sub(.pal_drop_txt(n), sprintf("%s (%s)", .pal_drop_txt(n), paste(why, collapse = "; ")), m, fixed = TRUE)
}
#' Round 109: I2GX of a pair's kept instruments (Bowden 2016), from the report context.
simex_i2gx <- function(cx) tryCatch(feas_i2gx(cx$kept$bx, cx$kept$sx), error = function(e) NA_real_)
#' Round 109: the publication of a GWAS for the report: "(Willer, 2013; PMID 24097068)", from the OpenGWAS record or the PMID given at import.
gwas_cite <- function(s, lead = "") {
  if (is.null(s)) return(""); g <- function(k) { v <- s[[k]]; if (is.null(v) || !length(v) || is.na(v[[1]])) "" else { x <- trimws(as.character(v[[1]])); if (x %in% c("NA", "NULL", "None")) "" else x } }   # Round 117 (I-63): never "NA"
  a <- g("author"); if (!.cite_group(a)) a <- sub("[ ,].*$", "", a); y <- sub("\\.0+$", "", g("year")); p <- sub("^PMID:? *", "", g("pmid"), ignore.case = TRUE)
  parts <- c(paste(c(if (nzchar(a)) a, if (nzchar(y)) y), collapse = ", "), if (nzchar(p) && grepl("^[0-9]+$", p)) paste("PMID", p))
  parts <- parts[nzchar(parts)]; if (!length(parts)) "" else paste0(lead, "(", paste(parts, collapse = "; "), ")")
}

# ---- Round 109: further figures of every univariable pair ----
# MendelianRandomization's own mr_forest, mr_funnel and mr_plot (so the layout is the package's), the mode estimators' density
# (as mrrobust mrmodalplot), the MR-Egger plot with its confidence band (as mrrobust mreggerplot) and the SIMEX extrapolation (as
# mrrobust mreggersimex). Each is a list(key, files, caption); a figure that cannot be drawn is left out.
.MRF_METHODS <- c(ivw_mre = "ivw", smed = "median", wm = "wmedian", egger = "egger", maxlik = "maxlik", mbe = "mbe", mode = "mbe", conmix = "conmix")
#' Round 110: MendelianRandomization's mr_forest prints its plot itself (print(forest)), which opened R's default device and wrote Rplots.pdf
#' into the working folder. The package's plot calls run with a device that writes nothing; the device that was current stays current.
.fig_quiet <- function(expr) {
  prev <- grDevices::dev.cur(); grDevices::pdf(NULL); d <- grDevices::dev.cur()
  on.exit({ if (d %in% grDevices::dev.list()) grDevices::dev.off(d); if (prev > 1L && prev %in% grDevices::dev.list()) grDevices::dev.set(prev) }, add = TRUE)
  withCallingHandlers(expr, lifecycle_warning_deprecated = function(w) invokeRestart("muffleWarning"))   # Round 118 (I-87): ggplot2 4 deprecations raised inside MendelianRandomization's own plot code
}
#' Round 117 (I-57): what the run's SIMEX used, read from the pair's own script and analysis table: the variants in the table's row order
#' after the script's filters, B (simex_b) and the seed. NULL when the pair did not run MR-Egger with SIMEX.
simex_inputs <- function(pd) tryCatch({
  sc <- Sys.glob(file.path(pd, "02_scripts", "*_egger_simex.R"))[1]; d <- tryCatch(read_analysis_data(pd, "egger_simex"), error = function(e) NULL)   # Round 119 (I-397)
  if (is.na(sc) || is.null(d)) return(NULL); L <- readLines(sc, warn = FALSE)
  val <- function(k) { x <- grep(sprintf("^%s <- ", k), L, value = TRUE)[1]; if (is.na(x)) NA_real_ else suppressWarnings(as.numeric(sub("\\s.*$", "", sub(sprintf("^%s <- ", k), "", x)))) }
  seed <- val("seed"); B <- val("simex_b"); mf <- val("min_f"); if (!is.finite(seed) || !is.finite(B)) return(NULL)
  keep <- as.logical(d$mr_keep) %in% TRUE & is.finite(d$beta_x) & is.finite(d$beta_y) & is.finite(d$se_x) & is.finite(d$se_y) & d$se_y > 0
  d <- d[keep, , drop = FALSE]; if (is.finite(mf)) d <- d[(d$beta_x / d$se_x)^2 >= mf, , drop = FALSE]
  list(d = data.frame(bx = d$beta_x, sx = d$se_x, by = d$beta_y, sy = d$se_y), B = as.integer(B), seed = as.integer(seed))
}, error = function(e) NULL)
#' Round 119 (I-246): a long axis title is wrapped onto two lines to fit the figure (MendelianRandomization's "Genetic association with
#' Coronary heart disease" was cut off at "diseas"). The width per character is estimated from the restyled text size.
.fig_legend_mm <- function(g) { gt <- tryCatch({ done <- .measure_page(); on.exit(done()); ggplot2::ggplotGrob(g) }, error = function(e) NULL); if (is.null(gt)) return(c(w = 0, h = 0))
  b <- gt$grobs[which(gt$layout$name == "guide-box-bottom")]; if (!length(b) || !inherits(b[[1]], "gtable")) return(c(w = 0, h = 0))
  c(w = sum(grid::convertWidth(b[[1]]$widths, "mm", valueOnly = TRUE)), h = sum(grid::convertHeight(b[[1]]$heights, "mm", valueOnly = TRUE))) }
# The middle of the panel in mm from the left edge of a figure w_mm wide (NA when it cannot be measured).
.fig_panel_mm <- function(g, w_mm) tryCatch({ done <- .measure_page(); on.exit(done()); gt <- ggplot2::ggplotGrob(g)
  p <- gt$layout[grepl("^panel", gt$layout$name), , drop = FALSE]; w <- grid::convertWidth(gt$widths, "mm", valueOnly = TRUE); lf <- sum(w[seq_len(min(p$l) - 1L)]); rt <- sum(w[-seq_len(max(p$r))]); (lf + w_mm - rt) / 2 }, error = function(e) NA_real_)
#' Round 134 (A-131): the title wrapped to the room it really has. It starts at the panel unless the theme puts it at the plot, so beside long row names it
#' has much less than the width of the figure; its letters are measured, 3 percent wider for the PNG device.
#' Round 134 (A-137): strwrap never splits a word, so a long name without spaces (a metabolite, a protein complex) ran past both edges of the figure. A word that
#' is longer than the line is split where the line is full, as the boxes of the study design do.
.wrap_n <- function(s, n) { n <- max(4L, as.integer(floor(n))); s <- gsub("[[:space:]\u200b]+", " ", as.character(s), perl = TRUE); s <- gsub(sprintf("([^ ]{%d})(?=[^ ])", n - 1L), "\\1 ", s, perl = TRUE); strwrap(s, n) }
#' Round 134 (A-138): the title and the x title take their room from the panel. With a long trait name the title had eight lines at 75 mm and the panel was
#' pressed to a few millimetres. Every line after the second makes the figure higher.
.fig_extra_mm <- function(g, title = NULL) tryCatch({ th <- ggplot2::theme_get() + g$theme; nl <- function(z) if (is.character(z) && length(z) == 1L && !is.na(z)) length(strsplit(z, "\n", fixed = TRUE)[[1]]) else 0L
  mm <- function(e, z) { q <- tryCatch(as.numeric(ggplot2::calc_element(e, th)$size), error = function(x) 11); max(0, nl(z) - 2L) * 1.25 * 0.3528 * (if (length(q) == 1L && is.finite(q)) q else 11) }
  ceiling(mm("plot.title", title %||% g$labels$title) + mm("axis.title.x", g$labels$x)) }, error = function(e) 0)
#' Round 134 (A-293): wraps a title and keeps the whole text with it, so that a second wrap starts from the text and not from the lines of the first
#' one: a long word split over two lines came back with a blank inside it.
.wrap_txt <- function(s, n) { o <- attr(s, "src", exact = TRUE); if (is.null(o)) o <- gsub("\n", " ", as.character(s), fixed = TRUE); structure(paste(.wrap_n(o, n), collapse = "\n"), src = o) }
.fig_title_fit <- function(g, w_mm) tryCatch({ s <- g$labels$title; if (!is.character(s) || length(s) != 1L || is.na(s) || !nzchar(s)) return(g)
  th <- ggplot2::theme_get() + g$theme; el <- ggplot2::calc_element("plot.title", th); done <- .measure_page(); on.exit(done()); gt <- ggplot2::ggplotGrob(g); w <- grid::convertWidth(gt$widths, "mm", valueOnly = TRUE)
  k <- gt$layout[gt$layout$name == "title", , drop = FALSE]; if (nrow(k) != 1L) return(g)
  room <- w_mm - sum(w[seq_len(k$l - 1L)]) - 2; wd <- function(z) 1.03 * grid::convertWidth(grid::grobWidth(grid::textGrob(z, gp = grid::gpar(fontsize = el$size, fontface = el$face %||% "plain", fontfamily = el$family %||% ""))), "mm", valueOnly = TRUE)
  if (wd(s) <= room) return(g); n <- max(nchar(strsplit(s, "\n", fixed = TRUE)[[1]]))
  while (n > 12L) { n <- n - 1L; z <- .wrap_txt(s, n); if (wd(z) <= room) break }
  g + ggplot2::labs(title = z) }, error = function(e) g)
.fig_wrap_labs <- function(g, w_mm, h_mm) {
  if (!inherits(g, "ggplot")) return(g)
  lb <- tryCatch(g$labels, error = function(e) NULL); if (is.null(lb)) return(g); h0 <- h_mm
  cw <- 0.55 * (11 * w_mm / 185.2) * 0.3528
  # Round 134 (A-064): figures with text of a fixed size (the mrrobust and Knigge layouts): the real letter size counts, and a legend wider
  # than the figure is stacked; below 120 mm the title, the y label and the legend were cut off
  { th <- tryCatch(ggplot2::theme_get() + g$theme, error = function(e) NULL); sz <- function(e, d) { z <- tryCatch(ggplot2::calc_element(e, th)$size, error = function(x) NULL); if (is.null(z)) d else as.numeric(z) }
    cw <- max(cw, 0.55 * sz("axis.title.y", 0) * 0.3528); tw <- 0.52 * sz("plot.title", 0) * 0.3528
    if (is.character(lb$title) && length(lb$title) == 1L && tw > 0 && max(nchar(strsplit(lb$title, "\n", fixed = TRUE)[[1]])) > 0.8 * w_mm / tw) g <- g + ggplot2::labs(title = .wrap_txt(lb$title, max(12L, floor(0.8 * w_mm / tw))))
    lw <- .fig_legend_mm(g); if (lw[["w"]] > w_mm - 4) { g <- g + ggplot2::theme(legend.box = "vertical", legend.margin = ggplot2::margin(0, 0, 0, 0), legend.spacing.y = grid::unit(1, "pt")); lw <- .fig_legend_mm(g) }
    h_mm <- (h_mm - lw[["h"]]) * 0.8 }
  wrap <- function(s, avail) if (is.character(s) && length(s) == 1L && nchar(s) > avail) paste(.wrap_n(s, max(12L, floor(avail))), collapse = "\n") else NULL
  y <- wrap(lb$y, 0.8 * h_mm / cw); if (!is.null(y)) g <- g + ggplot2::labs(y = y)
  # Round 134 (A-085): the x title is centred on the panel, not on the figure: beside long row names it ran past the right edge. The width is measured at every figure width (at 120 mm a title still touched the edge)
  # Round 134 (A-124): a number at the end of the x axis is centred on its tick: half of it lies outside the panel and needs room at the right
  g <- tryCatch({ mg <- as.numeric(grid::convertUnit(ggplot2::calc_element("plot.margin", ggplot2::theme_get() + g$theme), "pt")); if (length(mg) != 4L || !all(is.finite(mg))) mg <- rep(5.5, 4L)
    g + ggplot2::theme(plot.margin = ggplot2::margin(mg[1], max(mg[2], 2 + 0.6 * 5 * sz("axis.text.x", 8.8) / 2), mg[3], mg[4])) }, error = function(e) g)
  # Round 134 (A-181): the title and the x title take height from the panel, so a long y title is wrapped again to the height it really has, and the x title once more if the panel moved
  fx <- function(g) { xw <- 0.85 * w_mm; pc <- .fig_panel_mm(g, w_mm); if (is.finite(pc)) { sd <- min(pc, w_mm - pc); xw <- min(xw, 1.9 * sd); if (.fig_legend_mm(g)[["w"]] > 1.9 * sd) g <- g + ggplot2::theme(legend.location = "plot") }
    x <- wrap(lb$x, xw / cw); if (!is.null(x)) g <- g + ggplot2::labs(x = x); .fig_title_fit(g, w_mm) }
  g <- fx(g); for (i in 1:2) { y0 <- g$labels$y; g <- .fig_ylab_fit(g, lb$y, h0); if (identical(y0, g$labels$y)) break; g <- fx(g) }
  g }
.fig_ylab_fit <- function(g, y, h_mm) tryCatch({ if (!is.character(y) || length(y) != 1L || is.na(y) || !nzchar(y)) return(g)
  el <- ggplot2::calc_element("axis.title.y", ggplot2::theme_get() + g$theme); done <- .measure_page(); on.exit(done()); gt <- ggplot2::ggplotGrob(g); h <- grid::convertHeight(gt$heights, "mm", valueOnly = TRUE)
  p <- gt$layout[grepl("^panel", gt$layout$name), , drop = FALSE]; if (!nrow(p)) return(g); top <- sum(h[seq_len(min(p$t) - 1L)]); mid <- (top + h_mm - sum(h[-seq_len(max(p$b))])) / 2; room <- 2 * min(mid, h_mm - mid) - 2
  wd <- function(z) 1.03 * grid::convertWidth(grid::grobWidth(grid::textGrob(z, gp = grid::gpar(fontsize = el$size, fontface = el$face %||% "plain", fontfamily = el$family %||% ""))), "mm", valueOnly = TRUE)
  now <- g$labels$y; if (wd(now) <= room) return(g); n <- max(nchar(strsplit(now, "\n", fixed = TRUE)[[1]])); z <- now
  while (n > 8L) { n <- n - 1L; z <- paste(.wrap_n(gsub("\n", " ", y, fixed = TRUE), n), collapse = "\n"); if (wd(z) <= room) break }
  g + ggplot2::labs(y = z) }, error = function(e) g)
#' Round 119 (I-344): one package note naming the extra figures of a pair that could not be drawn, with the reasons (they were left out
#' without a word). character(0) when every figure was drawn.
.fig_fail_note <- function(cx, fl) { if (!length(fl)) return(character())
  sprintf("%d extra figure%s of %s -> %s could not be drawn on this computer and %s left out: %s.", length(fl), if (length(fl) == 1L) "" else "s", cx$p$exName %||% "?", cx$p$outName %||% "?", if (length(fl) == 1L) "is" else "are",
    paste(vapply(fl, function(x) sprintf("%s (%s)", x$key, x$msg), ""), collapse = "; ")) }
.fig_reason <- function(m) if (grepl("bw.*not positive", m)) "at least half of the variants give the same ratio estimate, so the mode-based density has no width" else if (grepl("error in evaluating the argument|subscript out of bounds", m)) "the package MendelianRandomization cannot fit all the estimators of this figure to these variants" else m   # Round 134 (A-139)
#' Round 134 (A-259): for a binary outcome the axis of these figures says that the estimates are log odds ratios (only the caption said so).
.lor_axis <- function(g, lor) { x <- if (inherits(g, "ggplot")) tryCatch(g$labels$x, error = function(e) NULL); if (!isTRUE(lor) || !is.character(x) || length(x) != 1L) return(g)
  z <- sub("(ratio estimate)", "(ratio estimate, log odds ratio)", sub("^Causal estimate \\(", "Causal estimate, log odds ratio (", x), fixed = TRUE); if (identical(z, x)) g else g + ggplot2::labs(x = z) }
extra_figures <- function(cx, pk, tag, wmm, ci_level = 0.95) {
  k <- cx$kept; if (is.null(k) || nrow(k) < 3L) return(list())
  if (!requireNamespace("MendelianRandomization", quietly = TRUE) || !requireNamespace("ggplot2", quietly = TRUE)) return(list())
  mri <- MendelianRandomization::mr_input(bx = k$bx, bxse = k$sx, by = k$by, byse = k$sy, snps = k$id, exposure = .one_line(cx$p$exName), outcome = .one_line(cx$p$outName))
  al <- 1 - ci_level; out <- list(); ran <- unique(cx$ce$method %||% character())
  # Round 119 (I-331, I-333): each figure that shows a different set of methods from the main analysis says so, with the count
  sel <- if (length(ran) > 8L) sprintf("the %d methods of the main analysis (Table 1)", length(ran)) else sprintf("the %d method%s of the main analysis (%s)", length(ran), if (length(ran) == 1L) "" else "s", paste(vapply(ran, function(m) if (m %in% names(.short)) as.character(.short[[m]]) else m, ""), collapse = ", "))
  fails <- list(); ftry <- function(key, expr) tryCatch(expr, error = function(e) { fails[[length(fails) + 1L]] <<- list(key = key, msg = .fig_reason(conditionMessage(e))); NULL })   # Round 119 (I-344): a figure that cannot be drawn is named with the reason, not dropped without a word
  put <- function(key, h, g, cap) { g <- .lor_axis(g, identical(as.character(cx$ce$scale %||% "")[1], "log_or")); if (wmm < 120 && key %in% c("mregger", "mregger_simex", "knigge_mr_plot", "knigge_funnel_ivw", "knigge_funnel_egger")) h <- h + 30; g0 <- g; g <- .fig_wrap_labs(g0, wmm, h); ex <- .fig_extra_mm(g, if (identical(key, "knigge_mr_plot")) kn$title else NULL); if (ex > 0) { h <- min(240, h + ex); g <- .fig_wrap_labs(g0, wmm, h) }; bd <- NULL; rn <- function() { grid::grid.newpage(); if (is.null(bd)) bd <<- ggplot2::ggplot_build(g); grid::grid.draw(ggplot2::ggplot_gtable(bd)) }   # Round 119 (Phase D): the plot data are built once for the three devices; the layout is made on each device, as print does
    attr(rn, "rec") <- function() print(g); f <- .fig_write(file.path(pk, "figures", paste0(tag, "_", key)), wmm, h, rn); er <- attr(f, "err")
    if (!any(grepl("[.](svg|png)$", f))) fails[[length(fails) + 1L]] <<- list(key = key, msg = paste(c("no SVG or PNG could be drawn", unlist(er)), collapse = ": "))
    if (length(f)) out[[length(out) + 1L]] <<- list(key = key, files = as.character(f), caption = if (identical(as.character(cx$ce$scale %||% "")[1], "log_or") && !grepl("log odds|odds ratio", cap)) paste(cap, "Effects on the outcome are log odds ratios.") else cap, h = h) }
  pc <- .pct(ci_level); nm <- sprintf("%s on %s", cx$p$exName, cx$p$outName)
  fr <- .forest_rows(k)
  g <- ftry("mr_forest_variants", .fig_quiet(mrf_variants_plot(mri, al, wmm, cx$ce, k$id[fr])))
  if (!is.null(g)) put("mr_forest_variants", max(60, 20 + 3.2 * length(fr)), g, paste0(sprintf("Variant forest plot (MendelianRandomization mr_forest) of %s: the ratio estimate of each variant with its %s confidence interval, ordered by estimate, and the IVW estimate (diamond).", nm, pc), .forest_rows_txt(nrow(k))))
  mm <- unique(unname(.MRF_METHODS[intersect(names(.MRF_METHODS), ran)]))
  g <- if (length(mm)) ftry("mr_forest_methods", .fig_quiet(.fig_seeded(mrf_methods_plot(mri, al, mm, wmm, cx$ce)))) else NULL
  if (!is.null(g)) { drawn <- unique(unname(.MRF_LABELS[as.character(g$data$snps)])); gone <- setdiff(mm, drawn); gn <- names(.MRF_LABELS)[match(gone, .MRF_LABELS)]   # Round 136 (A-533): ConMix with an interval of two ranges cannot be drawn by the package, and the caption counted it
    put("mr_forest_methods", round(wmm / 1.617), g, sprintf("Methods forest plot (drawn with MendelianRandomization mr_forest) of %s: the saved estimate and %s confidence interval of each method that MendelianRandomization can draw among those run, %d of %s; the main forest plot has all of them.%s", nm, pc, length(drawn), sel, if (length(gone)) sprintf(" Not drawn here, because the function of the package stops on these data: %s.", paste(sub(" estimate$", "", gn), collapse = ", ")) else "")) }
  g <- ftry("mr_funnel", .fig_quiet(mrf_restyle(MendelianRandomization::mr_funnel(mri, CI = TRUE), wmm)))
  if (!is.null(g)) g <- .dense_layers(g, nrow(k))
  if (!is.null(g)) put("mr_funnel", round(wmm / 1.617), g, sprintf("Funnel plot (MendelianRandomization mr_funnel) of %s: each variant's ratio estimate (x) against its precision, |beta_x| / se_y (y), with 95%% intervals; solid line at zero, dashed line at the IVW estimate. It differs from the other funnel plot of this pair, which has the standard error on a reversed axis.", nm))
  g <- ftry("mr_plot", .fig_quiet(mrf_restyle(MendelianRandomization::mr_plot(mri, interactive = FALSE, labels = FALSE, line = "ivw", orientate = TRUE), wmm)))
  if (!is.null(g)) g <- .dense_layers(g, nrow(k))
  if (!is.null(g)) put("mr_plot", round(wmm / 1.617), g, sprintf("Scatter plot (MendelianRandomization mr_plot) of %s, variants oriented to a positive effect on the exposure, with 95%% error bars on both axes and the IVW line (variant labels are in the supplement tables).", nm))
  mro <- MendelianRandomization::mr_input(bx = abs(k$bx), bxse = k$sx, by = k$by * sign(k$bx), byse = k$sy, snps = k$id, exposure = .one_line(cx$p$exName), outcome = .one_line(cx$p$outName))   # Round 117 (I-59): oriented, as the other scatter plots
  open_fit <- FALSE   # Round 134 (A-418): the package stops its robust fits after 500 steps; the caption says so when that was not enough
  g <- ftry("mr_allmethods", .key_below(.fig_quiet(mrf_restyle(.show_intercepts(MendelianRandomization::mr_plot(withCallingHandlers(.fig_seeded(MendelianRandomization::mr_allmethods(mro, method = "all", alpha = al)), warning = function(w) if (grepl("converge", conditionMessage(w), fixed = TRUE)) { open_fit <<- TRUE; invokeRestart("muffleWarning") }), interactive = FALSE), mro@betaY), wmm)), wmm))   # fixed random state: the robust fits sample at random
  if (!is.null(g)) g <- .own_lines(g)
  if (!is.null(g)) put("mr_allmethods", round(wmm / 1.617) + if (wmm < 110) 28 else 0, g, paste0(sprintf("All-methods plot (MendelianRandomization mr_allmethods, method = \"all\", and mr_plot) of %s, variants oriented to a positive effect on the exposure: one line per estimator (medians, IVW and MR-Egger with their penalised and robust versions). These estimators are recomputed by MendelianRandomization with its defaults for this figure only; they are not %s, whose results are in the tables and the main forest plot, and they can differ from them.", nm, sel), if (open_fit) " With these few variants a robust regression of the package did not converge in the 500 steps it allows, so the lines of the robust estimators are approximate." else ""))
  if (any(c("mode", "smode", "smode_nome", "wmode_nome", "mbe") %in% ran)) { g <- ftry("mode_density", mode_density_plot(k)); if (!is.null(g)) put("mode_density", round(wmm * 0.6), g, sprintf("Density of the single-variant ratio estimates of %s (as mrrobust mrmodalplot), smoothed with bandwidth multipliers phi = 0.25, 0.5 and 1; the mode-based estimates are the peaks [Hartwig 2017].", nm)) }
  if (any(c("egger", "radegger", "egger_simex", "egger_boot", "egger_rob") %in% ran)) { g <- ftry("mregger", .dense_layers(egger_plot(k, ci_level), nrow(k))); if (!is.null(g)) put("mregger", round(wmm * 0.6), g, sprintf("MR-Egger plot of %s (as mrrobust mreggerplot): variants oriented to a positive effect on the exposure with %s confidence intervals, the MR-Egger line with its own intercept and the shaded %s confidence band.", nm, pc, pc)) }
  kn <- ftry("knigge", knigge_figures(k, sprintf("%s ~ %s", cx$p$outName, cx$p$exName), wmm, cx$settings$ivw_model, ci_level))   # Round 109: item 11
  if (!is.null(kn)) { qn <- if (isTRUE(kn$n_flag == 0L)) "No variant's contribution to Cochran's Q exceeds the chi-squared cut-off at 0.05 / k (MR Studio's Q step), so none is flagged and the lines after Q filtering match those before." else if (isTRUE(kn$n_left == 0L)) sprintf("The contribution of %d of the %d variants to Cochran's Q exceeds the chi-squared cut-off at 0.05 / k (MR Studio's Q step). Fewer than three variants would be left without them, so none is left out and the lines after Q filtering match those before.", kn$n_flag, nrow(k)) else sprintf("Flagged as red squares (in the forest plot as red rows): the %d %s whose contribution to Cochran's Q exceeds the chi-squared cut-off at 0.05 / k (MR Studio's Q step); the lines after Q filtering leave %s out.", kn$n_flag, if (kn$n_flag == 1L) "variant" else "variants", if (kn$n_flag == 1L) "it" else "them")
    qn <- paste(qn, sprintf("@LINES@ The estimators of this figure are fixed; they are not %s. Q filtering is used for this figure only: the primary estimate keeps every variant. A variant's first-order contribution to Q is its squared standardised residual, (ratio estimate - IVW)^2 / SE(ratio)^2, not its distance from the line; the cut-off at 0.05 / k is that of radial IVW with first-order weights and a Bonferroni level; with other settings of the radial methods the two lists can differ.@IVW@", sel))
    qf <- function(l, iw = TRUE) sub("@LINES@", l, sub("@IVW@", if (iw) .ivw_word(cx$settings$ivw_model) else "", qn, fixed = TRUE), fixed = TRUE); four <- "It shows four estimates: IVW and MR-Egger, each before and after Q filtering."
    put("knigge_mr_plot", round(wmm * 0.85) + 8 + (if (wmm < 90) 12 else 0), kn$fig5, sprintf("MR plot of %s (layout of mr.plot, matthijsknigge/mendelianrandomization, redrawn): variant effects with 95%% error bars on both axes, coloured by the size of the ratio z (without its sign), with IVW and MR-Egger lines before and after Q filtering, marginal densities and rug marks. %s", nm, qf(four)))
    put("knigge_forest", max(60, round(25 + 4 * (length(fr) + 4))), kn$fig6, sprintf("Forest plot of %s (layout of mr.forest.plot, redrawn): each variant's ratio estimate with its %s confidence interval, IVW and MR-Egger%s at the top, their %s intervals shaded and a dotted line at zero.%s %s", nm, pc, if (isTRUE(kn$n_flag == 0L) || isTRUE(kn$n_left == 0L)) "" else " before and after Q filtering", pc, .forest_rows_txt(nrow(k)), qf(four)))
    put("knigge_funnel_ivw", round(wmm * 0.75), kn$fig7, sprintf("Funnel plot for IVW of %s (layout of mr.funnel.plot, redrawn): ratio estimate against its standard error (reversed axis) with funnel limits around the IVW estimate before and after Q filtering: dotted lines at 1.96 standard errors (95%% limits), dashed lines at 3.29 standard errors (99.9%% limits), the area outside them in grey; darker points have a larger ratio z. %s", nm, qf("It shows the IVW estimate before and after Q filtering.")))
    put("knigge_funnel_egger", round(wmm * 0.75), kn$fig8, sprintf("Funnel plot for MR-Egger of %s (layout of mr.funnel.plot, redrawn), as the IVW funnel plot around the MR-Egger estimate, with the same limits (dotted 95%%, dashed 99.9%%). %s", nm, qf("It shows the MR-Egger estimate before and after Q filtering.", FALSE))) }
  if ("egger_simex" %in% ran && !is.null(cx$simex_in)) { g <- ftry("mregger_simex", simex_plot(cx$simex_in$d, cx$simex_in$B, cx$simex_in$seed)); if (!is.null(g)) put("mregger_simex", round(wmm * 0.6), g, sprintf("SIMEX for MR-Egger of %s (as mrrobust mreggersimex): the MR-Egger slope (left) and intercept (right) against lambda; open circle the original estimate, dots the simulated estimates, solid line the quadratic fit, dashed line its extrapolation to lambda = -1 and cross the SIMEX estimate, the value in the results (drawn from the analysis's own data, model, %d simulations per step and seed).", nm, cx$simex_in$B)) }
  attr(out, "failed") <- fails
  out
}
# ---- Round 110: figures of every multivariable pair (item 12) ----
#' The variants of a multivariable pair as its methods used them: every exposure and the outcome present, kept by harmonisation (as .mv_core).
.mv_fig_data <- function(h, p) {
  d <- tryCatch(read_analysis_data(file.path(h$dir, "03_pairs", p$folder)), error = function(e) NULL); if (is.null(d)) return(NULL)   # Round 119 (I-397)
  K <- sum(grepl("^beta_x_[0-9]+$", names(d))); if (K < 2L) return(NULL)
  bxn <- sprintf("beta_x_%d", seq_len(K)); sxn <- sprintf("se_x_%d", seq_len(K)); keep <- if ("mr_keep" %in% names(d)) as.logical(d$mr_keep) %in% TRUE else rep(TRUE, nrow(d))
  use <- keep & is.finite(d$beta_y) & is.finite(d$se_y) & d$se_y > 0 & stats::complete.cases(d[, c(bxn, sxn)])
  d <- d[use, c("variant_id", bxn, sxn, "beta_y", "se_y"), drop = FALSE]; rownames(d) <- NULL; d
}
#' The MendelianRandomization MRMVInput of a multivariable pair (cx$mvdat), with the exposure labels of the pair.
.one_line <- function(x) if (is.character(x)) trimws(gsub("[[:space:]\u200b]+", " ", x, perl = TRUE)) else x   # Round 134 (A-294): a line break or a tab in a trait name became a gap in the axis title
.mv_mri <- function(cx) {
  d <- cx$mvdat; K <- sum(grepl("^beta_x_[0-9]+$", names(d))); labs <- as.character(cx$labels %||% character()); if (length(labs) != K) labs <- sprintf("Exposure %d", seq_len(K))
  MendelianRandomization::mr_mvinput(bx = as.matrix(d[, sprintf("beta_x_%d", seq_len(K)), drop = FALSE]), bxse = as.matrix(d[, sprintf("se_x_%d", seq_len(K)), drop = FALSE]),
    by = d$beta_y, byse = d$se_y, snps = d$variant_id, exposure = .one_line(labs), outcome = .one_line(cx$p$outName %||% "the outcome"))
}
#' Round 110a: per-variant contributions to Cochran's Q of MVMR-IVW from the variants of a multivariable pair (cx$mvdat), largest first, with
#' the total, its degrees of freedom and P, and the Bonferroni cut-off (chi-squared 1 df at 0.05 / n).
mv_q_contrib <- function(d) {
  K <- sum(grepl("^beta_x_[0-9]+$", names(d))); bx <- as.matrix(d[, sprintf("beta_x_%d", seq_len(K)), drop = FALSE]); n <- nrow(d); if (n <= K) return(NULL)
  b <- stats::coef(stats::lm(d$beta_y ~ bx - 1, weights = d$se_y^-2)); q <- as.numeric((d$beta_y - bx %*% b)^2 / d$se_y^2); o <- order(-q)
  list(rows = data.frame(variant_id = as.character(d$variant_id[o]), q = q[o], share = q[o] / sum(q), stringsAsFactors = FALSE), total = sum(q), df = n - K, n = n,
       p = stats::pchisq(sum(q), n - K, lower.tail = FALSE), cut = stats::qchisq(1 - 0.05 / n, 1))
}
#' MendelianRandomization's mr_plot of an MRMVInput (static): each variant's association with the outcome against its fitted value from
#' the MVMR-IVW model (by regressed on all bx, through the origin, weights se_y^-2), 95% error bars on both axes (the horizontal ones are the
#' confidence interval of the fitted value) and the line through the origin with gradient 1. Same list(key, files, caption) as extra_figures.
mv_extra_figures <- function(cx, pk, tag, wmm, ci_level = 0.95) {
  d <- cx$mvdat; if (is.null(d) || nrow(d) < 3L) return(list())
  if (!requireNamespace("MendelianRandomization", quietly = TRUE) || !requireNamespace("ggplot2", quietly = TRUE)) return(list())
  mvi <- .mv_mri(cx); out <- list()
  fails <- list(); ftry <- function(key, expr) tryCatch(expr, error = function(e) { fails[[length(fails) + 1L]] <<- list(key = key, msg = .fig_reason(conditionMessage(e))); NULL })   # Round 119 (I-344): a figure that cannot be drawn is named with the reason, not dropped without a word
  put <- function(key, h, g, cap) { g <- .lor_axis(g, identical(as.character(cx$ce$scale %||% "")[1], "log_or")); if (wmm < 120 && key %in% c("mregger", "mregger_simex", "knigge_mr_plot", "knigge_funnel_ivw", "knigge_funnel_egger")) h <- h + 30; g0 <- g; g <- .fig_wrap_labs(g0, wmm, h); ex <- .fig_extra_mm(g, if (identical(key, "knigge_mr_plot")) kn$title else NULL); if (ex > 0) { h <- min(240, h + ex); g <- .fig_wrap_labs(g0, wmm, h) }; bd <- NULL; rn <- function() { grid::grid.newpage(); if (is.null(bd)) bd <<- ggplot2::ggplot_build(g); grid::grid.draw(ggplot2::ggplot_gtable(bd)) }   # Round 119 (Phase D): the plot data are built once for the three devices; the layout is made on each device, as print does
    attr(rn, "rec") <- function() print(g); f <- .fig_write(file.path(pk, "figures", paste0(tag, "_", key)), wmm, h, rn); er <- attr(f, "err")
    if (!any(grepl("[.](svg|png)$", f))) fails[[length(fails) + 1L]] <<- list(key = key, msg = paste(c("no SVG or PNG could be drawn", unlist(er)), collapse = ": "))
    if (length(f)) out[[length(out) + 1L]] <<- list(key = key, files = as.character(f), caption = if (identical(as.character(cx$ce$scale %||% "")[1], "log_or") && !grepl("log odds|odds ratio", cap)) paste(cap, "Effects on the outcome are log odds ratios.") else cap, h = h) }
  g <- ftry("mvmr_plot", .fig_quiet(mrf_restyle(MendelianRandomization::mr_plot(mvi, interactive = FALSE, error = TRUE, line = TRUE, orientate = FALSE, labels = FALSE), wmm)))
  if (!is.null(g)) { g <- g + ggplot2::theme(axis.title = ggplot2::element_text(size = min(11, max(7, 11 * wmm / 140)))) }   # the axis titles of the package are long: put() wraps them
  if (!is.null(g)) put("mvmr_plot", round(wmm * 0.75), g, sprintf("Multivariable scatter plot (MendelianRandomization mr_plot of the multivariable input) of %s on %s, %d variants: each variant's association with the outcome (y) against its fitted value from the MVMR-IVW model of all exposures (x), with 95%% error bars on both axes (horizontal: the confidence interval of the fitted value) and the line through the origin with gradient 1. Variants far from the line fit the model poorly. Variant labels are in the supplementary data.",
    paste(mvi@exposure, collapse = ", "), mvi@outcome, nrow(d)))
  # Round 110a: each variant's contribution to Cochran's Q of MVMR-IVW (as the Results table "Which variants drive the heterogeneity?"):
  # q_j = (beta_y - sum_k b_k beta_x_k)^2 / se_y^2 with b the MVMR-IVW estimate (first-order weights, as mr_mvivw); about chi-squared 1 df
  # each without heterogeneity, so the Bonferroni cut-off at 0.05 / n marks the outlying variants. At most the 30 largest are drawn.
  qd <- ftry("mvmr_q", mv_q_contrib(d))
  if (!is.null(qd)) { top <- utils::head(qd$rows, 30L); top$variant_id <- factor(top$variant_id, rev(top$variant_id)); top$over <- top$q > qd$cut
    # Round 134 (A-254): one very large contribution hid the others above the cut-off, so each bar has its number, red above the cut-off
    top$txt <- vapply(top$q, function(v) if (v >= 100) format(round(v), big.mark = ",", scientific = FALSE) else formatC(v, digits = 1, format = "f"), "")
    nl <- floor(0.25 * wmm); sh <- function(z) ifelse(nchar(z) > nl, paste0(substr(z, 1L, nl - 9L), "...", substring(z, nchar(z) - 5L)), z)   # Round 134 (A-278): a very long variant name left no room for the bars
    g <- ggplot2::ggplot(top, ggplot2::aes(q, variant_id, fill = over)) + ggplot2::scale_y_discrete(labels = sh) + ggplot2::geom_col(width = 0.7) + ggplot2::geom_text(ggplot2::aes(label = txt), hjust = -0.2, size = 2.1, colour = ifelse(top$over, "#c0392b", "grey25")) + ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, { t <- 1.3 * max(nchar(top$txt)) + 2; max(0.08, t / max(5, wmm - 8 - 1.7 * min(nl, max(nchar(as.character(top$variant_id)))) - t)) }))) + ggplot2::geom_vline(xintercept = qd$cut, linetype = 2, linewidth = 0.4) +
      ggplot2::scale_fill_manual(NULL, values = c(`FALSE` = "#4682b4", `TRUE` = "#c0392b"), labels = c(`FALSE` = "Below the cut-off", `TRUE` = "Above the cut-off"), drop = FALSE) +
      ggplot2::labs(x = "Contribution to Cochran's Q (MVMR-IVW)", y = NULL) + ggplot2::theme_bw(base_size = 9) + ggplot2::theme(legend.position = "bottom", panel.grid.major.y = ggplot2::element_blank())
    put("mvmr_q", max(60, round(22 + 3.6 * nrow(top))), g, sprintf("Contribution of each variant to Cochran's Q of MVMR-IVW for %s on %s (the %d largest of %d variants): (beta_y minus the fitted value)^2 / se_y^2, with its value beside the bar. Total Q = %s on %d degrees of freedom (P %s). Dashed line: the Bonferroni cut-off, the chi-squared (1 df) quantile at 0.05 / %d = %s; variants beyond it (red, %d) disagree with the model more than chance allows. Heterogeneity is reported, not removed.",
      paste(mvi@exposure, collapse = ", "), mvi@outcome, nrow(top), qd$n, formatC(qd$total, digits = 1, format = "f"), qd$df, .peq(qd$p, function(z) format(signif(z, 3))), qd$n, formatC(qd$cut, digits = 2, format = "f"), sum(qd$rows$q > qd$cut))) }
  # Round 110a: radial MVMR (RMVMR, Spiller, Bowden and Sanderson; optional package): each exposure's variants on the radial scale, without
  # and with correction for the other exposures, coloured by exposure. Drawn when RMVMR is installed.
  if (requireNamespace("RMVMR", quietly = TRUE)) {
    rp <- ftry("mvmr_radial", .fig_quiet(suppressMessages(suppressWarnings({ fit <- RMVMR::ivw_rmvmr(mvi, summary = FALSE); RMVMR::plot_rmvmr(mvi, fit) }))))
    nm <- function(g) if (is.null(g)) NULL else .radial_key(mrf_restyle(g, wmm), mvi@exposure, wmm)   # the exposures by name (RMVMR writes Exposure_1, ...)
    rp$p1 <- nm(rp$p1); rp$p2 <- nm(rp$p2)
    sw <- sprintf("RMVMR %s; Spiller, Bowden, Sanderson and Palmer; github.com/WSpiller/RMVMR", as.character(utils::packageVersion("RMVMR")))   # Round 110b: the software, named (no published paper to cite yet)
    if (!is.null(rp$p1)) put("mvmr_radial", round(wmm * 0.75) + ceiling(.fig_legend_mm(rp$p1)[["h"]]), rp$p1, sprintf("Radial MVMR plot without correction (plot_rmvmr of %s) of %s on %s: for each exposure, its variants (F > 10) on the radial scale, sqrt(W_j) against beta_j sqrt(W_j), with the exposure's line; variants far from their line contribute most to heterogeneity.", sw, paste(mvi@exposure, collapse = ", "), mvi@outcome))
    if (!is.null(rp$p2)) put("mvmr_radial_corrected", round(wmm * 0.75) + ceiling(.fig_legend_mm(rp$p2)[["h"]]), rp$p2, sprintf("Radial MVMR plot with correction (plot_rmvmr of %s) of %s on %s: each variant's estimate corrected for its associations with the other exposures, on the radial scale and coloured by the exposure it was chosen for.", sw, paste(mvi@exposure, collapse = ", "), mvi@outcome)) }
  attr(out, "failed") <- fails
  out
}
#' Round 110: the interactive versions of MendelianRandomization's mr_plot (the package's default, interactive = TRUE: plotly, the variant
#' named on hover) for the Results screen; the package and the report keep the static figures. Each is list(key, caption, json), json the
#' plotly figure (plotly::plotly_json). A univariable pair gets the scatter plot (as the static mr_plot figure: oriented, IVW line), a
#' multivariable pair the plot of the outcome associations against the fitted values. mr_allmethods has no interactive version.
interactive_figures <- function(cx) {
  if (!requireNamespace("MendelianRandomization", quietly = TRUE) || !requireNamespace("plotly", quietly = TRUE)) return(list())
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)   # ggplotly measures text on a device; none is left open or written
  one <- function(key, p, cap) { j <- tryCatch(as.character(plotly::plotly_json(p, jsonedit = FALSE)), error = function(e) NULL); if (is.null(j)) NULL else list(key = key, caption = cap, json = j) }
  # the hover text has the two numbers of the point beside the name of the variant; if the figure of the package is built in another way it stays as it is
  tip <- function(p, ids, xl) tryCatch({ b <- plotly::plotly_build(p); b$x$data <- lapply(b$x$data, function(tr) { tx <- as.character(unlist(tr$text)); x <- suppressWarnings(as.numeric(unlist(tr$x))); y <- suppressWarnings(as.numeric(unlist(tr$y)))
      if (length(tx) && length(tx) == length(x) && length(x) == length(y) && all(tx %in% ids)) tr$text <- sprintf("%s<br>%s %s<br>beta outcome %s", tx, xl, .ip_fmt(x), .ip_fmt(y)); tr }); b }, error = function(e) p)
  out <- if (isTRUE(cx$mv)) { d <- cx$mvdat; if (is.null(d) || nrow(d) < 3L) list() else { mvi <- .mv_mri(cx)
      list(one("mvmr_plot_interactive", tip(MendelianRandomization::mr_plot(mvi, interactive = TRUE, error = TRUE, line = TRUE, orientate = FALSE), as.character(mvi@snps), "fitted value"),
        sprintf("Interactive multivariable scatter plot (MendelianRandomization mr_plot, interactive) of %s on %s: hover a point for the variant; outcome association against its fitted value from MVMR-IVW, 95%% error bars on both axes, line through the origin with gradient 1. Pinch or drag a box to zoom; when zoomed in, scroll with two fingers to move around; double-click to reset.", paste(mvi@exposure, collapse = ", "), mvi@outcome))) } }
    else { k <- cx$kept; if (is.null(k) || nrow(k) < 3L) list() else { mri <- MendelianRandomization::mr_input(bx = k$bx, bxse = k$sx, by = k$by, byse = k$sy, snps = k$id, exposure = .one_line(cx$p$exName), outcome = .one_line(cx$p$outName))
      list(one("mr_plot_interactive", tip(MendelianRandomization::mr_plot(mri, interactive = TRUE, labels = FALSE, line = "ivw", orientate = TRUE), as.character(k$id), "beta exposure"),
        sprintf("Interactive scatter plot (MendelianRandomization mr_plot, interactive) of %s on %s: hover a point for its variant (rs number); variants oriented to a positive effect on the exposure, 95%% error bars on both axes and the IVW line. Pinch or drag a box to zoom; when zoomed in, scroll with two fingers to move around; double-click to reset.", cx$p$exName, cx$p$outName))) } }
  Filter(Negate(is.null), out)
}
# Round 119 (I-143): interactive versions of the per-variant figures for the Results screen (scatter, single-variant forest, funnel,
# leave-one-out, radial), built as plotly JSON from the pair's kept variants with the same estimates as the static figures, which the
# package keeps unchanged. Hover shows the rs number, both associations with SEs, the exposure P, F and the IVW weight share; a click
# selects the variant on the screen (customdata carries its ID).
#' Round 134 (A-087): the variance factor of the IVW standard error under the model of the analysis (setting ivw_model); the interactive plots and the
#' Knigge figures always used random effects with a floor, also when the saved result was a fixed-effect one (SE 0.058 beside 0.015).
.ivw_phi <- function(q, df, model = NULL) { m <- as.character(unlist(model %||% "mre_floor"))[1]; if (!is.finite(df) || df < 1 || identical(m, "fixed")) 1 else if (identical(m, "mre")) q / df else max(1, q / df) }
.ivw_word <- function(model) switch(as.character(unlist(model %||% "mre_floor"))[1], fixed = " The IVW intervals are those of the fixed-effect model, as in the main analysis.", mre = " The IVW intervals are those of the multiplicative random-effects model without a lower limit, as in the main analysis.", "")
.ip_ivw <- function(bx, by, sy, model = NULL) { w <- bx^2 / sy^2; r <- by / bx; b <- sum(w * r) / sum(w); k <- length(bx)
  phi <- .ivw_phi(sum(w * (r - b)^2), k - 1L, model); list(b = b, se = sqrt(phi / sum(w))) }
# Round 119 (I-332, I-334): the long row plots keep their scale in view: the x axis is repeated at the top (a second axis tied to the first);
# a trace drawn on it, invisible, makes plotly show it
# Round 134 (A-145): the title of the plot names the axis as well; the title of the top axis stood on the same place and the two were printed over each other
.ip_top_axis <- function() list(overlaying = "x", matches = "x", side = "top", showgrid = FALSE, zeroline = FALSE)
.ip_top_trace <- function(x, y) list(type = "scatter", mode = "markers", x = list(x), y = list(y), xaxis = "x2", marker = list(opacity = 0), hoverinfo = "skip", showlegend = FALSE)
.ip_fmt <- function(x, d = 4) ifelse(is.finite(x), trimws(formatC(signif(x, d), format = "g", digits = d)), "NA")
interactive_pair_plots <- function(cx, ci_level = 0.95) {
  if (isTRUE(cx$mv) || !requireNamespace("plotly", quietly = TRUE)) return(list())
  k <- cx$kept; if (is.null(k) || nrow(k) < 3L) return(list()); k <- k[is.finite(k$bx) & is.finite(k$by) & is.finite(k$sx) & is.finite(k$sy) & k$bx != 0 & k$sy > 0, , drop = FALSE]; if (nrow(k) < 3L) return(list())
  z <- stats::qnorm(1 - (1 - ci_level) / 2); s <- ifelse(k$bx < 0, -1, 1); bx <- k$bx * s; by <- k$by * s; id <- as.character(k$id)
  w <- k$bx^2 / k$sy^2; share <- w / sum(w); fst <- (k$bx / k$sx)^2; px <- 2 * stats::pnorm(-abs(k$bx / k$sx)); ratio <- k$by / k$bx; rse <- k$sy / abs(k$bx); md <- cx$settings$ivw_model; iv <- .ip_ivw(k$bx, k$by, k$sy, md)
  eid <- gsub("<", "&lt;", gsub("&", "&amp;", id, fixed = TRUE), fixed = TRUE); yl <- make.unique(eid, sep = " #")
  hov <- sprintf("<b>%s</b><br>beta exposure %s (SE %s)<br>beta outcome %s (SE %s)<br>P exposure %s<br>F %s<br>IVW weight %s%%", eid, .ip_fmt(k$bx), .ip_fmt(k$sx), .ip_fmt(k$by), .ip_fmt(k$sy), .ip_fmt(px, 3), .ip_fmt(fst, 3), formatC(100 * share, format = "f", digits = 1))
  ex <- as.character(cx$p$exName %||% "exposure"); ou <- as.character(cx$p$outName %||% "outcome"); col <- "#2b6cb0"; lc <- "#9b2c2c"
  pts <- function(x, y, ex = NULL, ey = NULL, text = hov, cd = id) c(list(type = "scatter", mode = "markers", x = x, y = y, text = text, customdata = cd, hoverinfo = "text", marker = list(color = col, size = 7), showlegend = FALSE),
    if (!is.null(ex)) list(error_x = list(type = "data", array = ex, color = "#9fb8d6", thickness = 1, width = 0)), if (!is.null(ey)) list(error_y = list(type = "data", array = ey, color = "#9fb8d6", thickness = 1, width = 0)))
  ln <- function(x, y, name, dash = "solid", colr = lc) list(type = "scatter", mode = "lines", x = x, y = y, name = name, hoverinfo = "name", line = list(color = colr, dash = dash, width = 1.5))
  # Round 119 (I-250): the two row plots take a fixed category range and a small top margin (a band of empty space stood above the IVW row)
  lay <- function(title, xt, yt, extra = list()) utils::modifyList(list(title = list(text = title, font = list(size = 13)), xaxis = list(title = list(text = xt), zeroline = TRUE, showline = TRUE, linecolor = "#444444"), yaxis = list(title = list(text = yt), zeroline = TRUE),
    hovermode = "closest", legend = list(orientation = "h", y = -0.2), margin = list(l = 60, r = 20, t = 40, b = 60)), extra)
  lo_ <- if (identical(as.character(cx$ce$scale %||% "")[1], "log_or")) " (log odds ratio)" else ""   # Round 134 (A-271)
  js <- function(key, cap, data, layout) list(key = key, caption = cap, json = as.character(jsonlite::toJSON(list(data = data, layout = layout), auto_unbox = TRUE, digits = NA, na = "null")), select = TRUE)
  xm <- max(bx) * 1.05; eg <- tryCatch({ f <- stats::lm(by ~ bx, weights = 1 / k$sy^2); stats::coef(f) }, error = function(e) NULL)
  sc <- list(pts(bx, by, k$sx, k$sy), ln(c(0, xm), c(0, iv$b * xm), sprintf("IVW %s", .ip_fmt(iv$b, 3))))
  if (!is.null(eg) && nrow(k) >= 3L) sc[[3]] <- ln(c(0, xm), eg[[1]] + eg[[2]] * c(0, xm), sprintf("MR-Egger %s", .ip_fmt(eg[[2]], 3)), "dash", "#2f855a")
  o <- order(ratio); fo_y <- c(yl[o], "IVW (pooled)"); fo_x <- c(ratio[o], iv$b); fo_e <- c(z * rse[o], z * iv$se)
  fo <- list(c(pts(ratio[o], yl[o], ex = z * rse[o], text = sprintf("%s<br>Wald ratio %s (%s%% CI %s to %s)", hov[o], .ip_fmt(ratio[o]), .lvl(ci_level), .ip_fmt(ratio[o] - z * rse[o]), .ip_fmt(ratio[o] + z * rse[o])), cd = id[o])),
    list(type = "scatter", mode = "markers", x = list(iv$b), y = list("IVW (pooled)"), error_x = list(type = "data", array = list(z * iv$se), color = lc, thickness = 2, width = 0), marker = list(color = lc, size = 10, symbol = "diamond"), hoverinfo = "text",
         text = sprintf("IVW %s (%s%% CI %s to %s)", .ip_fmt(iv$b), .lvl(ci_level), .ip_fmt(iv$b - z * iv$se), .ip_fmt(iv$b + z * iv$se)), showlegend = FALSE))
  fu <- list(pts(ratio, 1 / rse, text = sprintf("%s<br>Wald ratio %s, precision %s", hov, .ip_fmt(ratio), .ip_fmt(1 / rse))), ln(c(iv$b, iv$b), c(0, max(1 / rse) * 1.05), "IVW"))
  loo <- t(vapply(seq_len(nrow(k)), function(i) unlist(.ip_ivw(k$bx[-i], k$by[-i], k$sy[-i], md)), c(b = 0, se = 0))); lo <- order(loo[, "b"])
  lv <- list(c(pts(loo[lo, "b"], yl[lo], ex = z * loo[lo, "se"], text = sprintf("Without %s<br>IVW %s (%s%% CI %s to %s)<br>%s", eid[lo], .ip_fmt(loo[lo, "b"]), .lvl(ci_level), .ip_fmt(loo[lo, "b"] - z * loo[lo, "se"]), .ip_fmt(loo[lo, "b"] + z * loo[lo, "se"]), hov[lo]), cd = id[lo])),
    list(type = "scatter", mode = "markers", x = list(iv$b), y = list("All variants"), error_x = list(type = "data", array = list(z * iv$se), color = lc, thickness = 2, width = 0), marker = list(color = lc, size = 10, symbol = "diamond"), hoverinfo = "text", text = sprintf("IVW with all variants %s", .ip_fmt(iv$b)), showlegend = FALSE))
  fo[[length(fo) + 1L]] <- .ip_top_trace(iv$b, "IVW (pooled)"); lv[[length(lv) + 1L]] <- .ip_top_trace(iv$b, "All variants")
  rx <- sqrt(w); ry <- ratio * sqrt(w); rxm <- max(rx) * 1.05
  ra <- list(pts(rx, ry, text = sprintf("%s<br>contribution to Q %s", hov, .ip_fmt(w * (ratio - iv$b)^2, 3))), ln(c(0, rxm), c(0, iv$b * rxm), sprintf("IVW %s", .ip_fmt(iv$b, 3))))
  nm <- function(s) sprintf("%s on %s", ex, ou); cl <- sprintf("%s%% confidence intervals", .lvl(ci_level)); mw <- .ivw_word(md)
  list(js("scatter_interactive", sprintf("Interactive scatter plot of %s: each variant's association with the outcome against its association with the exposure (oriented to a positive exposure effect; the hover text gives the betas as reported), error bars showing %s, IVW line through the origin and the MR-Egger line. Hover a point for its values; click it to select the variant.", nm(), cl), sc, lay("Scatter plot", sprintf("SNP effect on %s", ex), sprintf("SNP effect on %s", ou))),
       js("forest_interactive", sprintf("Interactive single-variant forest plot of %s: the Wald ratio of each variant with %s and the IVW estimate.%s Hover a row for its values; click it to select the variant.", nm(), cl, mw), fo, lay("Single-variant estimates (Wald ratio)", paste0("Wald ratio", lo_), "", list(yaxis = list(type = "category", automargin = TRUE, categoryorder = "array", categoryarray = fo_y, range = c(-0.8, length(fo_y) - 0.1), autorange = FALSE, tickmode = "linear", dtick = 1, tickfont = list(size = 10)), xaxis2 = .ip_top_axis(), margin = list(l = 60, r = 20, t = 56, b = 50), height = max(240, 16 * length(fo_y) + 106)))),
       js("funnel_interactive", sprintf("Interactive funnel plot of %s: each variant's Wald ratio against its precision (1/SE), with the IVW estimate as a vertical line. Hover a point for its values; click it to select the variant.", nm()), fu, lay("Funnel plot", paste0("Wald ratio", lo_), "Precision (1/SE)")),
       js("loo_interactive", sprintf("Interactive leave-one-out plot of %s: the IVW estimate with each variant left out in turn, with %s, and with all variants.%s Hover a row for its values; click it to select the variant.", nm(), cl, mw), lv, lay("Leave-one-out (IVW estimate)", paste0("IVW estimate", lo_), "", list(yaxis = list(type = "category", automargin = TRUE, categoryorder = "array", categoryarray = c(yl[lo], "All variants"), range = c(-0.8, length(lo) + 0.9), autorange = FALSE, tickmode = "linear", dtick = 1, tickfont = list(size = 10)), xaxis2 = .ip_top_axis(), margin = list(l = 60, r = 20, t = 56, b = 50), height = max(240, 16 * (length(lo) + 1L) + 106)))),
       js("radial_interactive", sprintf("Interactive radial plot of %s (first-order weights): square root of each variant's weight against its weighted ratio, with the IVW slope; the squared vertical distance from the IVW line (not the shortest distance to it) is the variant's first-order contribution to Cochran's Q. Hover a point for its values; click it to select the variant.", nm()), ra, lay("Radial plot", "Square root of the weight", "Ratio x square root of the weight")))
}
#' Round 110: plotly.js as shipped with the R package plotly (offline; sent to the screen once, when the first interactive figure is shown).
plotly_js_text <- function() { f <- system.file("htmlwidgets", "lib", "plotlyjs", "plotly-latest.min.js", package = "plotly"); if (!nzchar(f)) return(NULL); paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n") }
# Round 109: the mode density (Hartwig 2017 bandwidth h = phi * 0.9 * min(sd, mad) * n^(-1/5), weighted), MR-Egger, SIMEX and Knigge figures are
# defined once, with their styling, after the theme helpers below (Round 117, I-57: the unused first copies were removed).

# ---- Round 109: Figures 5 to 8 of matthijsknigge/mendelianrandomization (mr.plot, mr.forest.plot, mr.funnel.plot), redrawn ----
# Redrawn in MR Studio's own code with the same layout (no code reused). The "after Q" lines use MR Studio's Cochran's Q step: a variant is
# flagged when its contribution to Q, (by - b bx)^2 / se_y^2 with b the IVW estimate, exceeds the chi-squared (1 df) cut-off at 0.05 / k.
knigge_q_flags <- function(k) { w <- 1 / k$sy^2; b <- sum(w * k$bx * k$by) / sum(w * k$bx^2); q <- (k$by - b * k$bx)^2 / k$sy^2; q > stats::qchisq(1 - 0.05 / nrow(k), 1) }
.kn_fits <- function(k, keep, model = NULL) { f <- function(d, egger) { w <- 1 / d$sy^2; if (egger) { m <- stats::lm(by ~ bx, data = d, weights = w); c(a = unname(stats::coef(m)[1]), b = unname(stats::coef(m)[2]), se = max(1, sqrt(sum(w * stats::residuals(m)^2) / (nrow(d) - 2))) * sqrt(solve(crossprod(sqrt(w) * cbind(1, d$bx)))[2, 2])) } else { b <- sum(w * d$bx * d$by) / sum(w * d$bx^2); c(a = 0, b = b, se = sqrt(1 / sum(w * d$bx^2)) * sqrt(.ivw_phi(sum(w * (d$by - b * d$bx)^2), nrow(d) - 1, model))) } }   # Round 134 (A-062): the random-effects SE of the main IVW; it was the fixed-effect one, without a word
  s <- sign(k$bx); d <- data.frame(bx = abs(k$bx), by = k$by * s, sy = k$sy); list(ivw = f(d, FALSE), ivw_q = f(d[keep, ], FALSE), egger = f(d, TRUE), egger_q = f(d[keep, ], TRUE)) }

#' Round 109 (item 9): the mode-based estimates at bandwidth multipliers phi = 0.25, 0.5 and 1, simple and weighted, each with
#' second-order (NOME not assumed) and first-order (NOME) ratio standard errors, as mrrobust mrmodal reports them
#' (MendelianRandomization::mr_mbe; bootstrap SEs with a fixed seed, so SEs differ by software).
#' Round 134 (A-060): P from the t distribution with k - 1 degrees of freedom, as the main mode-based results and the Methods text have it
#' (mr_mbe uses the normal distribution unless told otherwise, so the same estimate had two P values in one workbook).
.mode_band_txt <- function(cx, m) { if (is.null(m) || !nrow(m)) return(""); w <- if (any(c("mode", "mbe", "wmode_nome") %in% cx$ce$method)) "Weighted mode" else "Simple mode"; d <- m[trimws(m$estimator) == w, , drop = FALSE]; if (nrow(d) < 2L) return("")
  s <- sum(d$p < 0.05); sprintf("%s by bandwidth for %s on %s: %s.%s", w, cx$p$exName, cx$p$outName, paste(sprintf("%s (P = %s) at %s", .fnum(d$estimate), .fp(d$p), format(d$phi)), collapse = ", "), if (s > 0 && s < nrow(d)) " The P value is below 0.05 at some bandwidths only, so this estimate should be read with caution." else "") }
mode_table <- function(k, ci_level = 0.95, iterations = 1000L, seed = 12345L) {
  if (nrow(k) < 3L || !requireNamespace("MendelianRandomization", quietly = TRUE)) return(NULL)
  mri <- MendelianRandomization::mr_input(bx = k$bx, bxse = k$sx, by = k$by, byse = k$sy)
  g <- expand.grid(phi = c(0.25, 0.5, 1), weighting = c("unweighted", "weighted"), stderror = c("delta", "simple"), stringsAsFactors = FALSE)   # mr_mbe calls the simple mode "unweighted"
  rows <- lapply(seq_len(nrow(g)), function(i) { f <- MendelianRandomization::mr_mbe(mri, weighting = g$weighting[i], stderror = g$stderror[i], phi = g$phi[i], seed = seed, iterations = iterations, alpha = 1 - ci_level)
    data.frame(estimator = paste(if (g$weighting[i] == "unweighted") "Simple mode" else "Weighted mode", if (g$stderror[i] == "simple") "(NOME)" else ""), phi = g$phi[i],
               estimate = f@Estimate, se = f@StdError, ci_lower = f@CILower, ci_upper = f@CIUpper, p = 2 * stats::pt(-abs(f@Estimate / f@StdError), nrow(k) - 1L), stringsAsFactors = FALSE) })
  out <- do.call(rbind, rows); out$estimator <- trimws(out$estimator); out[order(out$estimator, out$phi), ]
}

# ---- Round 109: a figures script in every pair folder (05_figures/make_figures.R), so the shipped figures can be redrawn in R ----
# While the package draws its figures, .fig_write records the data of each drawing (FIG_REC). Then every pair gets make_figures.R:
# the exact plotting functions of this MR Studio (dumped from the running engine, so the app and the script cannot differ), the
# recorded inputs (figure_inputs.rds) and the pair's instruments and estimates (figure_data.csv, figure_estimates.csv).
FIG_REC <- new.env()
FIG_NAMESPACES <- c("ggplot2", "MendelianRandomization", "cowplot", "simex", "RMVMR")   # Round 110a: RMVMR (radial MVMR, optional); loaded before any figure is drawn (loading them changes how text is drawn)
#' Draws a Greek letter once off-screen, so the symbol font is loaded before the first figure (its first use could differ).
fig_warmup <- function() tryCatch({ f <- tempfile(fileext = ".png"); grDevices::png(f, type = "cairo"); grid::grid.text(expression(phi == lambda)); grDevices::dev.off(); unlink(f) }, error = function(e) NULL)
#' Evaluates expr with a fixed random state, restored afterwards: robust fits (robustbase::lmrob in MendelianRandomization) draw random subsamples from the session state,
#' so without this the package and make_figures.R could draw them differently.
.fig_seeded <- function(expr, seed = 314159265L) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE); if (had) old <- get(".Random.seed", envir = globalenv()); ok <- RNGkind()
  on.exit({ RNGkind(ok[1], ok[2], ok[3]); if (had) assign(".Random.seed", old, envir = globalenv()) else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()) })
  RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(seed); expr
}
.fig_record <- function(base, w_mm, h_mm, draw) {
  if (!isTRUE(FIG_REC$on)) return(invisible())
  if (is.function(attr(draw, "rec"))) draw <- attr(draw, "rec")   # Round 119 (Phase D): the figures script records print(g), the call the shared plot build stands for
  env <- environment(draw); vars <- intersect(codetools::findGlobals(draw, merge = FALSE)$variables, ls(env, all.names = TRUE))
  FIG_REC$items[[length(FIG_REC$items) + 1L]] <- list(base = basename(base), w_mm = w_mm, h_mm = h_mm, body = body(draw), data = mget(vars, envir = env))
}
#' Every function and constant the given functions use, found by following their global names in env (the engine's environment).
#' Round 119 (I-163): the figure options of this build (journal dpi, TIFF) as a line of the redraw scripts; FIG_OPTS is an environment,
#' which dump cannot write, so .fig_deps leaves it out.
.fig_opts_def <- function() paste0("FIG_OPTS <- list2env(", paste(deparse(as.list(FIG_OPTS)[sort(ls(FIG_OPTS))]), collapse = " "), ")")
.fig_deps <- function(start, env = environment(extra_figures)) {
  todo <- start; seen <- character()
  while (length(todo)) { n <- todo[1]; todo <- todo[-1]; if (n %in% seen || n %in% c(".fig_record", "FIG_REC", "FIG_OPTS") || !exists(n, envir = env, inherits = FALSE)) next
    seen <- c(seen, n); obj <- get(n, envir = env)
    if (is.function(obj)) { g <- codetools::findGlobals(obj); todo <- c(todo, setdiff(g, seen)) } }
  seen
}
#' Round 118 (I-108): the mediation figure gets its own redraw script, next to mediation.R, like the figures of each pair.
write_mediation_figure_script <- function(h, md, wmm, fh) {
  fd <- file.path(h$dir, "04_across_pairs", "mediation"); dir.create(fd, recursive = TRUE, showWarnings = FALSE); saveRDS(md, file.path(fd, "mediation_forest_data.rds"), version = 2)
  df <- tempfile(fileext = ".R"); dump(.fig_deps(c(".fig_write", ".draw_forest", "fig_warmup")), file = df, envir = environment(extra_figures)); defs <- c(readLines(df, warn = FALSE), .fig_opts_def()); unlink(df)
  defs <- vapply(enc2utf8(defs), function(s) { cp <- utf8ToInt(s); if (all(cp < 128L)) return(s); paste(vapply(cp, function(c) if (c < 128L) intToUtf8(c) else sprintf("\\u%04x", c), ""), collapse = "") }, "", USE.NAMES = FALSE)
  writeLines(c("# make_figures.R: redraws the mediation figure (mediation_forest) of the publication package from mediation_forest_data.rds.",
    "# Rendering (anti-aliasing, fonts) may differ slightly between R installations, so the files need not be byte-identical.",
    sprintf("# Written by MR Studio %s with %s. Run from this folder:  Rscript make_figures.R   (written to ./figures as PDF, SVG and PNG)", .mrs_ver_build(), R.version.string),
    "", "# ---- plotting functions of MR Studio ----", defs, "", "fig_warmup()", "dir.create(\"figures\", showWarnings = FALSE)",
    "md <- readRDS(\"mediation_forest_data.rds\")",
    sprintf("invisible(.fig_write(file.path(\"figures\", \"mediation_forest\"), %d, %d, function() .draw_forest(md)))", as.integer(wmm), as.integer(fh))), file.path(fd, "make_figures.R"), useBytes = TRUE)
  manifest_register(h$dir, file.path("04_across_pairs", "mediation", c("make_figures.R", "mediation_forest_data.rds")), role = "mediation")
  invisible(file.path(fd, "make_figures.R"))
}
# Round 119 (I-168): text values that are paths inside the study folder become paths relative to it (the figures do not draw them).
# Round 119 (I-182): the root is matched as given and in its normalized form (on Windows normalizePath puts the current drive before a
# path that starts with / and expands short names such as RUNNER~1, so the normalized form alone missed paths written the other way)
.fig_rel <- function(x, root) { rs <- unique(paste0(sub("/+$", "", c(gsub("\\", "/", root, fixed = TRUE), normalizePath(root, winslash = "/", mustWork = FALSE))), "/"))
  win <- .Platform$OS.type == "windows" || any(grepl("^[A-Za-z]:/", rs)); rs <- rs[order(-nchar(rs))]
  rapply(x, function(v) { if (!is.character(v) || (is.object(v) && !is.matrix(v))) return(v); a <- attributes(v); s <- gsub("\\\\", "/", v)
    for (r in rs) { w <- !is.na(s) & (if (win) startsWith(tolower(s), tolower(r)) else startsWith(s, r)); v[w] <- substring(s[w], nchar(r) + 1L); s[w] <- NA }
    attributes(v) <- a; v }, how = "replace") }
write_figures_script <- function(h, cx, i, wmm, items, xkeys) {
  pd <- file.path(h$dir, "03_pairs", cx$p$folder); if (!dir.exists(pd)) return(invisible(NULL)); fd <- file.path(pd, "05_figures"); dir.create(fd, showWarnings = FALSE)
  # Round 136 (A-515): the five files are registered when they are written (the next run called them "changed outside MR Studio"); a file that was changed since is copied to archive/ first
  fl <- file.path("03_pairs", cx$p$folder, "05_figures", c("figure_data.csv", "figure_estimates.csv", "figure_inputs.rds", "figure_pair.rds", "make_figures.R")); m0 <- manifest_read(h$dir); kept <- NULL
  od <- Filter(function(f) { s <- m0$sha256[m0$relative_path == f]; length(s) > 0 && file.exists(file.path(h$dir, f)) && !identical(s[length(s)], sha256_file(file.path(h$dir, f))) }, fl)
  if (length(od)) { dest <- .archive_dest(h$dir, pd); .archive_copy(file.path(h$dir, od), file.path(dest, "05_figures"), dest); kept <- paste0("archive/", basename(dirname(dest))) }
  tag <- sprintf("P%d", i); its <- Filter(function(x) startsWith(x$base, paste0(tag, "_")) && !(sub(paste0("^", tag, "_"), "", x$base) %in% xkeys), items)
  saveRDS(.fig_rel(its, h$dir), file.path(fd, "figure_inputs.rds"), version = 2)   # Round 119 (I-168): no path of the analyst's computer in the package
  mv <- isTRUE(cx$mv); xfun <- if (mv) "mv_extra_figures" else "extra_figures"   # Round 110: a multivariable pair gets its script too
  utils::write.csv(if (mv) cx$mvdat else cx$kept, file.path(fd, "figure_data.csv"), row.names = FALSE); utils::write.csv(cx$ce, file.path(fd, "figure_estimates.csv"), row.names = FALSE)
  saveRDS(if (mv) list(mvdat = cx$mvdat, ce = cx$ce, labels = cx$labels) else list(kept = cx$kept, ce = cx$ce, simex_in = cx$simex_in, settings = cx$settings["ivw_model"]), file.path(fd, "figure_pair.rds"), version = 2)   # exact values (the CSV files round to 15 digits)
  calls <- unique(unlist(lapply(its, function(x) all.names(x$body)))); deps <- .fig_deps(unique(c(".fig_write", xfun, "fig_warmup", calls)))
  df <- tempfile(fileext = ".R"); dump(deps, file = df, envir = environment(extra_figures)); defs <- c(readLines(df, warn = FALSE), .fig_opts_def()); unlink(df)
  defs <- vapply(enc2utf8(defs), function(s) { cp <- utf8ToInt(s); if (all(cp < 128L)) return(s); paste(vapply(cp, function(c) if (c < 128L) intToUtf8(c) else sprintf("\\u%04x", c), ""), collapse = "") }, "", USE.NAMES = FALSE)   # ASCII only: other characters as \u escapes, so the script reads the same in any locale
  pk <- c("ggplot2", "MendelianRandomization", "cowplot", "simex", "RMVMR", "codetools"); ver <- vapply(pk, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not installed"), "")
  txt <- c("# make_figures.R: redraws the figures of this pair of the publication package from the saved data. Rendering (anti-aliasing, fonts)",
    "# may differ slightly between R installations, so the files need not be byte-identical.",
    sprintf("# Written by MR Studio %s with %s. Packages: %s.", .mrs_ver_build(), R.version.string, paste(sprintf("%s %s", pk, ver), collapse = ", ")),
    sprintf("# Run from this folder:  Rscript make_figures.R   (the figures are written to ./figures as PDF, SVG%s and PNG at %d dpi)", if (isTRUE(FIG_OPTS$tiff)) ", TIFF" else "", as.integer(FIG_OPTS$dpi %||% 300L)),
    "# The plotting functions below are the ones MR Studio used; figure_inputs.rds holds the data of each figure as drawn,",
    if (mv) "# figure_data.csv the variants (beta_x_k and se_x_k of each exposure k, beta_y, se_y) and figure_estimates.csv the estimates of the pair." else "# figure_data.csv the instruments (bx, by, sx, sy) and figure_estimates.csv the estimates of the pair.", "",
    "if (!isTRUE(l10n_info()[[\"UTF-8\"]])) for (l in c(\"C.UTF-8\", \"en_US.UTF-8\", \"English_United States.utf8\")) if (nzchar(suppressWarnings(Sys.setlocale(\"LC_CTYPE\", l)))) break   # Greek letters (phi) need a UTF-8 locale", "",
    "# ---- plotting functions of MR Studio ----", defs, "",
    sprintf("for (ns in %s) suppressWarnings(requireNamespace(ns, quietly = TRUE))   # as MR Studio, before any figure", paste(deparse(FIG_NAMESPACES), collapse = "")),
    "fig_warmup()",
    "# ---- the figures ----",
    "dir.create(\"figures\", showWarnings = FALSE)",
    "for (f in readRDS(\"figure_inputs.rds\")) { e <- list2env(f$data, parent = globalenv()); d <- eval(call(\"function\", NULL, f$body), e)",
    "  .fig_write(file.path(\"figures\", f$base), f$w_mm, f$h_mm, d) }",
    sprintf("cx <- c(readRDS(\"figure_pair.rds\"), list(p = list(exName = %s, outName = %s)))   # the instruments and estimates, exact (also in the CSV files)", deparse(cx$p$exName), deparse(cx$p$outName)),
    sprintf("invisible(%s(cx, \".\", %s, %d, %s))", xfun, deparse(tag), as.integer(wmm), format((cx$ce$ci_level %||% 0.95)[1])))
  writeLines(txt, file.path(fd, "make_figures.R"), useBytes = TRUE); manifest_register(h$dir, fl, role = "file")
  invisible(structure(file.path(fd, "make_figures.R"), kept = kept))
}

# ---- Round 109: figure styling matched to the originals (audited element by element against mrrobust, mendelianrandomization and MendelianRandomization; private_notes/r109_figcheck/AUDIT.md) ----
# Proposed styling for the Round 109 figures: drop-in replacements for egger_plot, simex_plot, mode_density_plot and knigge_figures in
# prototype/engine/report_core.R (signatures unchanged), plus wrappers for the MendelianRandomization figures (mrf_restyle, mrf_methods_plot).
# ASCII only: Greek letters only through plotmath (a Unicode phi prints as <U+03C6> in non-UTF-8 sessions).
# Reproducibility: every plot with more than one legend sets each guide's order explicitly (ggplot otherwise orders them
# differently between sessions), and simex_plot fixes RNGkind before set.seed, so a figures script redraws byte-identical output. Source report_core.R first, then this file.
#
# Scale: MR Studio writes these figures w_mm = 140 mm wide (vector PDF and SVG plus a 300 dpi PNG, by .fig_write). Every size is matched to
# the original at equal figure width ("same zoom"):
#  - mrrobust (Stata SVG, 5400 units across, from mreggerplot.ado / mreggersimex.ado / mrmodalplot.ado as exported on the mrrobust site):
#      1 unit = 140 / 5400 mm, ggplot linewidth = mm / 0.7528. 9.72 u -> 0.335, 7.29 u -> 0.251, 6.48 u -> 0.223, 4.86 u -> 0.167;
#      text 112.56 u -> 8.3 pt, 89.94 u -> 6.6 pt, 84.38 u -> 6.2 pt.
#  - Knigge (matthijsknigge/mendelianrandomization R/mr.plot.R, mr.forest.plot.R, mr.funnel.plot.R; README PNGs drawn at 72 dpi:
#      Fig 5 916 px, Fig 6 806 px, Figs 7-8 1140 px wide): every size of the package code times f = 140 mm / original width
#      (0.433, 0.492, 0.348). Text is kept at 6.5 pt or more so the report stays readable.
#  - MendelianRandomization 0.10.0 (mr_plot, mr_forest, mr_funnel; reference figures drawn at 7.29 x 4.51 in by pkgdown):
#      mrf_restyle scales the package's own ggplot by s = 140 / 185.2.

.MRR_LW <- c(thick = 0.335, fit = 0.251, axis = 0.223, thin = 0.167)
.MRR_GRID <- "#F0F0F0"
# Stata number format: no leading zero (".1", "-.05").
.stata_lab <- function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else sub("^(-?)0\\.", "\\1.", format(signif(v, 6), trim = TRUE, drop0trailing = TRUE, scientific = FALSE)), "")
# Theme of mrrobust's Stata graphs: white, black L axes with outside ticks, dashed #F0F0F0 major grid on both axes, legend below.
.mrr_theme <- function(base = 8.3, legend = 6.6, grid = .MRR_LW[["thick"]]) {
  ggplot2::theme_classic(base_size = base, base_line_size = .MRR_LW[["axis"]], base_rect_size = .MRR_LW[["axis"]]) +
    ggplot2::theme(panel.grid.major = ggplot2::element_line(colour = .MRR_GRID, linewidth = grid, linetype = "73"), panel.grid.minor = ggplot2::element_blank(),
                   axis.line = ggplot2::element_line(colour = "black", linewidth = .MRR_LW[["axis"]]), axis.ticks = ggplot2::element_line(colour = "black", linewidth = .MRR_LW[["axis"]]),
                   axis.text = ggplot2::element_text(colour = "black", size = base), axis.title = ggplot2::element_text(colour = "black", size = base),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA), legend.position = "bottom", legend.key = ggplot2::element_blank(),
                   legend.text = ggplot2::element_text(size = legend), legend.title = ggplot2::element_blank())
}
# RColorBrewer "Blues"[2:9] as Knigge's scale_colour_gradientn, and brewer "Blues"[7] for the "p < 0.05" key.
.KN_BLUES <- c("#DEEBF7", "#C6DBEF", "#9ECAE1", "#6BAED6", "#4292C6", "#2171B5", "#08519C", "#08306B")
.KN_DARKBLUE <- "#00008B"; .KN_PURPLE <- "#A020F0"; .KN_STEEL <- "#4682B4"; .KN_GREY <- "#BEBEBE"; .KN_DARKGREY <- "#A9A9A9"; .KN_KEYBLUE <- "#2171B5"
.KN_PT <- c(fig5 = 2.35, fig6 = 1.06, funnel = 1.89)
# Round 119 (I-247): plain text, not plotmath; the hats of expression(hat(beta)) floated apart from the letters and the fraction was garbled
.KN_ZLAB <- "|\u03b2 IV / SE|"   # Round 134 (A-259): without the sign; with negative effects the darkest variants were the weakest
.KN_CHILAB <- "\u03c7\u00b2 homogeneity"   # Round 119 (I-247): plain text
# theme_minimal as in Knigge's code, line sizes scaled by f, text floored at 5.5 pt; bold = TRUE for the 14 pt bold axis text of mr.plot and mr.forest.plot.
# Point sizes: the originals are 72 dpi PNGs whose antialiasing widens points, so sizes are set from the measured diameters
# (Fig 5 13 of 916 px, Figs 7-8 13 of 1140 px, Fig 6 6 of 806 px) rather than from size x f: .KN_PT.
# Text factor: the originals' 72 dpi hinting draws text about 1.38 times larger than its point size at the same zoom (tick glyph
# heights measured: Fig 5 15.3 vs 10.9, Fig 6 17.4 vs 12.7 per 1000 px of width), as with the points (.KN_PT). Legend keys and
# spacing follow the base size, as in theme_minimal; the base text has a 5 pt floor.
.KN_TXT <- 1.38
.kn_theme <- function(f, bold = FALSE) {
  b <- max(9, 11 * f * .KN_TXT)   # Round 113: at least 9 pt (it was 5 pt, unreadable in the report column)
  t <- ggplot2::theme_minimal(base_size = b, base_line_size = 0.5 * f, base_rect_size = 0.5 * f) + ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(hjust = 0),
    axis.text = ggplot2::element_text(size = 0.9 * b), legend.title = ggplot2::element_text(size = 0.9 * b),
    legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.margin = ggplot2::margin(0, 0, 0, 0), legend.spacing.x = grid::unit(0.6 * b, "pt"), legend.key.spacing.x = grid::unit(0.15 * b, "pt"), legend.box.spacing = grid::unit(0.3 * b, "pt"),
    legend.key.width = grid::unit(1.6 * b, "pt"), legend.key.height = grid::unit(1.6 * b, "pt"), legend.text = ggplot2::element_text(margin = ggplot2::margin(l = 0.3 * b, r = 0.3 * b)))
  if (bold) t <- t + ggplot2::theme(axis.text = ggplot2::element_text(size = max(9, 14 * f * .KN_TXT), face = "bold", colour = "grey30"), axis.title = ggplot2::element_text(size = max(10, 14 * f * .KN_TXT), face = "bold"))
  t
}

mode_density_plot <- function(k) {
  r <- k$by / k$bx; se <- abs(k$sy / k$bx); w <- (1 / se^2) / sum(1 / se^2); s <- min(stats::sd(r), stats::mad(r)); if (!is.finite(s) || s <= 0) stop("'bw' is not positive")   # Round 134 (A-079): named with its reason, not left out without a word
  xs <- seq(min(r) - 3 * s, max(r) + 3 * s, length.out = 512)
  d <- do.call(rbind, lapply(c(0.25, 0.5, 1), function(phi) { h <- phi * 0.9 * s * length(r)^(-1 / 5); data.frame(x = xs, y = vapply(xs, function(x) sum(w * stats::dnorm(x, r, h)), 0), phi = format(phi)) }))
  ggplot2::ggplot(d, ggplot2::aes(x, y, colour = phi, linetype = phi)) + ggplot2::geom_line(linewidth = .MRR_LW[["thick"]]) +
    ggplot2::scale_linetype_manual(NULL, values = c("0.25" = "solid", "0.5" = "42", "1" = "12"), breaks = c("0.25", "0.5", "1"), labels = parse(text = c("phi == \".25\"", "phi == \".5\"", "phi == 1"))) +
    ggplot2::scale_colour_manual(NULL, values = c("0.25" = "#1A85FF", "0.5" = "#D41159", "1" = "#00BF7F"), breaks = c("0.25", "0.5", "1"), labels = parse(text = c("phi == \".25\"", "phi == \".5\"", "phi == 1"))) +
    ggplot2::scale_x_continuous(labels = .stata_lab) + ggplot2::scale_y_continuous(labels = .stata_lab) +
    ggplot2::labs(x = "IV estimates", y = "Density", colour = NULL, linetype = NULL) + .mrr_theme(legend = 8.3)
}

egger_plot <- function(k, ci_level = 0.95) {
  s <- sign(k$bx); d <- data.frame(bx = abs(k$bx), by = k$by * s, sx = k$sx, sy = k$sy)
  f <- stats::lm(by ~ bx, data = d, weights = 1 / sy^2); z <- stats::qnorm(1 - (1 - ci_level) / 2); rse <- max(1, summary(f)$sigma)
  nx <- data.frame(bx = seq(0, max(d$bx + z * d$sx), length.out = 100)); pr <- stats::predict(f, nx, se.fit = TRUE); sf <- pr$se.fit / summary(f)$sigma * rse
  zt <- stats::qt(1 - (1 - ci_level) / 2, nrow(d) - 2L)   # Round 134 (A-069): the band as the interval of MR-Egger in the tables, t with k - 2 degrees of freedom
  b <- data.frame(bx = nx$bx, fit = pr$fit, lo = pr$fit - zt * sf, hi = pr$fit + zt * sf)
  cw <- paste0(.lvl(ci_level), "% CI")   # Round 131 (A-027): the level really drawn
  cap <- 0.0036 * 1.1 * max(nx$bx)   # mrrobust rcap: 17 of 5400 units across the graph, about 0.36 % of the x span
  ggplot2::ggplot() + ggplot2::geom_ribbon(data = b, ggplot2::aes(bx, ymin = lo, ymax = hi, fill = paste("MR-Egger", cw)), alpha = 0.5) +
    ggplot2::geom_errorbar(data = d, ggplot2::aes(bx, ymin = by - z * sy, ymax = by + z * sy, linetype = paste0(cw, "s")), width = cap, colour = "black", linewidth = .MRR_LW[["thin"]]) +
    ggplot2::geom_point(data = d, ggplot2::aes(bx, by, shape = "Instruments"), size = 0.5, stroke = 0.5, colour = "black") + ggplot2::geom_line(data = b, ggplot2::aes(bx, fit, colour = "MR-Egger"), linewidth = .MRR_LW[["thick"]]) +
    ggplot2::scale_fill_manual(NULL, values = "#CCCCCC") + ggplot2::scale_colour_manual(NULL, values = "black") + ggplot2::scale_linetype_manual(NULL, values = 1) + ggplot2::scale_shape_manual(NULL, values = 15) +
    ggplot2::scale_x_continuous(labels = .stata_lab) + ggplot2::scale_y_continuous(labels = .stata_lab) +
    ggplot2::guides(shape = ggplot2::guide_legend(order = 1, override.aes = list(size = 1.2)), linetype = ggplot2::guide_legend(order = 2), colour = ggplot2::guide_legend(order = 3), fill = ggplot2::guide_legend(order = 4)) +
    ggplot2::labs(x = "Instrument-exposure associations", y = "Instrument-outcome associations") + .mrr_theme()
}

# SIMEX as mrreggersimex: two panels side by side, each with its own y title and lambda x title, one shared legend below
# (SIMEX / Original / Simulated over Quadratic fit / Extrapolation). Falls back to a faceted plot when cowplot is missing.
# Round 117 (I-57): the figure repeats the run's own SIMEX (08_egger_simex.R): the weighted MR-Egger lm(BYG ~ BXG, weights 1 / se_y^2) with
# measurement error se_x, on the analysis table in its own row order, with the run's B and seed and the same random number generator, so the
# cross at lambda = -1 is the reported estimate. k: the variants as the run used them (bx, sx, by, sy); B and seed from the run's script.
simex_plot <- function(k, B = 100L, seed = 1L) {
  if (!requireNamespace("simex", quietly = TRUE) || nrow(k) < 3L) return(NULL)
  eg <- data.frame(BXG = abs(k$bx), BYG = k$by * sign(k$bx))
  assign(".mrgui_simex_w", 1 / k$sy^2, envir = globalenv()); on.exit(if (exists(".mrgui_simex_w", envir = globalenv())) rm(".mrgui_simex_w", envir = globalenv()), add = TRUE)
  fit <- eval(quote(stats::lm(BYG ~ BXG, data = eg, weights = .mrgui_simex_w, x = TRUE, y = TRUE))); RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(as.integer(seed))
  sx <- tryCatch(simex::simex(fit, SIMEXvariable = "BXG", measurement.error = k$sx, B = as.integer(B), fitting.method = "quadratic", jackknife.estimation = "quadratic", asymptotic = FALSE), error = function(e) NULL)
  if (is.null(sx)) return(NULL)
  th <- sx$SIMEX.estimates; lam <- th[, 1]; mk <- function(j, lab) { y <- th[, j]; q <- stats::lm(y ~ lam + I(lam^2)); gx <- seq(-1, 2, length.out = 100)
    list(pts = data.frame(lambda = lam, est = y, what = lab, orig = lam == 0), fit = data.frame(lambda = gx, est = stats::predict(q, data.frame(lam = gx)), what = lab, extra = gx < 0),
         sim = data.frame(lambda = -1, est = unname(sx$coefficients[[colnames(th)[j]]]), what = lab)) }   # the SIMEX estimate itself, as reported
  a <- mk(which(colnames(th) == "BXG"), "MR-Egger slope"); b <- mk(which(colnames(th) == "(Intercept)"), "MR-Egger intercept")
  P <- rbind(a$pts, b$pts); Fq <- rbind(a$fit, b$fit); Sm <- rbind(a$sim, b$sim); P$what <- factor(P$what, c("MR-Egger slope", "MR-Egger intercept")); Fq$what <- factor(Fq$what, levels(P$what)); Sm$what <- factor(Sm$what, levels(P$what))
  marks <- function(P, Fq, Sm) list(ggplot2::geom_line(data = Fq[!Fq$extra, ], ggplot2::aes(lambda, est, linetype = "Quadratic fit"), linewidth = .MRR_LW[["fit"]]), ggplot2::geom_line(data = Fq[Fq$extra, ], ggplot2::aes(lambda, est, linetype = "Extrapolation"), linewidth = .MRR_LW[["fit"]]),
    ggplot2::geom_point(data = P[!P$orig, ], ggplot2::aes(lambda, est, shape = "Simulated"), size = 0.8, stroke = 0.5), ggplot2::geom_point(data = P[P$orig, ], ggplot2::aes(lambda, est, shape = "Original"), size = 0.62, stroke = 0.38),
    ggplot2::geom_point(data = Sm, ggplot2::aes(lambda, est, shape = "SIMEX"), size = 1.7, stroke = 0.55),
    ggplot2::scale_shape_manual(NULL, values = c("Original" = 1, "Simulated" = 16, "SIMEX" = 4), breaks = c("SIMEX", "Original", "Simulated")), ggplot2::scale_linetype_manual(NULL, values = c("Quadratic fit" = 1, "Extrapolation" = 2), breaks = c("Quadratic fit", "Extrapolation")),
    ggplot2::scale_x_continuous(breaks = -1:2, labels = .stata_lab, expand = ggplot2::expansion(mult = 0.05)), ggplot2::scale_y_continuous(labels = .stata_lab),
    ggplot2::guides(shape = ggplot2::guide_legend(order = 1, nrow = 1, override.aes = list(size = 1.5, stroke = 0.5)), linetype = ggplot2::guide_legend(order = 2, nrow = 1)),
    .mrr_theme(base = 6.2, legend = 6.6, grid = .MRR_LW[["fit"]]), ggplot2::theme(legend.box = "vertical", legend.spacing.y = grid::unit(0, "pt"), legend.margin = ggplot2::margin(0, 0, 0, 0)))
  pane <- function(w) ggplot2::ggplot() + marks(P[P$what == w, ], Fq[Fq$what == w, ], Sm[Sm$what == w, ]) + ggplot2::labs(x = expression(lambda), y = w)
  tryCatch({ p1 <- pane("MR-Egger slope"); p2 <- pane("MR-Egger intercept"); lg <- cowplot::get_plot_component(p1, "guide-box-bottom", return_all = FALSE)
    nl <- ggplot2::theme(legend.position = "none")
    cowplot::plot_grid(cowplot::plot_grid(p1 + nl, p2 + nl, nrow = 1), lg, ncol = 1, rel_heights = c(1, 0.24)) },
    error = function(e) ggplot2::ggplot() + marks(P, Fq, Sm) + ggplot2::facet_wrap(~ what, scales = "free_y", strip.position = "left") + ggplot2::labs(x = expression(lambda), y = NULL) +
      ggplot2::theme(strip.placement = "outside", strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(size = 6.2, colour = "black")))
}

# Knigge Figures 5 to 8 (mr.plot, mr.forest.plot, mr.funnel.plot), redrawn with the package's settings. Variants flagged by MR Studio's
# Q step are drawn as Knigge draws chochran.Q == 0 (red); Round 117 (I-58): the legend says what red means (flagged by the Q step) instead
# of the package's "p > 0.05", methods read "IVW after Q filtering" (not IVW.Q), and legends stack so they fit the figure width.
#' Round 119 (I-331): 1 up to 100 variants, then falling with the square root of the count (0.45 at 495), never below 0.35
.dense_scale <- function(n) max(0.35, min(1, sqrt(100 / max(1, n))))
#' Round 134 (A-078): the same rule for the figures of the MendelianRandomization package and the MR-Egger plot: above 100 variants fainter intervals,
#' smaller points, and points and lines drawn over the intervals.
.dense_layers <- function(g, n) { if (n <= 100L) return(g); dz <- .dense_scale(n); ge <- vapply(g$layers, function(l) class(l$geom)[1], "")
  iv <- ge %in% c("GeomErrorbar", "GeomErrorbarh", "GeomLinerange"); pt <- ge == "GeomPoint"; li <- ge %in% c("GeomLine", "GeomAbline")
  for (i in which(iv)) g$layers[[i]]$aes_params$alpha <- 0.4 * dz
  for (i in which(pt)) g$layers[[i]]$aes_params$size <- (g$layers[[i]]$aes_params$size %||% 1.5) * dz
  g$layers <- g$layers[c(which(!pt & !li), which(pt), which(li))]; g }
knigge_figures <- function(k, title, w_mm = 140, model = NULL, level = 0.95) {   # Round 136 (A-557): level of the intervals of the variant forest plot, as in the results table
  nar <- w_mm < 120; title <- .wrap_txt(title, if (nar) max(16L, floor(0.38 * w_mm)) else 52)   # Round 122 (I-452): a long title is wrapped, not cut
  if (nrow(k) < 4L) return(NULL); G <- ggplot2::ggplot; A <- ggplot2::aes
  # Round 134 (A-132): the y title of Fig 5 is centred on the panel, far above the middle of the figure (three keys below): under 140 mm it has two lines, or it touched the top edge
  dz <- .dense_scale(nrow(k))   # Round 119 (I-331): with hundreds of variants, smaller points and fainter error bars, so the pattern shows
  fl <- knigge_q_flags(k); keep <- !fl; if (sum(keep) < 3L) keep[] <- TRUE; fits <- .kn_fits(k, keep, model); hq <- any(!keep)
  # Round 134 (A-075): with fewer than three variants left nothing is left out; the key then said that no variant was flagged, the caption that they were left out
  noq <- function(x) if (any(fl)) sub("no variant flagged", sprintf("%d of %d flagged, none left out", sum(fl), nrow(k)), x, fixed = TRUE) else x
  s <- sign(k$bx); d <- data.frame(id = k$id, bx = abs(k$bx), by = k$by * s, sx = k$sx, sy = k$sy, flag = fl & !keep); d$ratio <- d$by / d$bx; d$rse <- d$sy / d$bx; d$z <- abs(d$ratio / d$rse)
  d$q <- factor(ifelse(d$flag, "flag", "keep"), c("flag", "keep"))
  ln <- data.frame(name = c("IVW", "IVW.Q", "MRegger", "MRegger.Q"), a = c(fits$ivw[["a"]], fits$ivw_q[["a"]], fits$egger[["a"]], fits$egger_q[["a"]]), b = c(fits$ivw[["b"]], fits$ivw_q[["b"]], fits$egger[["b"]], fits$egger_q[["b"]]),
                   se = c(fits$ivw[["se"]], fits$ivw_q[["se"]], fits$egger[["se"]], fits$egger_q[["se"]]))
  # Round 119 (I-333): the lines before and after Q filtering lie close together; the key gives each slope with its SE
  lab4 <- stats::setNames(sprintf("%s %s (SE %s)", c("IVW", "IVW after Q filtering", "MR-Egger", "MR-Egger after Q filtering"), .fnum(ln$b), .fnum(ln$se)), ln$name)
  zcol <- function(o) ggplot2::scale_colour_gradientn(name = .KN_ZLAB, colours = .KN_BLUES[3:8], breaks = function(l) { b <- pretty(l, 4); b <- b[b >= l[1] & b <= l[2]]; if (max(nchar(format(b, trim = TRUE))) > 3L && length(b) > 3L) b <- b[seq(length(b), 1L, by = -2L)]; b }, guide = ggplot2::guide_colourbar(order = o, display = "gradient"))   # Round 134 (A-133): as a picture (the default) Cairo puts the whole SVG into a filter (feImage) that Firefox and drawing programs show as an empty page
  # Round 119 (I-371, Windows package 21 Dec): with no variant flagged the key still listed "Flagged (left out after Q)" with no symbol, and the
  # lines after Q filtering repeated the others; then only the kept variants are listed and the key says the lines are the same
  anyq <- any(d$flag %in% TRUE)
  if (!anyq) lab4[c("IVW.Q", "MRegger.Q")] <- if (nar) c("IVW after Q filtering (same line)", "MR-Egger after Q filtering (same line)") else noq(c("IVW after Q filtering (no variant flagged: same line)", "MR-Egger after Q filtering (no variant flagged: same line)"))
  # Round 136 (A-500): at 75 mm "Kept" was cut: the key is 70 mm wide and is centred on the panel, which lies right of the middle; the titles go above the keys
  qtop <- if (w_mm < 90) ggplot2::theme(legend.title.position = "top") else NULL
  qshape <- function(f, o) if (anyq) list(ggplot2::scale_shape_manual(name = "Cochran's Q step", values = c(flag = 15, keep = 19), limits = c("flag", "keep"), labels = c("Flagged (left out after Q)", "Kept"), drop = FALSE),
    ggplot2::guides(shape = ggplot2::guide_legend(order = o, theme = qtop, override.aes = list(shape = c(22, 21), colour = "white", fill = c("red", .KN_KEYBLUE), size = 5 * f * 1.35, alpha = 1)))) else
    list(ggplot2::scale_shape_manual(name = "Cochran's Q step", values = c(flag = 19, keep = 19), limits = "keep", labels = noq("Kept (no variant flagged)")),
      ggplot2::guides(shape = ggplot2::guide_legend(order = o, theme = qtop, override.aes = list(shape = 21, colour = "white", fill = .KN_KEYBLUE, size = 5 * f * 1.35, alpha = 1))))
  pts <- function(f, x, y, ps) list(ggplot2::geom_point(A(.data[[x]], .data[[y]], colour = z, shape = q), data = d, size = ps * dz, stroke = 0.5 * f, alpha = 0.8),
    ggplot2::geom_point(A(.data[[x]], .data[[y]]), data = d[d$flag, ], shape = 15, colour = "red", size = ps * dz * 4.1 / 4, stroke = 0.5 * f),
    ggplot2::geom_rug(A(.data[[x]], .data[[y]], colour = z), data = d[!d$flag, ], sides = "bl", linewidth = 0.5 * f), ggplot2::geom_rug(A(.data[[x]], .data[[y]]), data = d[d$flag, ], colour = "red", sides = "bl", linewidth = 0.5 * f))
  # Fig 5 (mr.plot): f = 0.433. Error bars darkblue alpha 0.3; IVW dashed, MR-Egger solid, darkblue, before-Q lines alpha 0.2 when Q removed variants;
  # zero lines darkgrey; marginal densities steelblue (flagged variants red, alpha 0.3) on the axes, 0.2 of the panel.
  f <- 0.433; ln$alpha <- if (hq) c(0.2, 1, 0.2, 1) else 1
  p5 <- G(d, A(bx, by)) + ggplot2::geom_hline(yintercept = 0, colour = .KN_DARKGREY, linewidth = 0.5 * f) + ggplot2::geom_vline(xintercept = 0, colour = .KN_DARKGREY, linewidth = 0.5 * f) +
    ggplot2::geom_errorbar(A(ymin = by - 1.96 * sy, ymax = by + 1.96 * sy), width = 0, colour = .KN_DARKBLUE, alpha = 0.3 * dz, linewidth = 0.5 * f) + ggplot2::geom_errorbar(A(xmin = bx - 1.96 * sx, xmax = bx + 1.96 * sx), width = 0, orientation = "y", colour = .KN_DARKBLUE, alpha = 0.3 * dz, linewidth = 0.5 * f) +
    ggplot2::geom_abline(A(intercept = a, slope = b, linetype = name, alpha = I(alpha)), data = ln, colour = .KN_DARKBLUE, linewidth = 0.5 * f) + pts(f, "bx", "by", .KN_PT[["fig5"]]) + zcol(3) + qshape(f, 1) +
    ggplot2::scale_linetype_manual("Method", values = c(IVW = "dashed", IVW.Q = "dashed", MRegger = "solid", MRegger.Q = "solid"), labels = lab4) +
    ggplot2::guides(linetype = ggplot2::guide_legend(order = 2, ncol = 1, theme = qtop, override.aes = list(alpha = if (hq) c(0.2, 1, 0.2, 1) else 1, colour = .KN_DARKBLUE))) +   # Round 134 (A-061): one column, two were wider than the figure and cut off
    ggplot2::labs(title = title, x = if (nar) "\u03b2 exposure (variant effect\non the exposure)" else "\u03b2 exposure (variant effect on the exposure)", y = if (w_mm < 140) "\u03b2 outcome (variant effect\non the outcome)" else "\u03b2 outcome (variant effect on the outcome)") + .kn_theme(f, bold = TRUE) + ggplot2::theme(legend.box = "vertical", legend.box.just = "left")
  p5 <- .few_x(p5, w_mm)
  # Marginals: steelblue densities of the kept variants. Knigge's code adds a red (alpha 0.3) geom_density of the p > 0.05 variants,
  # which the ggplot2 of the original figure drew as a low band over just their range; it is drawn here as that band (7 % of the blue peak).
  f5 <- tryCatch({ dens <- function(v) { g <- list(ggplot2::geom_density(A(x = val), data = data.frame(val = d[[v]][!d$flag]), fill = .KN_STEEL, colour = "black", alpha = 1, linewidth = 0.2 * f))
      if (any(d$flag)) { r <- range(d[[v]][d$flag]); if (diff(r) == 0) r <- r + c(-1, 1) * 0.005 * diff(range(d[[v]]))
        g <- c(g, list(ggplot2::annotate("rect", xmin = r[1], xmax = r[2], ymin = 0, ymax = 0.07 * max(stats::density(d[[v]][!d$flag])$y), fill = "red", colour = "black", alpha = 0.3, linewidth = 0.2 * f))) }
      g }
    # Round 119 (I-195): axis_canvas has a y scale; ours replaces it (no padding) on purpose, so its "already present" message is silenced
    xd <- suppressMessages(cowplot::axis_canvas(p5, axis = "x") + dens("bx") + ggplot2::scale_y_continuous(expand = c(0, 0)))
    yd <- suppressMessages(cowplot::axis_canvas(p5, axis = "y", coord_flip = TRUE) + dens("by") + ggplot2::scale_y_continuous(expand = c(0, 0)) + ggplot2::coord_flip())
    g <- cowplot::insert_xaxis_grob(p5, xd, grid::unit(0.2, "null"), position = "top"); cowplot::ggdraw(cowplot::insert_yaxis_grob(g, yd, grid::unit(0.2, "null"), position = "right")) }, error = function(e) p5)
  # Fig 6 (mr.forest.plot): f = 0.492. Rows bottom to top: variants in data order, IVW, Egger and, with Q, IVW / Egger Cochran's Q. Points size 1.5,
  # error bars alpha 0.5 in the row colour, dotted zero line, no legend. Bands to the top variant row: with Q Egger grey 0.6, IVW grey 0.4,
  # Egger Q steelblue 0.6, IVW Q purple 0.4 (as the package draws them); without Q Egger purple 0.6, IVW darkblue 0.4.
  f <- 0.492; mo <- if (hq) c(1, 3, 2, 4) else c(1, 3)   # ln rows bottom to top: IVW, Egger, IVW Q, Egger Q
  mlab <- c("IVW", "IVW after Q filtering", "MR-Egger", "MR-Egger after Q filtering"); mcol <- if (hq) c(.KN_GREY, .KN_DARKBLUE, .KN_GREY, .KN_PURPLE) else c(.KN_DARKBLUE, NA, .KN_PURPLE, NA)
  dv <- d[.forest_rows(k), , drop = FALSE]
  qa <- 1 - (1 - level) / 2; zq <- stats::qnorm(qa); mz <- c(zq, zq, stats::qt(qa, max(nrow(k) - 2, 1)), stats::qt(qa, max(sum(keep) - 2, 1)))   # Round 134 (A-222): MR-Egger with the t distribution, as in the results
  fo <- rbind(data.frame(label = dv$id, est = dv$ratio, lo = dv$ratio - zq * dv$rse, hi = dv$ratio + zq * dv$rse, col = ifelse(dv$flag, "red", "black")),
              data.frame(label = mlab[mo], est = ln$b[mo], lo = ln$b[mo] - mz[mo] * ln$se[mo], hi = ln$b[mo] + mz[mo] * ln$se[mo], col = mcol[mo]))
  fo$label <- factor(fo$label, unique(fo$label))
  band <- function(i, fill, alpha) ggplot2::annotate("rect", xmin = ln$b[i] - mz[i] * ln$se[i], xmax = ln$b[i] + mz[i] * ln$se[i], ymin = -Inf, ymax = nrow(dv), fill = fill, alpha = alpha, colour = NA)
  bands <- if (hq) list(band(3, .KN_GREY, 0.6), band(1, .KN_GREY, 0.4), band(4, .KN_STEEL, 0.6), band(2, .KN_PURPLE, 0.4)) else list(band(3, .KN_PURPLE, 0.6), band(1, .KN_DARKBLUE, 0.4))
  f6 <- G(fo, A(est, label)) + ggplot2::geom_point(A(colour = I(col)), size = .KN_PT[["fig6"]], stroke = 0.5 * f) + ggplot2::geom_vline(xintercept = 0, linetype = 3, linewidth = 0.5 * f) +
    ggplot2::geom_errorbar(A(xmin = lo, xmax = hi, colour = I(col)), width = 0.5, orientation = "y", alpha = 0.5, linewidth = 0.5 * f) + bands +
    ggplot2::labs(title = title, x = "\u03b2 IV (ratio estimate)", y = "") + .kn_theme(f, bold = TRUE) + ggplot2::theme(legend.position = "none", plot.title.position = if (nar) "plot" else "panel")
  # Figs 7-8 (mr.funnel.plot): f = 0.348. 95 % limits (1.96 se) dotted and 3.29 se limits twodash; before Q grey, after Q darkblue alpha 0.6;
  # estimate lines darkblue (alpha 0.3 before Q), dashed for IVW and solid for MR-Egger; grey alpha 0.3 shading outside the outer limits within the data range.
  f <- 0.348
  fun <- function(m, mname) { i0 <- which(ln$name == m); i1 <- which(ln$name == paste0(m, ".Q")); ys <- seq(0, max(d$rse), length.out = 60); lty <- if (m == "IVW") "dashed" else "solid"
    lim <- function(b) data.frame(y = ys, l95 = b - 1.96 * ys, u95 = b + 1.96 * ys, l99 = b - 3.29 * ys, u99 = b + 3.29 * ys)
    f0 <- lim(ln$b[i0]); f1 <- lim(ln$b[i1]); sh <- if (hq) f1 else f0; xr <- range(c(d$ratio, f0$l99, f0$u99, if (hq) c(f1$l99, f1$u99)))
    l2 <- function(fr, v, col, alpha, lt) ggplot2::geom_line(A(x, y), data = data.frame(x = fr[[v]], y = fr$y), inherit.aes = FALSE, colour = col, alpha = alpha, linetype = lt, linewidth = 0.5 * f)
    g <- G(d, A(ratio, rse)) + ggplot2::geom_ribbon(A(y = y, xmin = xr[1], xmax = pmax(l99, xr[1])), data = sh, inherit.aes = FALSE, orientation = "y", fill = .KN_GREY, alpha = 0.3) +
      ggplot2::geom_ribbon(A(y = y, xmin = pmin(u99, xr[2]), xmax = xr[2]), data = sh, inherit.aes = FALSE, orientation = "y", fill = .KN_GREY, alpha = 0.3) +
      l2(f0, "l95", .KN_GREY, 1, "dotted") + l2(f0, "u95", .KN_GREY, 1, "dotted") + l2(f0, "l99", .KN_GREY, 1, "twodash") + l2(f0, "u99", .KN_GREY, 1, "twodash")
    if (hq) g <- g + l2(f1, "l95", .KN_DARKBLUE, 0.6, "dotted") + l2(f1, "u95", .KN_DARKBLUE, 0.6, "dotted") + l2(f1, "l99", .KN_DARKBLUE, 0.6, "twodash") + l2(f1, "u99", .KN_DARKBLUE, 0.6, "twodash")
    nm <- c(mname, paste(mname, "after Q filtering")); vl <- data.frame(x = c(ln$b[i0], ln$b[i1])[if (hq) 1:2 else 1], which = nm[if (hq) 1:2 else 1], alpha = c(0.3, 1)[if (hq) 1:2 else 1])
    g + ggplot2::geom_vline(A(xintercept = x, linetype = which, alpha = I(alpha)), data = vl, colour = .KN_DARKBLUE, linewidth = 0.5 * f) +
      ggplot2::scale_linetype_manual("Method", values = stats::setNames(c(lty, lty), nm), breaks = vl$which) + ggplot2::guides(linetype = ggplot2::guide_legend(order = 1, override.aes = list(alpha = c(0.3, 1)[seq_len(nrow(vl))]))) +
      pts(f, "ratio", "rse", .KN_PT[["funnel"]]) + zcol(2) + qshape(f, 3) + ggplot2::scale_y_reverse() +
      ggplot2::labs(title = title, x = "\u03b2 IV (ratio estimate)", y = "SE of \u03b2 IV") + .kn_theme(f) + ggplot2::theme(legend.box = "vertical", legend.box.just = "left", legend.title.position = if (nar) "top" else "left") }   # Round 134 (A-134): at 75 mm the key was wider than the figure
  list(fig5 = f5, fig6 = f6, fig7 = fun("IVW", "IVW"), fig8 = fun("MRegger", "MR-Egger"), n_flag = sum(fl), n_left = sum(fl & !keep), title = title)
}

# ---- MendelianRandomization figures (mr_plot, mr_forest, mr_funnel) ----
# The package draws for a 7.29 x 4.51 in device (its pkgdown reference figures). mrf_restyle scales every layer's line width, point size and
# stroke, and the theme's text and lines, by s = w_mm / 185.2, so a figure written w_mm wide looks as the reference does at the same zoom.
# Colours, shapes and line types are the package's own and are left unchanged.
# Where to call it, in extra_figures (report_core.R): wrap each package plot before put(), for example
#   g <- tryCatch(mrf_restyle(MendelianRandomization::mr_forest(mri, alpha = al, ordered = TRUE), wmm), error = function(e) NULL)
#   g <- tryCatch(mrf_methods_plot(mri, al, mm, wmm), error = function(e) NULL)
#   g <- tryCatch(mrf_restyle(MendelianRandomization::mr_funnel(mri, CI = TRUE), wmm), error = function(e) NULL)
#   g <- tryCatch(mrf_restyle(MendelianRandomization::mr_plot(mri, interactive = FALSE, labels = FALSE, line = "ivw", orientate = TRUE), wmm), error = function(e) NULL)
#   g <- tryCatch(mrf_restyle(MendelianRandomization::mr_plot(MendelianRandomization::mr_allmethods(mri, method = "all", alpha = al), interactive = FALSE), wmm), error = function(e) NULL)
# and give mr_plot, mr_allmethods, mr_funnel and the methods forest the reference aspect: height round(wmm / 1.617) (the variant forest keeps its height per variant).
MRF_ASPECT <- 7.29 / 4.51
#' Round 134 (A-260): the y axis reaches the intercepts of the MR-Egger lines (at most half the range of the variants further); they were cut off before the y axis.
.show_intercepts <- function(g, by) { ic <- unlist(lapply(g$layers, function(L) if (inherits(L$geom, "GeomAbline") && is.data.frame(L$data)) L$data$Intercept)); ic <- ic[is.finite(ic)]; if (!length(ic)) return(g)
  r <- range(c(0, by)); h <- diff(r) / 2; g + ggplot2::expand_limits(x = 0, y = pmin(pmax(range(ic), r[1] - h), r[2] + h)) }
# The package gives its eleven estimators three line types and four colours; here each has a line type of its own, so the lines are told apart in grey and by colour-blind readers
.own_lines <- function(g) { v <- c("Simple median" = "82", "Weighted median" = "42", "Penalized weighted median" = "12", "IVW" = "solid", "Penalized IVW" = "4212", "Robust IVW" = "421212", "Penalized robust IVW" = "8212", "MR-Egger" = "821212", "Penalized MR-Egger" = "22", "Robust MR-Egger" = "2262", "Penalized robust MR-Egger" = "44")
  tryCatch(suppressMessages(g + ggplot2::scale_linetype_manual(name = "Method", breaks = names(v), values = v)), error = function(e) g) }
.few_x <- function(g, w_mm) { if (!inherits(g, "ggplot") || w_mm >= 110) return(g)   # Round 134 (A-130): its legend stands beside the plot, so a narrow figure has room for three numbers on the x axis
  sc <- g$scales$get_scales("x"); if (is.null(sc)) g + ggplot2::scale_x_continuous(n.breaks = 3) else { sc <- sc$clone(); sc$n.breaks <- 3; suppressMessages(g + sc) } }
# Round 134 (A-144): in a narrow figure the key of the all-methods plot stands under it in two columns; beside it the panel kept 10 mm and its numbers ran together
.key_below <- function(g, w_mm) { if (!inherits(g, "ggplot") || w_mm >= 110) return(g); k <- function() ggplot2::guide_legend(ncol = 2, title.position = "top")
  .few_x(g + ggplot2::theme(legend.position = "bottom", legend.key.width = grid::unit(5, "mm"), legend.key.height = grid::unit(3.2, "mm"), legend.margin = ggplot2::margin(0, 0, 0, 0)) + ggplot2::guides(colour = k(), linetype = k()), w_mm) }
#' Round 134 (A-177): the key of the radial MVMR plots names the exposures. Beside the plot it was as wide as the longest name, so long names pushed the whole plot
#' off the page. It stands under the plot, the names wrapped to the width of the figure. RMVMR has seven colours: from the eighth exposure on neither the line nor
#' the points were drawn; they get colours of their own here.
RADIAL_PAL <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#D55E00", "#0072B2", "#CC79A7", "#000000", "#999999", "#882255", "#44AA99", "#332288", "#AA4499", "#117733", "#661100", "#6699CC")
#' Round 134 (A-295): plot_rmvmr ends its axes 5 beyond the data. When the points then take less than two thirds of an axis, that axis follows the points.
.tight_axes <- function(g) tryCatch({ b <- ggplot2::ggplot_build(g); p <- do.call(rbind, lapply(seq_along(g$layers), function(i) if (inherits(g$layers[[i]]$geom, "GeomPoint")) b$data[[i]][, c("x", "y")])); p <- p[is.finite(p$x) & is.finite(p$y), , drop = FALSE]; if (!nrow(p)) return(g)
  rx <- range(c(0, p$x)); ry <- range(c(0, p$y)); lim <- function(k) { v <- g$scales$get_scales(k)$limits; if (is.numeric(v) && length(v) == 2L && all(is.finite(v))) v else NULL }; lx <- lim("x"); ly <- lim("y")
  nx <- !is.null(lx) && diff(rx) > 0 && diff(rx) < diff(lx) * 2 / 3; ny <- !is.null(ly) && diff(ry) > 0 && diff(ry) < diff(ly) * 2 / 3; if (!nx && !ny) return(g)
  g + ggplot2::coord_cartesian(xlim = if (nx) rx * 1.05 else lx, ylim = if (ny) ry + c(-1, 1) * 0.05 * diff(ry) else ly) }, error = function(e) g)
.radial_key <- function(g, exposures, w_mm) { g <- .tight_axes(g)
  K <- length(exposures); pal <- rep_len(RADIAL_PAL, K); id <- paste0("Exposure_", seq_len(K)); sg <- which(vapply(g$layers, function(L) inherits(L$geom, "GeomSegment"), TRUE))
  for (i in seq_along(sg)) if (i <= K) { L <- g$layers[[sg[i]]]; p <- L$aes_params; k <- intersect(c("colour", "color"), names(p)); if (length(k)) { p[k] <- NULL; p$colour <- pal[i]; L$aes_params <- p } }
  # Round 134 (A-261): each exposure has its own symbol too, for a print without colours
  for (i in seq_along(g$layers)) { L <- g$layers[[i]]; if (inherits(L$geom, "GeomPoint")) { mp <- (L$mapping$colour %||% g$mapping$colour); if (!is.null(mp)) { if (is.null(L$mapping)) L$mapping <- ggplot2::aes(); L$mapping$shape <- mp } } }
  g <- g + ggplot2::scale_shape_manual(values = stats::setNames(rep_len(c(16, 17, 15, 18, 3, 4, 8, 7, 10, 12), K), id), guide = "none")
  z <- min(11, max(7, 11 * w_mm / 140)); n <- floor((w_mm - 14) / (0.52 * z * 0.3528))
  lb <- vapply(as.character(exposures), function(x) paste(.wrap_n(x, n), collapse = "\n"), "", USE.NAMES = FALSE)
  suppressMessages(g + ggplot2::scale_colour_manual(values = stats::setNames(pal, id), breaks = id, limits = id, labels = stats::setNames(lb, id), name = "Exposure")) +
    ggplot2::theme(legend.position = "bottom", legend.location = "plot", legend.justification = "left", legend.text = ggplot2::element_text(size = z, lineheight = 0.95), legend.title = ggplot2::element_text(size = z), legend.key.spacing.y = grid::unit(1, "mm"), legend.margin = ggplot2::margin(0, 0, 0, 0)) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 1, title.position = "top", override.aes = list(size = 2.4, shape = rep_len(c(16, 17, 15, 18, 3, 4, 8, 7, 10, 12), K))), shape = "none") }
mrf_restyle <- function(g, w_mm = 140, ref_mm = 185.2) {
  if (!inherits(g, "ggplot")) return(g); s <- w_mm / ref_mm
  for (L in g$layers) { p <- L$aes_params
    if (inherits(L$geom, "GeomErrorbar") && is.null(L$geom_params$width) && is.null(L$stat_params$width) && is.null(p$width)) L$geom_params$width <- 0   # Round 134 (A-071): the default cap is 90 percent of the smallest distance between variants, very wide with few variants
    if (inherits(L$geom, "GeomPoint")) { L$aes_params$size <- (if (is.null(p$size)) 1.5 else p$size) * s; L$aes_params$stroke <- (if (is.null(p$stroke)) 0.5 else p$stroke) * s }
    else if (inherits(L$geom, c("GeomText", "GeomLabel"))) L$aes_params$size <- (if (is.null(p$size)) 3.88 else p$size) * s
    else { L$aes_params$linewidth <- (if (!is.null(p$linewidth)) p$linewidth else if (!is.null(p$size)) p$size else 0.5) * s; L$aes_params$size <- NULL } }
  # Round 134 (A-126): no letter under 5.5 pt; at one journal column the variant labels of mr_forest were 4 pt. Axis and legend text is 0.8 of the base text, so its floor is 5.5 / 0.8.
  th <- g$theme; if (is.null(th$text)) g <- g + ggplot2::theme(text = ggplot2::element_text(size = 11), line = ggplot2::element_line(linewidth = 0.5), rect = ggplot2::element_rect(linewidth = 0.5))
  mods <- list(legend.key.size = grid::unit(1.2 * s, "lines"))
  for (nm in names(g$theme)) { el <- g$theme[[nm]]; sz <- tryCatch(el$size, error = function(e) NULL); lw <- tryCatch(el$linewidth, error = function(e) NULL)
    if (inherits(el, "element_text") && is.numeric(sz) && !inherits(sz, "rel")) mods[[nm]] <- ggplot2::element_text(size = max(sz * s, if (nm == "text") 5.5 / 0.8 else 5.5))
    if (inherits(el, "element_line") && is.numeric(lw) && !inherits(lw, "rel")) mods[[nm]] <- ggplot2::element_line(linewidth = lw * s)
    if (inherits(el, "element_rect") && is.numeric(lw) && !inherits(lw, "rel")) mods[[nm]] <- ggplot2::element_rect(linewidth = lw * s) }
  # Round 134 (A-135): mr_plot leaves no room between the tick marks and their numbers; at least 2 pt
  for (nm in c("axis.text.x", "axis.text.y")) { i <- if (nm == "axis.text.x") 1L else 2L; m <- tryCatch(as.numeric(g$theme[[nm]]$margin), error = function(e) numeric())
    if (length(m) == 4L && all(is.finite(m)) && m[i] < 2) { m[i] <- 2; sz <- mods[[nm]]$size; mods[[nm]] <- ggplot2::element_text(size = sz, margin = ggplot2::margin(m[1], m[2], m[3], m[4])) } }
  g + do.call(ggplot2::theme, mods)
}
# Round 134 (A-070): variant forest plot. With 3 variants the package takes a fixed-effect IVW, the main table multiplicative random effects; the diamond takes the saved IVW result.
mrf_variants_plot <- function(mri, alpha = 0.05, w_mm = 140, ce = NULL, show = NULL) {   # Round 134 (A-076): show = the ids of the variants to draw
  g <- MendelianRandomization::mr_forest(mri, alpha = alpha, ordered = TRUE); i <- if (is.null(ce)) integer(0) else which(ce$method == "ivw_mre")[1]
  if (length(i) && !is.na(i)) { d <- g$data; r <- which(as.character(d$snps) == "IVW estimate"); if (length(r) != 1L) stop("the IVW row of this figure was not found")
    d$estimates[r] <- ce$estimate[i]; d$CI_lower[r] <- ce$ci_lower[i]; d$CI_upper[r] <- ce$ci_upper[i]; g$data <- d
    for (l in seq_along(g$layers)) { z <- g$layers[[l]]$data; if (is.data.frame(z) && all(c("snps", "estimates") %in% names(z))) { q <- as.character(z$snps) == "IVW estimate"; z$estimates[q] <- ce$estimate[i]; if ("CI_lower" %in% names(z)) { z$CI_lower[q] <- ce$ci_lower[i]; z$CI_upper[q] <- ce$ci_upper[i] }; g$layers[[l]]$data <- z } } }
  if (!is.null(show)) { kp <- function(z) droplevels(z[as.character(z$snps) %in% c(show, "IVW estimate"), , drop = FALSE]); g$data <- kp(g$data)
    for (l in seq_along(g$layers)) { z <- g$layers[[l]]$data; if (is.data.frame(z) && "snps" %in% names(z)) g$layers[[l]]$data <- kp(z) } }
  mrf_restyle(g, w_mm)
}
# Methods forest plot (mr_forest with snp_estimates = FALSE), restyled; call in place of the second mr_forest in extra_figures.
# Round 134 (A-063): ce = the saved results of the pair. mr_forest computes every method again with the package's defaults, so ConMix, the
# median, the mode and MR-Egger had other intervals than the main table; the drawing now takes the saved numbers.
.MRF_LABELS <- c("IVW estimate" = "ivw", "Simple median estimate" = "median", "Weighted median estimate" = "wmedian", "MR-Egger estimate" = "egger", "Maximum likelihood estimate" = "maxlik", "Mode-based estimate" = "mbe", "Contamination mixture estimate" = "conmix")
mrf_methods_plot <- function(mri, alpha = 0.05, methods = c("ivw", "median", "egger"), w_mm = 140, ce = NULL) {
  # Round 134 (A-139): the figure shows the saved estimates; a method the package cannot fit again here (the mode-based one with equal ratio estimates) is left out alone, not with the whole figure
  mf <- function(m) MendelianRandomization::mr_forest(mri, alpha = alpha, snp_estimates = FALSE, methods = m)
  g <- tryCatch(mf(methods), error = function(e) { can <- vapply(methods, function(m) !inherits(try(mf(m), silent = TRUE), "try-error"), TRUE); if (!any(can)) stop(e); mf(methods[can]) })
  if (!is.null(ce)) { d <- g$data; key <- unname(.MRF_LABELS[as.character(d$snps)]); own <- names(.MRF_METHODS)[match(key, .MRF_METHODS)]
    for (i in seq_along(key)) { m <- intersect(names(.MRF_METHODS)[.MRF_METHODS %in% key[i]], ce$method); if (length(m)) own[i] <- m[1] }
    j <- match(own, ce$method); if (anyNA(j)) stop("a method of this figure has no saved result")
    d$estimates <- ce$estimate[j]; d$CI_lower <- ce$ci_lower[j]; d$CI_upper <- ce$ci_upper[j]; g$data <- d
    for (l in seq_along(g$layers)) { z <- g$layers[[l]]$data; if (is.data.frame(z) && all(c("snps", "estimates") %in% names(z))) { z$estimates <- d$estimates[match(as.character(z$snps), as.character(d$snps))]; g$layers[[l]]$data <- z } } }
  mrf_restyle(g, w_mm)
}

#' Round 118 (I-66, I-97, I-108): the data-check points of the Limitations, one per finding, with the pairs it concerns named once by
#' their trait names ("a sex-specific GWAS combined with a sex-combined one (Age at menarche -> Body mass index; ...)").
.val_points <- function(rv, ctxs = list()) {
  ds <- as.character(rv$dataset %||% rep("", nrow(rv))); ds[is.na(ds)] <- ""; fd <- sub("[.]$", "", as.character(rv$found))
  fd <- vapply(seq_along(fd), function(i) if (nzchar(ds[i]) && startsWith(fd[i], paste0(ds[i], " "))) paste0(if (grepl(" -> ", ds[i], fixed = TRUE)) "The pair" else "The dataset", substring(fd[i], nchar(ds[i]) + 1L)) else fd[i], "")   # Round 118 (I-108): the names once, in brackets
  ds <- vapply(ds, function(d) .val_trait_label(d, ctxs), "")
  keys <- unique(fd)
  vapply(keys, function(k) { d <- unique(ds[fd == k & nzchar(ds)]); x <- paste0(tolower(substr(k, 1, 1)), substring(k, 2))
    if (grepl("^[A-Z]{2,}|^GWAS", k)) x <- k
    if (length(d) > 1L) x <- sub("^the (pair|dataset) ", "each \\1 ", x)
    if (length(d)) sprintf("%s (%s)", x, paste(d, collapse = "; ")) else x }, "") |> paste(collapse = "; ")
}
.val_trait_label <- function(d, ctxs = list()) {
  if (!nzchar(d)) return(d)
  one <- function(x) { x <- trimws(x)
    # Round 146 (A-734): the dataset is looked up first ("library name (trait)"); a trait name with brackets or commas was split at its first bracket
    if (is.null(tryCatch(library_recipe(x), error = function(e) NULL))) for (i in rev(gregexpr(" (", x, fixed = TRUE)[[1]])) if (i > 1L) { l <- substr(x, 1L, i - 1L)
      if (!is.null(tryCatch(library_recipe(l), error = function(e) NULL))) return(tryCatch(.disp_id(paste0("lib:", l), l), error = function(e) disp_name(l))) }
    if (is.null(tryCatch(library_recipe(x), error = function(e) NULL)) && grepl("^.+ \\(.+, [^,()]+\\)$", x)) return(sub("^(.+?) \\((.+), ([^,()]+)\\)$", "\\2 (\\3)", x, perl = TRUE))   # Round 122 (I-470): "library name (trait, ID)" reads "trait (ID)"
    tryCatch(.disp_id(paste0("lib:", x), x), error = function(e) disp_name(x)) }
  sides <- strsplit(d, " -> ", fixed = TRUE)[[1]]
  paste(vapply(sides, function(sd) paste(vapply(strsplit(sd, " + ", fixed = TRUE)[[1]], one, ""), collapse = " + "), ""), collapse = " -> ")
}

#' Round 118 (I-68): OpenGWAS data are on the forward strand, but palindromic variants are still aligned with action 2, the TwoSampleMR
#' default, as published TwoSampleMR analyses do; the sentence says so and where the other action can be compared.
.og_action2_text <- function() "Although OpenGWAS aligns its datasets to the forward strand of the reference genome, palindromic variants were aligned with harmonisation action 2, the TwoSampleMR default, as in most published analyses of these data; keeping them (action 1) can be compared as a sensitivity analysis."

#' Round 118 (I-74, I-78): every sensitivity set of a primary pair (leave-out sets, ties, allele-frequency flags, harmonisation actions),
#' with its results and a label that says why it was run.
.sens_label <- function(x) {
  k <- x$kind %||% ""; n <- length(unlist(x$remove))
  if (grepl("^harm[123]$", k)) return(c("1" = "All palindromic variants kept (harmonisation action 1)", "2" = "Ambiguous palindromic variants dropped (harmonisation action 2)", "3" = "No palindromic variants (harmonisation action 3)")[[as.character(x$action %||% sub("^harm", "", k))]])   # Round 119 (I-127C): plain names
  if (identical(k, "palcut")) return(sprintf("Palindromic variants with MAF cut-off %s%s", format(x$pal$cut %||% PAL_CUT), if (identical(x$pal$nofreq, "forward")) ", no-frequency datasets taken as forward strand" else ""))
  if (identical(k, "screen")) return(sprintf("Instrument screen, %s: without %d variant%s", x$choice %||% "saved choice", n, if (n == 1L) "" else "s"))
  if (identical(k, "proxy")) return(sprintf("Without the %d instrument%s found through an outcome proxy", n, if (n == 1L) "" else "s"))
  if (identical(k, "ties")) return("Ties: strongest variant kept")
  if (identical(k, "eaf")) return(sprintf("Without the %d variant%s flagged by the allele-frequency check", n, if (n == 1L) "" else "s"))
  w <- x$why %||% ""; sprintf("Without %d variant%s%s", n, if (n == 1L) "" else "s", if (nzchar(w)) paste0(" ", w) else "")
}
.sens_sets <- function(h, folder) {
  ss <- Filter(function(x) identical(x$parent, folder) && !is.null(x$folder) && dir.exists(file.path(h$dir, "03_pairs", x$folder)), sens_now(h, folder))
  lapply(ss, function(x) { x$pay <- pair_payload(h$dir, x$folder); x$label_text <- .sens_label(x); x })
}
.sens_q <- function(pay) {
  q <- Filter(function(d) identical(d$method, "ivw_mre") && identical(d$name, "cochran_q"), pay$diagnostics %||% list())
  it <- Filter(function(e) identical(e$method, "egger") && identical(e$estimand, "pleiotropy_intercept"), pay$estimates %||% list())
  nu <- function(x) suppressWarnings(as.numeric(x %||% NA))
  list(q = if (length(q)) nu(q[[1]]$value) else NA_real_, df = if (length(q)) nu(q[[1]]$df) else NA_real_, qp = if (length(q)) nu(q[[1]]$p) else NA_real_,
       ie = if (length(it)) nu(it[[1]]$estimate) else NA_real_, ise = if (length(it)) nu(it[[1]]$se) else NA_real_, il = if (length(it)) nu(it[[1]]$ci_lower) else NA_real_, iu = if (length(it)) nu(it[[1]]$ci_upper) else NA_real_, ip = if (length(it)) nu(it[[1]]$p) else NA_real_)
}
#' One row per method and set; the MR-Egger intercept and Cochran's Q with its df of the set on every row of it (full precision).
sens_table <- function(ctxs) {
  rows <- list()
  for (i in seq_along(ctxs)) for (ss in ctxs[[i]]$sens_all %||% list()) {
    ce <- Filter(function(e) identical(e$estimand, "causal_effect"), ss$pay$estimates %||% list()); if (!length(ce)) next
    g <- .sens_q(ss$pay); nu <- function(x) suppressWarnings(as.numeric(x %||% NA))
    rows[[length(rows) + 1L]] <- data.frame(pair = i, exposure = ctxs[[i]]$p$exName, outcome = ctxs[[i]]$p$outName, set = ss$label_text, folder = ss$folder,
      variants_left_out = paste(unlist(ss$remove), collapse = ";"), method = vapply(ce, function(e) as.character(e$method_name %||% .method_label(e$method)), ""), method_id = vapply(ce, `[[`, "", "method"),
      estimate = vapply(ce, function(e) nu(e$estimate), 0), se = vapply(ce, function(e) nu(e$se), 0), ci_lower = vapply(ce, function(e) nu(e$ci_lower), 0), ci_upper = vapply(ce, function(e) nu(e$ci_upper), 0),
      p = vapply(ce, function(e) nu(e$p), 0), p_resolution = vapply(ce, function(e) nu(e$p_resolution), 0), instruments = vapply(ce, function(e) nu(e$n_ivs_used), 0),
      not_rerun = sens_left_text(.sens_left(ctxs[[i]], ss)), egger_intercept = g$ie, egger_intercept_se = g$ise, egger_intercept_ci_lower = g$il, egger_intercept_ci_upper = g$iu, egger_intercept_p = g$ip, cochran_q = g$q, cochran_q_df = g$df, cochran_q_p = g$qp, ci_level = vapply(ce, function(e) { v <- nu(e$ci_level); if (is.finite(v)) v else 0.95 }, 0), stringsAsFactors = FALSE)
  }
  if (length(rows)) do.call(rbind, rows) else NULL
}
.sens_summary <- function(ctxs) {
  st <- sens_table(ctxs); if (is.null(st)) return(NULL)
  d <- data.frame(Pair = st$pair, Set = st$set, Method = st$method, `Estimate (BETA or log OR)` = .fnum(st$estimate), `SE (of BETA or log OR)` = ifelse(is.finite(st$se), .fnum(st$se), "\u2013"), `Confidence interval` = ifelse(is.finite(st$ci_lower) & is.finite(st$ci_upper), sprintf("%s to %s", .fnum(st$ci_lower), .fnum(st$ci_upper)), "\u2013"), `P value` = ifelse(is.na(st$p), "\u2013", .fp_res(st$p, st$p_resolution)), Instruments = st$instruments, check.names = FALSE, stringsAsFactors = FALSE)
  names(d) <- sub("BETA", "\u03b2", names(d), fixed = TRUE)   # Round 119 (I-162): the Greek letter as an escape, right in any locale
  k <- !duplicated(paste(st$pair, st$folder))
  h <- data.frame(Pair = st$pair[k], Set = st$set[k], `MR-Egger intercept (95% CI)` = ifelse(is.finite(st$egger_intercept[k]), sprintf("%s (%s to %s)", .fnum(st$egger_intercept[k]), .fnum(st$egger_intercept_ci_lower[k]), .fnum(st$egger_intercept_ci_upper[k])), "not run"), `Intercept SE` = ifelse(is.finite(st$egger_intercept_se[k]), .fnum(st$egger_intercept_se[k]), ""),
                  `Intercept P` = ifelse(is.finite(st$egger_intercept_p[k]), .fp(st$egger_intercept_p[k]), ""), `Cochran's Q (df)` = ifelse(is.finite(st$cochran_q[k]), sprintf("%s (%s)", .fnum(st$cochran_q[k]), st$cochran_q_df[k]), ""), `Q P` = ifelse(is.finite(st$cochran_q_p[k]), .fp(st$cochran_q_p[k]), ""), check.names = FALSE, stringsAsFactors = FALSE)
  names(h)[3] <- sprintf("MR-Egger intercept (%s)", .ci_head(st$ci_level)); names(d)[names(d) == "Confidence interval"] <- if (identical(.ci_head(st$ci_level), "CI")) "Confidence interval" else sub("CI$", "confidence interval", .ci_head(st$ci_level))   # Round 131 (A-027)
  list(est = d, het = h)
}
sens_blocks <- function(ctxs) {
  s <- .sens_summary(ctxs); if (is.null(s)) return(list())
  list(list(type = "h2", text = "Sensitivity analyses"), list(type = "table", data = s$est), list(type = "table", data = s$het),
       list(type = "note", text = "Each set reruns the primary method set on changed instruments, except the methods named in the text as not rerun (outlier detectors, which suggest the set, and methods that need more variants); the reason is in the set's name. Every number is in the supplement workbook (sheet Sensitivity analyses)."))
}
sens_html <- function(ctxs, esc) {
  s <- .sens_summary(ctxs); if (is.null(s)) return("")
  tb <- function(d) paste0("<table><thead><tr>", paste(sprintf("<th>%s</th>", esc(names(d))), collapse = ""), "</tr></thead><tbody>", paste(vapply(seq_len(nrow(d)), function(i) paste0("<tr>", paste(sprintf("<td>%s</td>", esc(unlist(d[i, ]))), collapse = ""), "</tr>"), ""), collapse = ""), "</tbody></table>")
  paste0("<h2>Sensitivity analyses</h2>", tb(s$est), tb(s$het), "<p>Each set reruns the primary method set on changed instruments, except the methods named in the text as not rerun (outlier detectors, which suggest the set, and methods that need more variants); the reason is in the set's name. Every number is in the supplement workbook (sheet Sensitivity analyses).</p>")
}
sens_sentence <- function(cx, ss) {
  ce <- Filter(function(e) identical(e$estimand, "causal_effect"), ss$pay$estimates %||% list()); g <- .sens_q(ss$pay)
  iv <- Filter(function(e) identical(e$method, "ivw_mre"), ce); eg <- Filter(function(e) identical(e$method, "egger"), ce)
  ph <- function(e) .ci_phrase(as.data.frame(e[c("estimate", "ci_lower", "ci_upper", "ci_level", "p")]), e$scale)
  # Round 119 (I-119, I-125h): the methods rerun are named (not only counted), the others are in the supplement, and the methods not
  # rerun in this set are named with the reason
  shown <- c(if (length(iv)) "ivw_mre", if (length(eg)) "egger"); oth <- setdiff(vapply(ce, `[[`, "", "method"), shown)
  left <- sens_left_text(.sens_left(cx, ss))
  paste0(sprintf("Sensitivity analysis for %s -> %s, %s: ", cx$p$exName, cx$p$outName, tolower(substr(ss$label_text, 1, 1)) |> paste0(substring(ss$label_text, 2))),
         paste(c(if (length(iv)) paste("IVW", ph(iv[[1]])), if (length(eg)) paste("MR-Egger", ph(eg[[1]])), if (is.finite(g$ip)) sprintf("MR-Egger intercept P %s", .fp(g$ip)), if (is.finite(g$q)) sprintf("Cochran's Q %s on %s df, P %s", .fnum(g$q), g$df, .fp(g$qp))), collapse = "; "), ".",
         if (length(oth)) sprintf(" The other %s rerun in this set (%s) %s in the supplement workbook (sheet Sensitivity analyses).", if (length(oth) == 1L) "method" else sprintf("%d methods", length(oth)), paste(vapply(oth, .method_label, ""), collapse = ", "), if (length(oth) == 1L) "is" else "are") else "",
         if (nzchar(left)) paste0(" ", left) else "")
}
#' Round 119 (I-119): methods a set did not rerun, from its record (sets saved since Round 119) or from the methods that ran in each.
.sens_left <- function(cx, ss) {
  if (!is.null(ss$not_run)) return(ss$not_run)
  a <- unlist(cx$pay$methods_run); if (!length(a)) a <- unique(vapply(cx$pay$estimates %||% list(), `[[`, "", "method"))
  b <- unique(c(unlist(ss$pay$methods_run), vapply(ss$pay$estimates %||% list(), `[[`, "", "method"), vapply(ss$pay$diagnostics %||% list(), `[[`, "", "method")))
  miss <- setdiff(a, b); if (!length(miss)) return(list())
  lapply(miss, function(m) list(method = m, name = unname(METHOD_NAMES[m] %||% m), why = if (m %in% c("presso", "radial", "radegger")) "detector" else if (m %in% c("steiger", "loo")) m else "few"))
}

REFS$yavorska2017 <- list(pmid = "28398548", key = "Yavorska2017", authors = "Yavorska OO, Burgess S.", title = "MendelianRandomization: an R package for performing Mendelian randomization analyses using summarized data", journal = "Int J Epidemiol", year = "2017", vol = "46", pages = "1734-1739", doi = "10.1093/ije/dyx034")   # Round 118 (I-83)
REFS$spiller2019 <- list(pmid = "", key = "Spiller2019", authors = "Spiller W, Davies NM, Palmer TM.", title = "Software application profile: mrrobust, a tool for performing two-sample summary Mendelian randomization analyses", journal = "Int J Epidemiol", year = "2019", vol = "48", pages = "684-690", doi = "10.1093/ije/dyy195")
REFS$knigge <- list(pmid = "", key = "Knigge", authors = "Knigge M.", title = "mendelianrandomization: R functions for Mendelian randomization plots (GitHub repository matthijsknigge/mendelianrandomization)", journal = "", year = "n.d.", vol = "", pages = "", doi = "")
REFS$lederer2006 <- list(pmid = "", key = "Lederer2006", authors = "Lederer W, K\u00fcchenhoff H.", title = "A short introduction to the SIMEX and MCSIMEX", journal = "R News", year = "2006", vol = "6", pages = "26-31", doi = "")
#' Round 118 (I-83, I-108 point 7): one sentence naming the packages and published layouts behind the extra figures, with their references.
figure_software_text <- function(keys) {
  v <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "?")
  bits <- character(); refs <- character()
  if (any(startsWith(keys, "mr_"))) { bits <- c(bits, sprintf("the plotting functions of the MendelianRandomization package (version %s) [Yavorska 2017]", v("MendelianRandomization"))); refs <- c(refs, "yavorska2017") }
  if (any(keys %in% c("mode_density", "mregger", "mregger_simex"))) { bits <- c(bits, "the layouts of the mrrobust Stata package (redrawn in R) [Spiller 2019]"); refs <- c(refs, "spiller2019") }
  if ("mregger_simex" %in% keys) { bits <- c(bits, sprintf("the simex package (version %s) [Lederer 2006]", v("simex"))); refs <- c(refs, "lederer2006") }
  if (any(startsWith(keys, "knigge_"))) { bits <- c(bits, "the layouts of matthijsknigge/mendelianrandomization (redrawn in R) [Knigge n.d.]"); refs <- c(refs, "knigge") }
  if (any(startsWith(keys, "mvmr_radial"))) { bits <- c(bits, sprintf("the RMVMR package (version %s) [Sanderson 2021]", v("RMVMR"))); refs <- c(refs, "sanderson2021") }
  list(text = if (length(bits)) sprintf("Supplementary figures were drawn in R with ggplot2 (version %s) using %s.", v("ggplot2"), .and_join(bits)) else "", refs = refs)
}

#' Round 118 (I-84): the R packages behind a package build: those the adapters of the methods used name, the figure packages and the
#' app's own dependencies, with the installed version and the GitHub commit when the package was installed from GitHub.
# Round 119 (I-363, Windows package 21 Dec): a sensitivity set's stored label ("Sample insomnia [harmonisation: action 1]", "[without 1]") names
# its folder; in the texts of the package it is said in words (the screen uses plainLbl in studio.js)
plain_set_label <- function(x) {
  x <- as.character(x %||% "")
  for (k in 1:3) x <- sub(sprintf(" \\[harmonisation: action %d\\]", k), sprintf(" (sensitivity analysis: %s)", c("all palindromic variants kept", "ambiguous palindromic variants dropped", "no palindromic variants")[k]), x)
  x <- sub(" \\[palindromic: MAF cut-off ([^],]+)(, no-frequency forward)?\\]", " (sensitivity analysis: palindromic variants with a MAF cut-off of \\1\\2)", x)
  x <- sub(" \\[ties: strongest\\]", " (sensitivity analysis: ties, strongest variant kept)", x)
  x <- sub(" \\[without 1\\]", " (sensitivity analysis: 1 variant left out)", x)
  sub(" \\[without ([0-9]+)\\]", " (sensitivity analysis: \\1 variants left out)", x)
}
# Round 119 (I-362): the GitHub repository of each package MR Studio installs from a pinned commit (as in .github/workflows/prototype.yml)
PKG_REPOS <- c(TwoSampleMR = "MRCIEU/TwoSampleMR", MRMix = "gqi/MRMix", MRPRESSO = "rondolab/MR-PRESSO", RadialMR = "WSpiller/RadialMR", mr.raps = "qingyuanzhao/mr.raps",
  GenomicSEM = "GenomicSEM/GenomicSEM", MRcML = "xue-hr/MRcML", MRCD = "xue-hr/MRCD", BiDirectCausal = "xue-hr/BiDirectCausal", lhcMR = "LizaDarrous/lhcMR", MRlap = "n-mounier/MRlap",
  MRAPSS = "YangLabHKUST/MR-APSS", cause = "jean997/cause", BWMR = "jiazhao97/BWMR", gsmr2 = "JianYang-Lab/gsmr2", mrclust = "cnfoley/mrclust", GRAPPLE = "jingshuw/GRAPPLE")   # Round 134 (A-305): the last four
# Round 134 (A-219): the R packages named in the scripts across pairs (bidirectional MR-cML, LHC-MR, CAUSE, MRlap, MR-APSS and others)
across_packages <- function(dir) {
  f <- if (length(dir) == 1L && dir.exists(file.path(dir, "04_across_pairs"))) list.files(file.path(dir, "04_across_pairs"), "[.]R$", recursive = TRUE, full.names = TRUE) else character(); if (!length(f)) return(character())
  l <- unlist(lapply(f, readLines, warn = FALSE)); l <- l[!grepl("^\\s*#", l)]; g <- function(rx) unlist(regmatches(l, gregexpr(rx, l, perl = TRUE)))
  p <- c(sub("::$", "", g("[A-Za-z][A-Za-z0-9.]*(?=:::?)")), sub("^library\\(", "", g("library\\([A-Za-z][A-Za-z0-9.]*")), if (any(grepl("requireNamespace(p", l, fixed = TRUE))) gsub("\"", "", g("\"[A-Za-z][A-Za-z0-9.]*\"")))
  p <- unique(p); setdiff(p[vapply(p, function(x) nzchar(system.file(package = x)), TRUE)], rownames(utils::installed.packages(priority = "base"))) }
r_package_list <- function(ctxs, dir = character()) {
  used <- unique(unlist(lapply(ctxs, function(x) x$methods))); ad <- tryCatch(param_adapters(), error = function(e) list())
  mp <- unique(unlist(lapply(intersect(used, names(ad)), function(m) names(ad[[m]]$packages %||% list()))))
  mp <- unique(c(mp, across_packages(dir))); pk <- unique(c(mp, if (any(vapply(ctxs, function(x) isTRUE(x$mv) || isTRUE(x$p$mv), TRUE))) "RMVMR", "TwoSampleMR", "MendelianRandomization", "ggplot2", "jsonlite", "digest", "readxl", "simex", "RadialMR", "MRPRESSO", "robustbase"))
  # Round 119 (full speed check): radix order is the same in every locale, so the list (and its checksum) does not depend on the computer's language
  # Round 119 (I-314): a package a chosen method needs stays listed when it is not installed where the package is built (it was dropped,
  # so a capsule of an MVMR-GRAPPLE pair did not name GRAPPLE); the fixed packages are still listed only when installed
  inst <- vapply(pk, function(p) nzchar(system.file(package = p)), TRUE)
  pk <- sort(pk[inst | pk %in% mp], method = "radix")
  pins <- list(); for (a in ad) for (n in names(a$packages %||% list())) { v <- as.character(a$packages[[n]])[1]; if (grepl("^[0-9a-f]{40}$", v) && is.null(pins[[n]])) pins[[n]] <- v }
  d <- lapply(pk, function(p) { if (!nzchar(system.file(package = p))) return(data.frame(package = p, version = "not installed when this package was built", source = "unknown", repository = "", commit = "", stringsAsFactors = FALSE))
    ds <- tryCatch(utils::packageDescription(p), error = function(e) list())
    # Round 119 (I-362, Windows package 21 Dec): the bundle installs the GitHub packages from checkouts at the commits MR Studio pins, so their
    # DESCRIPTION has no Remote fields and the list said "unknown" with no commit (while the report named the commits); the pin is used then
    if (is.null(ds$RemoteSha) && !is.null(pins[[p]])) return(data.frame(package = p, version = as.character(ds$Version %||% ""), source = "GitHub (the commit MR Studio pins)",
      repository = if (p %in% names(PKG_REPOS)) PKG_REPOS[[p]] else "", commit = pins[[p]], stringsAsFactors = FALSE))
    data.frame(package = p, version = as.character(ds$Version %||% ""), source = if (!is.null(ds$RemoteType)) as.character(ds$RemoteType) else as.character(ds$Repository %||% "unknown"),
               repository = if (!is.null(ds$RemoteUsername)) paste0(ds$RemoteUsername, "/", ds$RemoteRepo %||% p) else "", commit = as.character(ds$RemoteSha %||% ""), stringsAsFactors = FALSE) })
  do.call(rbind, d)
}
.csv_raw <- function(d) { tc <- textConnection("x", "w", local = TRUE); utils::write.csv(d, tc, row.names = FALSE); close(tc); .txt(c(x, "")) }

#' Round 118 (I-85): the package README names each file by its path inside the package and says what it is for.
PKG_FILE_ROLES <- c("report.html" = "the report, for a browser", "journal_check.txt" = "word counts, display items and figure resolution against the chosen journal preset", "report.pdf" = "the report as PDF", "report.docx" = "the report in Word, to edit",
  "draft_methods_results_limitations.docx" = "draft Methods, Results and Limitations text for the manuscript", "supplement_tables.xlsx" = "supplementary tables: every estimate, diagnostic, setting and instrument", "palindromic_variants.xlsx" = "every palindromic variant, what happened to it and, when the comparison was run, the estimates with and without them", "palindromic_variants.docx" = "Methods and Results paragraphs on the palindromic variants",
  "strobe_mr_checklist.docx" = "the STROBE-MR checklist, filled where the analysis records it", "plain_language_summary.txt" = "a plain-language summary for patients and the press, from fixed wording (the graphical abstract is figures/graphical_abstract)", "references.bib" = "references (BibTeX)", "references.ris" = "references (RIS, for EndNote or Zotero)",
  "reproducibility_capsule.zip" = "every pair folder with its scripts, data and results, to rerun the analysis, and its own SHA256SUMS.txt", "validation_summary.csv" = "the data checks before the run", "scale_conversions.csv" = "the datasets converted from the 0/1 (linear) scale to log odds ratios before the analysis, with k and the formula",
  "R_PACKAGES.csv" = "the R packages used, with versions and commits", "SHA256SUMS.txt" = "the SHA-256 checksum of every other file of the package", "README.txt" = "this file")
pkg_file_lines <- function(made, pk) {
  rel <- sub(paste0("^.*", basename(pk), "/"), "", made); top <- rel[!grepl("/", rel)]; sub_ <- rel[grepl("/", rel)]
  isd <- dir.exists(file.path(pk, top)); dtop <- top[isd]; top <- top[!isd]   # Round 118: a folder added whole is a folder, not a file
  sub_ <- unique(c(sub_, unlist(lapply(dtop, function(d) file.path(d, list.files(file.path(pk, d), recursive = TRUE))))))
  ln <- vapply(top, function(x) sprintf("  %s: %s", x, if (x %in% names(PKG_FILE_ROLES)) PKG_FILE_ROLES[[x]] else "file of the package"), "")   # Round 118: [[ ]] of an unknown name is an error
  dd <- unique(sub("/.*$", "", sub_)); role <- c(figures = "figures of every pair, as PDF, SVG and PNG: the plots at the chosen width, the diagrams (graphical abstract, study design, instrument flow and map, robustness grid) at a width of their own", scripts_and_tables = "a copy of each pair folder (scripts, data, result tables, replay check)",
    `01_study_plan` = "the analysis plan that the Methods and the STROBE-MR checklist name")
  c(ln, vapply(dd, function(d) sprintf("  %s/ (%s): %s", d, if (sum(startsWith(sub_, paste0(d, "/"))) == 1) "1 file" else paste(sum(startsWith(sub_, paste0(d, "/"))), "files"), if (d %in% names(role)) role[[d]] else "folder of the package"), ""))
}
#' The parts that the texts can name but that were not ticked, as one sentence; "" when there is none.
pkg_absent_note <- function(items) {
  a <- c(if (!("tables" %in% items) && any(c("report", "text", "strobe") %in% items)) "the supplement workbook", if ("strobe" %in% items && !("capsule" %in% items)) "the reproducibility capsule", if ("strobe" %in% items && !any(c("scripts", "capsule") %in% items)) "the scripts")
  if (!length(a)) return("")
  sprintf("The texts of this package can name %s, which %s not in it because %s not ticked. Tick %s at Publish and build again, or take the mention out of the texts.", .plain_and(a), if (length(a) == 1L) "is" else "are", if (length(a) == 1L) "it was" else "they were", if (length(a) == 1L) "it" else "them") }
#' Which pair folder is the primary analysis of which pair, and which are its sensitivity sets (and why).
pkg_pair_lines <- function(ctxs, items = c("scripts", "capsule", "report", "tables")) {
  at <- c(if ("scripts" %in% items) "scripts_and_tables", if ("capsule" %in% items) "reproducibility_capsule.zip")
  if (!length(at)) return(c("Pairs (their folders are not in this package, because neither Scripts and data tables nor Reproducibility capsule was ticked; they are in 03_pairs of the study):", vapply(seq_along(ctxs), function(i) sprintf("  P%d: %s -> %s", i, ctxs[[i]]$p$exName, ctxs[[i]]$p$outName), "")))
  lim <- c(if ("report" %in% items) "report", if ("tables" %in% items) "supplement_tables.xlsx")
  out <- sprintf("Pair folders (%s):", paste(at, collapse = " and "))
  for (i in seq_along(ctxs)) { cx <- ctxs[[i]]
    out <- c(out, sprintf("  %s: primary analysis of pair %d, %s -> %s", cx$p$folder, i, cx$p$exName, cx$p$outName))
    for (ss in cx$sens_all %||% list()) out <- c(out, sprintf("  %s: sensitivity analysis of pair %d, %s", ss$folder, i, ss$label_text))
    for (k in seq_along(cx$sens_old$folders)) out <- c(out, sprintf("  %s: not used. %s, made beside an earlier run of pair %d with other data, settings or versions of the methods", cx$sens_old$folders[k], cx$sens_old$labels[k], i))
    if (isTRUE(cx$sens_old$outlier)) out <- c(out, sprintf("  %s/08_outlier_analysis: not used, made beside an earlier run of the pair", cx$p$folder)) }
  out <- c(out, "  In each pair folder: 01_data, 02_scripts, 03_console, 04_tables, 05_figures (primary analyses only) and 07_replay_check; number 06 is not used.",
    paste0("  The CSV files keep the numbers as computed. A P of 0 in them means below 1e-300 or, for bootstrap MR-Egger and pIVW, below what the number of draws can show (2 / draws and 1 / draws).", if (length(lim)) sprintf(" The %s print%s that limit.", paste(lim, collapse = " and "), if (length(lim) == 1L) "s" else "")),
    if ("tables" %in% items) "  The sheet Mode estimates of supplement_tables.xlsx, where present, repeats the mode-based estimates at three bandwidths with its own bootstrap, so its standard errors, intervals and P values differ slightly from those of the main analysis.")
  if (any(vapply(ctxs, function(cx) !is.null(cx$p$med), TRUE))) out <- c(out, MED_RERUN_LINES)   # Round 118 (I-108)
  c(out, "  Folders of the computer that made this package are written as ~ (home folder) and (study folder). In the scripts of 04_across_pairs, set the paths of the reference files to your own copies.")   # Round 138 (A-584)
}
MED_RERUN_LINES <- c("  04_across_pairs/mediation: mediation.R reruns the mediation from the estimate tables of the pairs (it finds the study folder itself,",
  "  so it runs from its own folder or the study folder) and writes mediation_results.csv; make_figures.R redraws mediation_forest from mediation_forest_data.rds.")
pkg_checksums <- function(pk) {
  fs <- sort(setdiff(list.files(pk, recursive = TRUE), "SHA256SUMS.txt"))
  # Round 119 (I-365, Windows package 21 Dec): written in binary with "\n" line ends; writeLines on Windows wrote CRLF, so "shasum -c" and
  # "sha256sum -c" on macOS and Linux could not open a single file ("FAILED open or read") although every checksum was right
  writeBin(charToRaw(enc2utf8(paste0(paste(sprintf("%s  %s", vapply(file.path(pk, fs), sha256_file, ""), fs), collapse = "\n"), "\n"))), file.path(pk, "SHA256SUMS.txt"))
}

# ---- Round 119: study annotations (I-136 multiple testing, I-148 protocol and deviations, I-150 rescaling, I-153 observational) ----
REFS$brion2013 <- list(pmid = "24159078", key = "Brion2013", authors = "Brion MJ, Shakhbazov K, Visscher PM.", title = "Calculating statistical power in Mendelian randomization studies", journal = "Int J Epidemiol", year = "2013", vol = "42", pages = "1497-1501", doi = "10.1093/ije/dyt179")
REFS$burgess2014 <- list(pmid = "24608958", key = "Burgess2014", authors = "Burgess S.", title = "Sample size and power calculations in Mendelian randomization with a single instrumental variable and a binary outcome", journal = "Int J Epidemiol", year = "2014", vol = "43", pages = "922-929", doi = "10.1093/ije/dyu005")
# Round 136 (A-527): the power calculation named its paper without a reference; saved texts of older versions are completed here too
.power_cited <- function(x) { if (grepl("calculated as by Brion et al. (", x, fixed = TRUE)) x <- sub("calculated as by Brion et al. (", "calculated as by Brion et al. [Brion 2013] (", x, fixed = TRUE)
  x <- sub("Burgess (Int J Epidemiol 2014;43:922-929)", "Burgess [Burgess 2014]", x, fixed = TRUE); sub("the mRnd formula of Brion et al.,", "the mRnd formula of Brion et al. [Brion 2013],", x, fixed = TRUE) }
#' Round 137 (A-574): the saved power belongs to one pair. A study with several pairs names it, and a power of a pair that is no longer in the study is left out.
.power_now <- function(h, pairs) { p <- .power_saved(tryCatch(ui_state_get(h$con, "power"), error = function(e) NULL)); if (is.null(p$text)) return(p)
  nm <- c(p$exposure %||% "", p$outcome %||% ""); if (!is.null(p$ex_id) && !is.null(p$out_id)) { i <- which(vapply(pairs, function(q) p$ex_id %in% unlist(q$ex) && identical(as.character(p$out_id), as.character(unlist(q$out)[1])), TRUE)); if (!length(i)) return(NULL)
    q <- pairs[[i[1]]]; if (!isTRUE(q$mv) && nzchar(q$exName %||% "") && nzchar(q$outName %||% "")) nm <- c(q$exName, q$outName) }
  if (length(pairs) > 1L && all(nzchar(nm))) p$text <- sub("^Statistical power was ", paste0("Statistical power for the effect of ", gsub("\\", "\\\\", nm[1], fixed = TRUE), " on ", gsub("\\", "\\\\", nm[2], fixed = TRUE), " was "), p$text)
  p }
.power_refs <- function(x) c(if (any(grepl("[Brion 2013]", x, fixed = TRUE))) "brion2013", if (any(grepl("[Burgess 2014]", x, fixed = TRUE))) "burgess2014")
REFS$benjamini1995 <- list(pmid = "", key = "Benjamini1995", authors = "Benjamini Y, Hochberg Y.", title = "Controlling the false discovery rate: a practical and powerful approach to multiple testing", journal = "J R Stat Soc Series B Stat Methodol", year = "1995", vol = "57", pages = "289-300", doi = "10.1111/j.2517-6161.1995.tb02031.x")
# Round 119 (I-264): a decimal comma is read as a decimal point ("4,5" is 4.5) when the number has no point and one comma
.an_num <- function(x) { s <- trimws(as.character(unlist(x %||% NA))[1]); if (!is.na(s) && grepl("^[-+]?[0-9]*,[0-9]+$", s)) s <- sub(",", ".", s, fixed = TRUE)
  v <- suppressWarnings(as.numeric(s)); if (length(v) && is.finite(v)) v else NA_real_ }
study_aim <- function(h) { a <- tryCatch(.an_txt((ui_state_get(h$con, "plan") %||% list())$aim, 2000), error = function(e) ""); if (nzchar(a)) a else character() }   # the aim as typed on Question
.an_txt <- function(x, n = 300) { v <- trimws(as.character(unlist(x %||% ""))[1]); if (is.na(v)) "" else substr(v, 1, n) }
#' What the analyst entered for the report: rescaling facts per pair, observational estimates per pair, reasons for deviations.
annot_get <- function(h) { a <- tryCatch(ui_state_get(h$con, "annot"), error = function(e) NULL); if (!is.list(a)) a <- list()
  for (k in c("rescale", "obs", "devs")) if (!is.list(a[[k]])) a[[k]] <- list(); a$mt <- if (is.list(a$mt)) a$mt else list(bh = TRUE); a }
annot_clean <- function(what, v) {
  if (identical(what, "devs")) { r <- .an_txt(v, 500); if (!nzchar(r)) return(NULL); return(r) }
  if (identical(what, "rescale")) {
    sd <- .an_num(v$sd); per <- .an_num(v$per); base <- .an_num(v$baseline); out <- list()
    if (is.finite(sd)) { if (sd <= 0) stop("The standard deviation of the exposure must be above 0.", call. = FALSE)
      if (!nzchar(.an_txt(v$unit, 40))) stop("Give the clinical unit of that standard deviation (for example mg/dL).", call. = FALSE)
      if (!nzchar(.an_txt(v$cite))) stop("Give the source of the standard deviation (the paper and table it comes from), so the rescaling can be checked.", call. = FALSE)
      out <- list(sd = sd, unit = .an_txt(v$unit, 40), cite = .an_txt(v$cite), per = if (is.finite(per) && per > 0) per else 1) }
    if (is.finite(base)) { if (base <= 0 || base >= 100) stop("The baseline risk is a percentage between 0 and 100 (for example 5 for 5%).", call. = FALSE)
      out$baseline <- base; out$base_cite <- .an_txt(v$base_cite) }
    return(if (length(out)) out else NULL) }
  ty <- .an_txt(v$type, 10); est <- .an_num(v$est); lo <- .an_num(v$lo); hi <- .an_num(v$hi)
  if (!ty %in% c("OR", "RR", "HR", "beta")) stop("Choose the type of the observational estimate: OR, RR, HR or beta.", call. = FALSE)
  if (!all(is.finite(c(est, lo, hi))) || lo > est || hi < est) stop("Give the observational estimate and its confidence interval, with the lower limit at or below the estimate and the upper limit at or above it.", call. = FALSE)
  if (ty != "beta" && lo <= 0) stop("An OR, RR or HR and its interval must be above 0 (give the ratio itself, not its logarithm).", call. = FALSE)
  if (!nzchar(.an_txt(v$cite))) stop("Give the source of the observational estimate (first author, year, journal or PMID).", call. = FALSE)
  list(type = ty, est = est, lo = lo, hi = hi, per = .an_txt(v$per, 80), population = .an_txt(v$population, 120), cite = .an_txt(v$cite))
}
annot_set <- function(h, what, key = "", value = NULL) {
  if (!what %in% c("rescale", "obs", "devs", "mt", "pair")) stop("Unknown kind of note.", call. = FALSE)
  a <- annot_get(h)
  if (identical(what, "pair")) {   # Round 119 (I-263): the notes of one pair are checked together and saved together, or not at all
    pr <- Filter(function(p) identical(p$folder, as.character(key)), ui_state_get(h$con, "pairs") %||% list())
    ux <- if (length(pr)) tryCatch(ds_identity(as.character(unlist(pr[[1]]$ex))[1])$unit %||% "", error = function(e) "") else ""
    ck <- annot_pair_check(value, unit_x = ux)
    if (length(ck$errors)) stop(structure(class = c("annot_fields", "error", "condition"), list(message = paste(unlist(ck$errors), collapse = " "), call = NULL, fields = ck$errors)))
    a$rescale[[as.character(key)]] <- ck$rescale; a$obs[[as.character(key)]] <- ck$obs; attr(a, "warn") <- ck$warn
  } else
  if (identical(what, "mt")) a$mt <- list(bh = !identical(value$bh, FALSE)) else { cv <- if (is.null(value) || !length(value)) NULL else annot_clean(what, value); for (k in as.character(unlist(key))) a[[what]][[k]] <- cv }   # Round 143 (I-546): one reason for several pairs
  wn <- attr(a, "warn"); attr(a, "warn") <- NULL
  ui_state_set(h$con, "annot", a); rel <- "01_study_plan/report_notes.json"
  atomic_write_text(file.path(h$dir, rel), jsonlite::toJSON(a, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)); manifest_register(h$dir, rel, role = "report_notes")
  attr(a, "warn") <- wn; invisible(a)
}
ANNOT_UNITS <- c("kg/m2", "kg", "cm", "mg/dL", "mmol/L", "mmHg", "years", "%", "g/day", "drinks/week")
#' Round 119 (I-262 to I-266): every field of a pair's notes checked at once; errors by field (the ids of the screen), nothing kept on an
#' error. v: sd, un (unit; "Other" takes uo), pe, sc, xu (what the exposure effects are per when the dataset does not say), br, bc,
#' ot, oe, ol, oh, ci ("CI", "SE" or "P"), ose (the SE of the log ratio or of the beta, or the P value), opn, opu (opo), oq, os.
annot_pair_check <- function(v, unit_x = "") {
  e <- list(); warn <- character(); g <- function(k) trimws(as.character(unlist(v[[k]] %||% ""))[1] %||% ""); has <- function(k) nzchar(g(k))
  num <- function(k, lab) { if (!has(k)) return(NA_real_); tx <- trimws(as.character(unlist(g(k)))[1])
    if (grepl("^[-+]?[1-9][0-9]{0,2},[0-9]{3}$", tx)) { e[[k]] <<- sprintf("%s: %s can mean %s or %s. Type it without a comma.", lab, tx, sub(",", "", tx), sub(",", ".", tx, fixed = TRUE)); return(NA_real_) }   # a wrong guess would change the number without a word
    x <- .an_num(g(k)); if (!is.finite(x)) e[[k]] <<- sprintf("%s must be a number (for example 4.5).", lab); x }
  unit_of <- function(k, o) { u <- g(k); if (identical(u, "Other") || !nzchar(u)) g(o) else u }
  sd <- num("sd", "The SD"); per <- num("pe", "The amount"); br <- num("br", "The baseline risk")
  rs <- NULL
  if (has("sd")) {
    if (is.finite(sd) && sd <= 0) e$sd <- "The SD must be above 0."
    if (is.finite(per) && per <= 0) e$pe <- "The amount must be above 0."
    un <- unit_of("un", "uo"); if (!nzchar(un)) e$un <- "Choose the unit of the SD (or Other and type it)."
    if (!has("sc")) e$sc <- "Give the source of the SD (paper and table), so the rescaling can be checked."
    ux <- toupper(trimws(unit_x %||% "")); xu <- g("xu")
    if (!nzchar(ux) && !nzchar(xu)) e$xu <- "The dataset does not say what its effects are per: choose per SD, per natural unit or not known."
    if (!nzchar(ux) && xu %in% c("natural", "unknown")) warn <- c(warn, "The rescaling will not be applied: it needs effects per SD of the exposure.")
    if (nzchar(ux) && ux != "SD") warn <- c(warn, sprintf("The rescaling will not be applied: the dataset's effects are per %s, not per SD.", unit_x))
    rs <- list(sd = sd, unit = un, cite = .an_txt(g("sc")), per = if (is.finite(per)) per else 1, xunit = if (nzchar(ux)) "" else xu)
  } else if (has("pe") || has("sc") || has("xu") || nzchar(unit_of("un", "uo"))) e$sd <- "Give the SD itself, or empty its amount, unit, source and scale."   # Round 134 (A-287)
  if (!has("br") && has("bc")) e$br <- "Give the baseline risk itself, or empty its source."
  if (has("br")) { if (is.finite(br) && (br <= 0 || br >= 100)) e$br <- "The baseline risk is a percentage between 0 and 100 (for example 5 for 5%)."
    if (!has("bc")) warn <- c(warn, "Give the source of the baseline risk, so that the example of the absolute risk can be checked.")
    rs <- c(rs %||% list(), list(baseline = br, base_cite = .an_txt(g("bc")))) }
  ob <- NULL; ty <- g("ot"); mode <- if (g("ci") %in% c("SE", "P")) g("ci") else "CI"
  if (has("oe") || has("ol") || has("oh") || has("ose") || nzchar(ty) || has("opn") || has("oq") || has("os") || nzchar(unit_of("opu", "opo"))) {
    est <- num("oe", "The estimate"); lo <- num("ol", "The lower limit"); hi <- num("oh", "The upper limit")
    if (!ty %in% c("OR", "RR", "HR", "beta")) e$ot <- "Choose the type: OR, RR, HR or beta."
    ratio <- ty %in% c("OR", "RR", "HR")
    if (!has("oe")) e$oe <- "Give the estimate." else if (ratio && is.finite(est) && est <= 0) e$oe <- "An OR, RR or HR is above 0 (give the ratio, not its logarithm)."
    if (mode == "CI") {
      if (!has("ol")) e$ol <- "Copy the lower limit from the paper." else if (ratio && is.finite(lo) && lo <= 0) e$ol <- "The lower limit of a ratio is above 0."
      if (!has("oh")) e$oh <- "Copy the upper limit from the paper." else if (ratio && is.finite(hi) && hi <= 0) e$oh <- "The upper limit of a ratio is above 0."
      if (all(is.finite(c(est, lo, hi))) && !(lo <= est && est <= hi)) e$ol <- "The lower limit must be at or below the estimate and the upper limit at or above it."
      ci_from <- ""
    } else {
      s <- num("ose", if (mode == "SE") "The SE" else "The P value")
      if (!has("ose")) e$ose <- if (mode == "SE") "Give the SE." else "Give the P value."
      else if (is.finite(s) && mode == "SE" && s <= 0) e$ose <- "The SE must be above 0."
      else if (is.finite(s) && mode == "P" && (s <= 0 || s >= 1)) e$ose <- "The P value is between 0 and 1."
      if (is.finite(s) && is.finite(est) && !length(e)) {
        b <- if (ratio) log(est) else est
        se <- if (mode == "SE") s else abs(b) / stats::qnorm(1 - s / 2)
        if (!is.finite(se) || se <= 0) e$ose <- "A CI cannot be computed from this P value (the estimate is at the null)." else {
          z <- stats::qnorm(0.975); lo <- b - z * se; hi <- b + z * se; if (ratio) { lo <- exp(lo); hi <- exp(hi) } }
      }
      ci_from <- if (mode == "SE") sprintf("computed from the SE (%s)", g("ose")) else sprintf("computed from the P value (%s)", g("ose"))
    }
    if (!has("os")) e$os <- "Give the source of the estimate (first author, year, PMID)."
    pn <- num("opn", "The amount"); if (is.finite(pn) && pn <= 0) e$opn <- "The amount must be above 0."
    pu <- unit_of("opu", "opo")
    ob <- list(type = ty, est = est, lo = lo, hi = hi, per_n = if (is.finite(pn)) pn else NA, per_unit = pu, per = if (is.finite(pn) || nzchar(pu)) trimws(paste(if (is.finite(pn)) format(pn) else "", pu)) else "",
               population = .an_txt(g("oq"), 120), cite = .an_txt(g("os")), ci_from = ci_from)
  }
  list(errors = e, rescale = rs, obs = ob, warn = warn)
}
#' Round 119 (I-265): an observational estimate per (n unit) on the MR scale (per SD of the exposure), when the units match and the SD
#' is known: a ratio to the power SD / n, a beta times SD / n. NULL, with the reason, when no conversion can be made.
obs_convert <- function(o, rs, mr_per_sd) {
  why <- if (!isTRUE(mr_per_sd)) "the MR estimate is not per SD of the exposure" else if (!is.finite(.an_num(rs$sd))) "no SD of the exposure was entered" else
    if (!is.finite(.an_num(o$per_n)) || !nzchar(o$per_unit %||% "")) "the amount and unit of the observational estimate were not given" else
    if (!identical(tolower(trimws(o$per_unit)), tolower(trimws(rs$unit %||% "")))) sprintf("its unit (%s) differs from that of the SD (%s)", o$per_unit, rs$unit) else ""
  if (nzchar(why)) return(list(ok = FALSE, why = why))
  f <- .an_num(rs$sd) / .an_num(o$per_n); ratio <- o$type != "beta"
  cv <- function(x) if (ratio) x^f else x * f
  list(ok = TRUE, est = cv(o$est), lo = cv(o$lo), hi = cv(o$hi), f = f)
}
.ivw_row <- function(cx) { ce <- cx$ce; if (is.null(ce) || !nrow(ce)) return(NULL); r <- ce[ce$method %in% "ivw_mre" & ce$estimand %in% "causal_effect", , drop = FALSE]; if (!nrow(r)) NULL else r[1, ] }
# Round 119 (I-335): with the SE (of the log OR for an odds ratio) when it is known
.or_txt <- function(b, lo, hi, se = NA_real_) sprintf("%s (%s%s to %s)", .fnum(exp(b)), if (isTRUE(is.finite(se))) sprintf("SE of log OR %s; ", .fnum(se, 4)) else "", .fnum(exp(lo)), .fnum(exp(hi)))
.b_txt <- function(b, lo, hi, se = NA_real_) sprintf("%s (%s%s to %s)", .fnum(b, 4), if (isTRUE(is.finite(se))) sprintf("SE %s; ", .fnum(se, 4)) else "", .fnum(lo, 4), .fnum(hi, 4))
.risk_from_or <- function(or, p0) or * p0 / (1 - p0 + or * p0)

#' I-150: the primary IVW estimate rescaled, each line marked as rescaling only. Returns list(rows = data.frame, text = sentences).
rescale_facts <- function(cx, a) {
  r <- .ivw_row(cx); if (is.null(r) || isTRUE(cx$mv) || isTRUE(cx$simulated)) return(NULL)
  dx <- tryCatch(ds_identity(as.character(unlist(cx$p$ex))[1]), error = function(e) NULL); key <- cx$p$folder %||% ""; rs <- a$rescale[[key]] %||% list()
  bin_y <- identical(r$scale, "log_or"); b <- r$estimate; lo <- r$ci_lower; hi <- r$ci_upper; lev <- .lvl(r$ci_level %||% 0.95)
  rows <- list(); txt <- character(); add <- function(what, b1, l1, h1, note, fse = NA_real_) { rows[[length(rows) + 1L]] <<- data.frame(pair = key, exposure = cx$p$exName, outcome = cx$p$outName, rescaling = what,
      estimate = if (bin_y) exp(b1) else b1, se_of_beta_or_log_or = abs(fse) * (r$se %||% NA_real_), ci_lower = if (bin_y) exp(l1) else l1, ci_upper = if (bin_y) exp(h1) else h1, scale = if (bin_y) "odds ratio" else "beta", note = note, stringsAsFactors = FALSE) }
  fmt <- function(b1, l1, h1, s1 = NA_real_) if (bin_y) paste("OR", .or_txt(b1, l1, h1, s1)) else paste("beta", .b_txt(b1, l1, h1, s1))
  if (identical(dx$kind, "binary")) {
    k <- log(2); add("per doubling of the odds of the exposure", b * k, lo * k, hi * k, "estimate per unit log odds of the exposure multiplied by ln 2", k)
    txt <- c(txt, sprintf("Because %s is binary, the IVW estimate is per unit increase in the log odds of liability to it; per doubling of the odds of the exposure (estimate multiplied by ln 2) it is %s (%s%% CI). This is a rescaling only: it assumes the effect is linear in the log odds of liability and describes liability to the exposure, not the exposure itself [Burgess 2018a].", cx$p$exName, fmt(b * k, lo * k, hi * k, k * (r$se %||% NA_real_)), lev)) }
  if (is.finite(.an_num(rs$sd))) { unit_x <- toupper(dx$unit %||% ""); if (!nzchar(unit_x) && identical(rs$xunit, "SD")) unit_x <- "SD"   # Round 119 (I-262): the analyst said the effects are per SD
    if (!identical(unit_x, "SD")) txt <- c(txt, sprintf("A standard deviation for %s was entered, but its effects are not reported per standard deviation (unit: %s), so the per-unit rescaling was not applied.", cx$p$exName, if (nzchar(dx$unit %||% "")) dx$unit else "not stated"))
    else { f <- rs$per / rs$sd; add(sprintf("per %s %s of the exposure (1 SD = %s %s; %s)", format(rs$per), rs$unit, format(rs$sd), rs$unit, rs$cite), b * f, lo * f, hi * f, "estimate per SD multiplied by (amount / SD)", f)
      txt <- c(txt, sprintf("Taking one standard deviation of %s as %s %s (%s), the IVW estimate per %s %s is %s (%s%% CI). This rescales the per-SD estimate and adds no information; it assumes the effect is linear over that range.", cx$p$exName, format(rs$sd), rs$unit, rs$cite, format(rs$per), rs$unit, fmt(b * f, lo * f, hi * f, abs(f) * (r$se %||% NA_real_)), lev)) } }
  if (bin_y && is.finite(.an_num(rs$baseline))) { p0 <- rs$baseline / 100; p1 <- .risk_from_or(exp(c(b, lo, hi)), p0)
    add(sprintf("absolute risk at a baseline risk of %s%%", format(rs$baseline)), log(p1[1] / p0), log(p1[2] / p0), log(p1[3] / p0), sprintf("risk %.2f%% (%.2f%% to %.2f%%) instead of %s%%; ratio of risks shown; no SE (not a linear rescaling)", 100 * p1[1], 100 * p1[2], 100 * p1[3], format(rs$baseline)))
    txt <- c(txt, sprintf("For a population with a baseline risk of %s of %s%%%s, an odds ratio of %s per unit of the exposure corresponds to a risk of %.2f%% (%s%% CI %.2f%% to %.2f%%), an absolute difference of %+.2f percentage points. This assumes the odds ratio applies unchanged at that baseline risk.",
      cx$p$outName, format(rs$baseline), if (nzchar(rs$base_cite %||% "")) sprintf(" (%s)", rs$base_cite) else "", .fnum(exp(b)), 100 * p1[1], lev, 100 * p1[2], 100 * p1[3], 100 * (p1[1] - p0))) }
  if (!length(rows) && !length(txt)) return(NULL)
  list(rows = if (length(rows)) do.call(rbind, rows) else NULL, text = txt)
}

#' I-153: the MR estimate beside an observational one from the literature, on the same scale where the scales match.
obs_facts <- function(cx, a) {
  o <- a$obs[[cx$p$folder %||% ""]]; r <- .ivw_row(cx); if (is.null(o) || is.null(r) || isTRUE(cx$mv)) return(NULL)
  bin_y <- identical(r$scale, "log_or"); ratio <- o$type != "beta"; same <- (bin_y && ratio) || (!bin_y && !ratio)
  lev <- .lvl(r$ci_level %||% 0.95); mr <- if (bin_y) sprintf("OR %s", .or_txt(r$estimate, r$ci_lower, r$ci_upper, r$se %||% NA_real_)) else sprintf("beta %s", .b_txt(r$estimate, r$ci_lower, r$ci_upper, r$se %||% NA_real_))
  ob <- sprintf("%s %s (%s to %s)%s", o$type, format(signif(o$est, 4)), format(signif(o$lo, 4)), format(signif(o$hi, 4)), if (nzchar(o$per)) paste0(" per ", o$per) else "")
  warn <- c(if (!same) sprintf("The MR estimate is %s and the observational one is %s, so they are not on the same scale; compare their direction only.", if (bin_y) "an odds ratio" else "a difference in the outcome (beta)", if (ratio) "a ratio" else "a beta"),
            if (same && o$type %in% c("RR", "HR")) sprintf("The observational estimate is a%s %s and the MR estimate an odds ratio; they agree closely only when the outcome is rare.", if (o$type == "HR") "n" else "", o$type),
            "[Authors: check that both are per the same amount of the exposure, and state the confidence level of the observational interval.]")
  # Round 136 (A-560): a ratio belongs to a yes/no outcome
  if (!bin_y && ratio) warn <- c(warn, sprintf("[Authors: %s %s belongs to a yes/no outcome, but %s was analysed as a continuous trait; check that both estimates are for the same outcome.]", if (o$type %in% c("OR", "HR")) "an" else "a", o$type, cx$p$outName))
  # Round 119 (I-265): on the MR scale when the units allow it, else the reason no conversion was made
  if (!is.null(o$per_unit) || !is.null(o$per_n)) { rs <- a$rescale[[cx$p$folder %||% ""]] %||% list(); dx <- tryCatch(ds_identity(as.character(unlist(cx$p$ex))[1]), error = function(e) NULL)
    per_sd <- identical(toupper(dx$unit %||% ""), "SD") || (!nzchar(dx$unit %||% "") && identical(rs$xunit, "SD")); cv <- obs_convert(o, rs, per_sd)
    warn <- c(warn, if (isTRUE(cv$ok) && same) sprintf("Converted to the MR scale (per SD, 1 SD = %s %s), the observational estimate is %s %s (%s to %s).", format(rs$sd), rs$unit, o$type, format(signif(cv$est, 3)), format(signif(cv$lo, 3)), format(signif(cv$hi, 3)))
      else if (!isTRUE(cv$ok)) sprintf("No conversion to the MR scale was made: %s.", cv$why))
    if (isTRUE(cv$ok)) warn <- sub("check that both are per the same amount of the exposure, and state", "state", warn, fixed = TRUE) }
  if (nzchar(o$ci_from %||% "")) ob <- paste0(ob, ", CI ", o$ci_from)
  dir_mr <- sign(r$estimate); dir_ob <- if (ratio) sign(log(o$est)) else sign(o$est)
  txt <- sprintf("For %s on %s, the MR estimate (IVW) was %s (%s%% CI) and the observational estimate from %s%s was %s; they point in %s. %s",
    cx$p$exName, cx$p$outName, mr, lev, o$cite, if (nzchar(o$population)) sprintf(" (%s)", o$population) else "", ob, if (dir_mr == dir_ob) "the same direction" else "opposite directions", paste(warn, collapse = " "))
  lim <- if (dir_mr == dir_ob) NULL else sprintf("The MR estimate of %s on %s and the observational estimate from %s point in opposite directions; the cause of this difference was not examined here.", cx$p$exName, cx$p$outName, o$cite)
  list(text = txt, limits = lim, same = same, row = data.frame(pair = cx$p$folder %||% "", exposure = cx$p$exName, outcome = cx$p$outName, mr_estimate = if (bin_y) exp(r$estimate) else r$estimate, mr_se_of_beta_or_log_or = r$se %||% NA_real_, mr_ci_lower = if (bin_y) exp(r$ci_lower) else r$ci_lower,
    mr_ci_upper = if (bin_y) exp(r$ci_upper) else r$ci_upper, mr_scale = if (bin_y) "odds ratio" else "beta", obs_type = o$type, obs_estimate = o$est, obs_ci_lower = o$lo, obs_ci_upper = o$hi, obs_per = o$per, obs_population = o$population, obs_source = o$cite,
    same_scale = same, same_direction = dir_mr == dir_ob, stringsAsFactors = FALSE), o = o, r = r)
}
draw_obs_compare <- function(f) {
  # Round 134 (A-096): a ratio is always drawn as its logarithm; an observational odds ratio beside an MR beta was drawn as such, with no effect at 0
  r <- f$r; o <- f$o; rt <- o$type != "beta"; bin <- identical(as.character(r$scale %||% "")[1], "log_or"); lg <- f$same && rt; tr <- if (lg) exp else identity; lo <- if (rt) log else identity
  x <- c(r$estimate, lo(o$est)); l <- c(r$ci_lower, lo(o$lo)); u <- c(r$ci_upper, lo(o$hi))
  w <- function(b) if (b) "log ratio" else "beta"; xt <- if (lg) "Ratio (log scale)" else if (rt == bin) "Estimate (beta)" else sprintf("MR: %s; observational: %s. Different scales: compare the direction only.", w(bin), w(rt))
  op <- graphics::par(mar = c(4, 1, 1, 1), cex = 0.8); on.exit(graphics::par(op)); xl <- range(c(l, u, 0), na.rm = TRUE); lb <- .wrap_in(c("MR (IVW)", paste("Observational,", o$type)), graphics::par("din")[1] * 0.35, 2L)
  m <- graphics::par("mai"); m[2] <- 1.05 * max(graphics::strwidth(lb, units = "inches")) + graphics::par("cin")[2] * 1.2; graphics::par(mai = m); xt <- .xlab_fit(xt)
  graphics::plot(x, 2:1, xlim = xl, ylim = c(0.5, 2.5), yaxt = "n", pch = c(18, 15), cex = 1.4, col = c("#2b3fc7", "#b8590b"), xlab = xt, ylab = "", axes = FALSE)
  at <- pretty(xl); if (lg) { at <- sort(unique(c(0, log(grDevices::axisTicks(xl / log(10), TRUE, nint = 5L))))); at <- at[at >= xl[1] - 1e-9 & at <= xl[2] + 1e-9] }; .axis_named(at, .tick_text(tr(at)), 0);   # Round 134 (A-344): round ratios, not powers of e (0.0183, 7.39);   # Round 134 (A-142): every number with its own digits (0.0183, 1.0000 and 54.6000 stood side by side)
  graphics::abline(v = 0, lty = 2, col = "grey55")
  graphics::segments(l, 2:1, u, 2:1, lwd = 1.5, col = c("#2b3fc7", "#b8590b")); graphics::axis(2, at = 2:1, labels = lb, las = 1, tick = FALSE)
}

#' Round 134 (A-067): the tests of the planned pairs, counted as mt_table() counts them after the run.
.plan_mt_line <- function(pairs) {
  med <- vapply(pairs, function(p) !is.null(p$med), TRUE)
  k <- vapply(pairs[!med], function(p) { m <- unlist(p$methods); mv <- isTRUE(p$mv); if (length(m) && !(if (mv) "mvivw" else "ivw_mre") %in% m) 0L else if (mv) length(unlist(p$ex)) else 1L }, 1L); n <- sum(k)
  s <- if (any(med)) "The steps of the mediation analysis are not separate tests and are not corrected for multiple testing." else NULL
  if (!length(k)) return(s)
  paste(c(if (n > 1L) sprintf("Multiple testing: %d planned tests (the IVW estimate of every pair%s); Bonferroni threshold 0.05 / %d, with Benjamini-Hochberg q values as a secondary measure.", n, if (any(k > 1L)) ", and the direct effect of each exposure in a multivariable model" else "", n) else if (n == 1L) "One planned test: no correction for multiple testing." else "No IVW estimate is planned, so no correction for multiple testing is applied.", s), collapse = " ")
}

#' I-136: the primary test of every pair (IVW; each exposure of a multivariable model), corrected for the number of tests.
mt_table <- function(ctxs) {
  rows <- list(); z_ <- numeric()
  for (i in seq_along(ctxs)) { cx <- ctxs[[i]]; if (!is.null(cx$p$med)) next; ce <- cx$ce; if (is.null(ce) || !nrow(ce)) next
    k <- if (isTRUE(cx$mv)) ce[ce$method %in% "mvivw" & ce$estimand %in% "direct_effect", , drop = FALSE] else ce[ce$method %in% "ivw_mre" & ce$estimand %in% "causal_effect", , drop = FALSE]
    if (!nrow(k)) next
    z_ <- c(z_, if (is.null(k$se)) rep(NA_real_, nrow(k)) else k$estimate / k$se)   # Round 134 (A-343)
    rows[[length(rows) + 1L]] <- data.frame(pair = i, exposure = if (isTRUE(cx$mv) && !is.null(k$exposure_label)) k$exposure_label else cx$p$exName, outcome = cx$p$outName, method = if (isTRUE(cx$mv)) "MVMR-IVW" else "IVW",
      estimate = k$estimate, scale = if (is.null(k$scale)) "beta" else as.character(k$scale), p = k$p, stringsAsFactors = FALSE) }   # Round 134 (A-095): the scale of the estimate
  if (!length(rows)) return(NULL); d <- do.call(rbind, rows); m <- nrow(d)
  d$p_bonferroni <- pmin(1, d$p * m); d$q_bh <- stats::p.adjust(d$p, "BH"); attr(d, "m") <- m; attr(d, "z") <- z_; d
}
mt_text <- function(d, bh = TRUE) {
  m <- attr(d, "m"); if (is.null(d) || m < 2L) return(NULL); thr <- 0.05 / m; nb <- sum(d$p < thr); nq <- sum(d$q_bh < 0.05)
  lab <- function(z) paste(sprintf("%s -> %s", d$exposure[z], d$outcome[z]), collapse = "; ")
  list(methods = sprintf("Correction for multiple testing counted %d tests (the primary IVW estimate of every exposure-outcome pair%s). P values were compared with a Bonferroni threshold of 0.05 / %d = %s%s.", m,
         if (any(d$method == "MVMR-IVW")) ", and the direct effect of each exposure in a multivariable model" else "", m, format(signif(thr, 3)), if (bh) "; as a secondary measure, Benjamini-Hochberg false discovery rate q values were computed with stats::p.adjust [Benjamini 1995]" else ""),
       results = sprintf("After Bonferroni correction, %d of %d tests had P below %s%s.%s", nb, m, format(signif(thr, 3)), if (nb) sprintf(" (%s)", lab(which(d$p < thr))) else "",
         if (bh) sprintf(" %d of %d had a false discovery rate q below 0.05%s.", nq, m, if (nq) sprintf(" (%s)", lab(which(d$q_bh < 0.05))) else "") else ""),
       strobe = sprintf("%d tests (primary IVW estimates). Bonferroni threshold P < %s%s; corrected P values in the supplement workbook (sheet Multiple testing).", m, format(signif(thr, 3)), if (bh) "; Benjamini-Hochberg q values also given" else ""))
}
#' Round 119 (I-315): an x-axis title wider than the plot is wrapped at spaces into lines that fit, and the bottom margin gets a line for
#' each extra line, and the title line moves down as many lines (R stacks the earlier lines above the title line; set before the plot is drawn). The MVMR forest title "odds ratio of ... per unit of each exposure, as labelled (log
#' scale)" ran past the right edge of the image.
# Round 134 (A-179): par("csi") already holds the letter size after a call of par(mar = ) or par(mai = ), but not before, so one line was 3.1 mm in place of 4 mm and a
# title of 20 lines was cut at the lower edge; par("cin") never changes. .mar_sync() makes par("mai") and par("pin") say what the plot will use.
.mar_sync <- function() graphics::par(mar = graphics::par("mar"))
.mar_line <- function() graphics::par("cin")[2] * graphics::par("cex") * graphics::par("mex")   # Round 134 (A-073): one margin line in inches; par(mar = ) after par(cex = ) would shrink the other margins
.xlab_fit <- function(s) { s <- as.character(s %||% "")[1]; if (is.na(s) || !nzchar(s)) return(s); s <- trimws(gsub("[[:space:]\u200b]+", " ", s, perl = TRUE))   # Round 134 (A-176): a line break inside a name was not counted as a line
  .mar_sync(); w <- graphics::par("pin")[1] * 0.98; ws <- strsplit(s, " ", fixed = TRUE)[[1]]; out <- character(); cur <- ""
  ws <- unlist(lapply(ws, function(x) { o <- character(); while (nchar(x) > 4L && graphics::strwidth(x, units = "inches") > w) { k <- max(4L, sum(vapply(seq_len(nchar(x)), function(i) graphics::strwidth(substr(x, 1L, i), units = "inches") <= w, TRUE))); o <- c(o, substr(x, 1L, k)); x <- substr(x, k + 1L, nchar(x)) }; c(o, if (nzchar(x)) x) }))   # Round 134 (A-137)
  for (x in ws) { cand <- if (nzchar(cur)) paste(cur, x) else x; if (nzchar(cur) && graphics::strwidth(cand, units = "inches") > w) { out <- c(out, cur); cur <- x } else cur <- cand }
  out <- c(out, cur); if (length(out) > 1L) { m <- graphics::par("mai"); m[1] <- m[1] + (length(out) - 1) * .mar_line(); g <- graphics::par("mgp"); g[1] <- g[1] + length(out) - 1; graphics::par(mgp = g, mai = m) }
  paste(out, collapse = "\n") }
.ylab_fit <- function(s, h = graphics::par("pin")[2]) { t <- .wrap_unit(s, h * 0.98, 3L); n <- length(strsplit(t, "\n", fixed = TRUE)[[1]]); if (n > 1L) { m <- graphics::par("mai"); m[2] <- m[2] + (n - 1) * .mar_line(); graphics::par(mai = m) }; list(text = t, n = n) }
#' Round 134 (A-181): both titles of a plot together. The x title was wrapped first; a y title of two or three lines then made the panel narrower and moved it to the
#' right, so the x title touched or passed the right edge at 75 mm. The left margin is found first and the x title is wrapped to the panel that is left.
#' Round 134 (A-226): yr is the range of the y axis; the line of the y title and the left margin leave room for its longest tick number.
#' The room for a legend above the points is found later, so the upper end can still grow by the factors in grow (1500000 in one range is 1e+06 in the next).
.ytick_line <- function(yr, line = 3.6, grow = 1) { yr <- yr[is.finite(yr)]; if (length(yr) < 2L) return(line); yr <- range(yr)
  w <- vapply(grow, function(g) max(graphics::strwidth(format(pretty(c(yr[1], yr[1] + g * diff(yr)))), units = "inches")), 0)
  max(line, graphics::par("mgp")[2] + max(w) / .mar_line() + 0.65) }
#' Round 134 (A-256): a title too long for its lines is shortened in the name, and the unit in brackets at its end stays.
.wrap_unit <- function(s, w, nmax = 3L) { t <- .wrap_in(s, w, nmax); if (!grepl("[.]{3}$", t) || grepl("[.]{3}$", s) || !grepl("[^ ] ([(](?:[^()]|(?1))*[)])$", s, perl = TRUE)) return(t)
  u <- substring(s, regexpr(" ([(](?:[^()]|(?1))*[)])$", s, perl = TRUE)); h <- substr(s, 1L, nchar(s) - nchar(u)); q <- regexpr(", ", h, fixed = TRUE); nm <- if (startsWith(h, "Effect on the ") && q > 0L) nchar(h) - q - 1L else 0L; hd <- if (nm > 0L) .wrap_in(paste0(substr(h, 1L, q - 1L), u), w, nmax) else ""   # Round 134 (A-346): "Effect on the outcome, Corona... (log odds per allele)"
  while (nchar(h) > 12L) { h <- substr(h, 1L, nchar(h) - 2L); z <- .wrap_in(paste0(sub("[ ,(]+$", "", h), "...", u), w, nmax); if (!grepl("[.]{3}$", z)) return(if (nm > 0L && nchar(h) - q - 1L < min(16L, nm) && !grepl("[.]{3}$", hd)) hd else z) }; t }
.tick_room <- function(xlim) { u <- xlim + c(-1, 1) * 0.04 * diff(xlim); if (!all(is.finite(u)) || diff(u) <= 0) return(invisible())   # Round 134 (A-296): room at the right for half of the last number of the x axis
  at <- grDevices::axisTicks(u, FALSE, nint = graphics::par("lab")[1]); m <- graphics::par("mai"); w <- max(graphics::strwidth(format(at), units = "inches")) / 2 - (u[2] - max(at)) / diff(u) * graphics::par("pin")[1] + 0.03
  if (w > m[4]) { m[4] <- w; graphics::par(mai = m) }; invisible() }
.xy_fit <- function(x, y, h = function() graphics::par("pin")[2], yr = NULL, grow = 1) { m0 <- graphics::par("mai"); g0 <- graphics::par("mgp"); n <- 1L; ln <- .ytick_line(yr, grow = grow); l0 <- m0[2] + (ln - 3.6) * .mar_line()
  repeat { m <- m0; m[2] <- l0 + (n - 1) * .mar_line(); graphics::par(mai = m, mgp = g0); xl <- .xlab_fit(x); yt <- .wrap_unit(y, h() * 0.98, 3L); k <- length(strsplit(yt, "\n", fixed = TRUE)[[1]]); if (k <= n) break; n <- k }
  list(x = xl, y = list(text = yt, n = k, line = ln)) }
#' Round 134 (A-128): the title is wrapped, a narrow figure is higher, and the names of the significant tests stay inside the plot, off the points and
#' apart from each other. A name without room is left out, the smallest P values come first; the workbook sheet Multiple testing has every test.
volcano_mm <- function(w_mm) round(w_mm * 0.7) + (if (w_mm < 120) 25 else 0)
draw_volcano <- function(d) {
  nar <- graphics::par("din")[1] * 25.4 < 119.5; y <- -log10(pmax(d$p, 1e-300)); z_ <- attr(d, "z"); if (length(z_) == nrow(d)) { lo_ <- which(d$p < 1e-300 & is.finite(z_)); y[lo_] <- pmax(y[lo_], -(log(2) + stats::pnorm(-abs(z_[lo_]), log.p = TRUE)) / log(10)) }; thr <- -log10(0.05 / nrow(d)); op <- graphics::par(mar = c(4, 4.6, 1, 1), cex = if (nar) 0.78 else 1); on.exit(graphics::par(op))   # Round 119 (I-315): room for the y title
  b_ <- (d$scale %||% "beta") %in% "log_or"; xl <- .xlab_fit(if (all(b_)) "IVW estimate (log odds ratio)" else if (any(b_)) "IVW estimate (log odds ratio for a binary outcome)" else "IVW estimate (units of the outcome)")
  sig <- d$p < 0.05 / nrow(d); co <- ifelse(sig, "#b8590b", "#2b3fc7"); graphics::plot(d$estimate, y, pch = 16, col = co, xlab = xl, ylab = "", ylim = c(0, max(c(y, thr)) * 1.1)); graphics::title(ylab = expression(-log[10](P)), line = 3)
  graphics::abline(h = thr, lty = 2, col = "grey40"); graphics::abline(h = -log10(0.05), lty = 3, col = "grey60"); graphics::abline(v = 0, lty = 3, col = "grey60")
  # Round 119 (I-315): a name is written toward the middle of the plot (left of a point in the right half), so it is not cut at the border; Round 134 (A-128): beside its
  # point, or a little higher or lower, or on the other side, wherever it covers no other name and no point
  if (any(sig)) { k <- which(sig); k <- k[order(-y[k])]; cx <- if (nar) 0.64 else 0.6; u <- graphics::par("usr"); sc <- graphics::par("pin") / c(u[2] - u[1], u[4] - u[3]); cw <- graphics::strwidth("M", units = "inches", cex = cx)
    X <- (d$estimate - u[1]) * sc[1]; Y <- (y - u[3]) * sc[2]; W <- graphics::par("pin")[1]; H <- graphics::par("pin")[2]; r0 <- 0.45 * cw; bx <- cbind(X - r0, X + r0, Y - r0, Y + r0)
    for (i in k) { z <- NULL; lb <- trimws(gsub("[[:space:]\u200b]+", " ", sprintf("%s -> %s", d$exposure[i], d$outcome[i]), perl = TRUE)); sq <- function(z) gsub("[[:space:]]", "", z)   # Round 134 (A-262): line breaks and tabs in a name
      for (sd in if (X[i] > W / 2) c(-1, 1) else c(1, -1)) { a <- (if (sd < 0) X[i] else W - X[i]) - 1.5 * cw; if (a < 6 * cw) next
        nm <- .wrap_in(lb, a, 4L, cx); if (!identical(sq(nm), sq(lb))) next
        w <- graphics::strwidth(nm, units = "inches", cex = cx); h <- graphics::strheight(nm, units = "inches", cex = cx) + 0.4 * cw
        for (dy in c(0, 0.4, -0.4, 0.8, -0.8) * h) { x1 <- X[i] + sd * 0.9 * cw; b <- c(min(x1, x1 + sd * w), max(x1, x1 + sd * w), Y[i] + dy - h / 2, Y[i] + dy + h / 2)
          if (b[3] < 0 || b[4] > H || any(bx[, 1] < b[2] & bx[, 2] > b[1] & bx[, 3] < b[4] & bx[, 4] > b[3])) next
          z <- list(nm = nm, b = b, sd = sd, dy = dy); break }
        if (!is.null(z)) break }
      if (is.null(z)) next
      bx <- rbind(bx, z$b); q <- c(u[1] + z$b[1:2] / sc[1], u[3] + z$b[3:4] / sc[2]); graphics::rect(q[1], q[3], q[2], q[4], col = "white", border = NA)   # Round 122 (I-457): the dotted zero line does not run through a label
      if (z$dy != 0) graphics::segments(d$estimate[i], y[i], if (z$sd > 0) q[1] else q[2], (q[3] + q[4]) / 2, col = "grey55", lwd = 0.7)   # Round 134 (A-345): a name higher or lower than its point is tied to it
      graphics::text(if (z$sd > 0) q[1] else q[2], (q[3] + q[4]) / 2, labels = z$nm, adj = c(if (z$sd > 0) 0 else 1, 0.5), cex = cx) }
    graphics::points(d$estimate, y, pch = 16, col = co) }
}

#' I-148: the analysis plan, written before any result is seen (first run of the study, or on request), with its SHA256.
protocol_get <- function(h) { p <- tryCatch(ui_state_get(h$con, "protocol"), error = function(e) NULL); if (is.list(p) && length(p)) p else NULL }
# Round 119 (I-268): a plan written once the study has results is post hoc and says so wherever it appears, never as written before any result
.study_has_results <- function(dir) length(Sys.glob(file.path(dir, "03_pairs", "*", "04_tables", "*_estimates.csv"))) > 0L
.plan_when <- function(pr) if (isTRUE(pr$post_hoc)) "after results of this study had been computed (post hoc; not a pre-registered plan)" else "before any result was computed"
#' Round 122 (I-473): the P threshold planned for a pair is that of its exposure dataset unless the screen set another.
.plan_pthr <- function(p) { v <- suppressWarnings(as.numeric(unlist(p$pthr))); if (length(v) == 1L && is.finite(v)) return(v)
  i <- as.character(unlist(p$ex)); t <- vapply(i[startsWith(i, "lib:")], function(z) tryCatch(as.numeric(lib_pthr(library_recipe(sub("^lib:", "", z)))), error = function(e) NA_real_), 0); t <- t[is.finite(t)]; if (length(t)) max(t) else 5e-8 }   # Round 136 (A-493): 1 for a file of independent variants, which the run uses without a threshold
.pthr_txt <- function(v) { v <- suppressWarnings(as.numeric(unlist(v)))[1]; if (is.finite(v) && v >= 1) "none (the variants of the dataset are used as they are)" else format(v) }
#' Round 134 (A-111): every setting the methods of a pair take, with its label and value (the default when the screen sent none), for the analysis
#' plan and its deviations. The correlations between exposures come from the overlap answers and are left out, as in changed_settings_text.
plan_settings <- function(methods, params = list()) {
  ad <- param_adapters(); params <- as.list(params); out <- list()
  for (m in intersect(as.character(unlist(methods)), names(ad))) for (k in names(ad[[m]]$params)) { if (k == "ci_level" || grepl("^mv_r_[0-9]_[0-9]$", k)) next
    sp <- ad[[m]]$params[[k]]; v <- unlist(params[[k]] %||% sp$default); en <- identical(sp$type, "enum"); v <- if (en) as.character(v)[1] else suppressWarnings(as.numeric(v))[1]
    if (is.null(out[[k]])) out[[k]] <- list(key = k, value = v, label = sp$label %||% k, text = if (en) { z <- unname(sp$value_labels[v]); if (length(z) && !is.na(z)) as.character(z) else v } else format(v, digits = 6), changed = !.set_same(v, if (en) as.character(sp$default) else sp$default), methods = character())
    out[[k]]$methods <- c(out[[k]]$methods, m) }
  out
}
.set_same <- function(a, b) { a <- unlist(a)[1]; b <- unlist(b)[1]; if (is.character(a) || is.character(b)) identical(as.character(a), as.character(b)) else isTRUE(all.equal(as.numeric(a), as.numeric(b))) }
.set_who <- function(z) if (z$key == "min_f") "" else sprintf(" (%s)", paste(unname(ifelse(z$methods %in% names(.short), .short[z$methods], z$methods)), collapse = ", "))
.plan_mname <- function(m, params = list()) if (identical(m, "ivw_mre")) IVW_MODEL_NAMES[[as.character(unlist(as.list(params)$ivw_model %||% "mre_floor"))[1]]] else { n <- METHOD_NAMES[m]; if (is.na(n)) m else unname(n) }
protocol_lines <- function(h, pairs, plan, at, post_hoc = FALSE) {
  nm <- function(i) tryCatch(ds_identity(i)$label, error = function(e) sub("^(lib|demo):", "", i))
  pl <- vapply(seq_along(pairs), function(k) { p <- pairs[[k]]; sprintf("%d. %s -> %s; methods: %s; P threshold %s; CI level %s", k, paste(vapply(as.character(unlist(p$ex)), nm, ""), collapse = " + "), nm(as.character(unlist(p$out))[1]),
    paste(vapply(as.character(unlist(p$methods)), .plan_mname, "", params = p$params), collapse = ", "), .pthr_txt(.plan_pthr(p)), paste0(format(p$ci %||% p$params$ci_level %||% 0.95), { z <- Filter(function(q) q$changed && q$key != "ivw_model", plan_settings(p$methods, p$params)); if (length(z)) sprintf("; settings changed from the defaults: %s; all others at the defaults", paste(vapply(z, function(q) sprintf("%s%s = %s", q$label, .set_who(q), q$text), ""), collapse = "; ")) else "; all other settings at the defaults" })) }, "")
  c(sprintf("# Analysis plan%s: %s", if (post_hoc) " (written after the results, post hoc)" else "", study_title_from(lapply(pairs, function(p) list(p = p)))), "",
    sprintf("Written by MR Studio %s on %s, %s.", .mrs_ver_build(), at, .plan_when(list(post_hoc = post_hoc))), "",
    "## Question", if (nzchar(.an_txt(plan$aim, 2000))) .an_txt(plan$aim, 2000) else "(no aim was typed)", "", sprintf("Study type: %s.", plan$kind %||% "basic"), "",
    "## Planned analyses", pl, "", "## Primary analysis and decisions",
    "The primary estimate of each pair is the IVW estimate. Robust methods and outlier detectors listed above are sensitivity analyses. Sensitivity sets added after results were seen will be reported as deviations from this plan.",
    if (any(vapply(pairs, function(p) any(c("egger", "radegger") %in% unlist(p$methods)), TRUE))) "MR-Egger with SIMEX correction is added to every pair with MR-Egger whose I2GX is below 0.9 (a fixed rule of MR Studio, decided from the exposure data before any estimate).",
    .plan_mt_line(pairs),
    "", "## Registration", "Upload this file to a registry such as OSF Registries before the analysis and cite its identifier. The SHA256 below lets readers check that the file was not changed.")
}
protocol_write <- function(h, pairs, plan = NULL) {
  pairs <- pairs %||% list(); if (!length(pairs)) stop("Add at least one pair before writing the analysis plan.", call. = FALSE)
  plan <- plan %||% tryCatch(ui_state_get(h$con, "plan"), error = function(e) list()) %||% list(); at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  ph <- .study_has_results(h$dir); ln <- protocol_lines(h, pairs, plan, at, post_hoc = ph); stamp <- format(Sys.time(), "%Y%m%d-%H%M%S"); rel <- file.path("01_study_plan", "analysis_plan", paste0("analysis_plan_", stamp))
  dir.create(file.path(h$dir, dirname(rel)), recursive = TRUE, showWarnings = FALSE); md <- paste0(rel, ".md"); atomic_write_text(file.path(h$dir, md), paste0(paste(ln, collapse = "\n"), "\n"))
  bl <- lapply(ln[nzchar(ln)], function(x) if (startsWith(x, "# ")) list(type = "title", text = sub("^# ", "", x)) else if (startsWith(x, "## ")) list(type = "h1", text = sub("^## ", "", x)) else list(type = "p", text = x))
  pdf <- paste0(rel, ".pdf"); okp <- tryCatch({ pdf_write(file.path(h$dir, pdf), bl); TRUE }, error = function(e) FALSE)
  files <- c(md, if (okp) pdf); sh <- vapply(files, function(f) sha256_file(file.path(h$dir, f)), ""); manifest_register(h$dir, files, role = "analysis_plan")
  snap <- lapply(pairs, function(p) list(ex = as.list(as.character(unlist(p$ex))), out = as.character(unlist(p$out))[1], methods = as.list(as.character(unlist(p$methods))), pthr = .plan_pthr(p), pthr_own = TRUE, ci = p$ci %||% p$params$ci_level %||% 0.95, settings = lapply(plan_settings(p$methods, p$params), `[[`, "value")))
  old <- protocol_get(h); rec <- list(at = at, files = as.list(files), sha256 = as.list(unname(sh)), pairs = snap, post_hoc = ph, versions = c(old$versions %||% list(), list(list(at = at, file = md, sha256 = unname(sh[1]), post_hoc = ph))))
  if (!is.null(old)) { rec$pairs <- old$pairs; rec$at <- old$at; rec$files <- old$files; rec$sha256 <- old$sha256; rec$post_hoc <- isTRUE(old$post_hoc) }   # the first plan stays the reference; later ones are kept as versions
  ui_state_set(h$con, "protocol", rec); invisible(rec)
}
#' Planned (first plan) against done (the saved pairs), with the reason the analyst typed for each difference.
# Round 134 (A-187): MR Studio itself puts the size of the panel in place of the default 503; that is not a decision of the analyst
.n_ref_auto <- function(key, from, to) identical(key, "gsmr_n_ref") && isTRUE(as.integer(from) == 503L) && as.integer(to) %in% LD_PEOPLE
#' Round 136 (A-553): the pairs with saved results in the study folder that are no longer selected, as keys "exposures>outcome"
DONE_DROPPED <- "analysed, then taken out of the study; its results are not reported here"
.dropped_keys <- function(h, key, have) { d <- list.dirs(file.path(h$dir, "03_pairs"), recursive = FALSE)
  k <- vapply(d, function(x) { f <- file.path(x, "01_data", "dataset_scale.json"); if (!file.exists(f) || !length(list.files(file.path(x, "04_tables"), "_estimates\\.csv$"))) return("")
    i <- tryCatch(names(jsonlite::fromJSON(f)), error = function(e) NULL); if (length(i) < 2L) "" else key(i[-length(i)], i[length(i)]) }, "")
  setdiff(unique(unname(k[nzchar(k)])), have) }
#' Round 136 (A-569): pairs with the same difference and the same reason in one entry of the text
.dev_group <- function(dv) { k <- ifelse(startsWith(dv$item, "pair "), paste(dv$planned, dv$done, dv$reason, sep = "\r"), NA); big <- names(which(table(k) >= 3L)); if (!length(big)) return(dv)
  add <- lapply(big, function(g) { i <- which(k %in% g); d <- dv[i[1], , drop = FALSE]; d$item <- sprintf("%d pairs: %s", length(i), paste(sub("^pair ", "", dv$item[i]), collapse = ", ")); d }); rbind(do.call(rbind, add), dv[!(k %in% big), , drop = FALSE]) }
deviation_rows <- function(h, ctxs, sens = list()) {
  pr <- protocol_get(h); if (is.null(pr)) return(NULL); a <- annot_get(h); out <- list()
  key <- function(ex, out) paste(paste(sort(unlist(ex)), collapse = "+"), unlist(out)[1], sep = ">")
  plan_k <- vapply(pr$pairs, function(p) key(p$ex, p$out), ""); done_k <- vapply(ctxs, function(cx) key(cx$p$ex, cx$p$out), "")
  nm <- function(k) { s <- strsplit(k, ">", fixed = TRUE)[[1]]; sprintf("%s -> %s", paste(vapply(strsplit(s[1], "+", fixed = TRUE)[[1]], function(i) tryCatch(ds_identity(i)$label, error = function(e) i), ""), collapse = " + "), tryCatch(ds_identity(s[2])$label, error = function(e) s[2])) }
  add <- function(item, planned, done, alt = NULL, why = NULL) out[[length(out) + 1L]] <<- data.frame(item = item, planned = planned, done = done, reason = a$devs[[item]] %||% (if (length(alt)) a$devs[[alt]]) %||% why %||% "reason not given", stringsAsFactors = FALSE)
  drop_k <- .dropped_keys(h, key, done_k)
  for (k in setdiff(plan_k, done_k)) add(paste("pair", nm(k)), "planned", if (k %in% drop_k) DONE_DROPPED else "not analysed")
  for (k in setdiff(drop_k, plan_k)) add(paste("pair", nm(k)), "not planned", DONE_DROPPED)
  for (k in setdiff(done_k, plan_k)) add(paste("pair", nm(k)), "not planned", "analysed")
  for (j in which(done_k %in% plan_k)) { p0 <- pr$pairs[[match(done_k[j], plan_k)]]; cx <- ctxs[[j]]; m0 <- unlist(p0$methods); m1 <- unlist(cx$methods %||% cx$p$methods)
    mn <- function(m, pa = list()) if (length(m)) paste(vapply(m, .plan_mname, "", params = pa), collapse = ", ") else "none"   # Round 119 (I-286): names, not ids; Round 136 (A-512): with the model that was planned or run
    if (any(c("egger", "radegger") %in% m0) && !"egger_simex" %in% m0) m1 <- setdiff(m1, "egger_simex")   # Round 119 (I-290): the SIMEX rule is part of the plan, not a deviation
    # Round 136 (A-495): a planned method that could not run is known with its reason; it is no choice of the analyst
    lo <- Filter(function(f) as.character(f$method) %in% setdiff(m0, m1), c(cx$pay$left_out %||% list(), cx$pay$failed %||% list())); lom <- vapply(lo, function(f) as.character(f$method), "")
    # Round 136 (A-558): only the methods that differ; two lists of 37 and 35 names hid which one was not run
    if (!setequal(m0, c(m1, lom))) { ms <- setdiff(m0, c(m1, lom)); ad <- setdiff(m1, m0)
      add(paste("methods of", nm(done_k[j])), if (length(ms)) mn(ms, p0$params) else "no other method", paste(c(if (length(ms)) "not run", if (length(ad)) paste("added:", mn(ad, cx$settings["ivw_model"]))), collapse = "; ")) }
    if (length(lo)) add(paste("methods not run for", nm(done_k[j])), mn(lom), "not run", why = paste(unique(vapply(lo, function(f) sub("\\.$", "", as.character(f$reason %||% f$message %||% "the method stopped with an error")[1]), "")), collapse = "; "))
    # Round 136 (A-493): a plan written by an earlier build says 5e-8 for a file that is used without a threshold; that is no deviation
    pt1 <- .plan_pthr(cx$p); pt0 <- as.numeric(p0$pthr); if (!isTRUE(p0$pthr_own) && isTRUE(all.equal(pt0, 5e-8)) && pt1 >= 1 && .plan_pthr(list(ex = p0$ex)) >= 1) pt0 <- pt1
    if (!isTRUE(all.equal(pt0, pt1))) add(paste("P threshold of", nm(done_k[j])), .pthr_txt(pt0), .pthr_txt(pt1))
    if (!isTRUE(all.equal(as.numeric(p0$ci), as.numeric(cx$p$ci %||% 0.95)))) add(paste("CI level of", nm(done_k[j])), format(p0$ci), format(cx$p$ci %||% 0.95))
    # Round 134 (A-111): the settings too; a plan written before they were kept cannot be compared
    if (length(p0$settings) && length(cx$settings)) for (z in plan_settings(intersect(m0, m1), cx$settings)) { v0 <- p0$settings[[z$key]]; if (is.null(v0) || .set_same(v0, z$value) || .n_ref_auto(z$key, v0, z$value)) next
      add(sprintf("%s%s of %s", z$label, .set_who(z), nm(done_k[j])), plan_settings(z$methods[1], stats::setNames(list(v0), z$key))[[z$key]]$text, z$text) } }
  # Round 119 (I-379): a reason saved under the older bracketed label of the set is still found
  for (s in sens) add(paste("sensitivity set", plain_set_label(s$label %||% s$kind %||% "")), "not planned", "added after results were seen", alt = paste("sensitivity set", s$label %||% s$kind %||% ""))
  if (!length(out)) return(data.frame(item = character(), planned = character(), done = character(), reason = character()))
  do.call(rbind, out)
}
# Round 136 (A-520): a pair that was run again after its results were known says so in the text, with the earlier estimates
#' Round 136 (A-539): "all the variants in the file" left open how weak the weakest instrument is
.weakest_p_txt <- function(cx) { v <- Filter(function(z) isTRUE(z$keep), cx$pay$variants %||% list()); z <- abs(vapply(v, function(x) .dnum(x$bx) / .dnum(x$sx), 0)); z <- z[is.finite(z)]; if (!length(z)) return(NULL); p <- 2 * stats::pnorm(-min(z))
  sprintf("MR Studio applied no P threshold; the largest exposure P value among the instruments used was %s%s.", sub("^= ", "", .peq(p)), if (p < 5e-8) ", below the usual 5e-08" else ", above the usual 5e-08, so weak or false instruments are possible") }
run_history_text <- function(cx, r) { if (is.null(r) || !nrow(r)) return(NULL); w <- .ivw_row(cx); if (is.null(w)) return(NULL)
  key <- function(d) paste(d$n_ivs, signif(as.numeric(d$estimate), 8), signif(as.numeric(d$ci_lower), 8), signif(as.numeric(d$ci_upper), 8)); now <- key(data.frame(n_ivs = w$n_ivs, estimate = w$estimate, ci_lower = w$ci_lower, ci_upper = w$ci_upper)); o <- r[key(r) != now, , drop = FALSE]; o <- o[!duplicated(key(o)), , drop = FALSE]
  a <- sprintf("The analysis of %s on %s was run %d times, so results of earlier runs were known before the last one. The results reported here are those of the last run.", cx$p$exName, cx$p$outName, nrow(r) + 1L)
  if (!nrow(o)) return(paste(a, "The IVW estimate and its interval were the same in every run."))
  paste0(a, " Earlier IVW results that differ: ", paste(vapply(seq_len(nrow(o)), function(i) sprintf("%s, %d instruments", .ci_phrase(as.list(o[i, ]), o$scale[i]), as.integer(o$n_ivs[i])), ""), collapse = "; "), ". [Authors: state what was changed between the runs, and why.]") }
deviation_text <- function(pr, dv) {
  if (is.null(pr)) return(NULL)
  sprintf("An analysis plan was written by MR Studio on %s, %s (%s, SHA256 %s). %s", pr$at, .plan_when(pr), basename(unlist(pr$files)[1]), substr(unlist(pr$sha256)[1], 1, 16),
    if (is.null(dv) || !nrow(dv)) "The analysis followed it without deviation." else sprintf("Deviations from it (%d): %s.", nrow(dv), { dv <- .dev_group(dv); paste(sprintf("%s (planned: %s; done: %s; reason: %s)", dv$item, dv$planned, dv$done, sub("^reason not given$", "[Authors: give the reason]", dv$reason)), collapse = "; ") }))
}
#' For the screen: the rescaled and observational sentences of every saved pair, and the deviations from the plan with their reasons.
annot_screen <- function(h) {
  a <- annot_get(h); recs <- Filter(function(p) !is.null(p$folder), ui_state_get(h$con, "pairs") %||% list()); prev <- list(); od_ <- .disp_scope(c(recs, .left_pairs(h))); on.exit(.DISP$dup <- od_, add = TRUE)
  for (p in recs) { if (isTRUE(p$mv) || !dir.exists(file.path(h$dir, "03_pairs", p$folder))) next
    cx <- tryCatch(.ctx_display(list(p = p, ce = .est_df(pair_payload(h$dir, p$folder)), mv = FALSE, simulated = isTRUE(p$simulated) || !startsWith(as.character(unlist(p$ex))[1] %||% "", "lib:"))), error = function(e) NULL); if (is.null(cx)) next
    rs <- tryCatch(rescale_facts(cx, a), error = function(e) NULL); ob <- tryCatch(obs_facts(cx, a), error = function(e) NULL)
    prev[[p$folder]] <- list(rescale = as.list(rs$text %||% character()), obs = ob$text %||% "", binary_x = identical(tryCatch(ds_identity(as.character(unlist(p$ex))[1])$kind, error = function(e) ""), "binary"),
                             binary_y = identical(cx$ce$scale[cx$ce$method %in% "ivw_mre"][1], "log_or"), label = sprintf("%s -> %s", cx$p$exName, cx$p$outName),
                             unit_x = tryCatch(ds_identity(as.character(unlist(p$ex))[1])$unit %||% "", error = function(e) "")) }
  dv <- tryCatch(deviation_rows(h, lapply(recs, function(p) { y <- tryCatch(pair_payload(h$dir, p$folder), error = function(e) NULL); list(p = p, pay = y, settings = y$settings, methods = .ran_methods(p, y)) }), sens_now(h)), error = function(e) NULL)
  list(annot = a, preview = prev, units = as.list(ANNOT_UNITS), devs = if (is.null(dv)) list() else lapply(seq_len(nrow(dv)), function(i) as.list(dv[i, ])), protocol = protocol_get(h)[c("at", "files", "sha256", "post_hoc")], has_results = .study_has_results(h$dir))
}

# ---- Round 119 (I-127F): the palindromic-variant comparison for the package ----
PAL_METHODS_TEXT <- "Palindromic variants (A/T or C/G alleles, which read the same on both DNA strands) were handled with TwoSampleMR::harmonise_data: the strand of each was inferred from the allele frequencies in the exposure and outcome datasets, and a variant whose minor allele frequency was above 0.42 (too close to 50% to tell the strands apart), or that lacked a frequency in either dataset, was dropped (action 2), unless both datasets were declared to be on the forward strand (action 1)."
#' Round 122 (I-460): the comparison is described only when it was run (the Results said it was not).
PAL_COMPARE_TEXT <- "As sensitivity analyses, the estimates were repeated with every palindromic variant kept (action 1) and with none (action 3); the primary analysis was not changed."
.pal_compared <- function(palx) any(vapply(palx, function(z) NROW(z$rows) > 1L, TRUE))
PAL_NO_PANEL_TEXT <- "A reference panel such as 1000 Genomes was not used to align palindromic variants of a dataset without allele frequencies: a panel frequency describes the population, not the strand on which that study reported its alleles, so without the study's own frequency there is nothing to compare it with and the strand stays unknown. Such variants were therefore dropped, or kept only under the stated assumption that both datasets are on the forward strand."
pal_facts <- function(cx) {
  L <- cx$ledger; tab <- L$pal_table; if (isTRUE(cx$simulated)) return(NULL)
  if (isTRUE(cx$mv)) { pts <- Filter(function(z) length(z$table), L$mv$pal_tables %||% list()); if (!length(pts)) return(NULL)   # Round 119 (I-127G): one table per exposure of a multivariable model
    tb <- do.call(rbind, lapply(pts, function(z) do.call(rbind, lapply(z$table, function(r) data.frame(pair = cx$p$folder %||% "", exposure = z$exposure, outcome = cx$p$outName, variant = r$id, alleles = paste0(r$ea, "/", r$oa), eaf_exposure = .af_num(r$eaf_x), eaf_outcome = .af_num(r$eaf_y), maf = .af_num(r$maf),
      what_happened = r$why, exposure_beta = r$bx %||% NA, outcome_beta = r$by %||% NA, ratio = if (isTRUE(r$bx != 0)) r$by / r$bx else NA, ratio_se = if (isTRUE(r$bx != 0)) (r$sy %||% NA) / abs(r$bx) else NA, F = if (isTRUE(r$sx > 0)) (r$bx / r$sx)^2 else NA, ivw_weight_share = r$w_share %||% NA, stringsAsFactors = FALSE)))))
    return(list(folder = cx$p$folder %||% "", ex = cx$p$exName, out = cx$p$outName, primary = "", rows = data.frame(), table = tb, methods = NULL,
      results = sprintf("Palindromic variants of the multivariable model (%s -> %s), harmonised with the outcome for each exposure: %s", cx$p$exName, cx$p$outName, paste(vapply(pts, function(z) sprintf("%s: %s", z$exposure, pal_summary(z$table)), ""), collapse = " ")))) }
  if (!length(tab)) return(NULL)
  iv <- function(pay) { e <- Filter(function(x) identical(x$method, "ivw_mre") && identical(x$estimand, "causal_effect"), pay$estimates %||% list()); if (length(e)) e[[1]] else NULL }
  nk <- function(pay) sum(vapply(pay$variants %||% list(), function(v) isTRUE(v$keep), TRUE))
  prim <- c("1" = "all palindromic variants kept, forward strand", "2" = "ambiguous palindromic variants dropped", "3" = "no palindromic variants")[as.character(L$harmonise_action %||% 2)]
  sets <- c(list(list(label = paste("Primary:", prim), pay = cx$pay)), lapply(cx$harm_sens %||% list(), function(s) list(label = if (identical(s$kind, "palcut")) sprintf("MAF cut-off %s%s", format(s$pal$cut %||% PAL_CUT), if (identical(s$pal$nofreq, "forward")) ", no-frequency datasets taken as forward strand" else "") else
    c("1" = "All palindromic variants kept", "2" = "Ambiguous palindromic variants dropped", "3" = "No palindromic variants")[as.character(s$action)], pay = s$pay)))   # Round 119 (I-368): no "(action k)" code in the figure and table
  b0 <- iv(cx$pay)$estimate %||% NA_real_; sg <- function(e) !is.null(e) && (e$ci_lower > 0 || e$ci_upper < 0)
  rows <- do.call(rbind, lapply(sets, function(s) { e <- iv(s$pay); data.frame(pair = cx$p$folder %||% "", exposure = cx$p$exName, outcome = cx$p$outName, set = s$label, variants = nk(s$pay), ivw = e$estimate %||% NA_real_, se = e$se %||% NA_real_, ci_lower = e$ci_lower %||% NA_real_, ci_upper = e$ci_upper %||% NA_real_,
    p = e$p %||% NA_real_, scale = e$scale %||% "beta", change_pct = if (is.finite(b0) && b0 != 0 && !is.null(e)) 100 * (e$estimate - b0) / abs(b0) else NA_real_, direction_changes = !is.null(e) && is.finite(b0) && sign(e$estimate) != sign(b0), significance_changes = !is.null(e) && sg(e) != sg(iv(cx$pay)), stringsAsFactors = FALSE) }))
  table <- do.call(rbind, lapply(tab, function(r) data.frame(pair = cx$p$folder %||% "", exposure = cx$p$exName, outcome = cx$p$outName, variant = r$id, alleles = paste0(r$ea, "/", r$oa), eaf_exposure = .af_num(r$eaf_x), eaf_outcome = .af_num(r$eaf_y), maf = .af_num(r$maf),
    what_happened = r$why, exposure_beta = r$bx %||% NA, outcome_beta = r$by %||% NA, ratio = if (isTRUE(r$bx != 0)) r$by / r$bx else NA, ratio_se = if (isTRUE(r$bx != 0)) (r$sy %||% NA) / abs(r$bx) else NA, F = if (isTRUE(r$sx > 0)) (r$bx / r$sx)^2 else NA, ivw_weight_share = r$w_share %||% NA, stringsAsFactors = FALSE)))
  f <- function(i) sprintf("%s: IVW %s (SE %s; %s to %s), %d variants%s", rows$set[i], .fnum(rows$ivw[i], 3), .fnum(rows$se[i], 3), .fnum(rows$ci_lower[i], 3), .fnum(rows$ci_upper[i], 3), rows$variants[i], if (i > 1 && is.finite(rows$change_pct[i])) sprintf(", %+.0f%% from the primary", rows$change_pct[i]) else "")
  ch <- any(rows$direction_changes[-1] | rows$significance_changes[-1])
  list(folder = cx$p$folder %||% "", ex = cx$p$exName, out = cx$p$outName, primary = prim, rows = rows, table = table, methods = NULL,
       results = sprintf("Palindromic variants (%s -> %s): %s %s.%s", cx$p$exName, cx$p$outName, pal_summary(tab), paste(vapply(seq_len(nrow(rows)), f, ""), collapse = "; "),
         if (nrow(rows) > 1) if (ch) " Handling the palindromic variants differently changed the direction or the significance of the IVW estimate." else " Handling them differently did not change the direction or the significance of the IVW estimate." else " The comparison with and without them was not run."))
}
draw_pal_forest <- function(rows) {
  k <- nrow(rows); op <- graphics::par(mar = c(3.4, 15, 0.8, 1.2), mgp = c(1.9, 0.6, 0), cex = 0.72, las = 1); on.exit(graphics::par(op))
  # Round 119 (I-368, Windows package 21 Dec): the left margin was fixed, so "Primary: " of the first label fell off the image; it now fits
  # the longest label (wrapped onto two lines when it would take more than 55% of the width)
  labs <- sprintf("%s (%d)", rows$set, rows$variants); graphics::plot.new()
  lw <- function(x) max(graphics::strwidth(x, units = "inches", cex = 0.85)) / graphics::par("fin")[1]   # share of the figure width (same measure as .draw_loo, I-287)
  if (lw(labs) > 0.55) labs <- vapply(labs, function(x) paste(.wrap_n(x, max(20L, ceiling(nchar(x) / 2) + 5L)), collapse = "\n"), "")
  mi <- graphics::par("mai"); mi[2] <- min(0.55, lw(unlist(strsplit(labs, "\n", fixed = TRUE)))) * graphics::par("fin")[1] + 0.25; graphics::par(mai = mi, new = TRUE)
  lor <- identical(rows$scale[1], "log_or"); b <- rows$ivw; lo <- rows$ci_lower; hi <- rows$ci_upper; if (lor) { b <- exp(b); lo <- exp(lo); hi <- exp(hi) }
  nul <- if (lor) 1 else 0; xl <- range(c(lo, hi, nul), na.rm = TRUE); cols <- c("#2b3fc7", rep("grey25", k - 1L))
  graphics::plot(NA, xlim = xl, ylim = c(k + 0.6, 0.4), yaxt = "n", xaxt = if (lor) "n" else "s", xlab = if (lor) "Odds ratio (IVW)" else "IVW estimate", ylab = "", bty = "n", log = if (lor) "x" else "")
  if (lor) .ratio_axis()
  graphics::abline(v = nul, lty = 2, col = "grey55"); .axis_full(); graphics::axis(2, at = seq_len(k), labels = labs, tick = FALSE, cex.axis = 0.85)
  graphics::segments(lo, seq_len(k), hi, seq_len(k), lwd = 1.2, col = cols); graphics::points(b, seq_len(k), pch = c(18, rep(16, k - 1L)), cex = c(1.4, rep(0.9, k - 1L)), col = cols)
}

# ---- Round 119 (I-116): instruments that entered through an outcome proxy, and the IVW estimate without them ----
proxy_facts <- function(cx) {
  if (isTRUE(cx$mv) || isTRUE(cx$simulated)) return(NULL); px <- cx$ledger$proxies %||% list(); k <- cx$kept; if (!length(px) || is.null(k) || !nrow(k)) return(NULL)
  ids <- intersect(vapply(px, function(z) as.character(z$id %||% ""), ""), k$id); if (!length(ids)) return(NULL)
  prx <- vapply(ids, function(i) { z <- Filter(function(y) identical(as.character(y$id), i), px)[[1]]; as.character(z$proxy %||% "") }, "", USE.NAMES = FALSE)
  lv <- suppressWarnings(as.numeric(cx$est$ci_level[1])); if (!is.finite(lv)) lv <- 0.95
  md <- cx$settings$ivw_model; a <- ivw_quick(k$bx, k$by, k$sy, lv, md); w <- ivw_quick(k$bx[!(k$id %in% ids)], k$by[!(k$id %in% ids)], k$sy[!(k$id %in% ids)], lv, md)
  ch <- if (!is.null(a) && !is.null(w) && a$b != 0) 100 * (w$b - a$b) / abs(a$b) else NA_real_; f <- function(e) if (is.null(e)) "not estimable (fewer than two variants)" else sprintf("%s (SE %s; %s to %s)", .fnum(e$b, 3), .fnum(e$se, 3), .fnum(e$lo, 3), .fnum(e$hi, 3))
  list(rows = data.frame(pair = cx$p$folder %||% "", exposure = cx$p$exName, outcome = cx$p$outName, instrument = ids, proxy = prx, ivw_all = a$b %||% NA_real_, ivw_all_se = a$se %||% NA_real_, ivw_without_proxies = w$b %||% NA_real_, without_se = w$se %||% NA_real_, without_ci_lower = w$lo %||% NA_real_, without_ci_upper = w$hi %||% NA_real_, change_pct = ch, stringsAsFactors = FALSE),
    results = sprintf("In %s -> %s, %d instrument%s entered through an outcome proxy (%s). The IVW estimate (%s, on the scale of the analysis) was %s with %s and %s without %s%s.", cx$p$exName, cx$p$outName, length(ids), if (length(ids) == 1L) "" else "s",
      paste(sprintf("%s via %s", ids, prx), collapse = ", "), if (identical(as.character(unlist(md %||% "mre_floor"))[1], "fixed")) "fixed effect" else "multiplicative random effects", f(a), if (length(ids) == 1L) "it" else "them", f(w), if (length(ids) == 1L) "it" else "them", if (is.finite(ch)) sprintf(", a %+.0f%% change", ch) else ""))
}

# Round 119 (I-128): per-variant details of a pair in the workbook: ratio, F, share of the IVW weight, palindromic, entered through a proxy
.wb_vars <- function(cx, genes = list()) { v <- cx$vars; w <- ifelse(v$keep, v$bx^2 / v$sy^2, NA_real_); px <- cx$ledger$proxies %||% list()
  pv <- vapply(v$id, function(i) { z <- Filter(function(y) identical(as.character(y$id), i), px); if (length(z)) as.character(z[[1]]$proxy %||% "") else "" }, "", USE.NAMES = FALSE)
  data.frame(v[setdiff(names(v), "pal")], ratio = v$by / v$bx, ratio_se = v$sy / abs(v$bx), F = (v$bx / v$sx)^2, ivw_weight_share = w / sum(w, na.rm = TRUE), palindromic = v$pal %in% TRUE, outcome_proxy = pv,
    nearest_gene = vapply(v$id, function(i) as.character(genes[[i]]$gene %||% "not looked up"), "", USE.NAMES = FALSE), gene_distance_kb = vapply(v$id, function(i) as.numeric(genes[[i]]$kb %||% NA), 0, USE.NAMES = FALSE),
    gene_biotype = vapply(v$id, function(i) as.character(genes[[i]]$biotype %||% NA), "", USE.NAMES = FALSE), gene_source = vapply(v$id, function(i) if (is.null(genes[[i]])) "" else sprintf("Ensembl VEP %s, %s", genes[[i]]$build %||% "", genes[[i]]$accessed %||% ""), "", USE.NAMES = FALSE), stringsAsFactors = FALSE) }

#' Round 119 (I-140): Methods sentence on the gene annotation, with the access dates, when the study has cached genes for the instruments used.
genes_text <- function(study_dir, ctxs) { g <- genes_cached(study_dir); ids <- unique(unlist(lapply(ctxs, function(cx) cx$kept$id))); hit <- g[intersect(names(g), ids)]; if (!length(hit)) return("")
  b <- unique(vapply(hit, function(x) x$build %||% "GRCh37", "")); d <- sort(unique(vapply(hit, function(x) as.character(x$accessed %||% ""), "")))
  sprintf("The nearest gene, its distance and biotype were annotated for %d of the %d instruments with the Ensembl Variant Effect Predictor REST service (%s; accessed %s); the answers are saved in the study, so the annotation does not change on replay.", length(hit), length(ids), paste(b, collapse = " and "), paste(d, collapse = ", ")) }

# ---- Round 119 (I-118 P): the instrument screen in the publication package ----
screen_state_for <- function(sc, p) { f <- p$folder %||% ""; for (k in names(sc)) if (identical(sc[[k]]$folder, f)) return(screen_state_df(sc[[k]]))
  ck <- paste0("check:", paste(unlist(p$ex), collapse = "+"), "|", paste(unlist(p$out), collapse = "+")); screen_state_df(sc[[ck]]) }
.scr_p <- function(r) if (identical(r$settings$p_mode, "bonferroni")) sprintf("P below %s (Bonferroni, 0.05 / %d variants)", format(signif(r$p_used, 3)), length(r$variants)) else sprintf("P at or below %s", format(signif(r$p_used, 3)))
#' Round 134 (A-119): the present instruments that a saved screen of "the instruments" did not look up (rsIDs only), as a sentence; "" when none.
screen_missing_text <- function(cx, r) {
  if (!identical(r$settings$query, "instruments")) return(""); v <- Filter(function(z) !identical(z$keep, FALSE), cx$pay$variants %||% list()); now <- unique(vapply(v, function(z) as.character(z$id %||% ""), "")); asked <- as.character(unlist(r$variants))
  if (!length(now) || !all(grepl("^rs[0-9]+$", c(now, asked)))) return(""); k <- length(setdiff(now, asked)); if (!k) return("")
  sprintf(" The pair was run again after this screen: %d of its %d present instruments %s not looked up.", k, length(now), if (k == 1L) "was" else "were") }
screen_facts <- function(cx, X, sets = list()) {
  r <- X$res; if (is.null(r)) return(NULL); s <- r$settings; ch <- X$choices %||% list(); h <- r$hits; nh <- if (is.data.frame(h)) sum(!h$related) else 0L; ex <- cx$p$exName; ou <- cx$p$outName
  qdesc <- switch(s$query, instruments = sprintf("the %d instruments", length(r$variants)), list = sprintf("a list of %d variants", length(r$variants)), gene = sprintf("the region of %s", paste(s$items, collapse = ", ")), region = sprintf("the region %s", paste(s$items, collapse = ", ")))
  cats <- paste(vapply(s$catalogues, function(k) SCREEN_CATS[[k]], ""), collapse = ", "); prox <- if (isTRUE(s$proxies$on)) sprintf("proxies in strong linkage disequilibrium (r2 at least %s, 1000 Genomes %s) were included", s$proxies$r2, s$proxies$pop) else "proxies were not used"
  methods <- sprintf("Instrument screen (%s -> %s): %s were looked up for associations with other traits (%s) at %s on %s, using %s; %s; positions are given in GRCh37 and GRCh38. Exposure and outcome datasets and traits closely related to them were shown apart and not counted. The analyst chose which traits count as other pathways (%s); nothing was removed automatically. Each choice was analysed as its own sensitivity analysis with the primary methods; the primary analysis was not changed.",
    ex, ou, qdesc, cats, .scr_p(r), r$date, paste(unlist(r$sources), collapse = "; "), prox, if (length(ch)) paste(vapply(ch, function(z) sprintf("\"%s\": %s", z$name, paste(c(unlist(z$traits), unlist(z$categories), if (length(unlist(z$variants))) paste("variants", paste(unlist(z$variants), collapse = ", "))), collapse = "; ")), ""), collapse = "; ") else "no choice was saved"); methods <- paste0(methods, screen_missing_text(cx, r))
  iv <- function(pay) { e <- Filter(function(x) identical(x$method, "ivw_mre") && identical(x$estimand, "causal_effect"), pay$estimates %||% list()); if (length(e)) e[[1]] else NULL }
  b0 <- iv(cx$pay); f <- function(e) if (is.null(e)) "not estimable" else sprintf("%s (%s to %s)", .fnum(e$estimate, 3), .fnum(e$ci_lower, 3), .fnum(e$ci_upper, 3))
  res_sets <- vapply(ch, function(z) { st <- Filter(function(x) identical(x$choice, z$name), sets); e <- if (length(st)) iv(st[[1]]$pay) else NULL
    sprintf("\"%s\" dropped %d variant%s (%s): IVW %s%s", z$name, length(unlist(z$drop)), if (length(unlist(z$drop)) == 1L) "" else "s", paste(unlist(z$drop), collapse = ", "), if (is.null(e)) "not run" else f(e), if (!is.null(e) && !is.null(b0) && b0$estimate != 0) sprintf(", %+.0f%% from the primary", 100 * (e$estimate - b0$estimate) / abs(b0$estimate)) else "") }, "")
  results <- sprintf("Instrument screen (%s -> %s): %s%s%d associations with other traits in %d of %d variants. Primary IVW %s.%s", ex, ou, screen_region_old(r), if (is.null(screen_coverage_text(r))) "" else paste0(screen_coverage_text(r), " "), nh, if (nh) length(unique(h$query_snp[!h$related])) else 0L, length(r$variants), f(b0), if (length(res_sets)) paste0(" ", paste(res_sets, collapse = "; "), ".") else "")
  setr <- do.call(rbind, c(list(NULL), lapply(sets, function(x) { e <- Filter(function(y) identical(y$estimand, "causal_effect"), x$pay$estimates %||% list()); if (!length(e)) return(NULL)
    data.frame(pair = cx$p$folder %||% "", set = x$label_text %||% x$choice %||% "", choice = x$choice %||% "", method = vapply(e, function(y) .wb_method(y$method), ""), estimate = vapply(e, function(y) as.numeric(y$estimate %||% NA), 0), se = vapply(e, function(y) as.numeric(y$se %||% NA), 0), ci_lower = vapply(e, function(y) as.numeric(y$ci_lower %||% NA), 0), ci_upper = vapply(e, function(y) as.numeric(y$ci_upper %||% NA), 0), p = vapply(e, function(y) as.numeric(y$p %||% NA), 0), stringsAsFactors = FALSE) })))
  st <- data.frame(pair = cx$p$folder %||% "", setting = c("query", "items", "catalogues", "p_rule", "p_used", "proxies", "build", "date", paste0("source_", names(r$sources)), if (length(r$notes)) paste0("note_", seq_along(r$notes)), vapply(ch, function(z) paste0("choice: ", z$name), "")),
    value = c(s$query, paste(s$items, collapse = " "), paste(s$catalogues, collapse = ", "), s$p_mode, format(r$p_used), if (isTRUE(s$proxies$on)) sprintf("on, %s, r2 >= %s", s$proxies$pop, s$proxies$r2) else "off", s$build, r$date, unlist(r$sources), as.character(unlist(r$notes)),
              vapply(ch, function(z) sprintf("traits: %s; categories: %s; P <= %s; proxies counted: %s; variants: %s", paste(unlist(z$traits), collapse = " | "), paste(unlist(z$categories), collapse = " | "), format(z$p %||% r$p_used), if (isTRUE(z$proxies %||% TRUE)) "yes" else "no", paste(unlist(z$variants), collapse = " ")), "")), stringsAsFactors = FALSE)
  add <- function(d) if (is.data.frame(d) && nrow(d)) data.frame(pair = cx$p$folder %||% "", d, stringsAsFactors = FALSE) else NULL
  FL <- X$filters; if (!is.null(FL)) { methods <- paste(methods, sprintf("The PheWAS filters of Sutton et al. [Sutton 2026] were applied as two further choices: PheWAS-PVE dropped a variant that explained more variance (PVE = 2b^2 f(1 - f) / (2b^2 f(1 - f) + SE^2 2N f(1 - f)) [Shim 2015]) in any screened trait than in the exposure, and PheWAS-TT dropped a variant whose association with a screened trait was significantly stronger than with the exposure, a trait-wide Steiger filter [Darrous 2024], implemented by MR Studio as Steiger's one-sided test of two independent correlations (r = square root of PVE, Fisher z) [Hemani 2017] with a Bonferroni threshold of %s over %d traits with beta, SE and N (%s). Neither paper states the per-variant statistic. Traits with a genetic correlation above 0.75 with the exposure were not removed, because that needs the full summary statistics of every trait. %s",
      if (is.finite(FL$threshold %||% NA)) format(signif(FL$threshold, 3)) else "not applicable", as.integer(FL$n_traits %||% 0L), if (identical(FL$batches, "all")) "every OpenGWAS batch in the screen" else paste("OpenGWAS batch", paste(FL$batches, collapse = ", ")), PHEWAS_FILTER_NOTE))
    st <- rbind(st, data.frame(pair = cx$p$folder %||% "", setting = c("phewas_filter_threshold", "phewas_filter_traits", "phewas_filter_batches", "phewas_tt_drops", "phewas_pve_drops"), value = c(format(FL$threshold), as.character(FL$n_traits), paste(FL$batches, collapse = ", "), paste(unlist(FL$tt), collapse = " "), paste(unlist(FL$pve), collapse = " ")), stringsAsFactors = FALSE)) }
  list(filters = !is.null(FL), filter_table = if (!is.null(FL$table)) add(as.data.frame(FL$table)) else NULL, methods = methods, results = results, settings = st, hits = add(h), annot = add(r$annot), decisions = add(screen_decisions(r, ch)), sets = setr, drop = unique(unlist(lapply(ch, function(z) unlist(z$drop)))),
       limits = sprintf("The instrument screen depends on what the catalogues hold (%s) and cannot tell horizontal pleiotropy from vertical pleiotropy or confounding through the screened traits; its many lookups were not corrected for multiple testing beyond the chosen threshold.%s", cats, if ("methQTL" %in% s$catalogues) " DNA methylation QTL could not be searched." else ""))
}

REFS$sutton2026 <- list(pmid = "42820398", key = "Sutton2026", authors = "Sutton KJ, Gervis JE, Jatoi M, et al.", title = "Refining genetic instruments for dietary intake Mendelian randomization using phenome-wide association studies", journal = "Genet Epidemiol", year = "2026", vol = "50", pages = "e70059", doi = "10.1002/gepi.70059")
REFS$darrous2024 <- list(pmid = "38360877", key = "Darrous2024", authors = "Darrous L, Hemani G, Davey Smith G, Kutalik Z.", title = "PheWAS-based clustering of Mendelian Randomisation instruments reveals distinct mechanism-specific causal effects between obesity and educational attainment", journal = "Nat Commun", year = "2024", vol = "15", pages = "1420", doi = "10.1038/s41467-024-45655-8")
REFS$shim2015 <- list(pmid = "25898129", key = "Shim2015", authors = "Shim H, Chasman DI, Smith JD, et al.", title = "A multivariate genome-wide association analysis of 10 LDL subfractions, and their response to statin treatment, in 1868 Caucasians", journal = "PLoS One", year = "2015", vol = "10", pages = "e0120758", doi = "10.1371/journal.pone.0120758")
REFS$li2026 <- list(pmid = "41795470", key = "Li2026", authors = "Li J, Morrison J.", title = "Mind the gap: characterizing bias due to population mismatch in two-sample Mendelian randomization", journal = "Am J Hum Genet", year = "2026", vol = "113", pages = "483-493", doi = "10.1016/j.ajhg.2026.02.002")
#' Round 119 (I-130): population match of a pair for the report (grade, Fst over the instruments).
pop_facts <- function(cx) { if (isTRUE(cx$simulated)) return(NULL); v <- Filter(function(z) isTRUE(z$keep), cx$pay$variants %||% list())
  k <- data.frame(eaf_x = vapply(v, function(z) as.numeric(z$eafx %||% NA), 0), eaf_y = vapply(v, function(z) as.numeric(z$eafy %||% NA), 0), n_x = vapply(v, function(z) as.numeric(z$nx %||% NA), 0), n_y = vapply(v, function(z) as.numeric(z$ny %||% NA), 0))
  ex <- unlist(cx$p$ex); pms <- lapply(ex, function(e) pop_match(ds_identity(e), ds_identity(cx$out_id %||% cx$p$out), if (length(ex) == 1L) k else NULL)); g <- c(same = 0, unknown = 1, population = 2, continent = 3); pm <- pms[[which.max(vapply(pms, function(z) g[[z$grade]], 0))]]
  if (identical(pm$grade, "same")) return(pm)
  # Round 136 (A-528): the overlap answer is used (two paragraphs contradicted each other), and no bias is claimed when the allele frequencies show no difference
  an <- switch(as.character(cx$overlap$answer %||% "")[1], none = "the analyst stated that they do not share participants", some = "the analyst stated that they share some participants", full = , same = "the analyst stated that they share their participants", ""); if (nzchar(an)) pm$text <- sub("whether the cohorts overlap is not stated", an, pm$text, fixed = TRUE)
  pm$text <- pop_match_text(pm, cx$p$exName, cx$p$outName); w <- .ivw_row(cx); if (isTRUE(.dnum(w$p) < 0.05)) pm$text <- sub("; a null result may therefore be attenuated", "", pm$text, fixed = TRUE)
  if (identical(pm$grade, "population") && isTRUE(.dnum(pm$fst) < 0.001)) { pm$result <- ""; return(pm) }
  pm$result <- sprintf("Because the exposure and outcome samples of %s -> %s %s in population, its estimate may be attenuated toward the null [Li 2026].", cx$p$exName, cx$p$outName, if (identical(pm$grade, "continent")) "differ" else "may differ"); pm }

# ---- Round 119 (L5): figures as data. One small spec (boxes, lines and arrows, points, text; units are points, origin top left) drawn two ways:
# fig_svg() gives SVG text for the screens, fig_draw() replays it with base graphics, so .fig_write() makes the PDF, SVG and PNG as for every other figure.
fig_new <- function(w, h) list(w = w, h = h, items = list())
fig_rect <- function(f, x, y, w, h, fill = "#ffffff", col = "#444444", lwd = 1, rx = 3) { f$items[[length(f$items) + 1L]] <- list(t = "rect", x = x, y = y, w = w, h = h, fill = fill, col = col, lwd = lwd, rx = rx); f }   # Round 119 (I-385): rx, and col = NA for no border
fig_line <- function(f, x, y, col = "#444444", lwd = 1, arrow = FALSE, dash = FALSE) { f$items[[length(f$items) + 1L]] <- list(t = "line", x = x, y = y, col = col, lwd = lwd, arrow = arrow, dash = dash); f }
# Round 119 (I-318): italic = TRUE sets the whole text in italics (gene names); "<i>...</i>" inside s sets only that part (the P of P-value)
fig_text <- function(f, x, y, s, size = 8, col = "#222222", adj = 0, bold = FALSE, rot = 0, italic = FALSE) { f$items[[length(f$items) + 1L]] <- list(t = "text", x = x, y = y, s = as.character(s), size = size, col = col, adj = adj, bold = bold, rot = rot, italic = isTRUE(italic)); f }
.fig_parts <- function(s) { m <- gregexpr("<i>[^<]*</i>", s)[[1]]; if (m[1] < 0) return(list(list(s = s, it = FALSE))); out <- list(); at <- 1L
  for (j in seq_along(m)) { st <- m[j]; ln <- attr(m, "match.length")[j]; if (st > at) out[[length(out) + 1L]] <- list(s = substr(s, at, st - 1L), it = FALSE)
    out[[length(out) + 1L]] <- list(s = substr(s, st + 3L, st + ln - 5L), it = TRUE); at <- st + ln }
  if (at <= nchar(s)) out[[length(out) + 1L]] <- list(s = substr(s, at, nchar(s)), it = FALSE); out }
.fig_svg_txt <- function(s) paste(vapply(.fig_parts(s), function(z) if (z$it) paste0('<tspan font-style="italic">', .svg_esc(z$s), "</tspan>") else .svg_esc(z$s), ""), collapse = "")
.fig_plotmath <- function(s) { z <- .fig_parts(s); if (length(z) == 1L && !z[[1]]$it) return(s)
  parse(text = paste0("paste(", paste(vapply(z, function(q) if (q$it) paste0("italic(", deparse(q$s), ")") else deparse(q$s), ""), collapse = ", "), ")"))[[1]] }
fig_pts <- function(f, x, y, col = "#2b6cb0", shape = "circle", r = 2.5, fill = TRUE, ids = NULL, tips = NULL) { n <- length(x); f$items[[length(f$items) + 1L]] <- c(list(t = "pts", x = x, y = y, col = rep_len(col, n), shape = rep_len(shape, n), r = r, fill = rep_len(fill, n)), if (!is.null(ids)) list(ids = rep_len(as.character(ids), n), tips = rep_len(as.character(tips %||% ids), n))); f }   # Round 119 (I-143): ids and tips only for the screen (hover and click); the package never passes them, so its files are unchanged
.svg_esc <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
fig_svg <- function(f) { n <- function(v) formatC(v, format = "f", digits = 1); o <- sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %s %s" width="%spt" height="%spt" font-family="Helvetica, Arial, sans-serif">', n(f$w), n(f$h), n(f$w), n(f$h))
  if (!is.null(f$alt)) o <- paste0(o, "<title>", gsub("<", "&lt;", gsub("&", "&amp;", f$alt, fixed = TRUE), fixed = TRUE), "</title>")   # Round 119 (I-155): only a figure that sets alt (the graphical abstract) gets one
  o <- c(o, '<defs><marker id="fa" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#444444"/></marker></defs>')
  for (it in f$items) o <- c(o, switch(it$t,
    rect = sprintf('<rect x="%s" y="%s" width="%s" height="%s" rx="%s" fill="%s" stroke="%s" stroke-width="%s"/>', n(it$x), n(it$y), n(it$w), n(it$h), n(it$rx %||% 3), it$fill, if (is.na(it$col)) "none" else it$col, it$lwd),
    line = sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="%s"%s%s/>', paste(n(it$x), n(it$y), sep = ",", collapse = " "), it$col, it$lwd, if (isTRUE(it$dash)) ' stroke-dasharray="3,2"' else "", if (isTRUE(it$arrow)) ' marker-end="url(#fa)"' else ""),
    text = { a <- c("start", "middle", "end")[match(it$adj, c(0, 0.5, 1))]; sprintf('<text x="%s" y="%s" font-size="%s" fill="%s" text-anchor="%s" dominant-baseline="central"%s%s>%s</text>', n(it$x), n(it$y), it$size, it$col, a, paste0(if (isTRUE(it$bold)) ' font-weight="bold"' else "", if (isTRUE(it$italic)) ' font-style="italic"' else ""), if (it$rot != 0) sprintf(' transform="rotate(%s %s %s)"', -it$rot, n(it$x), n(it$y)) else "", .fig_svg_txt(it$s)) },
    pts = paste(vapply(seq_along(it$x), function(i) { fl <- if (it$fill[i]) it$col[i] else "none"; switch(it$shape[i],
      triangle = sprintf('<polygon points="%s,%s %s,%s %s,%s" fill="%s" stroke="%s"/>', n(it$x[i]), n(it$y[i] - it$r * 1.2), n(it$x[i] - it$r * 1.1), n(it$y[i] + it$r * 0.8), n(it$x[i] + it$r * 1.1), n(it$y[i] + it$r * 0.8), fl, it$col[i]),
      square = sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="%s" stroke="%s"/>', n(it$x[i] - it$r), n(it$y[i] - it$r), n(2 * it$r), n(2 * it$r), fl, it$col[i]),
      sprintf('<circle cx="%s" cy="%s" r="%s" fill="%s" stroke="%s"/>', n(it$x[i]), n(it$y[i]), n(it$r), fl, it$col[i])) -> sh
      if (is.null(it$ids) || !nzchar(it$ids[i])) sh else { e <- function(s) gsub("\"", "&quot;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE); sprintf('<g data-snp="%s" data-a="selvar" data-v="%s" style="cursor:pointer;pointer-events:all"><title>%s</title>%s</g>', e(it$ids[i]), e(it$ids[i]), e(it$tips[i]), sh) } }, ""), collapse = "")))
  paste(c(o, "</svg>"), collapse = "") }
fig_draw <- function(f) { op <- graphics::par(mar = c(0, 0, 0, 0), xpd = NA); on.exit(graphics::par(op)); graphics::plot.new(); graphics::plot.window(c(0, f$w), c(f$h, 0), xaxs = "i", yaxs = "i")
  pin <- graphics::par("pin")[1] * 72; k <- pin / f$w
  for (it in f$items) switch(it$t,
    rect = graphics::rect(it$x, it$y + it$h, it$x + it$w, it$y, col = it$fill, border = it$col, lwd = it$lwd * k),
    line = { if (isTRUE(it$arrow) && length(it$x) >= 2) { m <- length(it$x); if (m > 2) graphics::lines(it$x[-m], it$y[-m], col = it$col, lwd = it$lwd * k, lty = if (isTRUE(it$dash)) 2 else 1); graphics::arrows(it$x[m - 1], it$y[m - 1], it$x[m], it$y[m], length = 0.06, col = it$col, lwd = it$lwd * k, lty = if (isTRUE(it$dash)) 2 else 1) } else graphics::lines(it$x, it$y, col = it$col, lwd = it$lwd * k, lty = if (isTRUE(it$dash)) 2 else 1) },
    text = graphics::text(it$x, it$y, .fig_plotmath(it$s), cex = it$size * k / graphics::par("ps"), col = it$col, adj = c(it$adj, 0.5), font = if (isTRUE(it$bold) && isTRUE(it$italic)) 4 else if (isTRUE(it$bold)) 2 else if (isTRUE(it$italic)) 3 else 1, srt = it$rot),
    pts = graphics::points(it$x, it$y, col = it$col, bg = ifelse(it$fill, it$col, NA), pch = ifelse(it$shape == "triangle", ifelse(it$fill, 17, 2), ifelse(it$shape == "square", ifelse(it$fill, 15, 0), ifelse(it$fill, 16, 1))), cex = it$r * k / 2.5 * 0.7))
  invisible() }
fig_mm <- function(f) c(w = f$w * 25.4 / 72, h = f$h * 25.4 / 72)
# Round 146 (A-621): diagrams have a width of their own (166 to 183 mm). In the package they are at most as wide as the chosen two-column width, and never
# narrower than 174 mm, the narrowest two-column width of the publishers listed, because their text would be too small in one column.
.diagram_mm <- function(width_mm) max(174, width_mm)
fig_write_spec <- function(base, f, max_mm = Inf) { m <- fig_mm(f); m <- m * min(1, max_mm / m[["w"]]); .fig_write(base, m[["w"]], m[["h"]], function() fig_draw(f)) }
.fig_wrap <- function(s, n = 34) { w <- .wrap_n(s, n); if (!length(w)) "" else w }

# ---- Round 119 (I-135): SNP flow of one pair, STROBE-MR style, from the instrument ledger; numbers come from the same counts as the tables ----
snp_flow <- function(led, n_final = NULL, sets = list(), og = NULL, labels = NULL) {
  if (is.null(led)) return(NULL)
  # Round 122 (I-446, I-447): og, the OpenGWAS download settings (clumped there, so the step is not "no clumping recorded"); labels, trait names for the exposures of a multivariable model
  if (!is.null(led$mv) && length(labels) && length(labels) == length(led$mv$exposures)) { if (!is.null(led$mv$main)) { k <- match(led$mv$main, unlist(led$mv$exposures)); if (is.finite(k)) led$mv$main <- labels[k] }; led$mv$exposures <- labels }
  ogc <- !is.null(og) && is.null(led$clump) && !isFALSE(og$clump) && !is.null(og$r2)
  if (!is.null(led$mv$main)) { m <- led$mv; st <- data.frame(step = c(sprintf("Instruments of %s (used alone)", m$main), "Final instruments in the MVMR"), n = as.integer(c(m$union, m$final)), removed = as.integer(c(NA, m$union - m$final)),
      reason = c("the instruments of the other exposures were not added", "missing in an exposure or the outcome, or removed at harmonisation"), stringsAsFactors = FALSE)
    return(list(steps = st, mv = TRUE, ok = TRUE, sets = data.frame())) }   # Round 122 (I-439)
  if (!is.null(led$mv)) { m <- led$mv; st <- data.frame(step = c(sprintf("Instruments of %s", m$exposures), "Union of the instrument lists", "After clumping the union", "Final instruments in the MVMR"),
      n = as.integer(c(unlist(m$own), m$union, m$clumped, m$final)), removed = as.integer(c(rep(NA, length(m$own)), NA, m$union - m$clumped, m$clumped - m$final)),
      reason = c(rep("", length(m$own)), "variants that are instruments for at least one exposure", paste0("in linkage disequilibrium with a stronger variant", mv_clump_note(m, " (joint clumping at %s)")), "missing in the outcome or removed at harmonisation"), stringsAsFactors = FALSE)
    return(list(steps = st, mv = TRUE, ok = TRUE, sets = data.frame())) }
  i <- function(v) if (is.null(v) || !length(v) || is.na(v[1])) NA_integer_ else as.integer(v[1]); i0 <- function(v) { z <- i(v); if (is.na(z)) 0L else z }
  below <- i(led$below_threshold %||% led$instruments); cl <- led$clump; after_cl <- i(led$instruments)
  ogl <- identical(og$where, "list")   # Round 123 (I-485)
  thr <- led$threshold %||% NA; proxy <- i0(led$by_proxy); nth <- isTRUE(suppressWarnings(as.numeric(thr))[1] >= 1)   # Round 136 (A-497): no threshold
  harm <- i(led$in_outcome) - i0(led$dropped_palindromic) - i0(led$dropped_mismatch); mafr <- i0(led$maf$removed); after_maf <- harm - mafr
  ff <- i0(led$f_filter$removed); after_f <- after_maf - ff; fin <- i(led$kept) - ff; rows <- list(   # Round 134 (A-084): the minimum-F setting
    if (ogl) c(sprintf("Listed variants (%d) found in the exposure dataset", as.integer(og$n_listed)), i(led$candidates), NA, "") else c("Variants in the exposure dataset", i(led$candidates), NA, ""),
    c(if (ogl || nth) "P threshold (none applied)" else sprintf("Below the P threshold (P < %s)", format(thr)), below, i(led$candidates) - below, if (ogl) "the variants were taken as listed" else if (nth) "the variants of the dataset are used as they are" else "not associated at the threshold"),
    c(if (ogc) sprintf("Independent variants, clumped by OpenGWAS before the download (r2 < %s, %s kb)", format(og$r2), format(as.numeric(og$kb), big.mark = ",", scientific = FALSE)) else if (ogl) "Variants as listed (not clumped)" else if (is.null(cl)) "Variants as provided (no clumping step recorded)" else if (isTRUE(cl$at_download)) "After clumping (OpenGWAS, at download)" else "After clumping", after_cl, if (is.null(cl) && !isTRUE(below > after_cl)) NA else below - after_cl,
      if (ogc) "the number before clumping is not given by OpenGWAS" else if (ogl) "independence rests on the source of the list" else if (is.null(cl)) (if (isTRUE(below > after_cl)) "the reason was not recorded" else "the instruments were supplied as independent") else sprintf("in LD with a stronger variant%s%s", if (!is.null(cl$r2)) sprintf(" (r2 > %s, %s kb)", cl$r2, cl$kb %||% cl$window_kb %||% "?") else "", if (i0(cl$not_in_panel) > 0L) sprintf("; %d not in the LD panel", i0(cl$not_in_panel)) else "")),
    c(sprintf("Present in the outcome%s", if (proxy > 0L) sprintf(" (%d through a proxy)", proxy) else ""), i(led$in_outcome), i(led$missing_in_outcome), "not found in the outcome dataset"),
    c("After harmonisation", harm, i(led$in_outcome) - harm, sprintf("%d palindromic, %d allele mismatch", i0(led$dropped_palindromic), i0(led$dropped_mismatch))),
    c(if (isTRUE(as.numeric(led$maf$min) == 0)) "MAF filter (none)" else sprintf("After the MAF filter (MAF >= %s)", format(led$maf$min %||% MAF_MIN)), after_maf, mafr, if (isTRUE(as.numeric(led$maf$min) == 0)) "no filter was applied" else "minor allele frequency below the cut-off"),
    if (ff > 0L) c(sprintf("After the F filter (F >= %s)", format(led$f_filter$min)), after_f, ff, "weak instruments: F below the minimum of the settings") else c("F-statistic filter", after_maf, 0L, "not applied: F is reported, weak instruments are flagged, none is removed"))
  if (!is.na(fin) && !is.na(after_f) && fin != after_f) rows[[length(rows) + 1L]] <- c("Other removals", fin, after_f - fin, "missing effect, SE or allele")
  rows[[length(rows) + 1L]] <- c("Final instruments in the main analysis", fin, NA, "")
  st <- data.frame(step = vapply(rows, `[`, "", 1), n = as.integer(vapply(rows, `[`, "", 2)), removed = as.integer(vapply(rows, `[`, "", 3)), reason = vapply(rows, `[`, "", 4), stringsAsFactors = FALSE)
  ss <- if (length(sets)) do.call(rbind, lapply(sets, function(z) data.frame(set = z$name, removed = as.integer(z$removed), left = as.integer(fin - z$removed), stringsAsFactors = FALSE))) else data.frame()
  list(steps = st, mv = FALSE, ok = is.null(n_final) || identical(as.integer(n_final), fin), n_final = n_final, sets = ss)
}
flow_fig <- function(fl, title = "") {
  if (is.null(fl)) return(NULL); st <- fl$steps; bw <- 200; bh <- 40; gap <- 18; sx <- 20; rx <- sx + bw + 26; y0 <- if (nzchar(title)) 28 else 12
  H <- y0 + nrow(st) * (bh + gap) + if (nrow(fl$sets)) 22 + 16 * nrow(fl$sets) else 0; f <- fig_new(470, H)
  if (nzchar(title)) f <- fig_text(f, sx, 12, title, 9, bold = TRUE)
  for (k in seq_len(nrow(st))) { y <- y0 + (k - 1) * (bh + gap); last <- k == nrow(st)
    f <- fig_rect(f, sx, y, bw, bh, fill = if (last) "#e8f0fb" else "#ffffff", col = if (last) "#2b6cb0" else "#666666")
    wl <- head(.fig_wrap(st$step[k], 46), 2); for (j in seq_along(wl)) f <- fig_text(f, sx + bw / 2, y + bh / 2 - 7 - 8 * (length(wl) - 1) / 2 + 8 * (j - 1), wl[j], 7.5, adj = 0.5, bold = last)
    f <- fig_text(f, sx + bw / 2, y + bh / 2 + 8 + 4 * (length(wl) - 1), sprintf("n = %s", if (is.na(st$n[k])) "not recorded" else st$n[k]), 7.5, adj = 0.5)
    if (k < nrow(st)) f <- fig_line(f, c(sx + bw / 2, sx + bw / 2), c(y + bh, y + bh + gap), arrow = TRUE)
    if (!is.na(st$removed[k]) && k > 1) { yy <- y - gap / 2; f <- fig_line(f, c(sx + bw / 2, rx - 4), c(yy, yy), col = "#999999", arrow = TRUE, dash = TRUE)
      f <- fig_text(f, rx, yy - 5, sprintf("%d removed", st$removed[k]), 7, col = "#9b2c2c", bold = TRUE); if (nzchar(st$reason[k])) { rl <- head(.fig_wrap(st$reason[k], 52), 2); for (j in seq_along(rl)) f <- fig_text(f, rx, yy + 5 + 8 * (j - 1), rl[j], 6.5, col = "#555555") } } }
  if (nrow(fl$sets)) { y <- y0 + nrow(st) * (bh + gap) + 6; f <- fig_text(f, sx, y, "Sensitivity analyses (removed from the final set):", 7, bold = TRUE)
    for (j in seq_len(nrow(fl$sets))) f <- fig_text(f, sx + 8, y + 14 * j, sprintf("%s: %d removed, %d left", fl$sets$set[j], fl$sets$removed[j], fl$sets$left[j]), 7) }
  f }

# ---- Round 119 (I-133): study design diagram (directed acyclic graph) from the study type and the chosen datasets ----
# Instruments G, exposure(s) X, outcome Y, unmeasured confounders U, with the three instrumental-variable assumptions: A1 relevance (G -> X),
# A2 independence (no G - U path) and A3 exclusion restriction (G affects Y only through X). Extra exposures for multivariable MR, mediator paths
# for mediation (two-step and multivariable MR), and both directions for bidirectional MR. Drawn with the figure-spec writer (SVG, PDF, PNG).
DESIGN_KINDS <- c(basic = "Two-sample MR", multi = "Multivariable MR", mediation = "Mediation (two-step and multivariable MR)", bidir = "Bidirectional MR")
.dag_list <- function(x, role) { x <- unique(as.character(unlist(x))); x <- x[!is.na(x) & nzchar(x)]; if (!length(x)) return(role); if (length(x) > 4) c(x[1:3], sprintf("and %d more", length(x) - 3)) else x }   # Round 122 (I-450): four names fit, so the fourth is named
design_spec <- function(kind = "basic", ex = character(), out = character(), med = character()) {
  kind <- if (isTRUE(kind %in% names(DESIGN_KINDS))) kind else "basic"
  list(kind = kind, title = DESIGN_KINDS[[kind]], ex = .dag_list(ex, if (kind == "multi") c("Exposure 1", "Exposure 2") else "Exposure"), out = .dag_list(out, "Outcome"), med = .dag_list(med, "Mediator"))
}
#' Round 122 (I-449): the lines of a box, wrapped to its width; a long unbroken name is split, and a name that needs more lines ends in "...".
.dag_lines <- function(lines, w) { n <- max(8L, as.integer(floor(w / 4.5))); lines <- as.character(unlist(lines)); m <- if (length(lines) == 1L) 5L else if (length(lines) == 2L) 3L else 2L
  utils::head(unlist(lapply(lines, function(s) { s <- gsub(sprintf("([^ ]{%d})(?=[^ ])", n - 1L), "\\1 ", s, perl = TRUE); z <- .fig_wrap(s, n); if (length(z) > m) z <- c(z[seq_len(m - 1L)], paste0(substr(z[m], 1L, n - 4L), "...")); z })), 8L) }   # Round 134 (A-341): four names of two lines; at six lines the last line, "and 2 more", was cut off
.dag_box <- function(f, x, y, w, h, head, lines, fill = "#ffffff", col = "#555555") {
  f <- fig_rect(f, x, y, w, h, fill = fill, col = col); f <- fig_text(f, x + w / 2, y + 11, head, 7, col = "#666666", adj = 0.5, bold = TRUE)
  ll <- .dag_lines(lines, w); for (j in seq_along(ll)) f <- fig_text(f, x + w / 2, y + 23 + 9 * (j - 1), ll[j], 7.5, adj = 0.5); f }
.dag_cross <- function(f, x, y, col = "#9b2c2c") { f <- fig_line(f, c(x - 4, x + 4), c(y - 4, y + 4), col = col, lwd = 1.2); fig_line(f, c(x - 4, x + 4), c(y + 4, y - 4), col = col, lwd = 1.2) }
design_fig <- function(sp) {
  W <- 500; bw <- 140; red <- "#9b2c2c"; grey <- "#666666"; blue <- "#2b6cb0"; k <- sp$kind
  bh <- function(lines, w = bw) 30 + 9 * length(.dag_lines(lines, w))
  f <- fig_new(W, 10); f <- fig_text(f, 12, 14, paste("Study design:", sp$title), 9, bold = TRUE)
  if (k == "bidir") {
    h <- max(bh(sp$ex, 110), bh(sp$out, 110)); y0 <- 78; xg <- 12; xx <- 112; xy <- 278; xg2 <- 408; bwx <- 110; m <- y0 + h / 2
    f <- .dag_box(f, xg, y0, 80, h, "INSTRUMENTS", "for the exposure"); f <- .dag_box(f, xx, y0, bwx, h, "EXPOSURE", sp$ex, fill = "#e8f0fb", col = blue)
    f <- .dag_box(f, xy, y0, bwx, h, "OUTCOME", sp$out, fill = "#e8f0fb", col = blue); f <- .dag_box(f, xg2, y0, 80, h, "INSTRUMENTS", "for the outcome")
    f <- fig_line(f, c(xg + 80, xx), c(m, m), arrow = TRUE); f <- fig_line(f, c(xg2, xy + bwx), c(m, m), arrow = TRUE); f <- fig_text(f, (xg + 80 + xx) / 2, m - 8, "A1", 7, col = blue, bold = TRUE, adj = 0.5)
    f <- fig_line(f, c(xx + bwx, xy), c(m - 8, m - 8), col = blue, lwd = 1.4, arrow = TRUE); f <- fig_text(f, (xx + bwx + xy) / 2, m - 15, "forward", 7, col = blue, adj = 0.5)
    f <- fig_line(f, c(xy, xx + bwx), c(m + 8, m + 8), col = blue, lwd = 1.4, arrow = TRUE); f <- fig_text(f, (xx + bwx + xy) / 2, m + 17, "reverse", 7, col = blue, adj = 0.5)
    yu <- 30; ux <- (xx + bwx + xy) / 2; f <- .dag_box(f, ux - 45, yu, 90, 30, "CONFOUNDERS (U)", character()); f <- fig_text(f, ux, yu + 23, "(unmeasured)", 6.5, col = grey, adj = 0.5)
    f <- fig_line(f, c(ux - 20, xx + bwx - 20), c(yu + 30, y0), col = grey, dash = TRUE, arrow = TRUE); f <- fig_line(f, c(ux + 20, xy + 20), c(yu + 30, y0), col = grey, dash = TRUE, arrow = TRUE)
    f <- fig_line(f, c(xg + 30, xg + 30, ux - 45), c(y0, yu + 15, yu + 15), col = red, dash = TRUE); f <- .dag_cross(f, (xg + 30 + ux - 45) / 2, yu + 15)
    f <- fig_text(f, (xg + 30 + ux - 45) / 2, yu + 6, "A2", 7, col = red, bold = TRUE, adj = 0.5)
    yb0 <- y0 + h + 30; f <- fig_line(f, c(xg + 40, xg + 40, xy + bwx / 2, xy + bwx / 2), c(y0 + h, yb0, yb0, y0 + h), col = red, dash = TRUE); f <- .dag_cross(f, (xg + 40 + xy + bwx / 2) / 2, yb0)
    f <- fig_text(f, (xg + 40 + xy + bwx / 2) / 2, yb0 + 12, "A3 (forward; the same holds in reverse)", 7, col = red, bold = TRUE, adj = 0.5); yb <- yb0 + 28
  } else {
    xs <- if (k == "multi") sp$ex else list(sp$ex); n <- length(xs); hs <- vapply(xs, function(z) bh(z), 0); gap <- 12; colh <- sum(hs) + gap * (n - 1)
    # Round 119 (I-218): in mediation the exposure box sits further left, so the direct arrow is long enough for its label
    y0 <- 78; xg <- 12; xx <- if (k == "mediation") 150 else 180; xy <- W - 12 - bw; hy <- bh(sp$out); yy <- y0 + colh / 2 - hy / 2; ymid <- y0 + colh / 2
    f <- .dag_box(f, xg, ymid - 24, 110, 48, "INSTRUMENTS (G)", if (k == "multi") "joint set for all exposures" else "genetic variants")
    ys <- y0 + c(0, cumsum(hs + gap))[seq_len(n)]
    for (i in seq_len(n)) { f <- .dag_box(f, xx, ys[i], bw, hs[i], if (k == "multi") { more <- if (i == n) suppressWarnings(as.integer(sub("^and ([0-9]+) more$", "\\1", xs[[i]][1]))) else NA; if (is.na(more)) sprintf("EXPOSURE %d", i) else sprintf("EXPOSURES %d TO %d", i, i - 1L + more) } else "EXPOSURE (X)", if (k == "multi") xs[[i]] else xs[[i]], fill = "#e8f0fb", col = blue)
      f <- fig_line(f, c(xg + 110, xx), c(ymid, ys[i] + hs[i] / 2), arrow = TRUE); f <- fig_line(f, c(xx + bw, xy), c(ys[i] + hs[i] / 2, yy + hy / 2), col = blue, lwd = 1.4, arrow = TRUE) }
    # Round 119 (I-218): with several exposures the arrows fork at the instruments, so A1 goes above the upper branch, not on the fork
    a1y <- if (n > 1) (ymid + ys[1] + hs[1] / 2) / 2 - 8 else ymid - 8
    f <- fig_text(f, (xg + 110 + xx) / 2 - if (n > 1) 6 else 0, a1y, "A1", 7, col = blue, bold = TRUE, adj = 0.5)
    f <- .dag_box(f, xy, yy, bw, hy, "OUTCOME (Y)", sp$out, fill = "#e8f0fb", col = blue)
    yu <- 30; ybot <- max(y0 + colh, yy + hy)
    if (k == "mediation") { mh <- bh(sp$med, 130); xm <- (xx + bw + xy) / 2 - 65; ym <- ybot + 26; f <- .dag_box(f, xm, ym, 130, mh, "MEDIATOR (M)", sp$med, fill = "#fdf6e3", col = "#b7791f")
      # Round 119 (I-218): both mediator arrows meet the top edge of its box, not its corners
      f <- fig_line(f, c(xx + bw - 30, xm + 25), c(ys[1] + hs[1], ym), col = "#b7791f", lwd = 1.3, arrow = TRUE); f <- fig_line(f, c(xm + 105, xy + 30), c(ym, yy + hy), col = "#b7791f", lwd = 1.3, arrow = TRUE)
      f <- fig_text(f, (xx + bw + xy) / 2, ys[1] + hs[1] / 2 - 7, "direct", 7, col = blue, adj = 0.5); f <- fig_text(f, xm + 65, ym + mh + 10, "indirect path (the mediator has its own instruments)", 6.5, col = "#b7791f", adj = 0.5)
      ybot <- ym + mh + 12 }
    f <- .dag_box(f, (xx + bw + xy) / 2 - 45, yu, 90, 30, "CONFOUNDERS (U)", character()); f <- fig_text(f, (xx + bw + xy) / 2, yu + 23, "(unmeasured)", 6.5, col = grey, adj = 0.5)
    ux <- (xx + bw + xy) / 2; f <- fig_line(f, c(ux - 20, xx + bw - 20), c(yu + 30, ys[1]), col = grey, dash = TRUE, arrow = TRUE); f <- fig_line(f, c(ux + 20, xy + 20), c(yu + 30, yy), col = grey, dash = TRUE, arrow = TRUE)
    f <- fig_line(f, c(xg + 30, xg + 30, ux - 45), c(ymid - 24, yu + 15, yu + 15), col = red, dash = TRUE); f <- .dag_cross(f, (xg + 30 + ux - 45) / 2, yu + 15)   # above the exposures, so it crosses no box
    f <- fig_text(f, (xg + 30 + ux - 45) / 2, yu + 6, "A2", 7, col = red, bold = TRUE, adj = 0.5)
    yb0 <- ybot + 16; f <- fig_line(f, c(xg + 55, xg + 55, xy + bw / 2, xy + bw / 2), c(ymid + 24, yb0, yb0, yy + hy), col = red, dash = TRUE); f <- .dag_cross(f, (xg + 55 + xy + bw / 2) / 2, yb0)
    f <- fig_text(f, (xg + 55 + xy + bw / 2) / 2, yb0 + 12, "A3", 7, col = red, bold = TRUE, adj = 0.5); yb <- yb0 + 26 }
  a <- c("A1 relevance: the instruments are associated with the exposure.", "A2 independence: the instruments share no cause with the outcome (no path to the confounders).",
         "A3 exclusion restriction: the instruments affect the outcome only through the exposure.")
  if (k == "multi") a[3] <- "A3 exclusion restriction: the instruments affect the outcome only through the exposures in the model."
  if (k == "mediation") a <- c(a, "The mediator's own instruments are used for the mediator-to-outcome effect, adjusted for the exposure (multivariable MR).")
  if (k == "bidir") a <- c(a, "Each direction uses its own instruments; the assumptions apply to each.")
  f <- fig_text(f, 12, yb, "Assumptions (red, crossed: paths assumed absent; grey, dashed: paths through confounders):", 7, bold = TRUE)
  for (j in seq_along(a)) f <- fig_text(f, 12, yb + 11 * j, a[j], 7)
  f$h <- yb + 11 * length(a) + 12; f
}
.fig_renumber <- function(lg, by) { if (!length(lg) || !by) return(lg); has <- grepl("^Figure [0-9]+\\.", lg)
  lg[has] <- vapply(which(has), function(i) sub("^Figure ([0-9]+)\\.", paste0("Figure ", as.integer(sub("^Figure ([0-9]+)\\..*$", "\\1", lg[i])) + by, "."), lg[i]), ""); lg }
#' The Methods sentence and the legend of Figure 1.
design_text <- function(sp) {
  what <- switch(sp$kind, multi = "the exposures were analysed together in one model on the outcome, with a joint set of instruments",
                 mediation = "the exposure, mediator and outcome were analysed by two-step and multivariable MR, the mediator with its own instruments",
                 bidir = "each trait was analysed as the exposure of the other, each direction with its own instruments", "the exposure was analysed on the outcome with genetic instruments")
  list(methods = sprintf("Figure 1 shows the study design (%s): %s, under the three instrumental-variable assumptions of relevance, independence and exclusion restriction.", sp$title, what),
       legend = sprintf("Figure 1. Study design (%s). Boxes name the datasets as analysed. Solid arrows are the effects estimated; grey dashed arrows are paths through unmeasured confounders; red crossed paths are assumed absent (A2 independence, A3 exclusion restriction). A1 is the relevance assumption.", sp$title))
}
#' The design of a study from its pairs, with the datasets named as in the rest of the package.
design_from_ctxs <- function(kind, ctxs) {
  ex <- unlist(lapply(ctxs, function(cx) if (isTRUE(cx$p$mv)) unlist(cx$p$exNames) else if (!isTRUE(cx$p$rev)) cx$p$exName)); out <- unlist(lapply(ctxs, function(cx) if (!isTRUE(cx$p$rev)) cx$p$outName))
  med <- character(); if (identical(kind, "mediation")) { med <- intersect(ex, out); ex <- setdiff(ex, med); out <- setdiff(out, med) }
  design_spec(kind, ex, out, med)
}

# ---- Round 119 (I-134): instrument Manhattan plot and locus view from data already downloaded (no new analysis) ----
CHR_MB <- c(249, 243, 198, 191, 181, 171, 159, 146, 141, 136, 135, 134, 115, 107, 102, 90, 81, 78, 59, 63, 48, 51, 155, 59)   # GRCh37 lengths in Mb, for the axis only
.chr_num <- function(ch) { ch <- toupper(sub("^chr", "", as.character(ch), ignore.case = TRUE)); suppressWarnings(ifelse(ch == "X", 23, ifelse(ch == "Y", 24, as.numeric(ch)))) }
manhattan_data <- function(vars, pos, genes = list()) {
  if (!length(vars)) return(NULL); id <- vapply(vars, function(v) as.character(v$id), ""); cp <- vapply(id, function(k) as.character(pos[[k]] %||% NA), "")
  ch <- .chr_num(sub(":.*$", "", cp)); bp <- suppressWarnings(as.numeric(sub("^.*:", "", cp))); p <- vapply(vars, function(v) as.numeric(v$px %||% NA), 0)
  p[!is.finite(p)] <- vapply(vars[!is.finite(p)], function(v) 2 * stats::pnorm(-abs(v$bx / v$sx)), 0)
  d <- data.frame(id = id, chr = ch, pos = bp, p = p, kept = vapply(vars, function(v) isTRUE(v$keep), TRUE), gene = vapply(id, function(k) as.character(genes[[k]]$gene %||% ""), ""), stringsAsFactors = FALSE)
  for (k in c("bx", "sx", "by", "sy")) d[[k]] <- vapply(vars, function(v) suppressWarnings(as.numeric(v[[k]] %||% NA))[1], 0)   # Round 119 (I-143): for the screen's hover text only; the drawing does not use them
  d[is.finite(d$chr) & is.finite(d$pos) & is.finite(d$p), , drop = FALSE] }
.manh_vals <- function(d) { if (!all(c("bx", "sx") %in% names(d))) return(rep("", nrow(d))); g <- function(x) ifelse(is.finite(x), trimws(formatC(signif(x, 4), format = "g", digits = 4)), "NA")
  hy <- all(c("by", "sy") %in% names(d)) & is.finite(d$by %||% NA) & is.finite(d$sy %||% NA); w <- ifelse(hy & d$kept & d$sy > 0, d$bx^2 / d$sy^2, 0); tw <- sum(w, na.rm = TRUE)
  ifelse(is.finite(d$bx), sprintf(", beta exposure %s (SE %s)%s, F %s%s", g(d$bx), g(d$sx), ifelse(hy, sprintf(", beta outcome %s (SE %s)", g(d$by), g(d$sy)), ""), g((d$bx / d$sx)^2), ifelse(w > 0 & tw > 0, sprintf(", IVW weight %.1f%%", 100 * w / tw), "")), "") }
# Round 119 (I-318): the standard publication layout. x: chromosomes 1 to 22 (X, Y only when present) in genome order, each labelled
# once under its centre, alternate chromosomes in two blues, no ticks per base pair; y: -log10 P-value (italic P) from 0 with whole-number
# ticks; red dashed line at the genome-wide threshold (5e-8) and a grey dashed line at the instrument threshold when it differs; every lead
# variant (each instrument is the lead of its clumped region) labelled in italics with its nearest gene, strongest first, only where the
# label overlaps no other label and stays inside the plot; label colour: black kept, red removed; the same drawing on screen and in files.
manhattan_fig <- function(d, build = "GRCh37", thr = 5e-8, title = "", label_top = 40, hover = FALSE, gw = 5e-8) {
  if (is.null(d) || !nrow(d)) return(NULL); two <- is.finite(thr) && thr < 1 && abs(log10(thr) - log10(gw)) > 1e-6; W <- if (two) 496 else 470; H <- 220; L <- 40; R <- if (two) 36 else 10; T <- if (nzchar(title)) 34 else 22; B <- 34; f <- fig_new(W, H)
  if (nzchar(title)) f <- fig_text(f, L, 10, title, 9, bold = TRUE)
  chrs <- 1:max(22, max(d$chr)); len <- CHR_MB[chrs] * 1e6; for (k in chrs) if (any(d$chr == k)) len[k] <- max(len[k], max(d$pos[d$chr == k]))
  off <- c(0, cumsum(len))[seq_along(chrs)]; tot <- sum(len); gx <- function(ch, bp) L + (off[ch] + bp) / tot * (W - L - R)
  # Round 119 (I-385): one very strong variant (P near 1e-200) squeezed all the others into the bottom fifth. When the strongest values
  # lie far above the rest, the axis is broken: the lower 80% of the height shows 0 to the break (above most variants) on a linear scale,
  # the top 20% the rest up to the maximum, with a break mark on the axis. Light bands mark every other chromosome, light grid lines the
  # ticks; chromosome labels that would touch their neighbour are left out (19 and 21 usually), and the points are smaller.
  lp <- -log10(pmax(d$p, 1e-300)); top_v <- max(c(lp, -log10(gw), -log10(thr))); ymax <- ceiling(top_v * 1.08)
  q95 <- as.numeric(stats::quantile(lp, 0.95, names = FALSE)); ybrk <- max(10, -log10(gw) * 1.5, -log10(thr) * 1.5, q95 * 1.25); ybrk <- pretty(c(0, ybrk), 5); ybrk <- ybrk[ybrk >= max(10, q95 * 1.25)][1]
  brk <- is.finite(ybrk) && nrow(d) >= 5 && top_v > 2 * ybrk; if (!brk) ybrk <- ymax
  y0 <- H - B; y1 <- if (brk) T + 0.2 * (H - B - T) else T
  gy <- function(v) ifelse(v <= ybrk, y0 - v / ybrk * (y0 - y1), y1 - (v - ybrk) / max(ymax - ybrk, 1e-9) * (y1 - T))
  for (k in chrs) if (k %% 2 == 0 && (k <= 22 || any(d$chr == k))) f <- fig_rect(f, gx(k, 0), T, gx(k, len[k]) - gx(k, 0), H - B - T, fill = "#f1f4f8", col = NA, lwd = 0, rx = 0)
  tk <- pretty(c(0, ybrk), 5); tk <- tk[tk >= 0 & tk <= ybrk & tk == round(tk)]; if (length(tk) < 2) tk <- unique(round(seq(0, ybrk, length.out = 3)))
  if (brk) { tu <- pretty(c(ybrk, ymax), 3); tu <- tu[tu > ybrk + 0.25 * (ymax - ybrk) & tu <= ymax & tu == round(tu)]; tk <- c(tk, tu) }
  for (t in tk) { if (t > 0) f <- fig_line(f, c(L, W - R), c(gy(t), gy(t)), col = "#e3e7ed", lwd = 0.5); f <- fig_line(f, c(L - 3, L), c(gy(t), gy(t))); f <- fig_text(f, L - 5, gy(t), format(t), 6.5, adj = 1) }
  f <- fig_line(f, c(L, L, W - R), c(T, H - B, H - B))
  if (brk) { f <- fig_rect(f, L - 4, y1 - 2.5, 8, 5, fill = "#ffffff", col = NA, lwd = 0, rx = 0); f <- fig_line(f, c(L - 4, L + 4), c(y1 + 0.5, y1 - 3.5)); f <- fig_line(f, c(L - 4, L + 4), c(y1 + 3.5, y1 - 0.5))
    f <- fig_line(f, c(L, W - R), c(y1, y1), col = "#c9ced6", lwd = 0.5, dash = TRUE) }
  f <- fig_text(f, 12, (T + H - B) / 2, "-log10 <i>P</i>-value (exposure)", 7, adj = 0.5, rot = 90)
  xr <- -Inf; for (k in chrs) if (k <= 22 || any(d$chr == k)) { s_ <- if (k == 23) "X" else if (k == 24) "Y" else as.character(k); cx_ <- gx(k, len[k] / 2); hw <- nchar(s_) * 5.5 * 0.33 + 1
    if (cx_ - hw > xr + 1.5 || k == max(chrs[chrs <= 22 | vapply(chrs, function(z) any(d$chr == z), TRUE)])) { f <- fig_text(f, cx_, H - B + 9, s_, 5.5, adj = 0.5, col = "#555555"); xr <- cx_ + hw } }
  f <- fig_text(f, (L + W - R) / 2, H - 8, sprintf("Chromosome (positions on %s)", build), 7, adj = 0.5)
  f <- fig_line(f, c(L, W - R), rep(gy(-log10(gw)), 2), col = "#d62728", dash = TRUE)
  if (two) { f <- fig_line(f, c(L, W - R), rep(gy(-log10(thr)), 2), col = "#7f7f7f", dash = TRUE)
    ye <- gy(-log10(c(gw, thr))); if (abs(diff(ye)) < 8) ye <- mean(ye) + c(-4, 4) * (if (thr > gw) 1 else -1)
    f <- fig_text(f, W - R + 3, ye[1], format(gw), 6, col = "#d62728"); f <- fig_text(f, W - R + 3, ye[2], format(thr), 6, col = "#555555") }
  f <- fig_pts(f, gx(d$chr, d$pos), gy(lp), col = ifelse(d$kept, ifelse(d$chr %% 2 == 1, "#2b6cb0", "#63a4e0"), "#a0a0a0"), fill = d$kept, r = 1.5,
               ids = if (isTRUE(hover) && "id" %in% names(d)) d$id, tips = if (isTRUE(hover) && "id" %in% names(d)) sprintf("%s: chr %s:%s, P %s%s%s%s. Click to select.", d$id, ifelse(d$chr == 23, "X", ifelse(d$chr == 24, "Y", d$chr)), trimws(format(d$pos, big.mark = ",", scientific = FALSE)), ifelse(!is.na(d$p) & d$p < 1e-300, "< 1e-300", trimws(formatC(d$p, format = "g", digits = 3))), ifelse(nzchar(d$gene %||% ""), paste0(", near ", d$gene), ""), ifelse(d$kept, "", ", removed"), .manh_vals(d)))
  lab <- manhattan_labels(d, gx, gy, lp, L, W - R, T, H - B, n_max = label_top, line_y = c(gy(-log10(gw)), if (two) gy(-log10(thr))))
  for (j in seq_len(nrow(lab))) f <- fig_text(f, lab$x[j], lab$y[j], lab$gene[j], 6, adj = 0.5, col = if (lab$kept[j]) "#111111" else "#d62728", italic = TRUE)
  lx <- L + 4; ly <- 7 + if (nzchar(title)) 12 else 0
  # Round 119 (I-318): the key items follow one another by their text width (6 pt at about 0.6 of the size per character), so none runs into the next
  tw <- function(s) nchar(s) * 6 * 0.6; kl <- "kept (two blues: alternate chromosomes)"; x <- lx
  f <- fig_pts(f, x, ly, col = "#2b6cb0", r = 1.8); f <- fig_pts(f, x + 6, ly, col = "#63a4e0", r = 1.8); f <- fig_text(f, x + 11, ly, kl, 6); x <- x + 11 + tw(kl) + 10
  f <- fig_pts(f, x, ly, col = "#a0a0a0", fill = FALSE, r = 1.8); f <- fig_text(f, x + 5, ly, "removed", 6); x <- x + 5 + tw("removed") + 10
  if (nrow(lab)) {   # Round 122 (I-454): the key names the gene labels only when some are drawn
  f <- fig_text(f, x, ly, "Gene", 6, italic = TRUE); f <- fig_text(f, x + tw("Gene") + 2, ly, "kept", 6); x <- x + tw("Gene") + 2 + tw("kept") + 10
  f <- fig_text(f, x, ly, "Gene", 6, col = "#d62728", italic = TRUE); f <- fig_text(f, x + tw("Gene") + 2, ly, "removed or flagged", 6, col = "#d62728"); x <- x + tw("Gene") + 2 + tw("removed or flagged") + 10 }
  f <- fig_line(f, c(x, x + 12), c(ly, ly), col = "#d62728", dash = TRUE); f <- fig_text(f, x + 15, ly, sprintf("P = %s", format(gw)), 6)
  if (two) { f <- fig_line(f, c(x, x + 12), c(ly + 8, ly + 8), col = "#7f7f7f", dash = TRUE); f <- fig_text(f, x + 15, ly + 8, sprintf("instruments P < %s", format(thr)), 6) }
  f }
#' Round 119 (I-318): gene labels for the lead variants, strongest first, one per variant and per gene and chromosome, each placed above
#' its point (moved up to 3 steps) only where it overlaps no earlier label and stays inside the plot area.
.manh_lab_w <- function(s, size) nchar(s) * size * 0.72 + 3   # italic label width with a margin (measured on the PNG and SVG output)
# Round 119 (I-373, Windows package 21 Dec): labels were kept apart from each other but were drawn over points and the dashed P lines
# (LIN28B, ACVR2A, RP11-105C20.2); every point (radius 3) and every line given in line_y now blocks a place too
manhattan_labels <- function(d, gx, gy, lp, x0, x1, y0, y1, size = 6, n_max = Inf, line_y = numeric()) {
  out <- data.frame(x = numeric(), y = numeric(), gene = character(), kept = logical(), id = character(), stringsAsFactors = FALSE)
  if (!"gene" %in% names(d)) return(out); o <- order(-lp); o <- o[nzchar(d$gene[o])]; seen <- character(); bx <- matrix(numeric(), 0, 4)
  px <- vapply(seq_len(nrow(d)), function(i) gx(d$chr[i], d$pos[i]), 1); py <- gy(lp); line_y <- line_y[is.finite(line_y)]
  for (j in o) { if (nrow(out) >= n_max) break; g <- d$gene[j]; key <- paste(d$chr[j], g); if (key %in% seen) next
    w <- .manh_lab_w(g, size); h <- size * 1.3; x <- min(max(gx(d$chr[j], d$pos[j]), x0 + w / 2), x1 - w / 2); ok <- FALSE
    # a label near the left or right edge is shifted inward; when no place above the point is free, places below it are tried
    for (step in c(0:3, -1:-3)) { y <- gy(lp[j]) + (if (step >= 0) -7 - step * h else 9 + (-step - 1) * h); b <- c(x - w / 2, y - h / 2, x + w / 2, y + h / 2)
      if (b[1] < x0 || b[3] > x1 || b[2] < y0 || b[4] > y1) next
      if (nrow(bx) && any(b[1] < bx[, 3] & b[3] > bx[, 1] & b[2] < bx[, 4] & b[4] > bx[, 2])) next
      if (any(px + 3 > b[1] & px - 3 < b[3] & py + 3 > b[2] & py - 3 < b[4], na.rm = TRUE)) next
      if (length(line_y) && any(line_y > b[2] & line_y < b[4])) next
      if (length(line_y) && any(line_y < b[2] & line_y > gy(lp[j]))) next   # a label never sits across a P line from its own point
      ok <- TRUE; break }
    if (!ok) next; bx <- rbind(bx, b); seen <- c(seen, key)
    out[nrow(out) + 1L, ] <- list(x, y, g, isTRUE(d$kept[j]), as.character(d$id[j])) }
  out }
# Round 119 (I-319): usual names of the chromosome and position columns (TwoSampleMR, OpenGWAS, GWAS Catalog) read as chr and pos
locus_cols <- function(X) { if (is.null(X)) return(NULL); nm <- names(X)
  pick <- function(c) { j <- match(c, nm); j <- j[!is.na(j)]; if (length(j)) nm[j[1]] else NA_character_ }
  if (!"chr" %in% nm) { s <- pick(c("chr.exposure", "chromosome", "chrom", "chr_name", "CHR", "#chrom")); if (!is.na(s)) X$chr <- X[[s]] }
  if (!"pos" %in% nm) { s <- pick(c("pos.exposure", "position", "bp", "BP", "base_pair_location", "chrom_start", "POS")); if (!is.na(s)) X$pos <- X[[s]] }
  if (!any(c("variant_id", "rsid") %in% nm)) { s <- pick(c("snp", "SNP")); if (!is.na(s)) X$variant_id <- X[[s]] }   # a dataset of the Data library has its names in the column snp
  X }
locus_p <- function(r) { p <- if ("p" %in% names(r)) suppressWarnings(as.numeric(r$p)) else NA_real_; if (!is.finite(p) && all(c("beta", "se") %in% names(r))) p <- 2 * stats::pnorm(-abs(as.numeric(r$beta) / as.numeric(r$se))); p[1] }
#' Where the variant is: its row of the dataset when that has chr and pos, else the instrument list's "chr:pos" (the Manhattan's source).
locus_where <- function(X, k, pos = NULL) {
  if (!is.null(X) && !is.na(k) && all(c("chr", "pos") %in% names(X))) { ch <- as.character(X$chr[k]); bp <- suppressWarnings(as.numeric(X$pos[k])); if (nzchar(ch) && is.finite(bp)) return(list(chr = sub("^chr", "", ch, ignore.case = TRUE), pos = bp, from = "dataset")) }
  s <- as.character(pos %||% ""); if (length(s) && grepl("^(chr)?[0-9XYxy]+:[0-9]+", s[1])) return(list(chr = sub("^chr", "", sub(":.*$", "", s[1]), ignore.case = TRUE), pos = as.numeric(sub("^[^:]*:([0-9]+).*$", "\\1", s[1])), from = "instruments"))
  NULL }
locus_msg <- function(n, id, cp) {
  if (n <= 1L) return(sprintf("The exposure dataset holds only its instruments (top hits), so there are no neighbouring variants within 500 kb of %s (chr %s:%s) to show. The locus view needs the complete GWAS of the exposure: download its complete summary statistics under Data, then open this view again.", id, cp$chr, format(cp$pos, big.mark = ",", scientific = FALSE)))
  sprintf("%d downloaded variants within 500 kb of %s.%s", n, id, if (n < 5) " The dataset holds only its top hits here, so the region looks sparse." else "") }
locus_data <- function(X, chr, pos, kb = 500, instruments = character(), kept = character()) {
  if (is.null(X) || !all(c("chr", "pos") %in% names(X))) return(NULL); p <- if ("p" %in% names(X)) X$p else 2 * stats::pnorm(-abs(X$beta / X$se))
  w <- .chr_num(X$chr) == .chr_num(chr) & abs(as.numeric(X$pos) - pos) <= kb * 1000 & is.finite(p); if (!any(w)) return(NULL)
  id <- as.character(X$variant_id %||% X$rsid %||% X$SNP %||% rep("", nrow(X)))[w]
  data.frame(id = id, pos = as.numeric(X$pos[w]), p = p[w], instrument = id %in% instruments, kept = id %in% kept, stringsAsFactors = FALSE) }
locus_fig <- function(d, chr, centre, build = "GRCh37", genes = list(), thr = 5e-8, title = "") {
  if (is.null(d) || !nrow(d)) return(NULL); W <- 470; H <- 200; L <- 40; R <- 10; T <- if (nzchar(title)) 24 else 10; B <- 34; f <- fig_new(W, H)
  if (nzchar(title)) f <- fig_text(f, L, 10, title, 9, bold = TRUE)
  xr <- range(c(d$pos, centre)); if (diff(xr) == 0) xr <- xr + c(-1, 1) * 5e4; gx <- function(bp) L + (bp - xr[1]) / diff(xr) * (W - L - R)
  lp <- -log10(pmax(d$p, 1e-300)); ymax <- max(c(lp, -log10(thr))) * 1.08; gy <- function(v) H - B - v / ymax * (H - B - T)
  f <- fig_line(f, c(L, L, W - R), c(T, H - B, H - B)); for (t in pretty(c(0, ymax), 4)) if (t <= ymax) { f <- fig_line(f, c(L - 3, L), c(gy(t), gy(t))); f <- fig_text(f, L - 5, gy(t), t, 6.5, adj = 1) }
  for (t in pretty(xr / 1e6, 5)) if (t * 1e6 >= xr[1] && t * 1e6 <= xr[2]) { f <- fig_line(f, c(gx(t * 1e6), gx(t * 1e6)), c(H - B, H - B + 3)); f <- fig_text(f, gx(t * 1e6), H - B + 10, t, 6.5, adj = 0.5) }
  f <- fig_text(f, (L + W - R) / 2, H - 8, sprintf("Chromosome %s position (Mb, %s)", chr, build), 7, adj = 0.5); f <- fig_text(f, 12, (T + H - B) / 2, "-log10 P (exposure)", 7, adj = 0.5, rot = 90)
  f <- fig_line(f, c(L, W - R), rep(gy(-log10(thr)), 2), col = "#9b2c2c", dash = TRUE)
  o <- d[!d$instrument, , drop = FALSE]; if (nrow(o)) f <- fig_pts(f, gx(o$pos), gy(-log10(pmax(o$p, 1e-300))), col = "#b0b0b0", r = 1.8)
  s <- d[d$instrument, , drop = FALSE]; if (nrow(s)) { f <- fig_pts(f, gx(s$pos), gy(-log10(pmax(s$p, 1e-300))), col = ifelse(s$kept, "#2b6cb0", "#a0a0a0"), shape = "square", r = 3, fill = s$kept)
    # Round 134 (A-147): a label stays inside the figure and off the other labels and markers; one that had to move is tied to its marker by a line
    mx <- gx(s$pos); my <- gy(-log10(pmax(s$p, 1e-300))); lab <- vapply(s$id, function(z) paste0(z, if (nzchar(genes[[z]]$gene %||% "")) paste0(" (", genes[[z]]$gene, ")") else ""), ""); lw <- 3.3 * nchar(lab); bx <- NULL
    ox <- gx(o$pos); oy <- gy(-log10(pmax(o$p, 1e-300))); hit <- function(a, b) a[1] < b[2] && a[2] > b[1] && a[3] < b[4] && a[4] > b[3]
    for (j in order(my)) { best <- NULL
      for (dy in c(-8, 10, -16, 18, -24, 26, -32, 34, -40, 42, -48, 50)) for (dx in c(0, 0.6, -0.6) * lw[j]) { xc <- min(max(mx[j] + dx, L + 2 + lw[j] / 2), W - 3 - lw[j] / 2); yc <- my[j] + dy; if (yc < T || yc > H - B - 4) next
        q <- c(xc - lw[j] / 2, xc + lw[j] / 2, yc - 3.5, yc + 3.5); if (any(vapply(bx, function(z) hit(q, z), TRUE)) || any(mx + 3 > q[1] & mx - 3 < q[2] & my + 3 > q[3] & my - 3 < q[4])) next
        cost <- abs(dy) / 8 + (dx != 0) + 0.7 * sum(ox > q[1] & ox < q[2] & oy > q[3] & oy < q[4]); if (is.null(best) || cost < best$cost) best <- list(cost = cost, x = xc, y = yc, q = q, far = abs(dy) > 10 || abs(xc - mx[j]) > lw[j] / 2) }
      if (is.null(best)) next
      bx <- c(bx, list(best$q)); if (best$far) f <- fig_line(f, c(mx[j], best$x), c(my[j] + 3 * sign(best$y - my[j]), best$y - 4 * sign(best$y - my[j])), col = "#8a8a8a", lwd = 0.5)
      f <- fig_text(f, best$x, best$y, lab[j], 6, adj = 0.5) } }
  f }

#' Round 119 (I-158): did any pair have palindromic variants without an allele frequency (dropped, or kept as forward strand)?
.af_num <- function(x) { v <- suppressWarnings(as.numeric(unlist(x %||% NA))[1]); if (length(v) && is.finite(v)) v else NA_real_ }   # Round 122 (I-476): a missing frequency is an empty cell, not the text "NA"
pal_nopanel <- function(ctxs) any(vapply(ctxs, function(cx) { L <- cx$ledger %||% list(); as.integer(L$pal_nofreq_all %||% 0L) + as.integer(L$pal_no_eaf_x %||% 0L) + as.integer(L$pal_no_eaf_y %||% 0L) > 0L }, TRUE))

# ---- Round 119 (I-139): reviewer self-check at step 7, by fixed rules (no AI). Each check has a status, the numbers, and a plain sentence
# the user can adapt in a reply to reviewers. OK = nothing a reviewer would flag; REVIEW = expect a question; NOT RUN = the check was not
# done; NOT APPLICABLE. The sentences state the numbers and what was done; they never claim causality.
.rv_n <- function(x, d = 3) if (is.finite(suppressWarnings(as.numeric(x)))) trimws(formatC(as.numeric(x), digits = d, format = "g")) else "NA"
.rv_m <- function(m) vapply(as.character(m), function(z) if (z %in% names(.short)) as.character(.short[[z]]) else z, "", USE.NAMES = FALSE)   # Round 122 (I-465): method names, not codes
.rv_row <- function(check, pair, status, numbers, sentence) data.frame(check = check, pair = pair, status = status, numbers = numbers, reply = sentence, stringsAsFactors = FALSE)
#' Round 122 (I-468): the proxies among the variants the analysis used (a proxy lost at harmonisation is not counted).
#' Round 134 (A-248): instruments in the MHC region (chromosome 6, 28.5 to 33.5 Mb, in GRCh37 and GRCh38) and on chromosome X; NULL when no position is known.
MHC_TXT <- "The MHC region (chromosome 6, 28.5 to 33.5 Mb) has long-range linkage disequilibrium and is associated with many traits, so instruments there are more likely to be correlated or pleiotropic; compare the estimate without them."
CHRX_TXT <- "On chromosome X the effect per allele depends on how the genotypes of men were coded; make sure that both GWAS used the same coding."
special_regions <- function(cx) { id <- as.character(cx$kept$id %||% character()); cp <- as.character(unlist(cx$ledger$pos)[id]); if (!length(cp)) return(NULL); ch <- .chr_num(sub(":.*$", "", cp)); bp <- suppressWarnings(as.numeric(sub("^.*:", "", cp)))
  if (!any(is.finite(ch))) return(NULL); m <- id[which(ch %in% 6 & bp >= 28.5e6 & bp <= 33.5e6)]; x <- id[which(ch %in% 23)]; f <- function(v) paste0(paste(utils::head(v, 10L), collapse = ", "), if (length(v) > 10L) ", and others" else "")
  list(nums = sprintf("%d in the MHC region, %d on chromosome X", length(m), length(x)), text = c(if (length(m)) sprintf("%d instrument%s in the MHC region (%s). %s", length(m), if (length(m) == 1L) " lies" else "s lie", f(m), MHC_TXT), if (length(x)) sprintf("%d instrument%s on chromosome X (%s). %s", length(x), if (length(x) == 1L) " lies" else "s lie", f(x), CHRX_TXT))) }
.px_used <- function(cx) { z <- cx$ledger$proxies %||% list(); if (!length(z)) return(as.integer(cx$ledger$by_proxy %||% 0L)); id <- vapply(z, function(x) as.character((if (is.list(x)) x$id) %||% "")[1], ""); if (is.null(cx$kept$id) || !all(nzchar(id))) length(z) else sum(id %in% cx$kept$id) }
reviewer_checks <- function(ctxs, txt = list(), vsum = NULL, power = NULL, correction = "none", tests = NULL) {
  uni <- Filter(function(cx) !isTRUE(cx$p$mv), ctxs); rows <- list(); add <- function(...) rows[[length(rows) + 1L]] <<- .rv_row(...)
  for (cx in Filter(function(cx) isTRUE(cx$p$mv), ctxs)) add("Multivariable pairs", sprintf("%s -> %s", paste(unlist(cx$p$exNames %||% cx$p$ex), collapse = " + "), cx$p$outName %||% cx$p$out), "NOT APPLICABLE", "multivariable MR",
      "The per-pair checks here are for single-exposure pairs; for the multivariable analysis, the conditional F statistics, the heterogeneity tests and the other checks are in the Diagnostics sheet of the workbook.")
  for (cx in Filter(function(cx) isTRUE(cx$p$mv), ctxs)) { pm <- sprintf("%s -> %s", paste(unlist(cx$p$exNames %||% cx$p$ex), collapse = " + "), cx$p$outName %||% cx$p$out); ag <- mv_agree(cx$ce)   # Round 134 (A-240)
    if (is.null(ag)) { iv <- cx$ce$method == "mvivw" & is.finite(cx$ce$ci_lower) & is.finite(cx$ce$ci_upper)
      if (any(iv)) add("Agreement between methods", pm, "NOT APPLICABLE", "only MVMR-IVW", "Only MVMR-IVW gave an interval, so agreement between methods cannot be judged.") else add("Agreement between methods", pm, "NOT APPLICABLE", "no interval of MVMR-IVW", "The other methods are compared with MVMR-IVW, which was not run or gave no interval.") } else
      add("Agreement between methods", pm, if (length(ag$text)) "REVIEW" else "OK", ag$nums, if (length(ag$text)) paste(ag$text, collapse = " ") else "For every exposure, the other multivariable methods agree with MVMR-IVW on whether there is a clear direct effect and on its direction.") }
  both <- any(vapply(uni, function(cx) isTRUE(cx$p$rev), TRUE)) && !all(vapply(uni, function(cx) isTRUE(cx$p$rev), TRUE))
  for (cx in uni) { pr <- sprintf("%s -> %s", cx$p$exName %||% cx$p$ex, cx$p$outName %||% cx$p$out); k <- nrow(cx$kept %||% data.frame()); est <- cx$est %||% data.frame()
    run <- function(m) m %in% (cx$methods %||% character())
    nw <- as.integer(cx$n_weak %||% 0L)
    add("Instrument strength (F statistic)", pr, if (nw > 0) "REVIEW" else "OK", sprintf("mean F %s, minimum F %s, %d of %d below 10", .rv_n(cx$mean_f), .rv_n(cx$min_f), nw, k),
        if (nw > 0) sprintf("%d of the %d instruments had an F statistic below 10 (mean F %s); weak instruments bias two-sample MR towards the null when the samples do not overlap%s.", nw, k, .rv_n(cx$mean_f), if (any(c("raps", "divw", "pivw", "grapple", "clr") %in% (cx$methods %||% character()))) "; methods less sensitive to weak instruments were also run" else "")
        else sprintf("All %d instruments had an F statistic of at least 10 (mean %s, minimum %s), so weak-instrument bias is expected to be small if the F statistics are not inflated: variants selected in the same GWAS that gives their effects have F statistics that are too high (winner's curse).", k, .rv_n(cx$mean_f), .rv_n(cx$min_f)))
    add("Number of instruments", pr, if (k < 10) "REVIEW" else "OK", sprintf(if (k == 1) "%d instrument" else "%d instruments", k),
        if (k < 10) sprintf(if (k == 1) "The analysis used %d instrument; with fewer than 10, pleiotropy-robust methods have low power and their estimates are imprecise, which should be stated as a limitation." else "The analysis used %d instruments; with fewer than 10, pleiotropy-robust methods have low power and their estimates are imprecise, which should be stated as a limitation.", k) else sprintf("The analysis used %d independent instruments.", k))
    q <- Filter(function(d) identical(d$method, "ivw_mre") && identical(d$name, "cochran_q"), cx$pay$diagnostics %||% list())
    qp <- if (length(q)) suppressWarnings(as.numeric(q[[1]]$p %||% NA)) else NA_real_
    if (length(q) && is.finite(qp)) { add("Heterogeneity (Cochran's Q)", pr, if (isTRUE(qp < 0.05)) "REVIEW" else "OK", sprintf("Q = %s, P = %s", .rv_n(q[[1]]$value), .rv_n(qp)),
        if (isTRUE(qp < 0.05)) sprintf("Cochran's Q showed heterogeneity among the variant estimates (Q = %s, P = %s); the IVW estimate uses a %s%s.", .rv_n(q[[1]]$value), .rv_n(qp), if (identical(as.character(unlist(cx$settings$ivw_model %||% "mre_floor"))[1], "fixed")) "fixed-effect model, so its confidence interval does not allow for this heterogeneity" else "multiplicative random-effects model", { nr <- length(setdiff(cx$methods %||% character(), NOT_ROBUST_KEYS)); if (nr > 1L) ", and pleiotropy-robust methods are reported alongside it" else if (nr) ", and a pleiotropy-robust method is reported alongside it" else "" })
        else sprintf("Cochran's Q did not reach P < 0.05 (Q = %s, P = %s), so more heterogeneity than chance allows was not shown.", .rv_n(q[[1]]$value), .rv_n(qp))) }
    else add("Heterogeneity (Cochran's Q)", pr, "NOT RUN", if (length(q)) "Q without a P value" else "IVW not run", if (length(q)) "Cochran's Q has no P value in the saved results; rerun the pair to compute it." else "Cochran's Q was not computed because the IVW method was not run.")
    ei <- est[which(est$method %in% "egger" & (est$estimand %||% "") %in% "pleiotropy_intercept"), , drop = FALSE]; ei <- ei[is.finite(suppressWarnings(as.numeric(ei$p))), , drop = FALSE]   # Round 136 (A-561)
    if (nrow(ei)) { ip <- suppressWarnings(as.numeric(ei$p[1])); add("Directional pleiotropy (MR-Egger intercept)", pr, if (isTRUE(ip < 0.05)) "REVIEW" else "OK", sprintf("intercept %s (SE %s), P = %s", .rv_n(ei$estimate[1]), .rv_n(ei$se[1]), .rv_n(ip)),
        if (isTRUE(ip < 0.05)) sprintf("The MR-Egger intercept differed from zero (%s, SE %s, P = %s), suggesting directional pleiotropy; the MR-Egger slope, which allows for it, is reported.", .rv_n(ei$estimate[1]), .rv_n(ei$se[1]), .rv_n(ip))
        else sprintf("The MR-Egger intercept gave no evidence of directional pleiotropy (%s, SE %s, P = %s).", .rv_n(ei$estimate[1]), .rv_n(ei$se[1]), .rv_n(ip)))
      ig <- simex_i2gx(cx); add("I2GX for MR-Egger", pr, if (isTRUE(ig < 0.9)) "REVIEW" else if (is.finite(ig)) "OK" else "NOT RUN", sprintf("I2GX = %s", .rv_n(ig)),
        if (isTRUE(ig < 0.9)) sprintf("I2GX was %s (below 0.9), so the MR-Egger estimate may be diluted by measurement error in the instrument associations%s.", .rv_n(ig), if (run("egger_simex")) "; the SIMEX-corrected MR-Egger estimate is reported" else "; MR-Egger should be interpreted with caution"
        ) else if (is.finite(ig)) sprintf("I2GX was %s, so dilution of the MR-Egger estimate by measurement error is expected to be small.", .rv_n(ig)) else "I2GX could not be computed.") }
    else add("Directional pleiotropy (MR-Egger intercept)", pr, "NOT RUN", if (run("egger")) "MR-Egger gave no intercept" else "MR-Egger not run", if (run("egger")) "MR-Egger gave no intercept for these variants, so directional pleiotropy could not be tested with it." else "MR-Egger was not run, so its intercept test of directional pleiotropy is not available.")
    sf <- steiger_facts(cx)
    add("Direction of effect (Steiger)", pr, if (is.null(sf) && both) "NOT APPLICABLE" else if (is.null(sf)) "NOT RUN" else if (steiger_state(sf) == "supported") "OK" else "REVIEW", if (is.null(sf)) "Steiger test not run" else sprintf("R2 exposure %s, R2 outcome %s, P = %s", .rv_n(sf$r2x), .rv_n(sf$r2y), .rv_n(sf$p)),
        if (is.null(sf) && both) "The Steiger directionality test was not run; the direction was examined by the analysis in the other direction." else if (is.null(sf)) "The Steiger directionality test was not run." else if (steiger_state(sf) == "failed") sprintf("The Steiger test could not be done: %s. The direction of the effect was not tested, so reverse causation cannot be excluded.", steiger_why_failed(sf)) else if (steiger_state(sf) == "unclear") sprintf("The Steiger test was unclear: the variance explained in the exposure (%s) and in the outcome (%s) could not be told apart (P = %s); reverse causation cannot be excluded.", .rv_n(sf$r2x), .rv_n(sf$r2y), .rv_n(sf$p)) else if (isTRUE(sf$ok)) sprintf("The Steiger test supported the assumed direction (variance explained in the exposure %s, in the outcome %s, P = %s).", .rv_n(sf$r2x), .rv_n(sf$r2y), .rv_n(sf$p))
        else sprintf("The Steiger test spoke against the assumed direction (variance explained in the exposure %s, in the outcome %s, P = %s); reverse causation cannot be excluded.", .rv_n(sf$r2x), .rv_n(sf$r2y), .rv_n(sf$p)))
    ce <- est[which((est$estimand %||% "") %in% "causal_effect" & is.finite(suppressWarnings(as.numeric(est$estimate)))), , drop = FALSE]
    rp <- .ivw_repeats(ce); rpt <- if (any(rp)) sprintf(" (%s repeat%s the IVW estimate and %s not counted)", .plain_and(.rv_m(ce$method[rp])), if (sum(rp) == 1L) "s" else "", if (sum(rp) == 1L) "is" else "are") else ""; ce <- ce[!rp, , drop = FALSE]
    if (nrow(ce) > 1) { sg <- sign(as.numeric(ce$estimate)); dis <- length(unique(sg[sg != 0])) > 1; nums <- paste(sprintf("%s %s", .rv_m(ce$method), vapply(ce$estimate, .rv_n, "")), collapse = "; "); nums <- paste0(nums, rpt)
      # Round 122 (I-465): with an IVW interval that includes no effect the question is the conclusion, not the sign (as in the Results text)
      inc <- suppressWarnings(as.numeric(ce$ci_lower) <= 0 & as.numeric(ce$ci_upper) >= 0); nul <- isTRUE(inc[ce$method %in% "ivw_mre"][1]); ok <- if (nul) all(inc %in% TRUE | is.na(inc)) else !dis
      # Round 134 (A-083): the same direction is not agreement when the intervals of two methods lie apart (a causal OR of 2 and one of 36,000)
      lo <- suppressWarnings(as.numeric(ce$ci_lower)); hi <- suppressWarnings(as.numeric(ce$ci_upper)); lo[!is.finite(lo)] <- NA; hi[!is.finite(hi)] <- NA
      far <- if (any(!is.na(lo)) && any(!is.na(hi)) && max(lo, na.rm = TRUE) > min(hi, na.rm = TRUE)) .rv_m(ce$method[c(which.min(hi), which.max(lo))]) else character(); if (length(far)) ok <- FALSE
      vi <- suppressWarnings(as.numeric(ce$estimate[ce$method %in% "ivw_mre"][1])); non <- if (!nul && is.finite(vi)) which(inc %in% TRUE & (vi < lo | vi > hi)) else integer(); if (length(non)) ok <- FALSE   # Round 134 (A-225): no effect, and not the IVW estimate either
      add("Agreement between methods", pr, if (ok) "OK" else "REVIEW", nums,
          if (nul && ok) sprintf("The confidence intervals of all %d methods include no effect, as that of IVW does.", nrow(ce)) else if (nul) sprintf("The IVW interval includes no effect but that of %s does not; all methods are reported, and the result should be interpreted with caution.", .plain_and(.rv_m(ce$method[inc %in% FALSE])))
          else if (dis) sprintf("The methods did not agree in direction (%s); all of them are reported, and the result should be interpreted with caution.", gsub("; ", ", ", nums, fixed = TRUE))
          else if (length(far)) sprintf("The %d methods agreed in direction but not in size: the confidence intervals of %s and %s do not overlap; all of them are reported, and the result should be interpreted with caution.", nrow(ce), far[1], far[2])
          else if (length(non)) sprintf("The %d methods agreed in direction, but the confidence interval%s of %s include%s no effect and not the IVW estimate; the result should be interpreted with caution.", nrow(ce), if (length(non) == 1L) "" else "s", .plain_and(.rv_m(ce$method[non])), if (length(non) == 1L) "s" else "")
          else if (any(inc %in% TRUE)) sprintf("The %d methods agreed in direction; the confidence interval%s of %s include%s no effect.", nrow(ce), if (sum(inc %in% TRUE) == 1L) "" else "s", .plain_and(.rv_m(ce$method[inc %in% TRUE])), if (sum(inc %in% TRUE) == 1L) "s" else "")
          else sprintf("The %d methods agreed in direction%s.", nrow(ce), rpt)) }
    else add("Agreement between methods", pr, "NOT APPLICABLE", paste0("one method", rpt), if (nzchar(rpt)) sprintf("Only one distinct estimate is available%s, so agreement between methods cannot be judged.", rpt) else "Only one method was run, so agreement between methods cannot be judged.")
    no <- length(unlist(cx$outl$chosen_row$ids)); oa <- length(cx$outl %||% list()) > 0
    det <- intersect(c("presso", "radial", "radegger", "cook", "studres"), cx$methods %||% character()); fid <- unique(unlist(lapply(Filter(function(d) isTRUE(d$method %in% det) && grepl("_outliers$", d$name %||% ""), cx$pay$diagnostics %||% list()), function(d) { n <- d$note %||% ""; if (is.na(n) || !nzchar(n)) character() else strsplit(n, ";")[[1]] })))
    # Round 122 (I-466): the detectors run with the analysis count as an outlier analysis
    if (!no && !oa && length(det)) add("Outliers removed", pr, if (length(fid)) "REVIEW" else "OK", sprintf("none removed; %d flagged by %s", length(fid), .plain_and(.rv_m(det))),
        if (length(fid)) sprintf("%s flagged %d variant%s (%s); none was removed from the main analysis, and the estimate without the flagged variants can be added from the Results step as a sensitivity analysis.", .plain_and(.rv_m(det)), length(fid), if (length(fid) == 1L) "" else "s", paste0(paste(utils::head(fid, 10), collapse = ", "), if (length(fid) > 10L) sprintf(" and %d more", length(fid) - 10L) else "")) else sprintf("%s flagged no variant.", .plain_and(.rv_m(det)))) else
    add("Outliers removed", pr, if (no) "REVIEW" else if (oa) "OK" else "NOT RUN", if (no) sprintf("%d variant(s) in the chosen outlier set", no) else if (oa) "outlier analysis run, no set chosen" else "no outlier analysis run",
        if (!no && !oa) "No outlier analysis was run; one can be run from the Results step (for example MR-PRESSO or radial MR)." else if (no) sprintf("An outlier analysis flagged %d variant(s); the main estimate uses all instruments, and the estimate without the flagged variants is reported as a sensitivity analysis.", no) else "An outlier analysis was run and no set of variants was chosen to set aside.")
    sp <- special_regions(cx); if (!is.null(sp)) add("Instruments in special regions", pr, if (length(sp$text)) "REVIEW" else "OK", sp$nums, if (length(sp$text)) paste(sp$text, collapse = " ") else "No instrument lies in the MHC region or on chromosome X.")   # Round 134 (A-248)
    np <- .px_used(cx); add("Proxies used", pr, if (np) "REVIEW" else "OK", sprintf("%d outcome proxies", np),
        if (np) sprintf(if (np == 1) "%d instrument was not in the outcome GWAS and was replaced by a proxy in LD (see the Proxies sheet); the estimate without it can be compared by rerunning the pair without proxies." else "%d instruments were not in the outcome GWAS and were replaced by proxies in LD (see the Proxies sheet); the estimate without them can be compared by rerunning the pair without proxies.", np) else "No proxies were used for the outcome.")
    pt <- pal_summary(cx$ledger$pal_table %||% list()); add("Palindromic variants", pr, if (length(cx$ledger$pal_table %||% list())) "REVIEW" else "OK", sub("[.]$", "", pt),
        if (length(cx$ledger$pal_table %||% list())) paste0(sub("[.]?$", ".", pt), " How each was handled is listed in the Palindromic variants sheet", if (length(cx$harm_sens %||% list())) "; the estimates under the other handling choices are reported." else "; the estimates under other handling choices can be compared at the Results step.") else "No palindromic (A/T or C/G) variant was among the instruments.")
    ov <- cx$overlap$answer %||% ""; uk <- .ukb_both(cx); if (isTRUE(cx$simulated)) add("Sample overlap", pr, "NOT APPLICABLE", "simulated data", "The simulated exposure and outcome were generated independently, so their samples do not overlap.") else add("Sample overlap", pr, if (uk || ov %in% c("some", "unknown") || !nzchar(ov)) "REVIEW" else "OK", if (nzchar(ov)) paste("answer:", ov) else "not stated",
        if (ov %in% c("no", "none")) paste0("The analyst stated that the exposure and outcome GWAS do not share participants; MR Studio did not verify it.", if (uk) " Both datasets include UK Biobank, which conflicts with that statement." else "") else if (identical(ov, "some")) "The exposure and outcome GWAS share some participants; with overlap, weak-instrument bias moves towards the observational estimate, so strong instruments matter (see the instrument strength row)." else "Whether the exposure and outcome GWAS share participants was not stated; this should be checked in the source papers.") }
  anc <- if (is.data.frame(vsum) && nrow(vsum) && "code" %in% names(vsum)) vsum[vsum$code %in% "G28", , drop = FALSE] else data.frame()
  pmg <- Filter(Negate(is.null), lapply(ctxs, function(cx) tryCatch({ f <- pop_facts(cx); if (!is.null(f) && !identical(f$grade, "same")) sprintf("%s -> %s: %s%s", cx$p$exName %||% "", cx$p$outName %||% "", f$grade, if (is.finite(f$fst %||% NA)) sprintf(" (Fst %s)", .rv_n(f$fst)) else "") }, error = function(e) NULL)))
  pmg <- Filter(function(z) length(z) == 1L && nzchar(z), pmg); pmd <- vapply(pmg, function(z) grepl(": (continent|population)", z), TRUE)
  sim <- length(ctxs) && all(vapply(ctxs, function(cx) isTRUE(cx$simulated), TRUE))
  if (sim && !nrow(anc)) add("Ancestry of the datasets", "study", "NOT APPLICABLE", "simulated data", "The datasets are simulated, so there is no population to compare.") else
  add("Ancestry of the datasets", "study", if (nrow(anc) || any(pmd)) "REVIEW" else if (length(pmg)) "NOT RUN" else "OK", paste(c(if (nrow(anc)) unique(anc$found), unlist(pmg)), collapse = "; ") %||% "", 
      if (nrow(anc) || any(pmd)) sprintf("The exposure and outcome samples %s in population or ancestry, which can attenuate two-sample MR estimates; this should be stated as a limitation (see the population match in the report).", if (nrow(anc) || any(grepl(": continent", unlist(pmg)))) "differ" else "may differ") else if (length(pmg)) "Whether the exposure and outcome samples come from the same population could not be established from the dataset records; this should be checked in the source papers." else "The exposure and outcome samples come from the same population.")
  md <- Filter(Negate(is.null), lapply(ctxs, function(cx) cx$p$med)); nm <- length(unique(unlist(lapply(md, function(m) m$ms))))   # Round 134 (A-067)
  nt <- as.integer(tests %||% length(ctxs)); if (is.null(tests) && length(md) && length(md) == length(ctxs)) add("Multiple testing", "study", if (nm > 1L) "REVIEW" else "NOT APPLICABLE", sprintf("one mediation analysis, %d mediator%s, correction: none", nm, if (nm == 1L) "" else "s"),
      paste0(sprintf("The %d analyses are the steps of one mediation analysis, not separate tests.", length(ctxs)), if (nm > 1L) sprintf(" The indirect effects through the %d mediators were not corrected for multiple testing; this should be stated, with the Bonferroni threshold (P < %s).", nm, .rv_n(0.05 / nm)) else "")) else
    add("Multiple testing", "study", if (nt < 2) "NOT APPLICABLE" else if (!identical(correction, "none")) "OK" else "REVIEW", sprintf("%d test%s, correction: %s", nt, if (nt == 1L) "" else "s", correction),
      if (nt < 2) "The study tested one exposure-outcome pair." else if (!identical(correction, "none")) sprintf("With %d tests, the P values were corrected for multiple testing (%s).", nt, correction) else sprintf("%d tests were run without a correction for multiple testing; this should be stated, with the Bonferroni threshold (P < %s).", nt, .rv_n(0.05 / nt)))
  add("Power calculation", "study", if (is.null(power$text)) "NOT RUN" else "OK", if (is.null(power$text)) "not calculated" else "calculated", if (is.null(power$text)) "No power calculation was done; a calculation (for example with mRnd) would show which effect sizes the study could detect." else power$text)
  out <- do.call(rbind, rows); out[order(match(out$status, c("REVIEW", "NOT RUN", "OK", "NOT APPLICABLE"))), , drop = FALSE] }
#' The self-check of a study for the Publish step, as in the package.
reviewer_study <- function(h) {
  pairs <- Filter(function(p) !is.null(p$folder), ui_state_get(h$con, "pairs") %||% list()); if (!length(pairs)) stop("Run the analysis first: the self-check reads the results of every pair.", call. = FALSE)
  ctxs <- lapply(pairs, function(p) if (isTRUE(p$mv)) mv_context(h, p) else pair_context(h, p)); mtd <- tryCatch(mt_table(ctxs), error = function(e) NULL); ann <- annot_get(h)
  reviewer_checks(ctxs, list(), tryCatch(study_validate(h), error = function(e) NULL), .power_now(h, pairs),
                  if (!is.null(mtd) && nrow(mtd) > 1) (if (!identical(ann$mt$bh, FALSE)) "Bonferroni and Benjamini-Hochberg" else "Bonferroni") else "none", tests = if (!is.null(mtd) && nrow(mtd)) nrow(mtd)) }

# ---- Round 119 (I-147): robustness grid (multiverse analysis). The same pair rerun over a chosen set of instrument-selection choices,
# each combination as its own pair folder with its own scripts (05_grid/<pair>/03_pairs), sequential, cached by the run fingerprint and
# resumable. The main analysis stays the one the user chose; the grid is reported as a sensitivity analysis (specification curve).
GRID_DIMS <- list(pthr = "P threshold", clump_r2 = "Clumping r2", clump_kb = "Clumping window (kb)", fmin = "F filter", proxies = "Outcome proxies", pal = "Palindromic action", outliers = "Outlier removal")
GRID_VALUES <- list(pthr = c("5e-10", "5e-08", "5e-06"), clump_r2 = c("0.001", "0.01"), clump_kb = c("10000", "1000"), fmin = c("0", "10"), proxies = c("on", "off"), pal = c("1", "2", "3"), outliers = c("off", "on"))
GRID_MAX <- 96L
.grid_num <- function(x) { x <- as.numeric(x); format(x, scientific = x > 0 && x < 1e-3, trim = TRUE) }
grid_dir <- function(h, p) file.path(h$dir, "05_grid", sub("^(P[0-9]+)_.*", "\\1", p$folder %||% "P00"))
.grid_file <- function(h, p) file.path(grid_dir(h, p), "grid.json")
#' The main analysis the grid started from (its IVW data and settings): when it changes, the saved combinations no longer apply.
# Round 119 (I-397): a pair saved before keeps its basis (the CSV's hash); a newer pair uses the hash of its ivw_mre sheet
grid_basis <- function(h, p) { pd <- file.path(h$dir, "03_pairs", p$folder %||% ""); f <- file.path(pd, "01_data", "analysis_data_ivw_mre.csv"); st <- tryCatch(pair_context(h, p)$settings, error = function(e) NULL)
  b <- if (file.exists(f)) digest::digest(file = f, algo = "md5") else { d <- tryCatch(read_analysis_data(pd, "ivw_mre"), error = function(e) NULL); if (is.null(d)) "" else digest::digest(d, algo = "md5") }
  digest::digest(list(b, st, p$ex, p$out), algo = "md5") }
grid_read <- function(h, p, check = TRUE) { f <- .grid_file(h, p); g <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) else list()
  if (check && length(g$results) && !identical(g$basis, grid_basis(h, p))) { g$results <- list(); g$stale <- TRUE }
  g }
.grid_save <- function(h, p, g) { dir.create(grid_dir(h, p), recursive = TRUE, showWarnings = FALSE); f <- .grid_file(h, p); tmp <- paste0(f, ".tmp"); writeLines(jsonlite::toJSON(g, auto_unbox = TRUE, null = "null", digits = NA, pretty = TRUE), tmp); file.rename(tmp, f) }
.grid_outliers <- function(h, p) { o <- outliers_now(h, p$folder); if (!length(o)) return(character())
  o <- o[[1]]; ch <- Filter(function(x) identical(x$set, o$chosen), o$scenarios %||% list()); if (length(ch)) as.character(unlist(ch[[1]]$ids)) else character() }

#' What can be varied for one pair, the value of the main analysis for each choice, and why a choice is fixed.
grid_options <- function(h, p) {
  if (isTRUE(p$mv) || !is.null(p$med)) stop("The robustness grid is for single-exposure pairs; a multivariable model or a mediation step keeps its own instruments.", call. = FALSE)
  if (is.null(p$folder)) stop("Run the pair first: the grid starts from its main analysis.", call. = FALSE)
  cx <- pair_context(h, p); st <- cx$settings %||% list(); led <- cx$ledger   # the saved pair: its harmonisation action and proxies, as the main analysis ran
  if (is.null(led) && !isTRUE(cx$simulated)) led <- tryCatch(pair_input(p$ex, p$out, cx$pthr %||% 5e-8)$ledger, error = function(e) NULL)
  sim <- isTRUE(cx$simulated) || !startsWith(as.character(p$ex), "lib:")
  rec <- if (!sim) tryCatch(library_dataset(sub("^lib:", "", p$ex))$recipe, error = function(e) NULL) else NULL
  clump <- !sim && identical(rec$facts$independent, "clump"); t0 <- as.numeric(cx$pthr %||% 5e-8)
  num <- function(v, d) { v <- suppressWarnings(as.numeric(v %||% d)); if (length(v) == 1L && is.finite(v)) v else d }
  main <- list(pthr = .grid_num(t0), clump_r2 = .grid_num(num(rec$facts$clump_r2, 0.001)), clump_kb = .grid_num(num(rec$facts$clump_kb, 10000)), fmin = .grid_num(num(st$min_f, 0)),
               proxies = "on", pal = as.character(led$harmonise_action %||% "2"), outliers = "off")
  out_ids <- .grid_outliers(h, p); npx <- length(led$proxies %||% list())
  why <- list(
    pthr = if (sim) "simulated traits have fixed instruments" else if (!clump && t0 >= 1) "the instruments are a given list of variants with no P threshold; a stricter one is offered" else if (!clump) sprintf("the dataset holds only its instruments (P < %s); a looser threshold needs the full GWAS, and a stricter one is offered", .grid_num(t0)) else "",
    clump_r2 = if (clump) "" else "the instruments were made independent by their source, so clumping is not repeated here",
    clump_kb = if (clump) "" else "the instruments were made independent by their source, so clumping is not repeated here",
    fmin = "", proxies = if (npx) "" else "no outcome proxy was used",
    pal = if (sim) "simulated traits are already aligned" else "", outliers = if (length(out_ids)) "" else "no outlier set was chosen at the Results step")
  vals <- lapply(stats::setNames(names(GRID_DIMS), names(GRID_DIMS)), function(k) { v <- unique(c(main[[k]], GRID_VALUES[[k]]))
    if (identical(k, "pthr")) { v <- unique(c(main$pthr, GRID_VALUES$pthr)); if (sim) v <- main$pthr else if (!clump) v <- v[as.numeric(v) <= t0 * (1 + 1e-9)] }
    if (nzchar(why[[k]]) && !identical(k, "pthr")) v <- main[[k]]
    v })
  list(dims = GRID_DIMS, main = main, values = vals, why = why, outliers = out_ids, simulated = sim, clump = clump, n_proxies = npx, custom_pthr = clump) }

#' All combinations of the chosen values (sel: list of character vectors per choice; a choice left out keeps the main value).
grid_combos <- function(opt, sel = list()) {
  v <- lapply(names(GRID_DIMS), function(k) { s <- as.character(unlist(sel[[k]] %||% opt$main[[k]]))
    if (identical(k, "pthr")) { x <- suppressWarnings(as.numeric(s)); x <- x[is.finite(x) & x > 0 & (x < 1 | vapply(x, .grid_num, "") %in% opt$main$pthr)]; s <- unique(vapply(x, .grid_num, ""))   # a typed threshold only where the pair is clumped on this computer
      if (!isTRUE(opt$custom_pthr)) s <- intersect(s, opt$values$pthr) } else s <- intersect(s, opt$values[[k]])
    if (!length(s)) opt$main[[k]] else s })
  names(v) <- names(GRID_DIMS); g <- expand.grid(v, stringsAsFactors = FALSE)
  g$key <- apply(g[, names(GRID_DIMS), drop = FALSE], 1, function(r) paste(paste0(names(GRID_DIMS), "=", r), collapse = ";"))
  g$main <- apply(g[, names(GRID_DIMS), drop = FALSE], 1, function(r) all(r == unlist(opt$main[names(GRID_DIMS)])))
  g$code <- substr(vapply(g$key, function(k) digest::digest(k, algo = "md5", serialize = FALSE), ""), 1, 6); g }

#' Round 146 (A-759): every combination was run as pair 1 of the grid, and a saved pair keeps its folder, so all combinations wrote into the folder
#' of the first one; only the scripts and data of the last were left. Each combination has its own number now: the one it had, or the next free one.
.grid_idx <- function(h, p, row) { d <- grid_dir(h, p); have <- studio_pair_folders(d); res <- grid_read(h, p, check = FALSE)$results %||% list(); num <- function(f) as.integer(sub("^P([0-9]+)_.*", "\\1", f))
  old <- as.character(res[[row$key]]$folder %||% ""); if (length(old) == 1L && old %in% have && row$key %in% .grid_done(res)) return(num(old))
  hit <- grep(paste0("-g", row$code, "(-|_|$)"), have, value = TRUE); if (length(hit)) return(num(hit[1])); max(c(0L, num(have))) + 1L }
#' The finished combinations. Those of an older grid that share one folder keep their numbers on the screen, but count as still to run, so that each gets its own files.
.grid_done <- function(res) { f <- vapply(res, function(x) as.character(x$folder %||% "")[1], ""); names(res)[!nzchar(f) | !(f %in% f[duplicated(f)])] }

#' Expected seconds: one input per distinct threshold, clumping and palindromic choice, one IVW run per combination; times measured
#' in earlier grid runs of the study replace the starting guesses.
grid_estimate <- function(h, p, g, opt) { done <- grid_read(h, p)$results %||% list(); left <- g[!g$key %in% .grid_done(done), , drop = FALSE]
  tm <- grid_read(h, p)$times %||% list(); t_in <- as.numeric(tm$input %||% if (opt$simulated) 0.5 else 4); t_run <- as.numeric(tm$run %||% 2); t_cl <- as.numeric(tm$clump %||% 30)
  ni <- nrow(unique(left[, c("pthr", "clump_r2", "clump_kb", "pal"), drop = FALSE])); ncl <- if (opt$clump) nrow(unique(left[, c("pthr", "clump_r2", "clump_kb"), drop = FALSE])) else 0L
  list(n = nrow(g), left = nrow(left), secs = round(ni * t_in + ncl * t_cl + nrow(left) * t_run)) }

#' One combination: its input (cached per threshold, clumping and palindromic choice within a grid run), the variants it leaves out,
#' and an IVW run (multiplicative random effects, as the main analysis) in its own folder.
grid_run_one <- function(h, p, row, opt, cache = new.env()) {
  ik <- paste(row$pthr, row$clump_r2, row$clump_kb, row$pal, sep = "|"); t0 <- Sys.time(); clumped <- FALSE
  inp <- cache[[ik]]; if (is.null(inp)) { inp <- if (opt$simulated) pair_input(p$ex, p$out) else pair_input(p$ex, p$out, as.numeric(row$pthr), action = as.integer(row$pal), clump = if (opt$clump) list(r2 = as.numeric(row$clump_r2), kb = as.numeric(row$clump_kb)) else NULL)
    assign(ik, inp, envir = cache); clumped <- opt$clump }
  t_in <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  d <- inp$input$data; k <- d$mr_keep %in% TRUE   # the F filter is the script's own setting (min_f), as in the main analysis
  rm <- c(if (identical(row$proxies, "off")) vapply(Filter(function(z) !is.null(z$id), inp$ledger$proxies %||% list()), function(z) as.character(z$id), ""),
          if (identical(row$outliers, "on")) opt$outliers)
  rm <- intersect(unique(rm), d$variant_id[k]); d$mr_keep[d$variant_id %in% rm] <- FALSE; inp$input$data <- d; n <- sum(d$mr_keep %in% TRUE)
  base <- list(key = row$key, code = row$code, main = isTRUE(row$main), n_ivs = n, removed = length(rm))
  if (n < 3L) return(c(base, list(status = "too_few", msg = sprintf("%d instruments left (at least 3 are needed).", n), t_in = t_in, clumped = clumped)))
  h2 <- list(con = h$con, dir = grid_dir(h, p)); t1 <- Sys.time(); k_ <- .grid_idx(h, p, row)
  prm <- opt$params %||% list(); prm$min_f <- as.numeric(row$fmin)
  r <- tryCatch(studio_run(h2, sprintf("%s [g%s]", inp$exposure_label, row$code), inp$outcome_label, inp$input, "ivw_mre", as.numeric(opt$ci %||% 0.95), idx = k_, params = prm), error = function(e) e)
  t_run <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
  if (inherits(r, "error")) return(c(base, list(status = "failed", msg = conditionMessage(r), t_in = t_in, t_run = t_run, clumped = clumped)))
  e <- Filter(function(x) identical(x$method, "ivw_mre") && identical(x$estimand, "causal_effect"), pair_payload(h2$dir, r$pair_folder)$estimates %||% list())
  if (!length(e)) return(c(base, list(status = "failed", msg = "IVW gave no estimate.", t_in = t_in, t_run = t_run, clumped = clumped)))
  e <- e[[1]]; if (is.finite(suppressWarnings(as.numeric(e$n_ivs %||% NA)))) base$n_ivs <- as.integer(e$n_ivs)   # after the script's F filter
  c(base, list(status = "ok", folder = r$pair_folder, b = as.numeric(e$estimate), se = as.numeric(e$se), lo = as.numeric(e$ci_lower), hi = as.numeric(e$ci_upper), p = as.numeric(e$p), t_in = t_in, t_run = t_run, clumped = clumped, reused = isTRUE(r$reused))) }

#' Records a finished combination in grid.json (results, and the measured times used for the next estimate).
grid_record <- function(h, p, res, sel = NULL) { g <- grid_read(h, p, check = FALSE); g$pair <- p$folder; if (!is.null(sel)) g$selection <- sel
  for (k in intersect(c("b", "se", "lo", "hi", "p"), names(res))) res[[k]] <- sprintf("%.17g", as.numeric(res[[k]]))   # full precision, so the main combination equals the main analysis exactly
  g$results <- g$results %||% list(); g$results[[res$key]] <- res; tm <- g$times %||% list()
  if (is.finite(res$t_run %||% NA) && !isTRUE(res$reused)) tm$run <- round(0.5 * (as.numeric(tm$run %||% res$t_run) + res$t_run), 2)
  if (is.finite(res$t_in %||% NA) && res$t_in > 0.05) { if (isTRUE(res$clumped)) tm$clump <- round(res$t_in, 2) else tm$input <- round(0.5 * (as.numeric(tm$input %||% res$t_in) + res$t_in), 2) }
  g$times <- tm; g$updated <- format(Sys.time(), "%Y-%m-%d %H:%M"); .grid_save(h, p, g); invisible(g) }

#' The finished grid as a table (one row per combination of the current selection, main analysis marked) and its summary.
grid_table <- function(h, p, g = NULL, alpha = 0.05) {
  gr <- grid_read(h, p); if (is.null(g)) { if (is.null(gr$selection)) return(NULL); g <- grid_combos(grid_options(h, p), gr$selection) }
  res <- gr$results %||% list(); col <- function(k, d = NA) unname(vapply(g$key, function(x) { v <- res[[x]][[k]]; if (is.null(v)) d else if (is.character(d)) as.character(v) else suppressWarnings(as.numeric(v)) }, if (is.character(d)) "" else 0))
  tb <- data.frame(g[, names(GRID_DIMS), drop = FALSE], main = g$main, status = col("status", "not run"), instruments = col("n_ivs"), estimate = col("b"), se = col("se"), ci_lower = col("lo"), ci_upper = col("hi"), p = col("p"), folder = col("folder", ""), stringsAsFactors = FALSE)
  names(tb)[seq_along(GRID_DIMS)] <- unname(unlist(GRID_DIMS)); tb <- tb[order(tb$estimate, na.last = TRUE), , drop = FALSE]; rownames(tb) <- NULL; tb }
grid_summary <- function(tb, alpha = 0.05) { ok <- tb[tb$status == "ok", , drop = FALSE]; m <- ok[ok$main, , drop = FALSE]; if (!nrow(ok)) return(NULL)
  sg <- if (nrow(m)) sign(m$estimate[1]) else sign(stats::median(ok$estimate)); main_ok <- nrow(m) > 0
  list(n = nrow(tb), ok = nrow(ok), same = sum(sign(ok$estimate) == sg), sig = sum(ok$p < alpha, na.rm = TRUE), sig_same = sum(ok$p < alpha & sign(ok$estimate) == sg, na.rm = TRUE), lo = min(ok$estimate), hi = max(ok$estimate), main = if (nrow(m)) m$estimate[1] else NA_real_, main_ok = main_ok, failed = sum(tb$status %in% c("failed", "too_few")), notrun = sum(tb$status == "not run")) }
#' Results and Limitations sentences (they state counts; the main analysis stays the one chosen beforehand).
grid_text <- function(s, exn, outn, dims_varied, scale_txt = "IVW estimates", alpha = 0.05, binary = FALSE) { if (binary && identical(scale_txt, "IVW estimates")) scale_txt <- "IVW estimates, as log odds ratios,"; if (is.null(s)) return(character())
  ref <- if (isTRUE(s$main_ok)) "the main analysis" else "the median of the finished combinations (the main analysis is not among them)"
  r <- sprintf("In a robustness grid for %s -> %s that varied %s, %d of %d combinations finished; %d gave an estimate in the same direction as %s and %d had P < %s (%s from %s to %s).",
    exn, outn, paste(dims_varied, collapse = ", "), s$ok, s$n, s$same, ref, s$sig, format(alpha), scale_txt, trimws(formatC(s$lo, digits = 3, format = "g")), trimws(formatC(s$hi, digits = 3, format = "g")))
  l <- if (s$same < s$ok) sprintf("The direction of the %s -> %s estimate depended on instrument-selection choices in %d of %d combinations of the robustness grid, so the result should be interpreted with caution.", exn, outn, s$ok - s$same, s$ok)
       else if (s$sig_same < s$ok) sprintf("The direction of the %s -> %s estimate was the same in all %d combinations of the robustness grid, but %d did not reach P < %s.", exn, outn, s$ok, s$ok - s$sig_same, format(alpha)) else character()
  list(results = r, limitations = l) }

#' Specification curve: estimate and CI per combination (sorted), the main analysis marked, and the choice matrix underneath.
#' Round 134 (A-095): is the saved estimate of a pair a log odds ratio?
.pair_binary <- function(dir, folder) tryCatch(identical(as.character(.est_df(pair_payload(dir, folder))$scale[1]), "log_or"), error = function(e) FALSE)
grid_figure <- function(tb, varied, ci_level = 0.95, binary = FALSE) { ok <- tb[tb$status == "ok", , drop = FALSE]; n <- nrow(ok); if (!n) return(NULL)
  rows <- unlist(lapply(varied, function(k) { lab <- GRID_DIMS[[k]]; lapply(sort(unique(ok[[lab]])), function(v) list(lab = lab, v = v)) }), recursive = FALSE)
  L <- 150; R <- 14; W <- min(520, L + R + max(200, 30 * n)); T <- 16; Hc <- 170; rh <- 11;   # Round 134 (A-263): two settings stood far apart on a page that was mostly empty
  H <- T + Hc + 18 + length(rows) * rh + 14; f <- fig_new(W, H); pw <- W - L - R
  x <- L + (seq_len(n) - 0.5) * pw / n; lo <- min(ok$ci_lower, ok$estimate, 0, na.rm = TRUE); hi <- max(ok$ci_upper, ok$estimate, 0, na.rm = TRUE); if (hi <= lo) hi <- lo + 1; pt <- pretty(c(lo, hi), 4); lo <- min(pt); hi <- max(pt)   # Round 134 (A-347): the axis ends at a number
  y <- function(v) T + Hc - (v - lo) / (hi - lo) * Hc
  f <- fig_line(f, c(L, W - R), c(y(0), y(0)), col = "#999999", dash = TRUE)
  for (i in seq_len(n)) if (is.finite(ok$ci_lower[i]) && is.finite(ok$ci_upper[i])) f <- fig_line(f, c(x[i], x[i]), c(y(ok$ci_lower[i]), y(ok$ci_upper[i])), col = if (ok$main[i]) "#c53030" else "#7a9cc6")
  f <- fig_pts(f, x, y(ok$estimate), col = ifelse(ok$main, "#c53030", "#2b6cb0"), shape = ifelse(ok$main, "triangle", "circle"), r = if (n > 60) 1.6 else 2.4)
  for (v in pt) { f <- fig_line(f, c(L - 4, L), c(y(v), y(v))); f <- fig_text(f, L - 6, y(v), format(v), size = 6.5, adj = 1) }
  f <- fig_line(f, c(L, L), c(T, T + Hc)); f <- fig_text(f, 12, T + Hc / 2, sprintf("IVW estimate%s (%s)", if (binary) ", log odds ratio" else "", .ci_head(ci_level)), size = 7, adj = 0.5, rot = 90)
  f <- fig_text(f, W - R, T - 7, "Red triangle: main analysis", size = 6.5, col = "#c53030", adj = 1)
  y0 <- T + Hc + 18
  for (j in seq_along(rows)) { yy <- y0 + (j - 0.5) * rh; f <- fig_text(f, L - 6, yy, sprintf("%s: %s", rows[[j]]$lab, rows[[j]]$v), size = 6.5, adj = 1)
    on <- ok[[rows[[j]]$lab]] == rows[[j]]$v; f <- fig_pts(f, x, rep(yy, n), col = ifelse(on, ifelse(ok$main, "#c53030", "#222222"), "#dddddd"), shape = "square", r = if (n > 60) 1.4 else 2.2) }
  f }
.grid_pair <- function(h, folder) { p <- Filter(function(p) identical(p$folder, folder), ui_state_get(h$con, "pairs") %||% list()); if (!length(p)) stop("This pair is not in the study (run it first).", call. = FALSE); p[[1]] }
grid_record_sel <- function(h, p, sel) { g <- grid_read(h, p); g$stale <- NULL; g$pair <- p$folder; g$selection <- sel; g$basis <- grid_basis(h, p); .grid_save(h, p, g) }
#' What the screen shows of a grid: the curve (SVG), the counts and the sentences.
.grid_view <- function(h, p, tb, op) { if (is.null(tb) || !any(tb$status == "ok")) return(NULL)
  varied <- names(GRID_DIMS)[vapply(names(GRID_DIMS), function(k) length(unique(tb[[GRID_DIMS[[k]]]])) > 1, TRUE)]; s <- grid_summary(tb)
  bn <- .pair_binary(h$dir, p$folder); f <- grid_figure(tb, varied, as.numeric(p$ci %||% p$params$ci_level %||% 0.95), bn); tx <- grid_text(s, p$exName %||% p$ex, p$outName %||% p$out, unname(unlist(GRID_DIMS[varied])), binary = bn)
  list(svg = if (!is.null(f)) fig_svg(f) else "", summary = s, results = tx$results, limitations = tx$limitations, varied = as.list(varied)) }

# ---- Round 119 (I-152): comparison of two runs (two pairs, a pair and one of its sensitivity sets, or pairs of two studies). Read-only:
# it reads the saved pair folders and writes its own figure and workbook to 06_comparisons; no analysis is changed or rerun.
#' The runs that can be compared: every pair folder of this study (main pairs, sensitivity sets and reruns) and of the other studies.
compare_runs_list <- function(h, root = studies_root()) {
  pr <- ui_state_get(h$con, "pairs") %||% list(); sn <- ui_state_get(h$con, "sens") %||% list()
  lab_of <- function(f) { p <- Filter(function(x) identical(x$folder, f), pr); if (length(p)) return(sprintf("%s -> %s", p[[1]]$exName %||% p[[1]]$ex, p[[1]]$outName %||% p[[1]]$out))
    s <- Filter(function(x) identical(x$folder, f), sn); if (length(s)) return(sprintf("%s (%s)", plain_set_label(s[[1]]$label %||% f), "sensitivity set")); f }
  cur <- lapply(studio_pair_folders(h$dir), function(f) list(study = basename(h$dir), here = TRUE, folder = f, label = lab_of(f)))
  # Round 119 (I-254): the earlier runs kept in archive/run_<time>/<pair> are runs too (the METHODS CHANGED banner names them)
  arc <- unlist(lapply(rev(sort(Sys.glob(file.path(h$dir, "archive", "run_*")))), function(a) lapply(Filter(function(f) dir.exists(file.path(a, f, "04_tables")), list.dirs(a, recursive = FALSE, full.names = FALSE)), function(f) {
    tm <- sub("^run_([0-9]{4})([0-9]{2})([0-9]{2})-([0-9]{2})([0-9]{2}).*$", "\\1-\\2-\\3 \\4:\\5", basename(a))
    list(study = basename(h$dir), here = TRUE, folder = f, archive = basename(a), label = sprintf("%s (earlier run, %s)", lab_of(f), tm)) })), recursive = FALSE)
  cur <- c(cur, arc)
  oth <- unlist(lapply(setdiff(studies_list(root), basename(h$dir)), function(s) { d <- file.path(root, s); if (identical(normalizePath(d, mustWork = FALSE), normalizePath(h$dir, mustWork = FALSE))) return(list())
    lapply(tryCatch(studio_pair_folders(d), error = function(e) character()), function(f) list(study = s, here = FALSE, folder = f, label = f)) }), recursive = FALSE)
  c(cur, oth) }
.cmp_dir <- function(h, r, root = studies_root()) { d <- if (isTRUE(r$here) || identical(r$study, basename(h$dir))) h$dir else file.path(root, r$study)
  if (nzchar(r$archive %||% "")) {   # Round 119 (I-254): an earlier run is read from a copy laid out as a study (03_pairs/<pair>); the archive stays as it is
    src <- file.path(d, "archive", basename(r$archive), r$folder); if (!dir.exists(file.path(src, "04_tables"))) stop(sprintf("The earlier run %s of %s was not found.", r$archive, r$folder), call. = FALSE)
    tmp <- file.path(tempfile("cmp-archive-"), "03_pairs"); dir.create(tmp, recursive = TRUE); file.copy(src, tmp, recursive = TRUE); return(dirname(tmp)) }
  if (!dir.exists(file.path(d, "03_pairs", r$folder))) stop(sprintf("The run %s of %s was not found (it may have been deleted or renamed).", r$folder, r$study), call. = FALSE); d }
.cmp_est <- function(pay) { e <- .est_df(pay); if (is.null(e) || !NROW(e)) return(data.frame()); e[, intersect(c("method", "method_name", "estimand", "exposure_id", "estimate", "se", "ci_lower", "ci_upper", "p", "p_resolution", "n_ivs"), names(e)), drop = FALSE] }
#' The comparison itself: datasets, settings that differ, instruments added and removed, and every estimate side by side with the change.
compare_runs <- function(h, a, b, root = studies_root()) {
  da <- .cmp_dir(h, a, root); db <- .cmp_dir(h, b, root); if (identical(da, db) && identical(a$folder, b$folder)) stop("Choose two different runs.", call. = FALSE)
  pa <- pair_payload(da, a$folder); pb <- pair_payload(db, b$folder); la <- a$label %||% a$folder; lb <- b$label %||% b$folder
  ea <- .cmp_est(pa); eb <- .cmp_est(pb)
  idf <- function(e, k) { v <- if (NROW(e) && k %in% names(e)) unique(as.character(e[[k]])) else character(); v[!is.na(v) & nzchar(v)] }
  lbl <- function(r, d) { p <- if (identical(d, h$dir)) Filter(function(x) identical(x$folder, r$folder), ui_state_get(h$con, "pairs") %||% list()) else list(); if (length(p)) c(p[[1]]$exName %||% "", p[[1]]$outName %||% "") else { s <- strsplit(sub("^P[0-9]+_", "", r$folder), "__to__", fixed = TRUE)[[1]]; c(s[1] %||% "", s[2] %||% "") } }
  na <- lbl(a, da); nb <- lbl(b, db)
  ds <- data.frame(item = c("Study", "Run (folder)", "Exposure", "Exposure dataset ID", "Outcome"), A = c(a$study, a$folder, na[1], paste(idf(ea, "exposure_id"), collapse = ", "), na[2]), B = c(b$study, b$folder, nb[1], paste(idf(eb, "exposure_id"), collapse = ", "), nb[2]), stringsAsFactors = FALSE)
  ds$same <- ds$A == ds$B
  sa <- pair_settings(da, a$folder); sb <- pair_settings(db, b$folder); ks <- union(names(sa), names(sb))
  fmt <- function(v) if (is.null(v)) "(not set)" else paste(format(unlist(v)), collapse = ", ")
  st <- data.frame(setting = ks, A = vapply(ks, function(k) fmt(sa[[k]]), ""), B = vapply(ks, function(k) fmt(sb[[k]]), ""), stringsAsFactors = FALSE); rownames(st) <- NULL
  st_diff <- st[st$A != st$B, , drop = FALSE]
  kid <- function(pay) vapply(Filter(function(v) isTRUE(v$keep), pay$variants %||% list()), function(v) as.character(v$id), "")
  ia <- kid(pa); ib <- kid(pb); inst <- data.frame(variant = sort(union(ia, ib)), stringsAsFactors = FALSE); inst$in_A <- inst$variant %in% ia; inst$in_B <- inst$variant %in% ib
  inst$change <- ifelse(inst$in_A & inst$in_B, "in both", ifelse(inst$in_B, "added in B", "removed in B"))
  xa <- idf(ea, "exposure_id"); xb <- idf(eb, "exposure_id"); one <- length(xa) <= 1L && length(xb) <= 1L   # with one exposure in each run the rows are matched by method, also when the exposure datasets differ
  key <- function(e) paste(e$method, e$estimand, if (!one && "exposure_id" %in% names(e)) ifelse(is.na(e$exposure_id), "", as.character(e$exposure_id)) else "", sep = "|"); ka <- if (NROW(ea)) key(ea) else character(); kb <- if (NROW(eb)) key(eb) else character(); kk <- union(ka, kb)   # an MVMR run has one estimate per exposure
  g <- function(e, ke, k, col) { i <- match(k, ke); if (is.na(i) || !col %in% names(e)) NA else e[[col]][i] }
  mvx <- length(unique(sub("^[^|]*\\|[^|]*\\|", "", kk))) > 1
  es <- data.frame(method = vapply(kk, function(k) { id <- sub("\\|.*", "", k); as.character(g(ea, ka, k, "method_name") %|% g(eb, kb, k, "method_name") %|% (if (id %in% names(METHOD_NAMES)) METHOD_NAMES[[id]] else id)) }, ""), estimand = vapply(strsplit(kk, "|", fixed = TRUE), function(z) z[2] %||% "", ""), exposure = vapply(strsplit(kk, "|", fixed = TRUE), function(z) z[3] %|% "", ""), stringsAsFactors = FALSE)
  if (one) es$exposure <- rep(paste(unique(c(xa, xb)), collapse = " / "), nrow(es))
  if (mvx) es$method <- ifelse(nzchar(es$exposure), sprintf("%s (%s)", es$method, es$exposure), es$method)
  for (col in c("estimate", "se", "ci_lower", "ci_upper", "p", "p_resolution", "n_ivs")) { es[[paste0(col, "_A")]] <- vapply(kk, function(k) suppressWarnings(as.numeric(g(ea, ka, k, col))), 0); es[[paste0(col, "_B")]] <- vapply(kk, function(k) suppressWarnings(as.numeric(g(eb, kb, k, col))), 0) }
  es$change <- es$estimate_B - es$estimate_A; es$direction_same <- sign(es$estimate_A) == sign(es$estimate_B); rownames(es) <- NULL
  sc <- vapply(list(pa, pb), function(z) { v <- .est_df(z)$scale; if (length(v)) as.character(v[1]) else "" }, "")   # Round 134 (A-095)
  list(scale = c(A = sc[1], B = sc[2]), a = list(study = a$study, folder = a$folder, label = la), b = list(study = b$study, folder = b$folder, label = lb), datasets = ds, settings = st, settings_diff = st_diff, instruments = inst, estimates = es,
       counts = list(common = sum(inst$change == "in both"), added = sum(inst$change == "added in B"), removed = sum(inst$change == "removed in B"), settings_diff = nrow(st_diff), methods = nrow(es))) }
`%|%` <- function(x, y) if (is.null(x) || length(x) == 0L || is.na(x[1]) || !nzchar(as.character(x[1]))) y else x
#' A plain summary of the comparison (counts and the IVW change; no test of the difference, because two runs of the same data are not independent).
#' Round 134 (A-095): the scale of the compared estimates in words.
.cmp_scale <- function(cmp) { b <- cmp$scale == "log_or"; if (!length(b)) "" else if (all(b)) "log odds ratio" else if (!any(b)) "units of the outcome" else sprintf("log odds ratio in %s, units of the outcome in %s", c("A", "B")[b][1], c("A", "B")[!b][1]) }
compare_text <- function(cmp) { c0 <- cmp$counts; e <- cmp$estimates
  iv <- e[e$estimand == "causal_effect", , drop = FALSE]; iv <- iv[order(!grepl("IVW", iv$method)), , drop = FALSE]
  s1 <- sprintf("A: %s (%s). B: %s (%s).", cmp$a$label, cmp$a$study, cmp$b$label, cmp$b$study)
  s2 <- sprintf("%d setting%s; %d instrument%s in both, %d added in B and %d removed in B.", c0$settings_diff, if (c0$settings_diff == 1L) " differs" else "s differ", c0$common, if (c0$common == 1L) "" else "s", c0$added, c0$removed)
  s3 <- if (nrow(iv) && is.finite(iv$estimate_A[1]) && is.finite(iv$estimate_B[1])) sprintf("%s%s: %s in A and %s in B (change %s)%s.", iv$method[1], if (any(cmp$scale == "log_or")) sprintf(" (%s)", .cmp_scale(cmp)) else "", trimws(formatC(iv$estimate_A[1], digits = 3, format = "g")), trimws(formatC(iv$estimate_B[1], digits = 3, format = "g")), trimws(formatC(iv$change[1], digits = 3, format = "g")), if (isTRUE(iv$direction_same[1])) "" else "; the direction differs") else ""
  d <- cmp$datasets; s4 <- if (!is.null(d) && any(d$item == "Exposure dataset ID" & !d$same)) "The two runs have different exposure datasets, so the change can also come from the exposure and its unit." else ""
  c(s1, s2, if (nzchar(s3)) s3, if (nzchar(s4)) s4, "The change is shown without a test: two runs that share data are not independent.") }
#' Paired forest: every causal estimate of A (circle) and B (square) with its CI, method by method.
compare_figure <- function(cmp) { e <- cmp$estimates; e <- e[e$estimand == "causal_effect" & (is.finite(e$estimate_A) | is.finite(e$estimate_B)), , drop = FALSE]; n <- nrow(e); if (!n) return(NULL)
  W <- 480; L <- 170; R <- 14; T <- 22; rh <- 18; H <- T + n * rh + 38; f <- fig_new(W, H); pw <- W - L - R
  vals <- c(e$ci_lower_A, e$ci_upper_A, e$ci_lower_B, e$ci_upper_B, e$estimate_A, e$estimate_B, 0); lo <- min(vals, na.rm = TRUE); hi <- max(vals, na.rm = TRUE); if (hi <= lo) hi <- lo + 1
  x <- function(v) L + (v - lo) / (hi - lo) * pw
  f <- fig_line(f, c(x(0), x(0)), c(T - 4, T + n * rh), col = "#999999", dash = TRUE)
  f <- fig_pts(f, c(L, L + 110), c(T - 12, T - 12), col = c("#2b6cb0", "#dd6b20"), shape = c("circle", "square")); f <- fig_text(f, L + 8, T - 12, "A", size = 7); f <- fig_text(f, L + 118, T - 12, "B", size = 7)
  for (i in seq_len(n)) { y0 <- T + (i - 0.5) * rh; f <- fig_text(f, L - 6, y0, e$method[i], size = 7, adj = 1)
    for (s in c("A", "B")) { yy <- y0 + if (s == "A") -3.5 else 3.5; lo_ <- e[[paste0("ci_lower_", s)]][i]; hi_ <- e[[paste0("ci_upper_", s)]][i]; b <- e[[paste0("estimate_", s)]][i]; cl <- if (s == "A") "#2b6cb0" else "#dd6b20"
      if (is.finite(lo_) && is.finite(hi_)) f <- fig_line(f, c(x(lo_), x(hi_)), c(yy, yy), col = cl)
      if (is.finite(b)) f <- fig_pts(f, x(b), yy, col = cl, shape = if (s == "A") "circle" else "square", r = 2.2) } }
  for (v in pretty(c(lo, hi), 4)) if (v >= lo && v <= hi) { f <- fig_line(f, c(x(v), x(v)), c(T + n * rh, T + n * rh + 4)); f <- fig_text(f, x(v), T + n * rh + 11, format(v), size = 6.5, adj = 0.5) }
  sc <- .cmp_scale(cmp); f <- fig_text(f, L + pw / 2, T + n * rh + 25, if (nzchar(sc)) sprintf("Estimate with its confidence interval (%s)", sc) else "Estimate with its confidence interval", size = 7, adj = 0.5)
  f }
#' Writes the comparison (figure as PDF, SVG and PNG, and a workbook) to 06_comparisons/<A>__vs__<B> of the current study.
compare_write <- function(h, cmp) { tag <- function(r) gsub("[^A-Za-z0-9]+", "_", paste0(if (!identical(r$study, basename(h$dir))) paste0(r$study, "_") else "", sub("^(P[0-9]+)_.*", "\\1", r$folder)))
  d <- file.path(h$dir, "06_comparisons", paste0(substr(paste0(tag(cmp$a), "__vs__", tag(cmp$b)), 1, 70), "_", substr(digest::digest(paste(cmp$a$study, cmp$a$folder, cmp$b$study, cmp$b$folder), algo = "md5", serialize = FALSE), 1, 6))); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  w <- paste0(d, ".part"); unlink(w, recursive = TRUE); dir.create(w)   # Round 146 (A-756): all files are made first and then put in place together, so a stop in the middle leaves no half comparison
  f <- compare_figure(cmp); figs <- if (!is.null(f)) fig_write_spec(file.path(w, "comparison_forest"), f) else character()
  xlsx_write(file.path(w, "comparison.xlsx"), list(Summary = data.frame(line = compare_text(cmp), stringsAsFactors = FALSE), Datasets = cmp$datasets, Settings = cmp$settings, Instruments = cmp$instruments, Estimates = cmp$estimates))
  new <- list.files(w); if (!all(file.rename(file.path(w, new), file.path(d, new)))) stop("The comparison could not be saved. Close its workbook if it is open, and compare the two runs again.", call. = FALSE)
  unlink(w, recursive = TRUE); figs <- file.path(d, basename(figs))
  list(dir = d, files = c(figs, file.path(d, "comparison.xlsx")), svg = if (!is.null(f)) fig_svg(f) else "") }

# ---- Round 119 (I-155): plain-language summary and graphical abstract ------------------------------------------------------------------
# Fixed templates only: no word that claims more than the design allows (see PLAIN_BANNED), associations described as "consistent with",
# a null result never described as "no effect". The graphical abstract is one panel: the study design (I-133), the IVW estimate of each
# single-exposure pair and the key reviewer checks.
PLAIN_BANNED <- c("prove", "proves", "proved", "proof that", "cause of", "causes", "cure", "breakthrough", "definitely", "will reduce", "will increase", "guarantee", "we ", "our ")
.plain_ivw <- function(cx) { ce <- cx$ce; if (is.null(ce) || !nrow(ce)) return(NULL); r <- ce[ce$method == "ivw_mre" & is.finite(suppressWarnings(as.numeric(ce$estimate))), , drop = FALSE]; if (!nrow(r)) NULL else r[1, , drop = FALSE] }   # IVW only: the summary and the figure name it
.plain_and <- function(x) if (length(x) <= 1L) paste(x, collapse = "") else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
#' Round 136 (A-546): an interval of another level than 95% and the P limit of 0.05 can point in different directions; the Methods says so.
.level_note <- function(ctxs) { lv <- suppressWarnings(as.numeric(unlist(lapply(ctxs, function(x) x$ce$ci_level)))); lv <- unique(lv[is.finite(lv)]); if (!length(lv) || all(abs(lv - (1 - SIG_LEVEL)) < 1e-9)) return("")
  lo <- any(lv < 1 - SIG_LEVEL - 1e-9); hi <- any(lv > 1 - SIG_LEVEL + 1e-9)
  paste0(if (lo) sprintf(" P values are compared with %s, so an interval of a lower level than %s can exclude the null value although the P value is above %s.", format(SIG_LEVEL), .pct(1 - SIG_LEVEL), format(SIG_LEVEL)) else "",
         if (hi) sprintf(" P values are compared with %s, so an interval of a higher level than %s can include the null value although the P value is below %s.", format(SIG_LEVEL), .pct(1 - SIG_LEVEL), format(SIG_LEVEL)) else "") }
.plain_est <- function(r) { ratio <- identical(r$scale, "log_or"); f <- function(x) if (ratio) exp(x) else x; cl0 <- suppressWarnings(as.numeric(r$ci_level)[1]); if (!is.finite(cl0)) cl0 <- 0.95; cl <- sprintf("%s%% confidence interval", .lvl(cl0))
  ci <- if (is.finite(r$ci_lower) && is.finite(r$ci_upper)) sprintf("; %s %s to %s", cl, .fnum(f(r$ci_lower)), .fnum(f(r$ci_upper))) else ""
  sprintf("%s %s%s", if (ratio) "odds ratio" else "estimate", .fnum(f(r$estimate)), ci) }   # Round 136 (A-566): no standard error for lay readers
#' Round 134 (A-122): the indirect effect through each mediator (product of coefficients), for the summary and the graphical abstract.
.plain_med <- function(med) { sp <- attr(med, "spec"); if (is.null(med) || !nrow(med) || is.null(sp)) return(list())
  ms <- setdiff(unique(as.character(med$mediator)), c("(none)", "(all together)"))
  Filter(Negate(is.null), lapply(ms, function(m) { r <- as.data.frame(med)[med$mediator == m & med$method == "product" & med$quantity == "indirect", , drop = FALSE]; if (!nrow(r) || !is.finite(r$estimate[1])) return(NULL)
    r <- r[1, , drop = FALSE]; r$ci_level <- sp$ci_level %||% 0.95; list(m = m, x = sp$x_label, y = sp$y_label, y_id = sp$y_id, r = r) })) }
#' Round 134 (A-278): what tells two outcomes apart: the ID of the dataset, else the name
.ds_id <- function(id, name) { id <- paste(as.character(unlist(id)), collapse = "|"); if (nzchar(id)) tryCatch(ds_run_side("", id)$id, error = function(e) id) else as.character(name %||% "") }
.plain_title <- function(uni, pm = list()) if (length(pm) && all(vapply(uni, function(cx) !is.null(cx$p$med), TRUE))) sprintf("%s and %s: a Mendelian randomization study with %s as mediator%s", pm[[1]]$x, pm[[1]]$y, .plain_and(vapply(pm, `[[`, "", "m")), if (length(pm) == 1L) "" else "s") else if (length(uni) == 1L) sprintf("%s and %s: a Mendelian randomization study", uni[[1]]$p$exName, uni[[1]]$p$outName) else sprintf("A Mendelian randomization study of %d exposure-outcome pairs", length(uni))
.plain_worst <- function(st) { o <- c("REVIEW", "NOT RUN", "OK", "NOT APPLICABLE"); st <- intersect(o, st); if (length(st)) st[1] else "NOT RUN" }
#' Round 134 (A-209): TRUE when both datasets of a pair are recorded as containing UK Biobank.
.ukb_both <- function(cx) { u <- function(id) is.character(id) && length(id) == 1L && startsWith(id, "lib:") && isTRUE(tryCatch(library_recipe(sub("^lib:", "", id))$facts$ukb, error = function(e) FALSE)); u(cx$p$ex) && u(cx$p$out) }
PLAIN_CHECKS <- c(strength = "Instrument strength (F statistic)", number = "Number of instruments", heterogeneity = "Heterogeneity (Cochran's Q)", pleiotropy = "Directional pleiotropy (MR-Egger intercept)", direction = "Direction of effect (Steiger)", agreement = "Agreement between methods", overlap = "Sample overlap")
# Round 136 (A-496): the MR-Egger intercept tests the average effect only; 'variants acting through other paths: no concern' stood beside 12 outliers and a global test with P < 0.001
PLAIN_CHECK_WORDS <- c(strength = "strength of the genetic variants", number = "number of genetic variants", heterogeneity = "consistency between variants", pleiotropy = "average effect of the variants through other paths", direction = "direction of the effect", agreement = "agreement between methods", overlap = "overlap between the two samples")
#' Round 134 (A-239): the number of tests of the study and the level corrected for them, as in mt_text(); NULL for one test.
.mt_level <- function(ctxs) { d <- tryCatch(mt_table(ctxs), error = function(e) NULL); if (is.null(d) || nrow(d) < 2L) NULL else list(m = nrow(d), a = SIG_LEVEL / nrow(d)) }
.plain_check_rows <- function(rvc) { if (is.null(rvc) || !nrow(rvc)) return(NULL)
  do.call(rbind, lapply(names(PLAIN_CHECKS), function(k) { m <- if (startsWith(PLAIN_CHECKS[[k]], "^")) grepl(PLAIN_CHECKS[[k]], rvc$check) else rvc$check == PLAIN_CHECKS[[k]]; if (!any(m)) return(NULL)
    data.frame(key = k, words = PLAIN_CHECK_WORDS[[k]], status = .plain_worst(rvc$status[m]), stringsAsFactors = FALSE) })) }
# Round 119 (I-372, Windows package 21 Dec): a trait name inside a sentence starts in lower case ("higher sleeplessness / insomnia"), unless
# its first word is an abbreviation (BMI, LDL, HbA1c) or a name (Alzheimer, Parkinson, Crohn)
.EPONYMS <- c("Alzheimer", "Parkinson", "Crohn", "Hodgkin", "Graves", "Hashimoto", "Huntington", "Barrett", "Sjogren", "Addison", "Cushing", "Raynaud",
  "Kawasaki", "Behcet", "Paget", "Bell", "Down", "Tourette", "Asperger", "Lewy", "Wilms", "Ewing", "Kaposi", "Meniere", "Dupuytren", "Guillain",
  "Marfan", "Turner", "Klinefelter", "Hirschsprung", "Bechterew", "Still", "Reiter", "Wilson", "Gilbert", "Fabry", "Gaucher", "Tay", "Duchenne", "Becker", "Lyme", "Epstein")
.trait_mid <- function(x) { if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) return(x)
  w <- sub("^([^ /,;:()-]+).*$", "\\1", x); w0 <- sub("('s|s)$", "", w)
  if (!grepl("^[A-Z][a-z]+$", w) || w %in% .EPONYMS || w0 %in% .EPONYMS) x else paste0(tolower(substr(x, 1L, 1L)), substr(x, 2L, nchar(x))) }
#' The summary for patients and the press, one paragraph per single-exposure pair plus fixed framing sentences.
plain_summary <- function(ctxs, rvc = NULL, n_tests = 1L, med = NULL) {
  lv <- .mt_level(ctxs)
  uni <- Filter(function(cx) !isTRUE(cx$p$mv) && !is.null(.plain_ivw(cx)), ctxs); if (!length(uni)) return(character())
  sim <- any(vapply(uni, function(cx) isTRUE(cx$simulated), TRUE))
  out <- c(if (sim) "These results use simulated data. They show how the study works and are not for publication.",
    "This study used Mendelian randomization. Genetic variants that are linked to a trait are passed on at random at conception, so comparing people by these variants is a little like a natural experiment: it is less affected by lifestyle, illness or other differences between people than an ordinary observational study. ", if (length(ctxs) && all(vapply(ctxs, function(cx) isTRUE(cx$simulated), TRUE))) "This example uses simulated data, not results of real studies." else "The study used summary results of genetic studies, not the data of single participants.")
  for (cx in uni) { r <- .plain_ivw(cx); a <- SIG_LEVEL; ratio <- identical(r$scale, "log_or"); up <- isTRUE(r$estimate > 0); sig <- is.finite(r$p) && r$p < a
    ex <- cx$p$exName %||% "the exposure"; ou <- cx$p$outName %||% "the outcome"; ph <- .plain_est(r); exm <- .trait_mid(ex); oum <- .trait_mid(ou)
    exh <- if (identical(tryCatch(ds_identity(as.character(unlist(cx$p$ex))[1])$kind, error = function(e) ""), "binary")) paste("a higher risk of", exm) else paste("higher", exm)   # Round 122 (I-471)
    eff <- if (ratio) sprintf("a %s risk of %s", if (up) "higher" else "lower", oum) else sprintf("%s %s", if (up) "higher" else "lower", oum)
    out <- c(out, if (sig) sprintf("%s and %s: people whose genetic variants are linked to %s tended to have %s (%s). This is consistent with %s affecting %s, but on its own it does not show that changing %s would change %s.", ex, oum, exh, eff, ph, exm, oum, exm, oum)
      else sprintf("%s and %s: the analysis found no clear evidence that %s affects %s (%s). This does not show that there is no effect; a small effect could have been missed.", ex, oum, exm, oum, ph))
    if (sig && !is.null(lv)) out <- c(out, if (r$p < lv$a) sprintf("This result also passes the stricter level that allows for the %d tests of the study.", lv$m) else sprintf("It does not pass the stricter level that allows for the %d tests of the study, so it could be a chance finding.", lv$m))
    rr <- if (!is.null(rvc) && nrow(rvc)) .plain_check_rows(rvc[rvc$pair == sprintf("%s -> %s", ex, ou) | rvc$pair == "study", , drop = FALSE]) else NULL
    if (!is.null(rr) && nrow(rr)) { rv <- rr$words[rr$status == "REVIEW"]; ok <- rr$words[rr$status == "OK"]
      out <- c(out, if (length(rv)) sprintf("Standard checks of this kind of study raised questions about the %s, so this result needs care.", .plain_and(rv)) else if (length(ok)) sprintf("Standard checks of this kind of study (%s) raised no particular concern.", .plain_and(ok)))
      nr <- rr$words[rr$status == "NOT RUN"]; if (length(nr)) out <- c(out, sprintf("Not checked for this result: %s.", .plain_and(nr))) } }
  # Round 134 (A-122): the answer of a mediation study is the path through each mediator; its steps are parts of one question
  for (q in .plain_med(med)) { r <- q$r; a <- SIG_LEVEL; ph <- .plain_est(r); xm <- .trait_mid(q$x); ym <- .trait_mid(q$y); mm <- .trait_mid(q$m)
    out <- c(out, if (is.finite(r$p) && r$p < a) sprintf("The path through %s: the results are consistent with %s affecting %s partly through %s (indirect effect by the product of coefficients: %s).", mm, xm, ym, mm, ph)
      else sprintf("The path through %s: the analysis found no clear evidence that %s affects %s through %s (indirect effect by the product of coefficients: %s). This does not show that there is no such path.", mm, xm, ym, mm, ph), if (identical(r$scale, "log_or")) "The size of such a path is approximate, because odds ratios cannot be divided exactly into parts.", if (q$m %in% unlist(attr(med, "spec")$bin_med)) sprintf("%s is a yes-or-no trait, so the size of this path is approximate and may be biased.", q$m)) }
  if (length(.plain_med(med))) out <- c(out, "The analyses of the exposure, the mediators and the outcome are steps of one question, not separate questions.")
  c(out, if (n_tests > 1L) sprintf("The study asked %d questions; with several questions, some findings can arise by chance.", as.integer(n_tests)),
    "Results like these rest on assumptions that cannot be fully tested, such as the genetic variants affecting the outcome only through the trait studied. They describe lifelong differences in a trait and apply most clearly to the populations in the genetic studies used. They should be weighed together with other kinds of evidence.") }
#' Round 122 (I-453): "X on Y" in at most n characters; each side is shortened by itself, so the outcome is never lost.
.pair_short <- function(x, y, n = 112L) { s <- function(z, m) if (nchar(z) > m) paste0(sub("[ ,(]+$", "", substr(z, 1L, m - 3L)), "...") else z; m <- (n - 4L) %/% 2L
  if (nchar(x) + nchar(y) + 4L > n) { if (nchar(x) <= m) y <- s(y, n - 4L - nchar(x)) else if (nchar(y) <= m) x <- s(x, n - 4L - nchar(y)) else { x <- s(x, m); y <- s(y, m) } }; paste(x, "on", y) }
#' Places the items of one figure into another, scaled by s and moved to (x0, y0).
fig_embed <- function(f, g, x0, y0, s) { for (it in g$items) { it$x <- x0 + s * it$x; it$y <- y0 + s * it$y
    if (it$t == "rect") { it$w <- s * it$w; it$h <- s * it$h }; if (it$t == "text") it$size <- it$size * s; if (it$t == "pts") it$r <- it$r * s; if (!is.null(it$lwd)) it$lwd <- max(0.4, it$lwd * s)
    f$items[[length(f$items) + 1L]] <- it }; f }
#' The graphical abstract, stacked so its text stays legible at column width: title, the study design at full size, the IVW estimate of
#' each single-exposure pair (one shared axis when all pairs share a scale, otherwise an axis per row) and the key checks over all pairs.
graphical_abstract_fig <- function(ctxs, rvc = NULL, dsp = NULL, title = "", med = NULL) {
  pm <- utils::head(.plain_med(med), 5L)   # Round 134 (A-341): a study has up to five mediators; the fifth was left out without a word
  all_uni <- Filter(function(cx) !isTRUE(cx$p$mv) && !is.null(.plain_ivw(cx)), ctxs); if (!length(all_uni)) return(NULL); uni <- utils::head(all_uni, 8L)
  W <- 520; blue <- "#2b6cb0"; red <- "#9b2c2c"; green <- "#2f855a"; grey <- "#777777"; sim <- any(vapply(uni, function(cx) isTRUE(cx$simulated), TRUE)); cut <- function(s, n) if (nchar(s) > n) paste0(substr(s, 1L, n - 3L), "...") else s
  dg <- if (!is.null(dsp)) tryCatch(design_fig(dsp), error = function(e) NULL) else NULL; ds <- if (!is.null(dg)) min(1, (W - 20) / dg$w) else 0; dh <- if (!is.null(dg)) dg$h * ds else 0
  rows <- lapply(uni, function(cx) { r <- .plain_ivw(cx); ratio <- identical(r$scale, "log_or"); tf <- function(x) if (ratio) exp(x) else x; cl <- suppressWarnings(as.numeric(r$ci_level)[1]); if (!is.finite(cl)) cl <- 0.95
    list(lab = .pair_short(cx$p$exName, cx$p$outName, 112L), out = .ds_id(cx$p$out %||% "", cx$p$outName), b = tf(r$estimate), lo = tf(r$ci_lower), hi = tf(r$ci_upper), null = if (ratio) 1 else 0, ratio = ratio, cl = cl, p = r$p, a = SIG_LEVEL,
         pair = sprintf("%s -> %s", cx$p$exName, cx$p$outName)) })
  rows <- c(rows, lapply(pm, function(q) { apx <- if (identical(q$r$scale, "log_or")) " (approximate)" else ""; ratio <- identical(q$r$scale, "log_or"); tf <- function(x) if (ratio) exp(x) else x
    list(lab = paste0("Indirect effect through ", if (nchar(q$m) > 88L) paste0(substr(q$m, 1L, 85L), "...") else q$m, apx), out = .ds_id(q$y_id %||% "", q$y), b = tf(q$r$estimate), lo = tf(q$r$ci_lower), hi = tf(q$r$ci_upper), null = if (ratio) 1 else 0, ratio = ratio, cl = q$r$ci_level, p = q$r$p, a = SIG_LEVEL, pair = "") }))   # Round 134 (A-122)
  rows <- lapply(rows, function(r) { r$out <- paste0("outcome ", r$out); r }); sk <- vapply(rows, function(r) if (r$ratio) "odds ratio" else r$out, ""); shared <- length(unique(sk)) == 1L   # Round 134 (A-273): outcomes in other units have a scale of their own
  # Round 134 (A-082): odds ratios on a log axis, as in the forest plot; on a linear axis a wide interval lay against the line of no effect
  ax <- function(r, v) if (r$ratio) log(v) else v
  rng <- function(rs) { v <- unlist(lapply(rs, function(r) ax(r, c(r$lo, r$hi, r$b, r$null)))); v <- v[is.finite(v)]; lo <- min(v); hi <- max(v); pad <- (hi - lo) * 0.08 + 1e-9; c(lo - pad, hi + pad) }
  ck <- NULL; if (!is.null(rvc) && nrow(rvc)) { ck <- do.call(rbind, lapply(names(PLAIN_CHECKS), function(k) { m <- rvc$check == PLAIN_CHECKS[[k]] & rvc$pair %in% vapply(uni, function(cx) sprintf("%s -> %s", cx$p$exName, cx$p$outName), ""); if (!any(m)) return(NULL)
      st <- rvc$status[m]; n <- sum(m); nr <- sum(st == "REVIEW"); no <- sum(st == "OK"); nn <- sum(st == "NOT RUN"); na <- sum(st == "NOT APPLICABLE")   # Round 134 (A-228)
      if (identical(k, "direction") && na == n && all(grepl("analysis in the other direction", rvc$reply[m], fixed = TRUE))) return(data.frame(words = PLAIN_CHECK_WORDS[[k]], status = "OK", text = "both directions were analysed", stringsAsFactors = FALSE))
      data.frame(words = PLAIN_CHECK_WORDS[[k]], status = .plain_worst(st), text = if (n == 1L) { w <- unname(c("OK" = if (identical(k, "pleiotropy")) "none found" else "no concern", "REVIEW" = "needs review", "NOT RUN" = "not run", "NOT APPLICABLE" = "not applicable")[st[1]]); if (is.na(w)) tolower(st[1]) else w } else paste(c(if (no) sprintf("%s in %d", if (identical(k, "pleiotropy")) "none found" else "no concern", no), if (nr) sprintf("needs review in %d", nr), if (nn) sprintf("not run in %d", nn), if (na) if (na == n) "not applicable" else sprintf("not applicable in %d", na)), collapse = ", "), stringsAsFactors = FALSE) })) }
  # Round 119 (I-367, Windows package 21 Dec): the title was cut at 68 characters ("...: a Mendelian rando..."); it wraps onto a second line
  ttl0 <- if (nzchar(title)) title else .plain_title(all_uni, .plain_med(med)); ttl <- .wrap_n(ttl0, 68L); if (length(ttl) > 2L && length(pm)) ttl <- strwrap(sprintf("%s and %s: a Mendelian randomization study with %d mediator%s", pm[[1]]$x, pm[[1]]$y, length(.plain_med(med)), if (length(.plain_med(med)) == 1L) "" else "s"), 68L); if (length(ttl) > 3L && !nzchar(title) && (length(pm) || length(all_uni) == 1L)) {   # Round 134 (A-346): both names are shortened; the title ended in the exposure, without the outcome and the kind of study
    sh <- function(z) if (nchar(z) > 78L) paste0(sub("[ ,(]+$", "", substr(z, 1L, 75L)), "...") else z; q <- if (length(pm)) c(pm[[1]]$x, pm[[1]]$y) else c(all_uni[[1]]$p$exName, all_uni[[1]]$p$outName); n <- length(.plain_med(med))
    ttl <- .wrap_n(sprintf("%s and %s: a Mendelian randomization study%s", sh(q[1]), sh(q[2]), if (length(pm)) sprintf(" with %d mediator%s", n, if (n == 1L) "" else "s") else ""), 68L) }
  if (length(ttl) > 4L) ttl <- c(ttl[1:3], cut(paste(ttl[-(1:3)], collapse = " "), 68L)); if (!length(ttl)) ttl <- ""
  tx <- 16 * (length(ttl) - 1L); top <- (if (sim) 44 else 30) + tx
  # Round 134 (A-143): the note under the estimates in lines that fit the page (with estimates and odds ratios together it ran past the right edge), and names without line breaks or tabs
  one_ln <- function(z) trimws(gsub("[[:space:]\u200b]+", " ", z, perl = TRUE)); for (i in seq_along(rows)) rows[[i]]$lab <- one_ln(rows[[i]]$lab)
  nt <- .wrap_n(sprintf("%s with %s%% confidence interval; dashed line: no effect%s; filled square, blue: P below %s; open square, grey: P not below %s.%s", if (all(vapply(rows, function(r) r$ratio, TRUE))) "Odds ratio (log scale)" else if (!any(vapply(rows, function(r) r$ratio, TRUE))) "Estimate" else "Estimate or odds ratio (log scale)",
    .lvl(rows[[1]]$cl), if (shared) "" else if (any(sk == "odds ratio")) " (odds ratios share one scale, every other outcome has its own)" else " (every outcome has its own scale)", format(rows[[1]]$a), format(rows[[1]]$a), { lv <- .mt_level(ctxs); if (is.null(lv)) "" else { k <- sum(vapply(rows, function(r) nzchar(r$pair) && isTRUE(r$p < lv$a), TRUE)); n <- sum(vapply(rows, function(r) nzchar(r$pair), TRUE)); if (n == 1L) sprintf(" The estimate shown %s the level corrected for the %d tests of the study (P below %s).", if (k) "passes" else "does not pass", lv$m, format(signif(lv$a, 3))) else sprintf(" %d of the %d %sestimates shown pass%s the level corrected for the %d tests of the study (P below %s).", k, n, if (length(pm)) "IVW " else "", if (k == 1L) "es" else "", lv$m, format(signif(lv$a, 3))) } }), 118L)
  yE <- top + 6 + dh + 14; eh <- 24 + 34 * length(rows) + 18 + 10 * (length(nt) - 1L); yC <- yE + eh + 8; ch <- if (!is.null(ck) && nrow(ck)) 22 + 15 * nrow(ck) else 0; H <- yC + ch + 30 + if (length(all_uni) > 8L) 12 else 0
  f <- fig_new(W, H); f$alt <- sprintf("Graphical abstract. %s. %sTop: the study design. Middle: the main estimate of %d %s%s%s with %s%% confidence intervals. Bottom: the status of the key checks.",
    ttl0, if (sim) "Simulated data, not for publication. " else "", length(uni), if (length(pm)) "step" else "exposure-outcome pair", if (length(uni) == 1L) "" else "s", if (length(pm)) sprintf(" and the indirect effect through %s", .plain_and(vapply(pm, `[[`, "", "m"))) else "", .lvl(rows[[1]]$cl))
  for (i in seq_along(ttl)) f <- fig_text(f, 12, 18 + 16 * (i - 1L), ttl[i], 12, bold = TRUE); if (sim) f <- fig_text(f, 12, 33 + tx, "SIMULATED DATA: not for publication", 8.5, col = red, bold = TRUE)
  if (!is.null(dg)) f <- fig_embed(f, dg, 10, top, ds)
  x0 <- 16; x1 <- 330; f <- fig_text(f, 12, yE, if (length(pm)) "Main estimates (IVW; indirect effect: product of coefficients)" else "Main estimate (inverse-variance weighted, IVW)", 9.5, bold = TRUE); sr <- lapply(split(rows, factor(sk, unique(sk))), rng);   # Round 134 (A-263): one scale for all odds ratios; with a scale of its own a narrow interval looked as wide as a wide one
   y <- yE + 20
  for (r in rows) { rr <- sr[[if (r$ratio) "odds ratio" else r$out]]; gx <- function(v) x0 + (ax(r, v) - rr[1]) / (rr[2] - rr[1]) * (x1 - x0); yy <- y + 14; col <- if (is.finite(r$p) && r$p < r$a) blue else grey
    f <- fig_text(f, 12, y, r$lab, 8); f <- fig_line(f, rep(gx(r$null), 2), c(yy - 7, yy + 7), col = "#999999", dash = TRUE)
    if (is.finite(r$lo) && is.finite(r$hi)) f <- fig_line(f, c(gx(r$lo), gx(r$hi)), c(yy, yy), col = col, lwd = 1.8)
    if (is.finite(r$b)) f <- fig_pts(f, gx(r$b), yy, col = col, shape = "square", r = 3.4, fill = identical(col, blue))
    f <- fig_text(f, x1 + 10, yy, sprintf("%s %s (%s to %s)", if (r$ratio) "OR" else "estimate", .fnum(r$b), .fnum(r$lo), .fnum(r$hi)), 8); y <- y + 34 }
  for (i in seq_along(nt)) f <- fig_text(f, 12, y + 4 + 10 * (i - 1L), nt[i], 7.5, col = "#555555")
  if (!is.null(ck) && nrow(ck)) { f <- fig_text(f, 12, yC + 6, if (length(uni) > 1L) sprintf(if (length(pm)) "Key checks (over the %d steps estimated by IVW)" else "Key checks (over the %d pairs)", length(uni)) else "Key checks", 9.5, bold = TRUE); yc <- yC + 24
    for (i in seq_len(nrow(ck))) { s <- ck$status[i]; cc <- if (s == "OK") green else if (s == "REVIEW") red else grey
      f <- fig_rect(f, 12, yc - 5, 9, 9, fill = cc, col = cc); f <- fig_text(f, 27, yc, sprintf("%s: %s", ck$words[i], ck$text[i]), 8); yc <- yc + 15 } }
  if (length(all_uni) > 8L) f <- fig_text(f, 12, H - 24, sprintf("The first 8 of %d pairs are shown; the report lists them all.", length(all_uni)), 7.5, col = "#555555")
  f <- fig_text(f, 12, H - 10, sprintf("Genetic associations from %s: consistent with an effect or not, never proof of one.", if (sim) "simulated summary data" else "summary data"), 7.5, col = "#555555")
  f }

# ---- Round 119 (I-154, I-161): citation labels and journal citation styles ----
#' The in-text label of a reference, "Surname Year", with a letter when two references share first author and year (ordered by
#' title, as APA does). GWAS references added at run time are labelled after the fixed list, so the fixed labels never move.
.cite_group <- function(a) grepl("\\b(consortium|lab|group|project|biobank|study|initiative|collaboration|team|network|investigators|alliance|unknown authors)\\b", a, ignore.case = TRUE, perl = TRUE)   # a group, not a person: no initials to strip
.cite_surname <- function(a) { a <- trimws(sub("\\.+$", "", sub(",.*$", "", a %||% ""))); if (.cite_group(a)) return(a); w <- strsplit(a, " ")[[1]]; if (!length(w)) return("Anonymous"); k <- length(w); while (k > 1L && grepl("^[A-Z]{1,4}$", w[k])) k <- k - 1L; paste(w[seq_len(k)], collapse = " ") }
#' Round 119 (I-293): the references whose label is cited in the text, alone ("[Label]") or in a group ("[A; Label]"), so a citation
#' added to a sentence never lacks its entry in the list (the Lloyd-Jones citation of a scale conversion had none).
cited_ref_ids <- function(x, ids = names(REFS)[!startsWith(names(REFS), "gwas_")]) {   # the GWAS references are added by their own rule
  x <- paste(unlist(x), collapse = "\n"); lab <- cite_labels(ids)
  ids[lab %in% trimws(unlist(strsplit(gsub("^\\[|\\]$", "", regmatches(x, gregexpr("\\[[^][]*\\]", x))[[1]]), "[;,]")))]   # Round 134 (A-251): lists with commas too
}
cite_labels <- function(ids = names(REFS)) {
  fixed <- names(REFS)[!startsWith(names(REFS), "gwas_")]; ord <- c(fixed, setdiff(ids, fixed))
  base <- vapply(ord, function(i) paste(.cite_surname(REFS[[i]]$authors), REFS[[i]]$year %||% ""), ""); lab <- base
  suf <- c(letters, paste0(rep(letters, each = 26L), letters)); ttl <- function(k) tolower(vapply(ord[k], function(i) REFS[[i]]$title %||% "", ""))
  for (b in unique(base[duplicated(base)])) { k <- which(base == b); kf <- k[ord[k] %in% fixed]; kf <- kf[order(ttl(kf))]; kd <- k[!ord[k] %in% fixed]; kd <- kd[order(ttl(kd))]
    if (length(kf) >= 2L) lab[kf] <- paste0(b, suf[seq_along(kf)]); start <- if (length(kf) >= 2L) length(kf) else if (length(kf) == 1L) 1L else 0L   # a fixed label never moves for a GWAS reference
    if (length(kd)) lab[kd] <- paste0(b, suf[start + seq_along(kd)]) }
  stats::setNames(lab, ord)[ids] }
.cite_authors <- function(a) { a <- trimws(sub("\\.$", "", a %||% "")); p <- trimws(strsplit(a, ",")[[1]]); etal <- any(p == "et al"); p <- p[p != "et al" & nzchar(p)]; list(names = vapply(p, .cite_surname, ""), full = p, etal = etal) }
#' Citation styles: numbered (in order of first mention; superscript or brackets) or author-year. "default" keeps MR Studio's own
#' bracketed author-year labels and reference list, byte for byte.
CITE_STYLES <- list(default = list(name = "MR Studio default (author and year in brackets)", numbered = FALSE),
  vancouver = list(name = "Vancouver (ICMJE)", numbered = TRUE, sup = FALSE), ama = list(name = "AMA", numbered = TRUE, sup = TRUE),
  nature = list(name = "Nature", numbered = TRUE, sup = TRUE), apa = list(name = "APA 7", numbered = FALSE), harvard = list(name = "Harvard", numbered = FALSE))
.cite_ranges <- function(n) { n <- sort(unique(n)); out <- character(); i <- 1L
  while (i <= length(n)) { j <- i; while (j < length(n) && n[j + 1L] == n[j] + 1L) j <- j + 1L; out <- c(out, if (j - i >= 2L) paste0(n[i], "-", n[j]) else as.character(n[i:j])); i <- j + 1L }
  paste(out, collapse = ",") }
.cite_ay <- function(id, style, lab) { a <- .cite_authors(REFS[[id]]$authors); yr <- sub("^[^0-9]*", "", lab); sep <- if (style == "apa") ", " else " "
  if (!length(a$names)) a$names <- "Anonymous"
  who <- if (length(a$names) == 1L && !a$etal) a$names[1] else if (length(a$names) == 2L && !a$etal) paste(a$names[1], if (style == "apa") "&" else "and", a$names[2]) else paste(a$names[1], "et al.")
  paste0(who, sep, yr) }
#' Rewrites the bracketed author-year citations of texts given in reading order. A group is changed only when every label in it
#' is a reference of this document. Returns the texts and the reference order (cited first, in order of first mention).
cite_apply <- function(x, used, style = "default") {
  st <- CITE_STYLES[[style]] %||% CITE_STYLES$default; lab <- cite_labels(used); map <- stats::setNames(names(lab), lab); ord <- character()
  if (identical(style, "default")) return(list(x = x, order = used))
  yr <- "(?:[0-9]{4}[a-z]{0,2}|n\\.d\\.)"; rx <- sprintf("\\[([A-Z0-9][^][<>\"{};=]{2,400}?%s(?:, [A-Z0-9][^][<>\"{};=]{2,400}?%s)*)\\]", yr, yr)   # only author-year groups are looked at, not code or data brackets
  x <- vapply(x, function(s) { if (is.na(s) || !grepl("[", s, fixed = TRUE)) return(s); m <- gregexpr(rx, s, perl = TRUE); g <- regmatches(s, m)[[1]]; if (!length(g)) return(s)
    rep <- vapply(g, function(gg) { tk <- trimws(strsplit(substr(gg, 2L, nchar(gg) - 1L), ",")[[1]]); if (!length(tk) || !all(tk %in% names(map))) return(gg); ids <- unname(map[tk])
      if (isTRUE(st$numbered)) { ord <<- unique(c(ord, ids)); nn <- .cite_ranges(match(ids, ord)); if (isTRUE(st$sup)) paste0("\002", nn, "\003") else paste0("[", gsub(",", ", ", nn, fixed = TRUE), "]") }
      else paste0("(", paste(vapply(ids, function(i) .cite_ay(i, style, lab[[i]]), ""), collapse = "; "), ")") }, "")
    regmatches(s, m) <- list(rep); s }, "", USE.NAMES = FALSE)
  order <- if (isTRUE(st$numbered)) c(ord, setdiff(used, ord)) else used[order(tolower(vapply(used, function(i) paste(.cite_authors(REFS[[i]]$authors)$names, collapse = " "), "")), vapply(used, function(i) lab[[i]], ""))]
  list(x = x, order = order) }
#' One reference in the chosen style; numbered styles get their number in front.
ref_style_text <- function(id, style = "default", n = NULL, lab = NULL) {
  r <- REFS[[id]]; if (identical(style, "default") || is.null(CITE_STYLES[[style]])) return(ref_text(r))
  nz <- function(v) length(v) == 1L && !is.na(v) && nzchar(as.character(v)); a <- .cite_authors(r$authors); yr <- if (!is.null(lab)) sub("^.* ", "", lab) else r$year %||% ""
  ttl <- sub("\\.\\s*$", "", r$title %||% ""); jn <- if (nz(r$journal)) r$journal else ""; vol <- if (nz(r$vol)) r$vol else ""; pg <- if (nz(r$pages)) r$pages else ""; doi <- if (nz(r$doi)) r$doi else ""
  cap <- function(n, k) if (length(a$full) > n) list(full = a$full[seq_len(k)], etal = TRUE) else list(full = a$full, etal = a$etal)   # Vancouver lists 6 authors, AMA 3 when there are more than 6
  av <- function(z) if (!length(z$full)) "Anonymous." else paste0(paste(z$full, collapse = ", "), if (z$etal) ", et al" else "", "."); au_v <- av(cap(6L, 6L)); au_a <- av(cap(6L, 3L))
  ini <- function(p, sp) { s <- .cite_surname(p); i <- trimws(substring(p, nchar(s) + 1L)); if (!nzchar(gsub("[^A-Z]", "", i)) || .cite_group(p)) return(s); paste0(s, ", ", paste0(strsplit(gsub("[^A-Z]", "", i), "")[[1]], ".", collapse = if (sp) " " else "")) }
  au_x <- function(sp, amp, amp2) { if (!length(a$full)) return("Anonymous."); n <- vapply(a$full, ini, "", sp = sp); if (a$etal) return(paste0(paste(n, collapse = ", "), ", et al.")); if (length(n) == 1L) n else paste0(paste(n[-length(n)], collapse = ", "), amp, n[length(n)]) }
  s <- switch(style,
    vancouver = paste0(au_v, " ", ttl, ". ", if (nzchar(jn)) paste0(jn, ". ") else "", r$year %||% "", if (nzchar(vol)) paste0(";", vol) else "", if (nzchar(pg)) paste0(":", pg) else "", ".", if (nzchar(doi)) paste0(" doi:", doi) else ""),
    ama = paste0(au_a, " ", ttl, ". ", if (nzchar(jn)) paste0(jn, ". ") else "", r$year %||% "", if (nzchar(vol)) paste0(";", vol) else "", if (nzchar(pg)) paste0(":", pg) else "", ".", if (nzchar(doi)) paste0(" doi:", doi) else ""),
    nature = paste0(au_x(TRUE, " & ", ""), " ", ttl, ". ", if (nzchar(jn)) paste0(jn, " ") else "", if (nzchar(vol)) paste0(vol, ", ") else "", if (nzchar(pg)) paste0(pg, " ") else "", "(", r$year %||% "", ").", if (nzchar(doi)) paste0(" https://doi.org/", doi) else ""),
    apa = paste0(au_x(TRUE, ", & ", ""), " (", yr, "). ", ttl, ".", if (nzchar(jn)) paste0(" ", jn, if (nzchar(vol)) paste0(", ", vol) else "", if (nzchar(pg)) paste0(", ", pg) else "", ".") else "", if (nzchar(doi)) paste0(" https://doi.org/", doi) else ""),
    harvard = paste0(au_x(FALSE, " and ", ""), " (", yr, ") ", ttl, ".", if (nzchar(jn)) paste0(" ", jn, if (nzchar(vol)) paste0(", ", vol) else "", if (nzchar(pg)) paste0(", pp. ", pg) else "", ".") else "", if (nzchar(doi)) paste0(" doi:", doi, ".") else ""))
  s <- gsub("\\.\\.", ".", s); if (.has_pmid(r) && identical(style, "vancouver")) s <- paste0(s, if (endsWith(s, ".")) "" else ".", " PMID: ", r$pmid, ".")
  if (!is.null(n)) paste0(n, ". ", s) else s }
#' The superscript marks of numbered styles: Word and HTML set them as superscript, the PDF and plain text show them in brackets.
cite_plain <- function(x) gsub("\003", "]", gsub("\002", "[", x, fixed = TRUE), fixed = TRUE)
cite_html <- function(x) { repeat { y <- gsub("(<[^<>]*?)\002([^<>\003]*)\003", "\\1[\\2]", x, perl = TRUE); if (identical(y, x)) break; x <- y }   # inside a tag (an alt or title) the numbers stay in brackets
  gsub("\003", "</sup>", gsub("\002", "<sup>", x, fixed = TRUE), fixed = TRUE) }

# ---- Round 119 (I-154): journal presets ----
#' Built-in presets carry only what an official author page states (checked on the date given); family presets carry the
#' reference style and the figure widths of the publisher. Limits left NA are for the user to fill in. The user's own list,
#' journal_presets.json in the settings folder, adds presets or replaces a built-in one of the same name.
JOURNAL_PRESETS <- list(
  list(name = "PLOS Medicine", style = "vancouver", abstract_words = 500L, main_words = NA_integer_, display_items = NA_integer_, dpi = 300L, formats = c("TIFF", "EPS"), family = "",
       source = "https://journals.plos.org/plosmedicine/s/submission-guidelines and /s/figures", checked = "2027-01-02", note = "Abstract preferably 300 words or fewer (500 at most); no length limit for the main text. Figures: 300 to 600 dpi, at most 190.5 mm wide and 222.3 mm high, text of 8 to 12 points. A completed STROBE-MR checklist is required as supporting information."),
  list(name = "JAMA Network Open", style = "ama", abstract_words = 350L, main_words = 3000L, display_items = 5L, dpi = NA_integer_, formats = character(), family = "",
       source = "https://jamanetwork.com/journals/jamanetworkopen/pages/instructions-for-authors", checked = "2027-01-02", note = "Structured abstract of at most 350 words; 3000 words of text, not counting the abstract, tables, figures, acknowledgments, references and online-only material; 5 tables and figures in total. At revision, graphs are wanted as vector files (EPS or PDF), not as TIFF or PNG. The page gives no figure width."),
  list(name = "Nature-family journals", style = "nature", abstract_words = NA_integer_, main_words = NA_integer_, display_items = NA_integer_, dpi = NA_integer_, formats = character(), family = "Nature-family",
       source = "https://www.nature.com/nature/for-authors/formatting-guide and /final-submission", checked = "2027-01-02", note = "Word and display limits differ between the journals of this family and are not set here; fill in those of your journal. Width 180 mm for two columns: Nature prints up to 183 mm, Nature Genetics and Nature Communications at most 180 mm. Text in figures 5 to 7 points."),
  list(name = "Cell Press journals", style = "ama", abstract_words = NA_integer_, main_words = NA_integer_, display_items = NA_integer_, dpi = NA_integer_, formats = character(), family = "Cell Press", source = "", checked = "", note = "Not confirmed: the author pages of Cell Press could not be read by MR Studio's check of 2 January 2027. The formatting checklist of Cell Systems asks for superscript reference numbers, so numbers are used here; the form of the list entries differs from it. Check the reference style, the figure widths and the limits on the page of your journal."))
journal_presets_file <- function() file.path(settings_dir(), "journal_presets.json")
# Round 119 (I-154): dpi is capped at 600, since a tall figure at 1200 dpi needs hundreds of MB of memory.
# Round 134 (A-085): the widest and the narrowest figure of a preset; the names and the legends of every figure fit from 75 mm on.
FIG_MM <- c(min = 75L, max = 250L)
.jp_norm <- function(p) { i <- function(v) { v <- suppressWarnings(as.integer(unlist(v)[1])); if (length(v) && !is.na(v) && v > 0L) v else NA_integer_ }
  st <- as.character(unlist(p$style)[1] %||% "default"); if (is.na(st) || !st %in% names(CITE_STYLES)) st <- "default"
  list(name = trimws(as.character(unlist(p$name)[1] %||% "")), style = st, abstract_words = i(p$abstract_words), main_words = i(p$main_words), display_items = i(p$display_items),
       dpi = { d <- i(p$dpi); if (!is.na(d)) min(max(d, 72L), 600L) else NA_integer_ }, width_mm = { w <- i(p$width_mm); if (!is.na(w)) min(max(w, FIG_MM[["min"]]), FIG_MM[["max"]]) else NA_integer_ }, formats = intersect(toupper(as.character(unlist(p$formats))), c("TIFF", "EPS", "PDF", "PNG", "SVG")),
       family = as.character(unlist(p$family)[1] %||% ""), source = as.character(unlist(p$source)[1] %||% ""), checked = as.character(unlist(p$checked)[1] %||% ""), note = as.character(unlist(p$note)[1] %||% ""), user = isTRUE(p$user)) }
journal_presets <- function() {
  own <- tryCatch({ f <- journal_presets_file(); if (file.exists(f)) jsonlite::fromJSON(f, simplifyVector = FALSE) else list() }, error = function(e) list())
  own <- Filter(function(p) nzchar(p$name), lapply(Filter(is.list, own), function(p) { p$user <- TRUE; .jp_norm(p) }))
  bi <- lapply(JOURNAL_PRESETS, .jp_norm); bi <- Filter(function(p) !p$name %in% vapply(own, `[[`, "", "name"), bi)
  c(bi, own) }
journal_preset <- function(name) { if (is.null(name) || !nzchar(name %||% "")) return(NULL); for (p in journal_presets()) if (identical(p$name, name)) return(p); NULL }
#' Saves the user's own presets (a list of named lists); built-in names may be reused to override them.
journal_presets_save <- function(ps) { ps <- Filter(function(p) nzchar(p$name), lapply(ps, .jp_norm)); if (anyDuplicated(vapply(ps, `[[`, "", "name"))) stop("Two presets have the same name.")
  f <- journal_presets_file(); dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE); tmp <- paste0(f, ".tmp")
  if (file.exists(f) && inherits(tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) e), "error")) stop("Your preset file journal_presets.json could not be read, so it was not replaced. Fix or remove it in the settings folder, then save again.")
  writeLines(jsonlite::toJSON(lapply(ps, function(p) { p$user <- NULL; p }), auto_unbox = TRUE, pretty = TRUE, na = "null"), tmp, useBytes = TRUE); if (!isTRUE(file.rename(tmp, f))) { unlink(tmp); stop("The presets could not be saved (the file may be in use).") }; invisible(length(ps)) }
.words <- function(x) { x <- cite_plain(paste(x, collapse = " ")); x <- gsub("\\[[-0-9, ]+\\]", " ", x); length(strsplit(trimws(x), "\\s+")[[1]][nzchar(strsplit(trimws(x), "\\s+")[[1]])]) }
#' The journal check: word counts of the drafted sections against the preset, display items, figure resolution and formats.
#' Round 136 (A-552): figures higher than the text area of an A4 page (247 mm), with their height, read from the SVG files
.tall_figs <- function(d, lim = 247) { f <- list.files(d, "\\.svg$", recursive = TRUE, full.names = TRUE); if (!length(f)) return(character())
  h <- vapply(f, function(x) { t <- paste(readLines(x, n = 3L, warn = FALSE, encoding = "UTF-8"), collapse = " "); m <- regmatches(t, regexec('<svg[^>]* height=["\']([0-9.]+)(pt|px)?["\']', t))[[1]]
    if (length(m) < 2L) return(NA_real_); as.numeric(m[2]) * 25.4 / (if (length(m) > 2L && identical(m[3], "px")) 96 else 72) }, 0)
  k <- is.finite(h) & h > lim; if (!any(k)) character() else sprintf("%s (%d mm)", sub("\\.svg$", "", basename(f[k])), as.integer(round(h[k]))) }
journal_check_text <- function(jp, txt, n_fig, n_tab, tall = character()) {
  wl <- function(lab, n, lim) sprintf("%s: %d words%s", lab, n, if (!is.na(lim)) sprintf(" (journal limit %d%s)", lim, if (n > lim) sprintf(", %d over", n - lim) else "") else "")
  nm <- .words(txt$methods); nr <- .words(txt$results); nl <- .words(txt$limitations); main <- nm + nr + nl
  c(sprintf("Journal preset: %s%s", jp$name, if (nzchar(jp$checked)) sprintf(" (from %s, checked %s)", jp$source, jp$checked) else " (limits entered by you)"),
    sprintf("Reference style: %s.", CITE_STYLES[[jp$style]]$name), if (nzchar(jp$note)) jp$note, "",
    "Word counts of the drafted sections (the Introduction and Discussion you write add to the main text):",
    paste0("  ", c(sprintf("Methods: %d words", nm), sprintf("Results: %d words", nr), sprintf("Limitations: %d words", nl))),
    paste0("  ", wl("Methods, Results and Limitations together", main, jp$main_words)),
    sprintf("  Abstract: MR Studio does not write the abstract, so it is not counted%s.", if (!is.na(jp$abstract_words)) sprintf("; keep it within %d words", jp$abstract_words) else ""), "",
    sprintf("Display items: the report has %d figure%s and %d table%s%s.", n_fig, if (n_fig == 1L) "" else "s", n_tab, if (n_tab == 1L) "" else "s",
            if (!is.na(jp$display_items)) sprintf("; the journal allows %d in the main text, so you can move the rest to the supplement", jp$display_items) else ""),
    sprintf("Figures: %s; PNG at %d dpi%s; PDF and SVG are vector files.", if (!is.na(jp$width_mm)) sprintf("%d mm wide (from the preset; the Word and PDF reports show figures at most 160 mm wide, the page width)", jp$width_mm) else "as wide as chosen on the Publish step", max(300L, jp$dpi %|na|% 300L), if ("TIFF" %in% jp$formats) { if (isFALSE(jp$tiff_ok)) "; TIFF was asked for but this R cannot write TIFF files (see the package notes)" else " and TIFF (LZW) at the same resolution" } else ""),
    if (length(tall)) sprintf("Higher than the text area of an A4 page (247 mm): %s. Choose a larger figure width or fewer methods, or move the figure to the supplement.", paste(tall, collapse = ", ")),
    if (length(jp$formats)) sprintf("The journal lists these figure formats: %s.%s", paste(jp$formats, collapse = ", "), if ("EPS" %in% jp$formats) " Convert the PDF files if EPS is needed." else ""))
}
`%|na|%` <- function(a, b) if (length(a) && !is.na(a)) a else b
#' Applies a citation style to a block list in reading order and rebuilds its reference list in the style's order.
.cite_blocks <- function(bl, used, style) {
  if (identical(style %||% "default", "default") || !length(used)) return(bl)
  slots <- list(); for (i in seq_along(bl)) { b <- bl[[i]]; if (!is.null(b$ref)) next   # every text in reading order: paragraphs, image alt text and table cells
    if (is.character(b$text) && length(b$text) == 1L) slots[[length(slots) + 1L]] <- list(i, "text", NA, NA); if (is.character(b$alt) && length(b$alt) == 1L) slots[[length(slots) + 1L]] <- list(i, "alt", NA, NA)
    if (is.data.frame(b$data)) for (r in seq_len(nrow(b$data))) for (cc in seq_along(b$data)) if (is.character(b$data[[cc]])) slots[[length(slots) + 1L]] <- list(i, "data", r, cc) }
  gv <- function(s) { b <- bl[[s[[1]]]]; if (s[[2]] == "data") b$data[[s[[4]]]][s[[3]]] else b[[s[[2]]]] }
  res <- cite_apply(vapply(slots, gv, ""), used, style)
  for (j in seq_along(slots)) { s <- slots[[j]]; v <- res$x[j]; if (s[[2]] == "text") bl[[s[[1]]]]$text <- v else if (s[[2]] == "alt") bl[[s[[1]]]]$alt <- cite_plain(v) else bl[[s[[1]]]]$data[[s[[4]]]][s[[3]]] <- cite_plain(v) }
  rk <- which(vapply(bl, function(b) !is.null(b$ref), TRUE)); if (!length(rk)) return(bl)
  lab <- cite_labels(used); num <- isTRUE(CITE_STYLES[[style]]$numbered)
  refs <- lapply(seq_along(res$order), function(j) list(type = "p", text = ref_style_text(res$order[j], style, if (num) j else NULL, lab[[res$order[j]]]), ref = res$order[j]))
  c(bl[seq_len(rk[1] - 1L)], refs, bl[-c(seq_len(rk[1] - 1L), rk)]) }
.cite_plain_blocks <- function(bl) lapply(bl, function(b) { if (is.character(b$text) && length(b$text) == 1L) b$text <- cite_plain(b$text); b })
