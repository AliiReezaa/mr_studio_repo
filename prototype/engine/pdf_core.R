# Round 46: the report as PDF, written by R itself from the same blocks as the Word report (no LaTeX, browser or extra program).
# A4 portrait; text is word-wrapped with the device's own font metrics; figures are the PNG files of the package; tables are
# drawn with wrapped cells. cairo_pdf is used where available so that Unicode (beta, squared, arrows) prints correctly.
.pdf_page <- list(w = 8.27, h = 11.69, ml = 0.9, mr = 0.9, mt = 0.85, mb = 0.85)
.pdf_style <- list(title = list(fs = 17, face = 2, after = 10), h1 = list(fs = 13.5, face = 2, before = 10, after = 5), h2 = list(fs = 11.5, face = 2, before = 8, after = 4),
                   p = list(fs = 10, face = 1, after = 6), note = list(fs = 9, face = 3, after = 6, col = "grey30"))

pdf_write <- function(path, blocks) {
  P <- .pdf_page; W <- P$w - P$ml - P$mr; y <- 0; page <- 0L
  open <- if (isTRUE(unname(capabilities("cairo")))) function() grDevices::cairo_pdf(path, width = P$w, height = P$h, onefile = TRUE, family = "sans")
          else function() grDevices::pdf(path, width = P$w, height = P$h, family = "Helvetica", onefile = TRUE)
  if (exists(".fig_metric_reset")) .fig_metric_reset()   # Round 109a: no cached text height from a closed device (report_core.R)
  open(); on.exit(grDevices::dev.off())
  newpage <- function() { grid::grid.newpage(); page <<- page + 1L; y <<- P$mt
    grid::grid.text(as.character(page), x = grid::unit(P$w / 2, "inches"), y = grid::unit(P$mb / 2, "inches"), gp = grid::gpar(fontsize = 8, col = "grey45")) }
  room <- function(h) { if (page == 0L || y + h > P$h - P$mb) newpage() }
  gp <- function(st) grid::gpar(fontsize = st$fs, fontface = st$face, col = st$col %||% "black")
  wrap <- function(txt, st, width) {
    if (!length(txt) || is.na(txt[1])) return(character())   # Round 146 (A-749): an empty text takes no line; it stopped the whole PDF
    words <- strsplit(gsub("\\s+", " ", trimws(txt)), " ", fixed = TRUE)[[1]]; if (!length(words)) return(character())
    grid::pushViewport(grid::viewport(gp = gp(st))); on.exit(grid::popViewport())
    sw <- function(v) grid::convertWidth(grid::stringWidth(v), "inches", valueOnly = TRUE); ww <- sw(words)
    if (any(ww > width)) {   # Round 122 (I-474): a word wider than its cell is split, so it never runs over the next column
      words <- unlist(lapply(seq_along(words), function(i) { x <- words[i]; if (ww[i] <= width) return(x); o <- character()
        while (nchar(x) > 1L && sw(x) > width) { n <- max(1L, sum(sw(vapply(seq_len(nchar(x)), function(j) substr(x, 1L, j), "")) <= width)); o <- c(o, substr(x, 1L, n)); x <- substr(x, n + 1L, nchar(x)) }
        c(o, x) })); words <- words[nzchar(words)]; ww <- sw(words) }
    sp <- grid::convertWidth(grid::stringWidth(" "), "inches", valueOnly = TRUE)
    lines <- character(); cur <- character(); cw <- 0
    for (i in seq_along(words)) { add <- if (length(cur)) sp + ww[i] else ww[i]
      if (length(cur) && cw + add > width) { lines <- c(lines, paste(cur, collapse = " ")); cur <- words[i]; cw <- ww[i] } else { cur <- c(cur, words[i]); cw <- cw + add } }
    c(lines, paste(cur, collapse = " "))
  }
  lh <- function(st) st$fs * 1.38 / 72
  text_block <- function(txt, st) {
    if (!is.null(st$before) && y > P$mt + 0.01) y <<- y + st$before / 72
    for (ln in wrap(txt, st, W)) { room(lh(st)); y <<- y + lh(st)
      grid::grid.text(ln, x = grid::unit(P$ml, "inches"), y = grid::unit(P$h - y + lh(st) * 0.28, "inches"), just = c("left", "bottom"), gp = gp(st)) }
    y <<- y + (st$after %||% 0) / 72
  }
  table_block <- function(d) {
    st <- list(fs = 7.5, face = 1); sh <- list(fs = 7.5, face = 2); d <- as.data.frame(lapply(d, as.character), stringsAsFactors = FALSE, check.names = FALSE)
    # Round 122 (I-474): the column widths come from the measured text: every column fits its longest word (long codes are split), and the
    # rest of the page goes to the columns whose cells would wrap; a wide table gets a smaller type before any word is split
    pad <- 0.04; meas <- function(v, s) { grid::pushViewport(grid::viewport(gp = gp(s))); on.exit(grid::popViewport()); grid::convertWidth(grid::stringWidth(v), "inches", valueOnly = TRUE) }
    dims <- function() { r <- lapply(seq_along(d), function(j) { v <- d[[j]]; v <- unique(v[!is.na(v) & nzchar(v)]); hw <- strsplit(names(d)[j], " ", fixed = TRUE)[[1]]; w <- unique(unlist(strsplit(v, "\\s+")))
        mn <- max(c(0.2, meas(hw[nzchar(hw)], sh), if (length(w)) pmin(meas(w, st), 1.15))); c(min = mn + 2.5 * pad, nat = max(mn, if (length(v)) max(meas(v, st)) else 0) + 2.5 * pad) }); do.call(rbind, r) }
    z <- dims(); while (sum(z[, "min"]) > W && st$fs > 5.6) { st$fs <- st$fs - 0.5; sh$fs <- st$fs; z <- dims() }
    cw <- if (sum(z[, "min"]) >= W) W * z[, "min"] / sum(z[, "min"]) else { more <- pmax(0, z[, "nat"] - z[, "min"]); free <- W - sum(z[, "min"]); if (sum(more) <= free) z[, "nat"] * W / sum(z[, "nat"]) else { sq <- sqrt(more); z[, "min"] + pmin(more, free * sq / sum(sq)) } }
    if (any(cw < z[, "min"] - 1e-6) && sum(z[, "min"]) < W) cw <- z[, "min"] + (W - sum(z[, "min"])) / length(cw)
    row <- function(vals, s, line_above) {
      cells <- lapply(seq_along(vals), function(j) wrap(ifelse(is.na(vals[j]), "", vals[j]), s, cw[j] - 2 * pad)); h <- max(lengths(cells), 1) * lh(s) + 2 * pad
      pg <- page; room(h); if (body && page != pg) { body <<- FALSE; row(names(d), sh, TRUE); body <<- TRUE }   # Round 122 (I-474): the header row again on a new page
      top <- y; x0 <- P$ml
      if (line_above) grid::grid.lines(grid::unit(c(P$ml, P$ml + W), "inches"), grid::unit(P$h - c(top, top), "inches"), gp = grid::gpar(col = "grey60", lwd = 0.5))
      for (j in seq_along(cells)) { for (k in seq_along(cells[[j]])) grid::grid.text(cells[[j]][k], x = grid::unit(x0 + pad, "inches"), y = grid::unit(P$h - top - pad - k * lh(s) + lh(s) * 0.28, "inches"), just = c("left", "bottom"), gp = gp(s)); x0 <- x0 + cw[j] }
      y <<- top + h }
    body <- FALSE; row(names(d), sh, TRUE); body <- TRUE; for (i in seq_len(nrow(d))) row(unlist(d[i, ]), st, TRUE)
    grid::grid.lines(grid::unit(c(P$ml, P$ml + W), "inches"), grid::unit(P$h - c(y, y), "inches"), gp = grid::gpar(col = "grey60", lwd = 0.5)); y <<- y + 8 / 72
  }
  img_h <- function(b) { if (!file.exists(b$file) || !requireNamespace("png", quietly = TRUE)) return(0.3); z <- dim(png::readPNG(b$file, native = TRUE)); min(P$h - P$mt - P$mb, min(W, (b$width_mm %||% 160) / 25.4) * z[1] / z[2]) }
  image_block <- function(b, cap = 0) {   # Phase C speed: a native raster draws the same pixels about 10 times faster
    if (!file.exists(b$file) || !requireNamespace("png", quietly = TRUE)) { text_block("[Figure not available in this PDF; see the figures folder.]", .pdf_style$note); return(invisible()) }
    img <- png::readPNG(b$file, native = TRUE); wi <- min(W, (b$width_mm %||% 160) / 25.4); hi <- wi * dim(img)[1] / dim(img)[2]
    # Round 136 (A-565): a tall figure is made smaller, down to 55% of its size, so that its caption (and a heading before it) stays on the same page
    full <- P$h - P$mt - P$mb; fit <- function(h) { wi <<- wi * h / hi; hi <<- h }
    if (hi > full) fit(full)
    if (hi + 0.1 + cap > full && full - cap - 0.1 >= 0.55 * hi) fit(full - cap - 0.1)
    left <- P$h - P$mb - y - cap - 0.1; if (hi > left && left >= 0.8 * hi) fit(left)
    room(if (hi + 0.1 + cap <= P$h - P$mt - P$mb) hi + 0.1 + cap else hi + 0.05); grid::grid.raster(img, x = grid::unit(P$ml + (W - wi) / 2, "inches"), y = grid::unit(P$h - y, "inches"), width = grid::unit(wi, "inches"), height = grid::unit(hi, "inches"), just = c("left", "top"))
    y <<- y + hi + 6 / 72
  }
  newpage()   # start the first page before any text is measured, so no blank page comes first
  # Round 122 (I-475): a heading stays with what follows it, and a figure with its caption when both fit on one page
  need <- function(b) if (is.null(b)) 0 else switch(b$type, image = img_h(b) + 0.1, table = 0.8, h2 = 0.7, 2 * lh(.pdf_style$p))
  txt_h <- function(b) length(wrap(b$text, .pdf_style[[b$type]], W)) * lh(.pdf_style[[b$type]])
  for (i in seq_along(blocks)) { b <- blocks[[i]]; nx <- if (i < length(blocks)) blocks[[i + 1L]] else NULL
    if (b$type %in% c("h1", "h2")) { st <- .pdf_style[[b$type]]; hh <- (st$before + st$after) / 72 + lh(st); if (y > P$mt + 0.01 && y + hh + need(nx) > P$h - P$mb) newpage() }
    switch(b$type,
      title = text_block(b$text, .pdf_style$title), h1 = text_block(b$text, .pdf_style$h1), h2 = text_block(b$text, .pdf_style$h2),
      p = text_block(b$text, .pdf_style$p), note = text_block(b$text, .pdf_style$note), table = table_block(b$data), image = image_block(b, if (!is.null(nx) && isTRUE(nx$type %in% c("p", "note"))) txt_h(nx) else 0), NULL) }
  invisible(page)   # number of pages written
}
