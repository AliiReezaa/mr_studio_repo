# Round 119 (I-149): reviewer replay viewer. Opens an MR Studio package folder or reproducibility capsule (zip, or the folder it
# was unpacked to) of anyone, without a token: checks every file against SHA256SUMS, reruns every pair's scripts from its saved
# analysis data in a temporary copy, compares each saved estimate with the rerun, and lists the R and package versions used and
# present. Read-only: nothing is written into the opened folder; the report goes to MR Studio's own folder.
VERIFY_TOL <- 1e-8
#' What was opened: a package folder (SHA256SUMS.txt), a capsule zip, or an unpacked capsule or study folder (03_pairs).
verify_source <- function(path) {
  path <- normalizePath(path.expand(as.character(path %||% "")), mustWork = FALSE)
  if (!nzchar(path) || !file.exists(path)) stop("The folder or file was not found. Choose an MR Studio package folder, a reproducibility_capsule.zip or the folder it was unpacked to.", call. = FALSE)
  tmp <- tempfile("mrs-verify-"); dir.create(tmp)
  unz <- function(z, to) { nm <- tryCatch(utils::unzip(z, list = TRUE)$Name, error = function(e) stop("The .zip file could not be read.", call. = FALSE))
    if (any(grepl("(^|[/\\])\\.\\.([/\\]|$)", nm) | grepl("^([/\\]|[A-Za-z]:)", nm))) stop("The .zip file holds paths outside its own folder, so it is not opened.", call. = FALSE)
    dir.create(to, showWarnings = FALSE); utils::unzip(z, exdir = to); to }
  if (!dir.exists(path)) { if (!grepl("\\.zip$", path, ignore.case = TRUE)) stop("Only a folder or a .zip file can be checked.", call. = FALSE)
    cap <- unz(path, file.path(tmp, "capsule")); return(list(kind = "capsule", path = path, root = cap, sums = file.path(cap, "SHA256SUMS.txt"), session = file.path(cap, "SESSION.txt"), pkgs = file.path(cap, "R_PACKAGES.csv"), pairs_root = cap, tmp = tmp)) }
  if (file.exists(file.path(path, "SHA256SUMS.txt"))) { cz <- file.path(path, "reproducibility_capsule.zip"); cap <- if (file.exists(cz)) unz(cz, file.path(tmp, "capsule")) else NULL
    return(list(kind = "package", path = path, root = path, sums = file.path(path, "SHA256SUMS.txt"), session = if (!is.null(cap)) file.path(cap, "SESSION.txt") else "", pkgs = file.path(path, "R_PACKAGES.csv"),
                pairs_root = if (!is.null(cap)) cap else file.path(path, "scripts_and_tables"), capsule_sums = if (!is.null(cap)) file.path(cap, "SHA256SUMS.txt") else "", tmp = tmp)) }
  if (dir.exists(file.path(path, "03_pairs")) || file.exists(file.path(path, "SESSION.txt"))) return(list(kind = "folder", path = path, root = path, sums = file.path(path, "SHA256SUMS.txt"), session = file.path(path, "SESSION.txt"), pkgs = file.path(path, "R_PACKAGES.csv"), pairs_root = path, tmp = tmp))
  stop("This folder is not an MR Studio package or capsule: it has no SHA256SUMS.txt, no reproducibility_capsule.zip and no 03_pairs folder.", call. = FALSE) }
#' Every file against its checksum: verified, changed or missing; files that are not listed are named too.
verify_files <- function(root, sums) {
  if (!nzchar(sums) || !file.exists(sums)) return(data.frame(file = character(), status = character(), stringsAsFactors = FALSE))
  l <- readLines(sums, warn = FALSE, encoding = "UTF-8"); l <- l[nzchar(l)]; h <- sub("^([0-9a-fA-F]{64})\\s+\\*?(.*)$", "\\1", l); f <- sub("^([0-9a-fA-F]{64})\\s+\\*?(.*)$", "\\2", l)
  st <- vapply(seq_along(f), function(i) { p <- file.path(root, f[i]); if (!file.exists(p)) "missing" else if (identical(tolower(sha256_file(p)), tolower(h[i]))) "verified" else "changed" }, "")
  all <- setdiff(list.files(root, recursive = TRUE), c(basename(sums), f)); all <- all[!grepl("^\\.", basename(all))]
  rbind(data.frame(file = f, status = st, stringsAsFactors = FALSE), if (length(all)) data.frame(file = all, status = "not listed", stringsAsFactors = FALSE)) }
#' The pair folders under a root (any folder with 02_scripts and 04_tables).
verify_pairs <- function(root) { if (!dir.exists(root)) return(character()); d <- list.dirs(root, recursive = TRUE); d <- d[dir.exists(file.path(d, "02_scripts")) & dir.exists(file.path(d, "04_tables")) & dir.exists(file.path(d, "01_data"))]
  g <- grepl("(^|/)05_grid/", sub(root, "", d, fixed = TRUE)); c(d[!g], d[g]) }   # the main pairs first, robustness-grid combinations last (Stop after the main pairs still verifies them)
#' One pair: the scripts rerun in a temporary copy, each saved estimate and diagnostic row compared with the rerun.
verify_pair <- function(pair_dir, rscript = default_rscript(), tol = VERIFY_TOL) {
  ids <- sub("_estimates\\.csv$", "", list.files(file.path(pair_dir, "04_tables"), pattern = "_estimates\\.csv$")); ids <- ids[file.exists(file.path(pair_dir, "04_tables", paste0(ids, "_diagnostics.csv")))]
  pid <- basename(pair_dir); if (!length(ids)) return(data.frame(pair = pid, method = "", estimand = "", saved = NA_real_, rerun = NA_real_, rel_diff = NA_real_, status = "no results", note = "", stringsAsFactors = FALSE))
  tmp <- tempfile("replay-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  for (d in c("01_data", "02_scripts")) file.copy(file.path(pair_dir, d), tmp, recursive = TRUE); dir.create(file.path(tmp, "03_console")); dir.create(file.path(tmp, "04_tables"))
  run <- tryCatch(run_in_dir(tmp, run_pair_script(tmp, rscript, "verify_console.txt")), error = function(e) list(status = 1L, console = conditionMessage(e)))
  why <- if (!identical(as.integer(run$status %||% 1L), 0L)) paste(utils::tail(Filter(nzchar, trimws(as.character(run$console %||% ""))), 3), collapse = " | ") else ""
  do.call(rbind, lapply(ids, function(id) { sv <- read_method_results(pair_dir, id); now <- tryCatch(read_method_results(tmp, id), error = function(e) NULL)
    rows <- function(part) { a <- sv[[part]]; if (!NROW(a)) return(NULL); b <- now[[part]]
      lab <- if ("estimand" %in% names(a)) a$estimand else if ("name" %in% names(a)) a$name else rep(part, nrow(a)); val <- if ("estimate" %in% names(a)) "estimate" else if ("value" %in% names(a)) "value" else NA_character_
      do.call(rbind, lapply(seq_len(nrow(a)), function(i) { s <- if (!is.na(val)) suppressWarnings(as.numeric(a[[val]][i])) else NA_real_
        if (is.null(b) || !identical(dim(a), dim(b)) || !identical(names(a), names(b))) return(data.frame(pair = pid, method = id, estimand = lab[i], saved = s, rerun = NA_real_, rel_diff = NA_real_, status = "not verified (the rerun gave no result)", note = why, stringsAsFactors = FALSE))
        d <- tryCatch(.max_rel_diff(b[i, , drop = FALSE], a[i, , drop = FALSE]), error = function(e) Inf); r <- if (!is.na(val)) suppressWarnings(as.numeric(b[[val]][i])) else NA_real_
        data.frame(pair = pid, method = id, estimand = lab[i], saved = s, rerun = r, rel_diff = d, status = if (identical(d, 0)) "verified (identical)" else if (is.finite(d) && d <= tol) "verified (within 1e-8)" else "not verified (differs)", note = why, stringsAsFactors = FALSE) })) }
    rbind(rows("estimates"), rows("diagnostics")) })) }
#' The R and package versions recorded with the package against the ones on this computer.
verify_versions <- function(src) {
  pk <- if (nzchar(src$pkgs %||% "") && file.exists(src$pkgs)) tryCatch(utils::read.csv(src$pkgs, stringsAsFactors = FALSE), error = function(e) NULL) else NULL
  ses <- if (nzchar(src$session %||% "") && file.exists(src$session)) readLines(src$session, warn = FALSE) else character(); rv <- grep("^R version", ses, value = TRUE)[1]
  r <- data.frame(item = "R", used = if (is.na(rv)) "not recorded" else sub("^R version ([0-9.]+).*$", "\\1", rv), present = paste(R.version$major, R.version$minor, sep = "."), stringsAsFactors = FALSE)
  if (!is.null(pk) && nrow(pk) && all(c("package", "version") %in% names(pk))) r <- rbind(r, data.frame(item = pk$package, used = paste0(pk$version, ifelse(!is.na(pk$commit %||% "") & nzchar(pk$commit %||% "") & (pk$commit %||% "") != "NA", paste0(" (", substr(pk$commit, 1, 7), ")"), "")),
    present = vapply(pk$package, function(p) { v <- suppressWarnings(tryCatch(utils::packageDescription(p)$Version, error = function(e) NULL)); if (is.null(v) || (length(v) == 1L && is.na(v))) "not installed" else as.character(v) }, ""), stringsAsFactors = FALSE))
  r$same <- vapply(seq_len(nrow(r)), function(i) if (identical(r$used[i], "not recorded")) NA else identical(sub(" .*$", "", r$used[i]), r$present[i]), TRUE); rownames(r) <- NULL; r }
#' The verdict in words.
verify_est_empty <- function() data.frame(pair = character(), method = character(), estimand = character(), saved = numeric(), rerun = numeric(), rel_diff = numeric(), status = character(), note = character(), stringsAsFactors = FALSE)
verify_summary <- function(files, est, vers, stopped = FALSE) {
  if (!NROW(est)) est <- verify_est_empty()   # a check stopped before the first pair
  nf <- nrow(files); fv <- sum(files$status == "verified"); fb <- sum(files$status %in% c("changed", "missing")); ne <- nrow(est); ev <- sum(startsWith(est$status, "verified")); nd <- sum(!vers$same, na.rm = TRUE)
  ok <- nf > 0L && fb == 0L && ne > 0L && ev == ne && !isTRUE(stopped)
  c(sprintf("%s: %s.", if (ok) "Verified" else "Not verified", if (ok) "every listed file matches its checksum and every saved number was reproduced" else if (isTRUE(stopped)) "the check was stopped before every pair was rerun" else if (!nf) "there is no SHA256SUMS list, so the files could not be checked" else "see the files and numbers marked below"),
    if (nf) sprintf("Files: %d of %d verified%s%s.", fv, sum(files$status != "not listed"), if (fb) sprintf(", %d changed or missing", fb) else "", if (any(files$status == "not listed")) sprintf(", %d not listed in SHA256SUMS", sum(files$status == "not listed")) else "") else "Files: no SHA256SUMS list, so the files could not be checked.",
    "Rerun: each pair's analysis scripts (and any robustness-grid combinations) are rerun; the across-pairs analyses and the figure scripts are checked by checksum only.",
    sprintf("Numbers: %d of %d saved estimates and diagnostics reproduced by rerunning the scripts (tolerance %s relative).", ev, ne, format(VERIFY_TOL)),
    if (nd) sprintf("Versions: %d of %d differ from the ones used (small numeric differences can come from other versions).", nd, nrow(vers)) else "Versions: R and the recorded packages are the same as the ones used.") }
#' The verification report (HTML and a workbook) in MR Studio's own folder, never in the opened one.
verify_write <- function(src, files, est, vers, summ, out_root = file.path(settings_dir(), "verification_reports")) {
  nm <- gsub("[^A-Za-z0-9]+", "_", basename(src$path)); d <- file.path(out_root, sprintf("%s_%s", substr(nm, 1, 60), format(Sys.time(), "%Y%m%d_%H%M%S"))); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  esc <- function(s) gsub("<", "&lt;", gsub("&", "&amp;", as.character(s), fixed = TRUE), fixed = TRUE)
  tb <- function(x) paste0("<table><tr>", paste0("<th>", esc(names(x)), "</th>", collapse = ""), "</tr>", paste0(apply(x, 1, function(r) paste0("<tr>", paste0("<td>", esc(r), "</td>", collapse = ""), "</tr>")), collapse = ""), "</table>")
  html <- paste0("<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>Verification report</title><style>body{font-family:Helvetica,Arial,sans-serif;font-size:13px;margin:24px}table{border-collapse:collapse;margin:8px 0 18px}td,th{border:1px solid #ccc;padding:3px 8px;text-align:left}</style></head><body>",
    "<h1>Verification report</h1><p>Checked: ", esc(basename(src$path)), " (", esc(src$kind), ") on ", esc(format(Sys.time(), "%Y-%m-%d %H:%M")), " with MR Studio ", esc(tryCatch(mrs_version_text(), error = function(e) "")), ".</p>",
    paste0("<p>", esc(summ), "</p>", collapse = ""), "<h2>Numbers</h2>", tb(est), "<h2>Versions</h2>", tb(vers), "<h2>Files</h2>", tb(files), "</body></html>")
  writeLines(html, file.path(d, "verification_report.html"), useBytes = TRUE)
  xlsx_write(file.path(d, "verification_report.xlsx"), list(Summary = data.frame(line = summ, stringsAsFactors = FALSE), Numbers = est, Versions = vers, Files = files))
  d }
