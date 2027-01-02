# Public GWAS from OpenGWAS (Round 12): search the catalogue, download independent instruments for an exposure, look the same variants up in an outcome.
# Uses the public packages ieugwasr and TwoSampleMR, exactly as their documentation describes. The access token is passed to them as an
# argument and is held in memory only: it is never written to a file, to the study folders, to scripts, to logs or to the Data library.
# All network calls go through a "backend" list, so the tests can replace the internet with a simulated OpenGWAS.

OGW_POPS <- c(EUR = "European", EAS = "East Asian", SAS = "South Asian", AFR = "African", AMR = "Admixed American")
OGW_POP_LABELS <- c("European" = "EUR", "East Asian" = "EAS", "South Asian" = "SAS", "African American or Afro-Caribbean" = "AFR", "African" = "AFR",
                    "Hispanic or Latin American" = "AMR")

#' OpenGWAS describes ancestry in words. The clumping reference panels use five codes. Anything else (Mixed, NR, Middle Eastern) has no panel.
ogw_pop_code <- function(label) {
  l <- as.character(label %||% NA_character_)[1]
  if (is.na(l) || !nzchar(l)) return(NA_character_)
  if (l %in% names(OGW_POPS)) return(l)
  if (l %in% names(OGW_POP_LABELS)) return(unname(OGW_POP_LABELS[[l]]))
  NA_character_
}

#' Ancestry as stored for a download: the panel code where one exists, otherwise OpenGWAS's own word (Round 72c: "Mixed" was shown as "?").
.ogw_ancestry <- function(label) { pc <- ogw_pop_code(label); if (is.na(pc)) { l <- as.character(label %||% NA_character_)[1]; if (is.na(l) || !nzchar(l)) "not reported" else l } else pc }

# ---- the access token ----------------------------------------------------------------------------------------------------------------
#' Tidy what the user pasted (spaces, quotes, "Bearer ") and check that it has the shape of a token. Returns NULL when it does not.
ogw_clean_token <- function(x) {
  x <- trimws(as.character(x %||% "")[1], whitespace = "[[:space:]\"']")
  x <- sub("^bearer\\s+", "", x, ignore.case = TRUE)
  x <- gsub("[[:space:]\"']", "", x)
  if (grepl("^[A-Za-z0-9_-]{10,}\\.[A-Za-z0-9_-]{10,}\\.[A-Za-z0-9_-]{10,}$", x)) x else NULL
}
#' What a token says about itself without contacting anyone: its expiry date. Nothing else is read or returned (the account is not shown).
ogw_token_info <- function(tok, now = Sys.time()) {
  out <- list(set = FALSE, valid_shape = FALSE, expires = NA_character_, days_left = NA_real_, expired = NA)
  if (is.null(tok) || !nzchar(tok)) return(out)
  out$set <- TRUE
  parts <- strsplit(tok, ".", fixed = TRUE)[[1]]; if (length(parts) != 3L) return(out)
  out$valid_shape <- TRUE
  pl <- tryCatch({
    x <- chartr("-_", "+/", parts[2]); x <- paste0(x, strrep("=", (4 - nchar(x) %% 4) %% 4))
    jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(x)))
  }, error = function(e) NULL)
  ex <- suppressWarnings(as.numeric(pl$exp))
  if (length(ex) == 1L && is.finite(ex)) {
    t <- as.POSIXct(ex, origin = "1970-01-01", tz = "UTC")
    out$expires <- format(t, "%Y-%m-%d"); out$days_left <- round(as.numeric(difftime(t, now, units = "days")), 1); out$expired <- out$days_left < 0
  }
  out
}

#' The token lives here, in memory, for as long as the engine runs. There is deliberately no function that writes it anywhere.
.ogw_mem <- new.env(parent = emptyenv())
ogw_token_set <- function(tok) { if (is.null(tok)) rm(list = intersect("jwt", ls(.ogw_mem)), envir = .ogw_mem) else assign("jwt", tok, envir = .ogw_mem); invisible(TRUE) }
ogw_token_get <- function() if (exists("jwt", envir = .ogw_mem, inherits = FALSE)) get("jwt", envir = .ogw_mem) else NULL

# ---- Round 118 (I-96): opt-in "Remember on this computer", only in the system's secure store (macOS Keychain, Windows Credential
# Manager). The token never goes on a command line (it is passed on standard input), never into a file, a study, a package or a log.
KC_SERVICE <- "MR Studio OpenGWAS token"; KC_ACCOUNT <- "mrstudio"
# Round 136 (A-465): with a separate settings folder (the tests, a second copy of the app) the remembered token is separate as well. Before,
# "Forget token" there, and every run of the engine tests on a Mac, deleted the token that the user's own MR Studio remembered
kc_service <- function() if (nzchar(Sys.getenv("MRGUI_CONFIG_DIR", ""))) paste(KC_SERVICE, "(separate settings)") else KC_SERVICE
# Round 119 (I-145): no secure store on a lab server: the engines of all lab users run under one system account and would share it
ogw_keychain_kind <- function() if (!is.null(getOption("mrstudio.lab"))) "" else if (identical(.Platform$OS.type, "windows")) "windows" else if (identical(Sys.info()[["sysname"]], "Darwin") && nzchar(Sys.which("security"))) "mac" else ""
# Round 137 (A-580): system2(input = ) of R writes its input to a temporary file first, so the token was in a file for a moment. A pipe writes none.
.kc_pipe <- function(cmd, lines) { p <- pipe(paste(cmd, if (identical(.Platform$OS.type, "windows")) "> NUL 2>&1" else "> /dev/null 2>&1"), "w"); st <- NULL
  tryCatch(writeLines(lines, p), finally = st <- close(p)); if (is.null(st)) 0L else as.integer(st) }
.kc_ps <- function(body, secret = FALSE) { ps <- Sys.which("powershell"); if (!nzchar(ps)) stop("PowerShell was not found.")
  hdr <- paste0("$ErrorActionPreference='Stop'; Add-Type -TypeDefinition @'\nusing System; using System.Runtime.InteropServices; using System.Text;\npublic class MrsCred {\n",
    " [StructLayout(LayoutKind.Sequential, CharSet=CharSet.Unicode)] public struct C { public int Flags; public int Type; public string TargetName; public string Comment; public long LastWritten; public int BlobSize; public IntPtr Blob; public int Persist; public int AttrCount; public IntPtr Attrs; public string Alias; public string User; }\n",
    " [DllImport(\"advapi32.dll\", CharSet=CharSet.Unicode, SetLastError=true)] public static extern bool CredWrite(ref C c, int f);\n",
    " [DllImport(\"advapi32.dll\", CharSet=CharSet.Unicode, SetLastError=true)] public static extern bool CredRead(string t, int type, int f, out IntPtr p);\n",
    " [DllImport(\"advapi32.dll\", CharSet=CharSet.Unicode, SetLastError=true)] public static extern bool CredDelete(string t, int type, int f);\n",
    " [DllImport(\"advapi32.dll\")] public static extern void CredFree(IntPtr p);\n",
    " public static void Put(string t, string s) { byte[] b = Encoding.Unicode.GetBytes(s); C c = new C(); c.Type = 1; c.TargetName = t; c.User = \"", KC_ACCOUNT, "\"; c.Persist = 2; c.BlobSize = b.Length; c.Blob = Marshal.AllocHGlobal(b.Length); Marshal.Copy(b, 0, c.Blob, b.Length); try { if (!CredWrite(ref c, 0)) throw new Exception(\"CredWrite failed\"); } finally { Marshal.FreeHGlobal(c.Blob); } }\n",
    " public static string Get(string t) { IntPtr p; if (!CredRead(t, 1, 0, out p)) return \"\"; try { C c = (C)Marshal.PtrToStructure(p, typeof(C)); return Marshal.PtrToStringUni(c.Blob, c.BlobSize / 2); } finally { CredFree(p); } }\n",
    " public static void Del(string t) { CredDelete(t, 1, 0); }\n}\n'@\n")
  if (secret) return(.kc_pipe("powershell -NoProfile -NonInteractive -Command -", c(strsplit(paste0(hdr, body), "\n")[[1]], "")))
  system2(ps, c("-NoProfile", "-NonInteractive", "-Command", "-"), input = c(strsplit(paste0(hdr, body), "\n")[[1]], ""), stdout = TRUE, stderr = FALSE) }
ogw_keychain_save <- function(tok) {
  k <- ogw_keychain_kind(); if (!nzchar(k)) stop("This computer has no secure store MR Studio can use.")
  if (!grepl("^[A-Za-z0-9._-]+$", tok)) stop("The token has characters a token cannot have.")
  if (k == "mac") { st <- .kc_pipe(paste(shQuote(Sys.which("security")), "-i"), sprintf('add-generic-password -U -a "%s" -s "%s" -w "%s"', KC_ACCOUNT, kc_service(), tok)); if (!identical(as.integer(st), 0L)) stop("The Keychain did not accept the token.") }
  else { .kc_ps(sprintf("[MrsCred]::Put('%s', '%s')", kc_service(), tok), secret = TRUE); if (!identical(ogw_keychain_load(), tok)) stop("The Windows Credential Manager did not accept the token.") }
  invisible(TRUE)
}
ogw_keychain_load <- function() {
  k <- ogw_keychain_kind(); if (!nzchar(k)) return(NULL)
  x <- tryCatch(if (k == "mac") suppressWarnings(system2("security", c("find-generic-password", "-a", KC_ACCOUNT, "-s", shQuote(kc_service()), "-w"), stdout = TRUE, stderr = FALSE)) else .kc_ps(sprintf("[MrsCred]::Get('%s')", kc_service())), error = function(e) character())
  x <- trimws(paste(x, collapse = "")); if (nzchar(x) && grepl("^[A-Za-z0-9._-]+$", x)) x else NULL
}
ogw_keychain_forget <- function() {
  k <- ogw_keychain_kind(); if (!nzchar(k)) return(invisible(FALSE))
  tryCatch(if (k == "mac") suppressWarnings(system2("security", c("delete-generic-password", "-a", KC_ACCOUNT, "-s", shQuote(kc_service())), stdout = FALSE, stderr = FALSE)) else .kc_ps(sprintf("[MrsCred]::Del('%s')", kc_service())), error = function(e) NULL)
  invisible(TRUE)
}
#' At start: a remembered token is read back into memory.
ogw_token_restore <- function() {
  if (!is.null(getOption("mrstudio.lab")) || !is.null(ogw_token_get()) || !isTRUE(tryCatch(settings_read()$ogw_remember, error = function(e) FALSE))) return(invisible(FALSE))
  t <- ogw_keychain_load(); if (is.null(t)) return(invisible(FALSE)); ogw_token_set(t); assign("src", "keychain", envir = .ogw_mem); invisible(TRUE)
}
ogw_token_state <- function() {
  s <- tryCatch(settings_read(), error = function(e) list()); tok <- ogw_token_get()
  c(ogw_token_info(tok), list(remembered = !is.null(tok) && isTRUE(s$ogw_remember), store = ogw_keychain_kind(), entered = s$ogw_entered %||% ""))
}

# ---- certificate file ------------------------------------------------------------------------------------------------------------------
# The bundled R is built on a different computer, and its libcurl remembers that computer's certificate path
# (for example the build machine's work/_temp/build_runtime/ssl/cacert.pem). On the user's machine that file does not exist and every
# https request fails with "Problem with the SSL CA cert". So we choose a certificate file that really exists here, in this order:
# the user's own setting, the file inside the bundled runtime, the operating system's file, and finally a copy shipped with the
# app (engine/certs/cacert.pem). If a request still fails with a certificate error, the next file in the list is tried.
.ogw_ca_state <- new.env(parent = emptyenv())
.ogw_ca_valid <- function(f) {
  if (!length(f) || is.na(f) || !nzchar(f) || !file.exists(f) || dir.exists(f)) return(FALSE)
  if (isTRUE(file.info(f)$size < 1000)) return(FALSE)
  l <- tryCatch(readLines(f, n = 60L, warn = FALSE), error = function(e) character())
  any(grepl("BEGIN CERTIFICATE", l, fixed = TRUE))
}
ogw_ca_candidates <- function() {
  e <- Sys.getenv(c("MRGUI_CA_BUNDLE", "CURL_CA_BUNDLE", "SSL_CERT_FILE", "REQUESTS_CA_BUNDLE"), unset = "")
  rh <- tryCatch(R.home(), error = function(e) "")
  ed <- getOption("mrgui.engine_dir", "")
  unique(c(e[nzchar(e)],
    file.path(rh, "..", "..", "ssl", "cacert.pem"), file.path(rh, "..", "..", "ssl", "cert.pem"),
    file.path(rh, "..", "..", "Library", "ssl", "cacert.pem"), file.path(rh, "..", "..", "etc", "ssl", "cacert.pem"),
    file.path(rh, "..", "..", "..", "ssl", "cacert.pem"), file.path(rh, "..", "..", "..", "Library", "ssl", "cacert.pem"),
    "/etc/ssl/cert.pem", "/private/etc/ssl/cert.pem", "/etc/ssl/certs/ca-certificates.crt",
    "/etc/pki/tls/certs/ca-bundle.crt", "/etc/ssl/ca-bundle.pem", "/etc/pki/tls/cacert.pem",
    if (nzchar(ed)) file.path(ed, "certs", "cacert.pem")))
}
.ogw_ca_apply <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  Sys.setenv(CURL_CA_BUNDLE = path, SSL_CERT_FILE = path)
  # I-403: every OpenGWAS request (downloads, lookups, PheWAS) waits up to NET_CONNECT_S (60 s) for a connection, not httr's 10 s
  if (requireNamespace("httr", quietly = TRUE)) try(httr::set_config(httr::config(cainfo = path, connecttimeout = get0("NET_CONNECT_S", ifnotfound = 60))), silent = TRUE)
  .ogw_ca_state$path <- path
  path
}
ogw_ca_setup <- function(candidates = ogw_ca_candidates(), force = FALSE) {
  if (!force && !is.null(.ogw_ca_state$path)) return(invisible(.ogw_ca_state$path))
  ok <- Filter(.ogw_ca_valid, candidates)
  # Round 136 (A-559): each file once; /etc/ssl/cert.pem and /private/etc/ssl/cert.pem are one file on a Mac, and the search for the next one never ended
  .ogw_ca_state$list <- unique(vapply(ok, normalizePath, "", winslash = "/", mustWork = FALSE, USE.NAMES = FALSE))
  if (!length(ok)) { .ogw_ca_state$path <- ""; return(invisible("")) }
  invisible(.ogw_ca_apply(ok[1]))
}
#' Move to the next usable certificate file (used after a certificate error). FALSE when there is none left.
ogw_ca_next <- function() {
  ogw_ca_setup(); l <- .ogw_ca_state$list %||% character(); cur <- .ogw_ca_state$path %||% ""
  i <- match(cur, l); nx <- if (is.na(i)) l[1] else l[i + 1L]
  if (is.na(nx) || !length(nx)) return(FALSE)
  .ogw_ca_apply(nx); TRUE
}
.ogw_is_cert_error <- function(e) grepl("SSL|certificate|CA cert|trust anchor|peer verification", conditionMessage(e), ignore.case = TRUE)

# ---- talking to OpenGWAS (replaceable for tests) --------------------------------------------------------------------------------------
.ogw_real_backend <- function() { ogw_ca_setup(); list(
  info = function(jwt, id = NULL) as.data.frame(ieugwasr::gwasinfo(id, opengwas_jwt = jwt), stringsAsFactors = FALSE),
  tophits = function(id, p, r2, kb, pop, jwt, clump = 1, force = FALSE) as.data.frame(ieugwasr::tophits(id, pval = p, clump = clump, r2 = r2, kb = kb, pop = pop, force_server = force, opengwas_jwt = jwt), stringsAsFactors = FALSE),
  # Round 123 (I-485): the exposure's own associations of the variants the user listed; no proxies, alleles as OpenGWAS stores them
  assoc = function(snps, id, jwt) as.data.frame(ieugwasr::associations(snps, id, proxies = 0, opengwas_jwt = jwt), stringsAsFactors = FALSE),
  outcome = function(snps, id, proxies, rsq, maf, jwt) as.data.frame(suppressMessages(TwoSampleMR::extract_outcome_data(snps, id, proxies = proxies, rsq = rsq, maf_threshold = maf, opengwas_jwt = jwt)), stringsAsFactors = FALSE),
  # Round 72c: joint clumping on the OpenGWAS server (multivariable sets when no 1000 Genomes panel is installed); returns the kept rsIDs
  clump = function(snps, p, r2, kb, pop, jwt) as.character(ieugwasr::ld_clump(data.frame(rsid = snps, pval = p, stringsAsFactors = FALSE), clump_kb = kb, clump_r2 = r2, pop = pop, opengwas_jwt = jwt)$rsid),
  # Round 49 (FR-106, FR-112): other-trait associations of flagged variants, and their nearest gene from Ensembl VEP (GRCh37, the build of OpenGWAS).
  files = function(id, jwt) ieugwasr::gwasinfo_files(id, opengwas_jwt = jwt),
  phewas = function(snps, p, jwt) as.data.frame(ieugwasr::phewas(snps, pval = p, opengwas_jwt = jwt), stringsAsFactors = FALSE),
  ols = function(q) { r <- httr::GET(ols_query_url(q), httr::add_headers(Accept = "application/json"), httr::timeout(10)); httr::stop_for_status(r); ols_docs(httr::content(r, as = "text", encoding = "UTF-8")) },   # Round 119 (I-132); the app asks without waiting (curl pool)
  annot = function(rsids, build = "GRCh37") ensembl_annotate(rsids, build),   # Round 119 (I-140): nearest gene, distance and biotype of every instrument
  genes = function(rsids) { r <- httr::POST("https://grch37.rest.ensembl.org/vep/human/id", body = list(ids = as.list(rsids)), encode = "json", query = list(nearest = "symbol", pick = 1),
      httr::add_headers(Accept = "application/json"), httr::timeout(60)); httr::stop_for_status(r)
    x <- httr::content(r, as = "parsed", simplifyVector = FALSE)
    data.frame(rsid = vapply(x, function(v) as.character(v$id %||% NA_character_), ""), chr = vapply(x, function(v) as.character(v$seq_region_name %||% NA_character_), ""),
               pos = vapply(x, function(v) as.numeric(v$start %||% NA_real_), 0),
               gene = vapply(x, function(v) { tc <- v$transcript_consequences; ig <- v$intergenic_consequences
                 g <- if (length(tc)) tc[[1]]$gene_symbol %||% unlist(tc[[1]]$nearest)[1] else if (length(ig)) unlist(ig[[1]]$nearest)[1] else NULL; if (is.null(g)) NA_character_ else as.character(g) }, ""),
               stringsAsFactors = FALSE) |> .ogw_intergenic_genes() }) }
#' Round 49: VEP names no gene for an intergenic variant; the closest protein-coding gene within 500 kb (then 2 Mb) is taken from Ensembl's
#' overlap endpoint (distance to the nearer end of the gene), and marked with its distance.
#' Round 119 (I-140): nearest gene, distance (kb, 0 inside the gene), biotype and most severe consequence of each rsID from Ensembl VEP,
#' in batches of 200 (the VEP POST limit), on the GRCh37 server for GRCh37 datasets and the main server for GRCh38. Intergenic variants
#' get the closest protein-coding gene within 500 kb, then 2 Mb (Ensembl overlap endpoint), as the outlier lookup.
ensembl_annotate <- function(rsids, build = "GRCh37") {
  base <- if (grepl("38", build %||% "")) "https://rest.ensembl.org" else "https://grch37.rest.ensembl.org"; rsids <- unique(rsids[grepl("^rs[0-9]+$", rsids)])
  one <- function(ids) { r <- httr::POST(paste0(base, "/vep/human/id"), body = list(ids = as.list(ids)), encode = "json", query = list(nearest = "symbol", pick = 1), httr::add_headers(Accept = "application/json"), httr::timeout(90)); httr::stop_for_status(r)
    x <- httr::content(r, as = "parsed", simplifyVector = FALSE)
    do.call(rbind, lapply(x, function(v) { tc <- v$transcript_consequences; ig <- v$intergenic_consequences; t1 <- if (length(tc)) tc[[1]] else NULL
      g <- if (!is.null(t1)) t1$gene_symbol %||% unlist(t1$nearest)[1] else if (length(ig)) unlist(ig[[1]]$nearest)[1] else NULL
      data.frame(rsid = as.character(v$id %||% NA_character_), chr = as.character(v$seq_region_name %||% NA_character_), pos = as.numeric(v$start %||% NA_real_), gene = if (is.null(g)) NA_character_ else as.character(g),
                 distance_kb = if (!is.null(t1)) round(as.numeric(t1$distance %||% 0) / 1000, 1) else NA_real_, biotype = as.character((t1 %||% list())$biotype %||% NA_character_), consequence = as.character(v$most_severe_consequence %||% NA_character_), protein_change = if (!is.null(t1$amino_acids) && grepl("/", t1$amino_acids)) sprintf("p.%s%s%s", sub("/.*", "", t1$amino_acids), t1$protein_start %||% "", sub(".*/", "", t1$amino_acids)) else NA_character_, stringsAsFactors = FALSE) })) }
  if (!length(rsids)) return(data.frame(rsid = character(), chr = character(), pos = numeric(), gene = character(), distance_kb = numeric(), biotype = character(), consequence = character(), protein_change = character()))
  B <- ens_batched(rsids, one); if (!length(B$parts) && length(B$failed)) stop(B$err %||% "no answer"); d <- do.call(rbind, B$parts)   # Round 119 (I-320): slow connections
  for (i in which(is.na(d$gene) & !is.na(d$chr) & is.finite(d$pos))) for (w in c(5e5, 2e6)) {
    r <- tryCatch(httr::GET(sprintf("%s/overlap/region/human/%s:%d-%d", base, d$chr[i], max(1, round(d$pos[i] - w)), round(d$pos[i] + w)), query = list(feature = "gene", biotype = "protein_coding"), httr::add_headers(Accept = "application/json"), httr::timeout(30)), error = function(e) NULL)
    if (is.null(r) || httr::status_code(r) != 200) break
    g <- httr::content(r, as = "parsed"); if (!length(g)) { if (w == 2e6) d$gene[i] <- "no protein-coding gene within 2 Mb"; next }
    dist <- vapply(g, function(x) max(0, x$start - d$pos[i], d$pos[i] - x$end), 0); k <- which.min(dist); d$gene[i] <- g[[k]]$external_name %||% g[[k]]$id; d$distance_kb[i] <- round(dist[k] / 1000, 1); d$biotype[i] <- g[[k]]$biotype %||% "protein_coding"; break }
  rownames(d) <- NULL; attr(d, "failed") <- B$failed; attr(d, "err") <- B$err; d
}
.ogw_intergenic_genes <- function(d) {
  for (i in which(is.na(d$gene) & !is.na(d$chr) & is.finite(d$pos))) for (w in c(5e5, 2e6)) {
    r <- tryCatch(httr::GET(sprintf("https://grch37.rest.ensembl.org/overlap/region/human/%s:%d-%d", d$chr[i], max(1, round(d$pos[i] - w)), round(d$pos[i] + w)),
                            query = list(feature = "gene", biotype = "protein_coding"), httr::add_headers(Accept = "application/json"), httr::timeout(30)), error = function(e) NULL)
    if (is.null(r) || httr::status_code(r) != 200) break
    g <- httr::content(r, as = "parsed")
    if (!length(g)) { if (w == 2e6) d$gene[i] <- "no protein-coding gene within 2 Mb"; next }
    dist <- vapply(g, function(x) max(0, x$start - d$pos[i], d$pos[i] - x$end), 0); k <- which.min(dist)
    nm <- g[[k]]$external_name %||% g[[k]]$id; d$gene[i] <- sprintf("%s (%s kb away)", nm, format(round(dist[k] / 1000))); break
  }
  d
}
ogw_backend <- function() getOption("mrgui.ogw_backend", .ogw_real_backend())

#' Turn the packages' technical errors into sentences that say what to do. Tokens are removed from any text that is passed on.
ogw_friendly <- function(e) {
  m <- paste(conditionMessage(e), collapse = " "); m <- gsub("\\s+", " ", redact(m, character()))
  detail <- paste0(" Technical detail: ", substr(m, 1, 220))
  if (grepl("Status code from OpenGWAS API: 401|\\b401\\b|must provide a token|token.*(expired|invalid)", m, ignore.case = TRUE))
    return("OpenGWAS did not accept the access token. It may be missing, mistyped or expired (tokens last for a limited time). Create a new token at api.opengwas.io and paste it in Settings.")
  # I-405: ieugwasr's own timeout text lists the allowance among its "Potential reasons", so it read as a used-up allowance (and stopped a
  # ready-list run at once); it is a timeout, said as one, with the slow connection named
  if (grepl("exceeded [0-9]+ seconds and timed out", m))
    return("OpenGWAS took too long to answer, so the request was stopped and nothing was saved. The internet connection may be slow or unstable, or the servers busy. Try again; a download that stopped starts again from the beginning.")
  if (grepl("\\b429\\b|too many|allowance|rate limit", m, ignore.case = TRUE))
    return("OpenGWAS has limited how many requests this token can make for now. Nothing was lost. Wait a while and try again.")
  if (grepl("\\b403\\b|forbidden", m, ignore.case = TRUE)) return("OpenGWAS refused access to this dataset with your token.")
  if (grepl("\\b404\\b|not found", m, ignore.case = TRUE)) return("OpenGWAS does not know this dataset ID. Check the ID, or update the catalogue.")
  if (grepl("\\b5[0-9][0-9]\\b|bad gateway|unavailable|server error", m, ignore.case = TRUE))
    return("OpenGWAS is not answering properly at the moment (a server error on their side). Try again later. Imported files and saved studies still work.")
  if (grepl("timed out|timeout", m, ignore.case = TRUE) && !grepl("resolve host|failed to connect|connection refused", m, ignore.case = TRUE))   # Round 116 (I-17)
    return("OpenGWAS took too long to answer, so the request was stopped and nothing was saved. The internet connection may be slow or unstable, or its servers busy; proxy searches on a dataset with few variants (a genotyping array) are the slowest. Try again later, choose an imputed copy of the same GWAS, or turn proxies off to see how many instruments are found directly.")
  if (grepl("resolve host|could not resolve|timed out|timeout|failed to connect|connection (refused|reset)|ssl|certificate|curl|network|unreachable|cannot open the connection", m, ignore.case = TRUE))
    return(paste0("Cannot reach OpenGWAS. Check the internet connection (it may be slow or unstable, or a firewall or proxy may block it) and try again. Imported files and saved studies still work.", detail))
  paste0("OpenGWAS returned an unexpected answer: ", substr(m, 1, 240))
}
.ogw_do <- function(expr) {
  ex <- substitute(expr); env <- parent.frame()
  repeat {
    r <- tryCatch(list(v = eval(ex, env)), error = function(e) e)
    if (!inherits(r, "error")) return(r$v)
    if (.ogw_is_cert_error(r) && ogw_ca_next()) next
    stop(ogw_friendly(r), call. = FALSE)
  }
}
.ogw_need <- function(jwt, offline = FALSE) {
  if (isTRUE(offline)) stop("Offline mode is on in Settings, so nothing is downloaded. Turn it off to use OpenGWAS.", call. = FALSE)
  if (is.null(jwt) || !nzchar(jwt)) stop("Paste your OpenGWAS access token in Settings first. It is free: create it at api.opengwas.io.", call. = FALSE)
  ti <- ogw_token_info(jwt); if (isTRUE(ti$expired)) stop("The OpenGWAS access token expired on ", ti$expires, ". Create a new one at api.opengwas.io and paste it in Settings.", call. = FALSE)
  invisible(TRUE)
}

# ---- the catalogue ---------------------------------------------------------------------------------------------------------------------
OGW_COLS_CHR <- c("id", "trait", "population", "sex", "build", "author", "consortium", "category", "subcategory", "unit", "note", "pmid")
OGW_COLS_NUM <- c("ncase", "ncontrol", "sample_size", "nsnp", "year", "mr")
ogw_cache_file <- function() file.path(settings_dir(), "opengwas_catalogue.rds")
#' Keep only what the search shows (no personal data is in the catalogue), with every column present and typed.
ogw_tidy_catalogue <- function(d) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  for (k in OGW_COLS_CHR) d[[k]] <- if (k %in% names(d)) fix_uesc(enc2utf8(as.character(d[[k]]))) else NA_character_   # Round 116 (I-38)
  for (k in OGW_COLS_NUM) d[[k]] <- if (k %in% names(d)) suppressWarnings(as.numeric(d[[k]])) else NA_real_
  d <- d[!is.na(d$id) & nzchar(d$id), c(OGW_COLS_CHR, OGW_COLS_NUM), drop = FALSE]
  d <- d[!duplicated(d$id), , drop = FALSE]; rownames(d) <- NULL; d
}
ogw_catalogue_status <- function() {
  f <- ogw_cache_file(); if (!file.exists(f)) return(list(have = FALSE))
  x <- tryCatch(readRDS(f), error = function(e) NULL); if (is.null(x)) return(list(have = FALSE))
  list(have = TRUE, n = nrow(x$data), fetched = x$fetched, age_days = round(as.numeric(difftime(Sys.time(), as.POSIXct(x$fetched, tz = "UTC"), units = "days")), 1))
}
# Round 119 (full speed check): the catalogue read from disk is kept in memory while its file is unchanged (path, size, modification
# and change times); each read took about 0.4 s (readRDS plus the text check) and opening a study read it several times (1.6 s).
.OGW_CAT <- new.env(parent = emptyenv())
.ogw_cat_key <- function(f) { fi <- file.info(f, extra_cols = FALSE); paste(normalizePath(f, winslash = "/"), fi$size, format(as.numeric(fi$mtime), digits = 17), format(as.numeric(fi$ctime), digits = 17)) }
ogw_catalogue_read <- function() { f <- ogw_cache_file(); if (!file.exists(f)) return(NULL)
  key <- .ogw_cat_key(f); if (identical(.OGW_CAT$key, key)) return(.OGW_CAT$d)
  x <- tryCatch(readRDS(f), error = function(e) NULL); if (is.null(x)) return(NULL)
  d <- x$data; ch <- FALSE; for (k in intersect(OGW_COLS_CHR, names(d))) { v <- fix_uesc(d[[k]]); if (!identical(v, d[[k]])) { d[[k]] <- v; ch <- TRUE } }   # Round 116 (I-38)
  if (ch) try({ x$data <- d; tmp <- paste0(f, ".tmp"); saveRDS(x, tmp); file.rename(tmp, f) }, silent = TRUE)   # Round 116 (I-45): the repaired catalogue is saved once
  .OGW_CAT$key <- if (file.exists(f)) .ogw_cat_key(f) else NULL; .OGW_CAT$d <- d
  d }
#' Download the list of all public datasets (about 50 000 rows) and keep it on this computer, so searching is instant and works offline.
ogw_catalogue_update <- function(jwt, offline = FALSE, backend = ogw_backend()) {
  .ogw_need(jwt, offline)
  d <- .ogw_do(backend$info(jwt))
  if (!is.data.frame(d) || !nrow(d)) stop("OpenGWAS returned an empty catalogue. Try again later.", call. = FALSE)
  d <- ogw_tidy_catalogue(d); old <- tryCatch(ogw_catalogue_read(), error = function(e) NULL)   # Round 119 (I-156): the copy before this refresh
  dir.create(settings_dir(), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(ogw_cache_file(), ".tmp"); saveRDS(list(fetched = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"), data = d), tmp); file.rename(tmp, ogw_cache_file())
  nw <- tryCatch({ x <- if (is.null(old)) ogw_newer(NULL, d, NULL) else ogw_newer(old, d, newer_used_ids()); ogw_newer_save(x, first = is.null(old)); nrow(x) }, error = function(e) NA_integer_)
  c(ogw_catalogue_status(), list(n_newer = nw, first = is.null(old)))
}
ogw_kind <- function(ncase) ifelse(is.finite(ncase) & ncase > 0, "binary", "continuous")

# The lower-case search text of every catalogue row, kept while the catalogue is the same (its size, first and last IDs and text lengths).
.OGW_HAY <- new.env(parent = emptyenv())
.ogw_hay <- function(cat) {
  nc <- function(x) sum(nchar(as.character(x)), na.rm = TRUE)
  key <- paste(nrow(cat), cat$id[1], cat$id[nrow(cat)], nc(cat$id), nc(cat$trait), nc(cat$author), nc(cat$consortium), nc(cat$note), nc(cat$pmid), sep = "|")
  if (!identical(.OGW_HAY$key, key)) { .OGW_HAY$val <- list(hay = .ogw_norm_apos(tolower(paste(cat$id, cat$trait, cat$author, cat$consortium, cat$note, cat$pmid))), lid = tolower(cat$id)); .OGW_HAY$key <- key }
  .OGW_HAY$val }
#' Search the saved catalogue. Every word typed must appear in the trait, ID, author, consortium or note. Best matches first, then larger studies.
ogw_search <- function(cat, query, population = "", min_n = 0, mr_only = TRUE, kind = "any", limit = 40L) {
  q <- tolower(trimws(query %||% "")); words <- strsplit(q, "[[:space:]]+")[[1]]; words <- words[nzchar(words)]
  if (is.null(cat)) return(list(rows = data.frame(), total = 0L))
  if (!length(words)) return(list(rows = cat[0, , drop = FALSE], total = 0L))
  hz <- .ogw_hay(cat); hay <- hz$hay   # Round 119 (I-132): "alzheimers" also finds "Alzheimer's"; Phase C speed: built once per catalogue, not per keystroke
  words <- .ogw_norm_apos(words); words <- words[nzchar(words)]
  ok <- rep(TRUE, nrow(cat)); for (w in words) ok <- ok & grepl(w, hay, fixed = TRUE)
  if (nzchar(population %||% "")) { map <- c(OGW_POP_LABELS, stats::setNames(names(OGW_POPS), names(OGW_POPS))); ok <- ok & (unname(map[cat$population]) %in% population) }
  pre <- ok; if (isTRUE(mr_only)) ok <- ok & (cat$mr %in% 1)
  hid_mr <- sum(pre & !ok)   # Round 116 (I-15): how many matches the "flagged for MR" filter hides (most have no flag at all, not a "no")
  if (is.finite(min_n) && min_n > 0) ok <- ok & (is.finite(cat$sample_size) & cat$sample_size >= min_n)
  if (kind %in% c("binary", "continuous")) ok <- ok & (ogw_kind(cat$ncase) == kind)
  exact <- hz$lid == q; ok <- ok | exact   # an exact dataset ID is always shown, whatever the filters
  r <- cat[ok, , drop = FALSE]; total <- nrow(r)
  if (total) {
    tl <- tolower(r$trait %||% ""); score <- 4 * (r$id == query | tolower(r$id) == q) + 3 * (tl == q) + 2 * startsWith(tl, q)
    r <- r[order(-score, -ifelse(is.finite(r$sample_size), r$sample_size, 0)), , drop = FALSE]
  }
  list(rows = utils::head(r, limit), total = total, hidden_mr = hid_mr)
}
ogw_search_payload <- function(res) {
  r <- res$rows
  list(total = res$total, rows = unname(lapply(seq_len(nrow(r)), function(i) {
    x <- as.list(r[i, , drop = FALSE]); x$kind <- ogw_kind(x$ncase); x$pop <- ogw_pop_code(x$population); x[!vapply(x, function(v) length(v) == 1L && (is.na(v) || (is.character(v) && !nzchar(.cmp_known(v)))), TRUE)] })))   # Round 119 (I-238): "NA" text too
}

# ---- Round 119 (I-132): smarter, free dataset search (MR-MAS TraitMatcher idea, without its paid language model) ----
# A. "Did you mean": character trigram similarity (Jaccard) between the query and every distinct trait name in the saved catalogue; no network.
# B. "Also known as": synonyms and lay names from the free EBI Ontology Lookup Service (OLS4, ontology EFO), cached on this computer.
# Nothing is picked automatically: each suggestion only reruns the search, and the analysis always uses the dataset ID the user chooses.
.ogw_norm_apos <- function(s) gsub("['\u2019`]", "", s)
.ogw_tnorm <- function(s) { s <- gsub(" +", " ", trimws(gsub("[^a-z0-9]+", " ", .ogw_norm_apos(tolower(s))))); ifelse(nzchar(s), paste0("  ", s, " "), "") }
.ogw_tri <- function(s) { s <- .ogw_tnorm(s %||% "")[1]; if (!nzchar(s)) return(character()); n <- nchar(s); unique(substring(s, 1:(n - 2), 3:n)) }
.OGW_TRI <- new.env(parent = emptyenv())
ogw_tri_index <- function(cat) {
  key <- paste(nrow(cat), cat$id[1], cat$id[nrow(cat)], sum(nchar(cat$trait), na.rm = TRUE), sum(nchar(cat$id), na.rm = TRUE), sep = "|"); if (identical(.OGW_TRI$key, key)) return(.OGW_TRI$idx)
  tr <- trimws(as.character(cat$trait)); tr <- tr[!is.na(tr) & nzchar(tr)]; lo <- tolower(tr); cnt <- table(lo)
  u <- tr[!duplicated(lo)]; s <- .ogw_tnorm(u); m <- pmax(nchar(s) - 2L, 0L); w <- rep(seq_along(s), m); st <- sequence(m)   # every trigram of every name, in one vectorised pass
  g <- factor(substring(s[w], st, st + 2L)); gi <- as.integer(g); k <- !duplicated(w * (nlevels(g) + 1) + gi); w <- w[k]; gi <- gi[k]
  inv <- split(w, factor(gi, levels = seq_len(nlevels(g)), labels = levels(g)))
  idx <- list(trait = u, n = as.integer(cnt[tolower(u)]), len = tabulate(w, nbins = length(u)), inv = inv)
  .OGW_TRI$key <- key; .OGW_TRI$idx <- idx; idx }
#' Trait names of the catalogue spelled like the query (trigram Jaccard similarity, highest first; ties by the number of datasets).
ogw_fuzzy <- function(cat, query, limit = 6L, min_score = 0.3) {
  none <- data.frame(trait = character(), score = numeric(), n = integer(), stringsAsFactors = FALSE)
  qt <- .ogw_tri(query); if (length(qt) < 3 || is.null(cat) || !nrow(cat)) return(none)
  ix <- ogw_tri_index(cat); h <- unlist(ix$inv[intersect(qt, names(ix$inv))], use.names = FALSE); if (!length(h)) return(none)
  inter <- tabulate(h, nbins = length(ix$trait)); k <- which(inter > 0); s <- inter[k] / (length(qt) + ix$len[k] - inter[k])
  ok <- s >= min_score & tolower(ix$trait[k]) != tolower(trimws(query)); k <- k[ok]; s <- s[ok]; if (!length(k)) return(none)
  o <- utils::head(order(-s, -ix$n[k]), limit)
  data.frame(trait = ix$trait[k[o]], score = round(s[o], 2), n = ix$n[k[o]], stringsAsFactors = FALSE)
}
ols_query_url <- function(q) { p <- list(q = q, ontology = "efo", queryFields = "label,synonym", fieldList = "label,obo_id,synonym", rows = 10, type = "class")
  paste0("https://www.ebi.ac.uk/ols4/api/search?", paste0(names(p), "=", vapply(p, function(v) utils::URLencode(as.character(v), reserved = TRUE), ""), collapse = "&")) }
ols_docs <- function(txt) jsonlite::fromJSON(txt, simplifyVector = FALSE)$response$docs %||% list()
OLS_SOURCE <- "EBI Ontology Lookup Service (OLS4), ontology EFO, fields label and synonym"
ols_cache_file <- function() file.path(settings_dir(), "ols_synonyms.json")
.ols_rank <- function(docs, key) {
  if (!length(docs)) return(list())
  lab <- vapply(docs, function(d) as.character(d$label %||% "")[1], ""); id <- vapply(docs, function(d) as.character(d$obo_id %||% "")[1], "")
  ex <- vapply(docs, function(d) key %in% tolower(as.character(unlist(d$synonym))), TRUE)
  o <- order(!ex, seq_along(docs)); o <- o[nzchar(lab[o]) & tolower(lab[o]) != key]; o <- o[!duplicated(tolower(lab[o]))]
  lapply(utils::head(o, 6L), function(i) list(label = lab[i], term = id[i], exact_synonym = ex[i]))
}
#' Other names of a typed trait from EBI OLS (EFO): terms whose label or synonym matches, exact synonyms first. Cached per query; offline uses the cache only.
ols_aka <- function(query, offline = FALSE, backend = ogw_backend()) {
  key <- tolower(gsub(" +", " ", trimws(query %||% ""))); if (nchar(key) < 3) return(list(terms = list()))
  f <- ols_cache_file(); m <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) else list()
  if (!is.null(m[[key]]) && (length(m[[key]]$terms) || identical(m[[key]]$accessed, format(Sys.Date())))) return(list(terms = m[[key]]$terms %||% list(), accessed = m[[key]]$accessed, cached = TRUE))   # an empty answer is kept for the day only
  if (isTRUE(offline)) return(list(terms = list(), note = "Offline mode is on, so other names were not looked up in EBI OLS; only spelling suggestions from the saved catalogue are shown."))
  if (is.null(backend$ols)) return(list(terms = list()))
  docs <- tryCatch(backend$ols(key), error = function(e) e)
  if (inherits(docs, "error")) return(list(terms = list(), note = paste("EBI OLS could not be reached, so only spelling suggestions from the saved catalogue are shown:", substr(conditionMessage(docs), 1, 120))))
  terms <- .ols_rank(docs, key); day <- format(Sys.Date())
  tryCatch({ m <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list()) else list()   # read again just before writing, so a parallel answer is kept
    m[[key]] <- list(terms = terms, accessed = day, source = OLS_SOURCE); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(f, ".", Sys.getpid(), ".tmp"); jsonlite::write_json(m, tmp, auto_unbox = TRUE, pretty = TRUE, null = "null"); file.rename(tmp, f) }, error = function(e) NULL)   # an unwritable folder only loses the cache, not the answer
  list(terms = terms, accessed = day, cached = FALSE)
}
#' How many catalogue datasets each other name finds with the filters on the screen (the search a click runs); names that find nothing are dropped and counted.
ogw_aka_counts <- function(cat, terms, population = "", min_n = 0, mr_only = FALSE, kind = "any") {
  if (is.null(cat) || !length(terms)) return(list(aka = list(), none = 0L))
  n <- vapply(terms, function(z) as.integer(ogw_search(cat, z$label, population, min_n, mr_only, kind)$total), 0L)
  list(aka = lapply(which(n > 0), function(i) c(terms[[i]], list(n = n[i]))), none = sum(n == 0))
}
#' Spelling suggestions when the search found few datasets (fewer than few); none for a dataset ID or a query under 3 letters.
ogw_suggest <- function(cat, query, total, few = 3L, population = "", min_n = 0, mr_only = FALSE, kind = "any") {
  q <- trimws(query %||% ""); if (is.null(cat) || total >= few || nchar(q) < 3 || grepl("^[A-Za-z0-9]+-[A-Za-z0-9]+-", q)) return(NULL)
  d <- ogw_fuzzy(cat, q, limit = 12L); if (nrow(d)) d$n <- vapply(d$trait, function(x) as.integer(ogw_search(cat, x, population, min_n, mr_only, kind)$total), 0L)   # counted with the screen's filters, as the click will search
  d <- utils::head(d[d$n > 0, , drop = FALSE], 6L); list(did = unname(lapply(seq_len(nrow(d)), function(i) list(trait = d$trait[i], score = d$score[i], n = d$n[i]))))
}
#' The search that led to a downloaded dataset, kept in its source record (never in the report text): what was typed and how the dataset was reached.
ogw_search_record <- function(query = "", typed = "", via = "") {
  q <- trimws(as.character(query %||% "")); ty <- trimws(as.character(typed %||% "")); if (!nzchar(q) && !nzchar(ty)) return(NULL)
  list(query = q, typed = if (nzchar(ty) && !identical(tolower(ty), tolower(q))) ty else NULL, via = if (nzchar(via %||% "")) as.character(via) else "typed search",
       recorded_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
}

# ---- Round 119 (I-137): ready exposure lists (proteins, metabolites, immune cells, gut microbes) as fixed, versioned lists of OpenGWAS IDs ----
# Built once per version by make_exposure_lists.R from a saved catalogue by fixed rules (one ID batch or one paper per list); the app only reads them,
# so every study that uses version 1 of a list uses the same IDs. The files' sha256 are checked when they are read.
EXPOSURE_LISTS <- list(version = "1", file = "exposure_lists_v1.csv", index = "exposure_lists_v1_index.csv", sha256 = "f4cad0f6e757777c32bc08adfd07e07a9d1ab7641499327b4b1602b3c0d64f6f", sha256_index = "0cbb514dec72a6412dd4210f6eff399aeb5879c1fbc837259ab9e99b11c1e814")
.EXL <- new.env(parent = emptyenv())
exposure_lists_dir <- function() file.path(getOption("mrgui.engine_dir", getOption("mrstudio.engine_dir", if (exists("args_dir")) args_dir else "prototype/engine")), "data", "exposure_lists")
.exl_sha <- function(f) digest::digest(file = f, algo = "sha256")   # digest is required, as for the liftover chain file: the check is never skipped
#' The lists' index (one row per list: name, group, rule, version, catalogue date, size); the members of one list.
exposure_lists <- function() {
  if (!is.null(.EXL$index)) return(.EXL$index)
  f <- file.path(exposure_lists_dir(), EXPOSURE_LISTS$index); m <- file.path(exposure_lists_dir(), EXPOSURE_LISTS$file)
  if (!file.exists(f) || !file.exists(m)) stop("The ready exposure lists are missing from this installation.", call. = FALSE)
  s <- c(.exl_sha(f), .exl_sha(m)); if (!identical(s, c(EXPOSURE_LISTS$sha256_index, EXPOSURE_LISTS$sha256))) stop("The ready exposure lists of this installation do not match version ", EXPOSURE_LISTS$version, " (checksum). Reinstall MR Studio.", call. = FALSE)
  .EXL$members <- utils::read.csv(m, stringsAsFactors = FALSE, colClasses = "character", encoding = "UTF-8"); .EXL$index <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character", encoding = "UTF-8"); .EXL$index }
exposure_list_members <- function(key) { exposure_lists(); z <- .EXL$members[.EXL$members$list_key == key, , drop = FALSE]; if (!nrow(z)) stop("No ready list is called ", key, ".", call. = FALSE)
  z$sample_size <- suppressWarnings(as.numeric(z$sample_size)); z$nsnp <- suppressWarnings(as.numeric(z$nsnp)); z }
#' Keep each list used, its version, the IDs ticked and, after the downloads, the IDs used and those that failed, in the study
#' (01_study_plan/exposure_list.json, one record per list); the package's Methods cite them.
.exl_file <- function(study_dir) file.path(study_dir, "01_study_plan", "exposure_list.json")
exposure_list_read <- function(study_dir) { f <- .exl_file(study_dir); if (!file.exists(f)) return(NULL)
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL); if (is.null(x)) return(NULL)
  if (!is.null(x$list_key)) x <- list(lists = list(x)); x$lists }
.exl_save <- function(study_dir, recs) {
  rel <- file.path("01_study_plan", "exposure_list.json"); dir.create(file.path(study_dir, "01_study_plan"), recursive = TRUE, showWarnings = FALSE)
  atomic_write_text(file.path(study_dir, rel), jsonlite::toJSON(list(lists = unname(recs)), auto_unbox = TRUE, pretty = TRUE, null = "null")); tryCatch(manifest_register(study_dir, rel, role = "exposure_list"), error = function(e) NULL); invisible(recs) }
exposure_list_record <- function(study_dir, key, ids) {
  ix <- exposure_lists(); L <- ix[ix$list_key == key, , drop = FALSE]; if (!nrow(L)) stop("No ready list is called ", key, ".", call. = FALSE)
  mem <- exposure_list_members(key); ids <- unique(as.character(unlist(ids))); if (!length(ids)) stop("Tick at least one exposure of the list.", call. = FALSE)
  bad <- setdiff(ids, mem$id); if (length(bad)) stop(sprintf("%d of the ticked IDs are not in the list %s.", length(bad), L$list_name), call. = FALSE)
  rec <- list(list_key = key, list_name = L$list_name, group = L$group, rule = L$rule, version = L$version, catalogue_fetched = L$catalogue_fetched, n_list = as.integer(L$n), n_ticked = length(ids), ids = as.list(ids),
              status = "downloading", used = list(), failed = list(), sha256 = EXPOSURE_LISTS$sha256, recorded_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  recs <- Filter(function(r) !identical(r$list_key, key), exposure_list_read(study_dir) %||% list()); .exl_save(study_dir, c(recs, list(rec))); invisible(rec)
}
#' After the downloads: the IDs actually used (downloaded or already in the library) and those that failed, with the reason.
exposure_list_finish <- function(study_dir, key, used, failed = list(), stopped = FALSE) {
  recs <- exposure_list_read(study_dir) %||% list(); k <- which(vapply(recs, function(r) identical(r$list_key, key), TRUE)); if (!length(k)) return(invisible(NULL))
  r <- recs[[k[1]]]; r$used <- as.list(unique(as.character(unlist(used)))); r$failed <- unname(failed); r$status <- if (isTRUE(stopped)) "stopped" else "done"; r$finished_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  recs[[k[1]]] <- r; .exl_save(study_dir, recs); invisible(r) }
#' Whether a failed download should stop the rest of a ready-list run. A dataset's own problem (no instrument, too few, unknown ID) never does;
#' a rejected or expired token and the request allowance stop at once (every later request would fail too); no connection, a timeout or a
#' server error stop after three in a row. Returns the new count of consecutive connection failures and the reason to stop ("" to go on).
EXL_HALT_NOW <- "did not accept the access token|token expired|access token in Settings|limited how many requests"
EXL_HALT_RUN <- "Cannot reach OpenGWAS|took too long to answer|not answering properly"
exl_halt <- function(msg, run = 0L) {
  if (grepl(EXL_HALT_NOW, msg, ignore.case = TRUE)) return(list(run = 0L, halt = paste("Stopped: every later request would fail the same way.", msg)))
  if (grepl(EXL_HALT_RUN, msg, ignore.case = TRUE)) { run <- run + 1L; return(list(run = run, halt = if (run >= 3L) paste("Stopped after three connection failures in a row:", msg) else "")) }
  list(run = 0L, halt = "") }
#' The Methods sentences for a study whose exposures came from ready lists (one per list).
exposure_list_text <- function(recs) { if (is.null(recs) || !length(recs)) return(character()); if (!is.null(recs$list_key)) recs <- list(recs)
  vapply(recs, function(rec) { used <- length(rec$used %||% list()); nt <- as.integer(rec$n_ticked); fin <- !identical(rec$status %||% "downloading", "downloading")
    n_use <- if (fin) used else nt
    paste0(sprintf("The exposures included %d of the %d datasets of MR Studio's ready list \"%s\" (version %s), a fixed list of OpenGWAS dataset IDs chosen by one rule (%s) from the OpenGWAS catalogue as downloaded on %s",
                   n_use, as.integer(rec$n_list), rec$list_name, rec$version, rec$rule, substr(rec$catalogue_fetched %||% "", 1, 10)),
           if (fin && length(rec$failed %||% list())) sprintf("; %d ticked dataset%s could not be downloaded", length(rec$failed), if (length(rec$failed) == 1) "" else "s") else "",
           if (fin && nt - used - length(rec$failed %||% list()) > 0) sprintf("; %d %s not downloaded because the downloads were stopped", nt - used - length(rec$failed %||% list()), if (nt - used - length(rec$failed %||% list()) == 1) "was" else "were") else "",
           "; the IDs are listed in exposure_list.json.") }, "") }

# ---- Round 119 (I-151): comparison of several catalogue datasets for one trait, with a fixed-rule suggestion; the user chooses ----
OGW_CMP_RULES <- c("1. No sign of sample overlap with the dataset already chosen for the other side of this study or with the datasets already in your Data library (same OpenGWAS dataset, both UK Biobank, same consortium, or same first author and year).",
                   "2. The same ancestry as most datasets in your Data library (skipped when the library is empty).",
                   "3. Genome-wide coverage: at least 1,000,000 variants (fewer suggests a targeted array, for example Metabochip or Immunochip).",
                   "4. The larger effective sample size (cases and controls: 4 / (1 / cases + 1 / controls); a continuous trait: N). When the catalogue does not state both the cases and the controls of a case-control trait, or does not say which kind of trait it is, the effective N is unknown and ranks after every known value.",
                   "5. The more recent study.")
.cmp_lab <- function(r) { s <- r$source %||% list(); f <- r$facts %||% list()
  if (identical(s$type, "opengwas")) paste0(s$trait %||% r$trait, " (", s$id, ")") else paste0(f$source_trait %||% s$trait %||% r$trait %||% "dataset", " (", basename(r$original$file %||% r$trait %||% ""), ")") }
# Round 119 (I-221): N stands in for the effective N only for a continuous trait (a unit is stated and it is not an odds ratio). For a
# case-control trait with cases or controls missing, or a trait of unknown kind, N overstates the power, so the effective N is unknown.
# Round 119 (I-237): the catalogue's category (Continuous, Binary, Disease) decides first; many continuous GWAS Catalog sets state no unit
# Round 119 (I-221 kept): a stated unit that is not an odds scale (SD, kg) marks a continuous trait even when the category is "Disease"
# (OpenGWAS files scored traits there); "Continuous" or "Binary" as the category decide first
.cmp_continuous <- function(unit, category = NA) { k <- .cmp_known(category)
  if (grepl("continuous", k)) return(TRUE); if (grepl("binary|case", k)) return(FALSE)
  u <- .cmp_known(unit); if (nzchar(u)) return(!grepl("odds|log ?or\\b|binary|case", u))
  FALSE }
.cmp_neff <- function(nc, nco, n, unit = NA, category = NA) ifelse(is.finite(nc) & nc > 0 & is.finite(nco) & nco > 0, 4 / (1 / nc + 1 / nco), ifelse(is.finite(n) & .cmp_continuous(unit, category), n, NA_real_))
#' Round 119 (I-237): a catalogue field for the screen: NA when it is a placeholder ("NA", "Not reported", ...), so no "NA" is shown.
.cmp_na <- function(v) if (nzchar(.cmp_known(v))) as.character(unlist(v))[1] else NA
# Round 119 (I-220): a missing catalogue entry (NA, the text "NA", empty, "not stated", "unknown") never counts as the same consortium or author
.cmp_known <- function(v) { v <- tolower(trimws(as.character(unlist(v))[1])); if (!length(v) || is.na(v) || v %in% c("", "na", "n/a", "nan", "null", "none", "not stated", "not reported", "unknown", "-", "?")) "" else v }
.cmp_auth <- function(author, year) { a <- .cmp_known(author); y <- .cmp_known(year); if (nzchar(a) && nzchar(y)) paste(a, y) else "" }
#' Several catalogue datasets side by side (N, cases and controls, ancestry, sex, build, year, variants, consortium, unit) with the signs of
#' sample overlap with the Data library and a suggestion from fixed rules, each reason shown. Nothing is chosen for the user.
ogw_compare <- function(cat, ids, lib = list(), other = character(), other_role = "outcome") {
  ids <- unique(as.character(unlist(ids))); d <- cat[match(ids, cat$id), , drop = FALSE]; d <- d[!is.na(d$id), , drop = FALSE]
  if (nrow(d) < 2) stop("Tick at least two datasets to compare.", call. = FALSE)
  lib <- Filter(function(r) !isFALSE(r$usable_in_runs), lib)
  lx <- lapply(lib, function(r) { s <- r$source %||% list(); f <- r$facts %||% list()
    list(trait = r$trait %||% "", lab = .cmp_lab(r), id = if (identical(s$type, "opengwas")) s$id else NA_character_, ukb = isTRUE(f$ukb) || identical(f$ukb, "yes") || grepl("^ukb-", s$id %||% ""),
         cons = .cmp_known(s$consortium %||% ""), auth = .cmp_auth(s$author %||% "", s$year %||% ""), anc = as.character(f$ancestry %||% ogw_pop_code(s$population %||% "")) ) })
  ancs <- vapply(lx, function(z) z$anc %||% "", ""); ancs <- ancs[nzchar(ancs) & ancs %in% names(OGW_POPS)]
  lib_anc <- if (length(ancs)) names(sort(table(ancs), decreasing = TRUE))[1] else NA_character_
  rows <- lapply(seq_len(nrow(d)), function(i) { x <- d[i, , drop = FALSE]; ukb <- .ogw_is_ukb(as.list(x)); cons <- .cmp_known(x$consortium %||% ""); au <- .cmp_auth(x$author %||% "", x$year %||% "")
    risk <- unlist(lapply(lx, function(z) c(if (z$trait %in% other && (identical(z$id, x$id) || (ukb && z$ukb) || (nzchar(cons) && identical(cons, z$cons)) || (nzchar(au) && identical(au, z$auth))))
        paste0("Overlaps the ", other_role, " already chosen for this study (sample overlap biases two-sample MR):", " ", z$lab), if (identical(z$id, x$id)) paste("Already in your library:", z$lab),
      if (ukb && z$ukb && !identical(z$id, x$id)) paste("Both include UK Biobank:", z$lab),
      if (nzchar(cons) && identical(cons, z$cons) && !identical(z$id, x$id)) paste("Same consortium:", z$lab),
      if (nzchar(au) && identical(au, z$auth) && !identical(z$id, x$id)) paste("Same first author and year:", z$lab))))
    anc <- ogw_pop_code(x$population)
    list(id = x$id, trait = x$trait, n = x$sample_size, ncase = x$ncase, ncontrol = x$ncontrol, neff = round(.cmp_neff(x$ncase, x$ncontrol, x$sample_size, x$unit, if ("category" %in% names(x)) x$category else NA)),
         ancestry = anc, population = .cmp_na(x$population), sex = .cmp_na(x$sex), build = .cmp_na(x$build), year = x$year, nsnp = x$nsnp, consortium = if (nzchar(cons)) x$consortium else NA, author = if (nzchar(.cmp_known(x$author))) x$author else NA, unit = .cmp_na(x$unit), continuous = .cmp_continuous(x$unit, if ("category" %in% names(x)) x$category else NA), mr = x$mr,
         ukb = ukb, risks = as.list(unique(risk)), anc_match = if (is.na(lib_anc) || !nzchar(.cmp_known(anc))) NA else identical(anc, lib_anc), genome_wide = if (is.finite(x$nsnp)) x$nsnp >= 1e6 else NA) })
  k1 <- vapply(rows, function(r) length(r$risks), 0L); k2 <- vapply(rows, function(r) if (isTRUE(r$anc_match)) 0L else if (is.na(r$anc_match)) 0L else 1L, 0L)
  k3 <- vapply(rows, function(r) if (isTRUE(r$genome_wide)) 0L else if (is.na(r$genome_wide)) 1L else 2L, 0L)
  k4 <- -vapply(rows, function(r) as.numeric(r$neff %||% NA), 0); k4[!is.finite(k4)] <- Inf   # Round 119 (I-221): unknown after every known value
  k5 <- -vapply(rows, function(r) as.numeric(r$year %||% NA), 0); k5[!is.finite(k5)] <- 0
  o <- order(k1, k2, k3, k4, k5); for (j in seq_along(o)) rows[[o[j]]]$rank <- j
  b <- o[1]; s <- o[2]; why <- character()
  if (k1[b] == 0 && length(lx)) why <- c(why, if (k1[s] > 0) "it shows no sign of sample overlap with your library, unlike the next one" else "it shows no sign of sample overlap with your library")
  if (k1[b] > 0) why <- c(why, "every dataset shows a sign of sample overlap with your library, so this one has the fewest; check whether the samples really overlap")
  if (!is.na(lib_anc) && k2[b] == 0) why <- c(why, paste0("its ancestry (", rows[[b]]$ancestry, ") matches most of your library"))
  if (k3[b] == 0) why <- c(why, sprintf("it covers the genome (%s variants)", format(rows[[b]]$nsnp, big.mark = ",", scientific = FALSE)))
  if (is.finite(rows[[b]]$neff %||% NA)) why <- c(why, sprintf("its effective sample size is %s%s", format(rows[[b]]$neff, big.mark = ",", scientific = FALSE), if (k4[b] < k4[s] && is.finite(k4[s])) paste0(", against ", format(-k4[s], big.mark = ",", scientific = FALSE), " for the next one") else if (k4[b] < k4[s]) ", while the next one's effective sample size is unknown" else ""))
  tie <- all(c(k1[b], k2[b], k3[b], k4[b], k5[b]) == c(k1[s], k2[s], k3[s], k4[s], k5[s]))
  # Round 119 (I-222): an overlap sign that every dataset shares (for example the outcome already chosen) is shown once above the table,
  # and each cell keeps only its own signs; the ranking above still counts every sign
  shared <- Reduce(intersect, lapply(rows, function(r) unlist(r$risks))); if (is.null(shared)) shared <- character()
  for (j in seq_along(rows)) rows[[j]]$risks_own <- as.list(setdiff(unlist(rows[[j]]$risks), shared))
  list(rows = rows, lib_n = length(lx), lib_ancestry = lib_anc, rules = as.list(OGW_CMP_RULES), shared_risks = as.list(shared),
       suggestion = list(id = rows[[b]]$id, trait = rows[[b]]$trait, tie = tie, reasons = as.list(why),
                         text = if (tie) "The fixed rules cannot separate the top datasets; choose by the paper (phenotype definition, covariates, quality control)." else paste0("Suggested by the fixed rules: ", rows[[b]]$trait, " (", rows[[b]]$id, "), because ", paste(why, collapse = "; "), ". You choose: the suggestion picks nothing.")))
}

#' The searches behind the OpenGWAS datasets a study uses, kept in the study (01_study_plan/dataset_searches.json), never in the report text.
dataset_searches_save <- function(study_dir, ids, root = studies_root()) {
  ids <- unique(sub("^lib:", "", grep("^lib:", as.character(unlist(ids)), value = TRUE)))
  rows <- Filter(Negate(is.null), lapply(ids, function(n) { s <- .lib_recipe0(n, root)$source; if (is.null(s) || !identical(s$type, "opengwas")) return(NULL)
    list(dataset = n, id = s$id, trait = s$trait, search = s$search %||% list(query = NULL, note = "downloaded before searches were recorded, or reached without a search")) }))
  if (!length(rows)) return(invisible(NULL))
  rel <- file.path("01_study_plan", "dataset_searches.json"); dir.create(file.path(study_dir, "01_study_plan"), recursive = TRUE, showWarnings = FALSE)
  atomic_write_text(file.path(study_dir, rel), jsonlite::toJSON(list(note = "How each OpenGWAS dataset was found. The analysis uses the dataset ID; the words searched are kept for the record only.", datasets = rows), auto_unbox = TRUE, pretty = TRUE, null = "null"))
  tryCatch(manifest_register(study_dir, rel, role = "dataset_search"), error = function(e) NULL); invisible(rows)
}

# ---- downloads -------------------------------------------------------------------------------------------------------------------------
# Round 146 (A-735): a trait name that is too long ends at a whole word and never inside brackets ("Hair colour", not "Hair colour (natura").
# whole = FALSE gives the names of earlier versions, which the datasets saved by them still have.
.ogw_label <- function(trait, id, lim = 60L, whole = TRUE) {
  suffix <- paste0(" (", id, ")"); k <- max(8L, lim - nchar(suffix)); x <- substr(trait, 1L, k)
  if (whole && nchar(trait) > k) {
    y <- if (grepl("^\\s", substring(trait, k + 1L))) x else sub("\\s+\\S*$", "", x)
    if (lengths(regmatches(y, gregexpr("(", y, fixed = TRUE))) > lengths(regmatches(y, gregexpr(")", y, fixed = TRUE)))) y <- sub("\\s*\\([^()]*$", "", y)
    y <- sub("[\\s,;:(-]+$", "", y, perl = TRUE); if (nchar(y) >= 4L) x <- y }
  clean_study_name(paste0(x, suffix))
}
.ogw_build <- function(b) if (grepl("38", b %||% "")) "38" else "37"
.ogw_n <- function(x) if (length(x) == 1L && is.finite(suppressWarnings(as.numeric(x)))) as.numeric(x) else ""
.ogw_is_ukb <- function(meta) grepl("^ukb-", meta$id %||% "") || grepl("uk biobank|ukbiobank", paste(meta$consortium, meta$author, meta$note), ignore.case = TRUE)
.ogw_versions <- function() list(ieugwasr = as.character(utils::packageVersion("ieugwasr")), TwoSampleMR = as.character(utils::packageVersion("TwoSampleMR")))

#' One row of catalogue information for a dataset ID (from the saved catalogue when it is there, else asked from OpenGWAS).
ogw_meta <- function(id, jwt, backend = ogw_backend()) {
  cat <- ogw_catalogue_read(); m <- if (!is.null(cat)) cat[cat$id == id, , drop = FALSE] else NULL
  if (is.null(m) || !nrow(m)) { d <- .ogw_do(backend$info(jwt, id)); m <- if (is.data.frame(d) && nrow(d)) ogw_tidy_catalogue(d) else NULL }
  if (is.null(m) || !nrow(m)) stop("OpenGWAS does not know a dataset with the ID \"", id, "\".", call. = FALSE)
  as.list(m[1, , drop = FALSE])
}

.ogw_clean_rows <- function(d, what) {
  n0 <- nrow(d); d$ea <- toupper(as.character(d$ea)); d$oa <- toupper(as.character(d$oa))
  bad_allele <- !(grepl("^[ACGT]$", d$ea) & grepl("^[ACGT]$", d$oa)); bad_num <- !(is.finite(d$beta) & is.finite(d$se) & d$se > 0)
  no_id <- is.na(d$snp) | !nzchar(d$snp)
  ok_ <- !bad_allele & !bad_num & !no_id; dup <- rep(FALSE, n0); dup[ok_] <- duplicated(d$snp[ok_])   # Round 128 (A-011): among the usable rows
  keep <- !bad_allele & !bad_num & !no_id & !dup
  w <- character()
  if (any(bad_allele)) w <- c(w, sprintf("%d %s dropped: not single-letter SNPs (insertions or deletions).", sum(bad_allele), if (sum(bad_allele) == 1) "variant was" else "variants were"))
  if (any(bad_num & !bad_allele)) w <- c(w, sprintf("%d %s dropped: missing or non-positive standard error or effect.", sum(bad_num & !bad_allele), if (sum(bad_num & !bad_allele) == 1) "variant was" else "variants were"))
  if (any(dup & !bad_allele & !bad_num)) w <- c(w, sprintf("%d repeated %s dropped.", sum(dup & !bad_allele & !bad_num), if (sum(dup & !bad_allele & !bad_num) == 1) "variant was" else "variants were"))
  list(d = d[keep, , drop = FALSE], warnings = w, dropped = n0 - sum(keep))
}
#' Round 134 (A-349, A-354): `extra` holds the other tables of the dataset, saved with it in one step. A dataset of the same source and settings that another job
#' saved in the meantime is used, as at the start of a download.
.ogw_write <- function(name, d, rec, root, extra = list()) {
  dest <- file.path(library_dir(root), name)
  p <- study_path_problem(library_dir(root)); if (!is.null(p)) stop(p, call. = FALSE)
  vc <- values_check(d, identical(rec$facts$kind, "binary"))   # Round 116 (I-21): never save a table whose values cannot be right
  if (length(vc$block)) stop("OpenGWAS returned values for ", rec$source$id %||% name, " that cannot be right, so nothing was saved. ", paste(vc$block, collapse = " "), " On the Data step, choose another copy of this GWAS (the same study under another dataset ID) and prepare again; the other pairs of the study are not affected.", call. = FALSE)
  if (length(vc$review)) rec$warnings <- c(rec$warnings, as.list(vc$review))
  final <- dest; dest <- lib_partial(final); on.exit(unlink(dest, recursive = TRUE), add = TRUE)   # Round 134 (A-338)
  out <- lib_table_write(d, dest, "standardised")
  rec$original$bytes <- file.size(out); rec$original$sha256 <- sha256_file(out)
  atomic_write_text(file.path(dest, "recipe.json"), jsonlite::toJSON(rec, auto_unbox = TRUE, pretty = TRUE, null = "null"))
  for (k in names(extra)) lib_table_write(extra[[k]], dest, k)
  if (lib_taken(final)) { old <- tryCatch(jsonlite::fromJSON(file.path(final, "recipe.json"), simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(old) && identical(old$source$id, rec$source$id) && identical(old$source$role, rec$source$role) && .ogw_same(old$source$params, rec$source$params)) { old$reused <- TRUE; return(old) } }
  lib_dataset_place(dest, final)
  rec
}
.ogw_same <- function(a, b) isTRUE(all.equal(unclass(a), unclass(b)))
#' Round 116 (I-27): an outcome lookup in the Data library with the same content as `params` (all settings equal except the exposure's
#' name; the exposure checksum must match), or NULL.
.ogw_find_lookup <- function(id, params, root = studies_root()) {
  if (is.null(params$exposure_sha256) || !nzchar(params$exposure_sha256 %||% "")) return(NULL)
  strip <- function(p) { p <- unclass(p); p$exposure <- NULL; p }
  for (r in tryCatch(library_list(root, hidden = NA), error = function(e) list())) {
    if (identical(r$source$type, "opengwas") && identical(r$source$role, "outcome") && identical(r$source$id, id) && .ogw_same(strip(r$source$params), strip(params))) return(r)
  }
  NULL
}

#' Independent instruments for an exposure, clumped against the 1000 Genomes reference panel of the chosen ancestry, either on the
#' OpenGWAS server (where = "server", ieugwasr::tophits with clump = 1) or on this computer (where = "local", Round 22): every variant
#' below the threshold is downloaded unclumped (tophits with clump = 0) and clumped at once with the bundled PLINK (ld_clump_here, the
#' same call as ieugwasr::ld_clump_local). Clumping at download keeps outcome lookups as small as with server clumping. The full
#' candidate list and the status of every candidate are kept in the dataset folder (Parquet tables candidates and instrument_selection, see lib_table_write).
#' Round 25: where = "server_live" asks the server to clump now (tophits force_server = TRUE). With the default settings (5e-8, 0.001,
#' 10,000 kb) a plain server request ("server") returns OpenGWAS's stored, pre-computed clumps instead (tophits sets preclumped = 1);
#' on BMI (ieu-b-40) those kept a weaker lead variant in 183 regions, while live and local clumping gave the same 510 instruments.
ogw_stored_clumps <- function(params) is.null(params$where) && isTRUE(params$clump == 1) && isTRUE(params$pval == 5e-8) && isTRUE(params$r2 == 0.001) && isTRUE(params$kb == 10000)
# Round 111: Check instruments. The results of the last 6 checks for each role (exposure, outcome) are kept for an hour, so the download
# that follows saves exactly the instruments that were shown and asks OpenGWAS nothing more, also after going back to an earlier check in
# the window's history. The key is the dataset ID and every setting; any other setting is a new request.
# Round 121 (I-427): a check and its download each run in their own background process, so what was kept in memory was gone and the
# download asked for everything again. The checks are kept in files of the settings folder (public summary statistics, never the token).
.ogw_prev_key <- function(id, params) paste(id, jsonlite::toJSON(params, auto_unbox = TRUE, digits = NA))
OGW_PREV_KEEP <- 6L; OGW_PREV_MINS <- 60
.ogw_prev_dir <- function() file.path(settings_dir(), "opengwas_checks")
.ogw_prev_hash <- function(key) digest::digest(paste(mrs_version_text(), key), algo = "md5", serialize = FALSE)
#' The kept checks of a role, oldest first; the ones past their time are deleted. File names carry the time and the key's checksum.
.ogw_prev_files <- function(role) {
  f <- list.files(.ogw_prev_dir(), pattern = sprintf("^%s_[0-9.]+_[0-9a-f]{32}[.]rds$", role), full.names = TRUE); if (!length(f)) return(character())
  at <- as.numeric(sub("^[a-z]+_([0-9.]+)_.*$", "\\1", basename(f))); old <- !is.finite(at) | abs(as.numeric(Sys.time()) - at) >= OGW_PREV_MINS * 60
  unlink(f[old]); f <- f[!old]; f[order(at[!old])]
}
.ogw_prev_put <- function(role, id, params, b) tryCatch({   # a check that cannot be kept is only asked again
  d <- .ogw_prev_dir(); dir.create(d, recursive = TRUE, showWarnings = FALSE); key <- .ogw_prev_key(id, params); hs <- .ogw_prev_hash(key)
  unlink(grep(hs, .ogw_prev_files(role), fixed = TRUE, value = TRUE))
  f <- file.path(d, sprintf("%s_%.6f_%s.rds", role, as.numeric(Sys.time()), hs)); tmp <- paste0(f, ".", Sys.getpid(), ".tmp")
  saveRDS(list(key = key, b = b), tmp); file.rename(tmp, f)
  k <- .ogw_prev_files(role); if (length(k) > OGW_PREV_KEEP) unlink(utils::head(k, length(k) - OGW_PREV_KEEP))
  invisible(TRUE)
}, error = function(e) invisible(FALSE))
.ogw_prev_take <- function(role, id, params) {
  key <- .ogw_prev_key(id, params); f <- grep(.ogw_prev_hash(key), .ogw_prev_files(role), fixed = TRUE, value = TRUE); if (!length(f)) return(NULL)
  e <- tryCatch(readRDS(utils::tail(f, 1)), error = function(z) NULL); if (is.null(e) || !identical(e$key, key)) NULL else e$b
}
#' The first names of a long list, with how many more there are.
.list_some <- function(v, n = 12L) paste0(paste(utils::head(v, n), collapse = ", "), if (length(v) > n) sprintf(" and %d more", length(v) - n) else "")
# Round 123 (I-485): where = "list": the instruments are the variants the user listed (for example the instrument table of a published
# study). Their effects are read from the chosen OpenGWAS dataset; no P threshold and no clumping is applied, and what is not found is named.
OGW_LIST_MAX <- 2000L
#' A pasted list of rsIDs: list(ids, bad, repeated). Separators are spaces, commas, semicolons, quotes and line ends.
ogw_snp_list <- function(x) {
  v <- unlist(strsplit(paste(as.character(unlist(x)), collapse = " "), "[^A-Za-z0-9_:.+-]+")); v <- v[nzchar(v)]
  ok <- grepl("^[rR][sS][0-9]+$", v); ids <- tolower(v[ok])
  list(ids = unique(ids), bad = unique(v[!ok]), repeated = sum(duplicated(ids)))
}
#' The listed rsIDs of a download made from a list (its recipe settings), or character().
ogw_listed <- function(params) if (identical(params$where, "list")) strsplit(as.character(params$snps %||% ""), " ", fixed = TRUE)[[1]] else character()
#' The source the user gave for the list, as words for a sentence ("" when none was given).
.ogw_list_from <- function(params) { s <- trimws(as.character(params$list_source %||% "")); if (nzchar(s)) sprintf(" (source given by the analyst: %s)", s) else "" }
.ogw_exposure_args <- function(id, jwt, p, r2, kb, pop, offline, backend, where, snps = NULL, list_source = "") {
  if (identical(where, "list")) {
    .ogw_need(jwt, offline); L <- ogw_snp_list(snps)
    if (length(L$bad)) stop(sprintf("%d %s not an rsID (for example rs1421085): %s. Correct or remove %s and check again.", length(L$bad), if (length(L$bad) == 1L) "entry of the list is" else "entries of the list are", paste(utils::head(L$bad, 8), collapse = ", "), if (length(L$bad) == 1L) "it" else "them"), call. = FALSE)
    if (length(L$ids) < 2L) stop("Paste at least 2 rsIDs, for example rs1421085 rs17024393.", call. = FALSE)
    if (length(L$ids) > OGW_LIST_MAX) stop(sprintf("The list holds %s variants; at most %s can be looked up at once.", format(length(L$ids), big.mark = ","), format(OGW_LIST_MAX, big.mark = ",")), call. = FALSE)
    meta <- ogw_meta(id, jwt, backend); pop <- pop %||% ogw_pop_code(meta$population)
    if (is.null(pop) || is.na(pop) || !pop %in% names(OGW_POPS)) stop("The ancestry of this dataset is not one of the reference populations. Choose the closest one yourself.", call. = FALSE)
    params <- list(pval = 1, clump = 0, pop = pop, where = "list", snps = paste(L$ids, collapse = " "), n_listed = length(L$ids))
    ls <- substr(trimws(gsub("[[:space:]]+", " ", as.character(list_source %||% ""))), 1L, 200L); if (length(ls) && !is.na(ls) && nzchar(ls)) params$list_source <- ls
    return(list(where = "list", meta = meta, pop = pop, params = params, repeated = L$repeated))
  }
  where <- if (identical(where, "local")) "local" else if (identical(where, "server_live")) "server_live" else "server"
  .ogw_need(jwt, offline)
  if (!is.finite(p) || p < 1e-30 || p > 1e-3) stop("The instrument P-value threshold must be between 1e-30 and 0.001.", call. = FALSE)
  if (!is.finite(r2) || r2 <= 0 || r2 > 0.5) stop("The clumping r\u00b2 must be above 0 and at most 0.5.", call. = FALSE)
  if (!is.finite(kb) || kb < 10 || kb > 100000) stop("The clumping window must be between 10 and 100,000 kb.", call. = FALSE)
  meta <- ogw_meta(id, jwt, backend)
  pop <- pop %||% ogw_pop_code(meta$population)
  if (is.null(pop) || is.na(pop) || !pop %in% names(OGW_POPS)) stop("The ancestry of this dataset (\"", if (.is_placeholder(meta$population %||% "")) "not reported" else meta$population, "\") has no clumping reference panel. Choose the reference population yourself.", call. = FALSE)
  if (where == "local") {   # check before asking the server, so nothing is downloaded that cannot be clumped
    if (is.na(plink_bin())) stop("PLINK was not found in this installation, so the variants cannot be clumped on this computer. Clump on the OpenGWAS server, or run diagnostics in Settings.", call. = FALSE)
    if (!isTRUE(ld_panel_status()$installed[[pop]])) stop(sprintf("The %s (%s) LD reference panel is not installed, so the variants cannot be clumped on this computer. Download it in Settings > Data and access, or clump on the OpenGWAS server.", LD_POP_NAMES[[pop]], pop), call. = FALSE)
  }
  params <- if (where == "local") list(pval = p, clump = 0, r2 = r2, kb = kb, pop = pop, where = "local") else if (where == "server_live") list(pval = p, clump = 1, r2 = r2, kb = kb, pop = pop, where = "server_live") else list(pval = p, clump = 1, r2 = r2, kb = kb, pop = pop)
  list(where = where, meta = meta, pop = pop, params = params)
}
.ogw_exposure_build <- function(id, jwt, a, p, r2, kb, backend) {
  where <- a$where; meta <- a$meta; pop <- a$pop
  if (where == "list") {
    ids <- ogw_listed(a$params)
    .say(sprintf("Asking OpenGWAS for the %d listed variants in %s (%s)", length(ids), meta$trait %||% id, id), "The instruments are the variants you listed; their effects come from this dataset. No P-value threshold and no clumping is applied.")
    d <- .ogw_do(backend$assoc(ids, id, jwt))
    if (!is.data.frame(d) || !nrow(d)) stop("None of the ", length(ids), " listed variants was found in this dataset. Check the dataset ID and the rsIDs.", call. = FALSE)
  } else {
  .say(sprintf("Asking OpenGWAS for the variants of %s (%s) with P < %s%s", meta$trait %||% id, id, format(p), if (where == "local") ", unclumped, to clump on this computer" else if (where == "server_live") sprintf(", clumped live on the server (r\u00b2 < %s within %s kb, %s)", r2, format(kb, big.mark = ","), pop) else ", using the stored clumps"), "These become the instruments: genome-wide significant variants, one per region, so that they are independent.")
  d <- if (where == "local") .ogw_do(backend$tophits(id, p, r2, kb, pop, jwt, clump = 0)) else if (where == "server_live") .ogw_do(backend$tophits(id, p, r2, kb, pop, jwt, force = TRUE)) else .ogw_do(backend$tophits(id, p, r2, kb, pop, jwt))
  if (!is.data.frame(d) || !nrow(d)) stop("No variants reach P < ", format(p, scientific = TRUE), " in this dataset", if (where != "local") " after clumping", ". A less strict threshold (for example 5e-6) would find some, but they are weaker instruments.", call. = FALSE)
  }
  std <- data.frame(snp = as.character(d$rsid), chr = as.character(d$chr), pos = suppressWarnings(as.numeric(d$position)), ea = d$ea, oa = d$nea, eaf = suppressWarnings(as.numeric(d$eaf)),
                    beta = suppressWarnings(as.numeric(d$beta)), se = suppressWarnings(as.numeric(d$se)), p = suppressWarnings(as.numeric(d$p)), n = suppressWarnings(as.numeric(d$n)), stringsAsFactors = FALSE)
  std$n[!is.finite(std$n)] <- meta$sample_size
  if (where == "list") std <- std[tolower(std$snp) %in% ids, , drop = FALSE]
  absent <- if (where == "list") setdiff(ids, tolower(std$snp)) else character()
  cl <- .ogw_clean_rows(std, "exposure"); std <- cl$d; std <- std[order(std$p), , drop = FALSE]; rownames(std) <- NULL
  w <- cl$warnings; lrec <- NULL
  if (where == "list") {
    above <- sum(is.finite(std$p) & std$p >= 5e-8); lrec <- list(listed = length(ids), found = length(ids) - length(absent), kept = nrow(std), absent = as.list(absent), above_gws = above)
    if (length(absent)) w <- c(w, sprintf("%d of the %d listed variants %s not in this dataset under that rsID: %s.", length(absent), length(ids), if (length(absent) == 1L) "is" else "are", .list_some(absent)))
    if (above) w <- c(w, sprintf("%d of the %d variants found %s P of 5e-8 or more in this dataset. They were kept because you listed them; they are weaker instruments.", above, nrow(std), if (above == 1L) "has a" else "have a"))
    if (isTRUE(a$repeated > 0)) w <- c(w, sprintf("%d repeated %s in the list counted once.", a$repeated, if (a$repeated == 1L) "rsID was" else "rsIDs were"))
    w <- c(w, "The variants were taken as listed: MR Studio did not clump them, so their independence rests on the source of the list.")
  }
  cand <- NULL; sel <- NULL; alt <- NULL; crec <- NULL
  if (where == "local") {
    if (!nrow(std)) stop("None of the variants below the threshold could be used (see the reasons above), so there is nothing to clump.", call. = FALSE)
    cand <- std; sel <- ld_clump_here(std$snp, std$p, r2, kb, pop)   # Round 28: as ieugwasr and the server (PLINK keeps the tied variant that comes first in the panel)
    # Tie sensitivity analysis (Round 28): when candidates share a P value, they are clumped a second time with the larger |beta/SE| first.
    alt <- if (anyDuplicated(std$p)) ld_clump_here(std$snp, std$p, r2, kb, pop, z = std$beta / std$se, tie_order = "strongest") else NULL
    std <- std[std$snp %in% sel$variant_id[sel$status == "index"], , drop = FALSE]; rownames(std) <- NULL
    crec <- c(attr(sel, "settings"), list(candidates = nrow(cand), clumped = sum(sel$status == "clumped"), not_in_panel = sum(sel$status == "not_in_panel"), no_rsid = sum(sel$status == "no_rsid"), kept = nrow(std)))
    tsum <- ld_tie_summary(sel, alt); if (!is.null(tsum)) crec$ties <- tsum
    if (crec$not_in_panel > 0) w <- c(w, sprintf("%d of %d candidate %s not in the reference panel, so %s LD could not be judged and %s removed (as the OpenGWAS server does).", crec$not_in_panel, crec$candidates, if (crec$not_in_panel == 1) "variant is" else "variants are", if (crec$not_in_panel == 1) "its" else "their", if (crec$not_in_panel == 1) "it was" else "they were"))
  }
  if (nrow(std) < 2L) stop("Fewer than 2 usable instruments remained (", nrow(std), "). ", if (where == "list") "Check the dataset ID and the list." else "A less strict threshold would find more, but weaker, instruments.", call. = FALSE)
  if (nrow(std) < 10L) w <- c(w, sprintf("Only %d instruments. MR-Egger, the median methods and the outlier detectors need more variants to be informative.", nrow(std)))
  list(d = d, std = std, cand = cand, sel = sel, alt = alt, crec = crec, w = w, lrec = lrec)
}
ogw_get_exposure <- function(id, jwt, p = 5e-8, r2 = 0.001, kb = 10000, pop = NULL, name = NULL, offline = FALSE, root = studies_root(), backend = ogw_backend(), where = "server", replace = "", search = NULL, snps = NULL, list_source = "") {
  a <- .ogw_exposure_args(id, jwt, p, r2, kb, pop, offline, backend, where, snps, list_source); where <- a$where; meta <- a$meta; pop <- a$pop; params <- a$params
  nm <- clean_study_name(if (is.null(name) || !nzchar(name)) paste0(.ogw_label(meta$trait, id, if (where == "server") 60L else 48L), switch(where, local = " clumped here", server_live = " live clump", list = " listed SNPs", "")) else name); if (!nzchar(nm)) stop("Give the dataset a name.", call. = FALSE)
  dest <- file.path(library_dir(root), nm); swap <- FALSE
  if (lib_taken(dest)) {
    old <- tryCatch(jsonlite::fromJSON(file.path(dest, "recipe.json"), simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(old) && identical(old$source$id, id) && identical(old$source$role, "exposure") && .ogw_same(old$source$params, params)) { old$reused <- TRUE; return(old) }
    # Round 109: the same window searched again with another cut point replaces the download it just made (same dataset, same name)
    if (!is.null(old) && identical(old$source$id, id) && identical(old$source$role, "exposure") && identical(replace, nm)) swap <- TRUE else
    stop("A dataset named \"", nm, "\" is already in the Data library, with other settings or another source. Choose another name.", call. = FALSE)
  }
  b <- .ogw_prev_take("exposure", id, params) %||% .ogw_exposure_build(id, jwt, a, p, r2, kb, backend)
  if (swap) {   # Round 134 (A-121): the replaced download is set aside until the new one is saved, and put back when that fails
    aside <- file.path(library_dir(root), paste0(".", nm, ".", Sys.getpid(), ".old")); saved <- FALSE; unlink(aside, recursive = TRUE)
    if (!file.rename(dest, aside)) stop("The earlier download \"", nm, "\" could not be replaced. A file in it may be open in another program.", call. = FALSE)
    on.exit(if (saved) unlink(aside, recursive = TRUE) else { unlink(dest, recursive = TRUE); file.rename(aside, dest) }, add = TRUE) }
  d <- b$d; std <- b$std; cand <- b$cand; sel <- b$sel; alt <- b$alt; crec <- b$crec; w <- b$w
  if (!is.finite(meta$sample_size)) w <- c(w, "The catalogue does not give a sample size for this dataset.")
  rec <- list(trait = nm, role = "exposure",
              facts = list(name = nm, role = "exposure", kind = ogw_kind(meta$ncase), scale = "beta", ea_ok = "yes", frq = "eaf", build = .ogw_build(meta$build), ancestry = pop, n = .ogw_n(meta$sample_size),
                           scope = "selected", independent = "yes", ukb = .ogw_is_ukb(meta)),
              mapping = list(snp = "rsid", chr = "chr", pos = "position", ea = "ea", oa = "nea", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "n"),
              original = list(file = paste0("OpenGWAS:", id)), rows_in_file = nrow(d), rows_kept = nrow(std), warnings = as.list(w), saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
              usable_as_exposure = TRUE, usable_as_outcome = FALSE, usable_in_runs = TRUE,
              source = list(type = "opengwas", role = "exposure", id = id, trait = meta$trait, population = meta$population, sex = meta$sex, sample_size = meta$sample_size, ncase = meta$ncase, ncontrol = meta$ncontrol,
                            consortium = meta$consortium, author = meta$author, year = meta$year, pmid = meta$pmid, unit = meta$unit, build = meta$build, category = meta$category, subcategory = meta$subcategory, nsnp = meta$nsnp, gwas_note = meta$note, params = params, downloaded_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                            packages = .ogw_versions(), search = search, note = if (where == "list") "The instruments are the variants listed by the analyst (params: snps); their associations with the exposure were read from this dataset (ieugwasr::associations without proxies). No P-value threshold and no clumping was applied by MR Studio." else if (where == "local") "Every variant below the threshold was downloaded without clumping (ieugwasr::tophits, clump = 0) and clumped on this computer with PLINK against the 1000 Genomes reference panel of the chosen population. The Data library table candidates (candidates.parquet) holds the downloaded variants and instrument_selection (instrument_selection.parquet) the status of each." else if (where == "server_live") "Instruments clumped live on the OpenGWAS server (ieugwasr::tophits with force_server = TRUE) against the 1000 Genomes reference panel of the chosen population." else if (ogw_stored_clumps(params)) "Instruments taken from the stored, pre-computed clumps of OpenGWAS (ieugwasr::tophits with the default settings uses preclumped = 1), made against the 1000 Genomes reference panel of the chosen population." else "Instruments clumped on the OpenGWAS server (ieugwasr::tophits) against the 1000 Genomes reference panel of the chosen population."))
  if (!is.null(crec)) rec$clump <- crec
  if (!is.null(b$lrec)) rec$listed <- b$lrec
  rec <- .ogw_write(nm, std, rec, root, extra = if (!is.null(sel)) Filter(Negate(is.null), list(candidates = cand, instrument_selection = sel, instrument_selection_ties = alt)) else list())
  if (swap) saved <- TRUE
  rec
}

#' Round 111: how many instruments these settings give, before anything is saved. The same request and clumping as the download.
ogw_check_exposure <- function(id, jwt, p = 5e-8, r2 = 0.001, kb = 10000, pop = NULL, offline = FALSE, backend = ogw_backend(), where = "server", snps = NULL, list_source = "") {
  a <- .ogw_exposure_args(id, jwt, p, r2, kb, pop, offline, backend, where, snps, list_source)
  b <- .ogw_prev_take("exposure", id, a$params) %||% .ogw_exposure_build(id, jwt, a, p, r2, kb, backend)
  .ogw_prev_put("exposure", id, a$params, b)
  f <- (b$std$beta / b$std$se)^2
  # Variance explained and overall F, as on Check and in the report (instrument_f_stats); they matter for power more than the count
  fs <- instrument_f_stats(data.frame(beta_x = b$std$beta, se_x = b$std$se, n_x = b$std$n, eaf_x = b$std$eaf), .f_scale(list(facts = list(kind = ogw_kind(a$meta$ncase)), source = list(unit = a$meta$unit))))
  fa <- fs$f_all
  # NULL fields (the clumping counts exist only for clumping on this computer) are left out: the screen would receive them as {}
  Filter(Negate(is.null), list(role = "exposure", id = id, kept = nrow(b$std), rows = nrow(b$d), candidates = b$crec$candidates, clumped = b$crec$clumped, not_in_panel = b$crec$not_in_panel,
       f_mean = mean(f), f_min = min(f), r2_total = fa$r2, f_all = fa$value, f_n = fa$n, r2_from = fs$f_r2$r2_from, f_why = fa$why, where = a$where, pop = a$pop, p = p, r2 = r2, kb = kb, listed = b$lrec$listed, found = b$lrec$found, absent = if (length(b$lrec$absent)) b$lrec$absent, above_gws = b$lrec$above_gws, stored = ogw_stored_clumps(a$params), warnings = as.list(b$w)))
}

.ogw_outcome_args <- function(id, exposure_name, jwt, proxies, rsq, maf, offline, root, backend) {
  .ogw_need(jwt, offline)
  if (!is.finite(rsq) || rsq < 0.5 || rsq > 1) stop("The proxy r\u00b2 must be between 0.5 and 1.", call. = FALSE)
  if (!is.finite(maf) || maf <= 0 || maf > 0.5) stop("The allele frequency limit for palindromic proxies must be above 0 and at most 0.5.", call. = FALSE)
  # Round 116 (I-44): a complete GWAS holds millions of variants, not instruments; it is refused from its recipe, before its table is read
  rx <- tryCatch(library_recipe(exposure_name, root), error = function(e) NULL)
  if (!is.null(rx) && (isTRUE(rx$complete_gwas) || identical(rx$facts$scope, "genomewide") || identical(rx$source$type, "opengwas_vcf")))
    stop(sprintf("\"%s\" is a complete GWAS (%s variants), not a set of instruments. Choose an instrument download of this exposure (Use as exposure in the Data library), or select its instruments on the Data step first.",
                 exposure_name, if (is.numeric(rx$rows_kept)) format(rx$rows_kept, big.mark = ",", scientific = FALSE) else "millions of"), call. = FALSE)
  ex <- library_dataset(exposure_name, root)
  if (!isTRUE(ex$recipe$usable_as_exposure)) stop("\"", exposure_name, "\" is not a set of independent instruments, so there is nothing to look up.", call. = FALSE)
  snps <- unique(ex$data$snp[!is.na(ex$data$snp) & grepl("^rs[0-9]+$", ex$data$snp)])
  # Round 28: the lead variants that only the tie sensitivity analysis keeps are looked up too (they are not counted as instruments).
  extra <- setdiff(unlist(ex$recipe$clump$ties[["in"]]), snps)
  if (length(snps) < 2L) stop("The exposure \"", exposure_name, "\" has no rsID variants to look up. Looking up by position is not built.", call. = FALSE)
  meta <- ogw_meta(id, jwt, backend)
  params <- list(proxies = isTRUE(proxies), rsq = rsq, maf_threshold = maf, exposure = exposure_name, exposure_sha256 = ex$recipe$original$sha256 %||% "")
  list(ex = ex, snps = snps, extra = extra, meta = meta, params = params)
}
.ogw_outcome_build <- function(id, exposure_name, jwt, a, proxies, rsq, maf, backend) {
  snps <- a$snps; extra <- a$extra; meta <- a$meta
  .say(sprintf("Looking up the %d instruments of %s in %s (%s)%s", length(snps), exposure_name, meta$trait %||% id, id, if (isTRUE(proxies)) sprintf(", with proxies (r\u00b2 of at least %s) where one is missing", rsq) else ""), "OpenGWAS returns each instrument's effect on the outcome; a proxy is a nearby variant in strong linkage, aligned to the instrument's alleles.")
  o <- .ogw_do(backend$outcome(c(snps, extra), id, isTRUE(proxies), rsq, maf, jwt))
  if (!is.data.frame(o) || !nrow(o)) stop("None of the ", length(snps), " instruments was found in this outcome", if (isTRUE(proxies)) ", not even through proxies" else " (proxies were off)", ". Check that the outcome covers the same genome build and ancestry.", call. = FALSE)
  col <- function(k) if (k %in% names(o)) o[[k]] else rep(NA, nrow(o))
  tgt <- as.character(col("target_snp.outcome")); key <- ifelse(!is.na(tgt) & nzchar(tgt), tgt, as.character(col("SNP")))
  isprox <- as.logical(col("proxy.outcome")) %in% TRUE
  std <- data.frame(snp = key, chr = as.character(col("chr")), pos = suppressWarnings(as.numeric(col("pos"))), ea = col("effect_allele.outcome"), oa = col("other_allele.outcome"),
                    eaf = suppressWarnings(as.numeric(col("eaf.outcome"))), beta = suppressWarnings(as.numeric(col("beta.outcome"))), se = suppressWarnings(as.numeric(col("se.outcome"))),
                    p = suppressWarnings(as.numeric(col("pval.outcome"))), n = suppressWarnings(as.numeric(col("samplesize.outcome"))),
                    proxy_snp = ifelse(isprox, as.character(col("proxy_snp.outcome")), ""), stringsAsFactors = FALSE)
  std$n[!is.finite(std$n)] <- meta$sample_size
  # a direct hit is preferred over a proxy for the same instrument
  # Round 128 (A-011): then a row with the alleles of the instrument, when the outcome holds the variant more than once
  xi <- match(std$snp, a$ex$data$snp); std <- std[order(std$proxy_snp != "", !same_alleles(std$ea, std$oa, a$ex$data$ea[xi], a$ex$data$oa[xi])), , drop = FALSE]
  cl <- .ogw_clean_rows(std, "outcome"); std <- cl$d; rownames(std) <- NULL
  w <- cl$warnings
  found <- sum(std$snp %in% snps); n_prox <- sum(std$proxy_snp != "" & std$snp %in% snps); missing <- setdiff(snps, std$snp)
  if (found < 2L) stop("Only ", found, " of ", length(snps), " instruments were found in this outcome. At least 2 are needed.", call. = FALSE)
  if (length(missing)) w <- c(w, sprintf("%d of %d instruments are not in this outcome%s and are lost: %s.", length(missing), length(snps), if (isTRUE(proxies)) " and had no proxy" else " (proxies were off)", paste(utils::head(missing, 8), collapse = ", ")))
  # Round 109: why each lost instrument had no proxy, from the 1000 Genomes panel of the outcome's ancestry when it is installed
  pw <- if (length(missing) && isTRUE(proxies)) proxy_why(missing, rsq, maf, meta$population) else NULL; why <- pw$why
  if (length(missing)) w <- c(w, if (is.null(pw)) "Proxies were off, so no proxy was searched." else pw$text)
  if (n_prox) w <- c(w, sprintf("%d instruments were replaced by a proxy variant (r\u00b2 at least %s). The proxy's own ID is in the column proxy_snp.", n_prox, format(rsq)))
  list(o = o, std = std, w = w, found = found, n_prox = n_prox, missing = missing, why = why)
}
#' The same variants looked up in an outcome. Variants the outcome lacks are replaced by proxies (r² at least `rsq`) when asked.
ogw_get_outcome <- function(id, exposure_name, jwt, proxies = TRUE, rsq = 0.8, maf = 0.42, name = NULL, offline = FALSE, root = studies_root(), backend = ogw_backend(), search = NULL) {
  a <- .ogw_outcome_args(id, exposure_name, jwt, proxies, rsq, maf, offline, root, backend); ex <- a$ex; snps <- a$snps; extra <- a$extra; meta <- a$meta; params <- a$params
  # Short exposure tag (Round 25): the dataset ID, plus " live clump" or " clumped here" for those copies, or the first characters of
  # a name the user gave, so two copies of one exposure get different outcome names; names are cut at 60 characters.
  sid <- ex$recipe$source$id; suf <- NULL
  if (!is.null(sid)) for (wh in c(TRUE, FALSE)) for (lim in c(60L, 48L)) if (is.null(suf)) { base <- .ogw_label(ex$recipe$source$trait %||% "", sid, lim, wh); x <- if (startsWith(exposure_name, base)) substring(exposure_name, nchar(base) + 1L) else NULL; if (!is.null(x) && x %in% c("", " live clump", " clumped here")) { suf <- x; break } }
  ex_short <- clean_study_name(if (!is.null(suf) && suf %in% c("", " live clump", " clumped here")) paste0(substr(sid, 1L, 18L), suf) else substr(exposure_name, 1L, 22L))   # suf: NULL (user's own name) or a known suffix
  nm <- clean_study_name(if (is.null(name) || !nzchar(name)) paste0(.ogw_label(meta$trait, id, if (identical(suf, "")) 38L else max(24L, 55L - nchar(ex_short))), " for ", ex_short) else name); if (!nzchar(nm)) stop("Give the dataset a name.", call. = FALSE)
  dest <- file.path(library_dir(root), nm)
  # Round 116 (I-27): with no name given, an earlier lookup with the same content is reused whatever it is called: the same outcome
  # dataset, the same exposure instruments (by checksum) and the same proxy settings (it saves minutes of proxy searches on OpenGWAS)
  if ((is.null(name) || !nzchar(name)) && !lib_taken(dest)) { same <- .ogw_find_lookup(id, params, root); if (!is.null(same)) { same$reused <- TRUE; same$reused_from <- same$trait; return(same) } }
  if (lib_taken(dest)) {
    old <- tryCatch(jsonlite::fromJSON(file.path(dest, "recipe.json"), simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(old) && identical(old$source$id, id) && identical(old$source$role, "outcome") && .ogw_same(old$source$params, params)) { old$reused <- TRUE; return(old) }
    stop("A dataset named \"", nm, "\" is already in the Data library, with other settings or another source. Choose another name.", call. = FALSE)
  }
  b <- .ogw_prev_take("outcome", id, params) %||% .ogw_outcome_build(id, exposure_name, jwt, a, proxies, rsq, maf, backend)
  o <- b$o; std <- b$std; w <- b$w; found <- b$found; n_prox <- b$n_prox; missing <- b$missing; why <- b$why
  if (!is.finite(meta$sample_size)) w <- c(w, "The catalogue does not give a sample size for this dataset.")
  rec <- list(trait = nm, role = "outcome",
              facts = list(name = nm, role = "outcome", kind = ogw_kind(meta$ncase), scale = "beta", ea_ok = "yes", frq = "eaf", build = .ogw_build(meta$build), ancestry = .ogw_ancestry(meta$population), n = .ogw_n(meta$sample_size),
                           scope = "selected", independent = "no", ukb = .ogw_is_ukb(meta)),
              mapping = list(snp = "rsid", chr = "chr", pos = "position", ea = "ea", oa = "nea", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "n"),
              original = list(file = paste0("OpenGWAS:", id)), rows_in_file = nrow(o), rows_kept = nrow(std), warnings = as.list(w), saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
              usable_as_exposure = FALSE, usable_as_outcome = TRUE, usable_in_runs = TRUE,
              lookup = list(requested = length(snps), found = found, direct = found - n_prox, by_proxy = n_prox, missing = length(missing), missing_why = if (!is.null(why)) stats::setNames(as.list(why$why), why$variant_id) else NULL, tie_alternatives = length(extra), tie_alternatives_found = sum(extra %in% std$snp)),
              source = list(type = "opengwas", role = "outcome", id = id, trait = meta$trait, population = meta$population, sex = meta$sex, sample_size = meta$sample_size, ncase = meta$ncase, ncontrol = meta$ncontrol,
                            consortium = meta$consortium, author = meta$author, year = meta$year, pmid = meta$pmid, unit = meta$unit, build = meta$build, category = meta$category, subcategory = meta$subcategory, nsnp = meta$nsnp, gwas_note = meta$note, params = params, for_exposure = exposure_name, downloaded_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                            packages = .ogw_versions(), search = search, note = "Only the instruments of the exposure named in for_exposure were looked up (TwoSampleMR::extract_outcome_data, with proxies when proxies is true)."))
  .ogw_write(nm, std, rec, root)
}
#' Round 111: how many of the exposure's instruments this outcome has (directly or through a proxy), before anything is saved.
ogw_check_outcome <- function(id, exposure_name, jwt, proxies = TRUE, rsq = 0.8, maf = 0.42, offline = FALSE, root = studies_root(), backend = ogw_backend()) {
  a <- .ogw_outcome_args(id, exposure_name, jwt, proxies, rsq, maf, offline, root, backend)
  b <- .ogw_prev_take("outcome", id, a$params) %||% .ogw_outcome_build(id, exposure_name, jwt, a, proxies, rsq, maf, backend)
  .ogw_prev_put("outcome", id, a$params, b)
  list(role = "outcome", id = id, exposure = exposure_name, requested = length(a$snps), found = b$found, direct = b$found - b$n_prox, by_proxy = b$n_prox, missing = length(b$missing),
       missing_ids = as.list(utils::head(b$missing, 8)), proxies = isTRUE(proxies), rsq = rsq, maf = maf, warnings = as.list(b$w))
}

#' Ask OpenGWAS about one small, well-known dataset to find out whether it accepts the token.
ogw_token_test <- function(jwt, offline = FALSE, backend = ogw_backend()) {
  .ogw_need(jwt, offline); d <- .ogw_do(backend$info(jwt, "ieu-a-2"))
  if (!is.data.frame(d) || !nrow(d)) stop("OpenGWAS answered, but with nothing. Try again later.", call. = FALSE)
  TRUE
}

#' Is OpenGWAS reachable at all from this engine? Uses its public status page, which needs no token. Any answer from the server counts as reachable.
.ogw_ping_real <- function() {
  ca <- ogw_ca_setup()
  repeat {
    r <- tryCatch(httr::GET("https://api.opengwas.io/api/status", httr::timeout(20)), error = function(e) e)
    if (inherits(r, "error") && .ogw_is_cert_error(r) && ogw_ca_next()) { ca <- .ogw_ca_state$path; next }
    break
  }
  if (inherits(r, "error")) return(list(ok = FALSE, detail = substr(paste0(gsub("\\s+", " ", redact(conditionMessage(r), character())), " [certificates: ", if (nzchar(ca)) ca else "none found", "]"), 1, 400)))
  list(ok = TRUE, detail = paste0("api.opengwas.io answered (HTTP ", r$status_code, "). Certificates: ", if (nzchar(ca)) ca else "none found"))
}
ogw_ping <- function(backend = ogw_backend()) { f <- backend$ping %||% .ogw_ping_real; tryCatch(f(), error = function(e) list(ok = FALSE, detail = substr(conditionMessage(e), 1, 300))) }

# ---- Round 119 (I-156): newer-dataset alert -------------------------------------------------------------------------------------------
# When the catalogue copy is refreshed, the old and new copies are compared. For every OpenGWAS dataset used in a study (through its
# Data library entry), the datasets added in this refresh with the same trait and population that are larger or newer are listed.
# The user can open one in the Data library and, once it is downloaded, set up a comparison study; the original study never changes.
ogw_newer_file <- function() file.path(settings_dir(), "opengwas_newer.json")
ogw_newer_dismissed_file <- function() file.path(settings_dir(), "opengwas_newer_dismissed.json")
.newer_norm <- function(x) gsub("\\s+", " ", trimws(tolower(as.character(x))))
#' The OpenGWAS datasets used in the studies: study, role, library ID, OpenGWAS ID. Each study database is opened read-only.
newer_used_ids <- function(root = studies_root()) {
  recs <- tryCatch(library_list(root), error = function(e) list()); recs <- Filter(function(r) (r$source$type %||% "") %in% c("opengwas", "opengwas_vcf") && nzchar(r$source$id %||% ""), recs)
  if (!length(recs)) return(data.frame(study = character(), role = character(), lib = character(), id = character(), stringsAsFactors = FALSE))
  map <- stats::setNames(vapply(recs, function(r) as.character(r$source$id), ""), paste0("lib:", vapply(recs, function(r) as.character(r$trait), "")))
  one <- function(role, x) { v <- as.character(unlist(x)); if (length(v)) data.frame(role = role, lib = v, stringsAsFactors = FALSE) else NULL }
  out <- lapply(studies_list(root), function(s) tryCatch({ f <- file.path(root, s, ".engine", "project.sqlite")   # one unreadable study never hides the alerts of the others
    con <- tryCatch(DBI::dbConnect(RSQLite::SQLite(), f, flags = RSQLite::SQLITE_RO), error = function(e) NULL); if (is.null(con)) return(NULL); on.exit(DBI::dbDisconnect(con))
    pl <- c(tryCatch(ui_state_get(con, "pairs"), error = function(e) NULL) %||% list(), tryCatch(ui_state_get(con, "design"), error = function(e) NULL) %||% list())
    r <- do.call(rbind, lapply(Filter(is.list, pl), function(p) rbind(one("exposure", p$ex), one("outcome", p$out), if (is.list(p$med)) one("mediator", p$med$ms))))
    if (!NROW(r)) return(NULL); r <- r[r$lib %in% names(map), , drop = FALSE]; if (!nrow(r)) return(NULL)
    data.frame(study = s, role = r$role, lib = r$lib, id = unname(map[r$lib]), stringsAsFactors = FALSE) }, error = function(e) NULL))
  d <- do.call(rbind, out); if (is.null(d)) return(data.frame(study = character(), role = character(), lib = character(), id = character(), stringsAsFactors = FALSE))
  d <- d[!duplicated(paste(d$study, d$role, d$id)), , drop = FALSE]; rownames(d) <- NULL; d }
#' Datasets added between two catalogue copies with the same trait and population as a used one, and a larger sample or a later year.
ogw_newer <- function(old, new, used) {
  empty <- data.frame(study = character(), role = character(), lib = character(), id = character(), trait = character(), population = character(), n = numeric(), year = numeric(),
                      new_id = character(), new_n = numeric(), new_year = numeric(), new_author = character(), new_consortium = character(), why = character(), stringsAsFactors = FALSE)
  if (is.null(old) || is.null(new) || !NROW(used)) return(empty)
  added <- new[!(new$id %in% old$id), , drop = FALSE]; if (!nrow(added)) return(empty)
  ak <- paste(.newer_norm(added$trait), .newer_norm(added$population), sep = "|")
  rows <- lapply(seq_len(nrow(used)), function(i) { u <- new[new$id == used$id[i], , drop = FALSE]; if (!nrow(u)) u <- old[old$id == used$id[i], , drop = FALSE]; if (!nrow(u)) return(NULL); u <- u[1, ]
    if (is.na(u$trait) || .is_placeholder(u$population) || grepl("^mixed$", trimws(tolower(u$population)))) return(NULL)   # Round 119 (I-238): an unstated population matches nothing
    c0 <- added[ak == paste(.newer_norm(u$trait), .newer_norm(u$population), sep = "|") & added$id != u$id, , drop = FALSE]; if (!nrow(c0)) return(NULL)
    bigger <- is.finite(c0$sample_size) & is.finite(u$sample_size) & c0$sample_size > u$sample_size; later <- is.finite(c0$year) & is.finite(u$year) & c0$year > u$year
    c0 <- c0[bigger | later, , drop = FALSE]; if (!nrow(c0)) return(NULL); b <- bigger[bigger | later]; l <- later[bigger | later]
    data.frame(study = used$study[i], role = used$role[i], lib = used$lib[i], id = u$id, trait = u$trait, population = u$population, n = u$sample_size, year = u$year,
               new_id = c0$id, new_n = c0$sample_size, new_year = c0$year, new_author = c0$author %||% NA_character_, new_consortium = c0$consortium %||% NA_character_,
               why = ifelse(b & l, "larger and newer", ifelse(b, "larger", "newer")), stringsAsFactors = FALSE) })
  d <- do.call(rbind, rows); if (is.null(d)) return(empty); d <- d[order(d$study, d$id, -d$new_n), , drop = FALSE]; rownames(d) <- NULL; d }
#' Saved after a refresh (an empty list after the first download, when there is no older copy to compare with).
ogw_newer_save <- function(d, first = FALSE) { dir.create(settings_dir(), recursive = TRUE, showWarnings = FALSE)
  atomic_write_text(ogw_newer_file(), jsonlite::toJSON(list(checked = format(Sys.time(), "%Y-%m-%d %H:%M"), first = isTRUE(first), rows = d), auto_unbox = TRUE, dataframe = "rows", na = "null", digits = NA)) }
#' The alerts still open: studies and datasets that still exist, not dismissed, and whether the newer dataset is already in the Data library.
ogw_newer_read <- function(root = studies_root()) {
  f <- ogw_newer_file(); if (!file.exists(f)) return(list(checked = "", rows = list()))
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL); if (is.null(x)) return(list(checked = "", rows = list()))
  dis <- if (file.exists(ogw_newer_dismissed_file())) tryCatch(unlist(jsonlite::fromJSON(ogw_newer_dismissed_file())), error = function(e) character()) else character()
  st <- studies_list(root); recs <- tryCatch(library_list(root), error = function(e) list())
  inlib <- stats::setNames(paste0("lib:", vapply(recs, function(r) as.character(r$trait %||% ""), "")), vapply(recs, function(r) as.character(r$source$id %||% ""), ""))
  rows <- Filter(function(r) (r$study %in% st) && !(paste(r$study, r$role, r$id, r$new_id, sep = "|") %in% dis), x$rows %||% list())
  rows <- lapply(rows, function(r) { r$key <- paste(r$study, r$role, r$id, r$new_id, sep = "|"); r$new_lib <- if (r$new_id %in% names(inlib)) unname(inlib[[r$new_id]]) else ""; r })
  list(checked = x$checked %||% "", first = isTRUE(x$first), rows = rows) }
ogw_newer_dismiss <- function(key) { f <- ogw_newer_dismissed_file(); d <- if (file.exists(f)) tryCatch(unlist(jsonlite::fromJSON(f)), error = function(e) character()) else character()
  atomic_write_text(f, jsonlite::toJSON(unique(c(d, as.character(key))))); invisible(TRUE) }
#' A new study that repeats the original with the newer dataset: the question page and the design are copied, the old library ID is
#' replaced by the new one, nothing is run and the original study is only read. Open both and use Compare two runs after running it.
newer_study <- function(study, old_lib, new_lib, root = studies_root()) {
  if (!(study %in% studies_list(root))) stop("The study \"", study, "\" is no longer in the studies folder.", call. = FALSE)
  recs <- tryCatch(library_list(root), error = function(e) list()); libs <- paste0("lib:", vapply(recs, function(r) as.character(r$trait %||% ""), ""))
  if (!(new_lib %in% libs)) stop("Download the newer dataset into the Data library first; then set up the comparison study.", call. = FALSE)
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(root, study, ".engine", "project.sqlite"), flags = RSQLite::SQLITE_RO)
  on.exit(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con), add = TRUE)   # Round 119 (I-200): closed also when a step below fails; an open handle can lock the original study on Windows
  plan <- tryCatch(ui_state_get(con, "plan"), error = function(e) NULL) %||% list(); des <- tryCatch(ui_state_get(con, "design"), error = function(e) NULL) %||% tryCatch(ui_state_get(con, "pairs"), error = function(e) NULL) %||% list(); DBI::dbDisconnect(con)
  sw <- function(x) { if (is.null(x)) return(x); v <- unlist(x); if (is.character(v) && length(v)) { v[v == old_lib] <- new_lib; if (is.list(x)) as.list(v) else v } else x }
  nn <- sub("^lib:", "", new_lib); on <- sub("^lib:", "", old_lib)
  des <- lapply(des, function(p) { used <- old_lib %in% c(unlist(p$ex), unlist(p$out), unlist(p$med$x), unlist(p$med$ms), unlist(p$med$y)); p$ex <- sw(p$ex); p$out <- sw(p$out)
    if (!is.null(p$med)) { p$med$x <- sw(p$med$x); p$med$ms <- sw(p$med$ms); p$med$y <- sw(p$med$y); p$med$m <- sw(p$med$m) }
    if (used) { if (!is.null(p$exName)) p$exName <- gsub(on, nn, p$exName, fixed = TRUE); if (!is.null(p$outName)) p$outName <- gsub(on, nn, p$outName, fixed = TRUE); if (!is.null(p$exNames)) p$exNames <- lapply(p$exNames, function(z) gsub(on, nn, z, fixed = TRUE)) }
    p[setdiff(names(p), c("folder", "ledger", "prev", "build"))] })
  if (!any(vapply(des, function(p) new_lib %in% c(unlist(p$ex), unlist(p$out), unlist(p$med$x), unlist(p$med$ms), unlist(p$med$y)), TRUE))) stop("The study does not use that dataset in its design any more.", call. = FALSE)
  pj <- if (grepl("/", study, fixed = TRUE)) sub("/.*$", "", study) else ""; nid <- as.character(recs[[match(new_lib, libs)]]$source$id %||% ""); base <- clean_study_name(paste0(substr(basename(study), 1L, 34L), " - newer ", if (nzchar(nid)) nid else nn)); nm <- base; k <- 1L
  while (dir.exists(file.path(root, if (nzchar(pj)) file.path(pj, nm) else nm))) { k <- k + 1L; nm <- paste0(base, " ", k) }
  h <- studio_new(nm, root, pj); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  plan$aim <- paste0(plan$aim %||% "", if (nzchar(plan$aim %||% "")) " " else "", sprintf("Repeats the study \"%s\" with the newer dataset %s in place of %s.", study, nn, on))
  plan$compared_with <- list(study = study, old = old_lib, new = new_lib); study_plan_save(h, plan[setdiff(names(plan), "saved_at")]); ui_state_set(h$con, "design", des)
  list(name = if (nzchar(pj)) file.path(pj, nm) else nm, dir = h$dir) }
