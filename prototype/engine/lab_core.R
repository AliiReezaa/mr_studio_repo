# Round 119 (I-145): MR Studio as a lab server. The same engine and scripts run headless on a lab computer; each user has an
# engine process of their own (own studies folder, own settings, OpenGWAS token in that process's memory only) and opens it in a
# browser on the local network with a personal key that is printed once on the server's console and never written to a file.
# Actions that would act on the server's own desktop (show a folder, open RStudio or a text editor, open the guide in a browser,
# system notifications, pick a folder) are replaced: files and folders are offered as downloads, the guide is served by the engine.

lab_mode <- function() !is.null(getOption("mrstudio.lab"))
lab_user <- function() as.character(getOption("mrstudio.lab")$user %||% "")

LAB_USER_RE <- "^[A-Za-z0-9][A-Za-z0-9_-]{0,31}$"
LAB_DL_MAX <- 200L   # downloads kept per engine; the oldest are dropped (and their temporary archives deleted)

#' Random bytes from the operating system (never R's own generator), as hex. Unix: /dev/urandom. Windows: the .NET cryptographic
#' generator through PowerShell. Stops when neither is available, so a weak key is never made.
lab_random_hex <- function(n = 32L) {
  if (.Platform$OS.type == "unix" && file.exists("/dev/urandom")) {
    con <- file("/dev/urandom", "rb", raw = TRUE); on.exit(close(con)); b <- readBin(con, "raw", n)
  } else {
    ps <- sprintf("$b = New-Object byte[] %d; [System.Security.Cryptography.RandomNumberGenerator]::Create().GetBytes($b); ($b | ForEach-Object { $_.ToString('x2') }) -join ''", as.integer(n))
    h <- tryCatch(system2("powershell", c("-NoProfile", "-NonInteractive", "-Command", shQuote(ps)), stdout = TRUE, stderr = FALSE), error = function(e) "")
    h <- tolower(trimws(paste(h, collapse = "")))
    if (!grepl(sprintf("^[0-9a-f]{%d}$", 2L * n), h)) stop("This computer gives no secure random numbers (no /dev/urandom or PowerShell), so no key can be made.")
    return(h)
  }
  if (length(b) != n) stop("Could not read secure random numbers.")
  paste(format(as.hexmode(as.integer(b)), width = 2), collapse = "")
}

.LAB_DL <- new.env(parent = emptyenv())
.lab_type <- function(f) {
  e <- tolower(tools::file_ext(f))
  switch(e, html = "text/html; charset=utf-8", htm = "text/html; charset=utf-8", pdf = "application/pdf", png = "image/png", svg = "image/svg+xml",
         css = "text/css", csv = "text/csv; charset=utf-8", txt = "text/plain; charset=utf-8", r = "text/plain; charset=utf-8", json = "application/json",
         gz = "application/gzip", xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
         docx = "application/vnd.openxmlformats-officedocument.wordprocessingml.document", "application/octet-stream")
}
.lab_inside <- function(p, roots) {
  roots <- normalizePath(roots[nzchar(roots) & dir.exists(roots)], winslash = "/", mustWork = FALSE)
  any(vapply(roots, function(r) identical(p, r) || startsWith(p, paste0(r, "/")), TRUE))
}

#' Offer a file or folder of this user as a download; a folder is packed as .tar.gz (built into R, opened by Finder, Windows 10 and
#' later, and every Linux). Only paths inside the user's studies folder or settings folder; returns the download address (relative).
# Round 138 (A-589): without these the archive holds the name of the account that runs the server
lab_tar_flags <- function() { v <- tryCatch(suppressWarnings(system2(Sys.which("tar"), "--version", stdout = TRUE, stderr = TRUE)), error = function(e) "")
  if (any(grepl("bsdtar", v))) c("--uid", "0", "--gid", "0", "--uname", shQuote(""), "--gname", shQuote("")) else if (any(grepl("GNU", v))) c("--owner=0", "--group=0", "--numeric-owner") else character() }
lab_offer <- function(path, roots = c(studies_root(), settings_dir())) {
  p <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (!.lab_inside(p, roots)) stop("Only files in your own studies folder can be downloaded.")
  name <- basename(p); tmp <- FALSE
  if (dir.exists(p)) {
    out <- tempfile("lab_", fileext = ".tar.gz"); old <- setwd(dirname(p)); on.exit(setwd(old), add = TRUE)
    st <- tryCatch(if (nzchar(Sys.which("tar"))) system2(Sys.which("tar"), c(lab_tar_flags(), "-czf", shQuote(out), "-C", shQuote(dirname(p)), "--", shQuote(name)), stdout = FALSE, stderr = FALSE, env = if (.Platform$OS.type == "unix") "COPYFILE_DISABLE=1" else character()) else 1L, error = function(e) 1L)
    if (!identical(as.integer(st), 0L)) { unlink(out); utils::tar(out, files = name, compression = "gzip", tar = "internal") }   # the system tar is much faster; R's own is the fallback
    f <- out; fname <- paste0(name, ".tar.gz"); tmp <- TRUE
  } else { f <- p; fname <- name }
  tok <- lab_random_hex(8L)
  assign(tok, list(file = f, name = fname, tmp = tmp, at = as.numeric(Sys.time())), envir = .LAB_DL)
  k <- ls(.LAB_DL)
  if (length(k) > LAB_DL_MAX) {
    at <- vapply(k, function(x) get(x, envir = .LAB_DL)$at, 0)
    for (x in k[order(at)][seq_len(length(k) - LAB_DL_MAX)]) { y <- get(x, envir = .LAB_DL); if (isTRUE(y$tmp)) unlink(y$file); rm(list = x, envir = .LAB_DL) }
  }
  paste0("/lab/dl/", tok, "/", utils::URLencode(fname, reserved = TRUE))
}

#' The gated /lab/ route (the gate checks the cookie first): /lab/dl/<token>/<name> and /lab/guide/<file> (the offline guide).
lab_route <- function(req) {
  path <- req$PATH_INFO %||% ""; nf <- shiny::httpResponse(404L, "text/plain", "Not found")
  send <- function(f, type, name = NULL) {
    h <- list(`Cache-Control` = "no-store", `X-Content-Type-Options` = "nosniff")
    if (!is.null(name)) h$`Content-Disposition` <- sprintf("attachment; filename=\"%s\"; filename*=UTF-8''%s", gsub("[^ -~]|[\"\\\\]", "_", name), utils::URLencode(enc2utf8(name), reserved = TRUE))
    shiny::httpResponse(200L, type, list(file = normalizePath(f), owned = FALSE), headers = h)   # streamed from disk by httpuv, never read whole
  }
  if (grepl("^/lab/dl/[0-9a-f]{16}/", path)) {
    x <- get0(sub("^/lab/dl/([0-9a-f]{16})/.*$", "\\1", path), envir = .LAB_DL, inherits = FALSE)
    if (is.null(x) || !file.exists(x$file)) return(nf)
    return(send(x$file, .lab_type(x$name), x$name))
  }
  if (grepl("^/lab/guide/[A-Za-z0-9_.-]+$", path)) {
    f <- file.path(guide_dir(), basename(path))   # Round 119 (I-219)
    if (!file.exists(f) || grepl("^[.]", basename(path))) return(nf)
    return(send(f, .lab_type(f)))
  }
  nf
}

# ---- the launcher (lab_server.R) ---------------------------------------------------------------------------------------------
#' The folders of one lab user: <root>/<user>/Studies and <root>/<user>/settings. Names are letters, digits, _ and -, so a name can
#' never reach outside the root.
lab_user_dirs <- function(root, user) {
  if (!grepl(LAB_USER_RE, user)) stop("A user name may hold letters, digits, _ and - (up to 32), starting with a letter or digit: ", user)
  d <- file.path(normalizePath(root, winslash = "/", mustWork = TRUE), user)
  list(studies = file.path(d, "Studies"), config = file.path(d, "settings"))
}

#' The IPv4 addresses of this computer's network interfaces (loopback left out). Each system tool is tried in turn, so a missing tool
#' (no ifconfig on many Linux systems) only moves on to the next.
lab_local_ipv4 <- function(out = NULL) {
  ip_re <- "[0-9]{1,3}(\\.[0-9]{1,3}){3}"
  grab <- function(x, lead) unlist(regmatches(x, gregexpr(paste0("(?:", lead, ")\\K", ip_re), x, perl = TRUE)))
  run <- function(cmd, args) tryCatch(suppressWarnings(system2(cmd, args, stdout = TRUE, stderr = FALSE)), error = function(e) character())
  ips <- if (!is.null(out)) grab(out, "inet |IPv4[^:]*: ") else if (.Platform$OS.type == "windows") grab(run("ipconfig", character()), "IPv4[^:]*: ") else {
    x <- grab(run("ip", c("-4", "-o", "addr")), "inet ")
    if (!length(x)) x <- grab(run("ifconfig", character()), "inet ")
    if (!length(x)) x <- unlist(regmatches(y <- run("hostname", "-I"), gregexpr(ip_re, y)))
    x
  }
  ips <- as.character(ips); unique(ips[!startsWith(ips, "127.")])
}

#' The addresses a user can type: the computer's name and its local network addresses (or the ones the administrator gives).
lab_hosts <- function(port, names = NULL) {
  if (is.null(names) || !length(names)) {
    n <- tolower(Sys.info()[["nodename"]])
    ips <- lab_local_ipv4()
    names <- c(n, if (!grepl("[.]local$", n[1])) paste0(n[1], ".local"), ips[!startsWith(ips, "127.")], "localhost", "127.0.0.1")
  }
  unique(paste0(tolower(names[nzchar(names)]), ":", as.integer(port)))
}

#' The R program and settings an engine starts with: the same as the desktop shell (prototype/shell/src/engine.rs), so a lab engine
#' computes exactly as the desktop app does: the R executable itself (the Rscript wrapper is not relocatable), --vanilla, one thread
#' per task, a UTF-8 locale.
lab_engine_cmd <- function(engine_dir, r_home = R.home()) {
  bin <- if (.Platform$OS.type == "windows") file.path(r_home, "bin", "x64", "Rterm.exe") else file.path(r_home, "bin", "exec", "R")
  env <- c(R_HOME = r_home, R_SHARE_DIR = file.path(r_home, "share"), R_INCLUDE_DIR = file.path(r_home, "include"), R_DOC_DIR = file.path(r_home, "doc"),
           OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1", MKL_THREADING_LAYER = "SEQUENTIAL", MKL_CBWR = "COMPATIBLE")
  if (.Platform$OS.type != "windows") env <- c(env, LANG = "en_US.UTF-8", LC_ALL = "en_US.UTF-8")
  list(bin = bin, args = c("--no-echo", "--no-restore", "--vanilla", paste0("--file=", file.path(engine_dir, "main.R"))), env = env)
}

#' Start one user's engine, listening on `bind`:`port`, with the user's own folders. The secret and the personal key go to the
#' engine's standard input through a pipe and are never written to a file; the engine's messages go to <root>/<user>/engine.log.
#' Returns the pipe (keep it open: the engine stops when the launcher stops) and the key (to print once).
lab_start_user <- function(engine_dir, root, user, port, bind = "0.0.0.0", hosts = NULL) {
  dirs <- lab_user_dirs(root, user); for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  key <- lab_random_hex(32L); secret <- lab_random_hex(32L); hs <- lab_hosts(port, hosts)
  init <- jsonlite::toJSON(list(secret = secret, login_token = key, parent_pid = Sys.getpid(),
                                lab = list(user = user, port = as.integer(port), bind = bind, hosts = hs)), auto_unbox = TRUE)
  ec <- lab_engine_cmd(engine_dir)
  if (!file.exists(ec$bin)) stop("The R program was not found at ", ec$bin, ". Start lab_server.R with the R of MR Studio (see LAB_SERVER.md).")
  env <- c(ec$env, MRGUI_STUDIES_DIR = dirs$studies, MRGUI_CONFIG_DIR = dirs$config)
  old <- Sys.getenv(names(env), unset = NA); do.call(Sys.setenv, as.list(env))
  on.exit(for (k in names(env)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(old[[k]]), k)), add = TRUE)
  log <- file.path(dirname(dirs$studies), "engine.log")
  cmd <- paste(shQuote(ec$bin), paste(shQuote(ec$args), collapse = " "), ">", shQuote(log), "2>&1")
  if (.Platform$OS.type == "windows") cmd <- sprintf('cmd.exe /S /C "%s"', cmd)   # /S keeps the quotes of a first argument such as "C:/Program Files/..."
  con <- pipe(cmd, open = "w")
  writeLines(init, con); flush(con)
  list(con = con, key = key, hosts = hs, user = user, port = as.integer(port), dirs = dirs, log = log)
}
