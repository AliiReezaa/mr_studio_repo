# MR Studio lab server (Round 119, I-145). Runs the same engine headless on a lab computer for several users on the local network.
#
#   Rscript lab_server.R --root /srv/mrstudio --users alice,bob [--port 8400] [--bind 0.0.0.0] [--host labpc.local,192.168.1.20]
#
# Each user gets an engine of their own on port, port + 1, ... with the folders <root>/<user>/Studies and <root>/<user>/settings
# (its messages go to <root>/<user>/engine.log).
# The personal sign-in address of each user is printed once below; the key in it is held only in the engines' memory and is never
# written to a file. Give each address to its user only. Stop the server with Ctrl+C: the engines stop with it.
# See docs/LAB_SERVER.md.

args_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(args_dir, "gate.R"))   # %||%
source(file.path(args_dir, "lab_core.R"))

lab_args <- function(a = commandArgs(TRUE)) {
  out <- list(port = 8400L, bind = "0.0.0.0", host = NULL, root = NULL, users = NULL)
  i <- 1L
  while (i <= length(a)) {
    k <- a[i]; v <- if (i < length(a)) a[i + 1L] else NA_character_
    if (!k %in% c("--root", "--users", "--port", "--bind", "--host") || is.na(v)) stop("Unknown or incomplete option: ", k, call. = FALSE)
    switch(k, `--root` = out$root <- v, `--users` = out$users <- strsplit(v, ",", fixed = TRUE)[[1]], `--port` = out$port <- as.integer(v),
           `--bind` = out$bind <- v, `--host` = out$host <- strsplit(v, ",", fixed = TRUE)[[1]])
    i <- i + 2L
  }
  if (is.null(out$root) || !dir.exists(out$root)) stop("Give an existing folder with --root.", call. = FALSE)
  out$users <- unique(trimws(out$users)); if (!length(out$users)) stop("Give the users with --users, for example --users alice,bob.", call. = FALSE)
  dup <- out$users[duplicated(tolower(out$users))]   # Alice and alice share one folder on macOS and Windows disks
  if (length(dup)) stop("User names must differ by more than upper and lower case: ", paste(dup, collapse = ", "), call. = FALSE)
  bad <- out$users[!grepl(LAB_USER_RE, out$users)]; if (length(bad)) stop("Not a valid user name: ", paste(bad, collapse = ", "), call. = FALSE)
  if (is.na(out$port) || out$port < 1024L || out$port + length(out$users) - 1L > 65535L) stop("--port must be between 1024 and 65535.", call. = FALSE)
  out
}

lab_port_open <- function(port, host = "127.0.0.1") {
  s <- tryCatch(suppressWarnings(socketConnection(host, port, open = "r+b", blocking = TRUE, timeout = 1)), error = function(e) NULL)
  if (is.null(s)) return(FALSE); close(s); TRUE
}

if (sys.nframe() == 0L) {
  o <- lab_args()
  ph <- if (o$bind %in% c("0.0.0.0", "::")) "127.0.0.1" else o$bind   # where this computer reaches the engines
  cat("MR Studio lab server. Folder:", normalizePath(o$root), "\n")
  started <- list()
  for (i in seq_along(o$users)) {
    port <- o$port + i - 1L
    if (lab_port_open(port, ph)) { cat(sprintf("Port %d is in use; %s is not started.\n", port, o$users[i])); next }
    started[[o$users[i]]] <- lab_start_user(args_dir, o$root, o$users[i], port, o$bind, o$host)
  }
  for (u in started) {
    t0 <- Sys.time(); while (!lab_port_open(u$port, ph) && difftime(Sys.time(), t0, units = "secs") < 120) Sys.sleep(1)
    hs <- u$hosts[!grepl("^(localhost|127[.]0[.]0[.]1):", u$hosts)]; h <- if (length(hs)) hs[1] else u$hosts[1]
    if (lab_port_open(u$port, ph)) cat(sprintf("\n%s: http://%s/auth?t=%s\n  studies folder: %s\n", u$user, h, u$key, u$dirs$studies))
    else cat(sprintf("\n%s: the engine did not start on port %d. See %s\n", u$user, u$port, u$log))
  }
  started <- lapply(started, function(u) { u$key <- NULL; u })   # the keys stay only in the engines' memory; the pipes stay open
  if (!length(started)) stop("No user was started.", call. = FALSE)
  cat("\nGive each address to its user only (it signs in as that user). The same address works with these computer names:",
      paste(unique(sub(":[0-9]+$", "", started[[1]]$hosts)), collapse = ", "), "\nPress Ctrl+C to stop the server.\n")
  repeat Sys.sleep(3600)   # the engines watch this process and stop when it ends
}
