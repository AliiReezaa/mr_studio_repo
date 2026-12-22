# MR GUI engine — connection gate in front of Shiny (contracts C10)
#
# Shiny serves through httpuv. Every request that reaches R passes through
# shiny:::handlerManager (HTTP) or its WebSocket handler list. We prepend one
# gate to each list, so the gate runs before any Shiny code, for every HTTP
# request handled in R and for every WebSocket connection.
#
# Requests for Shiny's bundled static files (/shared/..., resource paths) are
# served by httpuv in C++ without entering R, so they are NOT gated. Rule: only
# public library files may be static; user data (results, figures, reports) is
# never registered as a resource path and is served only through gated routes.
#
# Uses shiny internals (handlerManager); pinned and covered by the gate test.

COOKIE_NAME <- "mrgui_s"

.const_eq <- function(a, b) {
  a <- charToRaw(enc2utf8(a %||% "")); b <- charToRaw(enc2utf8(b %||% ""))
  if (length(a) != length(b)) return(FALSE)
  sum(bitwXor(as.integer(a), as.integer(b))) == 0   # bitwise; base xor() is logical and would accept any token
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

.cookie_value <- function(header, name) {
  if (is.null(header) || !nzchar(header)) return(NULL)
  for (part in strsplit(header, ";", fixed = TRUE)[[1]]) {
    kv <- strsplit(trimws(part), "=", fixed = TRUE)[[1]]
    if (length(kv) >= 2 && kv[1] == name) return(paste(kv[-1], collapse = "="))
  }
  NULL
}

.forbidden <- function() shiny::httpResponse(403L, "text/plain", "Forbidden")

# Round 119 (I-145): the lab server. `lab` = list(hosts = c("labpc:8401", "192.168.1.20:8401")) opens the engine to the local
# network: the Host and Origin must be one of those names, the login key is the user's personal key (reusable, held in memory only;
# 10 failed attempts lock the sign-in for 10 minutes), the cookie is named per port (browsers share cookies across ports), and
# /lab/... requests with a valid cookie go to the lab route (downloads, the guide). Without `lab` nothing changes.
.gate_limiter <- function(max_fail = 10L, window = 600) {
  e <- new.env(); e$t <- numeric()
  list(blocked = function(now = as.numeric(Sys.time())) { e$t <- e$t[e$t > now - window]; length(e$t) >= max_fail },
       fail = function(now = as.numeric(Sys.time())) e$t <- c(e$t[e$t > now - window], now))
}
install_gate <- function(secret, login_token, port, lab = NULL, install = TRUE) {
  force(secret); force(login_token); force(port)   # the caller deletes its copies
  hosts <- if (is.null(lab)) sprintf("127.0.0.1:%d", port) else unique(tolower(as.character(unlist(lab$hosts))))   # browsers send host names in lower case
  if (!length(hosts) || any(!nzchar(hosts))) stop("The lab server needs at least one host name.")
  origins <- c(paste0("http://", hosts), if (!is.null(lab)) paste0("https://", hosts))   # lab: also behind an HTTPS reverse proxy
  token_state <- new.env(); token_state$unused <- TRUE
  cname <- if (is.null(lab)) COOKIE_NAME else paste0(COOKIE_NAME, "_", port)
  lim <- .gate_limiter()

  host_ok <- function(req) length(req$HTTP_HOST) == 1L && isTRUE(tolower(req$HTTP_HOST) %in% hosts)
  cookie_ok <- function(req) .const_eq(.cookie_value(req$HTTP_COOKIE, cname), secret)

  # SameSite=Lax, not Strict: the shell window starts on tauri://localhost and navigates to
  # http://127.0.0.1:<port>/auth. WebKit treats that chain as cross-site initiated and withholds
  # Strict cookies on the redirect to "/", which produced "Forbidden" in the real app (found
  # 2026-11-01). Lax is sent on top-level GET navigations; the Host check, the Origin check on
  # WebSockets and the secret in the cookie remain the real protection.
  http_gate <- function(req) {
    if (!host_ok(req)) return(.forbidden())                    # DNS rebinding
    if (identical(req$PATH_INFO, "/auth")) {                    # one-time login
      t <- shiny::parseQueryString(req$QUERY_STRING %||% "")$t
      if (!is.null(lab)) {                                       # the lab key can be used again, with a limit on failed attempts
        if (lim$blocked()) return(shiny::httpResponse(429L, "text/plain", "Too many failed sign-ins. Try again in 10 minutes."))
        if (!.const_eq(t, login_token)) { lim$fail(); return(.forbidden()) }
      } else {
        if (!isTRUE(token_state$unused) || !.const_eq(t, login_token)) return(.forbidden())
        token_state$unused <- FALSE
      }
      return(shiny::httpResponse(302L, "text/plain", "", headers = list(
        Location = "/",
        `Set-Cookie` = sprintf("%s=%s; Path=/; HttpOnly; SameSite=Lax%s", cname, secret, if (!is.null(lab) && identical(tolower(req$HTTP_X_FORWARDED_PROTO %||% ""), "https")) "; Secure" else ""),
        `Cache-Control` = "no-store")))
    }
    if (!cookie_ok(req)) return(.forbidden())
    # Round 119 (I-165): the bundled fonts, behind the same checks as the page (only the .woff2 files of ui/fonts, by name)
    if (startsWith(req$PATH_INFO %||% "", "/mrs-fonts/")) {
      d <- getOption("mrstudio.fonts_dir", ""); f <- substring(req$PATH_INFO, 12L)
      if (!nzchar(d) || !grepl("^[a-z-]+[.]woff2$", f) || !file.exists(file.path(d, f))) return(shiny::httpResponse(404L, "text/plain", "Not found"))
      return(shiny::httpResponse(200L, "font/woff2", readBin(file.path(d, f), "raw", file.size(file.path(d, f))), headers = list(`Cache-Control` = "private, max-age=86400")))
    }
    # Round 119 (I-346): plotly.js of the R package plotly, for the interactive figures, as a file behind the same checks (it was sent as a
    # 3.5 MB string over the websocket, and on Windows the figures stayed blank when it did not arrive)
    if (identical(req$PATH_INFO %||% "", "/mrs-lib/plotly.min.js")) {
      f <- getOption("mrstudio.plotly_js", ""); if (!nzchar(f) || !file.exists(f)) return(shiny::httpResponse(404L, "text/plain", "Not found"))
      return(shiny::httpResponse(200L, "text/javascript; charset=utf-8", readBin(f, "raw", file.size(f)), headers = list(`Cache-Control` = "private, max-age=86400")))
    }
    if (!is.null(lab) && startsWith(req$PATH_INFO %||% "", "/lab/")) {
      h <- getOption("mrstudio.lab_route"); if (!is.function(h)) return(shiny::httpResponse(404L, "text/plain", "Not found"))
      return(tryCatch(h(req), error = function(e) shiny::httpResponse(404L, "text/plain", "Not found")))
    }
    NULL                                                         # pass to Shiny
  }

  ws_gate <- function(ws) {
    req <- ws$request
    if (!host_ok(req) || length(req$HTTP_ORIGIN) != 1L || !isTRUE(tolower(req$HTTP_ORIGIN) %in% origins) || !cookie_ok(req)) {
      ws$close()
      return(TRUE)                                               # handled: stop here
    }
    NULL                                                         # continue to Shiny (HandlerList stops at the first non-NULL result)
  }

  if (!isTRUE(install)) return(list(http = http_gate, ws = ws_gate, hosts = hosts, cookie = cname))   # for the tests
  hm <- shiny:::handlerManager
  hm$addHandler(http_gate, "mrgui_gate", tail = FALSE)
  hm$addWSHandler(ws_gate, "mrgui_gate", tail = FALSE)
  invisible(TRUE)
}
