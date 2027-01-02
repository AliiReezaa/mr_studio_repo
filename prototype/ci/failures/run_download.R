# UNTESTED draft, never run. The download of a complete GWAS when the server fails in the middle. The real job of the app is used (fullgwas_core.R: start,
# background process, Resume); only the address of the file is that of a small server on this computer. No internet, no real token.
#   Rscript --vanilla run_download.R ENGINE_DIR WORK PYTHON      (WORK = a new folder, PYTHON = the Python 3 command, for example python3; it starts serve_cut.py)
# Expected number of comparisons: 22, for both builds. Time about 8 minutes: in the case cut503 the app tries 30 times, with 10 seconds between.
#   cut        half, then the server works: it goes on by itself, from the place where it stopped, and the dataset is right    5
#   cut503     half, then always 503: error text, nothing in the library, the part is kept; then Resume goes on from there     7
#   cut403     half, then always 403 (the link has expired): error text, nothing in the library; Resume works                  3
#   norange    the server cannot send a part: the file is started again, and the dataset is right                              2
#   page       the first answer is a sign-in page with status 200: nothing wrong is saved; Resume; start again after Remove    3
#   cut401     half, and the number of missing bytes ends with 401: it must go on by itself as in the case cut                 2
# Two are marked CLAIM: reading the code suggests that they fail in both builds. page: the page stays at the start of the part that is kept, the
# rest of the file is added to it, and Resume finds a file of the right size, so the same error comes again each time. cut401: the app looks for
# 401 or 403 anywhere in the text of the error, so a count of bytes can be taken for an expired link.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(3L, "run_download.R ENGINE_DIR WORK PYTHON"); E <- p8_engine(a[1], a[2], more = "bg_core.R"); source(file.path(here, "ogw_standin.R")); Sys.setenv(no_proxy = "127.0.0.1", NO_PROXY = "127.0.0.1")
W <- file.path(normalizePath(a[2], winslash = "/"), "server"); dir.create(W); w <- function(n) file.path(W, n); set_case <- function(k) writeLines(k, w("case.txt")); set_case("ok")
end_server <- function() invisible(file.create(w("stop.txt"))); system2(a[3], c("-I", shQuote(file.path(here, "serve_cut.py")), shQuote(W)), stdout = w("server.log"), stderr = w("server.log"), wait = FALSE)
for (i in 1:240) { if (file.exists(w("port.txt"))) break; Sys.sleep(.5) }
if (!file.exists(w("port.txt"))) { end_server(); p8_stop("the small web server did not start: ", paste(readLines(w("server.log"), warn = FALSE), collapse = " ")) }
port <- readLines(w("port.txt"), warn = FALSE)[1]; want <- jsonlite::fromJSON(w("served.json")); tok <- standin_token(); be <- standin_backend()
be$info <- function(jwt, id = NULL) { d <- standin_catalogue[1, ]; d$id <- if (is.null(id)) "sim-dl-0" else id; d }
be$files <- function(id, jwt) list(sprintf("http://127.0.0.1:%s/files/%s.vcf.gz?sig=1", port, id), sprintf("http://127.0.0.1:%s/files/%s.vcf.gz.tbi?sig=1", port, id))
wait_end <- function(id) { for (i in 1:1800) { j <- fullgwas_job_read(id, E$root); if (!is.null(j) && !identical(j$state, "running")) return(j); Sys.sleep(.5) }; list(state = "still running after 15 minutes", msg = "") }
begin <- function(id) { m <- err_of(fullgwas_download_start(id, paste("Dataset", id), tok, root = E$root, backend = be, plan = list(level = "ok", bytes = want$bytes, existing = NULL))); if (nzchar(m)) list(state = "not started", msg = m) else wait_end(id) }
resume <- function(id) { m <- err_of(fullgwas_resume(id, tok, root = E$root, backend = be)); if (nzchar(m)) list(state = "not started", msg = m) else wait_end(id) }
reqs <- function(k) { f <- w("requests.txt"); x <- if (file.exists(f)) utils::read.delim(f, header = FALSE, col.names = c("case", "n", "start", "status", "sent")) else data.frame(case = character(), n = 0[0], start = 0[0], status = 0[0], sent = 0[0]); x[x$case == k, ] }
saved <- function(id) dir.exists(file.path(library_dir(E$root), paste("Dataset", id))); say <- function(j) paste(j$state, "-", j$msg)
# the whole file arrived unchanged, and the dataset holds all its rows and effects
right <- function(id, j) { if (!identical(j$state, "done") || !saved(id)) return(FALSE); n <- paste("Dataset", id); r <- library_recipe(n, E$root); d <- library_dataset(n, E$root)$data
  identical(r$original$sha256, want$sha256) && identical(as.integer(r$rows_kept), as.integer(want$rows)) && nrow(d) == want$rows && abs(sum(d$beta) - want$sum_beta) < 1e-6 }
part <- function(id) { f <- file.path(.fg_dl_dir(id, E$root), "gwas.vcf.gz.part"); if (file.exists(f)) file.size(f) else 0 }
# cut   # 5
set_case("cut 1"); j <- begin("sim-dl-1"); q <- reqs("cut 1"); ok("cut: the download ends without a person", identical(j$state, "done"), say(j)); ok("cut: the dataset is right (SHA-256, rows, effects)", right("sim-dl-1", j), say(j))
ok("cut: the server really cut the first answer", nrow(q) >= 2L && q$sent[1] == want$half, nrow(q)); ok("cut: it went on from what was kept, not from the start", nrow(q) >= 2L && q$start[2] > 0 && q$start[2] <= want$half && q$status[2] == 206, paste(q$start, collapse = " "))
f <- file.path(library_dir(E$root), "Dataset sim-dl-1", "sim-dl-1.vcf.gz"); ok("cut: the kept file is the file of the server", file.exists(f) && identical(p8_sha(f), want$sha256))
# cut503   # 7
set_case("cut503 2"); j <- begin("sim-dl-2"); q <- reqs("cut503 2"); k <- part("sim-dl-2"); ok("cut503: an error that names Resume", identical(j$state, "error") && grepl("^The download stopped at .* of .* Choose Resume to continue where it stopped", j$msg), say(j))
ok("cut503: it was tried again before that", sum(q$status == 503) >= 2L, nrow(q)); ok("cut503: nothing is in the library", !saved("sim-dl-2")); ok("cut503: what was downloaded is kept", k > 0 && k <= want$half, k)
set_case("ok 2"); j <- resume("sim-dl-2"); q <- reqs("ok 2"); ok("cut503: Resume ends the download", identical(j$state, "done"), say(j)); ok("cut503: Resume asks only for the rest", nrow(q) >= 1L && k > 0 && q$start[1] == k, paste(q$start, collapse = " ")); ok("cut503: the dataset is right", right("sim-dl-2", j), say(j))
# cut403   # 3
set_case("cut403 3"); j <- begin("sim-dl-3"); ok("cut403: the text says that the link has expired", identical(j$state, "error") && grepl("^The download link has expired. Choose Resume", j$msg), say(j)); ok("cut403: nothing is in the library", !saved("sim-dl-3"))
set_case("ok 3"); j <- resume("sim-dl-3"); ok("cut403: after Resume the dataset is right", right("sim-dl-3", j), say(j))
# norange   # 2
set_case("norange 4"); j <- begin("sim-dl-4"); q <- reqs("norange 4"); ok("norange: the dataset is right", right("sim-dl-4", j), say(j)); ok("norange: the file was asked for again from the start", any(q$start[-1] <= 0), paste(q$start, collapse = " "))
# page   # 3
set_case("page 5"); j <- begin("sim-dl-5"); cat("TO READ, text after a sign-in page:", say(j), "\n"); ok("page: nothing wrong is saved, and a reason is given", right("sim-dl-5", j) || (identical(j$state, "error") && nchar(j$msg) > 20L && !saved("sim-dl-5")), say(j))
if (!identical(j$state, "done")) { set_case("ok 5"); j <- resume("sim-dl-5") }; ok("CLAIM page: after Resume, with a server that works, the dataset is right", right("sim-dl-5", j), say(j))
if (!identical(j$state, "done")) { fullgwas_discard("sim-dl-5", E$root); j <- begin("sim-dl-5") }; ok("page: after Remove and a new start the dataset is right", right("sim-dl-5", j), say(j))
# cut401   # 2
set_case("cut401 6"); j <- begin("sim-dl-6"); ok("CLAIM cut401: the download ends without a person", identical(j$state, "done"), say(j)); if (!identical(j$state, "done")) { set_case("ok 6"); j <- resume("sim-dl-6") }; ok("cut401: the dataset is right, at the latest after Resume", right("sim-dl-6", j), say(j))
end_server(); p8_end(22L)
