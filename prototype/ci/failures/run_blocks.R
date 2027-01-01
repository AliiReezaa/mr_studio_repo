# UNTESTED draft, never run. An outcome look-up is sent in blocks (64 variants in one request of ieugwasr::associations). What happens when ONE block fails?
#   Rscript --vanilla run_blocks.R ENGINE_DIR WORK
# A small web server on this computer (httpuv, 127.0.0.1, its own R process) takes the place of OpenGWAS: 100 instruments, so 2 blocks. The
# real packages are used; only their address is changed (option ieugwasr_api). No internet, no real token.
#   ok         both blocks answered: 100 rows, and the server saw 2 requests (so the loop of blocks was really reached)
#   400, 429, 503   the second block fails: the whole look-up must fail with a reason and save nothing (503 is tried 6 times: about 1 minute)
#   empty      the second block is an empty list: 36 variants are missing, they must be counted and named, 64 rows are kept
# Expected number of comparisons: 11
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(2L, "run_blocks.R ENGINE_DIR WORK"); E <- p8_engine(a[1], a[2]); source(file.path(here, "ogw_standin.R")); set.seed(20270101); n <- 100L; W <- normalizePath(a[2], winslash = "/")
d <- data.frame(SNP = sprintf("rs%d", 600000000 + seq_len(n)), effect_allele = "A", other_allele = "G", eaf = .3, beta = round(stats::runif(n, .05, .1), 6), se = .005, N = 100000); d$p <- signif(2 * stats::pnorm(-abs(d$beta / d$se)), 6); f <- file.path(W, "x.csv"); utils::write.csv(d, f, row.names = FALSE, quote = FALSE); invisible(p8_import(f, p8_facts("Block exposure", "exposure", "yes"), E$root))
ans <- data.frame(rsid = d$SNP, chr = "1", position = seq_len(n) * 1e6, ea = "A", nea = "G", eaf = .3, beta = round(.25 * d$beta, 6), se = .006, p = .01, n = 80000, id = "sim-out-1", trait = "Stand-in outcome"); saveRDS(ans, file.path(W, "answer.rds")); case <- file.path(W, "block_case.txt"); seen <- file.path(W, "requests.txt"); pidf <- file.path(W, "server.pid"); srv <- file.path(W, "server.R")
writeLines(c("a <- commandArgs(TRUE); D <- readRDS(file.path(a[1], 'answer.rds')); writeLines(as.character(Sys.getpid()), file.path(a[1], 'server.pid')); J <- list('Content-Type' = 'application/json')",
  "out <- function(code, body, extra = list()) list(status = code, headers = c(J, extra), body = body)",
  "httpuv::runServer('127.0.0.1', as.integer(a[2]), list(call = function(req) { if (!grepl('associations', req$PATH_INFO)) return(out(200L, '[]'))",
  "  q <- jsonlite::fromJSON(rawToChar(req$rook.input$read())); v <- unlist(q$variant); k <- readLines(file.path(a[1], 'block_case.txt'), n = 1L); cat(length(v), '\\n', file = file.path(a[1], 'requests.txt'), append = TRUE)",
  "  if (D$rsid[100] %in% v && k != 'ok') { if (k == 'empty') return(out(200L, '[]')); return(out(as.integer(k), '{\"message\":\"planned failure of this block\"}', if (k == '429') list('retry-after' = '1') else list())) }",
  "  out(200L, as.character(jsonlite::toJSON(D[D$rsid %in% v, ], digits = 10))) }))"), srv)
writeLines("ok", case); port <- httpuv::randomPort(); rscript_background(c("--vanilla", shQuote(srv), shQuote(W), port), log = file.path(W, "server.log")); url <- sprintf("http://127.0.0.1:%d/", port); up <- FALSE
for (i in 1:240) { if (isTRUE(tryCatch(curl::curl_fetch_memory(paste0(url, "status"))$status_code == 200, error = function(e) FALSE))) { up <- TRUE; break }; Sys.sleep(.5) }
stop_server <- function() if (file.exists(pidf)) tools::pskill(as.integer(readLines(pidf)[1])); if (!up) { stop_server(); p8_stop("the small web server did not start") }
for (p in c("ieugwasr", "TwoSampleMR")) invisible(loadNamespace(p))   # loading sets the address of the real server, so the change comes after it
options(ieugwasr_api = url); be <- ogw_backend(); be$info <- function(jwt, id = NULL) if (is.null(id)) standin_catalogue else standin_catalogue[standin_catalogue$id == id, ]; tok <- standin_token(); lib <- function() sort(list.files(library_dir(E$root), recursive = TRUE))
get1 <- function(k) { writeLines(k, case); unlink(seen); options(ieugwasr_reset = NULL); err_of(ogw_get_outcome("sim-out-1", "Block exposure", tok, proxies = FALSE, name = paste("Outcome", k), backend = be)) }
m <- get1("ok"); ok("both blocks: no error", !nzchar(m), m); near("both blocks: rows kept", err_num <- tryCatch(as.numeric(library_recipe("Outcome ok", E$root)$rows_kept), error = function(e) NA_real_), 100, 0); ok("the server saw two blocks, 64 and 36 variants", file.exists(seen) && identical(sort(as.integer(trimws(readLines(seen)))), c(36L, 64L)), if (file.exists(seen)) paste(readLines(seen), collapse = " ") else "none")
for (k in c("400", "429", "503")) { before <- lib(); m <- get1(k); ok(paste("one block fails with", k, "- the whole look-up fails with a reason"), nchar(m) > 20L, m); ok(paste("one block fails with", k, "- nothing is saved"), identical(before, lib())); cat("TO READ ", k, ": ", m, "\n", sep = "") }
m <- get1("empty"); r <- tryCatch(library_recipe("Outcome empty", E$root), error = function(e) NULL); ok("one block empty: 64 rows kept and 36 counted as missing", !is.null(r) && identical(as.integer(r$rows_kept), 64L) && identical(as.integer(r$lookup$missing), 36L), m); ok("one block empty: the loss is said", any(grepl("36 of 100 instruments are not in this outcome", unlist(r$warnings))), paste(unlist(r$warnings), collapse = " | "))
stop_server(); p8_end(11L)
