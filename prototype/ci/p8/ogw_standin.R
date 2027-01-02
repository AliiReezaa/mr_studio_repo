# UNTESTED draft, never run. A stand-in for OpenGWAS: invented data, no connection. Group B, and A4, A6, F3 without the real server.
# Used by run_ogw_errors.R, and by the app through make_standin_engine.py. The case is read again at every request, from the file named in
# the option mrstudio.standin_case, so it can be changed while the app runs. It replaces only the option mrgui.ogw_backend (opengwas_core.R
# 202): the instrument screen and the lookups in the browser page use other ways, so the internet must be off during these tests.
STANDIN_CASES <- c("ok", "401", "403", "404", "429", "500", "502", "503", "timeout", "dns", "cert", "text", "page", "empty", "half")
standin_case <- function() { f <- getOption("mrstudio.standin_case", ""); x <- if (nzchar(f) && file.exists(f)) trimws(readLines(f, n = 1L, warn = FALSE)) else "ok"; if (length(x) && x %in% STANDIN_CASES) x else "ok" }
standin_fail <- function() { k <- standin_case()
  m <- c("401" = "Status code from OpenGWAS API: 401 Unauthorized", "403" = "Status code from OpenGWAS API: 403 Forbidden", "404" = "Status code from OpenGWAS API: 404 Not Found",
         "429" = "Status code from OpenGWAS API: 429 Too Many Requests", "500" = "Status code from OpenGWAS API: 500 Internal Server Error", "502" = "Status code from OpenGWAS API: 502 Bad Gateway",
         "503" = "Status code from OpenGWAS API: 503 Service Unavailable", timeout = "Timeout was reached: Operation timed out after 300000 milliseconds with 0 bytes received",
         dns = "Could not resolve host: api.opengwas.io", cert = "SSL certificate problem: unable to get local issuer certificate", text = "lexical error: invalid char in json text. <html><body>Please sign in",
         page = "lexical error: invalid char in json text. <html><body>Sign in to the network")
  if (k %in% names(m)) stop(m[[k]], call. = FALSE); invisible(k) }
# 40 instruments; the effect of the exposure on the outcome is 0.25
standin_data <- local({ s <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv()) else NULL; set.seed(20270101); n <- 40L
  d <- data.frame(rsid = sprintf("rs%d", 500000000 + seq_len(n)), chr = as.character(rep(1:20, 2)), position = 1e7 * rep(1:2, each = 20) + seq_len(n), ea = rep(c("A", "C", "G", "T"), 10), nea = rep(c("G", "T", "A", "C"), 10),
                  eaf = round(stats::runif(n, .15, .85), 3), beta = round(stats::runif(n, .06, .12) * rep(c(-1, 1), 20), 5), se = round(stats::runif(n, .005, .007), 6), n = 300000, id = "sim-exp-1", trait = "Stand-in exposure", stringsAsFactors = FALSE)
  d$p <- 2 * stats::pnorm(-abs(d$beta / d$se)); d$by <- round(.25 * d$beta + stats::rnorm(n, 0, .008), 5); d$sy <- round(stats::runif(n, .006, .01), 6); if (!is.null(s)) assign(".Random.seed", s, globalenv()); d })
standin_catalogue <- data.frame(id = c("sim-exp-1", "sim-out-1"), trait = c("Stand-in exposure", "Stand-in outcome"), population = "European", sex = "Males and Females", build = "HG19/GRCh37", author = "Stand-in", consortium = "",
  category = "Risk factor", subcategory = "", unit = "SD", note = "", pmid = "1", ncase = NA, ncontrol = NA, sample_size = c(300000, 230000), nsnp = 1e7, year = 2020, mr = 1, stringsAsFactors = FALSE)
standin_backend <- function() { X <- c("rsid", "chr", "position", "ea", "nea", "eaf", "beta", "se", "p", "n", "id", "trait"); cut <- function(d) switch(standin_case(), empty = d[0, , drop = FALSE], half = d[seq_len(nrow(d) %/% 2L), , drop = FALSE], d)
  list(info = function(jwt, id = NULL) { standin_fail(); if (is.null(id)) standin_catalogue else standin_catalogue[standin_catalogue$id == id, ] },
    tophits = function(id, p, r2, kb, pop, jwt, clump = 1, force = FALSE) { standin_fail(); cut(standin_data[, X]) },
    assoc = function(snps, id, jwt) { standin_fail(); cut(standin_data[standin_data$rsid %in% snps, X]) },
    outcome = function(snps, id, proxies, rsq, maf, jwt) { standin_fail(); d <- cut(standin_data[standin_data$rsid %in% snps, ]); k <- nrow(d)
      data.frame(SNP = d$rsid, chr = d$chr, pos = d$position, beta.outcome = d$by, se.outcome = d$sy, samplesize.outcome = rep(230000, k), pval.outcome = 2 * stats::pnorm(-abs(d$by / d$sy)), eaf.outcome = d$eaf, effect_allele.outcome = d$ea,
                 other_allele.outcome = d$nea, outcome = rep("Stand-in outcome", k), id.outcome = rep("sim-out-1", k), proxy.outcome = rep(FALSE, k), target_snp.outcome = rep(NA_character_, k), proxy_snp.outcome = rep(NA_character_, k), stringsAsFactors = FALSE) },
    clump = function(snps, p, r2, kb, pop, jwt) { standin_fail(); snps }, files = function(id, jwt) { standin_fail(); list() },
    phewas = function(snps, p, jwt) { standin_fail(); data.frame() }, ols = function(q) { standin_fail(); list() },
    annot = function(rsids, build = "GRCh37") stop("The stand-in has no genes."), genes = function(rsids) stop("The stand-in has no genes."), ping = function() { standin_fail(); list(ok = TRUE, detail = "stand-in, no connection") }) }
# Text with the shape of a token (the app checks the shape and the date). It is no credential and opens nothing.
standin_token <- function(days = 5) { b <- function(x) gsub("[=\n]", "", chartr("+/", "-_", jsonlite::base64_enc(charToRaw(x))))
  paste(b('{"alg":"none","typ":"JWT"}'), b(sprintf('{"iss":"stand-in","sub":"nobody","iat":1,"exp":%.0f}', as.numeric(Sys.time()) + days * 86400)), b("this is not a signature"), sep = ".") }
