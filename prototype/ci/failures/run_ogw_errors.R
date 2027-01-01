# UNTESTED draft, never run. Group B: what the engine says and saves when OpenGWAS gives an error. No internet, no token.
#   Rscript --vanilla run_ogw_errors.R ENGINE_DIR WORK             (WORK = a new folder)
# Expected number of comparisons: 59
#   12 errors x 3 requests (catalogue, exposure, outcome): the planned message                                    36
#   12 errors: nothing was added to the Data library                                                              12
# "page" is a sign-in page that holds the word network: the app then says that it cannot reach OpenGWAS, and names a firewall or proxy. Both texts
# are accepted for it; the text is printed, to be read by a person.
#   no token, expired token, offline mode: refused before any request                                              3
#   empty answer for the exposure and for the outcome: refused, nothing saved                                      4
#   half an answer for the outcome: the missing 20 variants are named and 20 rows are kept                         2
#   a good answer after all the errors: 40 rows; the made-up token is in no file of WORK                           2
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "p8common.R"))
a <- p8_args(2L, "run_ogw_errors.R ENGINE_DIR WORK"); E <- p8_engine(a[1], a[2]); source(file.path(here, "ogw_standin.R"))
cf <- file.path(a[2], "case.txt"); set_case <- function(k) writeLines(k, cf); set_case("ok"); calls <- 0L
be <- standin_backend(); for (n in c("info", "tophits", "outcome")) be[[n]] <- local({ f <- be[[n]]; function(...) { calls <<- calls + 1L; f(...) } })
options(mrstudio.standin_case = cf, mrgui.ogw_backend = be); tok <- standin_token(); lib <- function() sort(list.files(library_dir(E$root), recursive = TRUE))
invisible(ogw_catalogue_update(tok)); ex <- ogw_get_exposure("sim-exp-1", tok)$trait
want <- c("401" = "did not accept the access token", "403" = "refused access to this dataset with your token", "404" = "does not know this dataset ID", "429" = "has limited how many requests", "500" = "not answering properly",
          "502" = "not answering properly", "503" = "not answering properly", timeout = "took too long to answer", dns = "^Cannot reach OpenGWAS", cert = "^Cannot reach OpenGWAS", text = "unexpected answer", page = "^Cannot reach OpenGWAS|unexpected answer")
for (k in names(want)) { set_case(k); before <- lib()
  for (r in c("catalogue", "exposure", "outcome")) { m <- err_of(switch(r, catalogue = ogw_catalogue_update(tok), exposure = ogw_get_exposure("sim-exp-1", tok, name = "Second"), outcome = ogw_get_outcome("sim-out-1", ex, tok, proxies = FALSE)))
    ok(paste(k, r, "gives the planned message"), grepl(want[[k]], m), m) }
  ok(paste(k, "adds nothing to the library"), identical(before, lib())); if (k == "page") cat("TO READ, text for a sign-in page:", m, "\n") }
set_case("ok"); calls <- 0L; old <- standin_token(-1)
ok("no token", grepl("^Paste your OpenGWAS access token in Settings first", err_of(ogw_get_exposure("sim-exp-1", NULL, name = "N1"))) && calls == 0L)
ok("expired token", grepl("^The OpenGWAS access token expired on ", err_of(ogw_get_exposure("sim-exp-1", old, name = "N2"))) && calls == 0L)
ok("offline mode", grepl("^Offline mode is on in Settings", err_of(ogw_get_exposure("sim-exp-1", tok, name = "N3", offline = TRUE))) && calls == 0L)
set_case("empty"); before <- lib(); m <- err_of(ogw_get_exposure("sim-exp-1", tok, name = "Empty")); ok("empty exposure answer is refused", nzchar(m), m); ok("empty exposure answer saves nothing", identical(before, lib()))
m <- err_of(ogw_get_outcome("sim-out-1", ex, tok, proxies = FALSE)); ok("empty outcome answer is refused", nzchar(m), m); ok("empty outcome answer saves nothing", identical(before, lib())); cat("TO READ, text for an empty outcome answer:", m, "\n")
set_case("half"); o <- ogw_get_outcome("sim-out-1", ex, tok, proxies = FALSE, name = "Half outcome"); r <- library_recipe("Half outcome", E$root)
ok("half an outcome answer: the loss is said", any(grepl("20 of 40 instruments are not in this outcome", unlist(r$warnings))), paste(unlist(r$warnings), collapse = " | ")); near("half an outcome answer: rows kept", r$rows_kept, 20, 0)
set_case("ok"); invisible(ogw_get_outcome("sim-out-1", ex, tok, proxies = FALSE, name = "Good outcome")); near("good answer afterwards: rows kept", library_recipe("Good outcome", E$root)$rows_kept, 40, 0)
fs <- list.files(a[2], recursive = TRUE, full.names = TRUE, all.files = TRUE); has <- vapply(fs, function(f) length(grepRaw(charToRaw(tok), readBin(f, "raw", file.size(f)), fixed = TRUE)) > 0, TRUE); ok("the made-up token is in no file", !any(has), fs[has])
p8_end(59L)
