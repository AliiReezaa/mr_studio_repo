skip <- function(...) { n_skip <<- n_skip + 1L; cat(...) }
away <- function(n, why) { n_away <<- n_away + n; cat(sprintf("NOT HERE  %d %s: %s\n", n, if (n == 1L) "test" else "tests", why)) }
.has_exit <- function(e) { if (!is.call(e)) return(FALSE); h <- e[[1]]; if (identical(h, quote(`function`)) || identical(h, quote(local))) return(FALSE); if (identical(h, quote(on.exit))) return(TRUE); any(vapply(as.list(e), function(z) if (missing(z)) FALSE else .has_exit(z), TRUE)) }
.run_block <- function(q) { fr <- NULL; keep <- function(e) fr <<- e; f <- eval(call("function", NULL, call("{", call(".keep_frame"), q)), globalenv()); assign(".keep_frame", function() keep(parent.frame()), envir = globalenv()); v <- f(); for (n in ls(fr, all.names = TRUE)) assign(n, get(n, fr), envir = globalenv()); v }
expect <- function(desc, ok) { q <- substitute(ok); if (identical(parent.frame(), globalenv()) && .has_exit(q)) ok <- .run_block(q); if (isTRUE(ok)) { n_pass <<- n_pass + 1L; cat("PASS ", desc, "\n") } else { n_fail <<- n_fail + 1L; cat("FAIL ", desc, "\n") } }
text_from <- function(s, i) substr(s, i, nchar(s))
err_of <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
bidir_script_quick <- function(...) gsub("num_pert = 100", "num_pert = 5", bidir_script_full(...), fixed = TRUE)
ref <- function(f) suppressWarnings(f(dd$beta_x, dd$beta_y, dd$se_x, dd$se_y, TwoSampleMR::default_parameters()))
tab_md5 <- function(d) unname(tools::md5sum(list.files(file.path(d, "04_tables"), full.names = TRUE)))
run_verify <- function(dir, from = tempdir()) {
  old <- setwd(from); on.exit(setwd(old)); lib_old <- Sys.getenv("R_LIBS", unset = NA); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)); rh_old <- Sys.getenv("RHOME", unset = NA); Sys.setenv(RHOME = R.home())
  on.exit(if (is.na(lib_old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = lib_old), add = TRUE)
  on.exit(if (is.na(rh_old)) Sys.unsetenv("RHOME") else Sys.setenv(RHOME = rh_old), add = TRUE)
  suppressWarnings(system2(default_rscript(), c("--vanilla", shQuote(file.path(dir, "VERIFY_IN_R.R"))), stdout = TRUE, stderr = TRUE))
}
fct <- function(nm, role, ind, ea_ok = "yes") list(name = nm, role = role, kind = "continuous", scale = "beta", ea_ok = ea_ok, frq = "eaf", build = "37", ancestry = "EUR", n = "", scope = "selected", sex = "both", ukb = FALSE, independent = ind)
zl <- function(f) utils::unzip(file.path(pkd, f), list = TRUE)$Name
mkc <- function(ex, out, ov, sim = FALSE) list(simulated = sim, p = list(ex = ex, exName = ex, out = out, outName = out), overlap = ov)
by8 <- function(m) Filter(function(e) e$method == m, pl8$estimates)[[1]]
dm <- function(f) f(d8$beta_x, d8$beta_y, d8$se_x, d8$se_y, tp)
by10 <- function(m) Filter(function(e) e$method == m, pl10$estimates)[[1]]
sg <- function(n) Filter(function(g) g$method == "steiger" && g$name == n, pl15$diagnostics)[[1]]
sg16 <- function(n) Filter(function(g) g$method == "steiger" && g$name == n, pl16$diagnostics)[[1]]
cr <- function(m) Filter(function(x) x$method == m, cp$rows)[[1]]
fd <- function(m) Filter(function(e) e$method == m, pd11$estimates)[[1]]
b64u <- function(x) gsub("[=\n]", "", chartr("+/", "-_", jsonlite::base64_enc(charToRaw(x))))
fake_jwt <- function(exp) paste(b64u('{"alg":"RS256","typ":"JWT"}'), b64u(sprintf('{"iss":"api.opengwas.io","sub":"someone@example.org","iat":1,"exp":%d}', as.integer(exp))), "c2lnbmF0dXJlLXNpZ25hdHVyZS1zaWduYXR1cmU", sep = ".")
mk_snp <- function(i) sprintf("rs%d", 1000 + i)
mk_out <- function(ix, proxy = FALSE) data.frame(SNP = if (proxy) mk_snp(ix) else mk_snp(ix), chr = ex_t$chr[ix], pos = ex_t$position[ix], beta.outcome = oy_beta[ix], se.outcome = oy_se[ix], samplesize.outcome = 230000, pval.outcome = 2 * pnorm(-abs(oy_beta[ix] / oy_se[ix])),
  eaf.outcome = ex_t$eaf[ix], effect_allele.outcome = ex_t$ea[ix], other_allele.outcome = ex_t$nea[ix], outcome = "Simulated heart disease", id.outcome = "sim-out-1", proxy.outcome = proxy,
  target_snp.outcome = if (proxy) mk_snp(ix) else NA_character_, proxy_snp.outcome = if (proxy) sprintf("rs%d", 999999000 + ix) else NA_character_, stringsAsFactors = FALSE)
chk <- function(jwt) { if (!is.null(mock$fail)) stop(mock$fail); if (!identical(jwt, tok_ok)) stop("Status code from OpenGWAS API: 401 Message: must provide a token") }
sr <- function(...) ogw_search(cat12, ...)$rows$id
fe <- function(m) ogw_friendly(simpleError(m))
scan_for_token <- function(dirs) { fs <- unlist(lapply(dirs, function(d) list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE))); fs <- fs[file.info(fs)$size > 0 & !file.info(fs)$isdir]; any(vapply(fs, function(f) { x <- readBin(f, "raw", file.size(f)); length(grepRaw(charToRaw(substr(tok_ok, 1, 40)), x, fixed = TRUE)) > 0L }, TRUE)) }
st_of <- function(id) cl$status[cl$variant_id == id]
imp19 <- function(f, facts) { hd <- import_read_head(file.path(td19, f)); sg <- import_suggest(hd$columns, hd$rows); mp <- lapply(sg, function(x) x$column); mp <- mp[!vapply(mp, is.null, TRUE)]; import_save(file.path(td19, f), f, hd$sep, hd$columns, mp, facts) }
wait_job <- function(d) { for (i in 1:60) { js <- .ld_job_read(d); if (!is.null(js) && js$state %in% c("done", "error")) break; Sys.sleep(1) }; .ld_job_read(d) }
own_or_reused <- function(o, ex, suffix) grepl(paste0(suffix, "$"), o$trait) || identical(o$source$params$exposure_sha256, ex$original$sha256)
g19 <- function(i, col = "status") rows19[[col]][rows19$item == i]
mk <- function(...) modifyList(fx_base, list(...))
rl <- function(fe, m) vapply(fe$methods[[m]]$reasons, `[[`, "", "rule")
fe24 <- function(ans) { ov <- if (is.null(ans)) list() else setNames(list(list(answer = ans)), "lib:A | lib:B")
  r <- feasibility(list(modifyList(freal, list(i2gx = 0.8))), overlap = ov)$methods$egger$reasons; r[[which(vapply(r, `[[`, "", "rule") == "R24")]]$msg }
r21m <- function(n, m) { r <- feasibility(list(mk(instruments = n)))$methods[[m]]$reasons; r[[which(vapply(r, `[[`, "", "rule") == "R21")]]$msg }
imp26 <- function(df, nm, role, ind, strand) { f <- tempfile(fileext = ".csv"); utils::write.csv(df, f, row.names = FALSE)
  invisible(import_save(f, basename(f), ",", names(df), m26, modifyList(fct(nm, role, ind), list(frq = "none", strand = strand)))) }
lim_of <- function(meth, nm) { h <- studio_new(nm); r <- studio_run(h, pf$exposure_label, pf$outcome_label, pf$input, meth, idx = 1L)
  ui_state_set(h$con, "pairs", list(list(ex = "lib:Fwd X", out = "lib:Fwd Y", exName = pf$exposure_label, outName = pf$outcome_label, folder = r$pair_folder, methods = as.list(meth), ci = 0.95, pthr = 1e-4, simulated = FALSE, ledger = pf$ledger)))
  paste(report_text(lapply(ui_state_get(h$con, "pairs"), function(p) pair_context(h, p)), nm)$limitations, collapse = " ") }
mk42 <- function(set, n, elig, qp, ip, agr, er) data.frame(set = set, label = set, n_removed = n, eligible = elig, q_p = qp, int_p = ip, presso_p = NA_real_, agreement = agr, excess_reduction = er, stringsAsFactors = FALSE)
pr45 <- function(ex, out, r, w) list(ex = ex, out = out, rev = w, exName = if (startsWith(ex, "exp")) DEMO_EXPOSURES$name[DEMO_EXPOSURES$id == ex] else DEMO_OUTCOMES$name[DEMO_OUTCOMES$id == ex], outName = if (startsWith(out, "exp")) DEMO_EXPOSURES$name[DEMO_EXPOSURES$id == out] else DEMO_OUTCOMES$name[DEMO_OUTCOMES$id == out], folder = r$pair_folder, methods = as.list(m45), ci = 0.95, pthr = 5e-8, simulated = TRUE)
g57 <- function(m, me, q) res57[res57$mediator == m & res57$method == me & res57$quantity == q, ]
w5 <- function(b, nm, role, ind) { f <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(snp = s5, ea = "A", oa = "G", eaf = .3, beta = b, se = se5, p = 2 * pnorm(-abs(b / se5)), n = 100000), f, row.names = FALSE)
  invisible(import_save(f, paste0(nm, ".csv"), ",", c("snp", "ea", "oa", "eaf", "beta", "se", "p", "n"), mpl, fct(nm, role, ind))) }
w51 <- function(b, nm, role, ind, strand) { f <- tempfile(fileext = ".csv"); al <- ifelse(seq_len(n5) %% 4 == 0, "T", "G")
  utils::write.csv(data.frame(snp = s5, ea = "A", oa = al, beta = b, se = se5, p = 2 * pnorm(-abs(b / se5)), n = 100000), f, row.names = FALSE)
  invisible(import_save(f, paste0(nm, ".csv"), ",", c("snp", "ea", "oa", "beta", "se", "p", "n"), mpl[setdiff(names(mpl), "eaf")], utils::modifyList(fct(nm, role, ind), list(frq = "none", strand = strand)))) }
cl51 <- function(snp, p, pop) data.frame(variant_id = snp, status = "index", stringsAsFactors = FALSE)
local({
  # fast methods that finish between two looks are all reported
  d <- file.path(tempfile("live80"), "pair"); dir.create(file.path(d, "02_scripts"), recursive = TRUE); dir.create(file.path(d, "04_tables")); dir.create(file.path(d, "03_console"))
  file.create(file.path(d, "02_scripts", c("00_run_all.R", "01_ivw_mre.R", "02_egger.R", "03_wm.R", "04_mode.R", "05_presso.R"))); said <- list(); live_reset()
  options(mrstudio.say = function(msg, why) said[[length(said) + 1L]] <<- list(msg = msg, why = why))
  live_scripts(d); file.create(file.path(d, "04_tables", paste0(c("ivw_mre", "egger", "wm"), "_estimates.csv"))); live_scripts(d)
  file.create(file.path(d, "04_tables", "mode_estimates.csv")); writeLines("05_presso.R", file.path(d, "03_console", "failed_scripts.txt")); live_scripts(d)
  options(mrstudio.say = NULL); msgs <- vapply(said, `[[`, "", "msg")
  expect("Round 80: every method that finished between two looks is reported (three at once, then the next one and a failed one by name)",
         any(grepl("^Inverse-variance weighted.* finished in .*\\(1 of 5\\)", msgs)) && any(grepl("^Finished: MR-Egger, Weighted median \\(3 of 5\\)", msgs)) && any(grepl("^Weighted mode finished in", msgs)) && any(grepl("MR-PRESSO did not finish: .*\\(5 of 5\\)", msgs)))
  # every engine action that narrates has its own box on the screen, the engine names the action in every message and marks its end
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  grp <- regmatches(js, regexpr("const LIVE_GROUP = \\{[^}]*\\}", js)); keys <- regmatches(grp, gregexpr("[a-z_]+(?=: ')", grp, perl = TRUE))[[1]]
  acts <- c("facts", "mv_prepare", "med_prepare", "bidir_prepare", "run_all", "build_package", "ogw_dl_exposure", "ogw_dl_outcome", "run_sens", "run_outliers", "mediation", "bidir_cml", "instruments", "run_ties", "compare_default", "init", "diagnostics")
  expect("Round 80: each action that narrates (two-sample, multivariable, mediation and bidirectional studies, reruns, outliers, publishing, downloads) has its own box group; messages name their action and every action's end is sent",
         all(acts %in% keys) && grepl('act = getOption("mrstudio.act", "")', app, fixed = TRUE) && grepl('ev("live_end", act = t)', app, fixed = TRUE) && grepl('bg_start(rq$dir, "run_pair", a, act = "run_all")', app, fixed = TRUE) && !grepl("S\\.live\\b", js))
  # the screen's boxes, run in node: a run opens its own box (a new clock) after the Check box closed; news from another action does not land in it
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "global.document = { getElementById: () => null }; global.S = { lives: {}, _pin: {}, _top: {} }; let now = 1000; Date.now = () => now; global.setTimeout = () => 0; global.clearTimeout = () => 0;",
      "eval(cst('LIVE_GROUP') + cst('LIVE_PREP') + cst('mmss') + grab('liveOpen') + grab('liveEnd') + grab('liveAdd') + grab('liveFollow') + grab('liveTick'));",
      "liveOpen('check'); liveAdd('Pair 1 of 2', '', 'facts'); now = 200000; liveEnd('check');",
      "now = 380000; liveAdd('Running 31 method scripts', '', 'run_all'); now = 381000; liveAdd('Instrument review: loading', '', 'instruments');",
      "console.log([S.lives.run.t0, S.lives.run.lines.length, S.lives.check.open, S.lives.check.lines.length, S.lives.review.lines.length].join(' '));"), f)
    o <- strsplit(system2("node", f, stdout = TRUE), " ")[[1]]
    expect("Round 80: on the screen, a run gets its own box and clock (it showed the Check step's clock), the Check box stays closed, and news from another action goes to that action's box",
           identical(o, c("380000", "1", "false", "1", "1")))
  }
  # populations: the GWAS's own (OpenGWAS) in the Check, the ancestry rule and the draft text, not the panel used for clumping
  r <- list(source = list(type = "opengwas", population = "Mixed"), facts = list(ancestry = "EUR")); r2 <- list(source = list(type = "opengwas", population = "European"), facts = list(ancestry = "EUR"))
  expect("Round 80: an OpenGWAS download's population is OpenGWAS's own (Mixed stays Mixed although its instruments were clumped with the EUR panel; European is EUR)",
         identical(.gwas_pop(r), "Mixed") && identical(.gwas_pop(r2), "EUR") && is.null(.gwas_pop(list(source = list(type = "file"), facts = list(ancestry = "EUR")))))
})
local({
  h <- studio_new("R83 background"); DBI::dbDisconnect(h$con)
  old <- options(mrgui.engine_dir = args_dir); on.exit(options(old), add = TRUE)
  job <- bg_start(h$dir, "mediation", list(ci = 0.95), act = "mediation")
  run_now <- length(bg_running(h$dir)) == 1L && identical(studies_overview()[[which(vapply(studies_overview(), `[[`, "", "name") == "R83 background")]]$status, "RUNNING")
  # Round 125: 120 seconds was not enough for this job on the hosted Intel Mac, the slowest machine the suite runs on, and
  # build-114 failed here on code that passed on Windows and on the analyst's own Mac. The loop still ends as soon as it is done.
  for (i in 1:600) { r <- bg_poll(job, 0); if (isTRUE(r$done)) break; Sys.sleep(0.5) }
  ts <- vapply(r$lines, function(l) jsonlite::parse_json(l)$t, "")
  expect("Round 83: an analysis runs as a background job of its study (listed as RUNNING meanwhile); its messages arrive, as the screen would get them, and it ends done",
         run_now && isTRUE(r$done) && isTRUE(r$ok) && all(c("live", "mediation", "live_end") %in% ts) && !length(bg_running(h$dir)) &&
         identical(jsonlite::parse_json(r$lines[ts == "mediation"])$rows, list()))
  # a study opened while its job runs keeps the job's task running; with no job, a task left running by a crash goes back to pending
  h2 <- studio_open("R83 background"); db_upsert_task(h2$con, "t83", "method", "ivw_mre", "1"); DBI::dbExecute(h2$con, "UPDATE tasks SET state = 'running' WHERE task_id = 't83'"); DBI::dbDisconnect(h2$con)
  fake <- file.path(h$dir, ".engine", "jobs", "run_pair_fake"); dir.create(fake, recursive = TRUE); writeLines(jsonlite::toJSON(list(state = "running", pid = Sys.getpid()), auto_unbox = TRUE), file.path(fake, "status.json"))
  h3 <- studio_open("R83 background"); kept <- DBI::dbGetQuery(h3$con, "SELECT state FROM tasks WHERE task_id = 't83'")$state; DBI::dbDisconnect(h3$con)
  unlink(fake, recursive = TRUE); h4 <- studio_open("R83 background"); back <- DBI::dbGetQuery(h4$con, "SELECT state FROM tasks WHERE task_id = 't83'")$state; DBI::dbDisconnect(h4$con)
  gone <- file.path(h$dir, ".engine", "jobs", "x_gone"); dir.create(gone); file.create(file.path(gone, "events.jsonl")); writeLines('{"state":"running","pid":999999}', file.path(gone, "status.json")); g <- bg_poll(gone, 0)
  runner <- paste(readLines(file.path(dirname(args_dir), "..", "contracts", "r", "runner.R"), warn = FALSE), collapse = "\n")
  expect("Round 83: opening a study does not reset the running task of its background job (it still recovers tasks of a crash); a job whose process vanished ends with a message; the database waits for the other process's write",
         identical(kept, "running") && identical(back, "pending") && isTRUE(g$done) && any(grepl("stopped before it finished: its R process ended without a result", g$lines, fixed = TRUE)) &&
         regexpr("sqliteSetBusyHandler", runner) < regexpr("journal_mode=WAL", runner))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); bodies <- paste(vapply(BG_ACTIONS, function(f) paste(deparse(f), collapse = "\n"), ""), collapse = "\n")
  expect("Round 83: the run of every kind of study (one pair at a time), the sensitivity, tie and outlier reanalyses, mediation, bidirectional MR-cML, LD score regression and the publication package run in the background; a run stays with its own study",
         setequal(names(BG_ACTIONS), c("run_pair", "run_sens", "run_outliers", "run_ties", "run_harm", "mediation", "bidir_cml", "build_package", "ldsc", "mv_corr", "validate", "screen_store_move", "genes_lookup", "verify_run", "compare_list", "compare_run", "grid_options", "grid_run", "reviewer_check", "prior_check", "pop_closest", "screen_run", "scale_convert", "diag_ping", "facts", "med_prepare", "mv_prepare", "out_prepare", "bidir_prepare", "outlier_lookup", "ogw_check_exposure", "ogw_check_outcome", "ogw_dl_exposure", "ogw_dl_outcome", "fullgwas_plan", "ogw_catalogue_update", "pair_figs")) &&
         all(vapply(c("mediation", "bidir_cml"), function(k) grepl(sprintf('%s = bg_go("%s", a)', k, k), app, fixed = TRUE), TRUE)) &&
         all(vapply(c("run_sens", "run_outliers", "run_ties", "run_harm"), function(k) grepl(sprintf('%s = set_go("%s", a)', k, k), app, fixed = TRUE), TRUE)) && grepl("if (!length(on) && !nzchar(mc)) return(bg_go(t, a))", app, fixed = TRUE) &&
         grepl("build_package = pkg_go(a)", app, fixed = TRUE) && grepl('bg_go("build_package", a) }', app, fixed = TRUE) &&
         grepl('if (identical(t, "ldsc")) return(bg_go("ldsc", a))', app, fixed = TRUE) && grepl('bg_start(rq$dir, "run_pair", a, act = "run_all")', app, fixed = TRUE) &&
         grepl("rq$dir <- rv$h$dir", app, fixed = TRUE) && grepl("A run is already going on in", app, fixed = TRUE) && !grepl("rv$h", bodies, fixed = TRUE) && !grepl("(?<![a-z_])run_one\\(", app, perl = TRUE))
  cz <- paste(readLines(file.path(args_dir, "cause_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 83: CAUSE's memory estimate covers the measured peak (7.35 GB for 8.5 million variants in the shipped runtime), and its script says it needs loo 2.8.0 before it starts (newer loo stops it at the very end)",
         CAUSE_MEMORY_GB(8479693) >= 7.35 && CAUSE_MEMORY_GB(8479693) < 8.5 && grepl("CAUSE needs loo 2.8.0", cz, fixed = TRUE))
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\\r?\\n/) + 1); };",
      "global.S = { lives: {} }; let sent = [], drawn = 0; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => { if (!S._quiet) drawn++; }; global.liveTick = () => 0;",   # Round 90: a restored study restarts its live box
      "global.send = (t, p) => { if (S._quiet) { (S._deferred = S._deferred || []).push([t, p]); return; } sent.push(t); };",
      "global.handle = (m) => { if (m.t === 'pair_done') { S.run.done++; S.payloads[m.folder] = 1; } if (m.t === 'run_queue_done') { S.run.state = 'done'; send('mediation'); } render(); };",
      "const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2); };",
      "eval(cst('PARAM_DEFAULTS') + cst('EXPORT_DEF') + arr('STUDY_KEYS') + arr('PAIR_CACHES') + grab('prepReset') + grab('studySnap') + grab('studyLoad') + grab('studyBusy') + grab('studyPark') + grab('inStudy') + grab('route') + grab('geneMap') + grab('pairsByFolder') + grab('setsTake') + grab('selSig') + grab('applyStudy')); global.scrNorm = (x) => x;",
      "applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: {} }); S.run = { state: 'running', done: 0, total: 2 }; S.ldsc = { P01: { rows: ['A'] } };",
      "applyStudy({ name: 'B', dir: '/b', pairs: [], payloads: {} }); const freshB = S.name === 'B' && !S.run && !Object.keys(S.ldsc).length;",
      "drawn = 0; route({ t: 'pair_done', _study: 'A', folder: 'P01' }); route({ t: 'run_queue_done', _study: 'A' }); const quietB = S.name === 'B' && !S.payloads.P01 && sent.length === 0;",
      "route({ t: 'pair_done', _study: 'Z', folder: 'P09' });",
      "const back = applyStudy({ name: 'A', dir: '/a', pairs: [], payloads: { P02: 2 } });",
      "console.log([freshB, quietB, !!S.notice && /\"A\": the run finished/.test(S.notice.msg), back === true && S.run.done === 1 && S.run.state === 'done' && S.payloads.P01 === 1 && S.payloads.P02 === 2 && S.ldsc.P01.rows[0] === 'A', sent.join(','), Object.keys(S.parked).length].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    expect("Round 83: on the screen, a running study is set aside when another is opened (the other starts clean, without the first's results), its news is filed into it without drawing, and opening it again shows it as it is, its requests sent then",
           identical(o, "true true true true mediation 0"))
  }
  if (nzchar(Sys.which("node"))) {
    f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
    writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
      "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
      "global.S = {}; let sent = 0; global.send = () => { sent++; }; global.STEPS = []; global.liveEndAll = () => 0; global.window = { scrollTo: () => 0 }; global.render = () => 0; global.outUnprepared = () => [];",   # Round 88: go() prepares two-sample outcomes
      "global.selTake = (x) => [x, '']; global.selKeep = () => {}; eval(grab('openStudy') + grab('go'));",
      "openStudy('A', 'auto'); openStudy('A', 'auto'); const once = sent === 1;",
      "const ok1 = !!S._opening && S._opening.nav === (S._nav || 0);",
      "go('outliers'); const late = !(S._opening && S._opening.nav === (S._nav || 0));",
      "console.log([once, ok1, late, S.screen].join(' '));"), f)
    o <- paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = " ")
    st <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
    expect("Round 83: a study opens once however often it is clicked, and an answer that arrives after the analyst moved on (clicks queued while the engine was busy) no longer jumps back to Results",
           identical(o, "true true true outliers") && grepl("if (!w || w.name !== m.name || w.nav !== (S._nav || 0)) break;", st, fixed = TRUE))
  }
})
local({
  h <- studio_new("R84 fast open"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger", "wm"), idx = 1L, params = list(ci_level = 0.95))
  fo <- r$pair_folder; pd <- file.path(h$dir, "03_pairs", fo)
  b0 <- .pair_payload_build(h$dir, fo); p1 <- pair_payload(h$dir, fo)
  t0 <- Sys.time(); p2 <- pair_payload(h$dir, fo); fast <- as.numeric(Sys.time() - t0, units = "secs") < 0.05
  ef <- file.path(pd, "04_tables", "wm_estimates.csv"); keep <- readLines(ef); e <- utils::read.csv(ef); e$estimate[1] <- 123.25; Sys.sleep(1.1); utils::write.csv(e, ef, row.names = FALSE)
  p3 <- pair_payload(h$dir, fo); writeLines(keep, ef); Sys.sleep(1.1); Sys.setFileTime(ef, Sys.time()); p4 <- pair_payload(h$dir, fo)
  wm3 <- Filter(function(x) identical(x$method, "wm"), p3$estimates)[[1]]$estimate
  expect("Round 84: a pair's results are built once and kept while its files stay the same; a changed file builds them again; they equal a fresh build",
         identical(p1, b0) && identical(p2, b0) && fast && identical(wm3, 123.25) && identical(p4, b0))
  expect("Round 84: the results' JSON is made once and is what Shiny would send for them",
         identical(as.character(pair_payload_json(h$dir, fo)), as.character(shiny:::toJSON(b0))) && identical(pair_payload_json(h$dir, fo), pair_payload_json(h$dir, fo)))
  sc <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"); i <- regexpr("pair_settings <- function", sc, fixed = TRUE)
  ps <- substr(sc, i, i + regexpr("\n}\n", substr(sc, i, nchar(sc)), fixed = TRUE))
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  lh <- paste(readLines(file.path(args_dir, "lhcmr_core.R"), warn = FALSE), collapse = "\n"); ld <- paste(readLines(file.path(args_dir, "ldsc_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 84: settings read each script once; opening a study sends the kept JSON; the LHC-MR and LDSC status checks see whether a package is installed without loading it",
         lengths(regmatches(ps, gregexpr("readLines(", ps, fixed = TRUE))) == 1L && grepl("lns <- readLines(f, warn = FALSE)", ps, fixed = TRUE) &&
         grepl("pair_payload_json(h$dir, p$folder)", app, fixed = TRUE) && grepl("pair_payload_json(h$dir, sn$folder)", app, fixed = TRUE) &&
         grepl('package = nzchar(system.file(package = "lhcMR"))', lh, fixed = TRUE) && grepl('genomicsem = nzchar(system.file(package = "GenomicSEM"))', ld, fixed = TRUE) &&
         identical(pair_settings(h$dir, fo)$ci_level, 0.95))
  # the recipe of a dataset is read without its table (LHC-MR's options read a complete GWAS of millions of rows to know its variant count)
  lib <- library_list(); nm <- if (length(lib)) lib[[1]]$trait else NULL
  srcs <- paste(vapply(c("lhcmr_core.R", "app.R", "mv_core.R", "report_core.R"), function(f) paste(readLines(file.path(args_dir, f), warn = FALSE), collapse = "\n"), ""), collapse = "\n")
  expect("Round 84: a dataset's recipe is read without its table wherever only the recipe is needed (LHC-MR options took 10 to 14 s for a complete GWAS)",
         !is.null(nm) && identical(library_recipe(nm), library_dataset(nm)$recipe) && grepl("is not in the Data library any more", err_of(library_recipe("no such dataset"))) &&
         !grepl("library_dataset\\([^)]*\\)\\$recipe", srcs))
})
local({
  res <- data.frame(mediator = c("(none)", "M", "M", "M", "M"), method = c("univariable", "MVMR", "product", "difference", "two-step"), quantity = c("total", "direct", "indirect", "indirect", "exposure on mediator"),
                    estimate = c(0.4, 0.3, 0.05, 0.1, -0.2), ci_lower = c(0.3, 0.2, 0.02, -0.1, -0.3), ci_upper = c(0.5, 0.4, 0.08, 0.3, -0.1), scale = c("log_or", "log_or", "log_or", "log_or", "beta"), stringsAsFactors = FALSE)
  d <- mediation_forest_df(res)
  expect("Round 98: the mediation figure shows the total, direct and both indirect effects on the outcome scale, not the effect on the mediator",
         identical(d$label, c("Total effect", "M: direct", "M: indirect (product)", "M: indirect (difference)")) && identical(d$unit[1], "odds ratio (log scale)") && isTRUE(d$ratio[1]) && isTRUE(all.equal(d$estimate[1], exp(0.4))))   # Round 118 (I-108): OR on a log scale
  g <- function(id, ex, jwt, px, rsq, maf, name, offline, root) list(trait = name)
  r1 <- ogw_ensure_outcome(list(id = "ieu-a-7", trait = "Coronary heart disease"), "CHD", "Body mass index (ieu-a-2) live clump", list(), NULL, FALSE, root, g)
  r2 <- ogw_ensure_outcome(list(id = "ieu-a-7", trait = "Coronary heart disease"), "CHD", "BMI", list(), NULL, FALSE, root, g)
  expect("Round 98: an outcome looked up for a long exposure name is named with the dataset tags, not cut mid-word",
         identical(r1$name, "Coronary heart disease (ieu-a-7) for ieu-a-2 live clump") && identical(r2$name, "Coronary heart disease for BMI"))
  hf <- studio_new("Round 98 folders"); dir.create(file.path(hf$dir, "archive")); DBI::dbDisconnect(hf$con); hf2 <- studio_open("Round 98 folders")
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 98: a new study has no empty optional folders, opening a study removes one left empty, and a mediation step cites the dataset it used as outcome",
         !dir.exists(file.path(hf$dir, "02_datasets")) && !dir.exists(file.path(hf$dir, "archive")) && dir.exists(file.path(hf$dir, "03_pairs")) &&
         grepl("srcname(if (identical(p$med$role, \"xm\") && !is.null(p$med$m_out)) p$med$m_out else p$out", rc, fixed = TRUE))
  expect("Round 98: the activity box lists the newest entry first and mediation Results tabs say Pair, not Outcome",
         grepl("r.log.slice().reverse()", js, fixed = TRUE) && grepl("S.pairs.some((q) => !q.mv) ? 'Pair ' : 'Outcome '", js, fixed = TRUE))
  try(DBI::dbDisconnect(hf2$con), silent = TRUE)
})
local({   # Round 101: a full run keeps only the pairs of the current design (test E: a replaced outcome stayed in the package)
  h101 <- studio_new("Round 101 prune"); on.exit(DBI::dbDisconnect(h101$con), add = TRUE)
  ui_state_set(h101$con, "pairs", list(list(ex = "lib:BMI", out = "lib:T2D", folder = "P01_old"), list(ex = "lib:BMI", out = "lib:T2D v2", folder = "P02_new"),
                                       list(ex = list("lib:A", "lib:B"), out = "lib:C", mv = TRUE, folder = "P03_mv"), list(ex = "lib:T2D v2", out = "lib:BMI", rev = TRUE, folder = "P04_rev")))
  prune_pairs(h101$con, list(list(i = 0, ex = "lib:BMI", out = "lib:T2D v2", rev = FALSE), list(i = 1, ex = c("lib:A", "lib:B"), out = "lib:C", rev = FALSE), list(i = 2, ex = "lib:T2D v2", out = "lib:BMI", rev = TRUE)))
  kept <- vapply(ui_state_get(h101$con, "pairs"), `[[`, "", "folder")
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 101: a full run drops pairs left out of the design and keeps multivariable and reverse pairs",
         identical(kept, c("P02_new", "P03_mv", "P04_rev")) && grepl("if (identical(length(a$pairs), rq$total)) tryCatch(prune_pairs(rv$h$con, a$pairs)", ap, fixed = TRUE))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 108: the forest plot number column fits a full line with a P value, the card wraps below the scatter plot before it is squeezed, and a very narrow window scrolls instead of hiding numbers",
    grepl("const W = Math.max(480, ", js, fixed = TRUE) && grepl("flex:none;width:' + W + 'px;white-space:nowrap;text-align:right", js, fixed = TRUE) && grepl("margin:6px ' + (W + 12) + 'px 0 132px", js, fixed = TRUE) &&   # Round 116 (I-6): 50 px wider; Round 119 (I-329, I-335): 100 more for SE and n
    grepl("<div style=\"overflow-x:auto\"><div style=\"min-width:' + (W + 284) + 'px\">' + body + ax", js, fixed = TRUE) &&
    grepl("<section style=\"flex:1 1 820px;min-width:0", js, fixed = TRUE) && !grepl("width:236px", js, fixed = TRUE))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 108: the pairs of a run are kept with the study when the run starts and come back when the study is reopened before they all finished",
    grepl('if (length(a$design)) tryCatch(ui_state_set(rv$h$con, "design", a$design)', ap, fixed = TRUE) && grepl('design = ui_state_get(h$con, "design") %||% list()', ap, fixed = TRUE) &&
    grepl("design: S.pairs.map((p) => ({ ex: p.ex, out: p.out", js, fixed = TRUE) && grepl("(m.design || []).filter((d) => !(m.pairs || []).some((p) => same(p, d)))", js, fixed = TRUE))
  h <- studio_new("Round 108 design")
  ui_state_set(h$con, "design", list(list(ex = "lib:LDL", out = "lib:CHD", rev = FALSE), list(ex = "lib:BMI", out = "lib:CHD", rev = FALSE)))
  expect("Round 108: the outcome download says it can be paired with other OpenGWAS exposures, as Check looks it up again for them",
    grepl("You can still pair this outcome with any other OpenGWAS exposure in a study: before Check, MR Studio looks it up again", js, fixed = TRUE) && !grepl("can only be paired with that exposure", js, fixed = TRUE))
  d <- ui_state_get(h$con, "design")
  expect("Round 108: a saved design reads back with every pair", length(d) == 2L && identical(d[[2]]$ex, "lib:BMI") && identical(d[[2]]$out, "lib:CHD"))
  DBI::dbDisconnect(h$con)
})
expect("Round 109: GSMR is registered, needs the LD matrix, and is left out with the reason when the LD matrix cannot be built", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); sc <- paste(readLines(file.path(args_dir, "..", "..", "contracts", "r", "script.R"), warn = FALSE), collapse = "\n")
  h <- studio_new("Round 109 GSMR"); p <- pair_input("expA", "outA"); r <- tryCatch(studio_run(h, p$exposure_label, p$outcome_label, p$input, c("ivw_mre", "gsmr"), idx = 1L), error = function(e) e)
  !is.null(param_adapters()$gsmr) && identical(METHOD_REFS$gsmr, "zhu2018") && grepl("id: 'gsmr'", js, fixed = TRUE) && grepl("spec$ld_file <- sprintf(\"ld_matrix_%s.csv\", a$id)", sc, fixed = TRUE) &&
    !inherits(r, "error") && grepl("^left out,", r$left_out[["gsmr"]]) })
local({
  old <- Sys.getenv("MRGUI_CONFIG_DIR", NA); Sys.setenv(MRGUI_CONFIG_DIR = tempfile("cfg115")); on.exit(if (is.na(old)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = old), add = TRUE)
  r <- file.path(tempfile("st115-"), "MR Studio"); dir.create(r, recursive = TRUE)
  trashed <- character(); assign("move_to_trash", function(path) { trashed <<- c(trashed, basename(path)); unlink(path, recursive = TRUE); invisible(TRUE) }, envir = globalenv())
  on.exit(rm("move_to_trash", envir = globalenv()), add = TRUE)
  for (n in c("Alpha", "Beta")) { h <- studio_new(n, root = r); DBI::dbDisconnect(h$con) }
  pj <- project_create("Thesis", root = r)
  h <- studio_new("Gamma", root = r, project = "Thesis"); DBI::dbDisconnect(h$con)
  expect("R115 projects: a project is a marked folder and its studies are listed as Project/Study",
    identical(pj, "Thesis") && identical(projects_list(r), "Thesis") && setequal(studies_list(r), c("Alpha", "Beta", "Thesis/Gamma")) && file.exists(file.path(r, "Thesis", PROJECT_MARK)))
  ov <- studies_overview(r); g <- Find(function(x) identical(x$name, "Thesis/Gamma"), ov)
  expect("R115 overview: each study has its project, title, creation time and facts",
    identical(g$project, "Thesis") && identical(g$title, "Gamma") && is.numeric(g$created) && abs(g$created - as.numeric(Sys.time())) < 120 && identical(g$facts$kind, "basic") && file.exists(file.path(r, "Thesis", "Gamma", ".engine", "created.txt")))
  expect("R115 names: paths outside the studies folder are refused",
    !is.na(err_of(study_dir_of("../x", r))) && !is.na(err_of(study_dir_of("A/B/C", r))) && !is.na(err_of(study_dir_of("Nope/Alpha", r))) && !is.na(err_of(rm_path("library", "../x", r))) && !is.na(err_of(project_create("Data library", root = r))))
  nid <- study_move("Alpha", "Thesis", root = r)
  expect("R115 move: a study moves into a project and back, and a name clash is refused",
    identical(nid, "Thesis/Alpha") && dir.exists(file.path(r, "Thesis", "Alpha")) && identical(study_move("Thesis/Alpha", "", root = r), "Alpha") &&
      { h <- studio_new("Beta", root = r, project = "Thesis"); DBI::dbDisconnect(h$con); !is.na(err_of(study_move("Beta", "Thesis", root = r))) })
  expect("R115 project delete: refused while it holds studies, done when empty",
    !is.na(err_of(project_delete("Thesis", root = r))) && { pe <- project_create("Empty", root = r); project_delete(pe, root = r); !("Empty" %in% projects_list(r)) && "Empty" %in% trashed })
  tok <- remove_start("studies", c("Alpha", "Thesis/Gamma"), delete = TRUE, root = r)
  hid <- studies_list(r, hidden = TRUE); vis <- studies_list(r)
  expect("R115 remove: the studies leave the list at once (not counted as kept while they wait for the Trash); Undo brings them back and nothing is moved",
    !length(hid) && identical(hidden_counts(r)$studies, 0L) && setequal(hidden_read("studies", r), c("Alpha", "Thesis/Gamma")) && !("Alpha" %in% vis) && !("Thesis/Gamma" %in% vis) && isTRUE(remove_undo(tok)) && "Alpha" %in% studies_list(r) && !length(trashed[trashed != "Empty"]) && is.null(remove_commit(tok)))
  tok <- remove_start("studies", c("Alpha", "Thesis/Gamma"), delete = TRUE, root = r); res <- remove_commit(tok)
  expect("R115 remove: after the wait the folders go to the Trash and the hidden list is cleared",
    setequal(unlist(res$done), c("Alpha", "Thesis/Gamma")) && !dir.exists(file.path(r, "Alpha")) && !dir.exists(file.path(r, "Thesis", "Gamma")) && !length(hidden_read("studies", r)) && !isTRUE(remove_undo(tok)))
  tok <- remove_start("studies", "Beta", delete = FALSE, root = r); res <- remove_commit(tok)
  expect("R115 remove from MR Studio only: the folder stays and the study can be brought back",
    dir.exists(file.path(r, "Beta")) && identical(studies_list(r, hidden = TRUE), "Beta") && identical(hidden_counts(r)$studies, 1L) && { hidden_drop("studies", "Beta", r); "Beta" %in% studies_list(r) })
  ld <- file.path(library_dir(r), "LDL"); dir.create(ld, recursive = TRUE); writeLines('{"trait":"LDL","role":"exposure"}', file.path(ld, "recipe.json"))
  pv <- remove_preview("library", "LDL", root = r); tok <- remove_start("library", "LDL", root = r)
  expect("R115 library: a dataset is previewed with its size, hidden from the list, and listed again after Undo",
    identical(pv[[1]]$name, "LDL") && pv[[1]]$files == 1L && !length(library_list(r)) && length(library_list(r, hidden = TRUE)) == 1L && length(library_list(r, hidden = NA)) == 1L && isTRUE(remove_undo(tok)) && length(library_list(r)) == 1L)
  expect("R115 trash: move_to_trash in studio_core uses the Trash, the Recycle Bin or gio, and never unlink",
    { L <- readLines(file.path(args_dir, "studio_core.R"), warn = FALSE); i <- grep("^move_to_trash <- function", L); j <- i + which(L[(i + 1):length(L)] == "}")[1]; b <- paste(L[i:j], collapse = "\n"); grepl("SendToRecycleBin", b, fixed = TRUE) && grepl("/usr/bin/trash", b, fixed = TRUE) && grepl("gio", b, fixed = TRUE) && !grepl("unlink", b, fixed = TRUE) })
})
expect("R115 wiring: the engine actions, the hidden list in library_list, the Windows drag and drop switch, and the Undo bar", {
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); ms <- paste(readLines(file.path(args_dir, "..", "shell", "src", "main.rs"), warn = FALSE), collapse = "\n")
  css <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE), collapse = "\n")
  all(vapply(c("remove_preview = ", "remove_items = ", "remove_undo = { ok <- remove_undo(a$token);", "hidden_list = ", "unhide_items = ", "project_new = ", "project_rename = ", "project_delete = ", "study_move = ", "remove_commit_all()", "RM_UNDO_S + 0.5", "name <- study_id(h$dir)", "studio_new(nm, project = pj)"), function(x) grepl(x, ap, fixed = TRUE), logical(1))) &&
    grepl(".disable_drag_drop_handler()", ms, fixed = TRUE) && grepl("@keyframes mrsToast", css, fixed = TRUE) && grepl(".drop-on{", css, fixed = TRUE) })
r118_node <- function(code) {   # runs a node snippet with grab()/block() over studio.js; returns its stdout lines
  if (!nzchar(Sys.which("node"))) return(NULL)
  f <- tempfile(fileext = ".js"); on.exit(unlink(f))
  writeLines(c(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) throw new Error('no function ' + n); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const block = (p, q) => { const i = src.indexOf(p); return src.slice(i, src.indexOf(q, i)).replace(/^const /gm, 'var '); };
eval(block('const STEIGER_WHERE = ', '\n'));
var esc = (x) => String(x == null ? '' : x).replace(/&/g, '&amp;').replace(/</g, '&lt;'); const isLib = (id) => String(id).indexOf('lib:') === 0;
if (src.indexOf('function whyGrey(') > 0) eval(grab('whyGrey'));)---", code), f)
  system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE)
}
expect("Round 118 (I-106): the multivariable overlap question starts from the Check step answer for the same two GWAS; a different answer needs a note; the conflict is in the limitations and in the README checks", {
  h <- studio_new("R118 overlap"); overlap_set(h, "lib:Men", "lib:BMI", "some")
  pri <- mv_overlap_priors(h, list(c("lib:BMI", "lib:Men"))); e1 <- err_of(mv_overlap_set(h, "lib:Men", "lib:BMI", "none"))
  mv_overlap_set(h, "lib:Men", "lib:BMI", "none", note = "test note"); oc <- overlap_conflicts(h)
  pc <- package_self_check(list(limitations = character(), legends = character(), availability = character(), overlap_conflicts = oc))
  identical(pri[[.mvo_key("lib:Men", "lib:BMI")]], "some") && grepl("differs from your answer on the Check step", e1, fixed = TRUE) && length(oc) == 1L && grepl("disagree", oc) && grepl("test note", oc, fixed = TRUE) &&
    identical(pc, oc) && grepl("case 'mvo_conf_ok':", js118, fixed = TRUE) && grepl("ANSWERS DISAGREE", js118, fixed = TRUE) })
mk_rec119 <- function(nm, src, facts, extra = list()) { d <- file.path(library_dir(), nm); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(c(list(trait = nm, facts = facts, source = src), extra), auto_unbox = TRUE, null = "null"), file.path(d, "recipe.json")) }
cxm <- function(i, pv) { e <- ce119; e$p <- pv; list(p = list(exName = paste0("X", i), outName = "Y"), ce = e) }
asc118 <- function(rs, tr, efo, p, ea) list(list(query_snp = rs, trait = tr, efo = tr, efo_id = efo, study = "GCST1", pmid = "123", author = "A", ea = ea, beta = 0.1, se = NA, p = p, dataset_id = "GCST1", gene = "G", catalogue = "GWAS", source = "GWAS Catalog"))
fk130 <- function(ids) stats::setNames(lapply(ids, function(i) { j <- as.integer(sub("rs", "", i)); list(freqs = list(FIN = list(A = p1[j] + .02), GBR = list(A = p1[j]), YRI = list(A = 1 - p1[j]))) }), ids)
fz <- function(q) ogw_fuzzy(cat132, q)
inside <- function(f) all(vapply(f$items, function(z) all(z$x >= 0 & z$x <= f$w) && all(z$y >= 0 & z$y <= f$h) && (z$t != "rect" || (z$x + z$w <= f$w && z$y + z$h <= f$h)), TRUE))
mk139 <- function(nweak = 0L, k = 30L, qp = 0.3, ip = 0.5, ig = 0.95, st = TRUE, est = c(ivw_mre = 0.2, egger = 0.15, wm = 0.18), outl = list(), prox = list(), pal = list(), ov = "no", methods = c("ivw_mre", "egger", "wm", "steiger"), sim = TRUE) {
  e <- data.frame(method = c(names(est), "egger"), estimand = c(rep("causal_effect", length(est)), "pleiotropy_intercept"), estimate = c(unname(est), 0.01), se = 0.05, p = c(rep(0.01, length(est)), ip), stringsAsFactors = FALSE)
  list(p = list(exName = "BMI (ieu-a-2)", outName = "CHD (ieu-a-7)"), kept = data.frame(bx = rep(0.1, k), sx = 0.01), est = e, mean_f = 40, min_f = if (nweak) 6 else 12, n_weak = nweak, methods = methods,
       pay = list(diagnostics = list(list(method = "ivw_mre", name = "cochran_q", value = 50, p = qp), list(method = "steiger", name = "steiger_direction", value = as.numeric(st), p = 1e-5), list(method = "steiger", name = "steiger_r2_exposure", value = 0.05), list(method = "steiger", name = "steiger_r2_outcome", value = 0.001))),
       outl = outl, ledger = list(proxies = prox, pal_table = pal), overlap = list(answer = ov), .ig = ig, simulated = sim) }
st139 <- function(d, chk) d$status[d$check == chk][1]
local({ ex <- function(d, ok) expect(d, tryCatch(ok, error = function(e) FALSE)); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  mv <- c("facts", "med_prepare", "mv_prepare", "out_prepare", "bidir_prepare", "outlier_lookup", "ogw_check_exposure", "ogw_check_outcome", "ogw_dl_exposure", "ogw_dl_outcome", "fullgwas_plan", "ogw_catalogue_update")
  ex("Round 119 I-388: every long OpenGWAS or checking task is a background job, so the engine stays free while it works",
    all(vapply(mv, function(t) is.function(BG_ACTIONS[[t]]), TRUE)) &&
    all(vapply(setdiff(mv, "facts"), function(t) grepl(sprintf("        %s = bg_(go|free)\\(\"%s\", a\\)", t, t), ap), TRUE)) &&
    grepl("bg_start(rv$h$dir, \"facts\", a, act = \"facts\", vars = .bg_tok_vars())", ap, fixed = TRUE) &&
    all(vapply(setdiff(mv, c("ogw_check_exposure", "ogw_check_outcome", "ogw_dl_exposure", "ogw_dl_outcome", "fullgwas_plan", "ogw_catalogue_update", "pair_figs")), function(t) grepl(sprintf("\"%s\"", t), regmatches(ap, regexpr("BG_TOKEN_JOBS <- c\\([^)]*\\)", ap)), fixed = TRUE), TRUE)))
  # a real background job without a study: its answer and its end reach the screen, the engine is not used
  cfg <- tempfile("cfg-"); dir.create(cfg); old <- Sys.getenv("MRGUI_CONFIG_DIR", unset = NA); Sys.setenv(MRGUI_CONFIG_DIR = cfg)
  on.exit(if (is.na(old)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = old), add = TRUE)
  settings_set("offline", TRUE); jd <- file.path(cfg, "background"); dir.create(jd)
  job <- bg_start(jd, "fullgwas_plan", list(id = "ieu-a-7"), act = "fullgwas_plan", attach = FALSE); at <- 0; got <- character()
  for (k in 1:600) { r <- bg_poll(job, at); got <- c(got, r$lines); at <- r$at; if (isTRUE(r$done)) break; Sys.sleep(0.2) }
  evs <- lapply(got, jsonlite::fromJSON)
  ex("Round 119 I-388: an OpenGWAS task started without a study runs in its own process and sends its answer and its end",
    any(vapply(evs, function(e) identical(e$t, "fullgwas_plan") && identical(e$ok, FALSE) && grepl("ffline", e$msg %||% ""), TRUE)) &&
    any(vapply(evs, function(e) identical(e$t, "live_end") && identical(e$act, "fullgwas_plan"), TRUE)))
  bg <- paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n")
  ex("Round 119 I-389: a failed background task names itself, and the screen ends only the wait of that task (a run carries on)",
    grepl('ev("error", msg = msg_clean(conditionMessage(e)), job_t = x$t %||% ""', bg, fixed = TRUE) && grepl("if (m.job_t && JOB_END[m.job_t]) {", js, fixed = TRUE) &&
    all(vapply(mv, function(t) grepl(paste0("\n  ", t, ": ("), js, fixed = TRUE), TRUE)) && grepl("!(g === 'run' && S.run && S.run.state === 'running')", js, fixed = TRUE))
  o <- r118_node(paste("var S = { study: { name: 'B' }, parked: { A: { run: { state: 'running' } }, C: { run: { state: 'done' } } } };",
    "eval(grab('otherRun')); eval(grab('busyWhy'));", "console.log(otherRun()); console.log(busyWhy());",
    "S.study = { name: 'A' }; console.log('[' + otherRun() + ']'); S.run = { state: 'running' }; console.log(busyWhy());", sep = "\n"))
  ex("Round 119 I-390: a run of another study is found, so Run analysis is greyed out with its reason instead of failing",
    length(o) >= 4 && o[1] == "A" && grepl('"A" is running', o[2]) && o[3] == "[]" && grepl("An analysis is running", o[4]) &&
    grepl("if (otherRun()) { S.notice = { kind: 'err', msg: 'The study", js, fixed = TRUE) && grepl("Another run is in progress</button>", js, fixed = TRUE))
  ex("Round 119 I-391: controls greyed out while something runs say why, next to them and as a tooltip",
    grepl("const BZ = ' disabled data-busy=\"1\"';", js, fixed = TRUE) && grepl("try { markBusy(r); } catch (e) { }", js, fixed = TRUE) &&
    lengths(regmatches(js, gregexpr("? BZ :", js, fixed = TRUE))) >= 14 && !grepl("(S.sensBusy ? 'disabled' : '')", js, fixed = TRUE))
})
expect("Round 119 I-149 wiring: the check runs as a background job without a study (bg_start attach = FALSE), with progress and a stop file in MR Studio's folder; the Home card lists numbers, versions and files and opens only a report inside verification_reports; the engine file is loaded by main.R",
  grepl("bg_start(jd, \"verify_run\", a, act = \"verify_run\", attach = FALSE)", app119, fixed = TRUE) && all(vapply(c("st <- if (attach) normalizePath(study_dir, winslash = \"/\") else \"\"", "act = act, study = st)"), grepl, TRUE, x = paste(readLines(file.path(args_dir, "bg_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE)) &&
  grepl("file.path(settings_dir(), \"verification_reports\", basename(", app119, fixed = TRUE) && grepl("studyGrid(st.slice(0, 8), 'Recent studies') + newerBlock() + verifyBlock() +", js119, fixed = TRUE) && grepl("if (m.purpose === 'verify')", js119, fixed = TRUE) &&
  grepl("source(file.path(args_dir, \"verify_core.R\"))", paste(readLines(file.path(args_dir, "main.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
local({
  h <- studio_new("S119lazy"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  e0 <- as.character(ui_state_screen_light(h$con))
  hits <- data.frame(query_snp = c("rs1", "rs2"), trait = c("A", NA), p = c(1.234567890123e-9, 0.5), related = c(FALSE, TRUE), stringsAsFactors = FALSE)
  st <- list(P01_a = list(res = list(settings = list(query = "instruments"), p_used = 1e-5, variants = list("rs1", "rs2"), hits = hits, annot = data.frame(variant = "rs1")), choices = list(), folder = "P01_a"),
             `check:x|y` = list(res = list(settings = list(), p_used = 0.05, variants = list(), hits = list(), annot = list()), choices = list(), folder = NULL))
  ui_state_set(h$con, "screen", st); full <- ui_state_get(h$con, "screen")
  lt <- jsonlite::fromJSON(as.character(ui_state_screen_light(h$con)), simplifyVector = FALSE); one <- jsonlite::fromJSON(as.character(ui_state_screen_one(h$con, "P01_a")), simplifyVector = FALSE)
  strip <- function(x) { x$res$hits <- NULL; x }
  ok_light <- identical(names(lt), names(full)) && identical(lt$P01_a$res$hits_n, 2L) && identical(lt$`check:x|y`$res$hits_n, 0L) && is.null(lt$P01_a$res[["hits"]]) &&
    identical(within(lt$P01_a, res$hits_n <- NULL), strip(full$P01_a)) && identical(one, full$P01_a) && identical(e0, "[]")
  DBI::dbDisconnect(h$con)
  expect("Round 119 speed: a study opens with its screens without their hits (count only); the screen card loads one screen's hits when shown, exactly as saved",
    ok_light && grepl("screen = tryCatch(ui_state_screen_light(h$con)", ap, fixed = TRUE) && grepl("screen_get = { req(rv$h); ev(\"screen_full\"", ap, fixed = TRUE) && grepl("case 'screen_full':", js, fixed = TRUE) && grepl("send('screen_get', { key: k })", js, fixed = TRUE))
  expect("Round 119 bug fix: the saved screens have their own key in the window (they shared S.screen, the name of the screen shown, so they were lost on every move and a finished screen broke the view)",
    !grepl("(S.screen || {})", js, fixed = TRUE) && !grepl("S.screen = m.screen", js, fixed = TRUE) && grepl("S.scrRes = {}; Object.keys(m.screen || {})", js, fixed = TRUE) && grepl("'scrRes', 'genes', 'popClose', '_deferred'", js, fixed = TRUE))
})
local({
  hits <- data.frame(query_snp = sprintf("rs%d", 1:50), proxy_snp = NA_character_, trait = sprintf("T%d", 1:50 %% 7), category = "Other", catalogue = "GWAS", dataset_id = "d", p = 10^-(5 + (1:50) / 10), beta = 0.01 * 1:50, se = 0.01, n = 1e5, related = FALSE, stringsAsFactors = FALSE)
  st <- list(P01_a = list(res = list(settings = list(query = "instruments"), p_used = 1e-5, variants = as.list(sprintf("rs%d", 1:60)), hits = hits), choices = list(list(name = "keep me", categories = list("Other"), drop = as.list(sprintf("rs%d", 1:50)))), folder = "P01_a"),
             P02_b = list(res = list(settings = list(), p_used = 1e-5, variants = list(), hits = list()), choices = list()))
  txt_old <- as.character(jsonlite::toJSON(st, auto_unbox = TRUE, null = "null", digits = NA))
  mk <- function(nm) { h <- studio_new(nm); DBI::dbExecute(h$con, "INSERT INTO ui_state(key, value_json, updated_at) VALUES ('screen', ?, '2026-12-01T00:00:00Z')", params = list(txt_old)); d <- h$dir; DBI::dbDisconnect(h$con); d }
  d1 <- mk("S119mig"); con <- db_open(file.path(d1, ".engine")); before <- ui_state_get(con, "screen"); lt0 <- screen_state_light(con, "P01_a"); one0 <- jsonlite::fromJSON(as.character(ui_state_screen_one(con, "P01_a")), simplifyVector = FALSE); DBI::dbDisconnect(con)
  h <- studio_open(basename(d1)); ty <- DBI::dbGetQuery(h$con, "SELECT json_type(value_json, '$.P01_a.res.hits') AS t FROM ui_state WHERE key = 'screen'")$t
  after <- ui_state_get(h$con, "screen"); lt1 <- screen_state_light(h$con, "P01_a"); one1 <- jsonlite::fromJSON(as.character(ui_state_screen_one(h$con, "P01_a")), simplifyVector = FALSE)
  ok1 <- identical(ty, "object") && identical(before, after) && identical(lt0, lt1) && identical(one0, one1) && identical(after$P01_a$choices[[1]]$name, "keep me") && length(after$P01_a$choices[[1]]$drop) == 50L &&
    identical(DBI::dbGetQuery(h$con, "SELECT updated_at FROM ui_state WHERE key = 'screen'")$updated_at, "2026-12-01T00:00:00Z") && isFALSE(screen_store_migrate(h$con)); DBI::dbDisconnect(h$con)
  # a failed move leaves the old form untouched, and the study still reads it
  d2 <- mk("S119migfail"); con <- db_open(file.path(d2, ".engine")); DBI::dbExecute(con, "CREATE VIEW screen_hit_cols AS SELECT 1 AS x"); r <- screen_store_migrate(con)
  ok2 <- isFALSE(r) && identical(DBI::dbGetQuery(con, "SELECT value_json FROM ui_state WHERE key = 'screen'")$value_json, txt_old) && identical(ui_state_get(con, "screen"), before) &&
    (!nrow(DBI::dbGetQuery(con, "SELECT * FROM sqlite_master WHERE name = 'screen_hits' AND type = 'table'")) || identical(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM screen_hits")$n, 0L))
  DBI::dbDisconnect(con)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); sc <- paste(deparse(studio_open), collapse = " ")
  expect("Round 119 I-166: opening a study moves screens saved the old way to the tables (hits copied as stored, choices kept, readers unchanged, once); a failed move changes nothing and the study reads the old form",
    ok1 && ok2 && grepl("screen_store_migrate(con)", sc, fixed = TRUE) && grepl("ui_state_get(h$con, \"screen\", attach = FALSE)", ap, fixed = TRUE))
})
local({
  hits <- data.frame(query_snp = sprintf("rs%d", 1:30), trait = "T", category = "Other", catalogue = "GWAS", dataset_id = "d", p = 1e-8, beta = 0.1, se = 0.01, n = 1e5, related = FALSE, stringsAsFactors = FALSE)
  txt <- as.character(jsonlite::toJSON(list(P01 = list(res = list(p_used = 1e-5, hits = hits), choices = list(list(name = "c")))), auto_unbox = TRUE, null = "null", digits = NA))
  mk <- function(nm) { h <- studio_new(nm); DBI::dbExecute(h$con, "INSERT INTO ui_state(key, value_json, updated_at) VALUES ('screen', ?, 'x')", params = list(txt)); d <- basename(h$dir); DBI::dbDisconnect(h$con); d }
  ty <- function(h) DBI::dbGetQuery(h$con, "SELECT json_type(value_json, '$.P01.res.hits') AS t FROM ui_state WHERE key = 'screen'")$t
  old <- SCREEN_MOVE_BG_BYTES; on.exit(assign("SCREEN_MOVE_BG_BYTES", old, envir = globalenv()), add = TRUE)
  assign("SCREEN_MOVE_BG_BYTES", 100, envir = globalenv()); d1 <- mk("S119bgmove"); h <- studio_open(d1, move_screens = "auto")
  big <- isTRUE(h$screen_move) && identical(ty(h), "array") && screen_store_pending(h$con) > 100 && nrow(screen_state_light(h$con, "P01")$res$hits) == 30L
  before <- ui_state_get(h$con, "screen"); mv <- screen_store_migrate(h$con)
  done <- isTRUE(mv) && identical(ty(h), "object") && identical(ui_state_get(h$con, "screen"), before) && identical(screen_store_pending(h$con), 0); DBI::dbDisconnect(h$con)
  assign("SCREEN_MOVE_BG_BYTES", 1e9, envir = globalenv()); d2 <- mk("S119smallmove"); h2 <- studio_open(d2, move_screens = "auto"); small <- isFALSE(h2$screen_move) && identical(ty(h2), "object"); DBI::dbDisconnect(h2$con)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  wired <- grepl('studio_open(a$name, move_screens = "auto")', ap, fixed = TRUE) && grepl('if (isTRUE(h$screen_move)) tryCatch(bg_go("screen_store_move"', ap, fixed = TRUE) && grepl("BG_ACTIONS$screen_store_move <- function(h, a, ev)", ap, fixed = TRUE)
  expect("Round 119 I-166: in the window a large move of saved screens is left to a background job (the study opens at once and reads the old form meanwhile); the job's move gives the same state; a small move is done on opening", big && done && small && wired)
})
local({
  h <- studio_new("S119retry"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); real <- .screen_state_store_tx; n <- 0L
  assign(".screen_state_store_tx", function(con, value, at) { n <<- n + 1L; if (n == 1L) stop("database is locked"); real(con, value, at) }, envir = globalenv())
  r1 <- tryCatch({ ui_state_set(h$con, "screen", list(P01 = list(res = list(hits = list()), choices = list(list(name = "c"))))); TRUE }, error = function(e) FALSE)
  m <- 0L; assign(".screen_state_store_tx", function(con, value, at) { m <<- m + 1L; stop("no such column: x") }, envir = globalenv())
  r2 <- tryCatch({ ui_state_set(h$con, "screen", list()); "no error" }, error = function(e) conditionMessage(e)); assign(".screen_state_store_tx", real, envir = globalenv())
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-166: a screen write that meets the other process's lock is tried again (other errors are not); the background move tries up to 3 times",
    r1 && n == 2L && identical(ui_state_get(h$con, "screen")$P01$choices[[1]]$name, "c") && grepl("no such column", r2) && m == 1L && grepl("for (i in 1:3) { ok <- screen_store_migrate(h$con)", ap, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  # Round 119 (I-256 to I-261): the Instrument review screen (live test of build 80) and the end of every background task's wait
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
const grabC = (n) => { const i = src.indexOf('const ' + n + ' = {'); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 2); };
const out = {}; global.esc = (s) => String(s);
try { eval(src.slice(src.indexOf('const fxDig = '), src.indexOf('\n', src.indexOf('const fx = '))) + '\n' + grab('forestSvg')); const svg = forestSvg([{ label: 'Primary: ambiguous palindromic variants dropped', est: 0.37, lo: 0.24, hi: 0.5, n: 30, primary: true }, { label: 'All palindromic variants kept (action 1)', est: 0.46, lo: 0.15, hi: 0.78, n: 34 }], {});
  out.wrap = svg.indexOf('palindromic va...') < 0 && svg.indexOf('<tspan x="4" dy="12">variants dropped</tspan>') >= 0; } catch (e) { out.wrap = 'missing ' + e.message; }
global.S = { genesBusy: true, popBusy: true, pkgBusy: true, scrBusy: 'k', sensBusy: 'harm', outBusy: true, mvoBusy: 'a|b', mvoMsg: {}, ldsc: { P1: null }, bcml: null };
try { eval(grabC('JOB_END').replace('const JOB_END', 'global.JOB_END') + grab('valDone') + grab('jobBusy')); out.keys = Object.keys(JOB_END).sort();
  ['genes_lookup', 'pop_closest', 'build_package', 'screen_run', 'run_harm', 'run_outliers', 'mv_corr', 'ldsc', 'bidir_cml'].forEach((k) => jobBusy(k, false, 'it stopped'));
  out.ended = !S.genesBusy && !S.popBusy && !S.pkgBusy && !S.scrBusy && !S.sensBusy && !S.outBusy && !S.mvoBusy && S.mvoMsg['a|b'] === 'it stopped' && S.ldsc.P1.msg === 'it stopped' && !S.ldsc.P1.busy && Array.isArray(S.bcml);
} catch (e) { out.keys = 'missing ' + e.message; }
global.METHODS = [{ id: 'presso', built: true }]; global.notChecked = () => true; global.methodState = () => ({ st: 'locked', why: 'The data are not checked yet. Go back to Check first.' });
try { eval(grab('detWhy')); S.detOff = []; out.why = [detWhy({ estimates: [{}] }, 'presso'), detWhy(null, 'presso')]; } catch (e) { out.why = 'missing'; }
console.log(JSON.stringify(out));
)---", f)
  o <- tail(system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE), 1)
  r <- tryCatch(jsonlite::fromJSON(o), error = function(e) list())
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  app <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  acts <- unique(c(regmatches(app, gregexpr('(?<=bg_go\\(")[a-z_]+', app, perl = TRUE))[[1]], regmatches(app, gregexpr("(?<=BG_ACTIONS\\$)[a-z_]+(?= <- function)", app, perl = TRUE))[[1]]))
  expect("Round 119 I-256: the palindromic comparison table has real space between its columns (the numbers ran together)",
    grepl('<table class="mono" style="font-size:11px;border-collapse:separate;border-spacing:14px 3px;', js, fixed = TRUE))
  expect("Round 119 I-257: a long label of the small forest plot wraps onto a second line instead of being cut", isTRUE(r$wrap))
  expect("Round 119 I-258: on Instrument review a detector of a pair that has results is not called locked because the checks are not loaded there; a real lock reads on in lower case",
    is.character(r$why) && length(r$why) == 2L && !grepl("not checked yet", r$why[1]) && identical(r$why[2], "Cannot run for this pair: the data are not checked yet. Go back to Check first."))
  expect("Round 119 I-259: the side column of Instrument review takes the full width when it wraps, and the palindromic card is a full-width section like its neighbours",
    grepl('<aside style="flex:1 1 300px;min-width:0;display:flex;flex-direction:column;gap:16px">', js, fixed = TRUE) &&
      grepl('<section style="box-sizing:border-box;width:100%;padding:20px 24px;border-radius:20px;background:var(--panel);border:1px solid var(--line);display:flex;flex-direction:column;gap:8px"><div style="font-weight:600">Palindromic variants</div>', js, fixed = TRUE))
  expect("Round 119 I-260: the nearest-gene lookup stops waiting when its task fails or after 3 minutes (it said Looking up for ever)",
    isTRUE(r$ended) && grepl("The nearest-gene lookup did not answer within 3 minutes.", js, fixed = TRUE))
  expect("Round 119 I-261: every background task of app.R (bg_go and BG_ACTIONS) has an entry in JOB_END that ends its wait on failure, and jobBusy runs it",
    length(acts) >= 22L && is.character(r$keys) && all(acts %in% r$keys) && grepl("if (!on && JOB_END[jt]) JOB_END[jt](msg);", js, fixed = TRUE))
  e2e <- tryCatch(paste(readLines(file.path(dirname(args_dir), "ci", "check_bundle_e2e.R"), warn = FALSE), collapse = "\n"), error = function(e) "")
  expect("Round 119 I-261: the moved-app test starts one of each kind of task the Results screens use (genes, outliers, a run without variants, grid choices, the run list, the reviewer check, the package)",
    all(vapply(c("genes_lookup", "run_outliers", "run_sens", "grid_options", "compare_list", "reviewer_check", "build_package", "validate", "run_pair"), function(x) grepl(sprintf('bg_start(h$dir, "%s"', x), e2e, fixed = TRUE), TRUE)))
})
local({
  # Round 119 (I-262 to I-267): Notes for the report (live test of build 80, Publish)
  ok <- list(sd = "4,5", un = "kg/m2", pe = "1", sc = "Locke 2015, Table 1", xu = "SD", br = "5", bc = "registry", ot = "OR", oe = "1.5", ci = "CI", ol = "1.3", oh = "1.7", opn = "5", opu = "kg/m2", os = "Smith 2019")
  c0 <- annot_pair_check(ok, unit_x = "")
  bad <- function(ch, ux = "") annot_pair_check(utils::modifyList(ok, ch), unit_x = ux)$errors
  expect("Round 119 I-264: each field is checked with its own message (SD and amount above 0, baseline 0 to 100, ratio above 0, lower < estimate < upper, numbers only, type and source required, a decimal comma read as a point)",
    !length(c0$errors) && identical(c0$rescale$sd, 4.5) && !is.null(bad(list(sd = "0"))$sd) && !is.null(bad(list(pe = "-1"))$pe) && !is.null(bad(list(br = "120"))$br) &&
      !is.null(bad(list(oe = "-0.2"))$oe) && !is.null(bad(list(ol = "1.6"))$ol) && !is.null(bad(list(sd = "abc"))$sd) && grepl("must be a number", bad(list(oe = "1.5x"))$oe) &&
      !is.null(bad(list(ot = ""))$ot) && !is.null(bad(list(os = ""))$os) && !is.null(bad(list(un = ""))$un) && !is.null(bad(list(xu = ""))$xu) && is.null(bad(list(xu = ""), ux = "SD")$xu))
  se <- annot_pair_check(utils::modifyList(ok, list(ci = "SE", ol = "", oh = "", ose = "0.07")))
  expect("Round 119 I-266: with an SE instead of a CI the interval is computed as exp(log(est) +/- 1.96 SE) and marked as computed; it is never filled without an SE",
    !length(se$errors) && abs(se$obs$lo - exp(log(1.5) - stats::qnorm(0.975) * 0.07)) < 1e-12 && grepl("computed from the SE", se$obs$ci_from) &&
      !is.null(annot_pair_check(utils::modifyList(ok, list(ci = "SE", ol = "", oh = "", ose = "")))$errors$ose) && !is.null(annot_pair_check(utils::modifyList(ok, list(ol = "", oh = "")))$errors$ol))
  cv <- obs_convert(list(type = "OR", est = 1.5, lo = 1.3, hi = 1.7, per_n = 5, per_unit = "kg/m2"), list(sd = 4.5, unit = "kg/m2"), TRUE)
  cv2 <- obs_convert(list(type = "OR", est = 1.5, lo = 1.3, hi = 1.7, per_n = 5, per_unit = "kg"), list(sd = 4.5, unit = "kg/m2"), TRUE)
  expect("Round 119 I-265: an observational OR of 1.5 per 5 kg/m2 is 1.44 per SD of 4.5 kg/m2 (OR^(SD/per)); with other units, or no SD, no conversion is made and the reason is given",
    isTRUE(cv$ok) && round(cv$est, 2) == 1.44 && isFALSE(cv2$ok) && grepl("differs", cv2$why) && isFALSE(obs_convert(list(type = "OR", est = 1.5, per_n = 5, per_unit = "kg/m2"), list(), TRUE)$ok))
  cx <- list(p = list(ex = "demo:x", folder = "P01_x", exName = "X", outName = "Y"), ce = data.frame(method = "ivw_mre", estimand = "causal_effect", estimate = 0.1, ci_lower = 0.05, ci_upper = 0.15, scale = "log_or", ci_level = 0.95, stringsAsFactors = FALSE))
  rsd <- rescale_facts(cx, list(rescale = list(P01_x = c0$rescale))); run <- rescale_facts(cx, list(rescale = list(P01_x = utils::modifyList(c0$rescale, list(xunit = "unknown")))))
  expect("Round 119 I-262: for a dataset that records no unit, the analyst's answer per SD applies the rescaling; not known leaves it out and says why",
    !is.null(rsd$rows) && any(grepl("per 1 kg/m2", rsd$rows$rescaling)) && (is.null(run$rows) || !any(grepl("kg/m2 of the exposure", run$rows$rescaling))) && any(grepl("was not applied", run$text)) &&
      length(annot_pair_check(utils::modifyList(ok, list(xu = "unknown")))$warn) == 1L)
  h <- studio_new("R119 notes pair"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  e1 <- tryCatch(annot_set(h, "pair", "P01_x", utils::modifyList(ok, list(os = ""))), error = function(e) e); a1 <- annot_get(h)
  annot_set(h, "pair", "P01_x", ok); a2 <- annot_get(h)
  expect("Round 119 I-263: a pair's notes with one bad field save nothing (the rescaling was kept while the observational estimate was dropped) and say which field; a good set saves both",
    inherits(e1, "annot_fields") && !is.null(e1$fields$os) && !length(a1$rescale) && !length(a1$obs) && identical(a2$rescale$P01_x$sd, 4.5) && identical(a2$obs$P01_x$per_unit, "kg/m2"))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); sc <- paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-263, I-266: the panel sends every field in one save, stays open with a message at each failed field, gives a guidance line per block and an Example that only sets placeholders",
    grepl("send('annot_save', { what: 'pair', key: p.folder, value: v });", js, fixed = TRUE) && grepl("const open = (S.anOpen || {})[f] || Object.keys(FE).length;", js, fixed = TRUE) &&
      grepl("Nothing was saved: ", js, fixed = TRUE) && grepl("cohort table or supplement", js, fixed = TRUE) && grepl("registry or GBD estimate", js, fixed = TRUE) &&
      grepl("same exposure unit", js, fixed = TRUE) && grepl("inp(id + '_' + k, val, ex && eph ? eph : ph, w)", js, fixed = TRUE) && grepl("if the paper gives an SE or a P value instead, choose that", js, fixed = TRUE))
  expect("Round 119 I-267: a dataset the earlier-evidence check skips is named with its reason (an imported file without a GWAS trait name is not called simulated); Instrument review shows the study's data note",
    grepl('"no GWAS trait name recorded; add it on Data to check it"', sc, fixed = TRUE) && !grepl("simulated or without a trait name", js, fixed = TRUE) && grepl("|| S.screen === 'outliers';", js, fixed = TRUE))
})
local({
  # Round 119 (I-268 to I-271): Publish (live test of build 80)
  h0 <- studio_new("R119 plan before"); on.exit(DBI::dbDisconnect(h0$con), add = TRUE)
  pr0 <- protocol_write(h0, list(list(ex = "expA", out = "outB", methods = list("ivw_mre"))))
  h1 <- studio_new("R119 plan after"); on.exit(DBI::dbDisconnect(h1$con), add = TRUE)
  r <- studio_run(h1, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre"), idx = 1L, params = list(ci_level = 0.95))
  pr1 <- protocol_write(h1, list(list(ex = "expA", out = "outB", methods = list("ivw_mre"))))
  md1 <- paste(readLines(file.path(h1$dir, unlist(pr1$files)[1]), warn = FALSE), collapse = "\n"); md0 <- paste(readLines(file.path(h0$dir, unlist(pr0$files)[1]), warn = FALSE), collapse = "\n")
  dt1 <- deviation_text(pr1, NULL); dt0 <- deviation_text(pr0, NULL); sc <- annot_screen(h1)
  expect("Round 119 I-268: a plan written once the study has results is labelled post hoc in its file, the report sentence and on the screen; one written before stays 'before any result'",
    isTRUE(pr1$post_hoc) && !isTRUE(pr0$post_hoc) && grepl("(written after the results, post hoc)", md1, fixed = TRUE) && grepl("not a pre-registered plan", md1, fixed = TRUE) &&
      !grepl("before any result", md1, fixed = TRUE) && grepl("before any result", md0, fixed = TRUE) && grepl("post hoc", dt1, fixed = TRUE) && grepl("before any result", dt0, fixed = TRUE) &&
      isTRUE(sc$has_results) && isTRUE(sc$protocol$post_hoc) &&
      grepl('if (isTRUE(plan$protocol$post_hoc)) "after the results (post hoc; not pre-registered)"', paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  gd <- tryCatch(paste(readLines(file.path(dirname(dirname(args_dir)), "docs", "USER_GUIDE.md"), warn = FALSE), collapse = "\n"), error = function(e) "")
  ei <- regmatches(js, regexpr("const EXPORT_ITEMS = \\[[^;]*;", js)); app_order <- regmatches(ei, gregexpr("(?<=\\[')[a-z]+(?=', ')", ei, perl = TRUE))[[1]]
  gl <- regmatches(gd, gregexpr("(?m)^\\| (Full report|Figures|Supplement workbook|Draft Methods, Results and Limitations|STROBE-MR checklist|Citations|Scripts and data tables|Palindromic-variant comparison|Instrument screen|Reproducibility capsule) \\|", gd, perl = TRUE))[[1]]
  expect("Round 119 I-268 screen: a study with results and no plan says that a plan written now is dated after the results",
    grepl("No plan was saved before this run. A plan written now is dated after the results and is labelled as such in the package.", js, fixed = TRUE))
  expect("Round 119 I-269: the Figures item names the study design diagram (Figure 1) and the items follow the guide's order (Full report first)",
    grepl("'The study design diagram (Figure 1), then forest and scatter plots for every pair", js, fixed = TRUE) && identical(app_order, c("report", "figs", "tables", "text", "strobe", "refs", "scripts", "pal", "screen", "capsule")) &&
      length(gl) == 10L && grepl("Full report", gl[1], fixed = TRUE) && grepl("Scripts and data tables", gl[7], fixed = TRUE))
  expect("Round 119 I-270: Build package is the filled main button and the folder button is secondary",
    grepl("'<button type=\"button\" class=\"cta\" data-a=\"build_package\" ' + (pkWait ? BZ : canBuild ? '' : 'disabled') + ' style=\"height:48px;border-radius:12px;border:0;background:' + (canBuild ? 'var(--accent)'", js, fixed = TRUE) &&
      grepl("'<button type=\"button\" data-a=\"folder\" style=\"' + BTN2 + ';height:40px\">'", js, fixed = TRUE) && !grepl("cta(S.lab ? 'Download the study (.tar.gz)' : 'Show study folder', 'folder')", js, fixed = TRUE))
  expect("Round 119 I-271: the plan, notes, deviation and preset buttons use the standard button and chip styles (no browser default)",
    all(vapply(c("data-a=\"an_prot\" ' + (S.pairs.length ? '' : 'disabled') + ' style=\"' + BTN2", "data-a=\"an_save\" data-v=\"' + k + '\" style=\"' + BTN2", "data-a=\"an_dev\" data-v=\"' + i + '\" style=\"' + BTN2",
      "data-a=\"jp_new\" style=\"' + CHIP", "data-a=\"jp_edit\" data-v=\"' + esc(jp.name) + '\" style=\"' + BTN2"), function(x) grepl(x, js, fixed = TRUE), TRUE)))
})
local({
  # Round 119 (I-273 to I-275): Home cards and the complete-GWAS card (live test of build 80)
  rt <- file.path(tempfile("r273-"), "MR Studio"); dir.create(rt, recursive = TRUE)
  mk <- function(name, folders, sens = character(), planned = length(folders), job = FALSE) {
    h <- studio_new(name, root = rt); on.exit(DBI::dbDisconnect(h$con))
    for (f in folders) { d <- file.path(h$dir, "03_pairs", f, "04_tables"); dir.create(d, recursive = TRUE); writeLines("method,estimate", file.path(d, "ivw_estimates.csv")) }
    ui_state_set(h$con, "pairs", lapply(seq_len(planned), function(i) list(ex = paste0("lib:X", i), out = "lib:Y", exName = paste0("X", i), outName = "Y")))
    ui_state_set(h$con, "sens", lapply(sens, function(s) list(folder = s)))
    if (job) { j <- file.path(h$dir, ".engine", "jobs", "screen_run_20261215-102501_9036"); dir.create(j, recursive = TRUE); file.create(file.path(j, "job.log"))
      writeLines(sprintf('{"state":"running","t":"screen_run","started":"%s"}', format(Sys.time() - 600, "%Y-%m-%d %H:%M:%S")), file.path(j, "status.json")) }
  }
  mk("Three pairs", c("P01_a__to__y", "P02_b__to__y", "P03_c__to__y"))
  mk("One pair two sets", c("P01_a__to__y", "P02_a-without-1__to__y", "P03_a-without-2__to__y"), sens = c("P02_a-without-1__to__y", "P03_a-without-2__to__y"), planned = 1L)
  mk("Set up only", character(), planned = 1L, job = TRUE)
  ov <- studies_overview(rt); g <- function(n) ov[[which(vapply(ov, function(s) s$name, "") == n)]]
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-273: a study with three pairs shows three; one pair with two runs without chosen variants shows 1 pair and 2 sensitivity sets (build 80 said 3 pairs), and more than one run pair offers Benjamini-Hochberg",
    g("Three pairs")$pairs == 3L && g("Three pairs")$sens == 0L && g("One pair two sets")$pairs == 1L && g("One pair two sets")$sens == 2L &&
      grepl("(S.pairs.filter((p) => p.folder).length > 1 ? '<label style=\"display:flex;gap:8px;align-items:center;margin-top:10px\"><input type=\"checkbox\" id=\"an_bh\"", js, fixed = TRUE))
  expect("Round 119 I-274: a study whose job died before starting is not RUNNING, and its card says the pair is set up but not run (build 80: RUNNING, 0 pairs)",
    identical(g("Set up only")$status, "DRAFT") && g("Set up only")$pairs == 0L && g("Set up only")$planned == 1L &&
      grepl("(!s.pairs && s.planned ? s.planned + ' pair' + (s.planned === 1 ? '' : 's') + ' set up, not run yet'", js, fixed = TRUE))
  nj <- tempfile(fileext = ".js"); writeLines(c(
    "const src = require('fs').readFileSync(process.argv[2], 'utf8');",
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const i0 = src.indexOf('const BTN2 = '); eval(src.slice(i0, src.indexOf(String.fromCharCode(39) + ';', i0) + 2).replace('const BTN2', 'global.BTN2'));",
    "global.S = { cat: { exposures: [{ id: 'lib:A', src: 'imported' }], outcomes: [{ id: 'lib:B', src: 'OpenGWAS' }] }, fgjobs: [] }; global.esc = (x) => String(x); global.send = () => {};",
    "eval(grab('ogCount') + ';' + grab('fullGwasSections') + '; global.F = fullGwasSections;');",
    "const need = (id) => [{ role: 'exposure', name: 'A', id: null, trait: 'A' }, { role: 'outcome', name: 'B', id: id, trait: 'B' }];",
    "S.fullst = { P1: { ok: false, why: 'opengwas', need: need('ieu-a-7'), linked: [] }, P2: { ok: false, why: 'opengwas', need: need(null), linked: [] } };",
    "const a = F({ folder: 'P1', ex: ['lib:A'], out: ['lib:B'] }), b = F({ folder: 'P2', ex: ['lib:A'], out: ['lib:B'] });",
    "console.log(JSON.stringify([/data-a=\"fg_open\" data-v=\"ieu-a-7\"/.test(a), /with the button below/.test(a), /data-a=\"fg_open\"/.test(b), /data-a=\"nav\" data-v=\"library\"/.test(b), /here;/.test(a + b)]));"), nj)
  o <- tryCatch(system2("node", c(nj, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), error = function(e) "")
  expect("Round 119 I-275: the complete-GWAS card always gives its action: a download button when the OpenGWAS dataset is known, else a button to the Data library (never 'here' with nothing to press)",
    identical(paste(o, collapse = ""), "[true,true,false,true,false]"))
  unlink(dirname(rt), recursive = TRUE)
})
local({
  # Round 119 (I-277, I-278): same-class sweep of the live-test bugs (pair counts; promised controls)
  rt <- file.path(tempfile("r277-"), "MR Studio"); dir.create(rt, recursive = TRUE)
  h <- studio_new("One pair two sets", root = rt); for (f in c("P01_a__to__y", "P02_a-without-1__to__y", "P03_a-without-2__to__y")) dir.create(file.path(h$dir, "03_pairs", f), recursive = TRUE)
  ui_state_set(h$con, "sens", list(list(folder = "P02_a-without-1__to__y"), list(folder = "P03_a-without-2__to__y"))); DBI::dbDisconnect(h$con)
  ri <- tryCatch(remove_preview("studies", list("One pair two sets"), rt), error = function(e) NULL)
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 119 I-277: every place that counts a study's pairs leaves sensitivity sets apart (Home card, last-study card, Studies list, the remove dialog)",
    !is.null(ri) && identical(ri[[1]]$pairs, 1L) && grepl("const pairsTxt = (s) =>", js, fixed = TRUE) && grepl("' + pairsTxt(last) + ' in this study folder. '", js, fixed = TRUE) &&
      length(gregexpr("+ pairsTxt(s) +", js, fixed = TRUE)[[1]]) == 2L && !grepl("plural(s.pairs, 'pair')", js, fixed = TRUE) && !grepl("last.pairs + ' pair'", js, fixed = TRUE))
  nj <- tempfile(fileext = ".js"); writeLines(c(
    "const src = require('fs').readFileSync(process.argv[2], 'utf8');",
    "const grab = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };",
    "const i0 = src.indexOf('const POPN = '); eval(src.slice(i0, src.indexOf('};', i0) + 2).replace('const POPN', 'global.POPN'));",
    "global.S = { ldscRef: { official: false, computed: [] }, ldacc: {} }; global.esc = (x) => String(x); global.send = () => {};",
    "eval(grab('ldscFetchUi') + ';' + grab('ldrefState') + '; global.L = ldrefState;');",
    "const run = (pop, panel, needs) => L('mrlap', { folder: 'P1' }, { anc: { pop: pop, fixed: true, needs: needs, avail: { [pop]: { panel: panel } } } }).html;",
    "const a = run('EUR', false, { scores: true }), b = run('EUR', true, { scores: true }), c = run('EAS', false, { scores: true }), d = run('EAS', true, { scores: true });",
    "console.log(JSON.stringify([/data-a=\"ldsc_fetch\"/.test(a), /ldsc_compute/.test(a), /needs the 1000 Genomes European panel/.test(a), /data-a=\"ldsc_fetch\"/.test(b) && /ldsc_compute/.test(b), /panel is not installed/.test(c), /ldsc_compute/.test(d), /download or compute them below/.test(a + b + c + d)]));"), nj)
  o <- tryCatch(system2("node", c(nj, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), error = function(e) "")
  expect("Round 119 I-278: the LD reference line always has its control: the European scores can be downloaded without the panel, computing them says the panel is needed, other ancestries get Compute or the panel message",
    identical(paste(o, collapse = ""), "[true,false,true,true,true,true,false]"))
  unlink(dirname(rt), recursive = TRUE)
})
local({
  # Round 119 (I-335): the SE next to every estimate, on the screens and in every package file (package_001 of "Telomere BMI LTL replication" had none in report.html, the draft or most sheets)
  h <- studio_new("R119 SE everywhere"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); study_plan_save(h, list(kind = "basic", aim = "", prereg = FALSE))
  r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger", "wm"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = r$exposure_label %||% "expA", outName = r$outcome_label %||% "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger", "wm"))))
  # the PDF text is checked as sent to pdf_write: cairo_pdf stores glyphs, not text, so the file itself cannot be read back on every system
  pw <- pdf_write; pdfb <- list(); assign("pdf_write", function(path, blocks) { pdfb[[length(pdfb) + 1L]] <<- blocks; pw(path, blocks) }, envir = globalenv()); on.exit(assign("pdf_write", pw, envir = globalenv()), add = TRUE)
  pk <- build_package(h, c("scripts", "report", "figs", "tables", "text", "refs"), 140); d <- pk$dir; assign("pdf_write", pw, envir = globalenv())
  rd <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  docx <- function(f) { x <- tempfile("d335-"); utils::unzip(file.path(d, f), "word/document.xml", exdir = x); rd(file.path(x, "word", "document.xml")) }
  wt <- function(x) paste(regmatches(x, gregexpr("<w:t[^>]*>[^<]*</w:t>", x))[[1]], collapse = "")
  heads_ok <- function(tabs, hd) all(vapply(tabs, function(t) { hh <- hd(t); !any(grepl("^Estimate", hh)) || any(grepl("^SE", hh)) }, TRUE))
  html <- rd(file.path(d, "report.html")); ht <- regmatches(html, gregexpr("<table.*?</table>", html))[[1]]
  hh_html <- function(t) gsub("<[^>]+>", "", regmatches(t, gregexpr("<th[^>]*>.*?</th>", t))[[1]])
  rx <- docx("report.docx"); dt <- regmatches(rx, gregexpr("<w:tbl>.*?</w:tbl>", rx))[[1]]
  hh_docx <- function(t) { r1 <- regmatches(t, regexpr("<w:tr[ >].*?</w:tr>", t)); vapply(regmatches(r1, gregexpr("<w:tc>.*?</w:tc>", r1))[[1]], wt, "", USE.NAMES = FALSE) }
  xd <- tempfile("x335-"); utils::unzip(file.path(d, "supplement_tables.xlsx"), exdir = xd); shs <- Sys.glob(file.path(xd, "xl", "worksheets", "sheet*.xml"))
  hx <- lapply(shs, function(f) { x <- rd(f); r1 <- regmatches(x, regexpr("<row r=\"1\".*?</row>", x)); gsub("<[^>]+>", "", regmatches(r1, gregexpr("<is>.*?</is>", r1))[[1]]) })
  est_cols <- "^(estimate|ratio|ivw|ivw_all|ivw_without_proxies|mr_estimate|beta)$"
  xl_ok <- all(vapply(hx, function(n) !any(grepl(est_cols, n)) || any(grepl("(^se$|_se$|^se_|_se_)", n)), TRUE))
  txs <- function(x) if (is.list(x)) c(names(x), unlist(lapply(x, txs))) else as.character(x); ptx <- paste(txs(pdfb), collapse = " "); pdf_ok <- file.exists(file.path(d, "report.pdf")) && file.size(file.path(d, "report.pdf")) > 1000
  drf <- wt(docx("draft_methods_results_limitations.docx")); fe <- utils::read.csv(Sys.glob(file.path(d, "scripts_and_tables", "*", "05_figures", "figure_estimates.csv"))[1])
  pl <- rd(file.path(d, "plain_language_summary.txt"))
  expect("Round 119 I-335: a built package gives the SE next to every estimate: every results table with an estimate has an SE column (report.html, report.docx), every workbook sheet with an estimate, ratio or IVW column has an SE column, the PDF and the draft text say (SE ...), the plain summary leaves it out (A-566), figure_estimates.csv keeps se",
    length(ht) >= 1L && heads_ok(ht, hh_html) && length(dt) >= 1L && heads_ok(dt, hh_docx) && any(grepl("^SE \\(of", unlist(lapply(ht, hh_html)))) && length(hx) >= 4L && xl_ok &&
      pdf_ok && grepl("SE (of", ptx, fixed = TRUE) && grepl("(SE ", ptx, fixed = TRUE) && grepl("beta = [-0-9.]+ \\(SE [0-9.]+; 95% CI [-0-9.]+ to [-0-9.]+; P = ", drf) &&
      grepl("MR-Egger intercept was [-0-9.]+ \\(SE [0-9.]+; P = ", drf) && !grepl("standard error", pl, fixed = TRUE) && "se" %in% names(fe))
  rw <- list(estimate = 0.4, se = 0.15, ci_lower = 0.1, ci_upper = 0.7, ci_level = 0.95, p = 0.01)
  src <- rd(file.path(args_dir, "report_core.R")); ad <- rd(file.path(args_dir, "..", "..", "contracts", "r", "adapters", "reference_adapters_v11.R"))
  expect("Round 119 I-335: on the odds-ratio scale the SE of the log OR is given and named so; the palindromic, proxy, rescaled, observational, screen and sensitivity tables carry the SE; the radial Egger intercept gets its SE (adapter 1.2.0)",
    grepl("OR = 1.492 (95% CI 1.105 to 2.014; log OR 0.400, SE of log OR 0.150; P = ", .ci_phrase(rw, "log_or"), fixed = TRUE) && grepl("beta = 0.400 (SE 0.150; 95% CI 0.100 to 0.700; P = ", .ci_phrase(rw, "beta"), fixed = TRUE) &&
      !grepl("standard error", .plain_est(c(rw, list(scale = "log_or"))), fixed = TRUE) && identical(.b_txt(0.4, 0.1, 0.7, 0.15), "0.4000 (SE 0.1500; 0.1000 to 0.7000)") &&
      grepl("SE of log OR 0.1500; ", .or_txt(0.4, 0.1, 0.7, 0.15), fixed = TRUE) && "ratio_se" %in% names(.wb_vars(list(vars = data.frame(id = "rs1", bx = 0.1, by = 0.02, sx = 0.01, sy = 0.01, keep = TRUE, pal = FALSE), ledger = list()))) &&
      lengths(regmatches(src, gregexpr("ratio_se = if (isTRUE(r$bx != 0))", src, fixed = TRUE))) == 2L && grepl("ivw = e$estimate %||% NA_real_, se = e$se %||% NA_real_", src, fixed = TRUE) &&
      grepl("ivw_all_se = a$se", src, fixed = TRUE) && grepl("se_of_beta_or_log_or = abs(fse)", src, fixed = TRUE) && grepl("mr_se_of_beta_or_log_or = r$se", src, fixed = TRUE) &&
      grepl("est$se_of_log_or <- ifelse(r, est$se, NA_real_)", src, fixed = TRUE) && grepl("`Intercept SE` =", src, fixed = TRUE) && lengths(regmatches(src, gregexpr("`SE (of BETA or log OR)` =", src, fixed = TRUE))) == 2L &&
      grepl("se = vapply(e, function(y) as.numeric(y$se %||% NA), 0)", src, fixed = TRUE) && grepl('id = "radegger", adapter_version = "1.2.2"', ad, fixed = TRUE) &&
      lengths(regmatches(ad, gregexpr("radial_intercept_se", ad, fixed = TRUE))) == 2L)
  js <- rd(file.path(args_dir, "ui", "studio.js"))
  grab <- function(nm) { i <- regexpr(paste0("\n(function |const )", nm, "\\b"), js, perl = TRUE); if (i < 0) return(""); r <- substr(js, i + 1, nchar(js)); j <- regexpr("\n(function |const |let |// |var )", r, perl = TRUE); if (j > 0) substr(r, 1, j - 1) else r }
  f <- tempfile(fileext = ".js"); writeLines(c(grab("fxDig"), grab("fx"), grab("seP"), "console.log(JSON.stringify([seP(0.0123), seP(null), seP(''), seP(0.00012345, 4)]));"), f)
  o <- tryCatch(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE, stderr = TRUE), collapse = "")), error = function(e) NULL)
  expect("Round 119 I-335: the screens give the SE wherever an estimate is shown (forest rows, method tables, headline card and sentence, comparison with defaults, sensitivity and screen comparisons, MVMR and mediation rows, proxies, instrument ratios)",
    !is.null(o) && identical(o[1], "SE 0.012; ") && identical(o[2], "") && identical(o[3], "") && lengths(regmatches(js, gregexpr("seP(", js, fixed = TRUE))) >= 22L &&
      grepl("'SE of log OR ' + fx(Number(iv.se), 3)", js, fixed = TRUE) && grepl("SE ' + fx(Number(r.se), Math.max(dT, 3))", js, fixed = TRUE) && grepl(">Ratio SE</span>", js, fixed = TRUE) && grepl("'Ratio', 'Ratio SE', 'F'", js, fixed = TRUE))
})
local({
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 125 I-515: the engine takes a draft design and the step reached, and sends the step back when the study is reopened",
    grepl("draft_save = {", ap, fixed = TRUE) && grepl('ui_state_set(rv$h$con, "draft_step", as.integer(a$step %||% 0L))', ap, fixed = TRUE) &&
    grepl('draft_step = tryCatch(ui_state_get(h$con, "draft_step")', ap, fixed = TRUE))
  expect("Round 125 I-515: the screens write the draft when a step is left and when a method card is ticked",
    grepl("function draftSave()", js, fixed = TRUE) && grepl("draftSave();   // Round 125 (I-515)", js, fixed = TRUE) &&
    grepl("draftSave(); render(); break;   // Round 125 (I-515)", js, fixed = TRUE) &&
    grepl("parseInt(m.draft_step, 10) || 1", js, fixed = TRUE))
  h <- studio_new("Round 125 draft")
  ui_state_set(h$con, "design", list(list(ex = "lib:A", out = "lib:B", rev = FALSE, methods = list("ivw", "egger"))))
  ui_state_set(h$con, "draft_step", 3L)
  d <- ui_state_get(h$con, "design"); st <- ui_state_get(h$con, "draft_step")
  expect("Round 125 I-515: the design and the step of a study that has not run read back from the study",
    length(d) == 1L && identical(d[[1]]$ex, "lib:A") && identical(as.character(unlist(d[[1]]$methods)), c("ivw", "egger")) && identical(as.integer(st), 3L))
  DBI::dbDisconnect(h$con)
})
local({
  set.seed(4); n <- 40; bx <- runif(n, .05, .12); d <- data.frame(variant_id = paste0("rs", 999100000 + seq_len(n)), ea = "A", oa = "G", beta_x = bx, se_x = .004, eaf_x = .3, beta_y = bx * .5 + rnorm(n, 0, .001), se_y = .001, eaf_y = .3,
    p_x = 2 * pnorm(-bx / .004), n_x = 1e6, n_y = 1e6, harmonise_action = "aligned", mr_keep = TRUE); d$p_y <- 2 * pnorm(-abs(d$beta_y / d$se_y))
  i <- list(kind = "pair_iv", data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta"); m <- c("ivw_mre", "egger_boot", "pivw", "loo")
  h <- studio_new("R130 zero P"); on.exit(DBI::dbDisconnect(h$con), add = TRUE)
  a <- studio_run(h, "Trait A", "Trait B", i, m, idx = 1L); b <- studio_run(h, "Trait A", "Trait C", i, m, idx = 2L)
  i2 <- i; i2$data <- d[-(1:2), ]; s1 <- studio_run(h, "Trait A", "Trait B", i2, m, idx = 3L)
  pr <- function(r, o) list(ex = "expA", out = o, exName = "Trait A", outName = o, folder = r$pair_folder, methods = as.list(m), ci = 0.95, pthr = 5e-8, simulated = TRUE)
  ui_state_set(h$con, "pairs", list(pr(a, "Trait B"), pr(b, "Trait C"))); ui_state_set(h$con, "sens", list(list(parent = a$pair_folder, remove = as.list(d$variant_id[1:2]), folder = s1$pair_folder, label = "without two variants")))
  pk <- build_package(h, c("report", "tables", "scripts"), 180)
  book <- function(f) { x <- tempfile("x130-"); utils::unzip(f, exdir = x); un <- function(z) gsub("&lt;", "<", z, fixed = TRUE); w <- paste(readLines(file.path(x, "xl", "workbook.xml"), warn = FALSE), collapse = ""); nm <- regmatches(w, gregexpr("(?<=sheet name=\")[^\"]+", w, perl = TRUE))[[1]]
    stats::setNames(lapply(seq_along(nm), function(k) { s <- paste(readLines(file.path(x, "xl", "worksheets", sprintf("sheet%d.xml", k)), warn = FALSE), collapse = ""); rw <- regmatches(s, gregexpr("<row .*?</row>", s, perl = TRUE))[[1]]
      cl <- lapply(rw, function(r) { ce <- regmatches(r, gregexpr("<c r=\"[A-Z]+[0-9]+\"(/>|[^>]*>.*?</c>)", r, perl = TRUE))[[1]]; un(gsub("<[^>]+>", "", ce)) }); cl <- Filter(length, cl); if (length(cl) < 2) return(data.frame())
      stats::setNames(as.data.frame(do.call(rbind, cl[-1]), stringsAsFactors = FALSE), cl[[1]]) }), nm) }
  bk <- book(file.path(pk$dir, "supplement_tables.xlsx")); e <- bk[["Estimates"]]; pe <- e$p[e$method_id == "egger_boot" & e$estimand == "causal_effect"]; pp <- e$p[e$method_id == "pivw"]
  expect("Round 130 (A-022): the supplementary table gives a bootstrap P of 0 as below its resolution (MR-Egger bootstrap < 2e-04, pIVW < 0.001), as the report does, and an underflowed P as < 1e-300",
    length(pe) == 2L && all(pe == "< 2e-04") && length(pp) == 2L && all(pp == "< 0.001") && all(e$p[e$method_id == "ivw_mre"] == "< 1e-300"))
  ss <- bk[["Sensitivity analyses"]]; hr <- paste(readLines(file.path(pk$dir, "report.html"), warn = FALSE), collapse = " ")
  expect("Round 130 (A-022): the sensitivity table does the same, in the workbook and in the report",
    NROW(ss) == 3L && identical(ss$p[ss$method_id == "egger_boot"], "< 2e-04") && identical(ss$p[ss$method_id == "pivw"], "< 0.001") && {
      st <- .sens_summary(lapply(ui_state_get(h$con, "pairs"), function(p) pair_context(h, p)))$est; setequal(st$`P value`, c("< 1e-300", "< 2e-04", "< 0.001")) })
  zero <- unlist(lapply(names(bk), function(k) { x <- bk[[k]]; j <- grep("(^|_)(p|pval|q_bh)(_|$)", names(x), ignore.case = TRUE); j <- j[!grepl("resolution|threshold", names(x)[j])]; if (any(vapply(x[j], function(v) any(v %in% c("0", "0.00e+00")), TRUE))) k }))
  expect("Round 130 (A-022): no sheet of the workbook has a P value or a corrected P value of 0 (multiple testing and leave-one-out included)", all(c("Multiple testing", "Pair 1 leave-one-out") %in% names(bk)) && is.null(zero))
  rl <- compare_runs_list(h); cmp <- compare_runs(h, rl[[1]], rl[[2]]); w <- compare_write(h, cmp); cb <- book(w$files[grepl("xlsx$", w$files)])[["Estimates"]]; js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 130 (A-022): the comparison of two runs gives the same limits, in its workbook and on the screen",
    !any(c(cb$p_A, cb$p_B) == "0") && "< 2e-04" %in% cb$p_A && "< 0.001" %in% cb$p_B && "< 1e-300" %in% cb$p_A && all(c("p_resolution_A", "p_resolution_B") %in% names(cmp$estimates)) && grepl("p_A: fpr(r.p_A, r.p_resolution_A)", js, fixed = TRUE))
  cx <- lapply(ui_state_get(h$con, "pairs"), function(p) pair_context(h, p)); t0 <- report_text(cx, "x"); cx2 <- cx; r <- cx2[[1]]$ce[1, ]; r$method <- "ppmr"; r$se <- r$ci_lower <- r$ci_upper <- NA_real_; cx2[[1]]$ce <- rbind(cx2[[1]]$ce, r); t1 <- report_text(cx2, "x")
  expect("Round 130 (A-023): the forest caption names a method that has no confidence interval (PPMR), and says nothing when every method has one",
    grepl("PPMR: no confidence interval is available, so only the estimate is drawn.", t1$legends[1], fixed = TRUE) && !any(grepl("no confidence interval is available", t0$legends, fixed = TRUE)))
  expect("Round 130 (A-022): the package README says what a P of 0 in the raw CSV files means", any(grepl("A P of 0 in them means below 1e-300", readLines(file.path(pk$dir, "README.txt"), warn = FALSE), fixed = TRUE)))
})
{
  set.seed(131L); k131 <- 20L; bx131 <- runif(k131, .03, .12); by131 <- .3 * bx131 + rnorm(k131, .003, .008); sy131 <- runif(k131, .006, .012); sx131 <- runif(k131, .005, .012)
  d131 <- data.frame(variant_id = paste0("rs", 999131000 + seq_len(k131)), ea = "A", oa = "G", beta_x = bx131, se_x = sx131, eaf_x = .3, beta_y = by131, se_y = sy131, eaf_y = .3,
    p_x = 2 * pnorm(-abs(bx131 / sx131)), p_y = 2 * pnorm(-abs(by131 / sy131)), n_x = 1e5, n_y = 8e4, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  h131 <- studio_new("Round 131"); i131 <- list(kind = "pair_iv", data = d131, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta")
  e131 <- function(...) { r <- studio_run(h131, "Exposure 131", "Outcome 131", i131, "rucker", idx = 1L, params = list(...))
    utils::read.csv(file.path(h131$dir, "03_pairs", r$pair_folder, "04_tables", "rucker_estimates.csv")) }
  w131 <- function(e) e$ci_upper - e$ci_lower; q131 <- qnorm(.95) / qnorm(.975)
  a <- e131(ci_level = .95); b <- e131(ci_level = .9)
  expect("Round 131 A-025: Rucker's interval follows the chosen confidence level", a$ci_level == .95 && b$ci_level == .9 && a$estimate == b$estimate && abs(w131(b) / w131(a) - q131) < 1e-9 && abs(w131(b) - 2 * qnorm(.95) * b$se) < 1e-9)
  for (v in c("bootstrap", "jackknife")) {
    a <- e131(ci_level = .95, rk_variant = v, rk_stat = "mean", rk_nboot = 100L); b <- e131(ci_level = .9, rk_variant = v, rk_stat = "mean", rk_nboot = 100L)
    expect(sprintf("Round 131 A-025: the same for the %s, mean", v), abs(w131(b) - 2 * qnorm(.95) * b$se) < 1e-9 && abs(w131(a) - 2 * qnorm(.975) * a$se) < 1e-9)
    b <- e131(ci_level = .9, rk_variant = v, rk_nboot = 100L); a <- e131(ci_level = .95, rk_variant = v, rk_nboot = 100L)
    expect(sprintf("Round 131 A-025: the same for the %s, median", v), b$estimate == a$estimate && b$ci_lower > a$ci_lower && b$ci_upper < a$ci_upper) }
  DBI::dbDisconnect(h131$con)
  l131 <- param_adapters()$rucker$params$rk_variant
  expect("Round 131 A-026: Rucker's bootstrap and jackknife say what they resample", grepl("associations", l131$value_labels[["bootstrap"]]) && grepl("resampled variants", l131$value_labels[["jackknife"]]) && grepl("redrawn from their standard errors", l131$hint))
}
{
  expect("Round 131 A-027: the heading names the level that was used", identical(.ci_head(c(.9, .9)), "90% CI") && identical(.ci_head(NULL), "95% CI") && identical(.ci_head(c(.9, .95)), "CI"))
  h131 <- studio_new("Round 131 mediation"); ms131 <- "expC"; st131 <- list(list(role = "total"), list(role = "xm", m = "expC"), list(role = "direct", m = "expC"))
  p131 <- lapply(seq_along(st131), function(k) { med <- c(st131[[k]], list(x = "expA", ms = ms131, y = "outA")); p <- mediation_pair_input(med); mv <- p$input$kind == "multi_iv"; mt <- if (mv) "mvivw" else c("ivw_mre", "egger")
    r <- studio_run(h131, p$exposure_label, p$outcome_label, p$input, mt, idx = k, params = list(ci_level = 0.9))
    list(ex = if (mv) c("expA", "expC") else "expA", out = if (med$role == "xm") "expC" else "outA", med = med, folder = r$pair_folder, exName = p$exposure_label, outName = p$outcome_label, exNames = as.list(p$exposure_labels), mv = mv, methods = as.list(mt), ci = 0.9, simulated = TRUE) })
  m131 <- mediation_run(h131, p131); s131 <- attr(m131, "spec"); t131 <- m131[m131$quantity == "total", ][1, ]
  expect("Round 131 A-027: mediation keeps the confidence level its steps ran with", identical(s131$ci_level, 0.9) && abs((t131$ci_upper - t131$ci_lower) - 2 * qnorm(.95) * t131$se) < 1e-9)
  x131 <- c(mediation_results_text(m131, s131), mediation_legend(s131, 1))
  expect("Round 131 A-027: the mediation text and legend name that level", !any(grepl("95%", x131, fixed = TRUE)) && all(grepl("90%", x131, fixed = TRUE)[c(1, length(x131))]))
  DBI::dbDisconnect(h131$con)
  k131b <- list(bx = bx131, by = by131, sx = sx131, sy = sy131); g131 <- egger_plot(k131b, .9)
  lb131 <- unlist(lapply(g131$layers, function(l) vapply(l$mapping, function(a) paste(deparse(rlang::eval_tidy(a, l$data)), collapse = ""), "")))
  expect("Round 131 A-027: the MR-Egger plot names the level it draws", any(grepl("MR-Egger 90% CI", lb131, fixed = TRUE)) && !any(grepl("95%", lb131, fixed = TRUE)))
  gt131 <- data.frame(main = c(TRUE, FALSE), status = "ok", instruments = 5, estimate = c(.1, .2), se = .05, ci_lower = c(0, .1), ci_upper = c(.2, .3), p = .04); for (k in unlist(GRID_DIMS)) gt131[[k]] <- c("a", "b")
  expect("Round 131 A-027: the robustness grid names the level", grepl("90% CI", fig_svg(grid_figure(gt131, names(GRID_DIMS)[1], .9)), fixed = TRUE) && grepl("95% CI", fig_svg(grid_figure(gt131, names(GRID_DIMS)[1])), fixed = TRUE))
  j131 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 131 A-027: the screens name the level of the result", grepl("all inside the ' + ciL(iv.ci_level)", j131, fixed = TRUE) && !grepl("ci: 0.95 }", j131, fixed = TRUE) && !grepl("' (95% CI ')", j131, fixed = TRUE) && grepl("const cil = ciL(sp.ci_level)", j131, fixed = TRUE) && grepl("const cil = ciL(pairLevel(pay))", j131, fixed = TRUE))
}
{
  set.seed(33); d33 <- data.frame(variant_id = paste0("rs", 9993300 + 1:6), ea = "A", oa = "G", beta_x = c(.05, .08, -.06, .1, .07, .12), se_x = .006, eaf_x = .3, se_y = .01, eaf_y = .3, n_x = 1e5, n_y = 8e4, mr_keep = TRUE); d33$beta_y <- .4 * d33$beta_x + rnorm(6, 0, .012)
  i33 <- list(kind = "pair_iv", data = d33, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta"); f33 <- TwoSampleMR::mr_grip(d33$beta_x, d33$beta_y, d33$se_x, d33$se_y, TwoSampleMR::default_parameters())
  h33 <- studio_new("Round 131 grip"); g33 <- function(v, ix) { r <- studio_run(h33, "Exposure 33", paste("Outcome", ix), i33, "grip", idx = ix, params = list(ci_level = .9, grip_variant = v)); utils::read.csv(file.path(h33$dir, "03_pairs", r$pair_folder, "04_tables", "grip_estimates.csv")) }
  a33 <- g33("standard", 1L); b33 <- g33("weak", 2L); DBI::dbDisconnect(h33$con); q33 <- qt(.95, 4)
  expect("Round 131 A-033: MR-GRIP's interval uses the t distribution with k - 2 degrees of freedom, as its P value does", all(abs(a33$ci_upper - a33$ci_lower - 2 * q33 * a33$se) < 1e-10) && all(abs(b33$ci_upper - b33$ci_lower - 2 * q33 * b33$se) < 1e-10) &&
    abs(a33$p[1] - f33$pval) < 1e-12 && abs(a33$estimate[1] - f33$b) < 1e-12 && abs(b33$estimate[1] - f33$b.adj) < 1e-12)
  expect("Round 131 A-033: the interval holds no effect exactly when P is above the level (every row)", all((rbind(a33, b33)$ci_lower <= 0 & rbind(a33, b33)$ci_upper >= 0) == (rbind(a33, b33)$p >= .1)))
  j33 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 131 A-034: the Methods text says that the mode methods have a normal interval and a P value from a t distribution", lengths(regmatches(j33, gregexpr(".mode_ci_txt)", j33, fixed = TRUE))) == 4L && grepl("t distribution with k - 1", .mode_ci_txt, fixed = TRUE))
}
{
  mk35 <- function(seed, k, sdp) { set.seed(seed); d <- data.frame(variant_id = paste0("rs", 9993500 + seq_len(k)), ea = "A", oa = "G", beta_x = runif(k, .05, .15), se_x = .005, eaf_x = .3, se_y = .01, eaf_y = .3, n_x = 1e5, n_y = 8e4, mr_keep = TRUE); d$beta_y <- .02 * d$beta_x + rnorm(k, 0, .01) + rnorm(k, 0, sdp); d }
  fit35 <- function(d) MendelianRandomization::mr_conmix(MendelianRandomization::mr_input(d$beta_x, d$se_x, d$beta_y, d$se_y))
  phi35 <- function(d, f) { r <- d$beta_y / d$beta_x; s <- abs(d$se_y / d$beta_x); v <- f@Valid; if (length(v) < 2) 1 else max(sqrt(sum((r[v] - weighted.mean(r[v], s[v]^-2))^2 * s[v]^-2) / (length(v) - 1)), 1) }
  hit <- NULL; for (sd35 in 1:300) { d <- mk35(sd35, 4, .02); f <- fit35(d); if (phi35(d, f) > 1.2 && f@Pvalue < .01 && min(f@CILower) < 0 && max(f@CIUpper) > 0) { hit <- list(d = d, f = f); break } }
  h35 <- studio_new("Round 131 conmix"); g35 <- function(d, ix) { r <- studio_run(h35, "Exposure 35", paste("Outcome", ix), list(kind = "pair_iv", data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta"), "conmix", idx = ix, params = list(ci_level = .95, ci_step = .01)); pd <- file.path(h35$dir, "03_pairs", r$pair_folder, "04_tables"); list(e = utils::read.csv(file.path(pd, "conmix_estimates.csv")), g = utils::read.csv(file.path(pd, "conmix_diagnostics.csv")), pay = pair_payload(h35$dir, r$pair_folder), replay = r$replay) }
  expect("Round 131 A-035: a pair exists where the package's ConMix P value contradicts its own interval (P below 0.01, interval holds 0)", !is.null(hit))
  a35 <- g35(hit$d, 1L); ph <- phi35(hit$d, hit$f); lr <- qchisq(hit$f@Pvalue, 1, lower.tail = FALSE) / ph^2
  expect("Round 131 A-035: ConMix P is taken from the likelihood ratio divided by the squared overdispersion, as the interval is, and no longer contradicts it", abs(a35$e$p - pchisq(lr / ph^2, 1, lower.tail = FALSE)) < 1e-6 && a35$e$p > .05 &&
    abs(a35$g$value[a35$g$name == "conmix_p_package"] - hit$f@Pvalue) < 1e-9 && abs(a35$g$value[a35$g$name == "conmix_phi"] - ph) < 1e-9)
  d1 <- NULL; for (sd35 in 1:50) { d <- mk35(sd35, 20, 0); f1 <- fit35(d); if (phi35(d, f1) == 1) { d1 <- d; break } }
  b35 <- g35(d1, 2L); expect("Round 131 A-035: without overdispersion the ConMix P value is the package's", abs(b35$e$p - f1@Pvalue) < 1e-9 && b35$g$value[b35$g$name == "conmix_phi"] == 1)
  ed <- min(hit$f@CILower) <= hit$f@CIMin + hit$f@CIStep / 2 || max(hit$f@CIUpper) >= hit$f@CIMax - hit$f@CIStep
  expect("Round 131 A-035: an interval cut by the range the package searches is said to be cut, on the screen and in the report", identical(a35$g$value[a35$g$name == "conmix_ci_edge"] > 0, ed) &&
    identical(any(vapply(a35$pay$method_notes, function(x) x$method == "conmix" && grepl("true interval may be wider", x$text), TRUE)), ed) && identical(grepl("true interval may be wider", .method_notes_txt(a35$pay), fixed = TRUE), ed))
# Round 131 (A-036): the warnings of the MR-RAPS package are not lost
  d36 <- mk35(5, 12, 0); d36$beta_y[4] <- -3; a36 <- studio_run(h35, "Exposure 35", "Outcome 3", list(kind = "pair_iv", data = d36, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta"), "raps", idx = 3L, params = list(ci_level = .95)); p36 <- pair_payload(h35$dir, a36$pair_folder)
  n36 <- Filter(function(x) x$method == "raps", p36$method_notes)
  expect("Round 131 A-036: a warning of the MR-RAPS package about the overdispersion is kept, shown and written in the report", length(n36) == 1L && grepl("overdispersion", n36[[1]]$text, fixed = TRUE) && grepl("its package warned", .method_notes_txt(p36), fixed = TRUE) && identical(a36$replay$status, "identical"))
# Round 131 (A-037): variants with an exposure effect of exactly 0
  expect("Round 131 A-037: equal infinite values are the same in the replay check, different ones are not", .max_rel_diff(data.frame(a = c(Inf, -Inf, 1)), data.frame(a = c(Inf, -Inf, 1))) == 0 && .max_rel_diff(data.frame(a = Inf), data.frame(a = 1)) == Inf && .max_rel_diff(data.frame(a = Inf), data.frame(a = -Inf)) == Inf)
  d37 <- mk35(7, 12, 0); d37$beta_x[2] <- 0; r37 <- tryCatch(studio_run(h35, "Exposure 35", "Outcome 4", list(kind = "pair_iv", data = d37, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta"), c("ivw_mre", "loo"), idx = 4L, params = list(ci_level = .95)), error = function(e) NULL)
  expect("Round 131 A-037: a variant with an exposure effect of 0 does not stop the run", !is.null(r37) && identical(as.character(r37$results$ivw_mre$status), "ok"))
  expect("Round 131 A-037: the text for variants left out with an effect of 0", identical(zero_effect_text(0), "") && identical(zero_effect_text(NULL), "") && grepl("^1 variant with an exposure effect of exactly 0 was left out", zero_effect_text(1)) && grepl("^3 variants .* were left out", zero_effect_text(3)))
# Round 131 (A-038): an estimate without an interval, and technical messages of data that cannot be fitted
  k38 <- mk35(3, 3, 0); a38 <- studio_run(h35, "Exposure 35", "Outcome 5", list(kind = "pair_iv", data = k38, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta"), c("ivw_mre", "egger_rob"), idx = 5L, params = list(ci_level = .95)); p38 <- pair_payload(h35$dir, a38$pair_folder)
  e38 <- Filter(function(x) x$method == "egger_rob", p38$estimates); na38 <- length(e38) && all(vapply(e38, function(x) is.na(x$se), TRUE))
  expect("Round 131 A-038: a method that gives an estimate without an interval is named with a warning, the others are not", isTRUE(na38) && identical(unique(vapply(p38$method_notes, function(x) x$method, "")), "egger_rob") && any(vapply(p38$method_notes, function(x) grepl("should not be used as evidence", x$text, fixed = TRUE), NA)))
  x38 <- mk35(3, 10, 0); x38$beta_y <- .3 * x38$beta_x
  expect("Round 131 A-038: the data are named as the cause when a method stops on data that cannot be fitted", grepl("same ratio estimate", .degenerate_reason(x38)) && grepl("exactly 0", .degenerate_reason(transform(x38, beta_y = 0))) && grepl("too weak", .degenerate_reason(transform(mk35(3, 10, 0), se_x = .2))) && identical(.degenerate_reason(mk35(3, 10, 0)), "") &&
    grepl("0 for every variant", .degenerate_reason(data.frame(beta_x_1 = x38$beta_x, se_x_1 = .01, beta_x_2 = 0, se_x_2 = .02, beta_y = mk35(3, 10, 0)$beta_y))) &&
    grepl("cannot be told apart", .degenerate_reason(data.frame(beta_x_1 = x38$beta_x, se_x_1 = .01, beta_x_2 = 2 * x38$beta_x, se_x_2 = .02, beta_y = mk35(3, 10, 0)$beta_y))))
  z38 <- studio_run(h35, "Exposure 35", "Outcome 6", list(kind = "pair_iv", data = x38, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta"), c("ivw_mre", "mbe"), idx = 6L, params = list(ci_level = .95)); f38 <- pair_payload(h35$dir, z38$pair_folder)$failed
  expect("Round 131 A-038: a method stopped by equal ratio estimates says so in plain words", length(f38) == 1L && grepl("same ratio estimate", f38[[1]]$reason, fixed = TRUE))
  DBI::dbDisconnect(h35$con)
# Round 131 (A-039): a multivariable method that stopped is named as such, not described as used
  p39 <- list(failed = list(list(method = "mvlasso", method_name = "MVMR-Lasso", reason = "it stopped with an error: x", remedy = "")))
  expect("Round 131 A-039: a method that stopped is not among the methods that ran, and the text names it with its reason", identical(.ran_methods(list(methods = c("mvivw", "mvlasso")), p39), "mvivw") && grepl("did not finish and is not part of the results: MVMR-Lasso (it stopped with an error: x)", failed_text_report(list(list(pay = p39))), fixed = TRUE) && is.null(failed_text_report(list(list(pay = list())))))
  mvsrc <- paste(readLines(file.path(args_dir, "mv_core.R"), warn = FALSE), collapse = "\n"); js39 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  expect("Round 131 A-039: the multivariable report and Results screen use it", grepl("failed_text_report(mvx)", mvsrc, fixed = TRUE) && grepl("main + runNotesCard(pay) + mvForest(", js39, fixed = TRUE))
}
{
  mk41 <- function(seed, k = 20, sdp = 0, b = 0, sy = .01, fx = 1) { set.seed(seed); d <- data.frame(variant_id = paste0("rs", 9995000 + seq_len(k)), ea = "A", oa = "G", beta_x = runif(k, .05, .15), se_x = .005 * fx, eaf_x = .3, se_y = sy, eaf_y = .3, n_x = 1e5, n_y = 8e4, mr_keep = TRUE); d$beta_y <- b * d$beta_x + rnorm(k, 0, sy) + rnorm(k, 0, sdp); d }
  in41 <- function(d) list(kind = "pair_iv", data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", exposure_scale = "beta")
  h41 <- studio_new("Round 131 grids"); n41 <- 0L
  g41 <- function(d, m, ...) { n41 <<- n41 + 1L; r <- studio_run(h41, "Exposure 41", paste("Outcome", n41), in41(d), m, idx = n41, params = list(ci_level = .95, ...)); pay <- pair_payload(h41$dir, r$pair_folder); list(ok = identical(r$results[[m]]$status, "ok"), replay = r$replay$status, e = .est_df(pay), pay = pay, g = function(n) Filter(function(x) identical(x$name, n), pay$diagnostics)[[1]]) }
  fine41 <- function(d, st) MendelianRandomization::mr_conmix(MendelianRandomization::mr_input(d$beta_x, d$se_x, d$beta_y, d$se_y), CIStep = st)
  d41 <- NULL; for (s41 in 1:400) { d <- mk41(s41); f <- fine41(d, .01); if (f@Pvalue > .055 && f@Pvalue < .12 && (min(f@CILower) > 0 || max(f@CIUpper) < 0)) { d41 <- d; break } }
  f41 <- fine41(d41, 1e-4); a41 <- g41(d41, "conmix"); w41 <- max(f41@CIUpper) - min(f41@CILower)
  expect("Round 131 A-041: ConMix chooses a step that is fine next to the interval, so the interval equals that of a very fine grid and agrees with the P value (with the step of the package it excluded 0 while P was above 0.05)",
    a41$ok && identical(a41$replay, "identical") && a41$e$p > .05 && a41$e$ci_lower < 0 && a41$e$ci_upper > 0 && abs(a41$e$ci_lower - min(f41@CILower)) < 3e-4 && abs(a41$e$ci_upper - max(f41@CIUpper)) < 3e-4 && abs(a41$e$estimate - f41@Estimate) < 3e-4 && as.numeric(a41$g("conmix_grid_step")$value) < w41 / 100 && !grepl("too short", a41$g("conmix_grid_step")$note))
  b41 <- g41(d41, "conmix", ci_step = .01); f42 <- fine41(d41, .01)
  expect("Round 131 A-041: step 0.01 still gives the grid of the package, and the result says that the step is large next to the interval", abs(b41$e$ci_lower - min(f42@CILower)) < 1e-10 && abs(b41$e$estimate - f42@Estimate) < 1e-10 && grepl("large next to the interval", b41$g("conmix_grid_step")$note, fixed = TRUE))
  neg <- d41; neg$beta_x <- -neg$beta_x; neg$beta_y <- -neg$beta_y; c41 <- g41(neg, "conmix"); mix <- d41; mix$beta_x[1:7] <- -mix$beta_x[1:7]; mix$beta_y[1:7] <- -mix$beta_y[1:7]; e41 <- g41(mix, "conmix")
  expect("Round 131 A-042: ConMix gives the same result whichever allele is coded, also when every exposure effect is negative (the package stops there)", c41$ok && max(abs(unlist(c41$e[c("estimate", "ci_lower", "ci_upper", "p")]) - unlist(a41$e[c("estimate", "ci_lower", "ci_upper", "p")]))) < 1e-10 && max(abs(unlist(e41$e[c("estimate", "ci_lower", "ci_upper", "p")]) - unlist(a41$e[c("estimate", "ci_lower", "ci_upper", "p")]))) < 1e-10)
  dn <- mk41(5, 8, b = .1, sy = 5e-4); r <- dn$beta_y / dn$beta_x; hf <- MendelianRandomization::mr_hetpen(MendelianRandomization::mr_input(dn$beta_x, dn$se_x, dn$beta_y, dn$se_y), CIMin = min(r) - .02, CIMax = max(r) + .02, CIStep = 2e-6); hp <- g41(dn, "hetpen")
  expect("Round 131 A-041: HetPen lays its grid over the interval, so a narrow interval equals that of a very fine grid", hp$ok && identical(hp$replay, "identical") && abs(hp$e$ci_lower - min(hf@CILower)) < 1e-5 && abs(hp$e$ci_upper - max(hf@CIUpper)) < 1e-5 && abs(hp$e$estimate - hf@Estimate) < 1e-5)
  dw <- mk41(5, 6, b = .1, sy = .5); r <- dw$beta_y / dw$beta_x; hg <- MendelianRandomization::mr_hetpen(MendelianRandomization::mr_input(dw$beta_x, dw$se_x, dw$beta_y, dw$se_y), CIMin = min(r) - 30, CIMax = max(r) + 30, CIStep = .001); hw <- g41(dw, "hetpen")
  expect("Round 131 A-043: the HetPen interval is not cut at the end of its first search range", min(hg@CILower) < min(r) - 1.5 && abs(hw$e$ci_lower - min(hg@CILower)) < .02 && abs(hw$e$ci_upper - max(hg@CIUpper)) < .02)
  cu <- g41(mk41(5, 6, b = .1, sy = .05, fx = 30), "clr"); cn <- g41(dn, "clr"); cf <- MendelianRandomization::mr_clr(MendelianRandomization::mr_input(dn$beta_x, dn$se_x, dn$beta_y, dn$se_y), nx = 1e5, ny = 8e4, CIMin = .08, CIMax = .12, CIStep = 1e-5)
  expect("Round 131 A-043: a CLR interval without limits is said to have none, instead of the ends of the search range", cu$ok && identical(cu$replay, "identical") && grepl("^no limit found on either side", cu$g("clr_interval")$note))
  expect("Round 131 A-041: a narrow CLR interval equals that of a very fine grid", identical(cn$g("clr_interval")$note, sprintf("%.4g to %.4g", min(cf@CLRlower), max(cf@CLRupper))))
  mn <- function(m, se, v, st = list()) .method_notes_txt(list(method_notes = method_notes(setNames(list(list(list(method_name = "M", estimand = "causal_effect", estimate = .1, se = se, ci_lower = 0, ci_upper = .2))), m), list(), v, st)))
  v1 <- data.frame(beta_x = .1, beta_y = .01 + (1:30) / 1e4, mr_keep = TRUE); v2 <- v1; v2$beta_y[1] <- 5
  expect("Round 131 A-041: the mode methods name a step that is large next to their standard error because of a far outlier, and only then", grepl("only precise to that step", mn("mode", .01, v2)) && !nzchar(mn("mode", .01, v1)) && grepl("only precise", mn("mbe", .01, v2)) && !nzchar(mn("wm", .01, v2)))
  v3 <- v2; v3$mr_keep[1] <- FALSE; expect("Round 131 A-041: a variant that was not used does not count for that step", !nzchar(mn("mode", .01, v3)))
  dx <- mk41(41, 60, b = .3, sy = .001); mx <- g41(dx, "mrmix"); expect("Round 131 A-041: MRMix says when the step of its package is large next to its standard error", mx$ok && identical(mx$replay, "identical") && as.numeric(mx$g("mrmix_grid_step")$value) == .01 && grepl("only precise to that step", mx$g("mrmix_grid_step")$note) && grepl("only precise to that step", .method_notes_txt(mx$pay)))
  DBI::dbDisconnect(h41$con)
  rc41 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); js41 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 131 A-035: the Methods text says how the ConMix P value differs from the package, and that it can still be too small under strong heterogeneity", grepl("while the MendelianRandomization package multiplies by it", rc41, fixed = TRUE) && grepl("the P value of the package is kept in the diagnostics", rc41, fixed = TRUE) && grepl("were still too optimistic", rc41, fixed = TRUE) && grepl("Do not rely on it alone when Cochran", js41, fixed = TRUE))
  expect("Round 131 A-029, A-033: the Methods text says how GSMR with standardised effects and MR-GRIP differ from their packages", grepl("was converted back to the unit of the other methods", rc41, fixed = TRUE) && grepl("the TwoSampleMR package gives that P value but no interval", rc41, fixed = TRUE))
}
{
  k87 <- 15; set.seed(3); d87 <- data.frame(variant_id = paste0("rs", 1:k87), ea = "A", oa = "G", beta_x = round(runif(k87, 0.05, 0.12), 5), se_x = 0.005, eaf_x = 0.3, se_y = 0.005, eaf_y = 0.3, n_x = 1e5, n_y = 8e4, harmonise_action = "aligned", mr_keep = TRUE)
  d87$beta_y <- round(0.2 * d87$beta_x + rnorm(k87, 0, 0.02), 5); d87$p_x <- 1e-20; d87$p_y <- 0.01; e87 <- d87; set.seed(4); e87$beta_y <- round(0.2 * e87$beta_x + rnorm(k87, 0, 0.001), 5)
  h87 <- studio_new("a087"); i87 <- 0L
  one87 <- function(d, m) { i87 <<- i87 + 1L; r <- studio_run(h87, "A", paste("B", i87), list(kind = "pair_iv", data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta"), c("ivw_mre", "egger"), idx = i87, params = list(ivw_model = m))
    cx <- pair_context(h87, list(ex = "expA", out = "outA", exName = "A", outName = paste("B", i87), folder = r$pair_folder, methods = list("ivw_mre", "egger"), ci = .95, simulated = TRUE)); k <- cx$kept; md <- cx$settings$ivw_model
    ip <- if (requireNamespace("plotly", quietly = TRUE)) interactive_pair_plots(cx) else list(); lo <- if (length(ip)) jsonlite::fromJSON(ip[[4]]$json, simplifyVector = FALSE)$data[[2]]$error_x$array[[1]] / stats::qnorm(0.975) else NA
    c(saved = cx$ce$se[cx$ce$method == "ivw_mre"], kn = .kn_fits(k, rep(TRUE, nrow(k)), md)$ivw[["se"]], ip = .ip_ivw(k$bx, k$by, k$sy, md)$se, json = lo) }
  t87 <- lapply(c("mre_floor", "mre", "fixed"), function(m) list(one87(d87, m), one87(e87, m)))
  expect("Round 134 A-087: under each of the three IVW models, with much and with little spread, the Knigge figure and the interactive plots have the standard error of the saved IVW",
    all(vapply(unlist(t87, recursive = FALSE), function(z) { v <- if (requireNamespace("plotly", quietly = TRUE)) z else z[c("saved", "kn")]; all(is.finite(v)) && all(abs(v / z[["saved"]] - 1) < 1e-6) }, TRUE)) && t87[[3]][[1]][["saved"]] < 0.5 * t87[[1]][[1]][["saved"]] && t87[[2]][[2]][["saved"]] < 0.5 * t87[[1]][[2]][["saved"]])
  js87 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); rc87 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 134 A-087: the instant IVW of the screen gets the analysis and uses its model and level; the figure script of the package carries the model; the captions name a model that is not the default",
    grepl("pv = sel.length ? quickIvw(left, pay) : null", js87, fixed = TRUE) && grepl("md === 'fixed' ? 1 : md === 'mre' ? ph : Math.max(1, ph)", js87, fixed = TRUE) && grepl("loo = quickIvw(all.filter((x) => x.id !== v.id), pay)", js87, fixed = TRUE) && grepl("simex_in = cx$simex_in, settings = cx$settings[\"ivw_model\"])", rc87, fixed = TRUE) &&
    grepl("fixed-effect model", .ivw_word("fixed"), fixed = TRUE) && identical(.ivw_word("mre_floor"), "") && identical(.ivw_word(NULL), ""))
  DBI::dbDisconnect(h87$con)
}
{
  docx91 <- function(pk, f) { x <- utils::unzip(file.path(pk$dir, f), "word/document.xml", exdir = tempfile()); trimws(gsub("<[^>]+>", "", strsplit(paste(readLines(x, warn = FALSE, encoding = "UTF-8"), collapse = ""), "</w:p>", fixed = TRUE)[[1]])) }
  row91 <- function(ex, o, p, r, mt, rev = FALSE, mv = FALSE) { x <- list(ex = ex, out = o, exName = p$exposure_label, outName = p$outcome_label, folder = r$pair_folder, methods = as.list(mt), ci = .95, pthr = 5e-8, simulated = TRUE, ledger = p$ledger, rev = rev, mv = mv, anc_x = "EUR", anc_y = "EUR"); if (mv) x$exNames <- as.list(p$exposure_labels); x }
  if (requireNamespace("BiDirectCausal", quietly = TRUE)) {
    h91 <- studio_new("a091"); study_plan_save(h91, list(kind = "bidir", aim = "", prereg = FALSE)); a91 <- pair_input("expB", "outB"); b91 <- pair_input("outB", "expB"); m91 <- c("ivw_mre", "egger"); pf91 <- list(ci_level = .95, min_f = 60)
    ra91 <- studio_run(h91, a91$exposure_label, a91$outcome_label, a91$input, m91, idx = 1L, params = pf91); rb91 <- studio_run(h91, b91$exposure_label, b91$outcome_label, b91$input, m91, idx = 2L, params = pf91)
    P91 <- list(row91("expB", "outB", a91, ra91, m91), row91("outB", "expB", b91, rb91, m91, rev = TRUE)); res91 <- bidir_cml_run(h91, P91)[[1]]; ui_state_set(h91$con, "pairs", P91)
    f91 <- function(d) d[d$mr_keep & (d$beta_x / d$se_x)^2 >= 60, ]; n91 <- length(union(f91(a91$input$data)$variant_id, f91(b91$input$data)$variant_id)); all91 <- length(union(a91$input$data$variant_id, b91$input$data$variant_id))
    expect("Round 134 A-098: bidirectional MR-cML uses the variants the two pairs used: those below the minimum F of the settings are left out", res91$variants[1] == n91 && n91 < all91)
    pk91 <- build_package(h91, c("text", "strobe"), 140); tx91 <- docx91(pk91, "draft_methods_results_limitations.docx"); sb91 <- paste(docx91(pk91, "strobe_mr_checklist.docx"), collapse = " ")
    expect("Round 134 A-091: with bidirectional MR-cML in the study no sentence says that it was not run; the Limitations and the Steiger sentence name it, and Methods give its package",
      !any(grepl("LHC-MR) were not run|where it ran", tx91)) && any(grepl("modelled at once with bidirectional MR-cML", tx91, fixed = TRUE)) && any(grepl("(reverse MR) and by bidirectional MR-cML", tx91, fixed = TRUE)) && any(grepl("BiDirectCausal (commit b463ff1062)", tx91, fixed = TRUE)) &&
      identical(substr(PIN_BIDIRECTCAUSAL, 1, 10), "b463ff1062") && identical(substr(PIN_MRCML, 1, 10), "58a3481976") && identical(substr(PIN_MRCD, 1, 10), "11ca095990") && grepl("were not run", bidir_limits_text(), fixed = TRUE))
    expect("Round 134 A-092: the checklist of a bidirectional study names bidirectional MR-cML and its package and counts both directions as the examination of direction",
      grepl("Sensitivity analyses: MR-Egger, bidirectional MR-cML", sb91, fixed = TRUE) && grepl("BiDirectCausal (commit b463ff1062)", sb91, fixed = TRUE) && grepl("Each pair was estimated in both directions (bidirectional MR), also jointly with bidirectional MR-cML", sb91, fixed = TRUE) && !grepl("No direction test was run", sb91, fixed = TRUE))
    DBI::dbDisconnect(h91$con)
  }
  h92 <- studio_new("a092"); p92 <- mv_pair_input(c("expA", "expB"), "outA"); M92 <- c("mvivw", "mvegger"); r92 <- studio_run(h92, p92$exposure_label, p92$outcome_label, p92$input, M92, idx = 1L); w92 <- row91(c("expA", "expB"), "outA", p92, r92, M92, mv = TRUE); ui_state_set(h92$con, "pairs", list(w92))
  c92 <- mv_context(h92, w92); s92 <- strobe_rows(list(c92), report_text(list(c92), "x"), list(kind = "multi"), c("report", "strobe")); g92 <- function(k) s92$provides[s92$item == k]
  expect("Round 134 A-092: the checklist of a purely multivariable study names the design, has no sentence on univariable estimates or their scatter plot, and has the MVMR-Egger intercept, the conditional F and an ancestry sentence that reads",
    grepl("two-sample multivariable", g92("1"), fixed = TRUE) && grepl("^Two-sample multivariable MR", g92("4a")) && !any(grepl("nivariable", c(g92("6a"), g92("6b"), g92("11a"), g92("11d")))) && !grepl("scatter", g92("11a")) && grepl("MVMR-Egger intercept", g92("7"), fixed = TRUE) && grepl("MVMR-Egger intercept", g92("12a"), fixed = TRUE) &&
    grepl("conditional F", g92("7"), fixed = TRUE) && !grepl("not reported", paste(g92("17"), g92("10d-i"))) && !grepl("not answered", g92("10d-ii"), fixed = TRUE))
  l92 <- function(m) { z <- c92; z$methods <- m; z$q <- list(modifyList(as.list(z$q[[1]]), list(p = 1e-4))); paste(unlist(report_text(list(z), "x")$limitations), collapse = " ") }
  expect("Round 134 A-093: the multivariable limitation on heterogeneity points to other methods only when they were run", grepl("no pleiotropy-robust multivariable method", l92("mvivw"), fixed = TRUE) && !grepl("no pleiotropy-robust", l92(M92), fixed = TRUE) && grepl("other multivariable methods that were run", l92(M92), fixed = TRUE))
  DBI::dbDisconnect(h92$con)
  expect("Round 134 A-094: the implied standard deviation is written without padding blanks and without an exponent", grepl("of about 4 rather than 1", .implied_unit_text(list(implied_sd = 3.98)), fixed = TRUE) && grepl("of about 100 rather", .implied_unit_text(list(implied_sd = 99.96)), fixed = TRUE))
  sf97 <- tempfile(fileext = ".R"); writeLines("seed <- 4711L; CORES <- 2L", sf97)
  expect("Round 134 A-097: the seed of an analysis across pairs does not depend on the number of the pair, and a script that exists keeps its seed; all five methods use it",
    .across_seed("cause", "P01_A__to__B") == .across_seed("cause", "P07_A__to__B") && .across_seed("cause", "P01_A__to__B", sf97) == 4711L &&
    all(vapply(c("cause", "mrlap", "mrapss", "lhcmr", "bidir"), function(m) any(grepl(".across_seed(", readLines(file.path(args_dir, paste0(m, "_core.R")), warn = FALSE), fixed = TRUE)), TRUE)))
  d99 <- c(X1 = "ieu-a-2", Y1 = "ieu-a-7", Y2 = "ieu-a-7", X2 = "ieu-a-2"); for (n in names(d99)) { q <- file.path(library_dir(), paste0("a099 ", n)); dir.create(q, recursive = TRUE, showWarnings = FALSE); writeLines(jsonlite::toJSON(list(name = n, source = list(type = "opengwas", id = d99[[n]])), auto_unbox = TRUE), file.path(q, "recipe.json")) }
  i99 <- function(n) paste0("lib:a099 ", n); b99 <- bidir_pairs(list(list(p = list(ex = i99("X1"), out = i99("Y1"))), list(p = list(ex = i99("Y2"), out = i99("X2"))), list(p = list(ex = "expA", out = "outA")))); unlink(file.path(library_dir(), paste0("a099 ", names(d99))), recursive = TRUE)
  expect("Round 134 A-099: the forward and the reverse pair of an OpenGWAS study, with separate downloads of the same two datasets, are matched for the report", identical(b99, list(c(1L, 2L))))
  grDevices::pdf(NULL, width = 4, height = 2); grDevices::dev.control(displaylist = "enable"); draw_pal_forest(data.frame(set = c("Primary: dropped when the minor allele frequency is above 0.42", "All palindromic variants dropped"), variants = c(28, 25), ivw = 0.2, ci_lower = 0.1, ci_upper = 0.3, scale = "log_or")); r100 <- grDevices::recordPlot()[[1]]; grDevices::dev.off()
  a100 <- unlist(lapply(Filter(function(z) identical(z[[2]][[1]]$name, "C_axis"), r100), function(z) Filter(is.character, as.list(z[[2]])[-1])))
  expect("Round 134 A-100: a long label of the palindromic figure takes at most two lines", any(grepl("palindromic", a100)) && max(lengths(strsplit(a100, "\n", fixed = TRUE))) <= 2L)
}
{
  aw108 <- list(review = "awaiting review"); rv108 <- list(review = "reviewed"); r108 <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 134 A-108: Methods say that the analyst reviewed the outlier choice only when every choice was reviewed, as the Results text does",
    identical(outlier_methods_text(list(rv108, rv108)), OUTLIER_METHODS_TEXT) && grepl("not yet reviewed by the analyst", outlier_methods_text(list(aw108)), fixed = TRUE) && !grepl("The analyst reviewed", outlier_methods_text(list(aw108)), fixed = TRUE) && grepl("reviewed the choice in 1 of 2 pairs", outlier_methods_text(list(aw108, rv108)), fixed = TRUE) && !grepl("outl = OUTLIER_METHODS_TEXT", r108, fixed = TRUE))
  h109 <- studio_new("a109"); p109 <- pair_input("expA", "outA"); r109 <- studio_run(h109, p109$exposure_label, p109$outcome_label, p109$input, "ivw_mre", idx = 1L); ui_state_set(h109$con, "pairs", list(list(ex = "expA", out = "outA", exName = p109$exposure_label, outName = p109$outcome_label, folder = r109$pair_folder, methods = list("ivw_mre"), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = p109$ledger)))
  s109 <- function() { pk <- build_package(h109, "strobe", 140); x <- utils::unzip(file.path(pk$dir, "strobe_mr_checklist.docx"), "word/document.xml", exdir = tempfile()); gsub("<[^>]+>", "", paste(readLines(x, warn = FALSE, encoding = "UTF-8"), collapse = "")) }
  a109 <- s109(); ui_state_set(h109$con, "power", list(text = "The power to detect an odds ratio of 1.2 was 80%.")); b109 <- s109(); DBI::dbDisconnect(h109$con)
  expect("Round 134 A-109: STROBE-MR 4b points to the power calculation of the study when there is one, and never says that MR Studio has none", grepl("No power calculation was made: add one if needed", a109, fixed = TRUE) && grepl("The power calculation made in MR Studio is in the draft Methods", b109, fixed = TRUE) && !grepl("No power calculation", b109, fixed = TRUE))
}
{
  js110 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-110: the Results tile names the IVW model of the pair's settings, not always random effects", grepl("ivw_model || 'mre_floor'] || 'IVW' : MSHORT(m);", js110, fixed = TRUE) && grepl("fixed: 'IVW, fixed effect'", js110, fixed = TRUE) && grepl("esc(modelTxt(iv.method, pay))", js110, fixed = TRUE) && !grepl("MODEL_TXT", js110, fixed = TRUE))
  h111 <- studio_new("a111"); a111 <- pair_input("expA", "outA"); m111 <- c("ivw_mre", "egger", "wm", "mode", "presso", "radial", "radegger", "cook", "studres", "raps", "divw", "conmix", "lasso", "steiger", "loo")
  sp111 <- function(par) list(list(ex = "expA", out = "outA", methods = as.list(m111), pthr = 5e-8, params = par)); pr111 <- protocol_write(h111, sp111(list(ci_level = 0.95, min_f = 0, ivw_model = "mre_floor"))); ln111 <- readLines(file.path(h111$dir, unlist(pr111$files)[1]), warn = FALSE)
  dv111 <- function(par) { r <- studio_run(h111, a111$exposure_label, a111$outcome_label, a111$input, m111, idx = 1L, params = par); q <- list(ex = "expA", out = "outA", exName = a111$exposure_label, outName = a111$outcome_label, folder = r$pair_folder, methods = as.list(m111), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = a111$ledger); deviation_rows(h111, list(pair_context(h111, q))) }
  d0 <- dv111(list(ci_level = 0.95, min_f = 0, ivw_model = "mre_floor")); d1 <- dv111(list(ci_level = 0.95, min_f = 30, ivw_model = "fixed", nboot = 300L))
  expect("Round 134 A-111: a run with the planned settings has no deviation from the plan, for 15 methods", nrow(d0) == 0L && any(grepl("all other settings at the defaults", ln111, fixed = TRUE)) && any(grepl("IVW (multiplicative random effects), MR-Egger", ln111, fixed = TRUE)))
  expect("Round 134 A-111: a changed IVW model, minimum F or number of bootstrap samples after the plan is a deviation, with the planned and the used value", nrow(d1) == 3L && setequal(paste(d1$planned, d1$done), c("Multiplicative random effects (standard) Fixed effect", "0 30", "1000 300")) && grepl("Deviations from it (3)", deviation_text(protocol_get(h111), d1), fixed = TRUE))
  l111 <- protocol_lines(h111, sp111(list(ci_level = 0.95, min_f = 10, ivw_model = "fixed")), list(), "now")
  expect("Round 134 A-111: the plan names the IVW model and every setting that is not at its default", any(grepl("methods: IVW (fixed effect), MR-Egger", l111, fixed = TRUE)) && any(grepl("settings changed from the defaults: .*= 10; all others at the defaults", l111)) && !any(grepl("random effects", l111, fixed = TRUE)))
  DBI::dbDisconnect(h111$con)
}
{
  h112 <- studio_new("a112"); ev112 <- list(); go112 <- function(m) { ev112 <<- list(); BG_ACTIONS$run_pair(h112, list(i = 0, ex = "expA", out = "outB", methods = as.list(m), params = list(ci_level = 0.95)), function(t, ...) ev112[[length(ev112) + 1L]] <<- c(list(t = t), list(...))); Filter(function(x) x$t == "pair_done", ev112)[[1]] }
  a112 <- list(go112(c("ivw_mre", "egger")), go112(c("ivw_mre", "wm")), go112(c("ivw_mre", "wm", "egger")), go112(c("ivw_mre", "egger")), go112(c("ivw_mre", "egger")))
  expect("Round 134 A-112: a pair can be run any number of times with other methods, without a word about changed files", all(vapply(a112, function(e) isTRUE(e$ok) && identical(e$user_note, ""), NA)) && all(manifest_check(h112$dir)$status[startsWith(manifest_check(h112$dir)$relative_path, "03_pairs/")] == "ok"))
  expect("Round 134 A-115: a method that is no longer chosen is not in the results; the same choice again is reused", setequal(unlist(a112[[4]]$payload$methods_run), c("ivw_mre", "egger")) && !isTRUE(a112[[4]]$reused) && isTRUE(a112[[5]]$reused))
  d112 <- list.dirs(file.path(h112$dir, "03_pairs"), recursive = FALSE)[1]; cat("# my note\n", file = file.path(d112, "02_scripts", "01_ivw_mre.R"), append = TRUE); b112 <- go112(c("ivw_mre", "egger"))
  k112 <- function(f, x) any(vapply(list.files(file.path(h112$dir, "archive"), pattern = f, recursive = TRUE, full.names = TRUE), function(z) any(readLines(z, warn = FALSE) == x), NA))
  expect("Round 134 A-112: after a script was edited outside MR Studio the pair runs, the edited script is in archive/ and the run log says so", isTRUE(b112$ok) && k112("01_ivw_mre[.]R$", "# my note") && !any(readLines(file.path(d112, "02_scripts", "01_ivw_mre.R")) == "# my note") && grepl("Changed outside MR Studio: 02_scripts/01_ivw_mre.R. Your version is kept in archive/run_", b112$user_note %||% "", fixed = TRUE))
  cat("mine\n", file = file.path(d112, "01_data", "harmonised_data.csv"), append = TRUE); c112 <- go112(c("ivw_mre", "egger"))
  expect("Round 134 A-114: an edited harmonised_data.csv is copied to archive/ before it is written again", isTRUE(c112$ok) && k112("harmonised_data[.]csv$", "mine") && !any(readLines(file.path(d112, "01_data", "harmonised_data.csv")) == "mine"))
  j112 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-112: the sentence about changed files is written in the run log", grepl("if (m.user_note) r.log.push('Pair ' + (m.i + 1) + ': ' + m.user_note)", j112, fixed = TRUE))
  # A-113: a copy that fails (here: a file stands where the archive folder should be) must not remove the originals
  p113 <- file.path(tempfile("a113"), "03_pairs", "P01_A__to__B"); dir.create(file.path(p113, "04_tables"), recursive = TRUE); writeLines("method,estimate", file.path(p113, "04_tables", "ivw_mre_estimates.csv")); writeLines("x", file.path(dirname(dirname(p113)), "archive"))
  m113 <- tryCatch({ suppressWarnings(archive_pair_outputs(dirname(dirname(p113)), p113)); "nothing said" }, error = conditionMessage)
  expect("Round 134 A-113: earlier files that cannot be copied to archive/ stay where they are, with a plain reason", file.exists(file.path(p113, "04_tables", "ivw_mre_estimates.csv")) && grepl("could not be copied", m113, fixed = TRUE))
  DBI::dbDisconnect(h112$con)
}
{
  h116 <- studio_new("a116"); ev116 <- list(); act116 <- function(nm, a) { ev116 <<- list(); BG_ACTIONS[[nm]](h116, a, function(t, ...) ev116[[length(ev116) + 1L]] <<- c(list(t = t), list(...))); Filter(function(x) grepl("done", x$t), ev116)[[1]] }
  m116 <- c("ivw_mre", "egger", "wm", "presso", "radial", "cook"); p1 <- list(ci_level = 0.95); p2 <- list(ci_level = 0.9, min_f = 30, ivw_model = "fixed"); main116 <- function(p, m = m116) act116("run_pair", list(i = 0, ex = "expA", out = "outA", methods = as.list(m), params = p))
  f116 <- main116(p1)$folder; act116("run_outliers", list(folder = f116, ex = "expA", out = "outA", params = p1)); id116 <- pair_input("expA", "outA")$input$data$variant_id[1:2]
  set116 <- function(p) act116("run_sens", list(folder = f116, ex = "expA", out = "outA", remove = as.list(id116), methods = list("ivw_mre", "egger"), params = p, why = "chosen by you")); invisible(set116(p1))
  cx116 <- function() pair_context(h116, ui_state_get(h116$con, "pairs")[[1]]); c1 <- cx116(); invisible(main116(p1, c(m116, "mode"))); c1b <- cx116(); e2 <- main116(p2); c2 <- cx116(); t2 <- paste(unlist(report_text(list(c2))), collapse = "\n")
  expect("Round 134 A-116: the sets and the outlier analysis stay with the main result while only a method is added", length(c1$sens_all) == 2L && !is.null(c1$outl) && length(c1b$sens_all) == 2L && !is.null(c1b$outl))
  expect("Round 134 A-116: after the pair ran again with other settings they are not compared with the new result, and the screen and the package are told", !length(c2$sens_all) && is.null(c2$outl) && length(c2$sens_old$folders) == 2L && isTRUE(c2$sens_old$outlier) && !grepl("Sensitivity analysis for|Cook's distance set was adopted", t2) &&
    all(vapply(e2$sens, function(x) isTRUE(x$old), NA)) && isTRUE(e2$outliers[[1]]$old) && any(grepl("not used. .*earlier run of pair 1 with other data, settings or versions of the methods", pkg_pair_lines(list(c2)))))
  s2 <- set116(p1); y2 <- pair_settings(h116$dir, s2$rec$folder); c3 <- cx116()
  expect("Round 134 A-117: a set runs with the settings of the main run of its pair, not with those on the screen, and is current again", isTRUE(s2$ok) && y2$ci_level == 0.9 && y2$min_f == 30 && identical(y2$ivw_model, "fixed") && length(c3$sens_all) == 1L && length(c3$sens_old$folders) == 1L)
  invisible(main116(p1)); c4 <- cx116()
  expect("Round 134 A-116: with the first settings again the outlier analysis is current again, and the set of the other run is not", !is.null(c4$outl) && length(c4$sens_all) == 1L && identical(c4$sens_all[[1]]$kind, "outlier"))
  j116 <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-116: Results and Review instruments name the sets of an earlier run", grepl("x.parent === folder && !x.old", j116, fixed = TRUE) && lengths(regmatches(j116, gregexpr("oldSetsNote(pair)", j116, fixed = TRUE))) == 3L && grepl("setsTake([].concat(m.sens)", j116, fixed = TRUE))
  DBI::dbDisconnect(h116$con)
}
f140 <- function(b) { grDevices::pdf(NULL, width = 7, height = 5); grDevices::dev.control(displaylist = "enable"); on.exit(grDevices::dev.off()); lf <- data.frame(id = paste0("rs", 1:4), wr = c(-.13, -.05, .1, .26), wr_se = c(.15, .1, .2, .27))
  .draw_funnel(lf, list(list(name = "IVW", col = "#2b3fc7", lty = 1, b = -.05), list(name = "MR-Egger", col = "#b8590b", lty = 2, b = b))); dl <- grDevices::recordPlot()[[1]]; nm <- vapply(dl, function(z) as.character(z[[2]][[1]]$name %||% "")[1], "")
  w <- dl[[which(nm == "C_plot_window")[1]]][[2]]; k <- unlist(lapply(dl[nm == "C_text"], function(z) Filter(is.character, z[[2]]))); list(x = as.numeric(w[[2]]), key = k) }
local({
  ap <- function(id, d, p = list()) { f <- tempfile("p161-"); dir.create(f); AD <- param_adapters(); i <- materialise_pair(f, list(list(adapter = AD[[id]], input = list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = "log_or", data = d), params = p)), 1L)
    invisible(utils::capture.output(run_in_dir(f, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i[[id]]$script_file), envir = new.env(parent = globalenv()))))))); c(read_method_results(f, id), list(sc = readLines(file.path(f, "02_scripts", i[[id]]$script_file)))) }
  mk <- function(bx, sx, by, sy, n) data.frame(variant_id = sprintf("1:%d:A:G", seq_along(bx) * 1000), ea = "A", oa = "G", beta_x = bx, se_x = sx, eaf_x = .3, beta_y = by, se_y = sy, eaf_y = .3, p_x = 1e-20, p_y = 2 * pnorm(-abs(by / sy)), n_x = n, n_y = n, harmonise_action = "aligned", mr_keep = TRUE)
  e <- new.env(); utils::data("T2D_FG", package = "MRcML", envir = e); g <- e$T2D_FG; a <- tryCatch(ap("cml", mk(g$b_exp, g$se_exp, g$b_out, g$se_out, 46186), list(cml_dp = "ma")), error = function(z) z)
  if (inherits(a, "error")) cat("   ", conditionMessage(a), "\n")
  expect("Round 134 A-161: MR-cML gives the published result on the example data of its authors (2.111, SE 0.246; one starting point gave 1.49)", !inherits(a, "error") && abs(a$estimates$estimate[1] - 2.1108) < .025 && abs(a$estimates$se[1] - .24558) < .025)
  P <- c(param_adapters()$cml$params, param_adapters()$mvcml$params)
  expect("Round 134 A-161: the starting points of MR-cML and MVMR-cML are settings, used by the scripts, and the bidirectional fit has them too", isTRUE(P$cml_starts$default >= 10) && isTRUE(P$cml_pert_starts$default >= 3) && isTRUE(P$mv_cml_starts$default >= 5) &&
    any(grepl("random_start = cml_starts, random_start_pert = cml_pert_starts", a$sc, fixed = TRUE)) && sum(grepl("random_start = STARTS", bidir_cml_script("P01", "P02", "A", "B", 1L, 5e-8), fixed = TRUE)) == 2L)
  set.seed(162); k <- 120; b <- rnorm(k, 0, .012); sx <- rep(.006, k); sy <- rep(.012, k); w <- mk(b + rnorm(k, 0, sx), sx, .6 * b + rnorm(k, 0, sy), sy, 1e5); pl <- function(t) sum((w$beta_y - t * w$beta_x)^2 / (sy^2 + t^2 * sx^2)); o <- optimize(pl, c(-3, 3), tol = 1e-10)
  m <- ap("maxlik", w); m2 <- ap("maxlik", w, list(ml_psi = .4)); pl2 <- function(t) sum((w$beta_y - t * w$beta_x)^2 / (sy^2 + t^2 * sx^2 - 2 * t * .4 * sx * sy)); o2 <- optimize(pl2, c(-3, 3), tol = 1e-10)
  expect("Round 134 A-162: maximum likelihood reaches the maximum with many weak variants, also with correlated errors", abs(m$estimates$estimate[1] - o$minimum) < .1 * m$estimates$se[1] && abs(m2$estimates$estimate[1] - o2$minimum) < .1 * m2$estimates$se[1])
  dg <- function(x) x$diagnostics$note[x$diagnostics$name == "ml_maximum"]; mn <- method_notes(list(maxlik = list(list(method_name = "Maximum likelihood", estimate = 1, se = 1, ci_lower = 0, estimand = "causal_effect"))), list(maxlik = list(list(name = "ml_maximum", note = "the estimate is 2 standard errors away from the maximum of the likelihood (3): the fit did not converge"))))
  expect("Round 134 A-162: the maximum is checked in the script, and a fit that did not converge is named with the results", identical(dg(m), "the fit reached the maximum of the likelihood") && length(mn) == 1L && grepl("did not converge", mn[[1]]$text))
  # saved results of an earlier version
  h <- studio_new("Round 134 outdated"); I <- list(kind = "pair_iv", data = w, exposure_id = "lib:none", outcome_id = "lib:none2", outcome_scale = "log_or", exposure_scale = "beta"); r <- studio_run(h, "Exposure O", "Outcome O", I, c("ivw_mre", "maxlik"), idx = 1L)
  pd <- file.path(h$dir, "03_pairs", r$pair_folder); p1 <- .pair_payload_build(h$dir, r$pair_folder); f <- Sys.glob(file.path(pd, "02_scripts", "[0-9]*_maxlik.R")); l <- readLines(f); old <- sub("[maxlik 1.1.3]", "[maxlik 1.1.1]", l, fixed = TRUE); writeLines(old, f); p2 <- .pair_payload_build(h$dir, r$pair_folder)
  gs <- function(id, v) { q <- tempfile("g163-"); dir.create(file.path(q, "02_scripts"), recursive = TRUE); writeLines(c(sprintf("# Method   : GSMR  [gsmr %s]", v), sprintf("EXPOSURE_ID <- \"%s\"; OUTCOME_ID <- \"%s\"; SCALE <- \"beta\"", id, id)), file.path(q, "02_scripts", "03_gsmr.R")); if (exists("outdated_results")) outdated_results(q, "gsmr") else NULL }
  expect("Round 134 A-163: a result saved by a version with a corrected fault is marked as outdated, in the payload and in the report text, and a new one is not", identical(old == l, !grepl("[maxlik", l, fixed = TRUE)) && is.null(p1$outdated) && identical(unlist(p2$outdated$methods), "Maximum likelihood") && grepl("OUTDATED", .method_notes_txt(p2)) && !grepl("OUTDATED", .method_notes_txt(p1)))
  expect("Round 134 A-163: GSMR is outdated only when the data are not known to be European", is.null(gs("demo:a", "1.1.2")) && !is.null(gs("lib:not there", "1.1.2")) && is.null(gs("lib:not there", "1.1.3")))
  j <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); expect("Round 134 A-163: the study says so when it is opened and on Results", grepl("Some saved results are outdated", j, fixed = TRUE) && grepl(">OUTDATED</span>", j, fixed = TRUE) && grepl("pay.outdated ? 'some results were saved with a fault", j, fixed = TRUE))
  expect("Round 134 A-164: bootstrap MR-Egger draws 10,000 samples, because its estimate itself is a mean over the samples", identical(as.integer(param_adapters()$egger_boot$params$eb_nboot$default), 10000L))
  DBI::dbDisconnect(h$con)
})
local({
  ap <- function(id, d, par) { A <- param_adapters()[[id]]; f <- tempfile("p"); dir.create(f); on.exit(unlink(f, recursive = TRUE)); I <- list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = "beta", data = d); i <- materialise_pair(f, list(list(adapter = A, input = I, params = par)), 1L); run_in_dir(f, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i[[id]]$script_file), envir = new.env(parent = globalenv()))))); read_method_results(f, id) }
  mk <- function(bx, sx, by, sy, n) data.frame(variant_id = sprintf("1:%d:A:G", seq_along(bx) * 1000), ea = "A", oa = "G", beta_x = bx, se_x = sx, eaf_x = .3, beta_y = by, se_y = sy, eaf_y = .3, p_x = 1e-20, p_y = .5, n_x = n, n_y = n, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  P <- c(param_adapters()$cml$params, param_adapters()$mvcml$params); b <- unlist(strsplit(paste(bidir_cml_script("P01", "P02", "A", "B", 1L, 5e-8), collapse = "\n"), "\n", fixed = TRUE)); j <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-180: 3 extra starting points for a perturbation (5 for MVMR-cML), the same in the bidirectional fit, and the time estimate says so", P$cml_pert_starts$default == 3L && P$mv_cml_starts$default == 5L && P$cml_starts$default >= 10L && any(b == "PERT_STARTS <- 3L   # the same for each perturbation") && grepl("cml: 0.53 * k * 4 * (1 + k / 300), mvcml: 0.47 * k * K * 6 * Math.pow(", j, fixed = TRUE) && grepl("each perturbation from 0 and 3", BIDIR_CML_METHODS_TEXT))
  if (all(vapply(c("BiDirectCausal", "MRcML", "MRCD"), requireNamespace, TRUE, quietly = TRUE))) { suppressPackageStartupMessages({ library(MRcML); library(MRCD) }); e <- new.env(parent = globalenv()); i <- grep("^PERT_STARTS|^own <-|^own[$]mr_cML_DP <-|^BiDirMRcML <-", b); eval(parse(text = b[i]), e); set.seed(3); k <- 12; bx <- stats::rnorm(2 * k, 0, .05); bx[-(1:k)] <- bx[-(1:k)] / 20; by <- .2 * bx + c(rep(0, k), stats::rnorm(k, 0, .05)); s <- rep(.004, 2 * k); x <- bx + stats::rnorm(2 * k, 0, s); y <- by + stats::rnorm(2 * k, 0, s)
    n <- 0L; got <- integer(); f0 <- e$own$mr_cML_DP; e$own$mr_cML_DP <- function(...) { got <<- c(got, list(...)$random_start_pert); f0(...) }; r <- suppressWarnings(e$BiDirMRcML(x, y, s, s, 5e4, 5e4, sig.cutoff = 5e-8, num_pert = 10, random_start = 2, random.seed = 1)); r0 <- suppressWarnings(BiDirectCausal::BiDirMRcML(x, y, s, s, 5e4, 5e4, sig.cutoff = 5e-8, num_pert = 10, random_start = 2, random.seed = 1))
    expect("Round 134 A-180: the bidirectional script goes through its own rule for the perturbations, and with the same points it gives the numbers of the package", length(got) == 4L && isTRUE(all.equal(r$XtoY.est.S.DP, r0$XtoY.est.S.DP)) && isTRUE(all.equal(r$YtoX.se.S.DP, r0$YtoX.se.S.DP))) }
  e <- new.env(); if (requireNamespace("MRcML", quietly = TRUE)) { utils::data("T2D_FG", package = "MRcML", envir = e); z <- e$T2D_FG; h <- ap("cml", mk(z$b_exp, z$se_exp, z$b_out, z$se_out, 46186), list(cml_pert = 50L))
    expect("Round 134 A-180: with data that need more starting points the default gives the result of many points (about 1.9; a start from 0 only gave 1.1)", abs(h$estimates$estimate[1] - 1.9) < .4) }
})
local({
  # A-190: texts
  rl <- .rad_leg(list(settings = list(weights = 3), estimates = list(), diagnostics = list(), variants = list()))
  expect("Round 134 A-190: the caption of the radial plot names the weights once", lengths(regmatches(paste(rl, collapse = ""), gregexpr("first-order weights", paste(rl, collapse = ""), fixed = TRUE))) == 1L)
  expect("Round 134 A-190: a result from one starting point is not described as searched from more, and the bootstrap setting names its own default", grepl("one starting point", .cml_starts_txt(NULL, NULL)) && grepl("0 and 10 random", .cml_starts_txt(10, 3)) && grepl("10,000", paste(unlist(param_adapters()$egger_boot$params$eb_nboot), collapse = " ")))
  j <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); expect("Round 134 A-190: two remarks about the proxies of one exposure are joined without broken brackets", grepl("t.slice(2, -1).replace(/\\) \\(/g, '; ')", j, fixed = TRUE))
  # A-191: MR-PRESSO with too few simulated datasets
  f <- tempfile("p191-"); dir.create(f); set.seed(191); k <- 24; b <- stats::runif(k, .05, .12); y <- .3 * b + stats::rnorm(k, 0, .008); y[1] <- y[1] + .06; d <- data.frame(variant_id = paste0("rs", 1:k), ea = "A", oa = "G", beta_x = b, se_x = .004, eaf_x = .3, beta_y = y, se_y = .008, eaf_y = .3, p_x = 1e-20, p_y = .01, n_x = 1e5, n_y = 1e5, harmonise_action = "aligned", mr_keep = TRUE)
  i <- materialise_pair(f, list(list(adapter = param_adapters()$presso, input = list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = "beta", data = d), params = list(nbdist = 500L))), 1L)
  invisible(utils::capture.output(run_in_dir(f, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i$presso$script_file), envir = new.env(parent = globalenv())))))))
  g <- read_method_results(f, "presso")$diagnostics; nt <- g$note[g$name == "presso_borderline"]
  expect("Round 134 A-191: an outlier whose P value cannot be told from the threshold with so few simulated datasets is named", length(nt) == 1L && grepl("too few", nt) && grepl("rs1", nt))
})
local({
  P1 <- param_adapters(); MR <- function(f) getExportedValue("MendelianRandomization", f)
  sc <- function(id, I, par = list()) { f <- tempfile("p"); dir.create(f); on.exit(unlink(f, recursive = TRUE)); i <- materialise_pair(f, list(list(adapter = P1[[id]], input = I, params = par)), 1L); e <- new.env(parent = globalenv()); invisible(utils::capture.output(run_in_dir(f, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i[[id]]$script_file), envir = e)))))); r <- read_method_results(f, id); r$seed <- e$seed; r }
  same <- function(r, est, se, lo, hi, p, tol = 1e-9) { e <- r$estimates[r$estimates$estimand != "pleiotropy_intercept", ]; all(abs(c(e$estimate - est, e$se - se, e$ci_lower - lo, e$ci_upper - hi)) < tol) && all(abs(e$p - p) <= 1e-6 * pmax(p, 1e-300) + 1e-300) }
  I <- mv_pair_input(c("expA", "expB"), "outA")$input; d <- I$data; inp <- MR("mr_mvinput")(bx = as.matrix(d[, c("beta_x_1", "beta_x_2")]), bxse = as.matrix(d[, c("se_x_1", "se_x_2")]), by = d$beta_y, byse = d$se_y); q <- function(x) suppressWarnings(x)
  f <- q(MR("mr_mvivw")(inp)); expect("Round 134 T1: MVMR-IVW has the standard errors, intervals and P values of the package", same(sc("mvivw", I), f@Estimate, f@StdError, f@CILower, f@CIUpper, f@Pvalue))
  f <- q(MR("mr_mvegger")(inp, orientate = 1)); r <- sc("mvegger", I); i <- r$estimates[r$estimates$estimand == "pleiotropy_intercept", ]
  expect("Round 134 T5: MVMR-Egger and its intercept agree with the package in every column", same(r, f@Estimate, f@StdError.Est, f@CILower.Est, f@CIUpper.Est, f@Pvalue.Est) && max(abs(c(i$estimate - f@Intercept, i$se - f@StdError.Int, i$p - f@Pvalue.Int))) < 1e-9)
  r <- sc("mvmedian", I); f <- q(MR("mr_mvmedian")(inp, iterations = 10000, seed = r$seed)); expect("Round 134 T5: MVMR median: the estimate is that of the package and the bootstrap error agrees with it", max(abs(r$estimates$estimate - f@Estimate)) < 1e-8 && max(abs(r$estimates$se / f@StdError - 1)) < .1)
  f <- q(MR("mr_mvlasso")(inp, orientate = 1)); expect("Round 134 T5: MVMR-Lasso agrees with the package in every column", same(sc("mvlasso", I), f@Estimate, f@StdError, f@CILower, f@CIUpper, f@Pvalue))
  r <- sc("mvivwme", I); f <- q(MR("mr_mvivwme")(inp, seed = r$seed)); expect("Round 134 T5: MVMR-IVW with measurement error agrees with the package in every column", same(r, f@Estimate, f@StdError, f@CILower, f@CIUpper, f@Pvalue))
  f <- q(MR("mr_mvgmm")(inp, nx = c(max(d$n_x_1), max(d$n_x_2)), ny = max(d$n_y))); expect("Round 134 T5, Round 139 A-590: MVMR GMM minimises the function of the package further than the package does; its results lie within a quarter of a standard error", {
    N <- c(max(d$n_x_1), max(d$n_x_2)); ny <- max(d$n_y); n <- nrow(d); bx <- as.matrix(d[, c("beta_x_1", "beta_x_2")]); sx <- as.matrix(d[, c("se_x_1", "se_x_2")]); ax <- 1 / (sweep(sx^2, 2, N, "*") + bx^2); ay <- 1 / (ny * d$se_y^2 + d$beta_y^2)
    V <- function(a, b) ((a == b) - sum(sqrt(ax[, a] * ax[, b]) * bx[, a] * bx[, b])) / sqrt(ax[, a] * ax[, b]) / sqrt((N[a] - n + 1) * (N[b] - n + 1)); Q <- function(t) sum((d$beta_y - drop(bx %*% t))^2 / ((1 - sum(ay * d$beta_y^2)) / ay / (ny - n + 1) + t[1]^2 * V(1, 1) + t[2]^2 * V(2, 2) + 2 * t[1] * t[2] * V(1, 2)))
    k <- q(MR("mr_mvgmm")(inp, nx = N, ny = ny, robust = FALSE)); z <- sc("mvgmm", I, list(mv_gmm_robust = "plain"))$estimates$estimate; e <- sc("mvgmm", I)$estimates
    abs(Q(k@Estimate) / k@Heter.Stat[1] - 1) < 1e-6 && Q(z) < Q(k@Estimate) && max(abs(c(e$estimate - f@Estimate, e$ci_lower - f@CILower, e$ci_upper - f@CIUpper) / f@StdError)) < .25 && max(abs(e$se / f@StdError - 1)) < .02 })
  u <- pair_input("expA", "outA")$input; d <- u$data[u$data$mr_keep, ]; mi <- MR("mr_input")(bx = d$beta_x, bxse = d$se_x, by = d$beta_y, byse = d$se_y); u$data <- d
  f <- MR("mr_ivw")(mi, robust = TRUE, penalized = FALSE); expect("Round 134 T6: robust IVW agrees with the package in every column", same(sc("robust_ivw", u), f@Estimate, f@StdError, f@CILower, f@CIUpper, f@Pvalue))
  f <- MR("mr_maxlik")(mi); r <- sc("maxlik", u); expect("Round 134 T6: maximum likelihood has the standard error of the package", abs(r$estimates$se / f@StdError - 1) < 1e-3)
  w <- TwoSampleMR::mr_weighted_mode(d$beta_x, d$beta_y, d$se_x, d$se_y, utils::modifyList(TwoSampleMR::default_parameters(), list(nboot = 4000))); r <- sc("mode", u, list(nboot = 4000L))$estimates
  expect("Round 134 T3: weighted mode: the estimate is that of TwoSampleMR, the bootstrap error agrees with it, and P comes from the t distribution", abs(r$estimate - w$b) < 1e-9 && abs(r$se / w$se - 1) < .1 && abs(r$p / (2 * stats::pt(-abs(r$estimate / r$se), nrow(d) - 1)) - 1) < 1e-6)
  w <- TwoSampleMR::mr_weighted_median(d$beta_x, d$beta_y, d$se_x, d$se_y, utils::modifyList(TwoSampleMR::default_parameters(), list(nboot = 4000))); r <- sc("wm", u, list(nboot = 4000L))$estimates
  expect("Round 134 T4: weighted median: the estimate is that of TwoSampleMR, the bootstrap error agrees with it, and P is normal", abs(r$estimate - w$b) < 1e-9 && abs(r$se / w$se - 1) < .1 && abs(r$p / (2 * stats::pnorm(-abs(r$estimate / r$se))) - 1) < 1e-6)
  if (requireNamespace("MRPRESSO", quietly = TRUE)) { d2 <- d; d2$beta_y[2] <- d2$beta_y[2] + 12 * d2$se_y[2]; u2 <- u; u2$data <- d2; r <- sc("presso", u2, list(nbdist = 2000L)); pd <- data.frame(by = d2$beta_y, bx = d2$beta_x, sy = d2$se_y, sx = d2$se_x)
    m <- suppressWarnings(MRPRESSO::mr_presso(BetaOutcome = "by", BetaExposure = "bx", SdOutcome = "sy", SdExposure = "sx", data = pd, OUTLIERtest = TRUE, DISTORTIONtest = TRUE, NbDistribution = 2000, SignifThreshold = .05, seed = r$seed)); v <- m[["Main MR results"]]; k <- if (is.finite(v[2, "Causal Estimate"])) 2 else 1; g <- function(n) r$diagnostics$value[r$diagnostics$name == n]
    expect("Round 134 T2: MR-PRESSO agrees with the package: corrected estimate, error, P value, global test and outliers", k == 2 && abs(r$estimates$estimate - v[2, "Causal Estimate"]) < 1e-10 && abs(r$estimates$se - v[2, "Sd"]) < 1e-10 && abs(r$estimates$p - v[2, "P-value"]) < 1e-10 && abs(g("presso_global_test") - m[["MR-PRESSO results"]][["Global Test"]]$RSSobs) < 1e-6 && g("presso_outliers") == length(m[["MR-PRESSO results"]][["Distortion Test"]][["Outliers Indices"]])) }
  # T7, T8: the numbers and the names in the supplement workbook are those of the saved tables
  h <- studio_new("T7 workbook"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); pm <- mv_pair_input(c("expA", "expB"), "outA"); a <- studio_run(h, pm$exposure_label, pm$outcome_label, pm$input, c("mvivw", "mvegger"), idx = 1L); b <- studio_run(h, "A", "O", u, c("ivw_mre", "egger", "wm"), idx = 2L); nm <- vapply(c("expA", "expB"), function(i) DEMO_EXPOSURES$name[DEMO_EXPOSURES$id == i], "")
  ui_state_set(h$con, "pairs", list(list(ex = list("expA", "expB"), out = "outA", exName = pm$exposure_label, exNames = as.list(unname(nm)), outName = pm$outcome_label, folder = a$pair_folder, mv = TRUE, methods = list("mvivw", "mvegger"), ci = .95, pthr = 5e-8, simulated = TRUE), list(ex = "expA", out = "outA", exName = unname(nm[1]), outName = "O", folder = b$pair_folder, methods = list("ivw_mre", "egger", "wm"), ci = .95, pthr = 5e-8, simulated = TRUE)))
  pk <- build_package(h, c("report", "tables"), 180); x <- as.data.frame(readxl::read_excel(file.path(pk$dir, "supplement_tables.xlsx"), sheet = "Estimates")); num <- function(z) suppressWarnings(as.numeric(z))
  ok <- vapply(c("ivw_mre", "egger", "wm", "mvivw", "mvegger"), function(m) { fd <- if (startsWith(m, "mv")) a$pair_folder else b$pair_folder; s <- utils::read.csv(file.path(h$dir, "03_pairs", fd, "04_tables", paste0(m, "_estimates.csv"))); y <- x[x$method_id == m, ]
    nrow(y) == nrow(s) && all(vapply(c("estimate", "se", "ci_lower", "ci_upper"), function(k) isTRUE(all.equal(sort(num(y[[k]])), sort(s[[k]]), tolerance = 1e-3)), TRUE)) }, TRUE)
  expect("Round 134 T7: the workbook has the saved numbers of every method", all(ok))
  y <- x[x$method_id == "mvivw", ]; f <- q(MR("mr_mvivw")(inp))@Estimate; o <- num(y$estimate)[match(c("demo:expA", "demo:expB"), y$exposure_id)]
  expect("Round 134 T8: each direct effect of a multivariable model stands beside its own exposure", isTRUE(all.equal(unname(o), unname(f), tolerance = 1e-3)))
  # T11
  s <- function(b1) mr_power_2sls(byx = b1, bOLS = b1, R2xz = .05, power_target = .8)$n_needed; expect("Round 134 T11: the sample size needed is the same for a positive and a negative effect and gives the power asked for", s(.1) == s(-.1) && abs(mr_power_2sls(N = s(-.1), byx = -.1, bOLS = -.1, R2xz = .05)$power - .8) < .01)
  # T15: the quick IVW of the variant table, in the three models
  if (nzchar(Sys.which("node"))) { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); qi <- regmatches(js, regexpr("function quickIvw\\(vs, pay\\) \\{[\\s\\S]*?\\n\\}", js, perl = TRUE)); fl <- tempfile(fileext = ".js")
    writeLines(c("const zOf = () => 1.959963984540054, pairLevel = () => 0.95;", qi, sprintf("const v = %s;", jsonlite::toJSON(data.frame(bx = d$beta_x, sx = d$se_x, by = d$beta_y, sy = d$se_y), digits = NA)), "console.log(JSON.stringify(['mre_floor','mre','fixed'].map((m) => { const r = quickIvw(v, { settings: { ivw_model: m } }); return [r.b, r.se]; })));"), fl)
    o <- jsonlite::fromJSON(paste(system2("node", fl, stdout = TRUE), collapse = "")); g <- function(fn) { z <- fn(d$beta_x, d$beta_y, d$se_x, d$se_y); c(z$b, z$se) }; e <- rbind(g(TwoSampleMR::mr_ivw), g(TwoSampleMR::mr_ivw_mre), g(TwoSampleMR::mr_ivw_fe)); expect("Round 134 T15: the quick IVW on the screen is that of TwoSampleMR in the three models", max(abs(o - e)) < 1e-9) }
})
local({
  P1 <- param_adapters(); u <- pair_input("expA", "outA"); d <- u$input$data; k <- d[d$mr_keep, ]
  pw <- function(ncp, a = .05) { z <- stats::qnorm(1 - a / 2); stats::pnorm(sqrt(ncp) - z) + stats::pnorm(-sqrt(ncp) - z) }
  a <- mr_power_logistic(N = 20000, K = .02, OR = 1.8, R2xz = .03); b <- mr_power_yz(N = 5000, byx = .4, R2xz = .05)
  expect("Round 134 T16: the power for a binary and for a continuous outcome equals the normal formula written out", abs(a$ncp - 20000 * .03 * .02 * .98 * log(1.8)^2) < 1e-10 && abs(a$power - pw(a$ncp)) < 1e-10 && abs(b$ncp - 5000 * (.16 * .05) / (1 - .16 * .05)) < 1e-10 && abs(b$power - pw(b$ncp)) < 1e-10)
  f <- pair_facts("expA", "outA"); Fv <- (k$beta_x / k$se_x)^2
  expect("Round 134 T17: Check shows the mean F, the number of weak variants and the number of variants of the harmonised data", f$instruments == nrow(k) && abs(f$mean_f - mean(Fv)) <= .05 + 1e-9 && f$n_weak == sum(Fv < 10) && abs(mean((k$beta_x / k$se_y)^2) - mean(Fv)) > 1)
  m <- mv_pair_input(c("expA", "expB"), "outA")$input$data; q <- mv_q_contrib(m); r <- MendelianRandomization::mr_mvivw(MendelianRandomization::mr_mvinput(bx = as.matrix(m[, c("beta_x_1", "beta_x_2")]), bxse = as.matrix(m[, c("se_x_1", "se_x_2")]), by = m$beta_y, byse = m$se_y))
  expect("Round 134 T18: Q of the multivariable model, its degrees of freedom and P are those of the package", abs(q$total - r@Heter.Stat[1]) < 1e-3 && q$df == nrow(m) - 2 && abs(q$p - r@Heter.Stat[2]) < 1e-3)
  s <- u$input; s$data$beta_y[1:3] <- 3 * s$data$beta_x[1:3]; s$data$n_y <- 2 * s$data$n_x; g <- tempfile("p"); dir.create(g); on.exit(unlink(g, recursive = TRUE)); i <- materialise_pair(g, list(list(adapter = P1$steiger, input = s, params = list())), 1L)
  utils::capture.output(run_in_dir(g, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i$steiger$script_file), envir = new.env(parent = globalenv())))))); z <- read_method_results(g, "steiger")$diagnostics; v <- function(n) z$value[z$name == n]; w <- s$data[s$data$mr_keep, ]
  r2 <- function(b, se, n) { t2 <- (b / se)^2; t2 / (t2 + n - 2) }; rx <- r2(w$beta_x, w$se_x, w$n_x); ry <- r2(w$beta_y, w$se_y, w$n_y)
  expect("Round 134 T19: Steiger counts the variants that explain more of the outcome, with the sample size of each side", v("steiger_variants_wrong_way") == sum(ry > rx) && sum(ry > rx) > 0 && sum(ry > rx) < length(rx) / 2 && abs(v("steiger_r2_exposure") - sum(rx)) < 1e-4 && abs(v("steiger_r2_outcome") - sum(ry)) < 1e-4)
  o <- r118_node("eval(block('const fxDig = ', '\\n// Round 110a: a confidence')); console.log(orF(0.6931471806), orF(-0.2231435513), orF(0.01));")
  if (is.null(o)) skip("SKIP  Round 134 T20: node is not available here\n") else expect("Round 134 T20: the screen shows the odds ratio as exp of the log odds ratio", identical(o, "2.00 0.80 1.010"))
})
local({
  est <- function(m, b, s, q = stats::qnorm(.975)) data.frame(method = m, estimand = "causal_effect", estimate = b, se = s, ci_lower = b - q * s, ci_upper = b + q * s, ci_level = .95, p = 2 * stats::pnorm(-abs(b / s)), n_ivs = 20L, scale = "log_or", stringsAsFactors = FALSE)
  cx <- function(ce, x = "Trait A", y = "Disease B", dg = list(), st = list(), led = list(), ids = sprintf("rs%d", 1:20)) list(p = list(ex = x, out = y, exName = x, outName = y, folder = "f"), ce = ce, est = ce, kept = data.frame(id = ids, stringsAsFactors = FALSE), mean_f = 60, min_f = 31, n_weak = 0L, methods = unique(ce$method),
    settings = c(list(ivw_model = "mre_floor"), st), pay = list(diagnostics = dg, variants = list()), overlap = list(answer = "none"), ledger = led, simulated = FALSE)
  rv <- function(x, w) { d <- reviewer_checks(list(x)); d[d$check == w, , drop = FALSE] }; one <- function(z) paste(unlist(z), collapse = " "); src <- function(f) paste(readLines(file.path(args_dir, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  rc <- src("report_core.R"); js <- src(file.path("ui", "studio.js")); iv <- est("ivw_mre", .1, .038); ad <- param_adapters()
  mt <- function(...) one(tryCatch(.report_text_uni(list(...), "s")$methods, error = function(e) paste("ERROR", conditionMessage(e))))
  expect("Round 134 A-232: the Methods give the number of bootstrap draws of the two NOME modes", { z <- mt(cx(rbind(iv, est("smode_nome", .1, .05), est("wmode_nome", .1, .05)), st = list(smn_nboot = 4321L, wmn_nboot = 8765L))); grepl("bootstrapped standard error (4321 replications) [Hartwig 2017]", z, fixed = TRUE) && grepl("bootstrapped standard error (8765 replications) [Hartwig 2017]", z, fixed = TRUE) })
  expect("Round 134 A-233: PPMR, which gives no interval, does not name a profile interval", sum(grepl("p_alpha, nrow(dat), \\\"as_reported\\\")", readLines(file.path(args_dir, "..", "..", "contracts", "r", "adapters", "reference_adapters_v11.R"), warn = FALSE), fixed = TRUE)) == 1L)
  fd <- list(list(method = "raps", name = "raps_function", value = 1, note = "x")); rp <- rbind(iv, est("raps", .1, .04))
  expect("Round 134 A-234: the Methods name the function of MR-RAPS that gave the estimate, for the pairs in which it was used", { a <- mt(cx(rp, dg = fd)); b <- mt(cx(rp)); d <- mt(cx(rp, dg = fd), cx(rp, y = "Disease C")); grepl("Here that function gave a variance of the pleiotropic effects that does not solve the equation", a, fixed = TRUE) && grepl("come from function mr.raps.mle", a, fixed = TRUE) && !grepl("mr.raps.mle", b, fixed = TRUE) && grepl("For Trait A on Disease B that function gave a variance", d, fixed = TRUE) })
  expect("Round 134 A-235: GSMR is not said to use every instrument, and its LD limit is given", { z <- mt(cx(rbind(iv, est("gsmr", .1, .04)), st = list(gsmr_ld_r2 = .07))); !grepl("uses every instrument", z, fixed = TRUE) && grepl("above 0.07", z, fixed = TRUE) && !grepl("every instrument", METHOD_WHY[["gsmr"]], fixed = TRUE) })
  q <- list(list(method = "ivw_mre", name = "cochran_q", value = 60, p = 1e-5, df = 19)); one1 <- cx(rbind(iv, est("wm", .1, .05)), dg = q); two <- cx(rbind(iv, est("wm", .1, .05), est("egger", .1, .09)), dg = q)
  expect("Round 134 A-236: one robust method is written in the singular in the Limitations, the reviewer check, the checklist and on the screen", grepl("the robust method estimates", heterogeneity_limitation(list(one1)), fixed = TRUE) && grepl("the robust methods estimate", heterogeneity_limitation(list(two)), fixed = TRUE) &&
    grepl("a pleiotropy-robust method is reported", one(rv(one1, "Heterogeneity (Cochran's Q)")), fixed = TRUE) && grepl("pleiotropy-robust methods are reported", one(rv(two, "Heterogeneity (Cochran's Q)")), fixed = TRUE) && grepl("Robust method%s: %s.", src("strobe_core.R"), fixed = TRUE) && length(gregexpr("ag[1] === 1 ? ' robust estimate", js, fixed = TRUE)[[1]]) == 2L)
  expect("Round 134 A-237: a section without text has no heading in the html report", { f <- eval(parse(text = regmatches(rc, regexpr("function\\(t, ps\\)[^\n]+", rc)))); environment(f) <- list2env(list(esc = identity)); identical(f("A", character()), "") && grepl("<h2>A</h2><p>b</p>", f("A", "b"), fixed = TRUE) })
  # A-238, A-249: made-up mediation results: total 0.10, direct 0.13, indirect -0.03 (proportion -30%)
  row <- function(m, me, qu, b, s = .01) data.frame(mediator = m, method = me, quantity = qu, estimate = b, se = s, ci_lower = b - 1.96 * s, ci_upper = b + 1.96 * s, p = 2 * stats::pnorm(-abs(b / s)), scale = "beta", stringsAsFactors = FALSE)
  md <- function(ind) rbind(row("(none)", "univariable", "total", .1), row("M", "two-step", "exposure on mediator", .3), row("M", "two-step", "mediator on outcome given exposure", ind / .3), row("M", "MVMR", "direct", .1 - ind), row("M", "product", "indirect", ind), row("M", "difference", "indirect", ind), row("M", "product", "proportion mediated", ind / .1, .1), row("M", "difference", "proportion mediated", ind / .1, .1))
  sp <- list(x_label = "Trait A", y_label = "Trait C", scale = "beta", ci_level = .95, mediators = list(list(id = "demo:m", label = "M"))); mr <- function(i) one(mediation_results_text(md(i), sp))
  expect("Round 134 A-238: a proportion mediated outside 0 to 100% is said not to be a share, in the report and on the screen", grepl("is not a share of the total effect", mr(-.03), fixed = TRUE) && grepl("is not a share of the total effect", mr(.13), fixed = TRUE) && !grepl("is not a share", mr(.03), fixed = TRUE) && grepl("(r.estimate < 0 || r.estimate > 1)", js, fixed = TRUE) && grepl("(odd ? ", js, fixed = TRUE))
  expect("Round 134 A-249: the report says which way ignoring the correlation goes, and the legend explains the rows of all mediators together", grepl("probably too wide", MEDIATION_LIMITS_TEXT, fixed = TRUE) && !grepl("All mediators", mediation_legend(sp, 1), fixed = TRUE) && grepl("The rows 'All mediators' come from one model", mediation_legend(c(sp, joint = "MV_1"), 1), fixed = TRUE))
  # A-239: three tests, level 0.0167; P = 0.0085 passes, P = 0.03 does not
  p1 <- cx(iv); p2 <- cx(est("ivw_mre", .1, .046), y = "Disease C"); p3 <- cx(est("ivw_mre", .01, .05), y = "Disease D"); L <- list(p1, p2, p3); pl <- plain_summary(L); ga <- function(z) one(vapply(Filter(function(i) !is.null(i$text) || !is.null(i$label) || !is.null(i$s), graphical_abstract_fig(z)$items), function(i) one(i[vapply(i, is.character, TRUE)]), ""))
  expect("Round 134 A-239: the lay summary says for each clear result whether it passes the level corrected for the number of tests", sum(grepl("This result also passes the stricter level that allows for the 3 tests", pl, fixed = TRUE)) == 1L && sum(grepl("does not pass the stricter level that allows for the 3 tests", pl, fixed = TRUE)) == 1L && !any(grepl("stricter level", plain_summary(list(p1)))))
  expect("Round 134 A-239: the graphical abstract says how many estimates pass the corrected level", grepl("1 of the 3 estimates shown passes the level corrected for the 3 tests", gsub("[[:space:]]+", " ", ga(L))) && !grepl("level corrected", ga(list(p1)), fixed = TRUE))
  bk <- function(p) { z <- cx(est("ivw_mre", stats::qnorm(1 - p / 2) * .05, .05), x = "Disease B", y = "Trait A"); z }; lv <- list(m = 4L, a = .0125); bt <- function(a, b, l = lv) bidir_results_text(a, b, l)
  expect("Round 134 A-239: the comparison of the two directions uses the corrected level too", grepl("(P below 0.0125), only the effect of Trait A on Disease B remains clear.", bt(p1, bk(.03)), fixed = TRUE) && grepl("neither direction is clear.", bt(bk(.03), cx(est("ivw_mre", .1, .046))), fixed = TRUE) && grepl("this does not change.", bt(p1, bk(.6)), fixed = TRUE) && !grepl("At the level", bt(p1, bk(.6), NULL), fixed = TRUE) && !grepl("At the level", bt(p3, bk(.6)), fixed = TRUE))
  # A-240
  mv <- function(b, s, m = c("mvivw", "mvmedian", "mvcml")) data.frame(method = m, exposure_id = "e1", exposure_label = "X1", estimand = "direct_effect", estimate = b, se = s, ci_lower = b - 1.96 * s, ci_upper = b + 1.96 * s, p = .1, scale = "beta", stringsAsFactors = FALSE)
  a1 <- mv_agree(mv(c(.1, .2, .1), c(.1, .05, .1))); a2 <- mv_agree(mv(c(.3, .05, -.3), c(.1, .1, .1))); a3 <- mv_agree(mv(c(.3, .28, .31), c(.1, .1, .1)))
  expect("Round 134 A-240: a multivariable method that leads to another conclusion than MVMR-IVW is named", grepl("MVMR-IVW includes no effect, but that of MVMR median does not.", a1$text[1], fixed = TRUE) && grepl("the confidence interval of MVMR median includes no effect, and MVMR-cML gave a clear effect in the other direction.", a2$text[1], fixed = TRUE) && !length(a3$text) && grepl("2 of 2 other methods agree", a3$nums, fixed = TRUE) && is.null(mv_agree(mv(.3, .1, "mvivw"))))
  mc <- function(d) list(p = list(ex = c("a", "b"), exNames = c("X1", "X2"), out = "y", outName = "Y", mv = TRUE), ce = d, methods = unique(d$method)); r40 <- function(d) { z <- reviewer_checks(list(mc(d))); z$status[z$check == "Agreement between methods"] }
  expect("Round 134 A-240: the reviewer check has this comparison for multivariable pairs", identical(r40(mv(c(.1, .2, .1), c(.1, .05, .1))), "REVIEW") && identical(r40(mv(c(.3, .28, .31), c(.1, .1, .1))), "OK") && identical(r40(mv(.3, .1, "mvivw")), "NOT APPLICABLE"))
  expect("Round 134 A-241: the Settings sheet lists only settings of methods that were run", { s <- names(.run_settings(cx(iv, st = list(phi = 1, nboot = 1000L, gsmr_heidi = "on", my_note = "x")))); all(c("ivw_model", "my_note") %in% s) && !any(c("phi", "gsmr_heidi") %in% s) && "phi" %in% names(.run_settings(cx(rbind(iv, est("mode", .1, .05)), st = list(phi = 1)))) && grepl("s <- .run_settings(ctxs[[i]])", rc, fixed = TRUE) })
  expect("Round 134 A-243: a fixed seed is mentioned only when a method draws random numbers", !grepl("fixed seed", mt(cx(iv)), fixed = TRUE) && grepl("Every pair was re-run", mt(cx(iv)), fixed = TRUE) && grepl("Methods that draw random numbers use a fixed seed", mt(cx(rbind(iv, est("wm", .1, .05)))), fixed = TRUE))
  # every script sets a seed, so what counts is whether the state of the generator changes after it
  h0 <- studio_new("Round 134 seeds"); studio_run(h0, "A", "B", pair_input("expA", "outA")$input, c("ivw_mre", "wm", "robust_ivw", "egger"), idx = 1L, params = list(ci_level = .95, nboot = 100L)); sdr <- file.path(h0$dir, "03_pairs"); DBI::dbDisconnect(h0$con)
  fs <- list.files(sdr, "^[0-9]+_(ivw_mre|wm|robust_ivw|egger)[.]R$", recursive = TRUE, full.names = TRUE); nm <- sub("^[0-9]+_(.*)[.]R$", "\\1", basename(fs))
  wd <- getwd(); dr <- vapply(fs, function(f) { setwd(dirname(dirname(f))); on.exit(setwd(wd), add = TRUE); L <- readLines(f, warn = FALSE); k <- grep("^set[.]seed", L)[1]; g <- file.path(dirname(f), paste0("rng_", basename(f))); writeLines(c(L[seq_len(k)], "rs0__ <- .Random.seed", L[-seq_len(k)], "cat('DRAWS', !identical(rs0__, .Random.seed))"), g)
    o <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(g)), stdout = TRUE, stderr = FALSE)); any(grepl("DRAWS TRUE", o, fixed = TRUE)) }, TRUE)
  expect("Round 134 A-243: the methods known to draw random numbers are those whose script changes the state of the generator", length(fs) == 4L && any(dr) && !all(dr) && identical(unname(dr), unname(vapply(nm, function(m) isTRUE(ad[[m]]$stochastic), TRUE))))
  # A-244
  ev <- one(lapply(ad, function(a) lapply(a$params, function(p) p$evidence))); ls <- mt(cx(rbind(iv, est("lasso", .1, .05))))
  expect("Round 134 A-244: MR-Lasso is described by the condition that its comparison paper gives", !grepl("majority of the variants", ls, fixed = TRUE) && grepl("not identified as outliers are valid instruments [Slob 2020]", ls, fixed = TRUE) && identical(REFS$slob2020$pmid, "32249995") && "slob2020" %in% cited_ref_ids(ls))
  expect("Round 134 A-244: the sources of the settings do not claim more than the papers say", !grepl("sensitivity values they suggest", ev, fixed = TRUE) && !grepl("discuss a Bonferroni", ev, fixed = TRUE) && grepl("only for studentized residuals", ev, fixed = TRUE) && grepl("name 30% as an example", ev, fixed = TRUE) && grepl("propose the jackknife", ev, fixed = TRUE) && !grepl("are uncertain [Burgess 2023]", rc, fixed = TRUE))
  # A-247
  m47 <- md(.03); attr(m47, "spec") <- c(sp, list(bin_med = "M")); m48 <- md(.03); attr(m48, "spec") <- sp
  expect("Round 134 A-247: the lay summary says that a path through a yes-or-no mediator is approximate", any(grepl("M is a yes-or-no trait, so the size of this path is approximate", plain_summary(list(cx(iv)), med = m47), fixed = TRUE)) && !any(grepl("yes-or-no trait", plain_summary(list(cx(iv)), med = m48), fixed = TRUE)))
  # A-248
  pz <- function(v) stats::setNames(as.list(v), sprintf("rs%d", seq_along(v))); s0 <- cx(iv, led = list(pos = pz(c("6:30000000", "X:5000000", "1:1000"))), ids = c("rs1", "rs2", "rs3")); s1 <- cx(iv, led = list(pos = pz(c("6:20000000", "6:40000000", "1:1000"))), ids = c("rs1", "rs2", "rs3"))
  expect("Round 134 A-248: instruments in the MHC region and on chromosome X are named", { r <- rv(s0, "Instruments in special regions"); r$status == "REVIEW" && grepl("MHC region (rs1)", r$reply, fixed = TRUE) && grepl("on chromosome X (rs2)", r$reply, fixed = TRUE) && rv(s1, "Instruments in special regions")$status == "OK" && !nrow(rv(cx(iv), "Instruments in special regions")) })
  dv <- function(chr, pos, ind = "yes", role = "exposure") { n <- length(pos); dataset_validate(data.frame(snp = sprintf("rs%d", seq_len(n)), chr = chr, pos = pos, ea = "A", oa = "G", beta = seq(.1, .2, length.out = n), se = .01, stringsAsFactors = FALSE), list(independent = ind, role = role, unit = "SD")) }
  w1 <- dv(c("1", "1", "1", "6", "X"), c(5e6, 5.4e6, 9e6, 3e7, 1e6))
  expect("Round 134 A-248: a file declared to hold independent variants is checked for variants close together, the MHC region and chromosome X", grepl("2 of its 5 variants lie within 1 Mb", w1$found[w1$code == "D14"], fixed = TRUE) && all(c("D15", "D16") %in% w1$code) && !any(c("D14", "D15", "D16") %in% dv(c("1", "1", "2"), c(5e6, 5.4e6, 9e6), "clump")$code) && !any(c("D14", "D15", "D16") %in% dv(c("1", "1", "2"), c(5e6, 8e6, 9e6))$code))
})
local({
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  body <- sub("^draft_save = ", "", regmatches(ap, regexpr("(?s)draft_save = \\{.*?\n        \\}", ap, perl = TRUE))); h <- studio_new("Round 134 draft"); rv <- list(h = h); run <- function(a) eval(parse(text = body), list2env(list(a = c(list(name = study_id(h$dir), design = list(list(ex = "a")), step = 2L), a), rv = rv), parent = globalenv()))
  run(list(prev = list("lib:Y" = .1), det_off = list("presso"), det_none = FALSE)); g <- function(k) ui_state_get(h$con, k); s1 <- unlist(g("det_off")); p1 <- g("prev"); run(list(prev = NULL, det_off = list(), det_none = TRUE))
  expect("Round 134 A-245: a detector turned off before the first run is stored, and so is turning it on again", identical(s1, "presso") && !length(g("det_off")))
  expect("Round 134 A-245: a prevalence that was deleted does not come back", identical(p1[["lib:Y"]], .1) && !length(g("prev")))
  if (!nzchar(Sys.which("node"))) skip("SKIP Round 134 A-245 on the screen: node is not on this computer\n") else { f <- c(regmatches(js, regexpr("(?s)function leftOut\\(\\) \\{.*?\n\\}", js, perl = TRUE)), regmatches(js, regexpr("(?s)function draftSave\\(\\) \\{.*?\n\\}", js, perl = TRUE))); t <- tempfile(fileext = ".js"); writeLines(c("let out = []; const send = (t, p) => out.push(p);", "const S = { study: { name: 's' }, pairs: [{ ex: 'a', out: 'b' }], methods: ['ivw_mre'], detOff: ['presso'], maxStep: 3 };", f, "draftSave(); draftSave(); S.detOff = []; draftSave(); console.log(JSON.stringify(out.map((p) => [p.det_off, p.det_none])));"), t)
    expect("Round 134 A-245: the screen sends the detectors that were turned off with the draft, and again when that changes", identical(system2("node", t, stdout = TRUE), "[[[\"presso\"],false],[[],true]]")) }
  h2 <- studio_new("Round 134 sign"); mv_overlap_set(h2, "lib:A", "lib:B", "some"); ov <- mv_overlap_get(h2); k <- .mvo_key("lib:A", "lib:B"); ov[[k]]$r <- .3; .mvo_write(h2, ov); e <- function() mv_overlap_get(h2)[[k]]
  mv_overlap_set(h2, "lib:A", "lib:B", "known", r = -.25); w1 <- e()$r_warn; mv_overlap_set(h2, "lib:A", "lib:B", "known", r = .28); w2 <- e()$r_warn; mv_overlap_set(h2, "lib:A", "lib:B", "known", r = -.2); w3 <- e()$r_warn
  expect("Round 134 A-246: a typed correlation whose sign contradicts the one calculated from the data is reported, also when it is typed again", grepl("differs from the correlation calculated from the two datasets (0.30)", w1, fixed = TRUE) && is.null(w2) && grepl("(0.30)", w3, fixed = TRUE))
  expect("Round 134 A-246: the field says which correlation is meant and what its sign follows, and shows the warning", grepl("the cross-trait intercept of LD score regression, or, when all participants are shared", js, fixed = TRUE) && grepl("It is not the genetic correlation. Its sign must follow the coding of both traits", js, fixed = TRUE) && grepl("esc(e.r_warn)", js, fixed = TRUE) && grepl("$r_warn; if (length(w)", paste(readLines(file.path(args_dir, "studio_core.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
  DBI::dbDisconnect(h$con); DBI::dbDisconnect(h2$con)
})
local({
  rd <- function(...) paste(readLines(file.path(args_dir, ...), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); rc <- rd("report_core.R"); mv <- rd("mv_core.R"); st <- rd("strobe_core.R"); ad <- param_adapters()
  ev <- function(m, k) paste(ad[[m]]$params[[k]]$evidence, ad[[m]]$params[[k]]$hint); lab <- cite_labels()
  expect("Round 134 A-059: the counts in the STROBE-MR checklist are singular after 1", identical(grammar_counts("1 instruments were used"), "1 instrument was used") && grepl("out$provides <- sci_thr_text(grammar_counts(out$provides))", st, fixed = TRUE))
  expect("Round 134 A-152: the conditions of the two NOME modes, the multivariable median and MVMR-Lasso are given", length(gregexpr("which is consistent when the largest group of variants with the same ratio estimate is valid", rc, fixed = TRUE)[[1]]) >= 2L && grepl("meant for data in which the valid instruments carry more than half of the weight [Grant 2021]", mv, fixed = TRUE) && grepl("valid when more than half of the variants are valid or the valid ones form the largest consistent group [Grant 2021]", mv, fixed = TRUE))
  expect("Round 134 A-153: modified second-order weights and odds ratios across paths cite the papers that describe them", grepl("moving beyond the NOME assumption", REFS[[names(lab)[match("Bowden 2019", lab)] %||% "bowden2019"]]$title, fixed = TRUE) && grepl("not collapsible across paths [Carter 2021]", rd("mediation_core.R"), fixed = TRUE) && !grepl("collapsible across paths [Burgess", rd("mediation_core.R"), fixed = TRUE))
  expect("Round 134 A-156: the sources of the settings of MR-PRESSO, Rucker and the radial weights are right", ad$presso$params$nbdist$default == 1000L && grepl("1000 is the default of MR-PRESSO", ev("presso", "nbdist"), fixed = TRUE) && grepl("Bowden et al. 2017 (Stat Med)", ev("rucker", "rk_variant"), fixed = TRUE) && grepl("default is modified second order", ev("radial", "weights"), fixed = TRUE) && grepl("missing\\(weights\\)[^}]*weights ?<- ?3", paste(deparse(body(RadialMR::ivw_radial)), collapse = " ")))
  expect("Round 134 A-166: the bootstrap settings say how much the standard error changes with the seed", all(grepl("differs by about 5 to 10 % from seed to seed", c(ev("wm", "nboot"), ev("mbe", "mbe_iter"), ev("smode_nome", "smn_nboot")), fixed = TRUE)) && { set.seed(5); s <- replicate(300, stats::sd(stats::rnorm(1000))); 2 * stats::sd(s) > .03 && 2 * stats::sd(s) < .10 })
  expect("Round 134 A-203: a pIVW interval of several ranges is named as such in the script", any(grepl("the interval consists of %d separate ranges", readLines(file.path(args_dir, "..", "..", "contracts", "r", "adapters", "reference_adapters_v11.R"), warn = FALSE), fixed = TRUE)) && { b <- MendelianRandomization::mr_pivw(MendelianRandomization::mr_input(bx = c(.02, .015, .018, .01), bxse = rep(.02, 4), by = c(.01, -.02, .03, .005), byse = rep(.02, 4)), over.dispersion = FALSE, delta = 0, Boot.Fieller = FALSE); length(b@CILower) >= 1L })
  r <- function(q, b) data.frame(mediator = "M", method = "product", quantity = q, estimate = b, se = .01, ci_lower = b - .02, ci_upper = b + .02, p = 1e-4, scale = "log_or", stringsAsFactors = FALSE)
  m <- r("indirect", .05); attr(m, "spec") <- list(x_label = "X", y_label = "Y", ci_level = .95); ce <- data.frame(method = "ivw_mre", estimand = "causal_effect", estimate = .1, se = .02, ci_lower = .06, ci_upper = .14, ci_level = .95, p = 1e-6, n_ivs = 20L, scale = "log_or"); cx <- list(p = list(ex = "x", out = "y", exName = "X", outName = "Y"), ce = ce, est = ce, methods = "ivw_mre")
  expect("Round 134 A-210: the lay summary calls the size of an indirect odds ratio approximate", any(grepl("The size of such a path is approximate, because odds ratios cannot be divided exactly into parts.", plain_summary(list(cx), med = m), fixed = TRUE)))
  fr <- paste(readLines(file.path(args_dir, "feasibility_rules.csv"), warn = FALSE), collapse = " ")
  expect("Round 134 A-212: the limitations name what was not examined, and the checklist and the rule on several pairs do not deny what the package gives", grepl("Also not examined here: bias from population structure, family effects or assortative mating", rc, fixed = TRUE) && grepl("The odds ratio is also given as an absolute risk at the baseline risk entered by the analyst.", st, fixed = TRUE) && grepl("For the package you can choose a correction of the primary IVW estimates", fr, fixed = TRUE))
  # I-535: a run without some variants keeps the correlation that its main run used (it is not among the settings of the screen); very small P values
  X <- parse(file.path(args_dir, "app.R"), encoding = "UTF-8"); en <- new.env(parent = globalenv()); for (z in X) if (is.call(z) && identical(z[[1]], as.name("<-")) && as.character(z[[2]])[1] %in% c("run_params", "as_main_run")) eval(z, en)
  h <- studio_new("Round 134 mv rerun"); p <- mv_pair_input(c("expA", "expB"), "outA"); a <- studio_run(h, "MV", p$outcome_label, p$input, "mvivw", idx = 1L, params = list(ci_level = .95, mv_r_1_2 = .3)); ui_state_set(h$con, "pairs", list(list(folder = a$pair_folder, params = list(ci_level = .95, mv_r_1_2 = .3))))
  prm <- en$run_params(en$as_main_run(h, list(folder = a$pair_folder, params = list(ci_level = .9)))$params); b <- studio_run_reduced(h, p, p$input$data$variant_id[1:2], "mvivw", prm$ci_level, 2L, prm); f <- function(o, n) vapply(Filter(function(d) identical(d$name, n), pair_payload(h$dir, o$pair_folder)$diagnostics), function(d) as.numeric(d$value), 0)
  c0 <- studio_run_reduced(h, p, p$input$data$variant_id[1:2], "mvivw", .95, 3L, list(ci_level = .95))
  expect("Round 134 I-535: a multivariable run without some variants uses the exposure correlation of its main run", isTRUE(all.equal(pair_settings(h$dir, b$pair_folder)$mv_r_1_2, .3)) && prm$ci_level == .95 && all(abs(f(b, "mv_cond_f") - f(c0, "mv_cond_f")) > 1e-6))
  DBI::dbDisconnect(h$con)
  expect("Round 134 I-535: a P value too small for the computer is not written as 0", !grepl("(^|[^0-9.])0($|[^.])", .fp(0)) && grepl("<", .fp(0), fixed = TRUE) && !identical(.rv_n(1e-320), "0"))
})
local({
  dv <- function(pos, chr, ...) dataset_validate(data.frame(snp = sprintf("rs%d", seq_along(pos)), chr = chr, pos = pos, ea = "A", oa = "G", beta = seq(.1, .2, length.out = length(pos)), se = .01, stringsAsFactors = FALSE), list(independent = "yes", role = "exposure", unit = "SD"), ...)
  w <- tryCatch(dv(c(NA, 3e7, NA), c("6", "6", "1")), error = function(e) NULL); u <- dv(c(5e6, 5.4e6, 9e6), c("1", "1", "2")); o <- tryCatch(dv(c(5e6, 5.4e6, 9e6), c("1", "1", "2"), ogw = TRUE), error = function(e) u); g <- function(d, k) paste(d$found[d$code == k], d$action[d$code == k])
  expect("Round 134 A-251: a variant of chromosome 6 without a position does not stop the check of a file, and is not counted in the MHC region", !is.null(w) && grepl("1 variant lies in the MHC region", g(w, "D15"), fixed = TRUE))
  expect("Round 134 A-251: downloaded instruments that lie close together are not called a file that was declared independent", grepl("declared to hold independent", g(u, "D14"), fixed = TRUE) && !grepl("file", g(o, "D14"), fixed = TRUE) && grepl("2 of the 3 downloaded instruments", g(o, "D14"), fixed = TRUE) && any(grepl("ogw = identical(ds$recipe$source$type, \"opengwas\")", deparse(dataset_validate_cached, width.cutoff = 500L), fixed = TRUE)))
  sr <- special_regions(list(kept = data.frame(id = c("rs1", "rs2")), ledger = list(pos = list(rs1 = "6:NA", rs2 = "1:1000"))))
  expect("Round 134 A-251: an instrument without a position is not counted in the MHC region of the reviewer check", identical(sr$nums, "0 in the MHC region, 0 on chromosome X") && !length(sr$text))
  row <- function(m, me, qu, b, s = .01) data.frame(mediator = m, method = me, quantity = qu, estimate = b, se = s, ci_lower = b - .02, ci_upper = b + .02, p = 1e-6, scale = "beta", stringsAsFactors = FALSE); md <- rbind(row("(none)", "univariable", "total", .2), row("Type 2 diabetes (OpenGWAS ieu-a-26)", "MVMR", "direct", .02), row("Type 2 diabetes (OpenGWAS ieu-a-26)", "product", "indirect", .25), row("Type 2 diabetes (OpenGWAS ieu-a-26)", "product", "proportion mediated", 1.25))
  sp <- list(x_label = "BMI (OpenGWAS ieu-a-2)", y_label = "SBP (OpenGWAS ieu-b-38)", scale = "beta", ci_level = .95, mediators = list(list(id = "m", label = "Type 2 diabetes (OpenGWAS ieu-a-26)")), bin_med = "Type 2 diabetes (OpenGWAS ieu-a-26)"); attr(md, "spec") <- sp
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-251: a proportion above 100% by the product method is not said to prove effects in opposite directions", grepl("the two do not add up to the total effect", MED_SHARE_TXT, fixed = TRUE) && !grepl("it means that the direct", MED_SHARE_TXT, fixed = TRUE) && grepl(sub("^A proportion[^:]*: ", "", MED_SHARE_TXT), js, fixed = TRUE))
  est <- function(m, x, b, s = .02) data.frame(method = m, estimand = "direct_effect", exposure_id = x, exposure_label = x, estimate = b, se = s, ci_lower = b - 1.96 * s, ci_upper = b + 1.96 * s, ci_level = .95, p = 2 * stats::pnorm(-abs(b / s)), n_ivs = 20L, scale = "beta", stringsAsFactors = FALSE)
  iv <- est("ivw_mre", "X", .1); iv$estimand <- "causal_effect"; cu <- list(p = list(ex = "x", out = "y", exName = "X", outName = "Y"), ce = iv, est = iv, methods = "ivw_mre")
  expect("Round 134 A-251: the lay summary names a yes-or-no mediator also when its label carries the source of the dataset", any(grepl("Type 2 diabetes is a yes-or-no trait", plain_summary(list(cu), med = .med_names(md)), fixed = TRUE)))
  mv <- function(ce) { d <- reviewer_checks(list(list(p = list(mv = TRUE, exNames = c("A", "B"), outName = "Y"), ce = ce))); d$reply[d$check == "Agreement between methods"] }
  expect("Round 134 A-251: the reviewer check gives the right reason when MVMR-IVW was not run or is the only method", grepl("compared with MVMR-IVW, which was not run", mv(rbind(est("mvegger", "A", .1), est("mvmedian", "A", .1))), fixed = TRUE) && grepl("Only MVMR-IVW gave an interval", mv(est("mvivw", "A", .1)), fixed = TRUE))
  expect("Round 134 A-251: the counts of agreeing multivariable methods are singular after 1", grepl("1 of 1 other method agrees with", mv_agree(rbind(est("mvivw", "A", .1), est("mvegger", "A", .1)))$nums, fixed = TRUE) && grepl("0 of 2 other methods agree with", mv_agree(rbind(est("mvivw", "A", .1), est("mvegger", "A", .01), est("mvmedian", "A", .01)))$nums, fixed = TRUE))
  cr <- paste(readLines(file.path(args_dir, "..", "..", "contracts", "r", "adapters", "reference_adapters_v11.R"), warn = FALSE), collapse = "\n"); rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect("Round 134 A-251: mr.raps.mle is named only when its estimate was used, and one estimate in the graphical abstract is written in the singular", any(grepl("if (k == 0L) return(c(f, code = 0L, note = \"\"))", RAPS_LINES, fixed = TRUE)) && grepl("if (f$code > 0L) diagnostic_row(\"raps_function\"", cr, fixed = TRUE) && grepl("The estimate shown %s the level corrected", rc, fixed = TRUE))
  expect("Round 134 A-251: a paper cited in a list with commas or semicolons is found, and a similar name is not", setequal(cited_ref_ids("a [Burgess 2013, Hemani 2018] b [Bowden 2015; Burgess 2023]."), c("burgess2013", "hemani2018", "bowden2015", "burgess2023")) && !length(cited_ref_ids("Hemani 2018 [see Burgess 2013x]")))
  expect("Round 134 A-251: a source without a year is cited with its label and becomes a number in numbered styles", { x <- "layouts (redrawn in R) [Knigge n.d.]"; grepl("(redrawn in R) [Knigge n.d.]", rc, fixed = TRUE) && identical(cited_ref_ids(x), "knigge") && identical(cite_apply(x, "knigge", names(CITE_STYLES)[vapply(CITE_STYLES, function(s) isTRUE(s$numbered) && !isTRUE(s$sup), TRUE)][1])$x, "layouts (redrawn in R) [1]") })
  h <- studio_new("Round 134 seed sentence"); p1 <- pair_input("expA", "outA"); a <- studio_run(h, "A", "Y", p1$input, "ivw_mre", idx = 1L, params = list(ci_level = .95)); p2 <- mv_pair_input(c("expA", "expB"), "outA"); b <- studio_run(h, "MV", p2$outcome_label, p2$input, c("mvivw", "mvmedian"), idx = 2L, params = list(ci_level = .95, mv_iter = 500L))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outA", exName = "A", outName = "Y", folder = a$pair_folder, methods = list("ivw_mre")), list(ex = list("expA", "expB"), out = "outA", mv = TRUE, exName = "A + B", exNames = list("A", "B"), outName = "Y", folder = b$pair_folder, methods = list("mvivw", "mvmedian"))))
  pk <- build_package(h, c("text", "refs"), 140); tf <- list.files(pk$dir, "[.]docx$", full.names = TRUE)[1]; x <- tempfile("a251-"); utils::unzip(tf, "word/document.xml", exdir = x); z <- gsub("<[^>]+>", "", paste(readLines(file.path(x, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = " ")); DBI::dbDisconnect(h$con)
  h2 <- paste(vapply(list.files(pk$dir, "^references[.](bib|ris)$", full.names = TRUE), function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), ""), collapse = "\n"); ks <- unique(regmatches(h2, gregexpr("@article\\{[^,]+", h2))[[1]]); id <- vapply(REFS, function(r) r$key %||% "", ""); ls <- names(id)[id %in% sub("@article\\{", "", ks)]
  expect("Round 134 A-242: the papers cited in the text and those in the reference files are the same", length(ls) > 3L && setequal(ls, cited_ref_ids(z)))
  expect("Round 134 A-251: the fixed seed is named when only a multivariable method draws random numbers", length(gregexpr("use a fixed seed recorded in their scripts", z, fixed = TRUE)[[1]]) == 1L && grepl("use a fixed seed recorded in their scripts", z, fixed = TRUE))
})
local({
  err <- function(x) tryCatch({ force(x); "" }, error = conditionMessage); oc <- Sys.getenv("MRGUI_CONFIG_DIR", NA); cfg <- tempfile("cfg"); dir.create(cfg); Sys.setenv(MRGUI_CONFIG_DIR = cfg); on.exit(if (is.na(oc)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = oc))
  rt <- tempfile("root"); dir.create(file.path(rt, "Data library", "good"), recursive = TRUE); dir.create(file.path(rt, "Data library", "cut")); sf <- file.path(settings_dir(), "settings.json"); dir.create(dirname(sf), recursive = TRUE, showWarnings = FALSE)
  # A-297
  for (tx in c("{\"theme\": \"ocean\", \"studies_ro", "", "\"x\"")) { writeLines(tx, sf); if (!nzchar(tx)) file.create(sf); s <- tryCatch(settings_read(), error = function(e) NULL)
    expect(paste0("Round 134 A-297: a damaged settings file does not stop the app, and it is named (", nchar(tx), ")"), identical(s$theme, "paper") && any(grepl("settings of MR Studio could not be read", start_problems(rt)))) }
  writeLines("{\"theme\": \"ocean\", \"studies_ro", sf); settings_set("notify", FALSE); k <- list.files(settings_dir(), "^settings_damaged_.*[.]json$", full.names = TRUE)
  expect("Round 134 A-297: the damaged settings file is kept under another name before it is replaced", length(k) == 1L && grepl("studies_ro", readLines(k, warn = FALSE)[1]) && identical(settings_read()$notify, FALSE)); options(mrgui.settings_kept = NULL); unlink(sf)
  # A-298
  writeLines("{\"name\": \"good\"}", file.path(rt, "Data library", "good", "recipe.json")); writeLines("{\"name\": \"cu", file.path(rt, "Data library", "cut", "recipe.json")); p <- start_problems(rt)
  expect("Round 134 A-298: a dataset with a damaged recipe is named and not left out without a word", identical(library_damaged(rt), "cut") && length(p) == 1L && grepl("cut", p, fixed = TRUE) && grepl("recipe.json", p, fixed = TRUE))
  # A-309
  expect("Round 134 A-309: a studies folder that is not there is named", any(grepl("was not found", start_problems(file.path(rt, "not there")))))
  # A-299
  h <- studio_new("dbtest", rt); DBI::dbDisconnect(h$con); q <- file.path(h$dir, ".engine", "project.sqlite"); a <- err({ h <- studio_open("dbtest", rt); DBI::dbDisconnect(h$con) })
  unlink(paste0(q, c("-wal", "-shm"))); file.create(q); b <- err(studio_open("dbtest", rt)); n0 <- file.size(q); writeLines(strrep("no database ", 500), q); d <- err(studio_open("dbtest", rt))
  expect("Round 134 A-299: a study with an empty or damaged project file is not opened as a study without pairs, and the file is not changed", identical(a, "") && grepl("empty or damaged", b) && n0 == 0 && grepl("empty or damaged", d))
  # A-300
  f <- file.path(rt, "table.csv"); writeLines("good", f); cut <- atomic_write_raw; environment(cut) <- list2env(list(writeBin = function(object, con, ...) base::writeBin(object[seq_len(length(object) %/% 2)], con)), parent = environment(atomic_write_raw))
  m <- err(cut(f, charToRaw("a new and longer text")))
  expect("Round 134 A-300: a file that was only written in part does not replace the good one", grepl("SYS_DISK_FULL", m) && identical(readLines(f), "good") && !length(list.files(rt, "[.]tmp-")))
  nof <- atomic_write_raw; environment(nof) <- list2env(list(file.rename = function(...) FALSE), parent = environment(atomic_write_raw)); m <- err(nof(f, charToRaw("x")))
  expect("Round 134 A-300: a file that cannot be replaced is not called a full disk", grepl("could not be replaced", m) && !grepl("DISK_FULL", m) && identical(readLines(f), "good"))
  # A-308
  expect("Round 134 A-308: Nextcloud, ownCloud and other spellings of cloud folders are refused, an ordinary folder is not", all(vapply(c("/Users/a/Nextcloud/MR", "/Users/a/ownCloud/MR", "C:\\Users\\a\\onedrive - Uni\\MR", "/Users/a/dropbox/x"), function(x) !is.null(study_path_problem(x)), NA)) && is.null(study_path_problem("/Users/a/MR Studio")))
  # A-305
  expect("Round 134 A-305: the package list gives the repository of BWMR, gsmr2, MR-Clust and GRAPPLE", all(c("BWMR", "gsmr2", "mrclust", "GRAPPLE") %in% names(PKG_REPOS)))
  sc <- paste(readLines(file.path(args_dir, "..", "..", "contracts", "r", "script.R"), warn = FALSE), collapse = "\n")
  expect("Round 134 A-305: the check of the packages before a rerun includes readxl", grepl("pins$readxl <- \"any\"", sc, fixed = TRUE) && regexpr("pins$readxl <- \"any\"", sc, fixed = TRUE) < regexpr("absent <- names(pins)", sc, fixed = TRUE))
  # A-197: run twice with another LD matrix, and with another scale of the exposure
  st <- study_create(file.path(rt, "key")); con <- db_open(file.path(st, ".engine")); set.seed(4); n <- 12L; bx <- abs(stats::rnorm(n, .1, .02)); L <- diag(n); L2 <- L; L2[1, 2] <- L2[2, 1] <- .3
  I <- list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = "beta", data = data.frame(variant_id = sprintf("1:%d:a:g", seq_len(n) * 1000), ea = "A", oa = "G", beta_x = bx, se_x = .01, eaf_x = .3, beta_y = .3 * bx + stats::rnorm(n, 0, .01), se_y = .01, eaf_y = .3, p_x = 1e-20, p_y = .5, n_x = 1e5, n_y = 1e5, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE))
  go <- function(...) { J <- utils::modifyList(I, list(...)); isTRUE(suppressMessages(run_script_task(con, st, 1, "X", "Y", list(list(adapter = param_adapters()$ivw_mre, input = J, params = list())), replay = FALSE))$reused) }
  r <- c(go(ld = L), go(ld = L), go(ld = L2), go(ld = L2), go(ld = L2, exposure_scale = "log_or")); DBI::dbDisconnect(con)
  expect("Round 134 A-197: a saved result is used again with the same LD matrix and scale, and not with another one", identical(r, c(FALSE, TRUE, FALSE, TRUE, FALSE)))
  # screen code
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); nd <- Sys.which("node"); nd <- if (nzchar(nd)) nd else "/usr/local/bin/node"
  if (!file.exists(nd)) return(skip("SKIP: node is not on this computer; the tests of A-301 to A-307 need it\n"))
  jf <- tempfile(fileext = ".js"); part <- function(from, to) { i <- regexpr(from, js, fixed = TRUE); if (i < 1) "" else { x <- text_from(js, i); j <- regexpr(to, text_from(x, 2), fixed = TRUE); if (j < 1) "" else substr(x, 1, j) } }
  run <- function(x) { writeLines(x, jf, useBytes = TRUE); tryCatch(jsonlite::fromJSON(suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = FALSE))[1], simplifyVector = FALSE), error = function(e) list()) }
  one <- function(k, w = "") sprintf("const run_%s = (v, e, t) => { const a = '%s'; switch (a) {\n%s\n} };", k, k, part(sprintf("    case '%s':", k), "\n    case '"))
  base <- c("let sent = [], V = {}; const S = {}, render = () => {}, send = (t, o) => { sent.push(Object.assign({ t: t }, o)); }, document = { getElementById: (id) => id in V ? { value: V[id] } : null };", part("const numIn = ", "\nconst fcol "))
  # A-301
  z <- run(c(base, part("function expSave() {", "\n"), "const PUB = { F: 1 };", one("xpick"), one("jpick"), "S.study = 1; S.xsel = ['a']; S.jpre = [{ name: 'J', family: 'F' }]; run_xpick('b'); run_jpick('J'); console.log(JSON.stringify(sent));"))
  expect("Round 134 A-301: the journal and the items of the package are saved when they are chosen", length(z) == 2L && identical(unlist(z[[1]]$items), c("a", "b")) && identical(z[[2]]$journal, "J") && identical(z[[2]]$pub, "F"))
  # A-302
  z <- run(c(base, "const mvoPairs = () => [{ k: 'k1', a: 'A', b: 'B' }];", part("function mvoLeft() {", "\nfunction mvoPairs"), one("mvo_close"),
    "const go = (r, was, times) => { sent = []; V = { mvo_r_k1: r, mvo_rn_k1: '' }; S.mvoOpen = true; S.mvoMsg = {}; S.mvov = { k1: { answer: 'known', r: was } }; for (let i = 0; i < times; i++) run_mvo_close(); return [sent.length ? sent[0].items[0].r : 'none', S.mvoOpen, (S.mvoMsg || {}).k1 || '']; };",
    "console.log(JSON.stringify([go('0,3', null, 1), go('0.3', 0.3, 1), go('abc', null, 1), go('abc', null, 2), go('', null, 1)]));"))
  expect("Round 134 A-302: a correlation that was typed but not saved is not lost when the window is closed", length(z) == 5L && identical(as.numeric(z[[1]][[1]]), .3) && isTRUE(z[[1]][[2]]) && identical(z[[2]][[1]], "none") && identical(z[[2]][[2]], FALSE) && isTRUE(z[[3]][[2]]) && grepl("between -1 and 1", z[[3]][[3]]) && identical(z[[4]][[2]], FALSE) && identical(z[[5]][[2]], FALSE))
  # A-303
  z <- run(c(base, part("function pjSave() {", "\n// Drag"), "S.pj = { mode: 'new', name: 'T' }; pjSave(); pjSave(); console.log(JSON.stringify([sent.length]));"))
  expect("Round 134 A-303: a new project is asked for once, however often Enter is pressed", length(z) == 1L && z[[1]] == 1 && lengths(regmatches(js, gregexpr("pjSave()", js, fixed = TRUE))) == 2L)
  # A-304, A-306: the real key handler with a window of its own
  key <- part("    let modal = $root().querySelector('[aria-modal=\"true\"]');", "\n    if ((e.key === 'Enter' || e.key === ' ')")
  z <- run(c(base, part("function parOk(", "\n"), part("function parCommit(", "\nfunction onChange("), "global.window = { scrollY: 0, scrollX: 0, scrollTo: () => {} }; global.requestAnimationFrame = (f) => f();", "const SCH = { nboot: { type: 'integer', min: 100, max: 10000 } }, schOf = (k) => SCH[k], paramVal = (t) => Number(t.value);",
    "let clicks = []; const bg = { getAttribute: () => 'rm_bg', click: () => clicks.push('bg') }, cta = { disabled: false, style: {}, click: () => clicks.push('cta') }, box = { closest: () => bg, querySelector: () => cta, querySelectorAll: () => [], contains: () => true }, $root = () => ({ querySelector: () => box });",
    "const onChange = (e) => { const was = S.parWas; S.parWas = null; if (!parOk(SCH.nboot, Number(e.target.value)) && was) S.params.nboot = was.v; };",
    sprintf("const press = (k, t) => { clicks = []; const e = { key: k, target: t, preventDefault: () => {} }; (() => {\n%s\n})(); return clicks.join(); };", key),
    "const el = (v) => ({ tagName: 'INPUT', value: v, getAttribute: (a) => a === 'data-param' ? 'nboot' : null }); const typ = (v, k) => { S.parWas = { k: 'nboot', v: 1000 }; S.params = { nboot: 2000 }; const c = press(k, el(v)); return [c, S.params.nboot]; };",
    "const plain = { tagName: 'INPUT', getAttribute: () => null }; const off = () => { cta.style.pointerEvents = 'none'; const c = press('Enter', plain); cta.style = {}; return c; };",
    "console.log(JSON.stringify([typ('20000', 'Enter'), typ('20000', 'Escape'), typ('2000', 'Enter'), press('Escape', plain), press('Enter', plain), off()]));"))
  expect("Round 134 A-306: a refused value typed before Enter or Escape goes back to the value before typing, and Enter leaves the window open", length(z) == 6L && identical(z[[1]][[1]], "") && identical(as.numeric(z[[1]][[2]]), 1000) && identical(as.numeric(z[[2]][[2]]), 1000) && identical(z[[3]][[1]], "cta") && identical(as.numeric(z[[3]][[2]]), 2000))
  expect("Round 134 A-304: Escape closes a window in the same way as a click beside it", length(z) == 6L && identical(z[[4]], "bg") && !grepl("else if (S.rm) S.rm = null", js, fixed = TRUE))
  expect("Round 134 A-303: Enter does not press a main button that is switched off", length(z) == 6L && identical(z[[5]], "cta") && identical(z[[6]], ""))
  w <- regmatches(js, gregexpr("class=\"modal-bg\"[^>]*>", js))[[1]]
  expect("Round 134 A-304: every window except the one for a lost connection can be closed beside it", sum(!grepl("data-a=", w, fixed = TRUE)) == 1L && length(w) >= 14L)
  # A-307
  z <- run(c(base, "const LD_URL = 'u'; let ok = true; Object.defineProperty(globalThis, 'navigator', { configurable: true, value: { clipboard: { writeText: () => ok ? Promise.resolve() : Promise.reject(new Error('x')) } } });", one("ld_copy_url"),
    "(async () => { run_ld_copy_url(); await new Promise((r) => setTimeout(r, 5)); const a = S.ldFile.copied; ok = false; run_ld_copy_url(); await new Promise((r) => setTimeout(r, 5)); console.log(JSON.stringify([a, S.ldFile.copied])); })();"))
  expect("Round 134 A-307: the link is not called copied when copying failed", length(z) == 2L && isTRUE(z[[1]]) && identical(z[[2]], "no"))
  # A-110: the text of the model in the Results tile
  z <- run(c(base, part("const IVW_TXT = ", "\n"), part("const modelTxt = ", "\n"), "const MSHORT = (m) => m; console.log(JSON.stringify(['fixed', 'mre', undefined].map((x) => modelTxt('ivw_mre', { settings: { ivw_model: x } })).concat([modelTxt('egger', {})])));"))
  expect("Round 134 A-110: the Results tile gives the model that was run", length(z) == 4L && identical(z[[1]], "IVW, fixed effect") && grepl("without the fixed-effect floor", z[[2]]) && grepl("random effects", z[[3]]) && identical(z[[4]], "egger"))
})
local({
  lu <- function(k, a, b) exp(stats::runif(k, log(a), log(b))); q <- function(x) { u <- NULL; utils::capture.output(u <- x); u }
  set.seed(1028); k <- 40; sy <- lu(k, .004, .02); sx <- lu(k, .003, .008); b <- stats::runif(k, .03, .12) * sample(c(-1, 1), k, TRUE); bx <- b + stats::rnorm(k, 0, sx); by <- .3 * b + stats::rnorm(k, 0, sy)
  d <- data.frame(variant_id = paste0("rs", seq_len(k)), ea = "A", oa = "G", beta_x = bx, se_x = sx, eaf_x = .3, beta_y = by, se_y = sy, eaf_y = .3, n_x = 1e5, n_y = 1e5, harmonise_action = "aligned", mr_keep = TRUE, stringsAsFactors = FALSE)
  P <- param_adapters(); go <- function(id, I) { f <- tempfile("p"); dir.create(f); on.exit(unlink(f, recursive = TRUE)); i <- materialise_pair(f, list(list(adapter = P[[id]], input = I, params = list())), 1L); q(run_in_dir(f, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i[[id]]$script_file), envir = new.env(parent = globalenv())))))); read_method_results(f, id) }
  I <- list(kind = "pair_iv", data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta"); m <- MendelianRandomization::mr_input(bx, sx, by, sy)
  p <- tryCatch(q(MendelianRandomization::mr_lasso(m)), error = function(e) NULL); r <- tryCatch(go("lasso", I), error = function(e) NULL)
  expect("Round 134 A-311: MR-Lasso gives its estimate where the function of the package stops at a penalty value without variants", NROW(r$estimates) == 1L && abs(r$estimates$estimate - .3) < .05 && (!is.null(p) || any(grepl("in the script by the rule of the package", r$diagnostics$note))))
  by2 <- by + c(rep(.05, 8), rep(0, k - 8)); I2 <- I; I2$data$beta_y <- by2; p <- q(MendelianRandomization::mr_lasso(MendelianRandomization::mr_input(bx, sx, by2, sy))); r <- go("lasso", I2)
  expect("Round 134 A-311: where the package runs, MR-Lasso is that of the package, and its penalty rule is the one in the script", abs(r$estimates$estimate - p@Estimate) < 1e-9 && abs(r$estimates$se - p@StdError) < 1e-9 && any(grepl("chosen by the package", r$diagnostics$note)) && exists("lasso_lambda") && abs(lasso_lambda(bx, by2, sy) - p@Lambda) < 1e-9)
  n <- 0L; ok <- TRUE; same <- TRUE; for (s in 1:60) { set.seed(3000 + s); y <- lu(k, .004, .02); B <- matrix(stats::rnorm(2 * k, 0, .05), k); X <- B + stats::rnorm(2 * k, 0, .004); Y <- drop(B %*% c(.3, -.2)) + stats::rnorm(k, 0, y); f <- tryCatch(q(MendelianRandomization::mr_mvlasso(MendelianRandomization::mr_mvinput(X, matrix(.004, k, 2), Y, y))), error = function(e) NULL)
    if (!is.null(f)) { same <- same && exists("lasso_lambda") && abs(lasso_lambda(X, Y, y) - f@Lambda) < 1e-9; next }
    if (n >= 1L) next
    n <- n + 1L; D <- data.frame(variant_id = paste0("rs", seq_len(k)), ea = "A", oa = "G", beta_x_1 = X[, 1], se_x_1 = .004, n_x_1 = 1e5, beta_x_2 = X[, 2], se_x_2 = .004, n_x_2 = 1e5, beta_y = Y, se_y = y, n_y = 1e5, mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE)
    r <- tryCatch(go("mvlasso", list(kind = "multi_iv", data = D, exposure_ids = c("x1", "x2"), outcome_id = "y", outcome_scale = "beta")), error = function(e) NULL); ok <- NROW(r$estimates) == 2L && all(abs(r$estimates$estimate - c(.3, -.2)) < .1) }
  expect("Round 134 A-311: MVMR-Lasso does the same with several exposures", ok && same)
  js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8", warn = FALSE); nd <- Sys.which("node"); if (!nzchar(nd) && file.exists("/usr/local/bin/node")) nd <- "/usr/local/bin/node"
  i <- grep("^function noticeIn\\(", js); if (!nzchar(nd)) skip("SKIP  Round 134 A-312: node is not available here\n") else { f <- tempfile(fileext = ".js")
    writeLines(c("let modalOpen = true; const S = { notice: { kind: 'err', msg: 'BAD' } }; const noticeBar = () => '<b>' + S.notice.msg + '</b>';", if (length(i)) js[i + 0:4] else "const noticeIn = (h) => h;",
      "const a = noticeIn('<main><b>BAD</b></main><div role=\"dialog\" aria-modal=\"true\" style=\"x\">BOX</div>'), b = noticeIn('<main><b>BAD</b></main>'); S.notice = { kind: 'err', msg: 'NEW' }; modalOpen = false; const c = noticeIn('<main><b>NEW</b></main><div role=\"dialog\" aria-modal=\"true\">BOX</div>');",
      "console.log([a.indexOf('<main></main>') === 0 && a.indexOf('BAD') > a.indexOf('aria-modal') && a.indexOf('BAD') < a.indexOf('BOX'), b === '<main><b>BAD</b></main>', c.indexOf('<main><b>NEW</b></main>') === 0].join(' '))"), f)
    o <- suppressWarnings(system2(nd, shQuote(f), stdout = TRUE, stderr = TRUE)); expect("Round 134 A-312: a message that appears while a window is open stands at the top of that window, others on the page", identical(o, "true true true")) }
  has <- function(x) any(grepl(x, js, fixed = TRUE)); g <- grep("THEME_GROUPS.map", js, value = TRUE, fixed = TRUE)
  expect("Round 134 A-313: the last theme card of the setup is not stretched, and the button of a check card stands below its text", !any(grepl("flex-wrap:wrap;gap:12px\">' + g[1]", g, fixed = TRUE)) && !any(grepl("margin-top:-4px", js[grep("^function checkBtn", js) + 0:4], fixed = TRUE)))
  expect("Round 134 A-314: two exposures whose names begin alike are written in full beside their conditional F and in the heading", !any(grepl("nowrap", grep("^const h1pair", js, value = TRUE))) && !any(grepl("ellipsis", grep("Conditional F (strength given", js, value = TRUE, fixed = TRUE))))
  expect("Round 134 A-315: the help and the report say what the intercept of radial MR-Egger stands for and what the standard error of Rucker's framework leaves out", grepl("units of the outcome standard error", METHOD_WHY[["radegger"]]) && grepl("uncertainty of the choice", METHOD_WHY[["rucker"]]) && any(grepl("uncertainty of the selection", deparse(.report_text_uni, width.cutoff = 500L))))
})
local({
  err <- function(x) tryCatch({ force(x); "" }, error = conditionMessage)
  js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8", warn = FALSE); nd <- Sys.which("node"); if (!nzchar(nd) && file.exists("/usr/local/bin/node")) nd <- "/usr/local/bin/node"
  if (!nzchar(nd)) skip("SKIP  Round 134 A-331: node is not available here\n") else {
    fn <- function(n) { i <- grep(paste0("^function ", n, "\\("), js)[1]; if (is.na(i)) return(character()); z <- if (grepl("}[^{}]*$", js[i]) && lengths(regmatches(js[i], gregexpr("{", js[i], fixed = TRUE))) == lengths(regmatches(js[i], gregexpr("}", js[i], fixed = TRUE)))) i else i - 1L + which(js[i:length(js)] == "}")[1]; js[i:z] }
    a <- grep("^function selSig", js); z <- grep("^function startRun", js); jf <- tempfile(fileext = ".js")
    writeLines(c("const nm = (i) => ({ id: i, name: i.replace('lib:', '') }), sent = [], calls = []; let S; const fresh = (o) => { S = Object.assign({ study: { name: 's' }, kind: 'basic', screen: 'data', ex: ['lib:a'], out: ['lib:y'], med: [], pairs: [], payloads: {}, aim: '', prereg: false, parked: {}, methods: ['ivw'], cat: { exposures: ['lib:a', 'lib:b', 'lib:m1', 'lib:m2', 'sim1'].map(nm), outcomes: ['lib:y', 'lib:z', 'lib:a', 'lib:m1', 'lib:m2'].map(nm) } }, o || {}); sent.length = 0; };",
      "const isLib = (x) => /^lib:/.test(x), orphanBusy = () => false, send = (t, x) => { sent.push([t, x]); }, revpBad = () => false, liveEnd = () => 0, go = (x) => { calls.push(x); }, render = () => 0, kindMethods = () => [{ id: 'ivw' }], defMethods = () => ['d'], chkMv = () => true;",
      js[grep("^const PREP_EVS", js)], js[grep("^const sidNow", js)], fn("selKinds"), js[a:(z - 1L)], fn("outUnprepared"), fn("prepFailOut"), fn("chkSend"), fn("prepAgain"), fn("chkApplied"), fn("handle"),
      "if (typeof selKeep === 'undefined') { global.selKeep = () => 0; global.selBack = () => 0; }",
      "const r = {}, T = (k, f) => { try { r[k] = !!f(); } catch (e) { r[k] = false; } };",
      "const med = () => S.pairs.filter((p) => p.med && p.med.m).map((p) => p.med.m + ':' + p.med.m_out).join();",
      "T('late', () => { fresh({ kind: 'mediation', med: ['lib:m1'] }); buildPairs(); S.medBusy = true; const old = sidNow(); S.med = ['lib:m2']; buildPairs(); const free = !S.medBusy; S.medBusy = true; handle({ t: 'med_ready', sid: old, r: { ok: true, m_out: ['lib:M1'], m_inst: ['lib:M1i'] } }); const kept = S.medBusy && /undefined/.test(med()) && !/M1$/.test(med()); handle({ t: 'med_ready', sid: sidNow(), r: { ok: true, m_out: ['lib:M2'], m_inst: ['lib:M2i'] } }); return free && kept && med() === 'lib:m2:lib:M2,lib:m2:lib:M2'; });",
      "T('late1', () => { fresh(); buildPairs(); const old = sidNow(); S.oprepBusy = true; S.ex = ['lib:b']; buildPairs(); handle({ t: 'out_ready', sid: old, rows: [{ ok: true, out: 'lib:y for a' }] }); return S.pairs[0].out === 'lib:y' && !S.pairs[0].outReady; });",
      "T('late2', () => { fresh({ kind: 'bidir' }); buildPairs(); const old = sidNow(); S.revBusy = true; S.ex = ['lib:b']; buildPairs(); handle({ t: 'bidir_ready', sid: old, rows: [{ ok: true, ex: 'lib:y', out: 'lib:a' }] }); const p = S.pairs.find((x) => x.rev); return p.out === 'lib:b' && !p.revReady; });",
      "T('parked', () => { fresh(); buildPairs(); const old = sidNow(), P = { selGen: S.selGen, medBusy: true, facts: 1 }; S.study = { name: 'other' }; S.selGen = 999; S.parked = { s: P }; handle({ t: 'med_ready', sid: 's #998', r: {} }); const still = P.medBusy === true; handle({ t: 'med_ready', sid: old, r: {} }); return still && P.medBusy === false; });",
      "T('lost', () => { fresh(); buildPairs(); S.screen = 'question'; S.cat.exposures = S.cat.exposures.filter((x) => x.id !== 'lib:a'); S.kind = 'bidir'; const a1 = selTake('data'), a2 = selTake('home'), a3 = selTake('check'); return a1[0] === 'data' && a2[0] === 'home' && a3[0] === 'data' && /not in the Data library/.test(a3[1]) && S.pairs.length === 1; });",
      "T('kind', () => { fresh(); buildPairs(); S.pairs[0].folder = 'P01'; S.planSig = JSON.stringify(['basic', '', false]); S.screen = 'question'; S.kind = 'bidir'; selTake('home'); const none = !sent.some((x) => x[0] === 'plan_update'); S.aim = 'why'; selTake('home'); const l = sent.filter((x) => x[0] === 'plan_update'); return none && l.length === 1 && l[0][1].kind === 'basic' && l[0][1].aim === 'why'; });",
      "T('kind2', () => { fresh(); buildPairs(); S.planSig = JSON.stringify(['basic', '', false]); S.screen = 'question'; S.kind = 'bidir'; selTake('data'); const l = sent.filter((x) => x[0] === 'plan_update'); return S.pairs.length === 2 && l.length === 1 && l[0][1].kind === 'bidir'; });",
      "T('keep', () => { fresh(); buildPairs(); S.pairs[0].folder = 'P01'; S.payloads = { P01: 1 }; selKeep(); const n0 = sent.length; S.ex = ['lib:a', 'lib:b']; selKeep(); selKeep(); const x = sent[sent.length - 1], n1 = sent.length; const so = x[1].sel; fresh(); buildPairs(); S.pairs[0].folder = 'P01'; selBack(so); return n0 === 0 && n1 === 1 && x[0] === 'sel_save' && x[1].name === 's' && S.ex.join() === 'lib:a,lib:b' && selStale(); });",
      "T('keep2', () => { fresh({ out: [] }); S.selSig = JSON.stringify(['basic', [], [], [], '']); selKeep(); return sent.length === 1 && sent[0][1].sel.ex[0] === 'lib:a' && sent[0][1].sel.out.length === 0; });",
      "T('keep3', () => { fresh(); buildPairs(); S.payloads = { P01: 1 }; selKeep(); S.pairs[0].folder = 'P02'; selKeep(); return sent.length === 2 && sent[0][1].sel.ex[0] === 'lib:a' && sent[1][1].sel === null; });",
      "T('run', () => { fresh(); buildPairs(); S.run = { state: 'done', results: [{ ok: true }] }; S.ex = ['lib:b']; selTake('check'); return S.run === null; });",
      "T('apply', () => { fresh({ kind: 'multi', ex: ['lib:a', 'lib:b'] }); buildPairs(); S.pairs[0].mvReady = true; S.run = { state: 'running' }; chkSend({}); const no = !sent.length && /running/.test(S.chkMsg); chkApplied({ ok: true, opts: {} }); return no && S.pairs[0].mvReady === true; });",
      "T('mixed', () => { fresh({ ex: ['sim1'] }); S.selSig = ''; const x = selTake('check'); return x[0] === 'data' && /simulated trait/.test(x[1]); });",
      "console.log(JSON.stringify(r))"), jf, useBytes = TRUE)
    o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) list()); ok <- function(...) all(vapply(c(...), function(k) isTRUE(r[[k]]), TRUE))
    if (!length(r)) cat(utils::head(o, 6), sep = "\n")
    expect("Round 134 A-331: a lookup that ends after the datasets were changed is not taken for the new pairs (mediation, single and bidirectional)", ok("late", "late1", "late2"))
    expect("Round 134 A-331: a study that waits in the background takes only the answer for its own pairs", ok("parked"))
    expect("Round 134 A-332: a chosen dataset that was removed from the library does not block the Question step", ok("lost"))
    expect("Round 134 A-333: looking at another study type does not change the saved type; it is saved with the pairs made for it", ok("kind", "kind2"))
    expect("Round 134 A-334: a selection without pairs is kept and is there again when the study is opened", ok("keep", "keep2", "keep3"))
    expect("Round 134 A-335: the Run screen does not show the finished run of earlier pairs under the names of new ones", ok("run") && any(grepl("if (!S.run) return frame('study', 'run'", js, fixed = TRUE)))
    gl <- js[grep("^function go\\(", js) + 0:35]
    expect("Round 134 A-336: during a run no settings are applied and no pair is prepared again or taken out", ok("apply") && sum(lengths(regmatches(gl, gregexpr("&& !hold && ", gl, fixed = TRUE)))) == 4L)
    expect("Round 134 A-340: simulated and imported traits cannot be combined through the side bar either", ok("mixed")) }
  ap <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8")
  rt <- tempfile("root"); dir.create(rt); h <- studio_new("Sel", root = rt); on.exit(try(DBI::dbDisconnect(h$con), silent = TRUE)); study_plan_save(h, list(kind = "basic", aim = "", prereg = FALSE, sample = TRUE)); rv <- list(h = h); a <- list(kind = "basic", aim = "new", prereg = FALSE, name = "Sel", sel = list(kind = "basic", ex = list("lib:a"), out = list(), med = list(), revp = ""))
  l <- grep("^        plan_update = ", ap); eval(parse(text = sub(",$", "", sub("^ *plan_update = ", "", ap[l]))), list2env(list(rv = rv, a = a, req = function(x) x), parent = globalenv())); p <- ui_state_get(h$con, "plan")
  expect("Round 134 A-333: a changed aim leaves the mark of the sample study in place", identical(p$aim, "new") && isTRUE(p$sample))
  i <- grep("^        sel_save = ", ap); if (length(i)) eval(parse(text = c("{", ap[i + 1L], "}")), list2env(list(rv = rv, a = a), parent = globalenv())); s <- ui_state_get(h$con, "sel_open")
  expect("Round 134 A-334: the engine keeps the selection with the study, sends it when the study is opened and forgets it when a run starts", identical(unlist(s$ex), "lib:a") && any(grepl("sel_open = tryCatch(ui_state_get(h$con, \"sel_open\")", ap, fixed = TRUE)) && any(grepl("ui_state_set(rv$h$con, \"sel_open\", a$sel_open %||% list())", ap, fixed = TRUE)))
})
local({
  rt <- tempfile("root"); dir.create(rt); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os))
  mk <- function(nm, id, tr) { d <- file.path(library_dir(), nm); dir.create(d, recursive = TRUE, showWarnings = FALSE); atomic_write_text(file.path(d, "recipe.json"), jsonlite::toJSON(list(trait = nm, source = list(type = "opengwas", id = id, trait = tr), facts = list(kind = "continuous", ancestry = "EUR")), auto_unbox = TRUE)) }
  mk("BMI one", "ieu-a-2", "Body mass index"); mk("BMI again", "ieu-a-2", "Body mass index"); mk("CAD", "ieu-a-7", "Coronary heart disease")
  h <- studio_new("One GWAS twice", root = rt); on.exit(DBI::dbDisconnect(h$con), add = TRUE); r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  pr <- function(e, f = NULL) list(ex = paste0("lib:", e), out = "lib:CAD", exName = e, outName = "CAD", folder = f, methods = list("ivw_mre", "egger"))
  ui_state_set(h$con, "pairs", list(pr("BMI one", r$pair_folder))); ui_state_set(h$con, "left_out", list(c(pr("BMI again"), list(why = "no instruments"))))
  a <- tryCatch({ k <- build_package(h, c("report", "text"), 140); paste(gsub("<[^>]+>", " ", readLines(file.path(k$dir, "report.html"), warn = FALSE, encoding = "UTF-8")), collapse = "\n") }, error = conditionMessage); m <- regmatches(a, regexpr("analysis of [^.]{5,220} was left out", a))
  expect("Round 134 A-365: the left-out copy of a GWAS that was saved twice has another name than the analysed copy", length(m) == 1L && grepl("Body mass index (dataset BMI again)", m, fixed = TRUE) && grepl("Body mass index (dataset BMI one)", a, fixed = TRUE))
  sd <- tempfile("st"); dir.create(sd); k <- file.path(.bg_jobs_dir(sd), "x1"); dir.create(k, recursive = TRUE); saveRDS(list(t = "facts", a = list(sid = "S #1")), file.path(k, "args.rds")); ap <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8")
  expect("Round 134 A-366: the message about a task whose progress cannot be read names its set of pairs", exists(".bg_job_sid") && identical(.bg_job_sid(k), "S #1") && is.na(.bg_job_sid(tempfile())) && any(grepl("sid = .bg_job_sid(job)), auto_unbox", ap[grep("could not read the progress of a background task", ap)], fixed = TRUE)))
  expect("Round 134 A-368: the names on the screen look at the planned pairs that were left out as well", any(grepl(".left_pairs(h)", deparse(annot_screen), fixed = TRUE)) && any(grepl("od_ <- .disp_scope(c(Filter(", ap, fixed = TRUE)) && any(grepl("P = (S.pairs || []).concat(S.revFailed || [])", readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), fixed = TRUE)))
})
local({
  ap <- readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"); i <- grep("^    act_fail <- function", ap)[1]; j <- grep("^    fx <- new.env\\(\\)", ap)[1]; e <- grep("^    feas_go <- function", ap)[1]; out <- character(); jd <- tempfile("job"); dir.create(jd)
  en <- new.env(parent = globalenv()); en$ev <- function(t, msg = "", job_t = "", sid = "", feas = "", ...) out <<- c(out, paste(t, msg, job_t, sid, feas)); saveRDS(list(t = "facts", a = list(sid = "S #7")), file.path(jd, "args.rds")); .bg_write_status(jd, state = "error", t = "facts")
  if (!is.na(i)) { eval(parse(text = ap[i:(i + 1L)]), en); en$act_fail("mv_prepare", list(sid = "S #2"), "disk full"); en$act_fail("job_retry", list(job = jd), "disk full"); en$act_fail("settings_open", list(), "x") }
  expect("Round 134 A-374: a background task that cannot be created names itself and its pairs, also after Retry; other actions do not", identical(out, c("error disk full mv_prepare S #2 ", "error disk full facts S #7 ", "error x   ")))
  out <- character(); en$rv <- list(h = list(dir = "A")); en$isolate <- function(x) x; en$.bg_tok_vars <- function() list(); en$study_id <- function(d) d; en$bg_start <- function(...) stop("disk full"); en$bg_watch <- function(job, ...) force(job); eval(parse(text = ap[j:e]), en); try(en$facts_go(list(sid = "S #1")), silent = TRUE); en$feas_go(list(sid = "S #1"))
  expect("Round 134 A-374: a reading of the pairs that could not start is not waited for", identical(out, "feas_none   S #1 "))
  a <- tryCatch(.ctx_apart(list(list(mv = TRUE, p = list(ex = list("lib:A", "lib:B"), out = "lib:Y", exName = "LDL + HDL", outName = "CAD")), list(p = list(ex = list("lib:A2", "lib:B"), out = "lib:Y", exName = "LDL + HDL", outName = "CAD")))), error = function(e) NULL)
  expect("Round 134 A-375: a joint set that was left out has another name than the analysed set of the same traits, whose own name stays", identical(vapply(a, function(x) x$p$exName, ""), c("LDL + HDL", "LDL + HDL (dataset A2 + B)")))
  rt <- tempfile("r"); dir.create(rt); h <- studio_new("Old plan", root = rt); on.exit(DBI::dbDisconnect(h$con), add = TRUE); ui_state_set(h$con, "left_out", list(list(ex = "lib:Q one", out = "lib:Y", why = "w"))); p <- .left_pairs(h)
  expect("Round 134 A-375: a left-out pair saved without names is named by its datasets", identical(c(p[[1]]$exName, p[[1]]$outName), c("Q one", "Y")))
})
local({
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); jf <- tempfile(fileext = ".js")
  f <- function(n) { i <- grep(paste0("^function ", n, "\\("), js); if (!length(i)) return(character()); if (grepl("}( *//.*)?$", js[i[1]]) && !grepl("^}", js[i[1] + 1L]) && lengths(regmatches(js[i[1]], gregexpr("{", js[i[1]], fixed = TRUE))) == lengths(regmatches(js[i[1]], gregexpr("}", js[i[1]], fixed = TRUE)))) return(js[i[1]]); js[i[1]:(i[1] + grep("^}", js[(i[1] + 1L):(i[1] + 60L)])[1])] }
  k <- function(n) js[grep(paste0("^    case '", n, "':"), js)[1]]
  go <- function(x) { writeLines(x, jf, useBytes = TRUE); o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(as.character(unlist(jsonlite::fromJSON(utils::tail(o, 1)))), error = function(e) o); c(r, rep("", 30)) }
  base <- c("let S, stale = false; const asked = [], out = [], render = () => {}, liveEnd = () => {}, otherRun = () => '', orphanBusy = () => false, selStale = () => stale, sidNow = () => S.study.name, valRows = (l) => ((S.valid && S.valid.rows) || []).filter((r) => r.level === l), send = (t) => { if (S._quiet) { (S._deferred = S._deferred || []).push(t); return; } asked.push(t); }, go = (x) => { S.notice = null; asked.push('go ' + x); }, runNext = () => { asked.push(S.run.keep ? 'RUN keep' : 'RUN'); }, pairSpec = () => ({ methods: ['ivw_mre'] });",
    "const st = () => { out.push(asked.splice(0).join('+') + '|' + ((S.notice || {}).msg || '')); }, T = (o) => Object.assign({ study: { name: 'B' }, screen: 'results', methods: ['ivw_mre'], valid: { rows: [] }, facts: [1], pairs: [{ ex: 'lib:a', out: 'lib:b', folder: 'P01' }], parked: {} }, o || {});",
    js[grep("^const isLib", js)], js[grep("^const STUDY_KEYS", js)], f("studySnap"), f("studyLoad"), f("inStudy"), f("prepAgain"), f("notChecked"), js[grep("^function outUnprepared", js)], f("valAsk"), f("factsAsk"), f("addedDone"), f("runKey"), f("methodsNext"), f("valWait"), f("valDone"), f("runAdded"), f("startRun"), f("leftOut"), f("draftSave"), f("dsRedo"), f("dsNew"), f("dsAsk"), "const setTimeout = (g) => { later.push(g); }, later = [];",
    "function h(m) { switch (m.t) {", k("validation"), k("facts"), "} }")
  r <- go(c(base,
    "S = T({ valid: null }); startRun(); st(); S.parked.A = Object.assign(studySnap(), { study: { name: 'A' }, valid: null, validBusy: true });",
    "inStudy('A', () => h({ t: 'validation', rows: [{ level: 'BLOCK' }], msg: '' })); st(); out.push(String(S.parked.A.valid.rows.length)); h({ t: 'validation', rows: [], msg: '' }); st();",
    "S = T({ valid: { rows: [], msg: 'x' } }); startRun(); S.parked.A = Object.assign(studySnap(), { study: { name: 'A' }, valAgain: false, valid: null, validBusy: true }); inStudy('A', () => h({ t: 'validation', rows: [], msg: 'y' })); out.push(String(!!S.parked.A.valid.again) + String(!!S.valAgain)); console.log(JSON.stringify(out));"))
  expect("Round 134 A-376: the answer for a study in the background leaves the message of the open study, which then gets its own answer", grepl("^validate[|]The data of the pairs are being", r[1]) && identical(sub("^[|]", "", r[2]), sub("^validate[|]", "", r[1])) && identical(r[3], "1") && grepl("^[|]The data of the pairs are checked", r[4]))
  expect("Round 134 A-376: the one repeat of a check that could not finish is counted for its own study", identical(r[5], "falsetrue"))
  r <- go(c(base,
    "S = T({ facts: null, valid: null }); stale = true; runAdded(); st(); h({ t: 'facts', facts: [{ ex_id: 'lib:a' }] }); st(); h({ t: 'validation', rows: [], msg: '' }); st(); runAdded(); st();",
    "S = T({ facts: null, valid: null }); stale = false; runAdded(); asked.length = 0; h({ t: 'facts', facts: [{ error: 'no variants' }] }); st();",
    "S = T({ facts: null, valid: null, pairs: [{ ex: 'lib:a', out: 'lib:b', folder: 'P01' }, { ex: 'lib:b', out: 'lib:a', rev: true, folder: null }] }); runAdded(); st(); stale = true; runAdded(); st(); stale = false;",
    "S = T({ facts: null, factsBusy: true }); runAdded(); st(); console.log(JSON.stringify(out));"))
  expect("Round 134 A-378, A-379: methods added on Results of a study that was opened again run on the analysed pairs, with every method they have, also when other datasets are chosen on Data", grepl("^facts[|]The methods are added", r[1]) && grepl("^validate[|]The data of the pairs are being", r[2]) && grepl("^[|]The data of the pairs are checked", r[3]) && grepl("RUN keep", r[4], fixed = TRUE) && !any(grepl("go check", r[1:4], fixed = TRUE)))
  expect("Round 134 A-378: when no pair can be read the message gives the reason", grepl("^[|]The data of the pairs could not be read: no variants", r[5]))
  expect("Round 134 A-378: pairs that were never prepared go through Check, but not over a changed selection", grepl("^go check[|]The methods are added. Some pairs", r[6]) && grepl("^[|]The methods are added, but some pairs", r[7]))
  expect("Round 134 A-378: the data are not asked for twice", grepl("^[|]The methods are added", r[8]))
  r <- go(c(base, "const sent = []; const S0 = T({ pairs: [{ ex: 'lib:a', out: 'lib:b', folder: null }], params: {}, revFailed: [{ ex: 'lib:c', out: 'lib:b', exName: 'C', outName: 'B', revFail: 'no data' }] }); S = S0;",
    sub("send = (t) =>", "send = (t, p) =>", "const keep = asked.push; asked.push = function (x) { return keep.call(asked, x); };"),
    "draftSave(); st(); draftSave(); st(); S.revFailed = []; draftSave(); st(); console.log(JSON.stringify(out.concat(leftOut().length, String(/left_out: lo, left_none: !lo.length/.test(draftSave.toString())))));"))
  expect("Round 134 A-377: a draft is written again when a pair could not be prepared, or can be again, and carries these pairs", identical(r[1:5], c("draft_save|", "|", "draft_save|", "0", "true")))
  r <- go(c(base, "S = T({ valid: null }); valAsk(); valAsk(); valAsk(); st(); startRun(); st(); h({ t: 'validation', rows: [{ level: 'BLOCK' }], msg: '' }); st(); out.push(String(S.validBusy)); h({ t: 'validation', rows: [], msg: '' }); st(); out.push(String(S.validBusy)); console.log(JSON.stringify(out));"))
  expect("Round 134 A-381: a check asked for while one runs follows it, and a run waits for the last answer", identical(r[1], "validate|") && grepl("^[|]The data of the pairs are being", r[2]) && grepl("^validate[|]The data of the pairs are being", r[3]) && identical(r[4], "true") && grepl("^[|]The data of the pairs are checked", r[5]) && identical(r[6], "false"))
  r <- go(c(base, "const Q = (o) => T(Object.assign({ valid: { rows: [{ level: 'BLOCK' }] }, validAsked: true, pairs: [{ ex: 'lib:a', out: 'lib:b', mv: true, mvReady: true }, { ex: 'lib:c', out: 'lib:d', mvReady: true }] }, o || {})), q = () => { out.push([!!S.facts, !!S.valid, !!S.validAsked, S.pairs.map((p) => !!p.mvReady).join('+')].join(',')); };",
    "S = Q(); S.parked.A = Object.assign(studySnap(), { study: { name: 'A' } }); dsNew('zz'); q(); dsNew('b'); q(); S.parked.A.pairs[0].mvReady = true; out.push(String(S.parked.A.valid)); S = Q({ run: { state: 'running' } }); dsNew('a'); q(); S = Q({ pairs: [{ ex: 'lib:t', out: 'lib:b', med: { x: 'lib:x', y: 'lib:y', ms: ['lib:m1'] }, medReady: true, mvReady: false }] }); dsNew('m1'); q(); console.log(JSON.stringify(out));"))
  expect("Round 134 A-382: a dataset saved again under its name is read, prepared and checked again by the open study and by one in the background that uses it, not by others", identical(r[1:5], c("true,true,true,true+true", "false,false,false,false+true", "null", "true,true,true,true+true", "false,false,false,false")))
  expect("Round 134 A-382: every way of saving a dataset tells the studies", grepl("if (trait) dsNew(trait);", js[grep("^function pendPush", js)], fixed = TRUE) && any(grepl("if (was && !was[j.key] && !S.fgFor[j.key]) dsNew(j.name || j.trait)", js, fixed = TRUE)))
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  body <- sub("^draft_save = ", "", regmatches(ap, regexpr("(?s)draft_save = \\{.*?\n        \\}", ap, perl = TRUE))); h <- studio_new("Round 134 draft left"); rv <- list(h = h)
  run <- function(a) eval(parse(text = body), list2env(list(a = c(list(name = study_id(h$dir), design = list(list(ex = "lib:a", out = "lib:b")), step = 2L), a), rv = rv), parent = globalenv())); n <- function() vapply(if ("key" %in% names(formals(.left_pairs))) .left_pairs(h, "draft_left") else .left_pairs(h), function(p) p$exName, "")
  run(list(left_out = list(list(ex = "lib:c", out = "lib:b", exName = "C", outName = "B", why = "no data")), left_none = FALSE)); a <- n(); run(list()); b <- n(); run(list(left_none = TRUE)); d <- n(); DBI::dbDisconnect(h$con)
  expect("Round 134 A-377: the study keeps a planned pair that could not be prepared before its first run, until it can be", identical(a, "C") && identical(b, "C") && !length(d))
  if (exists(".lib_host")) { x <- .lib_host(); e <- environment(.lib_host); expect("Round 134 A-380: the number of this computer stays the same and does not rest on its name alone", identical(x, .lib_host()) && grepl("^[0-9]+$", x) && grepl("user", paste(deparse(.lib_host), collapse = ""), fixed = TRUE)) }
})
local({
  nd <- Sys.which("node"); if (!nzchar(nd)) { skip("SKIP  a test of Round 134 needs node\n"); return(invisible()) }
  js <- readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"); jf <- tempfile(fileext = ".js"); br <- function(x, k) lengths(regmatches(x, gregexpr(k, x, fixed = TRUE)))
  f <- function(n) { i <- grep(paste0("^function ", n, "\\("), js); if (!length(i)) return(character()); if (br(js[i[1]], "{") == br(js[i[1]], "}")) return(js[i[1]]); js[i[1]:(i[1] + grep("^}", js[(i[1] + 1L):(i[1] + 60L)])[1])] }
  k <- function(n) js[grep(paste0("^    case '", n, "':"), js)[1]]
  go <- function(x) { writeLines(x, jf, useBytes = TRUE); o <- suppressWarnings(system2(nd, shQuote(jf), stdout = TRUE, stderr = TRUE)); r <- tryCatch(as.character(unlist(jsonlite::fromJSON(utils::tail(o, 1)))), error = function(e) o); c(r, rep("", 30)) }
  base <- c("let S, stale = false; const asked = [], out = [], later = [], setTimeout = (g) => { later.push(g); }, window = { scrollTo: () => {} }, STEPS = [], render = () => {}, liveEnd = () => {}, otherRun = () => '', orphanBusy = () => false, selStale = () => stale, selKeep = () => {}, selTake = (x) => { if (stale && (x === 'check' || x === 'methods')) asked.push('NEW PAIRS'); return [x, '']; }, sidNow = () => S.study.name, valRows = (l) => ((S.valid && S.valid.rows) || []).filter((r) => r.level === l), send = (t) => { if (!S._quiet) asked.push(t); }, runNext = () => { asked.push('RUN'); }, pairRan = (p) => p.folder ? ['ivw_mre', 'cml'] : [], steigerPair = () => ({ ok: false }), usedCount = () => 9, prevOk = () => false, methodState = (m) => ({ st: m.id === 'cml' ? 'locked' : 'ok' }), METHODS = [{ id: 'ivw_mre', built: true }, { id: 'cml', built: true }, { id: 'egger', built: true }];",
    "const st = () => { while (later.length) later.shift()(); out.push(asked.splice(0).join('+') + '|' + ((S.notice || {}).msg || '')); }, T = (o) => Object.assign({ study: { name: 'B' }, kind: 'bidir', screen: 'results', methods: ['ivw_mre'], params: {}, prev: {}, valid: { rows: [] }, facts: [1], pairs: [{ ex: 'lib:a', out: 'lib:b', folder: 'P01' }], parked: {} }, o || {});",
    js[grep("^const isLib", js)], js[grep("^const STUDY_KEYS", js)], f("studySnap"), f("studyLoad"), f("inStudy"), f("prepAgain"), f("notChecked"), js[grep("^function outUnprepared", js)], f("valAsk"), f("factsAsk"), f("addedDone"), f("runKey"), f("methodsNext"), f("valWait"), f("valDone"), f("runAdded"), f("startRun"), f("leftOut"), f("draftSave"), f("dsRedo"), f("dsNew"), f("dsAsk"), f("go"), f("runFinish"), f("pairSpec"),
    "function h(m) { switch (m.t) {", k("validation"), k("facts"), "} }")
  r <- go(c(base, "S = T({ screen: 'check', pairs: [{ ex: 'lib:a', out: 'lib:b', outReady: true }] }); dsNew('a'); st(); S = T({ valid: null }); startRun(); asked.length = 0; dsNew('a'); st(); S = T({ facts: null, valid: null }); runAdded(); asked.length = 0; dsNew('zz'); st(); console.log(JSON.stringify(out));"))
  expect("Round 134 A-384: when a dataset of the open study is saved again, the open Check step asks for the pairs again", grepl("(facts|out_prepare)[|]$", r[1]))
  expect("Round 134 A-384: and a message that waits for a check says that it starts over", grepl("^[|]A dataset of this study was saved again", r[2]) && grepl("^[|]The methods are added", r[3]))
  r <- go(c(base, "S = T({ pairs: [{ ex: 'lib:a', out: 'lib:b', folder: 'P01' }, { ex: 'lib:b', out: 'lib:a', rev: true, revReady: true, folder: 'P02' }, { ex: 'lib:c', out: 'lib:a', rev: true, revReady: true, folder: null }] }); dsNew('a'); out.push(S.pairs.slice(1).map((p) => String(p.revReady)).join('+')); console.log(JSON.stringify(out));"))
  expect("Round 134 A-385: a reverse pair that has results is not prepared again, so a failed download cannot take it out of the study", identical(r[1], "true+false"))
  r <- go(c(base, "S = T({ facts: null, valid: { rows: [{ level: 'BLOCK', dataset: 'BMI', found: 'All effects are 0.', action: 'Import it again.' }] } }); stale = true; startRun(true); st(); stale = false; startRun(true); st(); console.log(JSON.stringify(out));"))
  expect("Round 134 A-386: a problem that stops the run is named on Results when other datasets are chosen on Data; the analysed pairs stay", grepl("^[|]A problem in the data stops the run: BMI: All effects are 0[.] Import it again[.] Other", r[1]) && grepl("^facts[|]$|^[|]$|^out_prepare[|]$", r[2]))
  r <- go(c(base, "S = T({ run: { state: 'running' } }); dsNew('a'); out.push(String(!!S.facts)); runFinish(); out.push(String(!!S.facts) + String(!!S.valid)); S = T({ run: { state: 'running' } }); runFinish(); out.push(String(!!S.facts)); console.log(JSON.stringify(out));"))
  expect("Round 134 A-387: a dataset saved again while its study runs is read again when the run has ended", identical(r[1:3], c("true", "falsefalse", "true")))
  r <- go(c(base, "S = T({ facts: null, factsBusy: true, revBusy: true }); runAdded(); st(); S.revBusy = false; S.factsBusy = false; go(S.screen, true); st(); h({ t: 'facts', facts: [{ ex_id: 'x' }] }); st();",
    "S = T({ facts: null, methods: ['ivw_mre', 'cml', 'egger'], pairs: [{ ex: 'lib:a', out: 'lib:b', folder: 'P01' }, { ex: 'lib:b', out: 'lib:a', rev: true, folder: null }] }); runAdded(); S.facts = [1]; out.push(pairSpec(0).methods.join('+') + '/' + pairSpec(1).methods.join('+')); S.methods = ['ivw_mre', 'egger']; out.push(pairSpec(0).methods.join('+')); console.log(JSON.stringify(out));"))
  expect("Round 134 A-388: methods added while a preparation runs: the message stays and the pairs are read when it has ended", grepl("^[|]The methods are added", r[1]) && grepl("^facts[|]The methods are added", r[2]) && grepl("^[|]The data of the pairs are read", r[3]))
  expect("Round 134 A-388: on the way through Check a pair keeps a chosen method that it already has, also when it is locked now", identical(sort(strsplit(sub("/.*", "", r[4]), "+", fixed = TRUE)[[1]]), c("cml", "egger", "ivw_mre")) && identical(sub(".*/", "", r[4]), "ivw_mre+egger") && identical(r[5], "ivw_mre+egger"))
  # A-383: the engine
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); h <- studio_new("Round 134 draft over results"); rv <- list(h = h)
  body <- sub("^draft_save = ", "", regmatches(ap, regexpr("(?s)draft_save = \\{.*?\n        \\}", ap, perl = TRUE)))
  lo <- function(n) list(ex = paste0("lib:", n), out = "lib:b", exName = n, outName = "B", why = "no data"); ui_state_set(h$con, "pairs", list(list(ex = "lib:a", out = "lib:b", folder = "P01"))); ui_state_set(h$con, "left_out", list(lo("C")))
  eval(parse(text = body), list2env(list(a = list(name = study_id(h$dir), design = list(list(ex = "lib:e", out = "lib:b")), step = 2L, left_out = list(lo("D")), left_none = FALSE), rv = rv), parent = globalenv()))
  a <- vapply(.left_pairs(h), function(p) p$exName, ""); sm <- regmatches(ap, regexpr("left_out = c[(][.]left_pairs[^\n]*?[)][)]", ap, perl = TRUE)); b <- if (length(sm)) vapply(eval(parse(text = sub("^left_out = ", "", sm))), function(p) p$exName, "") else ""; DBI::dbDisconnect(h$con)
  expect("Round 134 A-383: a draft of a new selection does not change what the package of the earlier results says about pairs that were left out", identical(a, "C"))
  expect("Round 134 A-383: a study that is opened again knows the pairs left out by the last run and by the draft, each once", identical(sort(b), c("C", "D")) && any(grepl("L.findIndex((q) => q && same(", js, fixed = TRUE)) && grepl("ui_state_set(rv$h$con, \"draft_left\", list())", ap, fixed = TRUE))
})
expect("Round 135 A-433: the values check does not ask for the sample overlap of a pair that was left out", {
  h <- studio_new("Round 135 left out"); v <- study_validate(h, list(list(ex = "lib:La", out = "lib:Lb"), list(ex = "lib:La", out = "lib:Lc", noovl = TRUE), list(ex = "lib:La", out = "lib:Ld", noovl = FALSE)))
  js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"); sum(v$code == "G30") == 2L && !any(grepl("Lc", v$dataset[v$code == "G30"])) && (!nzchar(Sys.which("node")) || {
    f <- tempfile(fileext = ".js"); writeLines(c(js[grepl("^function valAsk\\(", js)], "let S = { study: {}, pairs: [{ ex: 'a', out: 'x' }, { ex: 'a', out: 'y' }, { ex: ['a', 'b'], out: 'x' }, { ex: ['a', 'b'], out: 'y' }], facts: [{ ex_id: 'a', out_id: 'x' }, { ex_id: 'a|b', out_id: 'y' }] }, got = [];",
      "function send(t, a) { got.push(a.pairs.map((p) => p.noovl).join(' ')); } valAsk(); S.validBusy = false; S.facts = null; valAsk(); console.log(got.join(' / '));"), f)
    identical(system2("node", f, stdout = TRUE), "false true true false / false false false false") }) })
expect("Round 138 A-585: the LDlink token typed on the screen reaches the instrument screen, which runs in another process, and is in no file and no message", {
  h <- studio_new("Round 138 ldlink"); on.exit({ ldlink_token_set(NULL); try(DBI::dbDisconnect(h$con), silent = TRUE) }); ldlink_token_set("r138madeuptoken"); eng <- tempfile("eng138"); dir.create(eng); ct <- find_contracts_dir(args_dir)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); go <- regmatches(ap, regexpr("(?s)bg_go <- function\\(t, a\\) \\{.*?study_id\\(rv\\$h\\$dir\\)\\) \\}", ap, perl = TRUE)); got <- NULL
  en <- new.env(parent = globalenv()); en$req <- function(...) TRUE; en$rv <- list(h = h); en$BG_TOKEN_JOBS <- "screen_run"; en$ogw_token_get <- function() ""; en$study_id <- function(d) "s"; en$bg_watch <- function(job, ...) force(job); en$bg_start <- function(d, t, a, act, vars = list()) { got <<- vars; "" }
  eval(parse(text = go), en); en$bg_go("screen_run", list()); v1 <- got; en$bg_go("facts", list()); v2 <- got
  f <- file.path(eng, "x.R"); o <- file.path(eng, "o.txt"); writeLines(c("e <- new.env(); tk <- Sys.getenv('MRGUI_LDLINK_TOKEN'); writeLines(tk, commandArgs(TRUE)[1])"), f); rscript_background(c("--vanilla", shQuote(f), shQuote(o)), vars = v1); for (i in 1:100) { if (file.exists(o) && file.size(o) > 0) break; Sys.sleep(0.1) }
  bg <- paste(deparse(bg_job_run), collapse = "\n"); be <- list(ldproxy = function(rs, pop, r2, tok, build) stop("could not open https://ldlink.nih.gov/x?token=", tok), gc_assoc = function(x) list()); z <- character()
  sc <- tryCatch(screen_run(h$dir, list(catalogues = list("GWAS"), p_mode = "1e-5", proxies = list(on = TRUE, pop = "EUR", r2 = 0.8), sources = list("gwascatalog")), "rs1", jwt = NULL, backend = be, gene_backend = list(annot = function(...) stop("no"), genes = function(...) stop("no"))), error = function(e) conditionMessage(e)); z <- paste(unlist(sc), collapse = " ")
  identical(v1$MRGUI_LDLINK_TOKEN, "r138madeuptoken") && is.null(v2$MRGUI_LDLINK_TOKEN) && identical(readLines(o), "r138madeuptoken") && !nzchar(Sys.getenv("MRGUI_LDLINK_TOKEN")) && grepl("ldlink_token_set(lk)", bg, fixed = TRUE) && grepl("Sys.unsetenv(\"MRGUI_LDLINK_TOKEN\")", bg, fixed = TRUE) &&
    grepl("token=(token)", z, fixed = TRUE) && !grepl("r138madeuptoken", z, fixed = TRUE) })
expect("Round 137 A-574: the power sentence names its pair when the study has several, and a power of a pair that left the study is not reported", {
  h <- studio_new("Power of one pair"); tx <- "Statistical power was calculated as by Brion et al. (mRnd; continuous, two-stage least squares) for a causal effect of 0.1 SD at alpha 0.05: with N = 80,000, power was 100%."
  ui_state_set(h$con, "power", list(exposure = "file X", outcome = "file Y", text = tx, power = 1, n_needed = 5372, ex_id = "lib:X", out_id = "lib:Y"))
  pr <- function(e, o) list(ex = paste0("lib:", e), out = paste0("lib:", o), exName = paste("Trait", e), outName = paste("Trait", o)); mv <- list(mv = TRUE, ex = list("lib:X", "lib:Z"), out = "lib:Y", exName = "X + Z", outName = "Trait Y")
  a <- .power_now(h, list(pr("X", "Y"))); b <- .power_now(h, list(pr("X", "Z"), pr("X", "Y"))); g <- .power_now(h, list(pr("X", "Z"), pr("Z", "Y"))); m <- .power_now(h, list(mv, pr("Z", "Y")))
  ui_state_set(h$con, "power", list(exposure = "file X", outcome = "file Y", text = tx, power = 1, n_needed = 5372)); o <- .power_now(h, list(pr("X", "Z"), pr("X", "Y"))); DBI::dbDisconnect(h$con)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  identical(a$text, tx) && startsWith(b$text, "Statistical power for the effect of Trait X on Trait Y was calculated as by Brion") && is.null(g$text) && startsWith(m$text, "Statistical power for the effect of file X on file Y was ") && startsWith(o$text, "Statistical power for the effect of file X on file Y was ") &&
    grepl("[Brion 2013]", .power_cited(b$text), fixed = TRUE) && grepl("r$ex_id <- a$ex; r$out_id <- a$out", ap, fixed = TRUE) && lengths(regmatches(src, gregexpr("ui_state_get(h$con, \"power\")", src, fixed = TRUE))) == 1L })
go616 <- function(q, it, b) { ask616 <<- list(gc = character(), ph = character(), map = character()); r <- screen_run(sd616, list(query = q, items = it, build = b, catalogues = list("GWAS"), sources = list("opengwas", "gwascatalog")), jwt = "tok", backend = be616, gene_backend = gb616, gc_pause = 0); list(r = r, ask = ask616) }
run618 <- function(gr, q = "gene") { b <- be616; b$gc_region <- gr; d <- tempfile("s618"); dir.create(d); err_of(screen_run(d, list(query = q, items = if (q == "gene") "SORT1" else "16:54000000-54100000", catalogues = "GWAS", sources = "gwascatalog", build = "GRCh37"), backend = b, gene_backend = gb616, gc_pause = 0)) }
