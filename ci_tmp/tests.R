skip <- function(...) { n_skip <<- n_skip + 1L; cat(...) }
away <- function(n, why) { n_away <<- n_away + n; cat(sprintf("NOT HERE  %d %s: %s\n", n, if (n == 1L) "test" else "tests", why)) }
.has_exit <- function(e) { if (!is.call(e)) return(FALSE); h <- e[[1]]; if (identical(h, quote(`function`)) || identical(h, quote(local))) return(FALSE); if (identical(h, quote(on.exit))) return(TRUE); any(vapply(as.list(e), function(z) if (missing(z)) FALSE else .has_exit(z), TRUE)) }
.run_block <- function(q) { fr <- NULL; keep <- function(e) fr <<- e; f <- eval(call("function", NULL, call("{", call(".keep_frame"), q)), globalenv()); assign(".keep_frame", function() keep(parent.frame()), envir = globalenv()); v <- f(); for (n in ls(fr, all.names = TRUE)) assign(n, get(n, fr), envir = globalenv()); v }
expect <- function(desc, ok) { q <- substitute(ok); if (identical(parent.frame(), globalenv()) && .has_exit(q)) ok <- .run_block(q); if (isTRUE(ok)) { n_pass <<- n_pass + 1L; cat("PASS ", desc, "\n") } else { n_fail <<- n_fail + 1L; cat("FAIL ", desc, "\n") } }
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
r118_node <- function(code) {   # runs a node snippet with grab()/block() over studio.js; returns its stdout lines
  if (!nzchar(Sys.which("node"))) return(NULL)
  f <- tempfile(fileext = ".js"); on.exit(unlink(f))
  writeLines(c(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) throw new Error('no function ' + n); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const block = (p, q) => { const i = src.indexOf(p); return src.slice(i, src.indexOf(q, i)).replace(/^const /gm, 'var '); };
eval(block('const STEIGER_WHERE = ', '\n'));
var esc = (x) => String(x == null ? '' : x).replace(/&/g, '&amp;').replace(/</g, '&lt;'); const isLib = (id) => String(id).indexOf('lib:') === 0;)---", code), f)
  system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE)
}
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
f140 <- function(b) { grDevices::pdf(NULL, width = 7, height = 5); grDevices::dev.control(displaylist = "enable"); on.exit(grDevices::dev.off()); lf <- data.frame(id = paste0("rs", 1:4), wr = c(-.13, -.05, .1, .26), wr_se = c(.15, .1, .2, .27))
  .draw_funnel(lf, list(list(name = "IVW", col = "#2b3fc7", lty = 1, b = -.05), list(name = "MR-Egger", col = "#b8590b", lty = 2, b = b))); dl <- grDevices::recordPlot()[[1]]; nm <- vapply(dl, function(z) as.character(z[[2]][[1]]$name %||% "")[1], "")
  w <- dl[[which(nm == "C_plot_window")[1]]][[2]]; k <- unlist(lapply(dl[nm == "C_text"], function(z) Filter(is.character, z[[2]]))); list(x = as.numeric(w[[2]]), key = k) }
expect("Round 136 A-448: a stopped download or run never takes another program with its old process number for itself, and Stop leaves that program alone", {
  win <- .Platform$OS.type == "windows"; r448 <- file.path(tempfile("st448"), "MR Studio"); dir.create(r448, recursive = TRUE); h <- list(dir = file.path(r448, "S")); pr <- list(folder = "P01_a_b", ex = "a", out = "b", exName = "a", outName = "b"); now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S"); q <- NULL
  on.exit({ if (!is.null(q)) tools::pskill(q); unlink(dirname(r448), recursive = TRUE) }, add = TRUE)
  put <- function(f, pid, time, ...) { dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE); writeLines(jsonlite::toJSON(list(state = "running", msg = "", pid = pid, time = time, ...), auto_unbox = TRUE), f) }
  ld <- file.path(r448, "ld"); fd <- .fg_dl_dir("k448", r448)
  state <- function(pid, time) { for (f in c(.cause_status_file(h$dir, pr$folder), .lhcmr_status_file(h$dir, pr$folder), .mrapss_status_file(h$dir, pr$folder), .mrlap_status_file(h$dir, pr$folder))) put(f, pid, time); put(.fg_status_file(fd), pid, time, key = "k448"); put(.ldsc_job_file(ld), pid, time, pop = "EUR", pct = 5, chr = 1)
    c(cause = cause_job_read(h, pr)$state, lhcmr = lhcmr_job_read(h, pr)$state, mrapss = mrapss_job_read(h, pr)$state, mrlap = mrlap_job_read(h, pr)$state, gwas = fullgwas_job_read("k448", r448)$state, ldsc = ldsc_job_read(ld)$state) }
  a <- state(Sys.getpid(), now); b <- state(Sys.getpid(), "2000-01-01 00:00:00"); ok <- all(a == "running") && !any(b == "running")   # the same number: now, and from before the last restart of the computer
  if (!win) { q <- as.integer(system2("/bin/sh", c("-c", shQuote("sleep 60 >/dev/null 2>&1 & echo $!")), stdout = TRUE)); d <- state(q, now); fullgwas_cancel("k448", r448); Sys.sleep(.3)   # the number belongs to another program
    ok <- ok && !any(d == "running") && !.bg_alive(q) && isTRUE(tools::pskill(q, 0L)) }
  if (!ok) { print(a); print(b); if (!win) { print(d); cat("foreign program still there:", tools::pskill(q, 0L), "\n") } }; ok })
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); on.exit(unlink(f), add = TRUE)
  writeLines(c(sprintf("const src = require('fs').readFileSync(%s, 'utf8').replace(/\\r\\n/g, '\\n');", deparse(normalizePath(file.path(args_dir, "ui", "studio.js")))),
    "const i = src.indexOf('function onClick(e) {'), j = src.indexOf('\\nfunction ', i + 10); let sent = [], lastTrig = null, drawn = 0;",
    "const S = { mvoAcc: {}, sensBusy: 'mvsens', mvrev: { P01: { lasso: [], rows: [] } }, mvsel: { P01: ['rs1'] }, methods: [], params: {} }, METHODS = []; const render = () => { drawn++; }, send = (t) => sent.push(t), curPair = () => ({ folder: 'P01', ex: 'a', out: 'b' }), pairRan = () => [];",
    "eval('var onClick = ' + src.slice(i, j)); const click = (a, v, grey) => { const t = { disabled: false, style: { pointerEvents: grey ? 'none' : '' }, getAttribute: (n) => n === 'data-a' ? a : v }; t.closest = (q) => q === '[data-a]' ? t : null; onClick({ target: t, preventDefault() {} }); };",
    "click('mv_sens', 'ticked', true); const r1 = sent.length === 0 && S.sensBusy === 'mvsens'; S.sensBusy = false; click('mv_sens', 'ticked', false); const r2 = sent.length === 1 && sent[0] === 'run_sens' && S.sensBusy === 'mvsens';",
    "click('mvo_acc', 'a|b'); const r3 = S.mvoAcc['a|b'].ok === true; click('mvo_pop', 'a|b|EAS'); const r4 = S.mvoAcc['a|b'].ok === false && S.mvoAcc['a|b'].pop === 'EAS'; click('mvo_acc', 'a|b'); const r5 = S.mvoAcc['a|b'].ok === true && S.mvoAcc['a|b'].pop === 'EAS';",
    "const k = src.indexOf(\"if (e.key === 'Enter' && modal && e.target && e.target.tagName === 'INPUT'\"), l = src.indexOf(\"if ((e.key === 'Enter' || e.key === ' ')\", k); let n = 0; const modal = { querySelector: () => ({ disabled: false, style: {}, click() { n++; } }) };",
    "const enter = new Function('e', 'modal', src.slice(k, l)), press = (type) => { n = 0; enter({ key: 'Enter', target: { tagName: 'INPUT', type: type, getAttribute: () => null }, preventDefault() {} }, modal); return n; };",
    "const c = src.indexOf('const cta = '), cta = new Function('esc', src.slice(c, src.indexOf('\\n', c)) + '; return cta;')((x) => String(x));",
    "console.log(JSON.stringify([r1, r2, r3, r4, r5, press('text') === 1, press('checkbox') === 0, press('radio') === 0, /aria-disabled/.test(cta('x', 'y', '', 'pointer-events:none')) && !/aria-disabled/.test(cta('x', 'y'))]));"), f)
  o <- unlist(jsonlite::fromJSON(paste(system2("node", f, stdout = TRUE), collapse = ""))); if (!all(o)) cat("   node:", paste(which(!o), collapse = " "), "\n")
  expect("Round 136 A-449: a greyed button does nothing for the keyboard either, and says so to a screen reader", length(o) == 9L && all(o[c(1, 2, 9)]))
  expect("Round 136 A-450: another LD panel for an exposure pair asks for the acceptance again", length(o) == 9L && all(o[3:5]))
  expect("Round 136 A-451: Enter in a text field presses the main button of a window, Enter on a tick box does not", length(o) == 9L && all(o[6:8])) })
expect("Round 136 A-452: a pair of the last run without a result is named in the report, the limitations and the message of the package", {
  rt <- tempfile("root"); dir.create(rt); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os), add = TRUE)
  h452 <- studio_new("One failed", root = rt); on.exit(DBI::dbDisconnect(h452$con), add = TRUE); r <- studio_run(h452, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  p <- function(o, f = NULL) list(ex = "expA", out = o, exName = "expA", outName = o, folder = f, methods = list("ivw_mre", "egger")); ui_state_set(h452$con, "pairs", list(p("outB", r$pair_folder)))
  pk <- function(des) { ui_state_set(h452$con, "design", des); k <- build_package(h452, c("report", "text"), 140); list(t = paste(gsub("<[^>]+>", " ", readLines(file.path(k$dir, "report.html"), warn = FALSE, encoding = "UTF-8")), collapse = "\n"), n = paste(unlist(k$note %||% k$notes), collapse = " ")) }
  a <- pk(list(p("outB"), p("outC"))); b <- pk(list(p("outB"))); s <- "gave no result (its run failed or was stopped)"; m <- regmatches(a$t, regexpr("analysis of [^.]{2,80} gave no result", a$t))
  ok <- length(m) == 1L && grepl("outC", m, fixed = TRUE) && !grepl("outB", m, fixed = TRUE) && grepl("has no result, because its run failed or was stopped", a$t, fixed = TRUE) && grepl("1 pair of the last run has no result", a$n, fixed = TRUE) && !grepl(s, b$t, fixed = TRUE) && !grepl("of the last run", b$n, fixed = TRUE)
  if (!ok) { print(m); print(a$n); print(b$n); print(names(build_package(h452, "report", 140))) }; ok })
expect("Round 136 A-453: a saved table with fewer or more variants than its description says is refused, an untouched one and one without a number are read", {
  r453 <- file.path(tempfile("st453"), "MR Studio"); dir.create(r453, recursive = TRUE); on.exit(unlink(dirname(r453), recursive = TRUE), add = TRUE); d453 <- file.path(library_dir(r453), "T"); dir.create(d453, recursive = TRUE)
  g <- data.frame(SNP = paste0("rs", 1:40), beta = .01, se = .002); rec <- function(k) writeLines(jsonlite::toJSON(c(list(trait = "T", facts = list(kind = "continuous")), if (!is.null(k)) list(rows_kept = k)), auto_unbox = TRUE), file.path(d453, "recipe.json"))
  try1 <- function() tryCatch(nrow(library_dataset("T", r453)$data), error = conditionMessage); lib_table_write(g, d453, "standardised"); rec(40); a <- try1(); lib_table_write(g[1:39, ], d453, "standardised"); b <- try1(); lib_table_write(rbind(g, g[1, ]), d453, "standardised"); c1 <- try1(); rec(NULL); d <- try1()
  identical(a, 40L) && grepl("has 39 variants, but its description says 40", b, fixed = TRUE) && grepl("has 41 variants", c1, fixed = TRUE) && identical(d, 41L) })
expect("Round 136 A-454: the window of the ready exposure lists is drawn with a loaded list and during a download", if (!nzchar(Sys.which("node"))) { skip <- TRUE; stop("node is missing") } else {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8'), L = src.split(/\r?\n/);
const body = (n) => { const i = src.indexOf('function ' + n + '('); let d = 0, j = src.indexOf(') {', i) + 2; for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
// a name that is missing is taken from the outer level of the file; a name that is not there is the fault
const esc = (x) => String(x), have = { esc: 1 }; let S = {}, defs = ''; const def = (n) => { const l = L.find((x) => x.startsWith('const ' + n + ' =')); if (l) return l; return L.some((x) => x.startsWith('function ' + n + '(')) ? body(n) : ''; };
const m = []; for (let i = 0; i < 120; i++) m.push({ id: 'ieu-a-' + i, trait: 'Trait ' + i, n: 1000 });
const X = (o) => ({ exl: Object.assign({ open: true, key: 'k', lists: [{ list_key: 'k', group: 'G', label: 'L', version: '1', rule: 'r', n: 120, catalogue_fetched: '2026-12-01' }], members: m, membersKey: 'k', sel: { 'ieu-a-1': true } }, o || {}), kind: 'uni', out: ['Y'], ex: [], cat: { exposures: [], outcomes: [] }, lib: [] });
const t = (o) => { for (let k = 0; k < 60; k++) { S = X(o); try { return eval(defs + '\n' + body('exlPanel') + '\nexlPanel()'); } catch (e) { const n = (/^(\w+) is not defined/.exec(e.message) || [])[1], d = n && !have[n] ? def(n) : ''; if (!d) return 'ERROR ' + e.message; have[n] = 1; defs = d + '\n' + defs; } } return 'ERROR too deep'; };
const a = t(), b = t({ busy: true, i: 1, total: 2, cur: 'Trait 1' });
console.log([a.includes('Ready exposure lists'), (a.match(/data-a="exl_t"/g) || []).length, a.includes('data-a="exl_all"'), a.includes('data-a="exl_more"'), b.includes('data-a="exl_stop"'), a.slice(0, 5) === 'ERROR' ? a : 'drawn'].join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); if (!identical(o, "true|100|true|true|true|drawn")) cat(substr(o, 1, 300), "\n"); identical(o, "true|100|true|true|true|drawn") })
expect("Round 136 A-455: no study starts a run, a sensitivity analysis or a package while a dataset is converted from another study", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); en <- new.env(parent = globalenv())
  for (nm in intersect(c("SET_JOBS", "busy_with", "conv_on", "pkg_go", "set_go"), sub("^    ([A-Za-z_]+) <- .*", "\\1", grep("^    [A-Za-z_]+ <- ", ap, value = TRUE)))) { i <- grep(sprintf("^    %s <- ", nm), ap); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "/x/One")); en$rq <- list(pairs = NULL); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok, list(...)$msg)); en$bg_go <- function(t, a) out <<- c(out, t)
  en$studies_root <- function(...) "/x"; en$studies_list <- function(...) c("One", "Two"); on <- "scale_convert"; en$bg_running <- function(d) if (basename(d) == "Two") on else character(); en$.bg_status <- function(j) list(t = j)
  en$pkg_go(list()); for (t in en$SET_JOBS) en$set_go(t, list(folder = "P01")); k <- out; out <- character(); on <- character(); en$pkg_go(list()); for (t in en$SET_JOBS) en$set_go(t, list(folder = "P01"))
  length(k) == 5L && all(grepl("^(package_done|sens_done|outliers_done) FALSE The scale of a dataset is being converted", k)) && identical(out, c("build_package", en$SET_JOBS)) && sum(grepl("if (nzchar(mc <- conv_on())) stop(mc)", ap, fixed = TRUE)) == 2L })
expect("Round 136 A-456: a status file that could not be written whole never replaces the good one", {
  j <- tempfile("job"); dir.create(j); .bg_write_status(j, state = "running", t = "run_pair"); .fg_write_status(j, state = "running"); .ldsc_fetch_write(j, state = "running")
  fs <- c(file.path(j, "status.json"), .fg_status_file(j), .ldsc_fetch_file(j)); rd <- function() vapply(fs, function(f) as.character(tryCatch(jsonlite::fromJSON(f)$state, error = function(e) "damaged") %||% "none"), "", USE.NAMES = FALSE); a <- rd()
  # the full disk: every file gets only the first 5 bytes, however it is written
  wl <- function(text, con, ...) base::writeBin(charToRaw("{\"sta"), con); wb <- function(object, con, ...) base::writeBin(utils::head(object, 5L), con)
  assign("writeLines", wl, envir = globalenv()); assign("writeBin", wb, envir = globalenv()); on.exit(suppressWarnings(rm(list = intersect(c("writeLines", "writeBin"), ls(globalenv())), envir = globalenv())), add = TRUE)
  for (f in list(.bg_write_status, .fg_write_status, .ldsc_fetch_write)) try(f(j, state = "done"), silent = TRUE); b <- rd(); rm(list = c("writeLines", "writeBin"), envir = globalenv()); left <- length(list.files(j, "tmp"))
  .bg_write_status(j, state = "done"); .fg_write_status(j, state = "done"); .ldsc_fetch_write(j, state = "done"); c1 <- rd()
  all(a == "running") && all(b == "running") && left == 0L && all(c1 == "done") })
expect("Round 136 A-457: a name never ends with a space or full stop after the cut at 60 characters, and is never a device name of Windows", {
  x <- c(clean_study_name(paste0(strrep("a", 59), " b")), clean_study_name(paste0(strrep("a", 58), ". bc")), clean_study_name("CON"), clean_study_name("nul.txt"), clean_study_name("com1"), clean_study_name("Console"), clean_study_name("BMI on CHD"), clean_study_name("Con artists"))
  identical(x, c(strrep("a", 59), strrep("a", 58), "_CON", "_nul.txt", "_com1", "Console", "BMI on CHD", "Con artists")) && all(nchar(x) <= 60L) && identical(clean_study_name("  "), "") && identical(clean_study_name(NULL), "") })
expect("Round 136 A-458: a study of a newer version is refused before anything in it is changed", {
  rt <- tempfile("root"); dir.create(rt); h <- studio_new("Newer", root = rt); studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, "ivw_mre", idx = 1L, params = list(ci_level = 0.95))
  DBI::dbExecute(h$con, "INSERT OR REPLACE INTO meta(key, value) VALUES ('screen_store_version', '999')"); DBI::dbExecute(h$con, "UPDATE tasks SET state = 'running'"); DBI::dbDisconnect(h$con); d <- h$dir; dir.create(file.path(d, "archive"), showWarnings = FALSE)
  m <- tryCatch({ studio_open("Newer", rt); "" }, error = conditionMessage); q <- function(s) { con <- DBI::dbConnect(RSQLite::SQLite(), file.path(d, ".engine", "project.sqlite")); on.exit(DBI::dbDisconnect(con)); if (grepl("^SELECT", s)) DBI::dbGetQuery(con, s)[[1]] else DBI::dbExecute(con, s) }
  st <- unique(q("SELECT state FROM tasks")); ar <- dir.exists(file.path(d, "archive")); q(sprintf("UPDATE meta SET value = '%s' WHERE key = 'screen_store_version'", SCREEN_STORE_VERSION)); o <- studio_open("Newer", rt); ok <- identical(unique(DBI::dbGetQuery(o$con, "SELECT state FROM tasks")$state), "pending"); DBI::dbDisconnect(o$con)
  grepl("saved by a newer MR Studio", m, fixed = TRUE) && identical(st, "running") && ar && ok })
expect("Round 136 A-459: a package that was cut off says that it is not complete, a finished one does not, and a script that was not copied is named", {
  rt <- tempfile("root"); dir.create(rt); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os), add = TRUE)
  h <- studio_new("Pack", root = rt); on.exit(DBI::dbDisconnect(h$con), add = TRUE); r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, c("ivw_mre", "egger"), idx = 1L, params = list(ci_level = 0.95))
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "expA", outName = "outB", folder = r$pair_folder, methods = list("ivw_mre", "egger")))); mk <- function(k) file.exists(file.path(k, "NOT_COMPLETE.txt"))
  a <- build_package(h, c("text", "scripts"), 140); f1 <- mk(a$dir); s1 <- readLines(file.path(a$dir, "SHA256SUMS.txt"))
  cut <- package_dir(h); f2 <- mk(cut); fc <- function(from, to, ...) { r <- base::file.copy(from, to, ...); g <- list.files(to, "^analysis_data|[.]csv$", recursive = TRUE, full.names = TRUE); if (length(g) && grepl("scripts_and_tables$", to)) unlink(g[1]); r }
  assign("file.copy", fc, envir = globalenv()); on.exit(suppressWarnings(rm(list = intersect("file.copy", ls(globalenv())), envir = globalenv())), add = TRUE); b <- build_package(h, c("text", "scripts"), 140); rm(list = "file.copy", envir = globalenv())
  !f1 && !any(grepl("NOT_COMPLETE", s1)) && f2 && mk(b$dir) && any(grepl("1 of [0-9]+ files of .* could not be copied into the package", unlist(b$notes))) && !any(grepl("could not be copied", unlist(a$notes))) })
expect("Round 136 A-460: a file above the limit of the upload is refused with the reason", if (!nzchar(Sys.which("node"))) stop("node is missing") else {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8'), L = src.split(/\r?\n/); const i = L.findIndex((l) => l.includes("['impfile', 'mvcovfile', 'verifyfile']")); let h = null, n = 0, stop = 0, S = { imp: { busy: true } };
const render = () => n++; const document = { addEventListener: (a, g) => { h = g; } }; eval(L.find((l) => l.startsWith('const FILE_MAX')).replace('const', 'var') + '\n' + L[i] + '\n' + L[i + 1]);
const go = (size, id) => { const t = { id: id, value: 'x', files: [{ name: 'big.txt', size: size }] }; stop = 0; S.notice = null; S.imp.busy = true; h({ target: t, stopImmediatePropagation: () => stop++, preventDefault: () => 0 }); return [stop, t.value, S.imp.busy, S.notice ? S.notice.msg.slice(0, 20) : '-'].join(','); };
console.log([go(2 * 1073741824, 'impfile'), go(2 * 1073741824 + 1, 'impfile'), go(5e9, 'mvcovfile'), go(5e9, 'other')].join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = FALSE), collapse = " "); ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8")
  identical(o, '0,x,true,-|1,,false,"big.txt" has 2.0 GB|1,,false,"big.txt" has 4.7 GB|0,x,true,-') && any(grepl("shiny.maxRequestSize = 2 * 1024^3", ap, fixed = TRUE)) })
expect("Round 136 A-461: GSMR and PPMR say that a variant is missing from the LD panel or has other alleles there, and what to do", {
  ad <- param_adapters(); d <- pair_input("expA", "outB")$input; k <- d$data$variant_id[d$data$mr_keep %in% TRUE]; f <- function(m, drop) { x <- d; n <- setdiff(k, k[drop]); x$ld <- diag(length(n)); dimnames(x$ld) <- list(n, n); p <- lapply(ad[[m]]$params, `[[`, "default"); v <- ad[[m]]$check(x, p); paste(unlist(v), collapse = " ") }
  all(vapply(c("gsmr", "ppmr"), function(m) grepl("1 instrument is not in the LD reference panel, or has other alleles there", f(m, 1L), fixed = TRUE) && grepl("leave it out or use another panel", f(m, 1L), fixed = TRUE) && grepl("2 instruments are not in the LD reference panel, or have other alleles there", f(m, 1:2), fixed = TRUE), NA)) })
expect("Round 136 A-462: an LD panel, a journal preset and a saved choice are deleted only after a second press, and Cancel during a download gives the reason", if (!nzchar(Sys.which("node"))) stop("node is missing") else {
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8'), L = src.split(/\r?\n/); const pick = (q) => { const i = L.findIndex((l) => l.trim().startsWith(q)); let x = '', j = i; for (; j < i + 12; j++) { x += L[j] + '\n'; try { new Function('a', 'v', 'switch (a) {' + x + '}'); return x; } catch (e) { } } return x; };
let S = { scrRes: { K: { choices: [{ name: 'one' }, { name: 'two' }] } }, jpEdit: { orig: 'P', name: 'P' }, jpre: [{ user: true, name: 'P' }], ogw: { busyDl: true, panel: { msg: '' } } }, sent = [], n = 0; const render = () => n++, send = (t, x) => sent.push(t), e = {}, t = e; const esc = (x) => x;
const top = L.filter((l) => /^(const sureOn|const OGW_WAIT|function sure\()/.test(l)).join('\n'); const act = (a, v) => eval(top + '\nswitch (a) {' + pick("case '" + (a === 'jp_del' ? 'jp_save' : a) + "'") + '}'); const out = [];
for (const [a, v] of [['ld_remove', 'EUR'], ['scr_del', 'K|0'], ['jp_del', '']]) { const m = sent.length; act(a, v); const one = sent.length - m; try { act(a, v); } catch (z) { sent.push('err'); } out.push(a + ':' + one + ',' + (sent.length - m)); }
S.sure = { k: 'ld_remove|EUR', at: Date.now() - 21000 }; { const m = sent.length; act('ld_remove', 'EUR'); out.push('late:' + (sent.length - m)); } act('ogw_close', ''); out.push(S.ogw.panel && S.ogw.panel.msg ? 'told' : 'silent'); S.ogw.busyDl = false; act('ogw_close', ''); out.push(String(S.ogw.panel)); console.log(out.join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); ok <- identical(o, "ld_remove:0,1|scr_del:0,1|jp_del:0,1|late:0|told|null"); if (!ok) cat(substr(o, 1, 400), "\n"); ok })
expect("Round 136 A-463: every typed name of the import has a limit of length", { js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"), collapse = "\n"); all(vapply(c("f_name", "f_unit", "f_strait", "f_tmpl"), function(i) grepl(sprintf("<input id=\"%s\" maxlength=\"", i), js, fixed = TRUE), NA)) })
expect("Round 136 A-464: the limitations say that the P values of several methods are not corrected for the number of methods; not with one method", {
  rt <- tempfile("root"); dir.create(rt); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os), add = TRUE)
  tx <- function(nm, m) { h <- studio_new(nm, root = rt); on.exit(DBI::dbDisconnect(h$con)); r <- studio_run(h, "expA", "outB", pair_input("expA", "outB")$input, m, idx = 1L, params = list(ci_level = 0.95))
    ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outB", exName = "expA", outName = "outB", folder = r$pair_folder, methods = as.list(m)))); k <- build_package(h, "report", 140); paste(gsub("<[^>]+>", " ", readLines(file.path(k$dir, "report.html"), warn = FALSE, encoding = "UTF-8")), collapse = "\n") }
  s <- "they were not corrected for the number of methods"; a <- tx("Three", c("ivw_mre", "egger", "smed")); b <- tx("One", "ivw_mre"); grepl("Up to 3 methods were applied to the same data of one pair", a, fixed = TRUE) && grepl(s, a, fixed = TRUE) && !grepl(s, b, fixed = TRUE) })
expect("Round 136 A-465: with a separate settings folder the remembered token is separate, so no test and no second copy deletes the user's own", if (!identical(Sys.info()[["sysname"]], "Darwin")) { k <- tryCatch(kc_service(), error = function(e) ""); grepl("separate settings", k, fixed = TRUE) } else {
  # a stand-in for the macOS program "security" that only writes down what it is asked
  d <- tempfile("sec"); dir.create(d); l <- file.path(d, "log"); f <- file.path(d, "security"); writeLines(c("#!/bin/sh", sprintf("echo \"$@\" >> '%s'", l), sprintf("[ \"$1\" = -i ] && cat >> '%s'", l), "exit 0"), f); Sys.chmod(f, "755")
  op <- Sys.getenv("PATH"); oc <- Sys.getenv("MRGUI_CONFIG_DIR", NA); Sys.setenv(PATH = paste(d, op, sep = ":")); on.exit({ Sys.setenv(PATH = op); if (is.na(oc)) Sys.unsetenv("MRGUI_CONFIG_DIR") else Sys.setenv(MRGUI_CONFIG_DIR = oc) }, add = TRUE)
  if (!identical(unname(Sys.which("security")), f)) stop("the stand-in is not used"); go <- function() { unlink(l); ogw_keychain_forget(); ogw_keychain_load(); ogw_keychain_save("fake.token"); readLines(l, warn = FALSE) }
  Sys.setenv(MRGUI_CONFIG_DIR = d); a <- go(); Sys.unsetenv("MRGUI_CONFIG_DIR"); b <- go(); sep <- "MR Studio OpenGWAS token (separate settings)"
  a <- grep("generic-password", a, value = TRUE); b <- grep("generic-password", b, value = TRUE); length(a) == 3L && length(b) == 3L && all(grepl(sep, a, fixed = TRUE)) && !any(grepl("separate", b)) && all(grepl("MR Studio OpenGWAS token", b, fixed = TRUE)) })
expect("Round 137 A-580: the token goes into the secure store without passing through any file", if (!nzchar(ogw_keychain_kind())) inherits(tryCatch(ogw_keychain_save("fake.token"), error = function(e) e), "error") else if (identical(.Platform$OS.type, "windows")) {
  # the real Credential Manager, under the separate name that belongs to a separate settings folder
  if (!grepl("separate settings", kc_service(), fixed = TRUE)) stop("this test needs a separate settings folder"); tk <- paste0("marker.", as.integer(Sys.time()), ".x"); on.exit(ogw_keychain_forget(), add = TRUE)
  sv <- system2; seen <- FALSE; en <- environment(ogw_keychain_save); had <- exists("system2", envir = en, inherits = FALSE); assign("system2", function(command, args = character(), ..., input = NULL) { if (any(grepl(tk, c(args, input), fixed = TRUE))) seen <<- TRUE; sv(command, args, ..., input = input) }, envir = en)
  on.exit(if (!had) rm("system2", envir = en), add = TRUE); ogw_keychain_save(tk); got <- ogw_keychain_load(); ogw_keychain_forget(); identical(got, tk) && !seen && is.null(ogw_keychain_load())
} else {
  # a stand-in for the macOS program "security": it first looks for the marker in every temporary file of R, then writes down what it is given
  d <- tempfile("sec"); dir.create(d); tk <- "marker.a580.token"; f <- file.path(d, "security"); op <- Sys.getenv("PATH")
  writeLines(c("#!/bin/sh", sprintf("grep -rl '%s' '%s' > '%s/found'", sub("marker.", "marker[.]", tk, fixed = TRUE), tempdir(), d), sprintf("echo \"$@\" > '%s/args'", d), sprintf("cat > '%s/input'", d), "exit 0"), f); Sys.chmod(f, "755")
  Sys.setenv(PATH = paste(d, op, sep = ":")); on.exit(Sys.setenv(PATH = op), add = TRUE); if (!identical(unname(Sys.which("security")), f)) stop("the stand-in is not used")
  ogw_keychain_save(tk); r <- lapply(file.path(d, c("found", "args", "input")), readLines, warn = FALSE)
  writeLines(c("#!/bin/sh", "cat > /dev/null", "exit 1"), f); no <- inherits(tryCatch(ogw_keychain_save(tk), error = function(e) e), "error")
  !length(r[[1]]) && !any(grepl(tk, r[[2]], fixed = TRUE)) && any(grepl(paste0("-w \"", tk, "\""), r[[3]], fixed = TRUE)) && no })
expect("Round 136 A-466: no package is built while the run of the study is paused, the reason is given in words, and Resume or Stop ends the refusal", {
  ap <- readLines(file.path(args_dir, "app.R"), encoding = "UTF-8"); js <- readLines(file.path(args_dir, "ui", "studio.js"), encoding = "UTF-8"); en <- new.env(parent = globalenv()); en$conv_on <- function() ""
  for (nm in c("SET_JOBS", "busy_with", "pkg_go")) { i <- grep(sprintf("^    %s <- ", nm), ap); n <- i; repeat { e <- tryCatch(parse(text = ap[i:n]), error = function(e) NULL); if (!is.null(e)) break; n <- n + 1L }; eval(e, en) }
  en$req <- function(...) TRUE; en$rv <- list(h = list(dir = "D")); out <- character(); en$ev <- function(t, ...) out <<- c(out, paste(t, list(...)$ok, list(...)$msg)); en$bg_go <- function(t, a) out <<- c(out, t); en$bg_running <- function(d) character()
  for (q in list(list(pairs = list(1), dir = "D", pause = TRUE), list(pairs = list(1), dir = "other", pause = TRUE), list(pairs = list(1), dir = "D", pause = FALSE), list(pairs = NULL, dir = "D", pause = FALSE))) { en$rq <- q; en$pkg_go(list()) }
  e1 <- grepl("^package_done FALSE The run of this study is paused", out[1]) && grepl("press Resume to finish the run, or Stop and keep results", out[1], fixed = TRUE) && identical(out[2], "build_package") && grepl("is still running", out[3], fixed = TRUE) && identical(out[4], "build_package")
  if (!nzchar(Sys.which("node"))) stop("node is missing"); f <- tempfile(fileext = ".js"); writeLines(r"---(const L = require('fs').readFileSync(process.argv[2], 'utf8').split(/\r?\n/), g = (q) => (L.find((l) => l.trim().startsWith(q)) || '').trim(); const badPairs = () => [], EXPORT_ITEMS = [['r', 0, 0, 0, 'report']]; let S;
const ask = (run) => { S = { pkgBusy: false, sensBusy: false, run: run, xsel: ['r'], pairs: [{ folder: 'P01' }] }; return eval('(() => {' + [g('const pkWait'), g('const pkPause'), g('const canBuild')].join('\n') + '; return [pkWait, canBuild].join(","); })()'); };
console.log([ask({ state: 'running', paused: true, busy: false }), ask({ state: 'running', paused: true, busy: true }), ask({ state: 'running', paused: false, busy: true }), ask({ state: 'done', paused: true }), ask(null)].join('|'), L.some((l) => l.includes("(pkPause ? '<div role=\"status\"") && l.includes('The run is paused')));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); ok <- e1 && identical(o, "false,false|true,false|true,false|false,true|false,true true"); if (!ok) { print(out); cat(o, "\n") }; ok })
expect("Round 136 A-467: a P value too small for the computer, written as text, still gives the standard error; a plain 0 is dropped with the reason", {
  pn <- .num_parse(c("8X10-9", "8 X 10^-9", "8x10-9", "1.5E-8")); b <- c("0.5", "0.1", "0.3", "0.4", "0.2", "0.5"); t <- .import_transform(data.frame(snp = paste0("rs", 1:6), ea = "A", oa = "G", beta = b, p = c("8E-365", "1.5e-23", "0", "8X10-365", "2 x 10^-20", "8 \u00d7 10\u2212365"), stringsAsFactors = FALSE), list(p_scale = "p", scale = "beta"))
  lz <- function(b, lp10) b / stats::uniroot(function(z) stats::pnorm(z, lower.tail = FALSE, log.p = TRUE) + log(2) - lp10 * log(10), c(1, 100), tol = 1e-12)$root
  w <- c(lz(.5, log10(8) - 365), lz(.1, log10(1.5) - 23), NA, lz(.4, log10(8) - 365), lz(.2, log10(2) - 20), lz(.5, log10(8) - 365)); se <- t$d$se; z <- paste(unlist(t$warnings), collapse = " ")
  ok <- isTRUE(all.equal(pn, c(8e-9, 8e-9, 8e-9, 1.5e-8))) && !grepl("not numbers", z) && length(se) == 6L && identical(is.na(se), is.na(w)) && max(abs(se / w - 1), na.rm = TRUE) < 1e-8 && grepl("1 variant with P = 0 will be dropped", z, fixed = TRUE) && !any(grepl("ln_p", names(t$d))); if (!ok) { print(se); print(w); print(z); print(names(t$d)) }; ok })
expect("Round 136 A-468: a web page that comes in place of a GWAS or LD file is not kept, the reason is given, and Resume then finishes the download", {
  r468 <- file.path(tempfile("st468"), "MR Studio"); dir.create(r468, recursive = TRUE); vf <- file.path(dirname(r468), "g.vcf.gz"); nn <- 60; con <- gzfile(vf, "wt")
  writeLines(c("##fileformat=VCFv4.2", "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tieu-a-9", sprintf("1\t%d\trs%d\tA\tG\t.\tPASS\tAF=0.3\tES:SE:LP:AF:SS:ID\t%.4f:0.01:%.3f:0.3:50000:rs%d", 1000 + 1:nn, 1:nn, (1:nn) / 1000, (1:nn) / 10, 1:nn)), con); close(con)
  sp <- list(key = "ieu-a-9", mode = "opengwas", url = "https://127.0.0.1/none", bytes = file.size(vf), name = "Page then file", keep_vcf = FALSE, facts = list(role = "either", kind = "continuous", ancestry = "EUR", independent = "clump", clump_pop = "EUR", scope = "genomewide"), source = list(type = "opengwas_vcf", id = "ieu-a-9", trait = "T"), library = normalizePath(library_dir(r468)))
  d <- .fg_dl_dir("ieu-a-9", r468); dir.create(d, recursive = TRUE); writeLines(jsonlite::toJSON(sp, auto_unbox = TRUE, digits = NA), file.path(d, "spec.json")); part <- file.path(d, "gwas.vcf.gz.part"); k <- 0L
  raw <- readBin(vf, "raw", file.size(vf)); old <- fetch_append; on.exit(assign("fetch_append", old, envir = globalenv()), add = TRUE); add <- function(f, b) { con <- file(f, "ab"); on.exit(close(con)); writeBin(b, con) }
  assign("fetch_append", function(url, part, handle) { k <<- k + 1L; if (k == 1L) { add(part, charToRaw("<html><body>Please sign in</body></html>")); return(invisible(TRUE)) }; h0 <- if (file.exists(part)) file.size(part) else 0; if (k > 6L) stop("too many tries"); if (h0 < length(raw)) add(part, raw[(h0 + 1):length(raw)]); invisible(TRUE) }, envir = globalenv())
  fullgwas_job_run(d); j1 <- fullgwas_job_read("ieu-a-9", r468); p1 <- file.exists(part); fullgwas_job_run(d); j2 <- fullgwas_job_read("ieu-a-9", r468)
  n2 <- tryCatch(nrow(library_dataset("Page then file", r468)$data), error = function(e) 0L); ld <- paste(readLines(file.path(args_dir, "ld_core.R"), warn = FALSE), collapse = "\n")
  ok <- identical(j1$state, "error") && grepl("^A web page came instead of the file", j1$msg) && !p1 && identical(j2$state, "done") && n2 == nn && grepl("A web page came instead of the file", ld, fixed = TRUE); if (!ok) print(list(j1$state, j1$msg, p1, j2$state, j2$msg, n2)); ok })
expect("Round 136 A-469: a count of bytes that holds 401 or 403 is not taken for an expired link", {
  m <- c("transfer closed with 4013 bytes remaining to read", "end of response with 340321 bytes missing", "HTTP/2 stream 1 was closed with 401 bytes outstanding", "The requested URL returned error: 403", "The requested URL returned error: 401 Unauthorized", "HTTP response code said error: The requested URL returned error: 403 ", "HTTP error 403.", "403 Forbidden", "The requested URL returned error: 503")
  f <- get0(".fg_link_gone"); if (is.null(f)) f <- function(x) grepl("40[13]|expired|Forbidden|Unauthorized", x); identical(unname(f(m)), c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)) })
expect("Round 136 A-470: a dataset table that was changed on the disk is refused with a clear message, and never read as other numbers", {
  r470 <- file.path(tempfile("st470"), "MR Studio"); d470 <- file.path(library_dir(r470), "Trait 470"); dir.create(d470, recursive = TRUE); set.seed(470)
  D <- data.frame(snp = paste0("rs", 1:400), effect_allele = "A", other_allele = "G", beta = round(rnorm(400), 6), se = round(runif(400, .01, .1), 6), stringsAsFactors = FALSE)
  lib_table_write(D, d470, "standardised"); pq <- lib_table_path(d470, "standardised"); raw <- readBin(pq, "raw", 1e7); good <- isTRUE(all.equal(lib_table_read(d470, "standardised"), D, check.attributes = FALSE))
  m <- vapply(as.integer(seq(5, length(raw), length.out = 90)), function(i) { x <- raw; x[i] <- xor(x[i], as.raw(1L)); writeBin(x, pq); tryCatch({ lib_table_read(d470, "standardised"); "" }, error = conditionMessage) }, "")
  m <- c(m, vapply(c(0, 4, 500, length(raw) - 1), function(n) { writeBin(raw[seq_len(n)], pq); tryCatch({ lib_table_read(d470, "standardised"); "" }, error = conditionMessage) }, "")); named <- all(grepl("^The table \"standardised\" of \"Trait 470\" is damaged: .*import it again[.]$", m)); writeBin(raw, pq); back <- isTRUE(all.equal(lib_table_read(d470, "standardised"), D, check.attributes = FALSE))
  E <- D; E$beta <- -E$beta; lib_table_write(E, d470, "standardised"); new <- isTRUE(all.equal(lib_table_read(d470, "standardised"), E, check.attributes = FALSE))
  nanoparquet::write_parquet(D, pq, compression = "zstd"); old <- isTRUE(all.equal(lib_table_read(d470, "standardised"), D, check.attributes = FALSE)); unlink(paste0(pq, ".md5")); none <- isTRUE(all.equal(lib_table_read(d470, "standardised"), D, check.attributes = FALSE))
  f470 <- file.path(d470, "a.parquet"); g470 <- file.path(d470, "b.parquet"); moved <- if (exists("pq_move")) { pq_save(D, f470); pq_save(E, g470); pq_move(f470, g470, copy = TRUE); h <- pq_check(g470) && isTRUE(all.equal(.lib_norm(nanoparquet::read_parquet(g470)), D, check.attributes = FALSE)); pq_save(E, g470); pq_move(f470, g470); h && pq_check(g470) && !file.exists(f470) && !file.exists(paste0(f470, ".md5")) } else FALSE
  s <- paste(deparse(fullgwas_save), collapse = " "); ok <- good && named && back && new && old && none && moved && !grepl("write_parquet", s, fixed = TRUE) && grepl("pq_save(res$data", s, fixed = TRUE); if (!ok) print(list(good, sum(!nzchar(m)), unique(m)[1:3], back, new, old, none, moved)); ok })
expect("Round 136 A-471: every switch of the screens has a name for a screen reader, and the LD score box says that the prevalence is a share", {
  j <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("aria-label=\"Remember this column mapping\" aria-checked", j, fixed = TRUE) && grepl("aria-label=\"Write a pre-registration plan\" aria-checked", j, fixed = TRUE) && grepl("binary trait, as a share between 0 and 1 (for example 0.05), for its heritability", j, fixed = TRUE) })
expect("Round 136 A-472: MR-RAPS with the Tukey loss gives the maximum of the robust likelihood and not another solution of the equations (-8.49 and -3.82 before), in the app and in the script", {
  ad472 <- param_adapters()[["raps"]]; dp <- lapply(ad472$params, `[[`, "default"); dp$raps_function <- "mr.raps"; dp$loss <- "tukey"; dp$min_f <- 0
  one472 <- function(r, m) { set.seed(50000 + 11 * r); g <- rnorm(m, 0, .06); sy <- runif(m, .008, .02); a <- rnorm(m, 0, .015); x <- rnorm(m, g, .01); y <- rnorm(m, .2 * g + a, sy)
    D <- data.frame(variant_id = sprintf("1:%d:a:g", seq_len(m) * 1000), snp = paste0("rs", 1:m), ea = "A", oa = "G", beta_x = x, se_x = .01, beta_y = y, se_y = sy, pval_x = 2 * pnorm(-abs(x / .01)), pval_y = 2 * pnorm(-abs(y / sy)), eaf_x = .3, eaf_y = .3, n_x = 1e5, n_y = 1e5, mr_keep = TRUE, stringsAsFactors = FALSE)
    I <- list(kind = "pair_iv", data = D, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta"); z <- ad472$run(I, dp, list(seed = 1L)); b <- z$estimates$estimate[1]; t2 <- z$diagnostics$value[z$diagnostics$name == "raps_overdispersion"]
    # the robust likelihood of the 2020 paper at this overdispersion, written out here (Tukey, k = 4.685)
    L <- function(b) { u <- pmin(abs((y - b * x) / sqrt(sy^2 + t2 + b^2 * .01^2)) / 4.685, 1); sum(1 - (1 - u^2)^3) }; best <- min(vapply(seq(-12, 12, .002), L, 0))
    f <- tempfile("p472"); dir.create(f); i <- materialise_pair(f, list(list(adapter = ad472, input = I, params = dp)), 1L); old <- setwd(f); on.exit(setwd(old), add = TRUE)
    invisible(utils::capture.output(suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i[["raps"]]$script_file), envir = new.env(parent = globalenv())))))); setwd(old); e <- utils::read.csv(list.files(f, "raps_estimates.csv", recursive = TRUE, full.names = TRUE)[1]); d <- utils::read.csv(list.files(f, "raps_diagnostics.csv", recursive = TRUE, full.names = TRUE)[1])
    c(b = b, gap = L(b) - best, script = abs(e$estimate[1] - b) + abs(e$se[1] - z$estimates$se[1]), said = any(grepl("come from function mr.raps.mle", z$diagnostics$note)) && any(grepl("come from function mr.raps.mle", d$note))) }
  R <- rbind(one472(214, 6), one472(219, 6), one472(484, 15)); ok <- all(abs(R[, "b"]) < 1) && all(R[, "gap"] < .02) && all(R[, "script"] < 1e-9) && all(R[, "said"] == 1); if (!ok) print(R); ok })
expect("Round 136 A-472: an older result of MR-RAPS with the Tukey loss is marked, one with the Huber loss is not, and the Methods give the reason for the other function", {
  w <- Filter(function(x) identical(x$before, "1.1.5"), RESULT_FAULTS[names(RESULT_FAULTS) == "raps"]); m <- length(w) == 1L && isTRUE(w[[1]]$when("loss <- \"tukey\"", "")) && !isTRUE(w[[1]]$when("loss <- \"huber\"", ""))
  cx <- function(v) list(list(methods = "raps", p = list(exName = "A", outName = "B"), pay = list(diagnostics = list(list(method = "raps", name = "raps_function", value = v)))))
  m && grepl("^ Here that function gave an effect that is far from the maximum", .raps_fn_txt(cx(2))) && grepl("^ Here that function gave a variance of the pleiotropic effects", .raps_fn_txt(cx(1))) && identical(.raps_fn_txt(list()), "") })
expect("Round 136 A-474: the Run step of an opened study opens and says where the results are, instead of a click that does nothing", {
  if (!nzchar(Sys.which("node"))) stop("node is missing"); f <- tempfile(fileext = ".js"); writeLines(r"---(const L = require('fs').readFileSync(process.argv[2], 'utf8').split(/\r?\n/), g = (q) => (L.find((l) => l.trim().startsWith(q)) || '').trim();
const went = [], S = { maxStep: 6, run: null, payloads: { P01: {} } }, orphanBusy = () => false, go = (x) => went.push(x), eyebrow = (x) => x, h1 = (x) => '<h1>' + x + '</h1>', sub = (x) => x, frame = (a, b, c) => c, vOrphan = () => 'ORPHAN';
eval(g('const STEPS =').replace('const STEPS', 'var STEPS'));
const nav = (v) => { eval("switch ('nav') { " + g("case 'nav':") + ' }'); };
nav('run'); nav('results'); S.maxStep = 1; nav('run');
const vr = () => { eval('var vRun1 = function () { ' + g('if (!S.run && orphanBusy())') + ' ' + g('if (!S.run) return frame') + '\n }'); return vRun1(); };
const a = vr(); S.payloads = {}; const b = vr();
console.log([went.join(','), /No run is going on/.test(a) && /on the Results step/.test(a) && /starts on the Methods step/.test(a), /Not started/.test(b) && !/Results step/.test(b)].join('|'));)---", f)
  o <- paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "); ok <- identical(o, "run,results|true|true"); if (!ok) cat(substr(o, 1, 300), "\n"); ok })
expect("Round 136 A-475: an expired link, a server that cannot continue a part and a missing network are recognised in the GWAS and in the LD panel download", {
  w475 <- tempfile("dl475"); dir.create(w475); r475 <- file.path(w475, "MR Studio"); dir.create(r475); vf <- file.path(w475, "g.vcf.gz"); nn <- 400L; con <- gzfile(vf, "wt")
  writeLines(c("##fileformat=VCFv4.2", "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tieu-a-9", sprintf("1\t%d\trs%d\tA\tG\t.\tPASS\tAF=0.3\tES:SE:LP:AF:SS:ID\t%.4f:0.01:%.3f:0.3:50000:rs%d", 1000L + 1:nn, 1:nn, (1:nn) / 1000, (1:nn) / 10, 1:nn)), con); close(con)
  srv <- file.path(w475, "srv.R"); pidf <- file.path(w475, "pid"); if (!exists(".Random.seed", globalenv())) set.seed(475); keep <- get(".Random.seed", globalenv()); set.seed(NULL); port <- httpuv::randomPort(); dead <- httpuv::randomPort(); assign(".Random.seed", keep, globalenv())
  tx <- file.path(w475, "note.txt"); writeLines(as.character(1:20000), tx); tg <- file.path(w475, "p.tgz"); o <- setwd(w475); utils::tar(tg, "note.txt", compression = "gzip", tar = "internal"); setwd(o)
  writeLines(c("a <- commandArgs(TRUE); writeLines(as.character(Sys.getpid()), a[3]); hd <- list('Content-Type' = 'application/octet-stream')",
    "httpuv::runServer('127.0.0.1', as.integer(a[2]), list(call = function(req) { p <- req$PATH_INFO; if (grepl('gone', p)) return(list(status = 403L, headers = hd, body = 'gone')); if (grepl('busy', p)) return(list(status = 503L, headers = hd, body = 'busy'))",
    "  f <- file.path(a[1], if (grepl('tgz', p)) 'p.tgz' else 'g.vcf.gz'); list(status = 200L, headers = hd, body = readBin(f, 'raw', file.size(f))) }))"), srv)
  rscript_background(c("--vanilla", shQuote(srv), shQuote(w475), port, shQuote(pidf)), log = tempfile()); on.exit(if (file.exists(pidf)) tools::pskill(as.integer(readLines(pidf))), add = TRUE)
  U <- function(x, p = port) sprintf("http://127.0.0.1:%d/%s", p, x); up <- FALSE; for (i in 1:240) { if (isTRUE(tryCatch(curl::curl_fetch_memory(U("x"))$status_code == 200, error = function(e) FALSE))) { up <- TRUE; break }; Sys.sleep(.5) }
  had <- exists("Sys.sleep", globalenv(), inherits = FALSE); assign("Sys.sleep", function(time) invisible(), envir = globalenv()); on.exit(if (!had) rm("Sys.sleep", envir = globalenv()), add = TRUE)
  one <- function(key, url, part) { sp <- list(key = key, mode = "opengwas", url = url, bytes = file.size(vf), name = key, keep_vcf = FALSE, facts = list(role = "either", kind = "continuous", ancestry = "EUR", independent = "clump", clump_pop = "EUR", scope = "genomewide"), source = list(type = "opengwas_vcf", id = key, trait = "T"), library = normalizePath(library_dir(r475), mustWork = FALSE))
    dir.create(library_dir(r475), recursive = TRUE, showWarnings = FALSE); d <- .fg_dl_dir(key, r475); dir.create(d, recursive = TRUE); writeLines(jsonlite::toJSON(sp, auto_unbox = TRUE, digits = NA), file.path(d, "spec.json")); if (part) writeBin(readBin(vf, "raw", 2000L), file.path(d, "gwas.vcf.gz.part")); fullgwas_job_run(d); j <- fullgwas_job_read(key, r475); paste(j$state, j$msg) }
  a <- c(one("gone403", U("gone"), TRUE), one("norange", U("g"), TRUE), one("offline", U("g", dead), FALSE)); n <- tryCatch(nrow(library_dataset("norange", r475)$data), error = function(e) 0L)
  ld <- function(url, part) { d <- tempfile("ld475", w475); dir.create(d); old <- system2; assign("system2", function(...) 0L, envir = globalenv()); ld_panel_download_start("EUR", d, url, file.size(tg), "PANEL_SHA256_PENDING"); rm("system2", envir = globalenv())
    jf <- file.path(d, "download_job.R"); x <- readLines(jf, encoding = "UTF-8"); writeLines(gsub("Sys.sleep(10)", "NULL", x, fixed = TRUE), jf, useBytes = TRUE); if (part) writeBin(readBin(tg, "raw", 2000L), file.path(d, "1kg.v3.tgz.part"))
    Sys.setenv(RHOME = R.home()); system2(default_rscript(), c("--vanilla", shQuote(jf), shQuote(d), shQuote(url), format(file.size(tg), scientific = FALSE), "PANEL_SHA256_PENDING", "EUR"), stdout = file.path(d, "l"), stderr = file.path(d, "l")); c(jsonlite::fromJSON(file.path(d, "download_status.json"))$msg, file.size(file.path(d, "1kg.v3.tgz.part"))) }
  b1 <- ld(U("p.tgz"), TRUE); b2 <- ld(U("busy.tgz"), TRUE); b3 <- ld(U("p.tgz", dead), FALSE)
  k <- c(up, grepl("^error The download link has expired. Choose Resume", a[1]), grepl("^done", a[2]), n == nn, grepl("^error Nothing could be downloaded \\(.+\\)[.] Check the internet connection", a[3]), grepl("^The archive did not hold EUR", b1[1]), grepl("^The download stopped at 2000 of", b2[1]), identical(b2[2], "2000"), grepl("^Nothing could be downloaded \\(", b3[1]))
  if (!all(k)) { cat("   ", k, "\n"); print(c(a, b1, b2, b3)) }; all(k) })
local({
  rt <- tempfile("r136-"); dir.create(rt); m <- list(snp = "snp", ea = "ea", oa = "oa", eaf = "eaf", beta = "beta", se = "se", p = "p", n = "n")
  fc <- function(nm, role) list(name = nm, role = role, kind = "continuous", scale = "beta", ea_ok = "yes", frq = "eaf", build = "37", ancestry = "EUR", n = "", scope = "selected", sex = "both", ukb = FALSE, independent = if (role == "exposure") "yes" else "no", strand = "unknown")
  X <- data.frame(snp = paste0("rs", 1:5), ea = "A", oa = "G", eaf = c(.2, .25, .3, .35, .4), beta = c(.1, .11, .12, .13, .14), se = .01, n = 100000 + 1:5); X$p <- 2 * stats::pnorm(-abs(X$beta / X$se))
  Y <- X; Y$beta <- c(.02, .03, .02, .04, .03); Y$n <- 250000 + 1:5; Y$p <- 2 * stats::pnorm(-abs(Y$beta / Y$se))
  put <- function(d, nm, role) { f <- tempfile(fileext = ".csv"); utils::write.csv(d, f, row.names = FALSE); import_save(f, basename(f), ",", names(d), m, fc(nm, role), root = rt) }
  put(X, "X136", "exposure"); put(Y, "Y136", "outcome"); d <- library_pair_input("lib:X136", "lib:Y136", 5e-8, rt)$input$data; i <- match(d$variant_id, X$snp)
  expect("Round 136 T1: each side of an imported pair keeps its own sample size", nrow(d) == 5L && !anyNA(i) && isTRUE(all.equal(as.numeric(d$n_x), X$n[i], tolerance = 1e-12)) && isTRUE(all.equal(as.numeric(d$n_y), Y$n[i], tolerance = 1e-12)))
})
local({
  d <- data.frame(variant_id = c("rs1", "rs2"), ea = "A", oa = "T", beta_x = .1, se_x = .01, eaf_x = c(.419, .421), beta_y = .02, se_y = .01, eaf_y = c(.419, .421), p_x = 1e-10, p_y = .1, n_x = 1, n_y = 1, harmonise_action = "dropped_palindromic", mr_keep = FALSE, stringsAsFactors = FALSE)
  w <- vapply(pal_table(d, c(TRUE, TRUE)), `[[`, "", "what")
  fq <- data.frame(SNP = c("rs1", "rs2", "rs11", "rs12"), A1 = "A", A2 = c("G", "G", "T", "T"), MAF = c(.419, .421, .419, .421), stringsAsFactors = FALSE)
  b <- pal_proxy_bad(data.frame(key = c("rs1", "rs2"), ea = "A", oa = "G", eaf = c(.419, .421), proxy_snp = c("rs11", "rs12"), stringsAsFactors = FALSE), fq)
  expect("Round 136 T2: the default cut-off for palindromic variants and palindromic proxies lies between 0.419 and 0.421", identical(unname(w), c("drop_disagree", "drop_maf")) && identical(as.logical(b), c(FALSE, TRUE)))
})
local({
  st <- tempfile("med136-"); dir.create(st); q <- function(f, m, d) { p <- file.path(st, "03_pairs", f, "04_tables"); dir.create(p, recursive = TRUE); utils::write.csv(d, file.path(p, paste0(m, "_estimates.csv")), row.names = FALSE) }
  q("P01", "ivw_mre", data.frame(estimand = "causal_effect", exposure_id = "x", estimate = .5, se = .05, scale = "beta")); q("P02", "ivw_mre", data.frame(estimand = "causal_effect", exposure_id = "x", estimate = .4, se = .03, scale = "beta"))
  q("P03", "mvivw", data.frame(estimand = "direct_effect", exposure_id = c("x", "m"), estimate = c(.3, .45), se = c(.06, .04), scale = "beta"))
  s <- mediation_script(list(x_id = "x", y_id = "y", x_label = "X", y_label = "Y", scale = "beta", ci_level = .95, uni_method = "ivw_mre", total = "P01", mediators = list(list(id = "m", label = "M", xm = "P02", direct = "P03")), joint = NULL))
  f <- file.path(st, "mediation.R"); writeLines(s, f); old <- setwd(st); on.exit(setwd(old), add = TRUE); sys.source(f, envir = new.env(parent = globalenv()))
  r <- utils::read.csv(file.path(st, "04_across_pairs", "mediation", "mediation_results.csv"), stringsAsFactors = FALSE); g <- function(k) r[r$mediator == "M" & r$method == k & r$quantity == "indirect", ]; a <- g("difference"); b <- g("product"); se <- sqrt(.05^2 + .06^2)
  expect("Round 136 T3: the indirect effect by difference is total minus direct, with the error and the interval of the two together", nrow(a) == 1L && abs(a$estimate - .2) < 1e-12 && abs(a$se - se) < 1e-12 && abs(a$ci_lower - (.2 - stats::qnorm(.975) * se)) < 1e-10 && nrow(b) == 1L && abs(b$estimate - .18) < 1e-12)
})
local({
  lf <- data.frame(id = c("rs1", "rs2", "rs3"), loo_b = c(.45, .5, .55), loo_se = c(.1, .12, .3), stringsAsFactors = FALSE); full <- list(b = .5, lo = .3, hi = .7); z <- stats::qnorm(.975)
  seg <- function(ratio) { grDevices::pdf(NULL, width = 5.5, height = 3.5); on.exit(grDevices::dev.off()); grDevices::dev.control(displaylist = "enable"); .draw_loo(lf, full, z, "odds ratio of B per SD of A (log scale)", ratio = ratio); r <- grDevices::recordPlot()[[1]]
    s <- Filter(function(k) identical(k[[2]][[1]]$name, "C_segments"), r); k <- as.list(s[[1]][[2]])[-1]; list(n = length(s), lo = as.numeric(k[[1]]), hi = as.numeric(k[[3]])) }
  lo <- c(lf$loo_b - z * lf$loo_se, full$lo); hi <- c(lf$loo_b + z * lf$loo_se, full$hi); a <- seg(TRUE); b <- seg(FALSE)
  expect("Round 136 T4: the leave-one-out figure draws the limits as odds ratios for a binary outcome and as they are for a continuous one", a$n == 1L && isTRUE(all.equal(a$lo, exp(lo), tolerance = 1e-10)) && isTRUE(all.equal(a$hi, exp(hi), tolerance = 1e-10)) && isTRUE(all.equal(b$lo, lo, tolerance = 1e-10)) && isTRUE(all.equal(b$hi, hi, tolerance = 1e-10)))
})
local({
  h <- studio_new("T136 workbook"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); u <- pair_input("expA", "outA")$input; u$outcome_scale <- "log_or"; m <- c("ivw_mre", "wm"); b <- studio_run(h, "A", "O", u, m, idx = 1L)
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outA", exName = "A", outName = "O", folder = b$pair_folder, methods = as.list(m), ci = .95, pthr = 5e-8, simulated = TRUE)))
  pk <- build_package(h, c("report", "tables"), 180); x <- as.data.frame(readxl::read_excel(file.path(pk$dir, "supplement_tables.xlsx"), sheet = "Estimates")); x <- x[x$method_id %in% m, ]; n <- function(k) suppressWarnings(as.numeric(x[[k]])); near <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-3))
  s <- do.call(rbind, lapply(m, function(k) utils::read.csv(file.path(h$dir, "03_pairs", b$pair_folder, "04_tables", paste0(k, "_estimates.csv")))[, c("estimate", "ci_lower", "ci_upper")])); o <- match(x$method_id, m)
  expect("Round 136 T5: the odds ratio and its two limits in the workbook are exp of the saved estimate and limits, the lower one below the upper one", nrow(x) == 2L && !anyNA(o) && near(n("or"), exp(s$estimate[o])) && near(n("or_ci_lower"), exp(s$ci_lower[o])) && near(n("or_ci_upper"), exp(s$ci_upper[o])) && all(n("or_ci_lower") < n("or")) && all(n("or") < n("or_ci_upper")))
})
local({
  o1 <- library_recipe; o2 <- .eff_scale; on.exit({ assign("library_recipe", o1, envir = globalenv()); assign(".eff_scale", o2, envir = globalenv()) }, add = TRUE)
  assign("library_recipe", function(name, ...) list(trait = name, facts = list(kind = "binary")), envir = globalenv()); assign(".eff_scale", function(rec, ...) "log_or", envir = globalenv())
  t <- paste(binary_exposure_limitations(list(list(p = list(ex = "lib:T136", exName = "Trait A")))), collapse = " ")
  expect("Round 136 T6: the limitations of a binary exposure give log(2) as the factor for a doubling of its odds", grepl(sprintf("multiply by %.3f for a doubling of its odds", log(2)), t, fixed = TRUE))
})
local({ pl <- plink_bin(); if (is.na(pl)) return(skip("SKIP  Round 136 T7 (clumping window): PLINK is not available here\n"))
  set.seed(136); n <- 400; g1 <- stats::rbinom(n, 2, .4); g2 <- ifelse(stats::runif(n) < .95, g1, stats::rbinom(n, 2, .4)); g3 <- stats::rbinom(n, 2, .3); al <- function(g, a, b) paste(ifelse(g >= 1, a, b), ifelse(g == 2, a, b))
  dr <- tempfile("ped136"); dir.create(dr); writeLines(paste(seq_len(n), seq_len(n), 0, 0, 1, 1, al(g1, "A", "G"), al(g2, "C", "T"), al(g3, "A", "C")), file.path(dr, "x.ped")); writeLines(sprintf("1 rs%d 0 %d", 1:3, c(1000000, 1100000, 9000000)), file.path(dr, "x.map"))
  invisible(system2(pl, c("--file", shQuote(file.path(dr, "x")), "--make-bed", "--out", shQuote(file.path(dr, "EUR"))), stdout = TRUE, stderr = TRUE)); cl <- function(kb) ld_clump_here(paste0("rs", 1:3), c(1e-20, 1e-12, 1e-10), .001, kb, "EUR", dir = dr, bin = pl)$status
  expect("Round 136 T7: a linked variant 100 kb away goes with a window of 250 kb and stays with a window of 50 kb", stats::cor(g1, g2)^2 > .5 && stats::cor(g1, g3)^2 < .05 && identical(cl(250)[1:2], c("index", "clumped")) && identical(cl(50)[1:2], c("index", "index"))) })
local({
  d <- data.frame(variant_id = c("a", "b", "c", "e"), beta_x = c(.4375, .5, .5625, .625), se_x = .125, mr_keep = TRUE, stringsAsFactors = FALSE); e <- new.env(parent = globalenv()); e$dat <- d; e$min_f <- 16
  invisible(utils::capture.output(eval(parse(text = .script_lines_minf(2L)), e)))
  expect("Round 136 T8: the screen and the figures keep a variant whose F equals the minimum, as the scripts do", identical(.low_f(d, 16), c(TRUE, FALSE, FALSE, FALSE)) && identical(.used_data(d, 16)$variant_id, c("b", "c", "e")) && identical(as.character(e$dat$variant_id), c("b", "c", "e")))
})
local({
  d <- .import_transform(data.frame(ea = "A", oa = "G", beta = c("0.2", "0.1", "0.01"), se = c("0.02", "0.03", "0.02"), p = c("7.3", "2", "0.3"), stringsAsFactors = FALSE), list(scale = "beta", p_scale = "mlog10"))$d
  expect("Round 136 T9: a -log10(P) column becomes 10 to the power of minus its value", length(d$p) == 3L && isTRUE(all.equal(as.numeric(d$p), c(10^-7.3, 10^-2, 10^-0.3), tolerance = 1e-12)))
})
local({
  z <- c(4, -6, 0.5); f <- c(.3, .5, .1); n <- c(10000, 20000, 50000); d <- .import_transform(data.frame(ea = "A", oa = "G", z = as.character(z), eaf = as.character(f), n = as.character(n), stringsAsFactors = FALSE), list(scale = "z", frq = "eaf", p_scale = "p"))$d
  s <- 1 / sqrt(2 * f * (1 - f) * (n + z^2))
  expect("Round 136 T10: the standard error from a Z score is 1 / sqrt(2 f (1 - f) (n + z^2)) and the effect is z times that", length(d$se) == 3L && isTRUE(all.equal(as.numeric(d$se), s, tolerance = 1e-10)) && isTRUE(all.equal(as.numeric(d$beta), z * s, tolerance = 1e-10)))
})
expect("Round 136 A-477: a start that is held up by a question of the system explains itself and waits", {
  h <- paste(readLines(file.path(args_dir, "..", "shell", "dist", "index.html"), warn = FALSE), collapse = "\n"); j <- sub("(?s).*<script>(.*)</script>.*", "\\1", h, perl = TRUE); f <- tempfile(fileext = ".js")
  writeLines(c("const run = (q) => { const els = {}, T = []; const document = { getElementById: (i) => els[i] = els[i] || { style: {}, textContent: '' } }; const location = { search: q }; const setTimeout = (g, t) => T.push([g, t]);", j,
    "  const n = T.length, t = n ? T[0][1] : 0; if (n) T[0][0](); return [n, t, els.err ? els.err.style.display : '', els.err ? els.err.textContent : '', els.msg ? els.msg.textContent : '']; };", "console.log(JSON.stringify([run(''), run('?error=Broken')]));"), f)
  r <- jsonlite::fromJSON(paste(system2("node", shQuote(f), stdout = TRUE), collapse = ""), simplifyVector = FALSE); m <- paste(readLines(file.path(args_dir, "..", "shell", "src", "main.rs"), warn = FALSE), collapse = "\n")
  identical(r[[1]][[1]], 1L) && r[[1]][[2]] <= 30000 && identical(r[[1]][[3]], "block") && grepl("please answer it", r[[1]][[4]], fixed = TRUE) && identical(r[[2]][[1]], 0L) && identical(r[[2]][[4]], "Broken") && grepl("could not start", r[[2]][[5]], fixed = TRUE) &&
    grepl("is_some() { 90 } else { 600 }", m, fixed = TRUE) && grepl("Duration::from_secs(wait)", m, fixed = TRUE) })
expect("Round 136 A-478: both functions of MR-RAPS with the three losses: app and script give the same, function mr.raps.mle gives the published numbers of the 2020 paper, and the function is named", {
  ad <- param_adapters()[["raps"]]; data("bmi.sbp", package = "mr.raps", envir = environment()); ok <- TRUE; say <- function(...) { ok <<- FALSE; cat("   ", ..., "\n") }
  asread <- function(I) { for (k in c("beta_x", "se_x", "beta_y", "se_y")) I$data[[k]] <- utils::type.convert(sprintf("%.17g", I$data[[k]]), as.is = TRUE); I }   # the numbers as a script reads them from its file (an ARM R may read another last digit)
  P <- list(`160` = c(l2 = "0.301 0.158", huber = "0.378 0.121", tukey = "0.402 0.106"), `25` = c(l2 = "0.364 0.133", huber = "0.354 0.131", tukey = "0.361 0.133"))   # Table 4 of the paper
  for (k in names(P)) { b <- if (k == "25") bmi.sbp[bmi.sbp$pval.selection < 5e-8, ] else bmi.sbp; n <- nrow(b); if (n != as.integer(k)) say("variants", n)
    D <- data.frame(variant_id = sprintf("1:%d:a:g", seq_len(n) * 1000), snp = as.character(b$SNP), ea = "A", oa = "G", beta_x = b$beta.exposure, se_x = b$se.exposure, beta_y = b$beta.outcome, se_y = b$se.outcome, pval_x = .5, pval_y = .5, eaf_x = .3, eaf_y = .3, n_x = 1e5, n_y = 1e5, mr_keep = TRUE, stringsAsFactors = FALSE)
    I <- list(kind = "pair_iv", data = D, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta")
    for (fn in c("mr.raps.mle", "mr.raps")) for (L in c("l2", "huber", "tukey")) { dp <- lapply(ad$params, `[[`, "default"); dp$loss <- L; dp$raps_function <- fn; dp$min_f <- 0; z <- ad$run(I, dp, list(seed = 1L)); e <- z$estimates; w <- paste(k, fn, L)
      q <- { set.seed(1L); if (fn == "mr.raps.mle") suppressWarnings(mr.raps::mr.raps.mle(D$beta_x, D$beta_y, D$se_x, D$se_y, TRUE, L, pruning = FALSE)) else suppressWarnings(mr.raps::mr.raps(data.frame(beta.exposure = D$beta_x, beta.outcome = D$beta_y, se.exposure = D$se_x, se.outcome = D$se_y), FALSE, TRUE, L, shrinkage = FALSE)) }
      if (max(abs(c(e$estimate - q$beta.hat, e$se - q$beta.se, z$diagnostics$value[1] - q$tau2.hat))) > 1e-9) say(w, "differs from the package", e$estimate, q$beta.hat)
      if (fn == "mr.raps.mle" && !identical(sprintf("%.3f %.3f", e$estimate, e$se), P[[k]][[L]])) say(w, "published", P[[k]][[L]], "here", sprintf("%.3f %.3f", e$estimate, e$se))
      if (!any(z$diagnostics$name == "raps_used" & z$diagnostics$note == sprintf("the estimate comes from function %s of the R package mr.raps, with the %s loss", fn, c(l2 = "squared-error", huber = "Huber", tukey = "Tukey")[[L]])) || any(z$diagnostics$name == "raps_function")) say(w, "function not named")
      if (k == "25") { f <- tempfile("p478"); dir.create(f); i <- materialise_pair(f, list(list(adapter = ad, input = I, params = dp)), 1L); run_in_dir(f, invisible(utils::capture.output(suppressMessages(sys.source(file.path("02_scripts", i[["raps"]]$script_file), envir = new.env(parent = globalenv()))))))
        r <- read_method_results(f, "raps"); e3 <- ad$run(asread(I), dp, list(seed = 1L))$estimates; u <- max(abs(c(r$estimates$estimate - e3$estimate, r$estimates$se - e3$se)), abs(c(e3$estimate - e$estimate, e3$se - e$se)) / 1e5); if (!(u <= 1e-12) || !identical(r$diagnostics$note, z$diagnostics$note)) say(w, "script differs by", u, "notes the same:", identical(r$diagnostics$note, z$diagnostics$note))
        t <- readLines(file.path(f, "02_scripts", i[["raps"]]$script_file)); if (!any(t == sprintf("raps_function <- \"%s\"", fn)) || !any(grepl("19-AOS1866", t)) || any(grepl("dyz142", t) & grepl("^# function mr.raps:", t)) != (fn == "mr.raps")) say(w, "script text") } } }
  ok })
expect("Round 136 A-478: a wrong solution of either function of MR-RAPS is found, and the other function is used and named, in the app and in the script", {
  ad <- param_adapters()[["raps"]]; ok <- TRUE; say <- function(...) { ok <<- FALSE; cat("   ", ..., "\n") }
  asread <- function(I) { for (k in c("beta_x", "se_x", "beta_y", "se_y")) I$data[[k]] <- utils::type.convert(sprintf("%.17g", I$data[[k]]), as.is = TRUE); I }   # the numbers as a script reads them from its file (an ARM R may read another last digit)
  # the two equations of the 2020 paper, solved here in turn from the median of the ratios, first with the Huber loss
  rho <- function(t, L) if (L == "huber") ifelse(abs(t) <= 1.345, t^2 / 2, 1.345 * (abs(t) - .6725)) else pmin(1, 1 - (1 - pmin(1, (t / 4.685)^2))^3) * 4.685^2 / 6
  tps <- function(t, L) if (L == "huber") abs(t) * pmin(abs(t), 1.345) else t^2 * (1 - pmin(1, (t / 4.685)^2))^2
  ref <- function(x, y, sx, sy, L) { b <- median(y / x); for (M in unique(c("huber", L))) { dl <- integrate(function(u) tps(u, M) * dnorm(u), -9, 9, subdivisions = 2000L, rel.tol = 1e-10)$value; for (i in 1:100) {
    E <- function(a) { v <- a + sy^2 + sx^2 * b^2; sum(sx^2 * (tps((y - b * x) / sqrt(v), M) - dl) / v) }; g <- c(0, 10^seq(-8, 2, .02)); k <- which(vapply(g, E, 0) > 0); a <- if (length(k)) uniroot(E, g[max(k) + 0:1], tol = 1e-14)$root else 0
    o <- optimize(function(z) sum(rho((y - z * x) / sqrt(a + sy^2 + sx^2 * z^2), M)), b + c(-1, 1) * 3, tol = 1e-9)$minimum; d <- abs(o - b); b <- o; if (d < 1e-8) break } }; b }
  one <- function(seed, k, tau, out, fn, L) { set.seed(seed); sx <- rep(.01, k); sy <- runif(k, .008, .015); g <- rnorm(k, 0, .08); g <- g + sign(g) * .03; al <- rnorm(k, 0, tau); if (out) { o <- seq_len(round(.1 * k)); al[o] <- al[o] + sign(g[o]) * .15 }
    x <- rnorm(k, g, sx); y <- rnorm(k, .3 * g + al, sy); D <- data.frame(variant_id = sprintf("1:%d:a:g", seq_len(k) * 1000), snp = paste0("rs", 1:k), ea = "A", oa = "G", beta_x = x, se_x = sx, beta_y = y, se_y = sy, pval_x = .5, pval_y = .5, eaf_x = .3, eaf_y = .3, n_x = 1e5, n_y = 1e5, mr_keep = TRUE, stringsAsFactors = FALSE)
    I <- list(kind = "pair_iv", data = D, exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta"); dp <- lapply(ad$params, `[[`, "default"); dp$loss <- L; dp$raps_function <- fn; dp$min_f <- 0; z <- ad$run(I, dp, list(seed = 1L)); e <- z$estimates; u <- z$diagnostics
    other <- setdiff(c("mr.raps.mle", "mr.raps"), fn); raw <- suppressWarnings(if (fn == "mr.raps.mle") mr.raps::mr.raps.mle(x, y, sx, sy, TRUE, L, pruning = FALSE) else { set.seed(1L); invisible(capture.output(q <- mr.raps::mr.raps(data.frame(beta.exposure = x, beta.outcome = y, se.exposure = sx, se.outcome = sy), FALSE, TRUE, L, shrinkage = FALSE))); q }); w <- paste(seed, fn, L)
    r <- ref(x, y, sx, sy, L); if (abs(e$estimate - r) > .2 * e$se) say(w, "estimate", e$estimate, "reference", r, "SE", e$se)
    if (abs(raw$beta.hat - r) < e$se && abs(sqrt(raw$tau2.hat) - sqrt(u$value[1])) < .3 * sqrt(u$value[1])) say(w, "the function alone was right, so this case shows nothing")
    if (!any(u$name == "raps_function" & u$value %in% 1:2 & grepl(sprintf("come from function %s of the same package", other), u$note, fixed = TRUE)) || !any(u$name == "raps_used" & grepl(sprintf("function %s of", other), u$note, fixed = TRUE))) say(w, "the other function is not named")
    f <- tempfile("q478"); dir.create(f); i <- materialise_pair(f, list(list(adapter = ad, input = I, params = dp)), 1L); run_in_dir(f, invisible(utils::capture.output(suppressMessages(sys.source(file.path("02_scripts", i[["raps"]]$script_file), envir = new.env(parent = globalenv()))))))
    s <- read_method_results(f, "raps"); e3 <- ad$run(asread(I), dp, list(seed = 1L))$estimates; v <- abs(s$estimates$estimate - e3$estimate) + abs(s$estimates$se - e3$se) + (abs(e3$estimate - e$estimate) + abs(e3$se - e$se)) / 1e5; if (!(v <= 1e-12) || !identical(s$diagnostics$note, u$note)) say(w, "script differs by", v, "notes the same:", identical(s$diagnostics$note, u$note)) }
  one(3, 30, .11, FALSE, "mr.raps.mle", "tukey"); one(4, 30, .23, FALSE, "mr.raps.mle", "huber"); one(5, 30, .012, TRUE, "mr.raps", "tukey"); ok })
expect("Round 136 A-478: results, Methods text, references and settings name the function of MR-RAPS, and every older result is marked", {
  ok <- TRUE; say <- function(...) { ok <<- FALSE; cat("   ", ..., "\n") }; st <- tempfile("s478"); pd <- file.path(st, "03_pairs", "P01_a"); dir.create(file.path(pd, "02_scripts"), recursive = TRUE); dir.create(file.path(pd, "04_tables")); sf <- file.path(pd, "02_scripts", "03_raps.R")
  dg <- function(n, v) utils::write.csv(data.frame(name = n, value = v, df = NA, p = NA, note = "x"), file.path(pd, "04_tables", "raps_diagnostics.csv"), row.names = FALSE); lab <- function() method_label(st, "P01_a", "raps")
  writeLines("loss <- \"huber\"", sf); dg("raps_overdispersion", .1); if (!identical(lab(), "MR-RAPS (mr.raps, Huber loss)") || !identical(pair_settings(st, "P01_a")$raps_function, "mr.raps")) say("old script", lab()); dg(c("raps_overdispersion", "raps_function"), c(.1, 1)); if (!identical(lab(), "MR-RAPS (mr.raps.mle, Huber loss)")) say("old script, other function")
  writeLines("raps_function <- \"mr.raps.mle\"", sf); dg(c("raps_overdispersion", "raps_used"), c(.1, 1)); if (!identical(lab(), "MR-RAPS (mr.raps.mle, Huber loss)") || !identical(pair_settings(st, "P01_a")$raps_function, "mr.raps.mle")) say("new script"); dg(c("raps_overdispersion", "raps_used", "raps_function"), c(.1, 2, 1)); if (!identical(lab(), "MR-RAPS (mr.raps, Huber loss)")) say("new script, other function")
  es <- data.frame(method = c("ivw_mre", "raps"), estimand = "causal_effect", estimate = .1, se = .04, ci_lower = .02, ci_upper = .18, ci_level = .95, p = .01, n_ivs = 20L, scale = "log_or", stringsAsFactors = FALSE)
  cx <- function(fn, d = list()) list(p = list(ex = "A", out = "B", exName = "A", outName = "B", folder = "f"), ce = es, est = es, kept = data.frame(id = sprintf("rs%d", 1:20)), mean_f = 60, min_f = 31, n_weak = 0L, methods = es$method, settings = list(ivw_model = "mre_floor", raps_function = fn), pay = list(diagnostics = d, variants = list()), overlap = list(answer = "none"), ledger = list(), simulated = FALSE)
  mt <- function(...) paste(unlist(.report_text_uni(list(...), "s")$methods), collapse = " "); d <- function(k) list(list(method = "raps", name = "raps_function", value = k, note = "x")); has <- function(t, x) grepl(x, t, fixed = TRUE)
  a <- mt(cx("mr.raps.mle")); b <- mt(cx("mr.raps")); e <- mt(cx("mr.raps.mle", d(1))); f <- mt(cx("mr.raps", d(2)))
  if (!has(a, "with function mr.raps.mle of the mr.raps package") || has(a, "Zhao 2019") || has(a, "TwoSampleMR)")) say("text of mr.raps.mle")
  if (!has(b, "with function mr.raps [Zhao 2019] (without shrinkage, as in TwoSampleMR) of the mr.raps package") || !has(b, "[Zhao 2020b]")) say("text of mr.raps")
  if (!has(e, "come from function mr.raps of the same package [Zhao 2019]") || !has(f, "come from function mr.raps.mle of the same package.")) say("text of the other function")
  if (!is.null(.raps_refs(list(cx("mr.raps.mle")))) || !identical(.raps_refs(list(cx("mr.raps"))), "zhao2019") || !identical(.raps_refs(list(cx("mr.raps.mle", d(1)))), "zhao2019") || !grepl("10.1093/ije/dyz142", ref_text(REFS$zhao2019))) say("references")
  w <- Filter(function(x) identical(x$before, "1.2.0"), RESULT_FAULTS[names(RESULT_FAULTS) == "raps"]); if (length(w) != 1L || !is.null(w[[1]]$when) || !identical(param_adapters()$raps$adapter_version, "1.2.0")) say("mark"); ok })
expect("Round 136 A-480: the reason of a method that stopped ends with one full stop, also when the message of its package has its own", {
  z <- method_failure_text("hetpen", "It printed its reason above and returned nothing. Use fewer instruments, or another method.", 56L); w <- method_failure_text("hetpen", "subscript out of bounds", 56L)
  t <- .failed_text(list(c(list(method = "hetpen"), z), c(list(method = "ppmr"), w))); !grepl("..", t, fixed = TRUE) && grepl("or another method. The other methods", t, fixed = TRUE) && grepl("subscript out of bounds. The other methods", t, fixed = TRUE) })
expect("Round 136 A-481: a saved method without an estimate is named as such; it is not shown as 0, not counted as a method that disagrees, and does not stop the package", {
  h <- studio_new("A481 no estimate"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); i <- pair_input("expB", "outB"); r <- studio_run(h, i$exposure_label, i$outcome_label, i$input, c("ivw_mre", "egger", "wm", "maxlik"), idx = 1L)
  f <- file.path(h$dir, "03_pairs", r$pair_folder, "04_tables", "maxlik_estimates.csv"); d <- utils::read.csv(f); d[c("estimate", "ci_lower", "ci_upper", "p")] <- NA; d$se <- 0; utils::write.csv(d, f, row.names = FALSE)
  ui_state_set(h$con, "pairs", list(list(ex = "expB", out = "outB", exName = i$exposure_label, outName = i$outcome_label, folder = r$pair_folder, methods = as.list(c("ivw_mre", "egger", "wm", "maxlik")), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = i$ledger)))
  p <- pair_payload(h$dir, r$pair_folder); m <- vapply(p$estimates, `[[`, "", "method"); n <- vapply(p$method_notes, function(x) paste(x$method, x$text), "")
  b <- build_package(h, c("figs", "report", "tables"), 140); x <- paste(readLines(file.path(b$dir, "report.html"), warn = FALSE, encoding = "UTF-8"), collapse = " ")
  !"maxlik" %in% m && all(c("ivw_mre", "egger") %in% m) && any(grepl("^maxlik it ran but gave no estimate", n)) && "maxlik" %in% p$methods_run && file.exists(file.path(b$dir, "figures", "P1_scatter.pdf")) && grepl("it ran but gave no estimate", x, fixed = TRUE) })
expect("Round 136 A-483: the notice about too few instruments in an outcome names the exposure too", {
  rt <- file.path(tempfile("r136w"), "MR Studio"); dir.create(library_dir(rt), recursive = TRUE); on.exit(unlink(dirname(rt), recursive = TRUE), add = TRUE)
  wr <- function(nm, rec, ids, p) { d <- file.path(library_dir(rt), nm); dir.create(d); lib_table_write(data.frame(snp = ids, ea = "A", oa = "C", eaf = .3, beta = .05, se = .009, p = p, n = 1e5), d, "standardised")
    atomic_write_text(file.path(d, "recipe.json"), jsonlite::toJSON(c(list(trait = nm), rec), auto_unbox = TRUE, null = "null")) }
  f <- list(ancestry = "EUR", n = 1e5, kind = "continuous", independent = "yes")
  wr("Exposure One", list(usable_as_exposure = TRUE, usable_as_outcome = FALSE, facts = f, original = list(sha256 = "x"), source = list(type = "file", role = "exposure")), sprintf("rs%d", 1:6), 1e-9)
  wr("Outcome Two", list(usable_as_exposure = FALSE, usable_as_outcome = TRUE, facts = f, original = list(sha256 = "y"), source = list(type = "file", role = "outcome")), sprintf("rs%d", 11:16), .1)
  m <- tryCatch({ library_pair_input("lib:Exposure One", "lib:Outcome Two", 5e-8, rt); "" }, error = conditionMessage)
  identical(m, "Fewer than 2 instruments of \"Exposure One\" were found in \"Outcome Two\".") })
expect("Round 136 A-478: MR-RAPS keeps mr.raps with the Huber loss as the default, offers mr.raps.mle as the function of the 2020 paper, and explains both at the Tukey loss", {
  q <- param_adapters()$raps$params; f <- q$raps_function; h <- q$loss$value_hints[["tukey"]]
  identical(f$default, "mr.raps") && identical(q$loss$default, "huber") && setequal(f$values, c("mr.raps", "mr.raps.mle")) && grepl("follows the 2020 paper", f$value_labels[["mr.raps.mle"]], fixed = TRUE) &&
    grepl("often finds a wrong solution with this loss", h, fixed = TRUE) && grepl("choose mr.raps.mle with it, unless the overdispersion is large", h, fixed = TRUE) && identical(param_adapters()$raps$adapter_version, "1.2.0") })
expect("Round 136 A-485: a method that the last run left out with a reason is not offered again, and a new run clears the old error of the package", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); global.esc = (x) => String(x); ['earlierOf', 'earlierNote'].forEach((n) => G(grab(n)));
    const e = { run: 'run_1', dropped: ['cml', 'hetpen'], names: ['MR-cML', 'HetPen'] }, lo = (m) => ({ method: m, reason: 'x' });
    console.log(JSON.stringify([{ earlier: e, left_out: [lo('cml')] }, { earlier: e, left_out: [lo('cml'), lo('hetpen')] }, { earlier: e }, { earlier: { run: 'r', dropped: 'cml', names: 'MR-cML' }, left_out: lo('gsmr') }, {}, null].map(earlierNote)));)---"), error = function(e) { message(conditionMessage(e)); NULL })
  z <- if (is.character(o)) tryCatch(jsonlite::fromJSON(utils::tail(o, 1)), error = function(e) NULL) else o
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  !is.null(z) && grepl("no longer has HetPen,", z[1], fixed = TRUE) && z[2] == "" && grepl("no longer has MR-cML, HetPen,", z[3], fixed = TRUE) && grepl("no longer has MR-cML,", z[4], fixed = TRUE) && all(z[5:6] == "") &&
    !grepl("payloads[p.folder].earlier", js, fixed = TRUE) && grepl("if (S.pkg && S.pkg.ok === false) S.pkg = null;", js, fixed = TRUE) })
expect("Round 136 A-486: a setting of a method that did not run in the pair is not shown as changed, and an old script without the line keeps its old value", {
  st <- tempfile("st486"); sd <- file.path(st, "03_pairs", "P01_a", "02_scripts"); dir.create(sd, recursive = TRUE); ad <- param_adapters(); writeLines("ci_level <- 0.9", file.path(sd, "01_ivw_mre.R"))
  p <- pair_settings(st, "P01_a"); bad <- character()
  for (k in setdiff(names(p), c("ci_level", names(ad$ivw_mre$params)))) { d <- unique(lapply(Filter(function(x) k %in% names(x$params), ad), function(x) x$params[[k]]$default)); if (length(d) == 1L && !isTRUE(all.equal(p[[k]], d[[1]], check.attributes = FALSE))) bad <- c(bad, k) }
  if (length(bad)) cat("    differs:", bad, "\n")
  writeLines("cml_dp <- \"dp\"", file.path(sd, "02_cml.R")); q <- pair_settings(st, "P01_a")
  !length(bad) && p$ci_level == 0.9 && p$cml_starts == ad$cml$params$cml_starts$default && q$cml_starts == 0 && q$cml_pert_starts == 0 })
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) return ''; let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1); };
// a page of 1400, window of 800, scrolled to its end (600); the redraw leaves content of 1330. bad = the page was shorter than the scroll position needs
let y = 600, content = 1400, min = 800, bad = 0; const H = () => Math.max(content, min), look = () => { if (y + 800 > H()) bad++; };
global.window = { get scrollY() { return y; }, scrollX: 0, innerHeight: 800, scrollTo: (a, b) => { y = b; look(); } }; global.getComputedStyle = () => ({ paddingBottom: '40px' });
const main = { get lastElementChild() { return { getBoundingClientRect: () => ({ bottom: content - 40 - y }) }; } };
const r = { getBoundingClientRect: () => ({ height: H() }), querySelector: () => main, style: { set minHeight(v) { min = v === '100vh' ? 800 : parseFloat(v); look(); } } };
const body = grab('render'), steps = [/const hold = heightHold\(r\)/, /r\.style\.minHeight = hold \+ 'px'/, /r\.innerHTML = /, /uiAnchor\(r, keep\)/, /heightFree\(r, hold\)/].map((x) => body.search(x));
let out = 'missing'; try { const hold = eval('(' + grab('heightHold') + ')')(r); r.style.minHeight = hold + 'px'; content = 1330; look(); eval('(' + grab('heightFree') + ')')(r, hold); out = [y, min, bad].join(','); } catch (e) { }
const order = steps.every((v, i) => v >= 0 && (!i || v > steps[i - 1]));
// the box of a refused setting, with the real change handler
const a = src.indexOf("if (t.getAttribute && t.getAttribute('data-param')) { const k = t.getAttribute('data-param'), sch = schOf(k), val = paramVal(t), was"), b = src.indexOf("render(); }", a);
const S = { params: { nboot: 20000 }, parWas: { k: 'nboot', v: 1000 } }, schOf = () => ({ label: 'N', type: 'integer', min: 100, max: 20000 }), paramVal = (t) => Number(t.value), parOk = (p, v) => v >= p.min && v <= p.max, render = () => { };
const t = { value: '200000', defaultValue: '1000', getAttribute: (q) => q === 'data-param' ? 'nboot' : null };
eval(src.slice(a, b + 11)); const box = [t.value, S.params.nboot, /previous value was kept/.test((S.notice || {}).msg)].join(',');
const ok = { value: '5000', defaultValue: '1000', getAttribute: t.getAttribute }; (function (t) { eval(src.slice(a, b + 11)); })(ok);
console.log([out, order, box, ok.value].join('|'));)---", f)
  o <- tryCatch(strsplit(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "), "|", fixed = TRUE)[[1]], error = function(e) "")
  if (!identical(o, c("530,800,0", "true", "1000,1000,true", "5000"))) cat("    got:", o, "\n")
  expect("Round 136 A-487: a page that becomes shorter while its end is in view is moved to its new end first", identical(o[1:2], c("530,800,0", "true")))
  expect("Round 136 A-488: a refused number is put back in its box, and an accepted one stays", identical(o[3:4], c("1000,1000,true", "5000")))
}) else skip("SKIP  node is not installed: the checks of A-487 and A-488 were not run\n")
expect("Round 136 A-489: the note on a chr:pos:ref:alt column names the effect allele column of the file, or ALT when there is none", {
  f <- tempfile(fileext = ".csv"); v <- sprintf("%d:%d:A:C", 1:12, 752566 + 1:12); g <- tempfile(fileext = ".csv")
  writeLines(c("SNP,effect_allele,other_allele,eaf,beta,se,p", paste0(v, ",A,C,0.4,0.05,0.01,1e-7")), f); writeLines(c("variant,minor_AF,beta,se,pval", paste0(v, ",0.4,0.05,0.01,1e-7")), g)
  a <- import_read_head(f); b <- import_read_head(g); na <- paste(unlist(a$notes), collapse = " "); nb <- paste(unlist(b$notes), collapse = " ")
  grepl("the effect allele is the one in the column \"effect_allele\" of the file", na, fixed = TRUE) && !grepl("for ALT", na, fixed = TRUE) && identical(import_suggest(a$columns, a$rows)$ea$column, "effect_allele") &&
    grepl("the effect is taken to be for ALT, the last allele, as in Neale lab and most pipelines.", nb, fixed = TRUE) && identical(import_suggest(b$columns, b$rows)$ea$column, "ALT") })
local({
  r0 <- Sys.getenv("MRGUI_STUDIES_DIR"); rt <- tempfile("a490"); dir.create(rt); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(Sys.setenv(MRGUI_STUDIES_DIR = r0))
  mk <- function(name, unit, indep = "yes") { d <- file.path(library_dir(rt), name); dir.create(d, recursive = TRUE); writeLines(jsonlite::toJSON(list(trait = name, role = "exposure", facts = list(name = name, role = "exposure", kind = "continuous", unit = unit, unit_kind = "stated", independent = indep, clump_p = 1e-6), original = list(file = "results.csv", bytes = 1, sha256 = "x"), rows_in_file = 3, rows_kept = 3), auto_unbox = TRUE), file.path(d, "recipe.json")) }
  mk("A one", "kg"); mk("B two", "ln(mg/dL)"); mk("C clumped", "SD", "clump")
  ids <- vapply(c("lib:A one", "lib:B two"), function(i) ds_identity(i)$run_id, ""); spec <- list(x_id = ids[[2]], x_lib = "lib:B two", x_label = "B", mediators = list(list(id = ids[[1]], lib = "lib:B two", label = "M")))
  u <- .med_unit(spec, "M");   expect("Round 136 A-490: two datasets made from files of the same name keep their own units in the text of a mediation", length(unique(ids)) == 1L && grepl("M: ln(mg/dL) per unit of ln(mg/dL) of B", u, fixed = TRUE) && !grepl("kg", u, fixed = TRUE))
  h <- studio_new("Plan 493"); on.exit(tryCatch(DBI::dbDisconnect(h$con), error = function(e) NULL), add = TRUE)
  P <- list(list(ex = "lib:A one", out = "lib:B two", methods = list("ivw_mre"), ci = 0.95, params = list(ci_level = 0.95))); protocol_write(h, P, list(aim = "", kind = "basic"))
  cx <- function(pt, x = "lib:A one") list(list(p = list(ex = x, out = "lib:B two", pthr = pt, ci = 0.95, params = list(ci_level = 0.95), methods = list("ivw_mre")), methods = "ivw_mre"))
  tx <- paste(readLines(list.files(file.path(h$dir, "01_study_plan", "analysis_plan"), "md$", full.names = TRUE)[1], encoding = "UTF-8"), collapse = " ")
  same <- deviation_rows(h, cx(1)); other <- deviation_rows(h, cx(5e-6)); pr <- protocol_get(h); pr$pairs[[1]]$pthr <- 5e-8; pr$pairs[[1]]$pthr_own <- NULL; ui_state_set(h$con, "protocol", pr); old <- deviation_rows(h, cx(1)); old2 <- deviation_rows(h, cx(5e-6))
  n <- function(d) sum(grepl("^P threshold", d$item))
  expect("Round 136 A-493: a file used without a P threshold is no deviation from the plan, also with a plan of an earlier build; a changed threshold is one",
    n(same) == 0L && n(other) == 1L && n(old) == 0L && n(old2) == 1L && grepl("P threshold none (the variants of the dataset are used as they are)", tx, fixed = TRUE) && .plan_pthr(list(ex = "lib:C clumped")) == 1e-6)
  a <- list(mv = FALSE, ce = data.frame(n_ivs = 12L), p = list(ex = "lib:A one", out = "lib:B two")); b <- list(mv = TRUE, ledger = list(mv = list(final = 9L, main = 1)), p = list(ex = list("lib:A one", "lib:C clumped"), out = "lib:B two"))
  z <- .med_sets_note(list(a, b), list(x_id = ids[[1]], y_id = ids[[2]], x_lib = "lib:A one", y_lib = "lib:B two"))
  expect("Round 136 A-494: the note on the variants of the total and the direct effects is written for library datasets", length(z) == 1L && grepl("used the 12 instruments", z, fixed = TRUE) && grepl("(9 variants)", z, fixed = TRUE))
})
if (nzchar(Sys.which("node"))) local({
  f <- tempfile(fileext = ".js"); writeLines(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const k = src.indexOf("String(f.caption || f.key)"), e = src.indexOf(" + '</button>'", k); const lab = eval("(f) => " + src.slice(k, e - 1)), L = lab({ caption: 'Density of the single-variant ratio estimates (TwoSampleMR)' }), M = lab({ caption: 'Interactive leave-one-out plot of Low-density lipoprotein cholesterol in fasting serum on Loss of sight: x' });
console.log([L, /\w \u2026$/.test(M) && M.length <= 62 && 'leave-one-out plot of Low-density lipoprotein cholesterol in fasting serum'.startsWith(M.replace(' \u2026', '')), /H > 760\)[^\n]*Scroll inside the figure to see all its rows/.test(src), /the heterogeneity does not change the conclusion/.test(src)].join('|'));)---", f)
  o <- tryCatch(strsplit(paste(system2("node", c(f, shQuote(file.path(args_dir, "ui", "studio.js"))), stdout = TRUE, stderr = TRUE), collapse = " "), "|", fixed = TRUE)[[1]], error = function(e) "")
  if (length(o) != 4L || !identical(o[2:4], c("true", "true", "false"))) cat("    got:", o, "\n")
  expect("Round 136 A-491: the page does not say that agreement in direction leaves the conclusion unchanged", identical(o[4], "false"))
  expect("Round 136 A-492: a figure that scrolls says so, and the names of the figures are not cut within a word", identical(o[1:3], c("Density of the single-variant ratio estimates", "true", "true")))
}) else skip("SKIP  node is not installed: the checks of A-491 and A-492 were not run\n")
local({
  r0 <- Sys.getenv("MRGUI_STUDIES_DIR"); rt <- tempfile("a495"); dir.create(rt); Sys.setenv(MRGUI_STUDIES_DIR = rt); on.exit(Sys.setenv(MRGUI_STUDIES_DIR = r0))
  h <- studio_new("Plan 495"); on.exit(tryCatch(DBI::dbDisconnect(h$con), error = function(e) NULL), add = TRUE)
  M <- c("ivw_mre", "egger", "gsmr", "ppmr", "mrmix"); pr <- demo_input("expA", "outA")$input; r <- studio_run(h, "Trait A", "Trait B", pr, c("ivw_mre", "egger"), idx = 1, params = list(ci_level = 0.95))
  p <- list(ex = "expA", out = "outA", exName = "Trait A", outName = "Trait B", folder = r$pair_folder, methods = as.list(M), ci = 0.95, params = list(ci_level = 0.95), simulated = TRUE)
  protocol_write(h, list(list(ex = "expA", out = "outA", methods = as.list(M), ci = 0.95, params = list(ci_level = 0.95))), list(aim = "", kind = "basic")); ui_state_set(h$con, "pairs", list(p))
  why <- "The European (EUR) LD reference panel is not installed. Download it in Settings > Data and access."
  .left_out_save(h$dir, file.path(h$dir, "03_pairs", r$pair_folder), list(gsmr = why, ppmr = why))
  pay <- pair_payload(h$dir, r$pair_folder); pay$failed <- list(list(method = "mrmix", method_name = "MRMix", reason = "no convergence")); cx <- function(m = M, y = pay) list(p = utils::modifyList(p, list(methods = as.list(m))), pay = y, methods = .ran_methods(list(methods = m), y))
  d <- deviation_rows(h, list(cx())); z <- d[grepl("^methods", d$item), ]
  expect("Round 136 A-495: planned methods that could not run are one deviation with the recorded reason", nrow(z) == 1L && grepl("^methods not run for", z$item) && identical(z$done, "not run") && grepl("GSMR", z$planned) && grepl("MRMix", z$planned) && !grepl("IVW", z$planned) &&
    grepl("LD reference panel is not installed", z$reason, fixed = TRUE) && grepl("no convergence", z$reason, fixed = TRUE) && !grepl("not given", z$reason))
  s <- annot_screen(h)$devs; it <- vapply(s, function(q) q$item, ""); k <- grepl("^methods", it); pay$failed <- list(list(method = "mrmix", reason = "x")); y2 <- pair_payload(h$dir, r$pair_folder); d2 <- deviation_rows(h, list(cx(y = y2)))
  expect("Round 136 A-495: the Publish screen lists the same deviations as the report, with the same reasons", sum(k) == sum(grepl("^methods", d2$item)) && setequal(it, d2$item) && setequal(vapply(s, function(q) q$reason, ""), d2$reason) && any(grepl("not run for", it)))
  own <- deviation_rows(h, list(cx(c("ivw_mre", "gsmr", "ppmr", "mrmix")))); o <- own[grepl("^methods of", own$item), ]
  expect("Round 136 A-495: a method the analyst left out of the plan's list is still a deviation that asks for a reason", nrow(o) == 1L && identical(o$reason, "reason not given") && sum(grepl("^methods not run", own$item)) == 1L)
  tx <- deviation_text(protocol_get(h), d); expect("Round 136 A-495: the Methods give the recorded reason", grepl("methods not run for", tx, fixed = TRUE) && grepl("reason: The European (EUR) LD reference panel is not installed", tx, fixed = TRUE))
})
local({
  cx <- function(p_int) { ce <- data.frame(method = c("ivw_mre", "egger"), estimand = "causal_effect", estimate = c(.34, .04), se = c(.06, .23), ci_lower = c(.22, -.4), ci_upper = c(.46, .5), ci_level = .95, p = c(1e-7, .9), n_ivs = 56L, scale = "beta", stringsAsFactors = FALSE)
    it <- data.frame(method = "egger", estimand = "pleiotropy_intercept", estimate = .0224, se = .0165, ci_lower = -.01, ci_upper = .055, ci_level = .95, p = p_int, n_ivs = 56L, scale = "beta", stringsAsFactors = FALSE)
    list(p = list(ex = "A", out = "B", exName = "Trait A", outName = "Trait B", rev = FALSE), ce = ce, est = rbind(ce, it), kept = data.frame(id = 1:56), mean_f = 60, min_f = 31, n_weak = 0L, methods = c("ivw_mre", "egger"), settings = list(alpha = .05, ivw_model = "mre_floor"),
      pay = list(diagnostics = list(), variants = list()), overlap = list(answer = ""), ledger = list(), simulated = TRUE) }
  tx <- function(cc) { l <- list(cc); s <- fig_svg(graphical_abstract_fig(l, reviewer_checks(l), NULL)); gsub("&gt;", ">", regmatches(s, gregexpr("(?<=>)[^<>]+(?=</text>)", s, perl = TRUE))[[1]], fixed = TRUE) }
  a <- tx(cx(.18)); z <- a[grepl("other paths", a)]
  expect("Round 136 A-496: the graphical abstract says what the MR-Egger intercept tests, and never 'no concern' for it", length(z) == 1L && identical(trimws(z), "average effect of the variants through other paths: none found") && any(grepl("no concern", a)))
  led <- function(thr) list(candidates = 60L, below_threshold = 60L, instruments = 60L, threshold = thr, in_outcome = 60L, by_proxy = 0L, dropped_palindromic = 4L, dropped_mismatch = 0L, kept = 56L)
  s1 <- snp_flow(led(1), 56L)$steps; s2 <- snp_flow(led(5e-8), 56L)$steps
  expect("Round 136 A-497: the flow chart of a dataset used without a P threshold says that none was applied", any(s1$step == "P threshold (none applied)") && any(s1$reason == "the variants of the dataset are used as they are") && !any(grepl("P < 1", s1$step)) &&
    any(grepl("P < 5e-08", s2$step, fixed = TRUE)) && any(s2$reason == "not associated at the threshold") && identical(s1$n, s2$n))
})
local({
  nm <- c("IVW", "GRAPPLE", "MR-Egger (robust)", "IVW (Steiger-filtered)", "MRMix", "MR-GRIP", "BWMR", "MR-Egger (bootstrap)", "Penalised weighted median", "Simple mode (NOME)", "Weighted mode (NOME)", "Rucker", "Max. likelihood", "MBE", "MR-cML", "MR-Robust", "pIVW", "dIVW", "MR-RAPS", "ConMix", "MR-Lasso", "MR-Egger (SIMEX)", "MR-Egger", "Weighted median", "Simple median", "Weighted mode", "Simple mode", "MR-PRESSO", "Radial IVW", "Radial MR-Egger")
  e <- function(l) data.frame(label = l, estimate = .3, ci_lower = .2, ci_upper = .4, unit = "SD of Y60 per SD of X60", col = "black", ratio = FALSE, stringsAsFactors = FALSE)
  # the places of the rows are read at the end of .draw_forest, before it sets the margins back
  room <- function(d, w) { h <- .forest_mm(d, w); done <- .measure_page(w / 25.4, h / 25.4); on.exit(done()); en <- new.env(parent = environment(.draw_forest)); f <- .draw_forest
    body(f) <- as.call(append(as.list(body(f)), quote(assign("out", list(y = graphics::grconvertY(y, "user", "inches"), h = vapply(est$label, function(s) graphics::strheight(s, units = "inches"), 0)), envir = .EN)))); en$.EN <- en; environment(f) <- en; f(d)
    c(h = h, gap = min(abs(diff(en$out$y)) - (en$out$h[-1] + en$out$h[-length(en$out$h)]) / 2) * 25.4) }
  a <- vapply(c(75, 85, 114, 140, 174, 190), function(w) room(e(nm), w), c(h = 0, gap = 0))
  expect("Round 136 A-499: the forest plot of 30 methods fits on a page at every journal width, and no two names touch", a["h", 1] <= 265 && all(a["h", -1] <= 230) && all(a["gap", ] >= .4))
  expect("Round 136 A-499: a forest plot that fits on a page keeps its height", identical(vapply(c(75, 85, 174), function(w) .forest_mm(e(nm[1:6]), w), 0), c(94, 70, 70)))
})
local({
  # as in the package: the plot of 56 variants with flagged ones; the last letters of the key must lie inside the image
  set.seed(137); n <- 56L; k <- data.frame(id = paste0("rs", 9100 + seq_len(n)), bx = runif(n, .04, .1), sx = .005, sy = .01, stringsAsFactors = FALSE); k$by <- .34 * k$bx + rnorm(n, 0, .012); k$by[c(4, 17, 30)] <- k$by[c(4, 17, 30)] + c(.07, -.07, .06)
  right <- function(w, png) { h <- round(w * .85) + 38 + (if (w < 90) 12 else 0); g <- .fig_wrap_labs(suppressMessages(knigge_figures(k, "Y60 ~ X60", w)$fig5), w, h); done <- .measure_page(w / 25.4, h / 25.4, png); on.exit(done())
    wd <- function(o) { if (inherits(o, "ggplot")) o <- ggplot2::ggplotGrob(o); b <- if (inherits(o, "gtable")) vapply(o$grobs[grepl("guide-box", o$layout$name)], function(q) if (inherits(q, "gtable")) sum(grid::convertWidth(q$widths, "mm", valueOnly = TRUE)) else 0, 0) else 0
      kids <- c(if (inherits(o, "gtable")) o$grobs, if (inherits(o, "gTree")) as.list(o$children)); max(0, b, vapply(kids, wd, 0)) }
    # the panel's centre lies at most 7 mm right of the middle, so the key may be 14 mm narrower than the figure
    w - wd(g) }
  a <- c(right(75, FALSE), right(75, TRUE), right(80, TRUE), right(85, TRUE), right(114, TRUE))
  expect("Round 136 A-500: the keys of the redrawn MR plot leave 14 mm of the figure free, so none is cut at 75 mm", all(is.finite(a)) && all(a >= 14) && all(a < 75))
})
expect("Round 136 A-502: a button locked by another task is drawn paler, and the folder name of the package wraps inside its box", {
  css <- readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  any(grepl("^button[[]data-busy[]]:disabled[{]opacity:[.]55[}]", css)) && grepl("const BZ = ' disabled data-busy=\"1\"';", js, fixed = TRUE) && grepl("overflow-wrap:anywhere\">05_publication/", js, fixed = TRUE) })
expect("Round 136 A-503: the live list of a run names IVW without a model, because the model is a setting", identical(.method_label("ivw_mre"), "Inverse-variance weighted") && !any(grepl("random effects|fixed effect", vapply(names(param_adapters()), .method_label, ""))) && grepl("Egger", .method_label("egger"), fixed = TRUE))
expect("Round 136 A-504: after a new run nothing of the run before stays beside the new results, a late figure of the earlier run is ignored, and nothing crosses to a study with the same pair folder name", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); if (i < 0) throw new Error('no const ' + n); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1).replace(/^const /, 'var '); };
    G(cst('RUN_CACHES')); G(cst('SET_OLD')); ['runDrop', 'figWanted', 'setOld'].forEach((n) => G(grab(n)));
    const F = 'P01_A__to__B', H = 'P02_A__to__C', fill = () => { const s = {}; RUN_CACHES.forEach((k) => { s[k] = { [F]: { ok: 1 }, [H]: { ok: 1 } }; }); return s; };
    global.S = Object.assign(fill(), { grid: { [F]: { z: 1 } }, cmp: { folder: F }, cr: { res: { a: 1 } }, pkg: { ok: true }, inst: [1] }); runDrop(F);
    const gone = RUN_CACHES.every((k) => !S[k][F] && S[k][H]) && !S.grid[F] && S.cmp === null && S.cr.res === null && S.pkg === null && S.inst === null;
    global.S = Object.assign(fill(), { cmp: { folder: H }, pkg: { ok: false } }); S.ldsc[F] = { busy: true }; S.lhc[F] = { job: { state: 'running' } }; S.figs[F] = { busy: true, seq: 4 }; runDrop(F);
    const kept = !!S.ldsc[F] && !!S.lhc[F] && !S.figs[F] && !!S.cmp && !!S.pkg;
    global.S = { figs: { [F]: { busy: true, seq: 5 } } }; const w = [figWanted({ folder: F, seq: 4 }), figWanted({ folder: F, seq: 5 }), figWanted({ folder: H, seq: 5 })]; S.figs = {}; w.push(figWanted({ folder: F, seq: 5 }));
    global.S = { sens: [{ folder: 'a', old: true }, { folder: 'b' }] }; const so = [setOld('a'), setOld('b'), setOld('c')];
    console.log(JSON.stringify([gone, kept].concat(w, so)));)---"), error = function(e) conditionMessage(e))
  z <- tryCatch(unlist(jsonlite::fromJSON(utils::tail(o, 1))), error = function(e) NULL); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  n <- function(p, x) { g <- gregexpr(p, x, fixed = TRUE)[[1]]; sum(g > 0) }
  is.logical(z) && identical(as.vector(z), c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)) && n("if (m.ok && !m.reused) { runDrop(m.folder);", js) == 1L && n("if (!figWanted(m)) { render(); break; }", js) == 1L &&
    n("S.figs = {}; S.scrOpt = {}; S.scrCtx = {}; S.selKeep = {}; S.pw = null; S.cmp = null;", js) == 2L && n("rec = rec, sens = sens_marked(h), outliers = outliers_marked(h)", ap) == 3L && n("ev(\"pair_figs\", ok = FALSE, folder = a$folder, seq = a$seq %||% 0", ap) == 1L && n("ev(\"pair_figs\", ok = TRUE, folder = a$folder, seq = a$seq %||% 0", ap) == 1L })
expect("Round 136 A-504: opening another study in the window leaves no figures, comparison or power inputs of the one before, with the same pair folder name", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); const cst = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, i + src.slice(i).search(/;\r?\n/) + 1).replace(/^const /, 'var '); }; const arr = (n) => { const i = src.indexOf('const ' + n + ' = '); return src.slice(i, src.indexOf('];', i) + 2).replace(/^const /, 'var '); };
    global.S = { lives: {} }; global.prevOk = () => false; global.kindMethods = () => []; global.defMethods = () => []; global.DET_IDS = []; global.render = () => 0; global.liveTick = () => 0; global.send = () => 0; global.scrNorm = (x) => x;
    G(cst('PARAM_DEFAULTS') + cst('EXPORT_DEF') + arr('STUDY_KEYS') + arr('PAIR_CACHES')); ['prepReset', 'studySnap', 'studyLoad', 'studyBusy', 'studyPark', 'inStudy', 'geneMap', 'pairsByFolder', 'setsTake', 'selSig', 'applyStudy'].forEach((n) => G(grab(n)));
    const st = (n) => ({ name: n, dir: '/' + n, pairs: [{ ex: 'a', out: 'b', exName: 'A', outName: 'B', folder: 'P01' }], payloads: { P01: {} } }), has = () => [!!(S.figs && S.figs.P01), !!S.cmp, !!S.pw];
    applyStudy(st('one')); S.figs = { P01: { ok: true } }; S.cmp = { folder: 'P01' }; S.pw = { effect: '1.2' }; applyStudy(st('one')); const same = has(); applyStudy(st('two')); console.log(JSON.stringify(same.concat(has())));)---"), error = function(e) conditionMessage(e))
  z <- tryCatch(unlist(jsonlite::fromJSON(utils::tail(o, 1))), error = function(e) NULL); if (!is.logical(z)) cat(utils::head(o, 6), sep = "\n")
  identical(as.vector(z), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)) })
expect("Round 136 A-505: the card of a customised run writes the minimum F with a capital F", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  o <- tryCatch(r118_node(r"---(const i = src.indexOf('function cmpBanner('), b = src.slice(i, i + 2500), m = b.match(/esc\((df\[k\]\.label[^\n]*?)\) \+ ' '/); const df = { k: { label: 'Minimum instrument strength (F)' } }, k = 'k'; console.log(eval(m[1]));)---"), error = function(e) "")
  identical(utils::tail(o, 1), "minimum instrument strength (F)") })
expect("Round 136 A-506: no text on Review instruments looks for the Comparison table below the box, where it is not", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n")
  !grepl("Comparison table below", js, fixed = TRUE) && grepl("its row will be added to the Comparison table.", js, fixed = TRUE) && grepl("Its row is in the Comparison table, beside the primary analysis.", js, fixed = TRUE) })
expect("Round 136 A-507: the deviations listed on Publish are those of the report, with the changed settings, and the reason typed there reaches the report", {
  h <- studio_new("a507"); on.exit(DBI::dbDisconnect(h$con), add = TRUE); a <- pair_input("expA", "outA"); m <- c("ivw_mre", "egger", "wm")
  protocol_write(h, list(list(ex = "expA", out = "outA", methods = as.list(m), pthr = 5e-8, params = list(ci_level = 0.95, min_f = 0, ivw_model = "mre_floor"))))
  r <- studio_run(h, a$exposure_label, a$outcome_label, a$input, m, idx = 1L, params = list(ci_level = 0.9, min_f = 30, ivw_model = "fixed"))
  q <- list(ex = "expA", out = "outA", exName = a$exposure_label, outName = a$outcome_label, folder = r$pair_folder, methods = as.list(m), ci = 0.9, pthr = 5e-8, simulated = TRUE, ledger = a$ledger); ui_state_set(h$con, "pairs", list(q))
  dvr <- function() { d <- deviation_rows(h, list(pair_context(h, q))); d[order(d$item), ] }; scr <- function() { d <- do.call(rbind, lapply(annot_screen(h)$devs, as.data.frame)); d[order(d$item), ] }
  x <- dvr(); y <- scr(); k <- grep("minimum instrument strength|Minimum instrument strength", x$item); annot_set(h, "devs", x$item[k], "weak instruments were left out")
  nrow(x) == 3L && identical(x$item, y$item) && identical(x$planned, y$planned) && identical(x$done, y$done) && all(c("Fixed effect", "30", "0.9") %in% y$done) && length(k) == 1L && dvr()$reason[k] == "weak instruments were left out" && scr()$reason[k] == "weak instruments were left out" })
expect("Round 136 A-508: the width named under Figure size is the width the figures are drawn at, also with a journal preset that has its own", {
  o <- tryCatch(r118_node(r"---(const G = (x) => (0, eval)(x); G(grab('widthMm')); global.SZ = [['Single column', '89 mm'], ['Double column', '183 mm']]; global.PUB = { 'Cell Press': ['85 mm', '174 mm'] };
    const line = src.slice(src.indexOf('  const sizeSel = '), src.indexOf('\n', src.indexOf('  const sizeSel = '))), pre = (src.match(/\n  const jw = [^\n]*find\(\(p\) => p\.name === S\.journal && p\.width_mm\);/) || [''])[0], si = 0, cur = SZ[0];
    const f = (st) => { global.S = st; return eval('(function () { ' + pre + '\n' + line + '\n return [String(sizeSel), widthMm()]; })()'); }, P = [{ name: 'Mine', width_mm: 75 }, { name: 'Free' }];
    console.log(JSON.stringify([f({ journal: 'Mine', jpre: P, pub: 'Cell Press', size: 'Single column' }), f({ journal: 'Free', jpre: P, pub: 'Cell Press', size: 'Single column' }), f({ jpre: P, size: 'Single column' })]));)---"), error = function(e) conditionMessage(e))
  z <- tryCatch(jsonlite::fromJSON(utils::tail(o, 1), simplifyVector = FALSE), error = function(e) NULL)
  length(z) == 3L && identical(vapply(z, function(q) as.numeric(q[[2]]), 0), c(75, 85, 89)) && all(vapply(z, function(q) grepl(paste0(q[[2]], " mm"), q[[1]], fixed = TRUE), NA)) && !grepl("85 mm", z[[1]][[1]], fixed = TRUE) })
if (nzchar(Sys.which("python3"))) expect("Round 136 A-509: the comparison of the fixed study fails the build when a system is missing or any number differs by more than 1e-5, also for the methods with LD", {
  cs <- file.path(args_dir, "..", "ci", "compare_fixed_study.py"); wf <- readLines(file.path(args_dir, "..", "..", ".github", "workflows", "prototype.yml"), warn = FALSE); j <- grep("compare_fixed_study.py reports", wf, fixed = TRUE)
  d <- data.frame(set = "pair", method = "ivw_mre", item = "causal_effect x 1", column = c("estimate", "se", "p"), value = c(0.25, 0.05, 3e-9), se = 0.05); r <- tempfile("rep"); sy <- c("macos-arm64", "macos-x64", "windows-x64"); l <- data.frame(set = "linked", method = "gsmr", random = "FALSE", item = "causal_effect x 1", column = "estimate", value = 0.28, se = 0.03)
  put <- function(s, z) { dir.create(file.path(r, paste0("report-", s)), recursive = TRUE, showWarnings = FALSE); utils::write.csv(z, file.path(r, paste0("report-", s), "fixed_study.csv"), row.names = FALSE); utils::write.csv(l, file.path(r, paste0("report-", s), "fixed_study_ld.csv"), row.names = FALSE) }
  run <- function() suppressWarnings(system2("python3", c("-I", shQuote(cs), shQuote(r), "3"), stdout = FALSE, stderr = FALSE)); for (s in sy) put(s, d); a <- run()
  z <- d; z$value[3] <- 3.0003e-9; put(sy[3], z); b <- run(); z <- d; z$value[1] <- 0.25 + 0.05 * 1e-7; put(sy[3], z); e <- run(); l$value <- 0.281; put(sy[3], d); g <- run(); l$value <- 0.28; put(sy[3], d); ok <- run(); unlink(file.path(r, "report-macos-x64", "fixed_study_ld.csv")); n <- run(); unlink(file.path(r, "report-windows-x64"), recursive = TRUE); m <- run(); unlink(r, recursive = TRUE)
  identical(c(a, b, e, g, ok, n, m), c(0L, 1L, 0L, 1L, 0L, 1L, 1L)) && length(j) == 1L && !any(grepl("continue-on-error", wf[(j - 3):j], fixed = TRUE)) && grepl("reports 3", wf[j], fixed = TRUE) })
expect("Round 136 A-510: a study that is open in another running window of MR Studio is found, its own window and closed windows do not count, and the window says so", {
  a <- tempfile("st_a"); b <- tempfile("st_b"); dir.create(a); dir.create(b); unlink(.open_dir(), recursive = TRUE); live <- function(p, ...) p %in% c(Sys.getpid(), 91001L)
  none <- open_study_elsewhere(a, live); open_study_mark(a); own <- open_study_elsewhere(a, live); open_study_mark(a, 91001L); other <- open_study_elsewhere(a, live); second <- open_study_elsewhere(b, live)
  open_study_drop(91001L); closed <- open_study_elsewhere(a, live); open_study_mark(a, 91002L); dead <- open_study_elsewhere(a, live); gone <- !file.exists(file.path(.open_dir(), "91002.txt")); open_study_drop(); left <- length(list.files(.open_dir()))
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE), collapse = "\n"); ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n")
  identical(c(none, own, other, second, closed, dead, gone), c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE)) && left == 0L && grepl("case 'other_window': S.notice = { kind: 'err', msg: 'The study \"' + m.name", js, fixed = TRUE) &&
    grepl("if (open_study_elsewhere(h$dir)) ev(\"other_window\", name = a$name); open_study_mark(h$dir)", ap, fixed = TRUE) && grepl("tryCatch(open_study_drop(), error", ap, fixed = TRUE) })
expect("Round 136 A-511: the card for the instrument screen closes only what it opens, so the cards after it stay in the left column of Review instruments", {
  o <- r118_node(r"---(eval(grab('screenCard') + grab('scrKey'));
    global.S = { scr: {}, screens: {}, scrOpt: {}, scrGet: {}, lives: {}, ogw: { token: { set: true } } }; let out = '';
    for (let n = 0; n < 60; n++) { try { out = screenCard({ folder: 'P01', ex: 'lib:a', out: 'lib:b', exName: 'A', outName: 'B' }, ['rs1', 'rs2']); break; } catch (e) { const m = String(e.message).match(/^(\w+) is not defined/); if (!m) { console.log('ERR ' + e.message); break; }
      global[m[1]] = /^[A-Z_]+$/.test(m[1]) ? [] : m[1] === 'scrOpt' ? () => ({ catalogues: [], sources: [], proxies: { on: true }, query: 'instruments', p: 1e-5, p_mode: '1e-5', build: '37' }) : () => ''; } }
    const c = (t) => (out.match(new RegExp('<' + t + '[ >]', 'g')) || []).length + ' ' + (out.match(new RegExp('</' + t + '>', 'g')) || []).length;
    console.log(out.startsWith('<details') ? 'card' : 'other ' + out.slice(0, 60)); console.log(c('div')); console.log(c('details'));)---")
  if (is.null(o)) TRUE else { if (!identical(o[1], "card")) cat("   ", utils::head(o, 4), sep = "\n   "); n <- as.integer(strsplit(o[2], " ")[[1]]); identical(o[1], "card") && n[1] == n[2] && n[1] >= 8L && identical(o[3], "1 1") } })
expect("Round 136 A-512: a sensitivity analysis and the list of deviations name the IVW with the model that was run, not always multiplicative random effects", {
  e <- function(nm) list(method = "ivw_mre", method_name = nm, estimand = "causal_effect", estimate = 0.35, se = 0.02, ci_lower = 0.31, ci_upper = 0.39, p = 1e-9, n_ivs_used = 33, ci_level = 0.9)
  cx <- function(nm) list(p = list(exName = "A", outName = "B"), sens_all = list(list(label_text = "Without 1 variant", folder = "P02", remove = list("rs1"), pay = list(estimates = list(e(nm)), diagnostics = list()))))
  st <- lapply(c("IVW (fixed effect)", "IVW (multiplicative random effects)"), function(n) sens_table(list(cx(n)))$method)
  b <- paste(deparse(body(deviation_rows), width.cutoff = 500L), collapse = "\n")
  identical(unlist(st), c("IVW (fixed effect)", "IVW (multiplicative random effects)")) && identical(.plan_mname("ivw_mre", list(ivw_model = "fixed")), "IVW (fixed effect)") && identical(.plan_mname("egger"), METHOD_NAMES[["egger"]]) &&
    grepl("mn(ms, p0$params)", b, fixed = TRUE) && grepl("mn(ad, cx$settings[\"ivw_model\"])", b, fixed = TRUE) })
local({
  r <- function(ex, out, me, pm, n = 0L) list(exposure = ex, outcome = out, mreve = list(), mreve_checked = me, pubmed = if (n) lapply(seq_len(n), function(i) list(pmid = paste0("11", i), year = "2024", journal = "J", first_author = "Lee A", n_authors = 1L, title = if (i == 1L) "Does BMI cause CHD?" else "BMI and CHD", link = "l")) else list(), pubmed_count = n, pubmed_term = "q", pubmed_checked = pm)
  f <- list(pairs = list(r("BMI", "CHD", "2027-01-02", "2027-01-02", 2L), r("BMI", "T2D", "2027-01-02", ""), r("LDL", "CHD", "", "2027-01-02"), r("LDL", "T2D", "", "")), more = 3L, skipped = list("File one (simulated)"))
  real <- prior_study; assign("prior_study", function(...) f, envir = globalenv()); on.exit(assign("prior_study", real, envir = globalenv())); L <- prior_package(tempdir(), list())$lines; has <- function(x) any(grepl(x, L, fixed = TRUE))
  expect("Round 136 A-513: the report says that earlier studies were searched by the exact trait names, that other names are missed and that it is not a complete search, and names what was not checked",
    grepl("exact trait names", L[1], fixed = TRUE) && grepl("not a complete search of the literature", L[1], fixed = TRUE) && grepl("only mention the method", L[1], fixed = TRUE) && !grepl("MR studies naming", L[1], fixed = TRUE) && has("2 papers found") &&
      has("BMI and T2D, PubMed: not checked.") && has("LDL and CHD, EpiGraphDB MR-EvE: not checked.") && has("Not checked in either source: LDL and T2D.") && has("3 more pairs of the study were not checked.") && has("Datasets not checked: File one (simulated).") &&
      has("Does BMI cause CHD? J. PMID 111.") && has("BMI and CHD. J. PMID 112."))
})
expect("Round 136 A-513: the card Earlier studies explains the exact-name search and its limit, and does not call every paper an MR study", {
  o <- r118_node(r"---(eval(grab('priorPage') + grab('priorTabCss') + grab('priorWarn') + grab('priorBlock')); global.PRIOR_PG = 10; global.H2 = (x) => x; global.priorAuto = () => {}; const a = { ex: ['a'], out: ['b'], med: [] }; global.priorArgs = () => a;
    const e = (x) => String(x == null ? '' : x); global.esc = e; const P = (pm) => ({ key: JSON.stringify(a), res: { pairs: [{ key: 'k', exposure: 'BMI', outcome: 'CHD', mreve: [], mreve_checked: 'd', pubmed: pm, pubmed_checked: 'd', pubmed_count: pm.length, pubmed_term: 'q' }] } });
    global.S = { prior: P([]) }; const A = priorBlock(); S.prior = P([{ first_author: 'Lee A', n_authors: 1, year: '2024', title: 'Does BMI cause CHD?', journal: 'J', pmid: '1', link: 'l' }]); const B = priorBlock();
    console.log(/exact trait names/.test(A) && /not a complete search/.test(A) && /only mention the method/.test(A)); console.log(/Papers that use other names are not found/.test(A)); console.log(!/MR stud(y|ies) (on PubMed|naming)/.test(A + B)); console.log(/CHD\? J\. /.test(B));)---")
  if (is.null(o)) TRUE else { if (!identical(o, rep("true", 4))) cat("   ", utils::head(o, 6), sep = "\n   "); identical(o, rep("true", 4)) } })
expect("Round 136 A-514: the time of a finished run ends with the run, however late the Run screen is opened", {
  o <- r118_node(r"---(eval(grab('hms') + grab('etaParts') + grab('runFinish')); ['liveEnd', 'send', 'render', 'dsAsk', 'dsRedo'].forEach((f) => { global[f] = () => {}; }); let now = 1000000; Date.now = () => now;
    global.S = { kind: 'uni', dsLate: null, run: { state: 'running', tStart: now, results: [], failed: 0 } }; now += 629000; runFinish(); now += 445000; console.log(etaParts()[1]);)---")
  if (is.null(o)) TRUE else { if (!identical(o, "The run took 10:29.")) cat("   ", o, "\n"); identical(o, "The run took 10:29.") } })
local({
  h <- studio_new("a515"); on.exit(DBI::dbDisconnect(h$con)); ev <- list(); go <- function(m) { ev <<- list(); BG_ACTIONS$run_pair(h, list(i = 0, ex = "expA", out = "outB", methods = as.list(m), params = list(ci_level = 0.95)), function(t, ...) ev[[length(ev) + 1L]] <<- c(list(t = t), list(...))); Filter(function(x) x$t == "pair_done", ev)[[1]] }
  a <- go(c("ivw_mre", "egger")); pd <- basename(a$folder); fd <- file.path(h$dir, "03_pairs", pd, "05_figures"); kept <- data.frame(variant_id = c("a", "b"), bx = 1:2); fig <- function(v) { cx <- list(p = list(folder = pd, exName = "A", outName = "B"), kept = transform(kept, by = v), ce = data.frame(method = "ivw_mre", b = v), settings = list(ivw_model = "mre")); write_figures_script(h, cx, 1L, 85, list(), character()) }
  fig(1); b <- go(c("ivw_mre", "wm")); k1 <- attr(fig(2), "kept"); d <- go(c("ivw_mre", "egger"))
  expect("Round 136 A-515: a package between two runs writes the figure files again, and the next run does not call them changed outside MR Studio", isTRUE(b$ok) && isTRUE(d$ok) && is.null(k1) && identical(b$user_note, "") && identical(d$user_note, ""))
  cat("# mine\n", file = file.path(fd, "make_figures.R"), append = TRUE); k2 <- attr(fig(3), "kept"); f <- if (is.null(k2)) "" else file.path(h$dir, k2, pd, "05_figures", "make_figures.R")
  expect("Round 136 A-515: a figures script the user changed is copied to archive/ before the package writes it again", file.exists(f) && any(readLines(f, warn = FALSE) == "# mine") && !any(readLines(file.path(fd, "make_figures.R"), warn = FALSE) == "# mine"))
  cat("x\n", file = file.path(fd, "figure_data.csv"), append = TRUE); cat("# my note\n", file = file.path(h$dir, "03_pairs", pd, "02_scripts", "01_ivw_mre.R"), append = TRUE); e <- go(c("ivw_mre", "wm"))
  expect("Round 136 A-515: the note of the run names the script the user changed, and speaks of the figure files apart from it", grepl("Changed outside MR Studio: 02_scripts/01_ivw_mre.R. Your version is kept in archive/", e$user_note, fixed = TRUE) && grepl("The figure files of the pair (05_figures) differed from those of the last run", e$user_note, fixed = TRUE))
})
expect("Round 136 A-516: a method left out with a full sentence as its reason is written with a colon", { s <- paste(deparse(BG_ACTIONS$run_pair, width.cutoff = 500L), collapse = " "); grepl("left out: ", s, fixed = TRUE) })
expect("Round 136 A-517: Publish promises no check of the journal's guidelines, says that the column choice sets the width of the figures and not the layout of the text, and shows the resolution that was really used", {
  o <- r118_node(r"---(eval(grab('vExport')); eval(src.slice(src.indexOf('const SZ = '), src.indexOf('const PUB_SRC')).replace('const SZ', 'global.SZ').replace('const PUB ', 'global.PUB '));
    const mk = (d, t) => ({ pairs: [], payloads: {}, xsel: [], jpre: [], size: 'Double column', pub: null, lives: {}, pkg: { ok: true, files: [], notes: [], folder: 'p', dpi: d, tiff: t, fonts: true } });
    const run = (s) => { global.S = s; for (let n = 0; n < 80; n++) { try { return vExport(); } catch (e) { const m = String(e.message).match(/^(\w+) is not defined/); if (!m) return 'ERR ' + e.message; global[m[1]] = /^[A-Z_]+$/.test(m[1]) ? [] : m[1] === 'esc' ? (x) => String(x == null ? '' : x) : m[1] === 'badPairs' ? () => [] : (...q) => q.filter((y) => typeof y === 'string').join(' '); } } return 'ERR loop'; };
    const A = run(mk(600, true)), B = run(mk(300, false)); if (/^ERR/.test(A)) console.log(A);
    console.log(!/app checks your journal/.test(A) && /does not check the guidelines of your journal/.test(A)); console.log(/does not change the layout of the text/.test(A) && /always written in one column/.test(A)); console.log(!/Automatic figure checks/.test(A)); console.log(/600 dpi PNG and TIFF, vector PDF and SVG/.test(A) && /300 dpi PNG, vector PDF and SVG/.test(B));)---")
  if (is.null(o)) TRUE else { if (!identical(o, rep("true", 4))) cat("   ", utils::head(o, 6), sep = "\n   "); identical(o, rep("true", 4)) } })
expect("Round 136 A-517: the engine tells the screen and the figures script the resolution of the build", { f <- paste(deparse(write_figures_script, width.cutoff = 500L), collapse = " "); b <- paste(deparse(build_package, width.cutoff = 500L), collapse = " ")
  !grepl("PNG at 300 dpi", f, fixed = TRUE) && grepl("PNG at %d dpi", f, fixed = TRUE) && grepl("dpi = as.integer(FIG_OPTS$dpi %||% 300L)", b, fixed = TRUE) })
expect("Round 136 A-518: the study list keeps the names of the analysed pairs when other datasets are chosen later, and says how many pairs were only set up", {
  d <- tempfile("a518"); dir.create(file.path(d, ".engine"), recursive = TRUE); con <- DBI::dbConnect(RSQLite::SQLite(), file.path(d, ".engine", "project.sqlite"))
  DBI::dbExecute(con, "CREATE TABLE ui_state (key TEXT PRIMARY KEY, value_json TEXT NOT NULL, updated_at TEXT NOT NULL)")
  mk <- function(o, f = NULL) list(ex = "lib:X one", out = paste0("lib:", o), rev = FALSE, exName = "X one", outName = o, folder = f)
  ui_state_set(con, "pairs", list(mk("Y one", "P01_X__to__Y"))); ui_state_set(con, "design", list(mk("Y two"))); a <- study_facts(d)
  Sys.sleep(1.1); ui_state_set(con, "design", list(mk("Y one"))); b <- study_facts(d)
  Sys.sleep(1.1); ui_state_set(con, "pairs", list()); ui_state_set(con, "design", list(mk("Y two"))); z <- study_facts(d); DBI::dbDisconnect(con); unlink(d, recursive = TRUE)
  identical(unlist(a$outcomes), c("Y one", "Y two")) && identical(as.integer(a$planned), 2L) && identical(unlist(b$outcomes), "Y one") && identical(as.integer(b$planned), 1L) && identical(unlist(z$outcomes), "Y two") })
expect("Round 136 A-518, A-519: the row names pairs that were only set up, and the button of a pair without results is off and says why", {
  s <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  o <- r118_node(r"---(eval(src.match(/const pairsTxt = [^\n]*/)[0].replace('const ', 'global.'));
    console.log(pairsTxt({ pairs: 1, planned: 2, sens: 0 }) === '1 pair analysed, 1 more set up, not run yet'); console.log(pairsTxt({ pairs: 2, planned: 2, sens: 1 }) === '2 pairs \u00b7 1 sensitivity set'); console.log(pairsTxt({ pairs: 0, planned: 1 }) === '1 pair set up, not run yet');)---")
  n <- lengths(regmatches(s, gregexpr("' (not run yet)') + '</button>'", s, fixed = TRUE)))
  m <- lengths(regmatches(s, gregexpr("has no results yet. Run the analysis from the Methods step.", s, fixed = TRUE)))
  (is.null(o) || identical(o, rep("true", 3))) && identical(as.integer(n), 2L) && identical(as.integer(m), 2L) })
local({
  ce <- function(m, b, s, p = .01) data.frame(method = m, estimand = "causal_effect", scale = "beta", estimate = b, se = s, ci_lower = b - 1.96 * s, ci_upper = b + 1.96 * s, ci_level = .95, p = p, p_resolution = NA_real_, n_ivs = 30L, stringsAsFactors = FALSE)
  dg <- function(m, n, v = NULL, p = NULL, df = NULL, note = NULL) list(method = m, name = n, value = v, df = df, p = p, note = note)
  sd <- tempfile("s520"); mk <- function(r, b, lo, hi, n) { d <- file.path(sd, "archive", r, "P01_A", "04_tables"); dir.create(d, recursive = TRUE); utils::write.csv(data.frame(estimand = "causal_effect", scale = "beta", estimate = b, se = .05, ci_lower = lo, ci_upper = hi, ci_level = .95, p = .01, n_ivs_used = n), file.path(d, "ivw_mre_estimates.csv"), row.names = FALSE) }
  mk("run_1", .2, .1, .3, 20L); mk("run_2", .3, .202, .398, 30L); cx <- list(ce = ce("ivw_mre", .3, .05), p = list(exName = "A", outName = "Y", folder = "P01_A"), settings = list(ivw_model = "fixed"))
  h <- tryCatch(pair_run_history(sd, "P01_A"), error = function(e) NULL); tx <- tryCatch(run_history_text(cx, h), error = function(e) "")
  expect("Round 136 A-520: a pair that was run again after its results were known says so in the Methods, with the earlier results that differ and a place for the reason", nrow(h) == 2L && grepl("was run 3 times, so results of earlier runs were known", tx, fixed = TRUE) && grepl("beta = 0.200", tx, fixed = TRUE) && grepl("20 instruments", tx, fixed = TRUE) && !grepl("beta = 0.300", tx, fixed = TRUE) && grepl("[Authors: state what was changed", tx, fixed = TRUE))
  expect("Round 136 A-520: a pair that was run once has no such sentence, and equal runs are called equal", is.null(tryCatch(run_history_text(cx, pair_run_history(tempfile(), "P01_A")), error = function(e) "x")) && grepl("were the same in every run", tryCatch(run_history_text(cx, h[2, ]), error = function(e) ""), fixed = TRUE))
  mn <- method_notes(list(conmix = list(list(estimand = "causal_effect", estimate = .2, se = NA, ci_lower = .13, ci_upper = .67)), cml = list(list(estimand = "causal_effect", estimate = .3, se = .1, ci_lower = .1, ci_upper = .5)), presso = list(list(estimand = "causal_effect", estimate = .3, se = .1, ci_lower = .1, ci_upper = .5))),
    list(conmix = list(dg("conmix", "conmix_ci_ranges", 2, note = "0.132094 to 0.293343; 0.562905 to 0.669861")), cml = list(dg("cml", "cml_gof1", p = 3e-21), dg("cml", "cml_gof2", p = 6e-17)), presso = list(dg("presso", "presso_outliers", 12), dg("presso", "presso_precision", .056, note = "the outlier test is unstable"))))
  mt <- paste(vapply(mn, `[[`, "", "text"), collapse = " | ")
  expect("Round 136 A-521: a contamination-mixture interval of two ranges is given as two ranges, rounded and not cut", grepl("2 separate ranges (0.132 to 0.293; 0.563 to 0.670", mt, fixed = TRUE))
  expect("Round 136 A-523: MR-cML says when its own goodness-of-fit tests reject it", grepl("goodness-of-fit tests reject its model", mt, fixed = TRUE))
  expect("Round 136 A-536: MR-PRESSO explains why it flags variants although its smallest P value is above the threshold", grepl("still flags every variant that lies further out than all simulated datasets", mt, fixed = TRUE))
  q <- dg("ivw_mre", "cochran_q", 261, 1e-30, 29); fx <- tryCatch(.fixed_het_txt(cx, q, "beta"), error = function(e) ""); cx2 <- cx; cx2$settings$ivw_model <- "mre_floor"
  expect("Round 136 A-522: a fixed-effect result with clear heterogeneity stands beside the random-effects interval, and I2 is given", grepl("3.0 times as large: beta = 0.300 (SE 0.150;", fx, fixed = TRUE) && identical(tryCatch(.fixed_het_txt(cx2, q, "beta"), error = function(e) "x"), "") && grepl("= 89%", tryCatch(.i2_txt(q), error = function(e) ""), fixed = TRUE))
  pay <- list(diagnostics = list(dg("clr", "clr_interval", 1, note = "0.33 to 0.40"), dg("clr", "clr_ar_interval", 0, note = "no value is compatible with the data"), dg("clr", "clr_k_interval", 1, note = "0.33 to 0.41; more"), dg("mrclust", "mrclust_n_clusters", 2), dg("mrclust", "mrclust_null", 3), dg("mrclust", "mrclust_unassigned", 4), dg("mrclust", "mrclust_cluster_1", -.58, df = 4), dg("mrclust", "mrclust_cluster_2", .68, df = 14), dg("presso", "presso_distortion", -3.267, .754)))
  tt <- tryCatch(.test_results_txt(pay), error = function(e) ""); if (nzchar(Sys.getenv("DBG"))) print(tt)
  expect("Round 136 A-523: the results of CLR, MR-Clust and the distortion test are in the text, an empty Anderson-Rubin interval with its meaning", all(vapply(c("conditional likelihood ratio 0.33 to 0.40; Kleibergen 0.33 to 0.41; the Anderson-Rubin interval is empty", "found 2 clusters", "-0.580 (4 variants), 0.680 (14 variants)", "3 variants were in the group without an effect and 4 were not assigned", "by -3.3% (P = 0.754)"), grepl, TRUE, x = tt, fixed = TRUE)) && identical(tryCatch(.test_results_txt(list()), error = function(e) "x"), ""))
  ar <- tryCatch(.agree_range(rbind(ce("ivw_mre", .3, .05), ce("egger", .03, .2), ce("wm", .4, .05)), FALSE), error = function(e) "")
  expect("Round 136 A-524: agreement in direction comes with the range of the estimates and the intervals that include no effect", identical(ar, "; the estimates range from 0.030 to 0.400, and 1 of the 3 confidence intervals includes no effect"))
  ex <- data.frame(estimand = "pleiotropy_intercept", method = "egger_boot", estimate = .0227, p = .0014); eo <- tryCatch(.egger_other(list(est = ex, pay = list(diagnostics = list(dg("rucker", "q_diff", 16, 5e-5), dg("rucker", "rucker_model", note = "D"))))), error = function(e) "")
  expect("Round 136 A-525: a clear bootstrap intercept or Rucker's choice is named beside an unclear MR-Egger intercept, which is never called proof of no pleiotropy", grepl("the evidence is mixed: the intercept of the bootstrap MR-Egger was 0.0227 (P = 0.001) and Rucker's model selection preferred", eo, fixed = TRUE) && identical(tryCatch(.egger_other(list(est = ex[0, ], pay = list())), error = function(e) ""), ", which does not rule it out"))
  ps <- "Statistical power was calculated as by Brion et al. (mRnd; continuous, two-stage least squares) for a causal effect of 0.1 SD of the outcome per SD of the exposure, observational estimate 1.5 (variances of both traits 1, as for standardised traits) at alpha 0.05"; pc <- tryCatch(.power_cited(ps), error = function(e) "")
  expect("Round 136 A-527: the power calculation cites its paper, which is in the reference list", grepl("Brion et al. [Brion 2013] (", pc, fixed = TRUE) && identical(tryCatch(.power_refs(pc), error = function(e) NULL), "brion2013") && identical(REFS$brion2013$pmid, "24159078") && identical(unname(cite_labels("brion2013")), "Brion 2013") && identical(unname(cite_labels("burgess2014")), "Burgess 2014"))
  expect("Round 136 A-527: an observational estimate above 1 with variances of 1 is refused, and a saved text with one is marked", grepl("OUTDATED: an observational estimate outside -1 to 1", .power_saved(list(text = ps))$text, fixed = TRUE) && identical(.power_saved(list(text = sub("1.5", "0.5", ps, fixed = TRUE)))$text, sub("1.5", "0.5", ps, fixed = TRUE)) && any(grepl("The observational estimate must be in SD", deparse(pair_power, width.cutoff = 500L), fixed = TRUE)))
  tf <- tempfile(fileext = ".docx"); docx_write(tf, list(list(type = "table", data = data.frame(Pair = 1, Exposure = "Body mass index", Outcome = "Coronary heart disease", Method = "Penalised weighted median", `Estimate (BETA or log OR)` = "0.344", `Lower CI` = "0.313", `Upper CI` = "0.375", `P value` = "1.88e-74", Instruments = "56", check.names = FALSE)))); xd <- tempfile(); utils::unzip(tf, "word/document.xml", exdir = xd); x <- paste(readLines(file.path(xd, "word", "document.xml"), warn = FALSE), collapse = "")
  gw <- as.numeric(sub(".*w:w=\"([0-9]+)\".*", "\\1", regmatches(x, gregexpr("<w:gridCol w:w=\"[0-9]+\"", x))[[1]]))
  expect("Round 136 A-532: in the Word table a P value fits on one line, the widths fill the page and the heading row is repeated on every page", length(gw) == 9L && gw[8] >= 900 && abs(sum(gw) - 9298) < 10 && grepl("<w:tblHeader/>", x, fixed = TRUE) && all(tryCatch(.docx_widths(data.frame(a = strrep("x", 90), b = "1"), c(24, 4)), error = function(e) -1) > 0))
  src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 136 A-526, A-530, A-531: SIMEX is not said to have been added, the flow chart names item 10a, and diagrams keep their own width up to the page", !grepl("SIMEX correction was added because", src, fixed = TRUE) && !grepl("(STROBE-MR item 9)", src, fixed = TRUE) && !grepl("height_mm = min(wmm, 160) * m[[", src, fixed = TRUE) && grepl("w <- min(x$w %||% wmm, 160)", src, fixed = TRUE))
  mb <- tryCatch(.mode_band_txt(cx2 <- list(ce = ce("mode", .2, .05), p = cx$p), data.frame(estimator = "Weighted mode ", phi = c(.25, .5, 1), estimate = c(.135, .129, .214), p = c(.34, .28, .003))), error = function(e) "")
  expect("Round 136 A-534: the mode estimate is given at each bandwidth, with a warning when only some support it", grepl("0.135 (P = 0.340) at 0.25, 0.129 (P = 0.280) at 0.50, 0.214 (P = 0.003) at 1.00", mb, fixed = TRUE) && grepl("at some bandwidths only", mb, fixed = TRUE))
})
local({   # A-528, A-529, A-535: population, sample size and unit of imported files
  root <- tempfile("s528"); dir.create(root); os <- Sys.getenv("MRGUI_STUDIES_DIR", NA); Sys.setenv(MRGUI_STUDIES_DIR = root); on.exit(if (is.na(os)) Sys.unsetenv("MRGUI_STUDIES_DIR") else Sys.setenv(MRGUI_STUDIES_DIR = os), add = TRUE)
  e0 <- list(ds_identity = ds_identity, library_recipe = library_recipe); ge <- globalenv(); on.exit(for (n in names(e0)) assign(n, e0[[n]], envir = ge), add = TRUE)
  assign("ds_identity", function(id, ...) list(lib = sub("^lib:", "", id), type = "import", trait = id, label = id, ancestry = "EUR", unit = "SD", kind = "continuous", n = NA_real_, file = paste0(id, ".csv")), envir = ge)
  assign("library_recipe", function(nm, ...) list(trait = nm, facts = list(), n_file = list(min = 80000, max = 80000)), envir = ge)
  set.seed(5); f <- runif(40, .1, .5); v <- lapply(1:40, function(i) list(id = paste0("rs", i), keep = TRUE, bx = .05, sx = 1.15 / sqrt(2 * f[i] * (1 - f[i]) * 1e5), by = .02, sy = 1.73 / sqrt(2 * f[i] * (1 - f[i]) * 8e4), eafx = f[i], eafy = f[i], nx = 1e5, ny = 8e4))
  ce <- data.frame(method = "ivw_mre", estimand = "causal_effect", scale = "beta", estimate = .344, se = .02, ci_lower = .3, ci_upper = .4, ci_level = .95, p = 1e-9); cx <- list(ce = ce, p = list(ex = "lib:X", out = "lib:Y", exName = "X", outName = "Y"), pay = list(variants = v), overlap = list(answer = "none"))
  pf <- tryCatch(pop_facts(cx), error = function(e) list(text = "", result = "error"))
  expect("Round 136 A-528: the answer about shared participants is used in the population sentence, a clear result is not called null, and equal allele frequencies give no claim of bias in the Results", grepl("the analyst stated that they do not share participants", pf$text, fixed = TRUE) && !grepl("is not stated", pf$text, fixed = TRUE) && !grepl("null result", pf$text, fixed = TRUE) && identical(pf$result, ""))
  st <- tryCatch(ds_spec_text(ds_identity("lib:Y")), error = function(e) "")
  expect("Round 136 A-529: the sample size of an imported file with N per variant is given, not called missing beside it", grepl("sample size 80,000", st, fixed = TRUE) && !grepl("not stated;", sub("unit not stated|build not stated", "", st), fixed = TRUE))
  sf <- tryCatch(.sd_fit_txt(cx), error = function(e) ""); cx$pay$variants <- lapply(v, function(z) { z$sx <- z$sx / 1.15; z$sy <- z$sy / 1.73; z })
  expect("Round 136 A-535: a declared SD unit that SE, frequency and N contradict is named in the Results with the size of the change; units that fit give no sentence", grepl("imply a standard deviation of 1.1[5-9] for X and 1.7[3-5] for Y, not 1", sf) && grepl("is 0.2[23][0-9] instead of 0.344", sf) && identical(tryCatch(.sd_fit_txt(cx), error = function(e) "x"), ""))
})
if (requireNamespace("MendelianRandomization", quietly = TRUE)) local({
  set.seed(7); k <- data.frame(bx = runif(40, .05, .15), sx = .005); k$by <- k$bx * rep(c(.1, .7), each = 20) + rnorm(40, 0, .002); k$sy <- .004
  m <- c(ivw_mre = "ivw", conmix = "conmix"); mri <- MendelianRandomization::mr_input(bx = k$bx, bxse = k$sx, by = k$by, byse = k$sy); ce <- data.frame(method = names(m), estimate = c(.4, .1), ci_lower = c(.3, .05), ci_upper = c(.5, .7))
  g <- tryCatch(.fig_quiet(mrf_methods_plot(mri, .05, unname(m), 120, ce)), error = function(e) NULL); src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 136 A-533: the methods forest counts the methods it draws, and names one its package cannot draw", !is.null(g) && all(unname(.MRF_LABELS[as.character(g$data$snps)]) %in% m) && grepl("nm, pc, length(drawn), sel", src, fixed = TRUE) && grepl("Not drawn here, because the function of the package stops", src, fixed = TRUE))
})
local({
  mk <- function(se, pfit = TRUE) { set.seed(3); b <- runif(16, .03, .1); data.frame(snp = paste0("rs", 1:16), chr = 1, pos = 1:16 * 1e6, ea = "A", oa = "G", beta = b, se = se, p = if (pfit) 2 * pnorm(-abs(b / se)) else runif(16), eaf = .3, stringsAsFactors = FALSE) }
  lv <- function(d) { v <- dataset_validate(d, list(unit = "SD", kind = "continuous")); v$level[v$what == "Constant column"] }
  expect("Round 136 A-537: one rounded standard error for every variant that fits the P values is a point for review, not a stop", identical(lv(mk(.006)), "REVIEW") && identical(lv(mk(.006)[, -8]), "REVIEW"))
  expect("Round 136 A-537: a wrong column of one value and a constant effect still stop the run", identical(lv(mk(.006, FALSE)), "BLOCK") && identical(lv(transform(mk(.006)[, -8], se = 1e5)), "BLOCK") && identical(lv(transform(mk(.006), beta = .05)[, -8]), c("BLOCK", "REVIEW")))
  b <- refs_bibtex(c("hemani2018", "burgess2023")); r <- refs_ris("hemani2018"); all_b <- refs_bibtex(names(REFS))
  expect("Round 136 A-538: the reference files give family name and initials apart, 'others' for et al. and no empty field", grepl("author = {Hemani, G. and Zheng, J. and Elsworth, B. and others}", b, fixed = TRUE) && grepl("Davey Smith, G.", b, fixed = TRUE) && grepl("AU  - Hemani, G.", r, fixed = TRUE) && !grepl("et al", all_b, fixed = TRUE) && !grepl("= \\{\\}|\\{n\\.d\\.\\}", all_b) && lengths(regmatches(all_b, gregexpr("@article{", all_b, fixed = TRUE))) == length(REFS))
  w <- tryCatch(.weakest_p_txt(list(pay = list(variants = list(list(keep = TRUE, bx = .06, sx = .01), list(keep = TRUE, bx = .2, sx = .01), list(keep = FALSE, bx = .001, sx = .01))))), error = function(e) "")
  expect("Round 136 A-539: without a P threshold the weakest instrument that was used is named", grepl("applied no P threshold; the largest exposure P value among the instruments used was 1.97e-09, below the usual 5e-08", w, fixed = TRUE))
  src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n"); stc <- paste(readLines(file.path(args_dir, "strobe_core.R"), warn = FALSE), collapse = "\n")
  expect("Round 136 A-540, A-545: no claim that imported files are published, that relevance cannot be examined, or that robust methods always assume less", !grepl("published results of large genetic studies", src, fixed = TRUE) && !grepl("else \"published\")", src, fixed = TRUE) && !grepl("(relevance, independence from confounders", src, fixed = TRUE) && !grepl("under weaker assumptions", src, fixed = TRUE))
  expect("Round 136 A-542: the checklist does not say that every method weights by inverse variance, and lists diagnostics apart from the estimators", grepl("the other methods combine them in their own way", stc, fixed = TRUE) && grepl("no_est <- intersect(c(\"cook\", \"studres\", \"sign\", \"mrclust\", \"clr\")", stc, fixed = TRUE))
  ad <- list.files(file.path(args_dir, "..", "..", "contracts", "r", "adapters"), "[.]R$", full.names = TRUE); nt <- unlist(lapply(ad, function(f) grep("^[^#]*\"[^\"#]*\\(Round [0-9]+", readLines(f, warn = FALSE), value = TRUE)))
  expect("Round 136 A-544: no development note stands in a table of results", length(ad) > 0L && length(nt) == 0L)
  dv <- data.frame(item = "CI level of A", planned = "0.95", done = "0.9", reason = "reason not given"); tx <- deviation_text(list(at = "1 Jan", files = "p.md", sha256 = "abc"), dv)
  expect("Round 136 A-547: a deviation without a reason is an open task for the authors, not finished text", grepl("reason: [Authors: give the reason])", tx, fixed = TRUE))
  expect("Round 136 A-541, A-543, A-549: captions name only the estimates their figure shows, a shortened list says so, and every text file is marked as a draft", grepl("It shows the MR-Egger estimate before and after Q filtering.", src, fixed = TRUE) && !grepl("The four lines (IVW", src, fixed = TRUE) && grepl("and %d more\", length(fid) - 10L", src, fixed = TRUE) && lengths(regmatches(src, gregexpr("Draft written by MR Studio %s", src, fixed = TRUE))) >= 2L)
})
expect("Round 136 A-550: a method whose data or panel are missing is not offered as available, and says what is missing", {
  o <- r118_node(r"---(var S = { params: {}, ld: { installed: { EUR: false } } }, F = [{ exposure: 'A', outcome: 'B', steiger: { why: 'The Steiger test needs the sample size of the exposure for every variant, and some are missing.' } }]; var instFacts = () => F, needTxt = () => 'Needs 10 or more instruments. ';
    eval(grab('lackLate')); const a = lackLate({ id: 'ivw_steiger' }); console.log(a.st === 'locked' && a.why.indexOf('sample size') > 0);
    F = F.concat([{ exposure: 'C', outcome: 'D', steiger: {} }]); const b = lackLate({ id: 'ivw_steiger' }); console.log(b.st === 'check' && b.why.indexOf('runs on the other pairs') > 0);
    F = F.slice(1); console.log(lackLate({ id: 'ivw_steiger' }) === null); const g = lackLate({ id: 'gsmr' }); console.log(g.st === 'check' && g.why.indexOf('none is installed') > 0);
    S.ld.installed.EUR = true; console.log(lackLate({ id: 'gsmr' }) === null && lackLate({ id: 'egger' }) === null);)---")
  s <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  grepl("const late = lackLate(m); if (late) return late;", s, fixed = TRUE) && (is.null(o) || identical(o, rep("true", 5))) })
expect("Round 136 A-546: the Methods say that an interval of another level than 95% and the P limit of 0.05 can point in different directions", {
  cx <- function(l) list(list(ce = data.frame(ci_level = l)))
  identical(.level_note(cx(0.95)), "") && grepl("interval of a lower level than 95% can exclude the null value although the P value is above 0.05", .level_note(cx(0.9)), fixed = TRUE) &&
    grepl("interval of a higher level than 95% can include the null value although the P value is below 0.05", .level_note(cx(0.99)), fixed = TRUE) && !grepl("higher", .level_note(cx(0.9)), fixed = TRUE) })
expect("Round 136 A-548: leaving out random subsets is described in the Methods when the Results report it, and only then", {
  dg <- function(n, v, note = "") list(method = "loo", name = n, value = v, note = note)
  p1 <- list(pay = list(diagnostics = list(dg("dominant_share", 0.2, "rs1"), dg("loo_estimate", 0.3, "rs1"), dg("lso_repeats", 200, "4 of 16 variants left out each time"), dg("lso_q025", 0.1), dg("lso_median", 0.2), dg("lso_q975", 0.3), dg("lso_min", 0), dg("lso_max", 0.4))))
  p2 <- list(pay = list(diagnostics = list(dg("dominant_share", 0.2, "rs1"), dg("loo_estimate", 0.3, "rs1"))))
  identical(.lso_methods(list(p2)), "") && grepl("random subset of the variants (4 of 16), 200 times with a fixed seed.", .lso_methods(list(p1)), fixed = TRUE) && grepl("only for the pairs", .lso_methods(list(p1, p2)), fixed = TRUE) })
expect("Round 136 A-551: the Methods declare the normal interval and the t-based P value of Rucker's framework, only for the point estimate", {
  s <- paste(readLines("prototype/engine/report_core.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  d <- data.frame(id = paste0("rs", 1:12), bx = seq(0.05, 0.16, 0.01), by = seq(0.02, 0.075, 0.005) + rep(c(0.004, -0.003), 6), sx = 0.005, sy = 0.006)
  r <- suppressMessages(TwoSampleMR::mr_rucker(data.frame(SNP = d$id, beta.exposure = d$bx, beta.outcome = d$by, se.exposure = d$sx, se.outcome = d$sy, mr_keep = TRUE, id.exposure = "x", id.outcome = "y", exposure = "X", outcome = "Y"), TwoSampleMR::default_parameters()))[[1]]$rucker
  e <- r[grepl("^Egger|^C$|^D$", r$Method), ]; okp <- nrow(e) > 0 && all(abs(e$P - 2 * stats::pt(-abs(e$Estimate / e$SE), 10)) < 1e-6) && all(abs(e$CI_upp - e$Estimate - stats::qnorm(0.975) * e$SE) < 1e-9)
  okp && grepl("the P value is based on the t distribution when an MR-Egger model is selected", s, fixed = TRUE) })
expect("Round 136 A-552: journal_check.txt names the figures that are higher than the text area of an A4 page", {
  d <- tempfile("a552"); dir.create(d); w <- function(n, h) writeLines(c("<?xml version=\"1.0\"?>", sprintf("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"212pt\" height=\"%spt\" viewBox=\"0 0 1 1\">", h), "</svg>"), file.path(d, n))
  w("P1_forest.svg", "966.6"); w("P1_scatter.svg", "212.6"); z <- .tall_figs(d); unlink(d, recursive = TRUE)
  jp <- .jp_norm(list(name = "W", style = "ama", width_mm = "75")); j <- journal_check_text(jp, list(methods = "a", results = "b", limitations = "c"), 3L, 1L, z); j0 <- journal_check_text(jp, list(methods = "a", results = "b", limitations = "c"), 3L, 1L)
  identical(z, "P1_forest (341 mm)") && any(grepl("Higher than the text area of an A4 page (247 mm): P1_forest (341 mm).", j, fixed = TRUE)) && !any(grepl("Higher than", j0, fixed = TRUE)) })
expect("Round 136 A-553: a pair that was analysed and then taken out of the study is not called 'not analysed' in the deviations", {
  d <- tempfile("a553"); mk <- function(n, j, est = TRUE) { for (x in c("01_data", "04_tables")) dir.create(file.path(d, "03_pairs", n, x), recursive = TRUE); writeLines(j, file.path(d, "03_pairs", n, "01_data", "dataset_scale.json")); if (est) writeLines("a", file.path(d, "03_pairs", n, "04_tables", "ivw_mre_estimates.csv")) }
  mk("P01_A__to__B", '{"lib:A":"","lib:B":""}'); mk("P02_C__to__D", '{"lib:C":"","lib:D":""}'); mk("P03_E__to__F", '{"lib:E":"","lib:F":""}', FALSE); mk("P04_G_H__to__I", '{"lib:H":"","lib:G":"","lib:I":""}')
  key <- function(ex, out) paste(paste(sort(unlist(ex)), collapse = "+"), unlist(out)[1], sep = ">"); k <- .dropped_keys(list(dir = d), key, "lib:C>lib:D")
  dir.create(file.path(d, ".engine")); con <- DBI::dbConnect(RSQLite::SQLite(), file.path(d, ".engine", "project.sqlite")); DBI::dbExecute(con, "CREATE TABLE ui_state (key TEXT PRIMARY KEY, value_json TEXT NOT NULL, updated_at TEXT NOT NULL)")
  pl <- function(x, y) list(ex = x, out = y, methods = list("ivw_mre")); ui_state_set(con, "protocol", list(pairs = list(pl("lib:A", "lib:B"), pl("lib:C", "lib:D"), pl("lib:E", "lib:F")), at = "x", files = list("p.md"), sha256 = list("0")))
  dv <- deviation_rows(list(dir = d, con = con), list(list(p = pl("lib:C", "lib:D"), methods = "ivw_mre", settings = list()))); DBI::dbDisconnect(con); unlink(d, recursive = TRUE); dv <- dv[grepl("^pair ", dv$item), ]
  identical(sort(k), c("lib:A>lib:B", "lib:G+lib:H>lib:I")) && nrow(dv) == 3L && identical(dv$done, c(DONE_DROPPED, "not analysed", DONE_DROPPED)) && identical(dv$planned, c("planned", "planned", "not planned")) })
expect("Round 136 A-554: a detector that was not chosen is not explained with the age of the run", {
  o <- r118_node(r"---(var S = { detOff: [] }, METHODS = [{ id: 'presso' }]; var methodState = () => ({ st: 'ok', why: '' }), notChecked = () => false;
    eval(grab('detWhy')); const t = detWhy({ estimates: [1] }, 'presso'); console.log(t.indexOf('before the detectors') < 0 && t.indexOf('not part of the run of this pair') > 0);)---")
  s <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  !grepl("before the detectors ran by default", s, fixed = TRUE) && (is.null(o) || identical(o, "true")) })
expect("Round 136 A-555: the journal presets hold what the official pages say, and what could not be read is called not confirmed", {
  P <- stats::setNames(journal_presets(), vapply(journal_presets(), `[[`, "", "name")); js <- paste(readLines("prototype/engine/ui/studio.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  identical(P[["JAMA Network Open"]]$abstract_words, 350L) && grepl("STROBE-MR checklist is required", P[["PLOS Medicine"]]$note, fixed = TRUE) && grepl("190.5 mm", P[["PLOS Medicine"]]$note, fixed = TRUE) &&
    grepl("^https://www.nature.com/", P[["Nature-family journals"]]$source) && !identical(P[["Cell Press journals"]]$style, "apa") && startsWith(P[["Cell Press journals"]]$note, "Not confirmed") && !nzchar(P[["Cell Press journals"]]$checked) &&
    all(vapply(P[1:3], function(p) nzchar(p$source) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", p$checked), NA)) &&
    grepl("'Nature-family': ['89 mm', '120 to 136 mm', '180 mm']", js, fixed = TRUE) && grepl("'Cell Press': 'Not confirmed:", js, fixed = TRUE) && grepl("Many of them give only 84 and 174 mm", js, fixed = TRUE) && !grepl("PUB_CHECKED", js, fixed = TRUE) })
expect("Round 136 A-556: the number of pairs left out counts pairs, also when several have the same reason", {
  o <- r118_node(r"---(var S = {}; var liveEnd = () => 0, addedDone = () => false, render = () => 0; eval(grab('leftOutTitle') + (src.indexOf('function leftOutN(') < 0 ? '' : grab('leftOutN')));
    const m = { facts: [{ error: 'Fewer than 2 remain.' }, { error: 'Fewer than 2 remain.' }, { error: 'Other.' }, { ok: 1 }] }; const k = src.indexOf("case 'facts': "); eval('(() => { switch (1) { case 1: ' + src.slice(k + 14, src.indexOf('break;', k)) + ' } })()');
    console.log(JSON.stringify([S.factErr.length, leftOutTitle().slice(0, 16), typeof leftOutN === 'function' ? leftOutN() : S.factErr.length, src.split("(leftOutN() === 1 ? 'This pair does'").length]));)---")
  is.null(o) || identical(o, "[2,\"3 pairs left out\",3,3]") })
expect("Round 136 A-557: the redrawn variant forest plot has the chosen confidence level, pooled rows as in the results table, and its caption names the level", {
  set.seed(7); n <- 12L; k <- data.frame(id = paste0("rs", 1:n), bx = stats::runif(n, .05, .1), sx = .005, sy = .01); k$by <- .3 * k$bx + stats::rnorm(n, 0, .01)
  d <- knigge_figures(k, "B ~ A", level = 0.9)$fig6$data; d5 <- knigge_figures(k, "B ~ A")$fig6$data
  z <- summary(stats::lm(by ~ bx, k, weights = 1 / sy^2))$coefficients["bx", ]; m <- d[d$label == "MR-Egger", ]; v <- d[d$label == "rs1", ]; v5 <- d5[d5$label == "rs1", ]
  rc <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  isTRUE(all.equal(m$hi - m$est, stats::qt(.95, n - 2) * max(1, 1 / summary(stats::lm(by ~ bx, k, weights = 1 / sy^2))$sigma) * z[["Std. Error"]], tolerance = 1e-6)) &&
    isTRUE(all.equal((v$hi - v$est) / (v5$hi - v5$est), stats::qnorm(.95) / stats::qnorm(.975), tolerance = 1e-3)) &&
    grepl("its %s confidence interval, IVW and MR-Egger%s at the top, their %s intervals", rc, fixed = TRUE) && grepl("with 95%% error bars on both axes and the IVW line", rc, fixed = TRUE) })
expect("Round 136 A-558: the two R2 values of an exposure are explained when they differ, and only then", {
  fs <- function(r2, from) list(f_all = list(r2 = r2), f_r2 = list(r2_from = from)); a <- .r2_note(0.0767, fs(0.0985, "EAF"))
  grepl("(0.077) differs from the 0.0985 behind the overall F statistic", a, fixed = TRUE) && identical(.r2_note(0.0767, fs(0.0770, "EAF")), "") && identical(.r2_note(0.0767, fs(0.0985, "beta, SE and N")), "") && identical(.r2_note(0.0767, list(f_all = list(why = "x"))), "") &&
    grepl(".r2_note(sf$r2x", paste(deparse(body(.report_text_uni), width.cutoff = 500L), collapse = " "), fixed = TRUE) })
expect("Round 136 A-558: MRMix with fewer than 100 variants is a limitation, with 100 or more it is not", {
  cx <- function(n, m = "mrmix") list(p = list(exName = "A", outName = "B"), ce = data.frame(method = c("ivw_mre", m), n_ivs = c(300L, n), stringsAsFactors = FALSE))
  identical(mrmix_few_text(list(cx(56L), cx(100L))), "MRMix was developed for about 100 or more variants and had 56 for A on B here, so its estimate may be unstable.") && is.null(mrmix_few_text(list(cx(100L)))) && is.null(mrmix_few_text(list(cx(5L, "egger")))) })
expect("Round 136 A-558: a deviation in the methods names only the methods that differ", {
  d <- tempfile("dv"); dir.create(d); con <- DBI::dbConnect(RSQLite::SQLite(), file.path(d, "p.sqlite")); DBI::dbExecute(con, "CREATE TABLE ui_state (key TEXT PRIMARY KEY, value_json TEXT NOT NULL, updated_at TEXT NOT NULL)"); ui_state_set(con, "protocol", list(pairs = list(list(ex = "lib:A", out = "lib:B", methods = list("ivw_mre", "egger", "lasso"), pthr = 5e-8, ci = 0.95))))
  f <- function(m) { z <- deviation_rows(list(dir = d, con = con), list(list(p = list(ex = "lib:A", out = "lib:B", pthr = 5e-8, ci = 0.95), methods = m, settings = list()))); z[grepl("^methods of", z$item), ] }
  a <- f(c("ivw_mre", "egger")); b <- f(c("ivw_mre", "egger", "lasso", "wm")); e <- f(c("ivw_mre", "egger", "wm")); n <- f(c("egger", "lasso", "ivw_mre")); DBI::dbDisconnect(con); unlink(d, recursive = TRUE)
  identical(a$planned, .plan_mname("lasso")) && identical(a$done, "not run") && identical(b$planned, "no other method") && identical(b$done, paste("added:", .plan_mname("wm"))) && identical(e$done, paste("not run; added:", .plan_mname("wm"))) && !nrow(n) })
expect("Round 136 A-558: the package holds the analysis plan that its texts name, and the web report has the graphical abstract of the other two", {
  b <- paste(deparse(body(build_package), width.cutoff = 500L), collapse = " "); f <- file.path(pk119 <- tempfile("pk"), "01_study_plan", "analysis_plan", "analysis_plan_1.md"); dir.create(dirname(f), recursive = TRUE); writeLines("x", f)
  l <- pkg_file_lines(f, pk119); grepl("unlist(prot$files)", b, fixed = TRUE) && grepl("length\\(gaf\\)\\) +sprintf\\(\"<figure>%s</figure>\", svgs\\(gaf\\)\\)", b) && any(grepl("01_study_plan/ (1 files): the analysis plan that the Methods", l, fixed = TRUE)) })
expect("Round 136 A-559: after a certificate error each certificate file is tried once, also when two names lead to one file", {
  old <- as.list(.ogw_ca_state); env <- Sys.getenv(c("CURL_CA_BUNDLE", "SSL_CERT_FILE"), unset = NA); d <- tempfile("ca"); dir.create(d); src <- Filter(.ogw_ca_valid, ogw_ca_candidates())
  r <- if (!length(src)) TRUE else { a <- file.path(d, "a.pem"); b <- file.path(d, "b.pem"); file.copy(src[1], a); file.copy(src[1], b); dir.create(file.path(d, "sub")); a2 <- file.path(d, "sub", "..", "a.pem"); b2 <- file.path(d, "sub", "..", "b.pem")
    ogw_ca_setup(c(a, a2, b, b2, a), force = TRUE); n <- 0L; while (n < 20L && ogw_ca_next()) n <- n + 1L; ogw_ca_setup(c(a, b), force = TRUE)
    calls <- 0L; f <- function() { calls <<- calls + 1L; stop(if (calls > 30L) "endless" else "SSL certificate problem: unable to get local issuer certificate") }; m <- tryCatch(.ogw_do(f()), error = conditionMessage)
    n == 1L && calls <= 3L && grepl("^Cannot reach OpenGWAS", m) }
  ogw_ca_setup(force = TRUE); for (k in names(env)) if (is.na(env[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(env[k])); unlink(d, recursive = TRUE); r })
expect("Round 136 A-560: no menu path and no advice of an R package to its user stands in the manuscript texts", {
  a <- .ms_clean(c("GSMR (The European (EUR) LD reference panel is not installed. Download it in Settings > Data and access); x.", "No panel (the European (EUR) reference panel is not installed (Settings > Data and access)).",
    "MR-cML: its R package warned: May not converge to minimums with some given start points and maximum number of iteration, lead to Fisher Information matrices not positive definite. Could try increasing number of iterations (maxit) or try different start points. Note: If multiple random start points are used, this warning does not likely affect result. MR-PRESSO: next.",
    "certainty; use more simulated datasets, for example 10000, and compare with the estimate of all variants. Next."))
  identical(a, c("GSMR (The European (EUR) LD reference panel is not installed); x.", "No panel (the European (EUR) reference panel is not installed).", "MR-cML: its R package warned that the fit may not have converged from every start point. MR-PRESSO: next.",
    "certainty, so they may change when the analysis is repeated [Authors: run MR-PRESSO again with more simulated datasets, for example 10000]. Next.")) && is.null(.ms_clean(NULL)) && grepl(".ms_clean(txt[[z]])", paste(deparse(body(build_package), width.cutoff = 500L), collapse = " "), fixed = TRUE) })
expect("Round 136 A-560: an observational odds ratio beside a continuous outcome asks the author, and opposite directions are a limitation", {
  cx <- function(sc, b) list(p = list(folder = "P1", exName = "X", outName = "Y", ex = "lib:none"), ce = data.frame(method = "ivw_mre", estimand = "causal_effect", estimate = b, se = .05, ci_lower = b - .1, ci_upper = b + .1, ci_level = .9, p = .01, scale = sc, n_ivs = 20L, stringsAsFactors = FALSE))
  ob <- function(t, e, l, h) list(obs = list(P1 = list(type = t, est = e, lo = l, hi = h, per = "", population = "", cite = "Doe 2020"))); f <- function(...) obs_facts(...)
  a <- f(cx("beta", .3), ob("OR", .8, .7, .9)); b <- f(cx("log_or", .3), ob("OR", 1.2, 1.1, 1.3)); d <- f(cx("beta", .3), ob("beta", .2, .1, .3))
  grepl("[Authors: an OR belongs to a yes/no outcome, but Y was analysed as a continuous trait", a$text, fixed = TRUE) && grepl("point in opposite directions", a$limits, fixed = TRUE) && is.null(b$limits) && !grepl("yes/no", paste(b$text, d$text)) && grepl("state the confidence level of the observational interval", d$text, fixed = TRUE) })
expect("Round 136 A-561: an MR-Egger fit without numbers (every variant has the same exposure effect) does not stop the texts, and the review does not call its missing intercept fine", {
  s <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  grepl("is.finite(cx$est$estimate) & is.finite(cx$est$p), , drop = FALSE], 1)", s, fixed = TRUE) && grepl("if (run(\"egger\")) \"MR-Egger gave no intercept\" else \"MR-Egger not run\"", s, fixed = TRUE) })
expect("Round 136 A-562: MR-Egger with SIMEX or bootstrap gives no estimate when every variant has the same exposure effect, and a saved one is marked as outdated", {
  td <- tempfile("flat"); dir.create(td); set.seed(5); n <- 12L; d <- data.frame(variant_id = paste0("rs", 1:n), beta_x = rep(c(.05, -.05), 6), se_x = .006, beta_y = stats::rnorm(n, .01, .01), se_y = seq(.008, .012, length.out = n), mr_keep = TRUE)
  run <- function(ad, x, p) tryCatch({ ad$run(list(data = x, exposure_id = "a", outcome_id = "b", outcome_scale = "beta"), utils::modifyList(lapply(ad$params, `[[`, "default"), p), list(seed = 7L)); "ran" }, error = conditionMessage)
  e <- d; e$beta_x <- seq(.03, .09, length.out = n); flat <- "every variant has the same exposure effect"
  a <- run(ADAPTER_EGGER_SIMEX_V11, d, list(simex_b = 20L)); b <- run(ADAPTER_EGGER_SIMEX_V11, e, list(simex_b = 20L))
  sc <- vapply(c("egger_simex", "egger_boot"), function(m) { ad <- param_adapters()[[m]]; paste(ad$emit_script(list(exposure_id = "a", outcome_id = "b", outcome_scale = "beta"), lapply(ad$params, `[[`, "default"), 7L), collapse = "\n") }, "")
  pd <- file.path(td, "P01"); dir.create(file.path(pd, "02_scripts"), recursive = TRUE); dir.create(file.path(pd, "01_data")); writeLines("# Method   : MR-Egger (SIMEX)  [egger_simex 1.1.1]", file.path(pd, "02_scripts", "01_egger_simex.R"))
  w <- function(x) utils::write.csv(x, file.path(pd, "01_data", "analysis_data_egger_simex.csv"), row.names = FALSE)
  w(d); o1 <- outdated_results(pd, "egger_simex", td); w(e); o2 <- outdated_results(pd, "egger_simex", td)
  startsWith(a, flat) && identical(b, "ran") && all(grepl(flat, sc, fixed = TRUE)) && length(o1$notes) == 1L && grepl("only noise", o1$notes[[1]]$text) && is.null(o2) })
expect("Round 136 A-563: the error that comes from the number of SIMEX simulations is saved and told when it matters", {
  ad <- ADAPTER_EGGER_SIMEX_V11; set.seed(5); n <- 25L; bx <- stats::runif(n, .03, .09); d <- data.frame(variant_id = paste0("rs", 1:n), beta_x = bx, se_x = .012, beta_y = .3 * bx + stats::rnorm(n, 0, .004), se_y = .004, mr_keep = TRUE)
  go <- function(s, b) ad$run(list(data = d, exposure_id = "a", outcome_id = "b", outcome_scale = "beta"), utils::modifyList(lapply(ad$params, `[[`, "default"), list(simex_b = b)), list(seed = s))
  r <- lapply(1:12, go, b = 40L); es <- vapply(r, function(x) x$estimates$estimate[1], 0); mc <- vapply(r, function(x) x$diagnostics$value[x$diagnostics$name == "simex_mc_error"], 0); q <- mean(mc) / stats::sd(es)
  nt <- function(mc, se) method_notes(list(egger_simex = list(list(estimand = "causal_effect", method_name = "MR-Egger (SIMEX)", estimate = .2, se = se, ci_lower = 0, ci_upper = .4))), list(egger_simex = list(list(name = "simex_mc_error", value = mc))))
  q > .5 && q < 2 && length(nt(.02, .1)) == 1L && grepl("about 0.02", nt(.02, .1)[[1]]$text, fixed = TRUE) && !length(nt(.001, .1)) })
expect("Round 136 A-564: the methods stand in one order, the primary estimate first, and many methods are summed up by what they assume", {
  m <- c("pivw", "egger", "ivw_mre", "raps", "wm", "mode", "conmix", "presso"); o <- m[.by_method(m)]
  ce <- data.frame(method = c("ivw_mre", "wm", "mode", "egger", "raps"), name = "", estimate = c(.3, .2, .4, -.1, .31), se = .1, ci_lower = c(.1, .1, .3, -.3, .1), ci_upper = c(.5, .3, .5, .1, .5), p = .01, ci_level = .95, stringsAsFactors = FALSE); s <- .synthesis_txt(ce, "beta")
  identical(o[1:5], c("ivw_mre", "egger", "wm", "mode", "presso")) && !anyNA(match(names(.short), c(.METHOD_ORDER, grep("^mv|^med|hetpen", names(.short), value = TRUE)))) && grepl("valid (2): the lowest estimate was that of Weighted median, beta = 0.200", s, fixed = TRUE) && grepl("none of the 2 confidence intervals include no effect", s, fixed = TRUE) &&
    grepl("Methods that allow for directional pleiotropy: MR-Egger, beta = -0.100", s, fixed = TRUE) && !grepl("IVW, beta", s, fixed = TRUE) })
expect("Round 136 A-564: the scatter plot draws at most six lines, the text cites Table 1 and every figure, and abbreviations are explained only when they are used", {
  all <- c("ivw_mre", "egger", "wm", "mode", "raps", "presso", "cml", "radegger"); v <- .scatter_show(all); k <- .scatter_show(c("ivw_mre", "egger", "radegger"))
  ct <- .fig_cite(c("Figure 1. Study design.", "Figure 2. Forest plot of the Mendelian randomization estimates.", "Figure 3. Scatter plot of variant effects."), sprintf("Supplementary Figure S%d. x", 1:4)); ab <- .abbr_text("The IVW estimate had an OR of 1.2; FORCE and MRI are words.")
  grepl("shown in Figure 2;", .fig_cite(c("Figure 1. Study design.", "Figure 2. Direct effects of A, B on C from multivariable MR."), sprintf("Supplementary Figure S%d. x", 1:4)), fixed = TRUE) && length(v) == 6L && identical(v[1], "ivw_mre") && !("radegger" %in% v) && identical(k, c("ivw_mre", "egger")) && identical(ct, "The estimates of all methods are given in Table 1 and shown in Figure 2; the variant effects are shown in Figure 3; further plots are in Supplementary Figures S1 to S4.") &&
    identical(ab, "IVW, inverse-variance weighted; OR, odds ratio.") && identical(.tab_method(c("conmix", "egger"), c("Contamination mixture", "MR-Egger")), c("Contamination mixture (ConMix)", "MR-Egger")) })
expect("Round 136 A-565: in Word a figure keeps its caption on its page and a table with long words gets a smaller letter instead of broken words", {
  png <- tempfile(fileext = ".png"); grDevices::png(png, 200, 800); graphics::plot.new(); grDevices::dev.off(); out <- tempfile(fileext = ".docx"); cap <- paste(rep("A long caption for this figure.", 20), collapse = " ")
  docx_write(out, list(list(type = "h1", text = "F"), list(type = "image", file = png, width_mm = 75, height_mm = 300), list(type = "p", text = cap))); d <- tempfile(); utils::unzip(out, exdir = d); x <- paste(readLines(file.path(d, "word", "document.xml"), warn = FALSE), collapse = "")
  cy <- as.numeric(sub(".*<wp:extent cx=\"[0-9]+\" cy=\"([0-9]+)\".*", "\\1", x)) / 36000; w <- .docx_widths(data.frame(Contaminationmixture = "x", b = "1.23456789012e-308", c = "1.23456789012e-308", d = "abcdefghijklmnopqrstuvwxyz", e = "abcdefghijklmnopqrstuvwxyz", f = "abcdefghijklmnopqrstuvwxyz"), rep(1, 6))
  grepl("<w:pPr><w:keepNext/></w:pPr><w:r><w:drawing>", x, fixed = TRUE) && grepl("<w:keepLines/>", x, fixed = TRUE) && cy < 200 && cy > 100 && isTRUE(attr(w, "sz") < 18) && sum(w) <= 9310 })
expect("Round 136 A-566: the lay summary gives no standard error", !grepl("standard error", .plain_est(list(estimate = .2, se = .05, ci_lower = .1, ci_upper = .3, scale = "beta", ci_level = .95)), fixed = TRUE))
expect("Round 136 A-568: exported scripts carry no internal development codes", {
  pt <- "Round [0-9]{2}|\\b[AI]-[0-9]{3}[a-z]?\\b|FR-[0-9]+|[Tt]ester [0-9]"; P <- param_adapters(); s <- lapply(P, function(a) as.character(unlist(tryCatch(a$emit_script(list(exposure_id = "a", outcome_id = "b", outcome_scale = "beta"), lapply(a$params, `[[`, "default"), 7L), error = function(e) "no script"))))
  q <- readLines(file.path(args_dir, "..", "..", "contracts", "r", "script.R"), warn = FALSE); i <- grep("RHOME: Rscript finds this R|readxl reads the data of every script|when every estimate matches, the headline|the estimates matched but the SE", q)
  length(P) > 40L && !any(vapply(s, identical, TRUE, "no script")) && !any(grepl(pt, unlist(s), perl = TRUE)) && length(i) == 4L && !any(grepl(pt, q[i], perl = TRUE)) && !any(grepl("requirements FR-", readLines(file.path(args_dir, "outlier_core.R"), warn = FALSE), fixed = TRUE)) })
expect("Round 136 A-569: three or more pairs without a result share one sentence, one or two keep their own", {
  p <- function(o, nr = TRUE) list(ex = "expA", out = o, exName = "expA", outName = o, no_result = nr, why = "no shared variants", named = TRUE); a <- design_notes("single", list(), lapply(paste0("out", 1:4), p)); b <- design_notes("single", list(), lapply(paste0("out", 1:2), p)); z <- design_notes("single", list(), lapply(paste0("out", 1:3), p, nr = FALSE))
  d <- data.frame(item = c("pair a -> b", "P threshold", "pair a -> c", "pair a -> d"), planned = "planned", done = "not analysed", reason = "reason not given", stringsAsFactors = FALSE); g <- .dev_group(d)
  length(a$methods) == 1L && length(a$limitations) == 1L && all(vapply(paste0("out", 1:4), grepl, TRUE, x = a$methods, fixed = TRUE)) && grepl("4 pairs have no result", a$methods, fixed = TRUE) && length(b$methods) == 2L && grepl("were not run because their data could not be prepared", z$methods, fixed = TRUE) && grepl("no shared variants", z$methods, fixed = TRUE) &&
    nrow(g) == 2L && identical(g$item[1], "3 pairs: a -> b, a -> c, a -> d") && nrow(.dev_group(d[1:2, ])) == 2L })
if (requireNamespace("mrclust", quietly = TRUE)) expect("Round 137 A-581: MR-Clust gives the means of its clusters in every unit of the traits, not rounded to 3 decimals, and an older result with such a mean is marked as outdated", {
  set.seed(7); k <- 48L; d <- data.frame(variant_id = sprintf("rs%d", 700000000 + seq_len(k)), ea = "A", oa = "G", beta_x = runif(k, .05, .12), se_x = .003, se_y = .003, mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE); d$beta_y <- rep(c(.2, .6), each = k / 2) * d$beta_x + rnorm(k, 0, d$se_y); ad <- param_adapters()$mrclust
  f <- function(u) { e <- d; e$beta_y <- e$beta_y * u; e$se_y <- e$se_y * u; utils::capture.output(r <- suppressWarnings(suppressMessages(ad$run(list(data = e, exposure_id = "x", outcome_id = "y", outcome_scale = "beta"), resolve_params(ad, list()), list(seed = 7L))))); g <- r$diagnostics; g <- g[grepl("^mrclust_cluster_", g$name), ]; list(m = g$value / u, n = g$note) }
  r <- f(1); ok <- vapply(c(1e-3, 1e-6, 1e-9, 1e5), function(u) { z <- f(u); identical(z$n, r$n) && max(abs(z$m / r$m - 1)) < 1e-3 }, TRUE); ivw <- function(n) { i <- d$variant_id %in% strsplit(n, ";")[[1]]; sum(d$beta_y[i] * d$beta_x[i]) / sum(d$beta_x[i]^2) }
  w <- RESULT_FAULTS[names(RESULT_FAULTS) == "mrclust"][[1]]; pd <- tempfile("pd"); dir.create(file.path(pd, "01_data"), recursive = TRUE); g <- function(u) { e <- d; e$beta_y <- e$beta_y * u; e$se_y <- e$se_y * u; utils::write.csv(e, file.path(pd, "01_data", "analysis_data_mrclust.csv"), row.names = FALSE); w$when("# Method            : MR-Clust [mrclust 1.1.1]", pd) }
  length(r$m) >= 2L && all(ok) && all(abs(r$m - vapply(r$n, ivw, 0)) < 0.02) && isTRUE(g(1e-3)) && !isTRUE(g(1)) })
expect("Round 137 A-582: the intervals of the conditional likelihood ratio method are found in every unit of the traits; before, a very small unit gave 'no value is compatible with the data'", {
  set.seed(9); k <- 30L; d <- data.frame(variant_id = sprintf("rs%d", 700000000 + seq_len(k)), ea = "A", oa = "G", beta_x = runif(k, .03, .08), se_x = .003, se_y = .004, n_x = 1e5, n_y = 6e4, mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE); d$beta_y <- .3 * d$beta_x + rnorm(k, 0, d$se_y); ad <- param_adapters()$clr
  f <- function(u, v = 1) { e <- d; e$beta_y <- e$beta_y * u; e$se_y <- e$se_y * u; e$beta_x <- e$beta_x * v; e$se_x <- e$se_x * v; r <- suppressWarnings(ad$run(list(data = e, exposure_id = "x", outcome_id = "y", outcome_scale = "beta"), resolve_params(ad, list()), list(seed = 7L))); g <- r$diagnostics
    lapply(c("clr_interval", "clr_ar_interval"), function(n) suppressWarnings(as.numeric(strsplit(g$note[g$name == n], " to ", fixed = TRUE)[[1]])) * v / u) }
  r <- f(1); same <- function(z) all(mapply(function(a, b) length(a) == 2L && length(b) == 2L && all(is.finite(c(a, b))) && max(abs(a - b)) < 0.01 * diff(b), z, r)); all(lengths(r) == 2L) && same(f(1e-4)) && same(f(1e-6)) && same(f(1e-9)) && same(f(1e5)) && same(f(1, 1e4)) })
expect("Round 139 A-590: MVMR GMM reaches the minimum of its function, gives the same result in every unit, and runs where the R package stops with an error", {
  set.seed(11); n <- 30L; ad <- param_adapters()$mvgmm; mk <- function(div) { B <- sapply(1:2, function(j) { b <- rnorm(n, 0, .01); i <- seq_len(15L) + 15L * (j - 1L); b[i] <- runif(15L, .05, .12); b }) / div
    m <- data.frame(variant_id = sprintf("rs%d", 710000000 + seq_len(n)), ea = "A", oa = "G", beta_x_1 = B[, 1], se_x_1 = runif(n, .003, .005), n_x_1 = 1e5, beta_x_2 = B[, 2], se_x_2 = runif(n, .003, .005), n_x_2 = 1e5, se_y = runif(n, .009, .015), n_y = 1e5, mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE)
    m$beta_y <- drop(B %*% c(.3, -.1)) + rnorm(n, 0, .012) + rnorm(n, 0, m$se_y); m }
  go <- function(m, f1 = 1, f2 = 1, g = 1, robust = "robust", ord = 1:2) { f <- c(f1, f2); for (j in 1:2) for (v in c("beta_x_", "se_x_")) m[[paste0(v, j)]] <- m[[paste0(v, j)]] * f[j]; m$beta_y <- m$beta_y * g; m$se_y <- m$se_y * g
    if (!identical(ord, 1:2)) { a <- m$beta_x_1; b <- m$se_x_1; m$beta_x_1 <- m$beta_x_2; m$se_x_1 <- m$se_x_2; m$beta_x_2 <- a; m$se_x_2 <- b }
    r <- ad$run(list(data = m, exposure_id = "x1|x2", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta"), resolve_params(ad, list(mv_gmm_robust = robust)), list(seed = 7L)); e <- r$estimates; u <- f / g; c(e$estimate * u, e$se * u, e$ci_lower * u, e$ci_upper * u, e$p, r$diagnostics$value) }
  # the function that the package minimises, written out for independent variants and without overdispersion
  Q <- function(m, t) { bx <- as.matrix(m[, c("beta_x_1", "beta_x_2")]); sx <- as.matrix(m[, c("se_x_1", "se_x_2")]); N <- 1e5; ax <- 1 / (N * sx^2 + bx^2); ay <- 1 / (N * m$se_y^2 + m$beta_y^2); k <- N - n + 1; vy <- (1 - sum(ay * m$beta_y^2)) / ay / k
    S <- function(a, b) ((a == b) - sum(sqrt(ax[, a] * ax[, b]) * bx[, a] * bx[, b])) / sqrt(ax[, a] * ax[, b]) / k; v <- vy + t[1]^2 * S(1, 1) + t[2]^2 * S(2, 2) + 2 * t[1] * t[2] * S(1, 2); sum((m$beta_y - drop(bx %*% t))^2 / v) }
  ok <- TRUE; for (d in c(1, 6)) { m <- mk(d); z <- go(m); for (a in list(c(10, 1, 1), c(1, .01, 1), c(1, 1, 10), c(1, 1, 1 / 128), c(1e-4, 1e-4, 1e4))) ok <- ok && max(abs(go(m, a[1], a[2], a[3]) / z - 1)) < 1e-5
    w <- go(m, ord = 2:1); ok <- ok && max(abs(w[c(2, 1, 4, 3)] / z[1:4] - 1)) < 1e-5 && max(abs(w[c(11, 13, 12)] / z[11:13] - 1)) < 1e-5
    p <- go(m, robust = "plain"); k <- suppressWarnings(MendelianRandomization::mr_mvgmm(MendelianRandomization::mr_mvinput(bx = as.matrix(m[, c("beta_x_1", "beta_x_2")]), bxse = as.matrix(m[, c("se_x_1", "se_x_2")]), by = m$beta_y, byse = m$se_y), nx = c(1e5, 1e5), ny = 1e5, cor.x = diag(2), robust = FALSE))
    ok <- ok && abs(Q(m, p[1:2]) / p[11] - 1) < 1e-8 && p[11] <= k@Heter.Stat[1] * (1 + 1e-9) && abs(Q(m, k@Estimate) / k@Heter.Stat[1] - 1) < 1e-6 && all(vapply(list(c(1, 0), c(-1, 0), c(0, 1), c(0, -1)), function(h) Q(m, p[1:2] + 1e-3 * h * p[3:4]) > p[11] * (1 - 1e-12), TRUE))
    if (d == 1) ok <- ok && max(abs(p[1:2] - k@Estimate) / p[3:4]) < .1 && max(abs(p[3:4] / k@StdError - 1)) < .01 }
  ok && grepl("its conditional F|conditional F could be wrong", RESULT_FAULTS$mvgmm$why) && identical(RESULT_FAULTS$mvgmm$before, "1.1.3") && identical(ad$adapter_version, "1.1.3") })
expect("Round 138 A-595: a refused studies folder is explained without a code word, and the typed folder stays in the field", {
  m <- tryCatch(settings_set("studies_root", "/Users/a/ownCloud/MR Studio"), error = function(e) conditionMessage(e))
  o <- r118_node(sprintf(r"---(var S = { editFolder: true, folderErr: null, folderTyped: '/Users/a/ownCloud/MR Studio', root: '/old' }, nativePath = (x) => x;
eval(grab('folderCtl')); eval(src.indexOf('function folderWhy') > 0 ? grab('folderWhy') : 'function folderWhy(t) { return t; }'); S.folderErr = folderWhy(%s); console.log(S.folderErr); console.log(/value="\/Users\/a\/ownCloud\/MR Studio"/.test(folderCtl()));)---", jsonlite::toJSON(m, auto_unbox = TRUE)))
  is.null(o) || identical(o, c("The studies folder was not changed. The folder you typed is synchronised by a cloud service (ownCloud). Choose a folder on this computer that is not synchronised.", "true")) })
expect("Round 138 A-592, A-594: a long study name stays inside its card on Home, and the time estimate of the cML methods grows with the number of variants as measured", {
  o <- r118_node(r"---(eval(grab('methodBase')); const near = (a, b, f) => a > b / f && a < b * f;
console.log([near(methodBase('cml', 12, 1), 24, 1.3), near(methodBase('cml', 30, 1), 60, 1.3), near(methodBase('cml', 1000, 1), 8700, 1.3), near(methodBase('mvcml', 200, 2), 1170, 1.3), near(methodBase('mvcml', 400, 2), 6425, 1.3)].join(' '));
console.log((src.match(/overflow-wrap:anywhere[^"]*">' \+ esc\(stTitle\((s|last)\.name\)\)/g) || []).length);)---")
  is.null(o) || identical(o, c("true true true true true", "2")) })
expect("Round 138 A-584: a package and its capsule show neither the home folder nor the user name or the time zone of the computer; the files of the study stay as they are and every checksum is right", {
  h <- studio_new("Round 138 private"); on.exit(DBI::dbDisconnect(h$con)); p <- demo_input("expA", "outA"); r <- studio_run(h, p$exposure_label, p$outcome_label, p$input, "ivw_mre", idx = 1L)
  ui_state_set(h$con, "pairs", list(list(ex = "expA", out = "outA", exName = p$exposure_label, outName = p$outcome_label, folder = r$pair_folder, methods = list("ivw_mre"), ci = 0.95, pthr = 5e-8, simulated = TRUE, ledger = p$ledger)))
  hm <- normalizePath("~", winslash = "/"); pd <- file.path(h$dir, "03_pairs", r$pair_folder); ld <- file.path(h$dir, "04_across_pairs", "ldsc"); dir.create(ld, recursive = TRUE); s1 <- file.path(ld, paste0(r$pair_folder, ".R"))
  writeLines(c(sprintf("LD_SCORES <- \"%s/refs/eur_w_ld_chr\"", hm), "x <- 1"), s1); writeLines(c(sprintf("This run is saved in: %s/09_verification", pd), "done"), file.path(pd, "04_tables", "note.txt")); con <- file.path(pd, "03_console", "run_all_console.txt")
  cat(c("", sprintf("BLAS: %s/lib/libRblas.dylib", hm), "time zone: Asia/Somewhere", "tzcode source: internal", "last line"), file = con, sep = "\n", append = TRUE); b <- tools::md5sum(c(s1, con))
  k <- build_package(h, c("scripts", "capsule")); pk <- k$dir %||% dirname(grep("README[.]txt$", list.files(h$dir, recursive = TRUE, full.names = TRUE), value = TRUE)[1]); z <- tempfile("cap"); dir.create(z); utils::unzip(file.path(pk, "reproducibility_capsule.zip"), exdir = z)
  f <- c(list.files(pk, "[.](R|txt|log|json|csv|md|html|Rproj)$", recursive = TRUE, full.names = TRUE), list.files(z, "[.](R|txt|log|json|csv|md|html|Rproj)$", recursive = TRUE, full.names = TRUE)); g <- function(w) f[vapply(f, function(i) any(grepl(w, readLines(i, warn = FALSE), fixed = TRUE, useBytes = TRUE)), TRUE)]
  q <- list.files(pk, paste0("^", r$pair_folder, "[.]R$"), recursive = TRUE, full.names = TRUE); cs <- readLines(file.path(z, "SHA256SUMS.txt")); ok <- vapply(strsplit(cs[nzchar(cs)], "  ", fixed = TRUE), function(s) identical(sha256_file(file.path(z, s[2])), s[1]), TRUE)
  length(f) > 20L && !length(g(hm)) && !length(g("Asia/Somewhere")) && length(q) == 1L && grepl("~/refs/eur_w_ld_chr", readLines(q)[1], fixed = TRUE) && length(g("This run is saved in: (study folder)")) == 2L && length(g("last line")) == 2L && length(ok) > 10L && all(ok) && identical(b, tools::md5sum(c(s1, con))) })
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
expect("Round 138 A-586: the signed link of a complete GWAS is in no file of the Data library; the job still gets it", {
  rt <- tempfile("root138"); dir.create(file.path(rt, "Data library"), recursive = TRUE); got <- NULL; old <- rscript_background; on.exit(assign("rscript_background", old, envir = globalenv())); assign("rscript_background", function(args, log = NULL, vars = list()) { got <<- vars; invisible(0L) }, envir = globalenv())
  u <- "https://example.org/x.vcf.gz?signature=r138madeup"; try(fullgwas_job_start(list(key = "ieu-a-138", mode = "opengwas", url = u, bytes = 10, name = "x138", source = list(id = "ieu-a-138")), rt), silent = TRUE)
  f <- list.files(rt, recursive = TRUE, all.files = TRUE, full.names = TRUE); length(f) >= 1L && !any(vapply(f, function(i) any(grepl("r138madeup", readLines(i, warn = FALSE), fixed = TRUE)), TRUE)) && identical(got$MRGUI_FULLGWAS_LINK, u) && any(grepl("MRGUI_FULLGWAS_LINK", deparse(fullgwas_job_run), fixed = TRUE)) })
expect("Round 138 A-587: offline mode also holds for the reference files and for PubMed; a file of your own can still be installed", {
  o <- settings_read()$offline; on.exit(settings_set("offline", isTRUE(o))); settings_set("offline", TRUE); w <- function(x) { r <- tryCatch({ force(x); "" }, error = function(e) conditionMessage(e)); grepl("Offline mode is on in Settings", r, fixed = TRUE) }; d <- tempfile("ref138")
  a <- c(w(ld_panel_download_start("EUR", dir = d)), w(ldsc_fetch_start(d)), w(lhcmr_fetch_start(d)), !w(ld_panel_download_start("EUR", dir = d, local_file = tempfile())), !dir.exists(d)); pb <- paste(deparse(pubmed_cite), collapse = " ")
  all(a) && regexpr("offline", pb) > 0 && regexpr("offline", pb) < regexpr("esummary", pb) })
expect("Round 138 A-571, A-572: the scatter plot on Results leaves room for its longest tick number, and a refused file is not shown as still being checked", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); p <- function(x) grepl(x, js, fixed = TRUE)
  p("PL = Math.max(54, 24 + 6.1 * Math.max(...TY.map((v) => tickTxt(v, TY).length)))") && !p("const PL = 54, PB = 36") && p("else if (!R && I.refused) body =") && p("S.imp.busy = false; S.imp.refused = true;") && p("I.report = null; I.refused = false; renderTop(); send('import_check'") })
expect("Round 138 A-577: a power is never written as 100% or 0%, in the sentence and on the card", {
  b <- list(ncp = 30, N = 5e5, r2xz = .01, calculator = "continuous", n_needed = 1000, power_target = .8); t <- function(x, ...) power_text(c(b, list(power = x), list(...)), .05, "a causal effect of 0.1 SD")
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("power was above 99% (", t(.99962), fixed = TRUE) && grepl("power was 99% (", t(.991), fixed = TRUE) && grepl("power was 80% (", t(.8), fixed = TRUE) && grepl("power was below 1% (", t(.001), fixed = TRUE) && grepl("gives above 99%", t(.8, power_mrnd = .9999), fixed = TRUE) && grepl("r.power > 0.995 ? 'above 99'", js, fixed = TRUE) })
expect("Round 138 A-583: the list of studies names the datasets that were ticked before any pair was made", {
  h <- studio_new("Round 138 draft"); on.exit(try(DBI::dbDisconnect(h$con), silent = TRUE)); a <- study_facts(h$dir); ui_state_set(h$con, "sel_open", list(kind = "basic", ex = list("expA"), out = list("lib:Y capital"), med = list(), revp = "")); rm(list = intersect(h$dir, ls(.FACTS_CACHE, all.names = TRUE)), envir = .FACTS_CACHE)
  b <- study_facts(h$dir); ui_state_set(h$con, "design", list(list(ex = "expB", out = "outA", exName = "Simulated exposure B", outName = "Simulated outcome A"))); rm(list = intersect(h$dir, ls(.FACTS_CACHE, all.names = TRUE)), envir = .FACTS_CACHE); c1 <- study_facts(h$dir)
  !length(a$exposures) && identical(unlist(b$exposures), "Simulated exposure A") && identical(unlist(b$outcomes), "Y capital") && identical(as.integer(b$planned), 0L) && identical(unlist(c1$exposures), "Simulated exposure B") && identical(unlist(c1$outcomes), "Simulated outcome A") })
expect("Round 138 A-588: the guide lists every internet address that the code contacts, and the screens say where a download comes from and where a token goes", {
  rd <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"); gd <- file.path(args_dir, "..", "..", "docs", "USER_GUIDE.md"); g <- if (file.exists(gd)) rd(gd) else ""; g <- sub("\n## Troubleshooting.*", "", sub(".*\n## What MR Studio sends to the internet", "", g)); js <- rd(file.path(args_dir, "ui", "studio.js"))
  fs <- setdiff(list.files(args_dir, pattern = "[.]R$", full.names = TRUE), list.files(args_dir, pattern = "^test", full.names = TRUE)); z <- unlist(lapply(fs, function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[!grepl("^\\s*#", x)] }))
  hs <- unique(sub("^https?://", "", unlist(regmatches(z, gregexpr("https?://[A-Za-z0-9.-]+[.][a-z]{2,}", z))))); known <- c("api.opengwas.io", "rest.ensembl.org", "grch37.rest.ensembl.org", "www.ebi.ac.uk", "ldlink.nih.gov", "api.epigraphdb.org", "eutils.ncbi.nlm.nih.gov", "fileserve.mrcieu.ac.uk", "zenodo.org", "drive.usercontent.google.com")
  quiet <- c("doi.org", "github.com", "pubmed.ncbi.nlm.nih.gov", "schemas.openxmlformats.org", "www.w3.org", "purl.org", "purl.obolibrary.org", "www.nealelab.is", "journals.plos.org", "jamanetwork.com", "www.nature.com", "s3.amazonaws.com", "ftp.ensembl.org", "cloud.r-project.org", "cran.r-project.org", "schemas.microsoft.com", "www.R-project.org")
  new <- setdiff(hs, c(known, quiet)); if (length(new)) cat("   addresses without a place in the list:", new, "\n")
  nchar(g) > 2000L && all(vapply(c(known, "cloud.r-project.org"), grepl, TRUE, g, fixed = TRUE)) && !length(new) && grepl("(34 MB, from Zenodo)", js, fixed = TRUE) && grepl("Google Drive)", js, fixed = TRUE) && grepl("It is sent only to api.opengwas.io", js, fixed = TRUE) && grepl("It is sent only to LDlink", js, fixed = TRUE) })
expect("Round 138 A-589: a message on the screen shows neither a token nor the home folder; the lab download and the verification report name no account and no folder", {
  on.exit(ldlink_token_set(NULL)); ldlink_token_set("r138madeuptoken"); hm <- normalizePath("~", winslash = "/"); tk <- paste0("eyJ", strrep("a", 20), ".", strrep("b", 20), ".", strrep("c", 20)); m <- if (exists("msg_clean", mode = "function")) msg_clean(c(paste0("cannot open ", hm, "/x/y.csv"), paste("Bearer", tk), "token=r138madeuptoken", "A plain message.")) else ""
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); bg <- paste(deparse(bg_job_run), collapse = "\n"); d <- file.path(studies_root(), "Round 138 lab"); dir.create(d); writeLines("x", file.path(d, "a.txt")); ow <- NULL
  if (exists("lab_tar_flags", mode = "function") && nzchar(Sys.which("tar"))) { o <- tempfile(fileext = ".tar"); old <- setwd(dirname(d)); system2(Sys.which("tar"), c(lab_tar_flags(), "-cf", shQuote(o), "--", shQuote(basename(d))), env = if (.Platform$OS.type == "unix") "COPYFILE_DISABLE=1" else character()); setwd(old); r <- readBin(o, "raw", 1e5); hd <- r[266:329]; ow <- rawToChar(hd[hd != 0]); id <- rawToChar(r[109:115]) }
  unlink(d, recursive = TRUE); v <- verify_write(list(path = file.path(studies_root(), "My package"), kind = "package"), data.frame(a = 1), data.frame(a = 1), data.frame(a = 1), "ok", out_root = tempfile("vr138")); vh <- paste(readLines(file.path(v, "verification_report.html"), warn = FALSE), collapse = " ")
  length(m) == 4L && identical(m[1], "cannot open ~/x/y.csv") && !grepl(tk, m[2], fixed = TRUE) && !grepl("r138madeup", m[3]) && identical(m[4], "A plain message.") && grepl("msg = msg_clean(conditionMessage(e))", ap, fixed = TRUE) && grepl("msg <- msg_clean(msg)", ap, fixed = TRUE) && grepl("msg_clean(conditionMessage(e))", bg, fixed = TRUE) &&
    (is.null(ow) || (!grepl(Sys.info()[["user"]], ow, fixed = TRUE) && grepl("^0+$", trimws(id)))) && !is.null(ow) && grepl("Checked: My package (", vh, fixed = TRUE) && !grepl(studies_root(), vh, fixed = TRUE) })
expect("Round 137 A-579: the methods whose R packages compare with absolute numbers give the same result whatever the units of the exposure and the outcome", {
  set.seed(11); k <- 40L; d <- data.frame(variant_id = sprintf("rs%d", 700000000 + seq_len(k)), ea = "A", oa = "G", beta_x = runif(k, .05, .15) * sample(c(-1, 1), k, TRUE), se_x = runif(k, .002, .004), eaf_x = .3, se_y = runif(k, .008, .02), eaf_y = .3, n_x = 1e5, n_y = 8e4, mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE)
  d$beta_y <- .3 * d$beta_x + rnorm(k, 0, .01) + rnorm(k, 0, d$se_y); d$p_x <- 2 * pnorm(-abs(d$beta_x / d$se_x)); d$p_y <- 2 * pnorm(-abs(d$beta_y / d$se_y)); AD <- param_adapters(); ld <- diag(k); dimnames(ld) <- list(d$variant_id, d$variant_id)
  n <- 30L; B <- sapply(1:2, function(j) { b <- rnorm(n, 0, .01); i <- seq_len(15L) + 15L * (j - 1L); b[i] <- runif(15L, .05, .12); b }); m <- data.frame(variant_id = sprintf("rs%d", 710000000 + seq_len(n)), ea = "A", oa = "G", beta_x_1 = B[, 1], se_x_1 = .004, n_x_1 = 1e5, beta_x_2 = B[, 2], se_x_2 = .004, n_x_2 = 1e5, se_y = .012, n_y = 1e5, mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE)
  m$beta_y <- drop(B %*% c(.3, -.1)) + rnorm(n, 0, .015)
  one <- function(id, fx, fy) { a <- AD[[id]]; mv <- grepl("^multi", a$input_kind); e <- if (mv) m else d; for (v in grep("^(beta|se)_x", names(e), value = TRUE)) e[[v]] <- e[[v]] * fx; e$beta_y <- e$beta_y * fy; e$se_y <- e$se_y * fy
    sm <- list(smn_nboot = 200L, wmn_nboot = 200L, nboot = 200L, cml_pert = 50L, cml_starts = 3L, cml_pert_starts = 0L, mv_qhet_iter = 50L, gsmr_std = "no"); p <- resolve_params(a, sm[intersect(names(sm), names(a$params))])
    utils::capture.output(r <- suppressWarnings(a$run(list(data = e, ld = ld, exposure_id = if (mv) "x1|x2" else "x1", outcome_id = "y1", outcome_scale = "beta", exposure_scale = "beta"), p, list(seed = 7L)))); q <- r$estimates; cbind(q$estimate * fx / fy, q$se * fx / fy, q$ci_lower * fx / fy, q$ci_upper * fx / fy, log10(pmax(q$p, 1e-300))) }
  ids <- c("maxlik", "smode_nome", "wmode_nome", "mode", "smode", "bwmr", "mvgmm", "mvqhet", "cml", if (requireNamespace("gsmr2", quietly = TRUE)) "gsmr", if (requireNamespace("GRAPPLE", quietly = TRUE)) c("grapple", "mvgrapple"))
  bad <- character(); for (id in ids) { z <- one(id, 1, 1); for (f in list(c(1, 1e-6), c(1, 1e-9), c(1, 1e5), c(1e-5, 1))) { y <- tryCatch(one(id, f[1], f[2]), error = function(e) NULL); tol <- if (id %in% c("grapple", "mvgrapple", "mvqhet")) 5e-3 else 1e-3
    if (is.null(y) || any(dim(y) != dim(z)) || any(!is.finite(y)) || any(abs(y[, 2] / z[, 2] - 1) > tol) || any(abs(y[, c(1, 3, 4)] - z[, c(1, 3, 4)]) > tol * 4 * z[, 2]) || any(abs(y[, 5] - z[, 5]) > .05)) bad <- c(bad, sprintf("%s %g %g", id, f[1], f[2])) } }
  if (length(bad)) cat("other result in other units:", paste(bad, collapse = "; "), "\n")
  !length(bad) })
if (requireNamespace("mr.raps", quietly = TRUE)) expect("Round 137 A-578: MR-RAPS gives the same result whatever the unit of the outcome, with both functions of the package, and its script does the same", {
  set.seed(11); k <- 40L; d <- data.frame(variant_id = sprintf("rs%d", seq_len(k)), ea = "A", oa = "G", beta_x = runif(k, .05, .15) * sample(c(-1, 1), k, TRUE), se_x = runif(k, .002, .004), se_y = runif(k, .008, .02), mr_keep = TRUE, harmonise_action = "aligned", stringsAsFactors = FALSE)
  d$beta_y <- .3 * d$beta_x + rnorm(k, 0, .01) + rnorm(k, 0, d$se_y); ad <- param_adapters()$raps
  f <- function(s, fn, L = "huber") { e <- d; e$beta_y <- e$beta_y * s; e$se_y <- e$se_y * s; p <- resolve_params(ad, list(raps_function = fn, loss = L)); r <- suppressWarnings(ad$run(list(data = e, exposure_id = "x", outcome_id = "y", outcome_scale = "beta"), p, list(seed = 7L)))
    c(r$estimates$estimate / s, r$estimates$se / s, r$diagnostics$value[r$diagnostics$name == "raps_overdispersion"] / s^2, r$estimates$p) }
  same <- function(a, b, tol) isTRUE(all(abs(a[1:3] / b[1:3] - 1) < tol)) && abs(log10(a[4]) - log10(b[4])) < 0.05
  one <- vapply(c("mr.raps", "mr.raps.mle"), function(fn) { z <- f(1, fn); all(vapply(c(1e-9, 1e-6, 1e-4, 1e5), function(s) same(f(s, fn), z, 1e-3), TRUE)) }, TRUE)
  tk <- same(f(1e-6, "mr.raps.mle", "tukey"), f(1, "mr.raps.mle", "tukey"), 1e-3)
  sc <- paste(ad$emit_script(list(exposure_id = "x", outcome_id = "y", outcome_scale = "beta", exposure_scale = "beta", data_file = "a.xlsx", data_sheet = "raps", estimates_file = "e.csv", diagnostics_file = "d.csv"), resolve_params(ad, list()), 7L), collapse = "\n")
  was <- .raps_env$raps_run("mr.raps", d, "huber", TRUE); raw <- suppressWarnings({ utils::capture.output(q <- mr.raps::mr.raps(data.frame(beta.exposure = d$beta_x, beta.outcome = d$beta_y, se.exposure = d$se_x, se.outcome = d$se_y), diagnostics = FALSE, shrinkage = FALSE)); q })
  all(one) && tk && grepl("raps_fit <- function(fun, d, L, balanced, u)", sc, fixed = TRUE) && abs(was$b - raw$beta.hat) < 1e-9 && abs(was$se - raw$beta.se) < 1e-9 })
expect("Round 137 A-574: the power sentence names its pair when the study has several, and a power of a pair that left the study is not reported", {
  h <- studio_new("Power of one pair"); tx <- "Statistical power was calculated as by Brion et al. (mRnd; continuous, two-stage least squares) for a causal effect of 0.1 SD at alpha 0.05: with N = 80,000, power was 100%."
  ui_state_set(h$con, "power", list(exposure = "file X", outcome = "file Y", text = tx, power = 1, n_needed = 5372, ex_id = "lib:X", out_id = "lib:Y"))
  pr <- function(e, o) list(ex = paste0("lib:", e), out = paste0("lib:", o), exName = paste("Trait", e), outName = paste("Trait", o)); mv <- list(mv = TRUE, ex = list("lib:X", "lib:Z"), out = "lib:Y", exName = "X + Z", outName = "Trait Y")
  a <- .power_now(h, list(pr("X", "Y"))); b <- .power_now(h, list(pr("X", "Z"), pr("X", "Y"))); g <- .power_now(h, list(pr("X", "Z"), pr("Z", "Y"))); m <- .power_now(h, list(mv, pr("Z", "Y")))
  ui_state_set(h$con, "power", list(exposure = "file X", outcome = "file Y", text = tx, power = 1, n_needed = 5372)); o <- .power_now(h, list(pr("X", "Z"), pr("X", "Y"))); DBI::dbDisconnect(h$con)
  ap <- paste(readLines(file.path(args_dir, "app.R"), warn = FALSE), collapse = "\n"); src <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE), collapse = "\n")
  identical(a$text, tx) && startsWith(b$text, "Statistical power for the effect of Trait X on Trait Y was calculated as by Brion") && is.null(g$text) && startsWith(m$text, "Statistical power for the effect of file X on file Y was ") && startsWith(o$text, "Statistical power for the effect of file X on file Y was ") &&
    grepl("[Brion 2013]", .power_cited(b$text), fixed = TRUE) && grepl("r$ex_id <- a$ex; r$out_id <- a$out", ap, fixed = TRUE) && lengths(regmatches(src, gregexpr("ui_state_get(h$con, \"power\")", src, fixed = TRUE))) == 1L })
if (nzchar(Sys.which("node"))) expect("Round 137 A-574, A-576: the power box shows a result only for its own pair, and a new study starts with the plan switch off", {
  o <- r118_node(r"---(var S = {}, INP = '', esc = (x) => String(x), fx = (v, k) => Number(v).toFixed(k), dsX = (x) => x.exposure, dsY = (x) => x.outcome, unitOf = () => 'SD', unitIn = () => '', perUnit = () => '';
    eval(grab('powerBox')); S.facts = [{ exposure: 'X', outcome: 'Y', ex_id: 'x', out_id: 'y', scale: 'beta' }, { exposure: 'X', outcome: 'Z', ex_id: 'x', out_id: 'z', scale: 'beta' }];
    const res = { power: 1, ncp: 111, f: 8739, n_needed: 5372, power_target: 0.8, text: 'MARK', ex_id: 'x', out_id: 'y' }, see = (i, r) => { S.pw = { i: i, effect: '0.1', bols: '', alpha: '0.05', target: '0.8', res: r }; return powerBox().indexOf('MARK') >= 0; };
    console.log(JSON.stringify([see(0, res), see(1, res), see(1, Object.assign({}, res, { out_id: 'z' })), src.indexOf("S.err = null; S.prereg = false; freshSettings(); go('question')") > 0, src.indexOf("e.target.id !== 'pw_i'") > 0]));)---")
  identical(jsonlite::fromJSON(utils::tail(o, 1)), c(TRUE, FALSE, TRUE, TRUE, TRUE)) })
local({
  e <- new.env(parent = globalenv()); eval(parse(text = RAPS_LINES), e)
  set.seed(593); k <- 40L; x <- runif(k, .03, .12); d <- data.frame(beta_x = x, se_x = .005, beta_y = .3 * x + rnorm(k, 0, .012), se_y = .01)
  f <- function(d, L = "huber") e$raps_run("mr.raps", d, L, TRUE); a <- f(d)
  b <- lapply(c(1e-2, 1e-4, 1e3, 1e5), function(z) { q <- f(transform(d, beta_x = beta_x * z, se_x = se_x * z)); c(q$b * z / a$b - 1, q$se * z / a$se - 1, q$tau2 / a$tau2 - 1, as.numeric(!identical(q$w, a$w))) })
  expect("Round 139 A-593: MR-RAPS with the exposure in very small or large units gives the same result, without a warning that it did not converge", !any(grepl("converge", a$w)) && all(abs(unlist(lapply(b, `[`, 1:3))) < 1e-6) && all(vapply(b, `[`, 0, 4) == 0)) })
expect("Round 138 A-596: a method window closed with a key while the cursor is in a field leaves the page where it was", {
  o <- r118_node(r"---(const fld = { tagName: 'INPUT', blurred: 0, blur() { this.blurred++; document.activeElement = null; } }, raf = []; let Y = 120;
var S = { screen: 'methods', dialog: null }, document = { activeElement: fld }, requestAnimationFrame = (f) => raf.push(f);
var window = { scrollX: 0, get scrollY() { return Y; }, scrollTo(x, y) { Y = y; } };
const bg = { getAttribute: () => 'custom_close', click() { Y = 3000; } }, m = { closest: () => bg }; var $root = () => ({ querySelector: () => m });
if (src.indexOf('function pageStays') > 0) eval(grab('pageStays')); eval(grab('escClose'));
escClose(120); const now = Y; Y = 3000; while (raf.length) { raf.shift()(); } console.log(now, Y, fld.blurred);
S.screen = 'methods'; document.activeElement = fld; bg.click = () => { S.screen = 'run'; Y = 0; }; escClose(500); while (raf.length) raf.shift()(); console.log(Y);)---")
  is.null(o) || identical(o, c("120 120 1", "0")) })
expect("Round 138 A-597: after Escape, a click beside a window or a click inside it, the focus goes back to the button that opened it", {
  o <- r118_node(r"---(const i = src.indexOf('function onClick(e) {'), j = src.indexOf("lastTrig = { a: a, v: v };", i), body = src.slice(src.indexOf('{', i) + 1, j + 26);
globalThis.S = { themeMenu: false }; globalThis.render = () => {}; const f = new Function('e', body.replace(/lastTrig = /, 'globalThis.LT = '));
const el = (o) => { const x = { disabled: false, style: {}, classList: { contains: (c) => (o.cls || '') === c }, getAttribute: (k) => o[k] == null ? null : o[k] }; x.closest = (q) => q === '[data-a]' ? (o.up || x) : q === '[aria-modal]' ? (o.inside ? {} : null) : null; return x; };
const btn = el({ 'data-a': 'val_open', 'data-v': 'P01' }), bg = el({ 'data-a': 'val_close_bg', cls: 'modal-bg' }), txt = el({ inside: true, up: bg }), cl = el({ 'data-a': 'val_close', inside: true });
globalThis.LT = null; for (const t of [btn, bg, txt, cl]) { f({ target: t }); console.log(LT && LT.a, LT && LT.v); } f({ target: el({ 'data-a': 'pal_open' }) }); console.log(LT.a);)---")
  is.null(o) || identical(o, c(rep("val_open P01", 4), "pal_open")) })
expect("Round 138 A-598: a long name without spaces is wrapped inside every window, also in the list of removed studies", {
  css <- paste(readLines(file.path(args_dir, "ui", "studio.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  n <- function(p, x) { m <- gregexpr(p, x, perl = TRUE)[[1]]; if (m[1] < 0) 0L else length(m) }
  grepl(".modal-bg [aria-modal]{overflow-wrap:break-word}", css, fixed = TRUE) && n("class=\"modal-bg\"", js) >= 15L && n("class=\"modal-bg\"[^>]*><div role=\"(alert)?dialog\" aria-modal=\"true\"", js) == n("class=\"modal-bg\"", js) })
expect("Round 138 A-599: the window for a project opens with the cursor in the name box", {
  js <- paste(readLines(file.path(args_dir, "ui", "studio.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("<input id=\"pj_name\" data-focus ", js, fixed = TRUE) && grepl("querySelector('[data-focus]') || modal.querySelector('.cta", js, fixed = TRUE) })
expect("Round 138 A-600: a control that had the keyboard focus gets it back after the page is drawn again; after a click nothing is focused", {
  o <- r118_node(r"---(eval(grab('focKey')); eval(grab('focBack')); var focusId = null;
const mk = (a, v, vis) => ({ tagName: 'BUTTON', at: { 'data-a': a, 'data-v': v }, hasAttribute(n) { return this.at[n] != null; }, getAttribute(n) { return this.at[n]; }, matches: () => vis, focus() { document.activeElement = this; } });
const page = (L) => ({ L: L, contains: (e) => L.indexOf(e) >= 0, querySelectorAll: (q) => L.filter((e) => Object.keys(e.at).every((n) => q.indexOf('[' + n + '=') < 0 || q.indexOf('[' + n + '="' + e.at[n] + '"]') >= 0)) });
var document = { activeElement: null }; const show = () => console.log(document.activeElement ? document.activeElement.at['data-a'] + ' ' + document.activeElement.at['data-v'] : 'none');
const go = (vis, next, i) => { const r = page([mk('f', 'ALL', vis), mk('f', 'DONE', vis), mk('open', 'T1', vis)]), k = focKey(r, r.L[i]); document.activeElement = null; focBack(page(next), k, null); show(); };
go(true, [mk('f', 'ALL', true), mk('f', 'DONE', true)], 1); go(true, [mk('f', 'x', true), mk('f', 'y', true)], 1); go(true, [mk('f', 'x', true)], 1); go(false, [mk('f', 'ALL', true), mk('f', 'DONE', true)], 1);)---")
  is.null(o) || identical(o, c("f DONE", "f y", "none", "none")) })
expect("Round 138 A-601: in a question that deletes or stops something the harmless button has the focus, in every other message the main button", {
  o <- r118_node(r"---(eval(grab('vDialog')); var S = { dialog: { title: 'Delete?', body: 'x', danger: true, buttons: [{ label: 'Cancel', a: 'dialog_close' }, { label: 'Delete project', a: 'yes', primary: true, danger: true }] } };
const f = () => { const h = vDialog(), m = h.match(/<button[^>]*data-focus[^>]*>([^<]*)</g) || []; console.log(m.map((x) => x.replace(/.*>([^<]*)<$/, '$1')).join(',') || 'main'); };
f(); S.dialog = { title: 'Done', body: 'x', buttons: [{ label: 'Close', a: 'dialog_close' }, { label: 'Show folder', a: 'study_folder', primary: true }] }; f();)---")
  is.null(o) || identical(o, c("Cancel", "main")) })
expect("Round 139 A-602: a study that takes longer to open says so, a quick one and one that is no longer waited for do not", {
  o <- r118_node(r"---(let T = []; globalThis.setTimeout = (f, ms) => { T.push(f); return 1; }; let n = 0; const render = () => { n++; }, send = () => {}; var S = { _nav: 1 };
eval(grab('openStudy')); openStudy('Big one', 'results'); console.log(T.length, S.notice ? 'early' : 'quiet'); T.shift()(); console.log(S.notice.msg, n);
S.notice = null; S._opening = null; openStudy('B', ''); S._opening = null; T.shift()(); console.log(S.notice ? 'late' : 'quiet'); openStudy('C', ''); S._nav = 2; T.shift()(); console.log(S.notice ? 'late' : 'quiet');)---")
  is.null(o) || identical(o, c("1 quiet", "Opening the study \"Big one\". A study with many pairs takes some seconds. 1", "quiet", "quiet")) })
local({
  ad <- param_adapters()$egger_rob; go <- function(b, s, sy, k = 12L) { set.seed(603); x <- seq(.05, .15, length.out = k); y <- b * x + rnorm(k, 0, sy)
    d <- data.frame(variant_id = sprintf("1:%d:A:G", seq_len(k) * 1000), ea = "A", oa = "G", beta_x = x, se_x = .003, eaf_x = .3, beta_y = y, se_y = s, eaf_y = .3, p_x = 1e-9, p_y = .01, n_x = 1e5, n_y = 1e5, harmonise_action = "aligned", mr_keep = TRUE)
    f <- tempfile("p603-"); dir.create(f); i <- materialise_pair(f, list(list(adapter = ad, input = list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = "beta", data = d), params = list())), 1L)
    invisible(utils::capture.output(run_in_dir(f, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i$egger_rob$script_file), envir = new.env(parent = globalenv())))))))
    r <- read_method_results(f, "egger_rob"); set.seed(1); p <- suppressWarnings(MendelianRandomization::mr_egger(MendelianRandomization::mr_input(x, d$se_x, y, d$se_y), robust = TRUE, penalized = TRUE)); list(e = r$estimates[r$estimates$estimand == "causal_effect", ], g = r$diagnostics, p = p, f = f) }
  tl <- function(b, s) 2 * stats::pnorm(-abs(b / s)); a <- go(.5, .005, .005); w <- go(.1, .01, .01); z <- abs(a$e$estimate / a$e$se)
  expect("Round 139 A-603: a very small P value of robust MR-Egger is the P of its estimate and standard error, not 0", z > 8.3 && z < 37 && a$p@Pvalue.Est == 0 && a$e$p > 0 && abs(a$e$p / tl(a$e$estimate, a$e$se) - 1) < 1e-10)
  expect("Round 139 A-603: an ordinary P value of robust MR-Egger and of its intercept is still that of the package", w$e$p > 1e-6 && abs(w$e$p / w$p@Pvalue.Est - 1) < 1e-6 && abs(w$g$p[w$g$name == "egger_rob_intercept"] / w$p@Pvalue.Int - 1) < 1e-6)
  old <- function(p, v) { s <- Sys.glob(file.path(a$f, "02_scripts", "*egger_rob.R")); L <- readLines(s); i <- grep("^# Method +:", L)[1]; L[i] <- sub("egger_rob [0-9.]+", paste("egger_rob", v), L[i]); writeLines(L, s); q <- file.path(a$f, "04_tables", "egger_rob_estimates.csv"); d <- utils::read.csv(q); d$p <- p; utils::write.csv(d, q, row.names = FALSE); outdated_results(a$f, "egger_rob") }
  t1 <- old(0, "1.1.2"); t2 <- old(tl(a$e$estimate, a$e$se), "1.1.2"); t3 <- old(0, "1.1.3")
  expect("Round 139 A-603: a saved result with a P value that was rounded off is marked as outdated, others are not", length(t1$notes) == 1L && grepl("^OUTDATED.*rounds a very small P value off", t1$notes[[1]]$text) && is.null(t2) && is.null(t3)) })
expect("Round 139 A-604: the Methods text and the user guide say that PPMR depends on the coding of the alleles, and the guide says how the conditional F of MVMR GMM is found", {
  r <- paste(readLines(file.path(args_dir, "report_core.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); g <- gsub("[[:space:]]+", " ", paste(readLines(file.path(args_dir, "..", "..", "docs", "USER_GUIDE.md"), warn = FALSE, encoding = "UTF-8"), collapse = " "))
  grepl("its result can therefore depend on which allele of a variant is the effect allele", r, fixed = TRUE) && grepl("its result can change when some variants are coded for the other allele", g, fixed = TRUE) && grepl("The conditional F that MVMR GMM reports is calculated at its own final solution", g, fixed = TRUE) })
local({
  nt <- function(est, dg, v, ...) method_notes(est, dg, v, ...)
  e1 <- function(nm, b, s, n) list(list(method_name = nm, estimand = "causal_effect", estimate = b, se = s, ci_lower = b - 2 * s, ci_upper = b + 2 * s, n_ivs_used = n))
  v <- data.frame(variant_id = paste0("rs", 1:9), beta_x = .1, beta_y = c(rep(.05, 8), .5), se_y = .02, mr_keep = TRUE); fe <- .02 / (.1 * sqrt(9)); fo <- .02 / (.1 * sqrt(8))
  dg <- function(q, out = character()) list(radial = list(list(name = "radial_q", value = q, df = 8)), presso = list(list(name = "presso_outliers", value = length(out), note = paste(out, collapse = ";"))))
  tx <- function(z) paste(vapply(z, function(x) if (grepl("narrower than that of a fixed-effect", x$text)) paste(x$method_name, x$text, sep = ": ") else "", ""), collapse = "")
  a <- tx(nt(list(radial = e1("Radial IVW", .5, fe / 2, 9)), dg(2), v)); b <- tx(nt(list(radial = e1("Radial IVW", .5, fe, 9)), dg(8), v))
  d <- tx(nt(list(presso = e1("MR-PRESSO", .5, .3 * fo, 8), radial = e1("Radial IVW", .5, fe / 2, 9)), dg(2, "rs9"), v)); f <- tx(nt(list(presso = e1("MR-PRESSO", .5, fo, 8)), dg(20, "rs9"), v))
  expect("Round 140 A-605: MR-PRESSO and the radial methods say when their interval is narrower than a fixed-effect one, in one sentence, and say nothing otherwise",
    grepl("^Radial IVW: .*is 50% of the fixed-effect one", a) && !nzchar(b) && grepl("^MR-PRESSO and Radial IVW: .*is 30% and 50% of the fixed-effect one, in this order", d) && !nzchar(f)) })
if (requireNamespace("mrclust", quietly = TRUE)) local({
  ad <- param_adapters()$mrclust; one <- function(r) { g <- function(n) sum(r$diagnostics$value[r$diagnostics$name == n]); c(sum(r$diagnostics$df[grepl("^mrclust_cluster_", r$diagnostics$name)]), g("mrclust_null"), g("mrclust_junk"), g("mrclust_unassigned")) }
  go <- function(th, ...) { k <- length(th); x <- seq(.05, .15, length.out = k); d <- data.frame(variant_id = paste0("rs", seq_len(k)), beta_x = x, se_x = .003, beta_y = th * x, se_y = .004, mr_keep = TRUE)
    list(d = d, r = ad$run(list(data = d, exposure_id = "x", outcome_id = "y", outcome_scale = "beta"), resolve_params(ad, list(...)), list(seed = 606L))) }
  set.seed(606); L <- list(go(c(rnorm(12, .5, .05), rnorm(8, 0, .05), 4, -3)), go(c(rnorm(14, .15, .05), rnorm(12, 0, .05), rnorm(3, .07, .02))), go(c(.5, .52, 0, .01, -.01)), go(rnorm(20, .3, .04)), go(c(rnorm(12, .5, .05), rnorm(8, 0, .05)), mc_prob = .95, mc_min = 9L))
  n <- lapply(L, function(x) one(x$r)); ok <- vapply(seq_along(L), function(i) sum(n[[i]]) == nrow(L[[i]]$d), TRUE)
  ids <- function(r) unlist(strsplit(stats::na.omit(r$diagnostics$note[grepl("^mrclust_(cluster_|null|junk)", r$diagnostics$name)]), ";", fixed = TRUE))
  expect("Round 140 A-606: MR-Clust counts each variant once, as in a cluster, in the null cluster, in the junk cluster or as not assigned", all(ok) && any(vapply(n, function(x) x[4] > 0, TRUE)) && any(vapply(n, function(x) x[2] > 0, TRUE)) && all(vapply(L, function(x) !anyDuplicated(ids(x$r)), TRUE)))
  f <- tempfile("p606-"); dir.create(f); d <- L[[3]]$d; d <- data.frame(d, ea = "A", oa = "G", eaf_x = .3, eaf_y = .3, p_x = 1e-9, p_y = .01, n_x = 1e5, n_y = 1e5, harmonise_action = "aligned")
  i <- materialise_pair(f, list(list(adapter = ad, input = list(kind = "pair_iv", exposure_id = "x", outcome_id = "y", outcome_scale = "beta", data = d), params = list())), 1L)
  invisible(utils::capture.output(run_in_dir(f, suppressWarnings(suppressMessages(sys.source(file.path("02_scripts", i$mrclust$script_file), envir = new.env(parent = globalenv())))))))
  old <- function(ver, add) { s <- Sys.glob(file.path(f, "02_scripts", "*mrclust.R")); l <- readLines(s); k <- grep("^# Method +:", l)[1]; l[k] <- sub("mrclust [0-9.]+", paste("mrclust", ver), l[k]); writeLines(l, s); p <- file.path(f, "04_tables", "mrclust_diagnostics.csv"); q <- utils::read.csv(p, stringsAsFactors = FALSE); q$value[q$name == "mrclust_null"] <- q$value[q$name == "mrclust_null"] + add; utils::write.csv(q, p, row.names = FALSE); outdated_results(f, "mrclust") }
  a <- old("1.1.2", 0); b <- old("1.1.2", 2); w <- old("1.1.3", 0)
  expect("Round 140 A-606: a saved result in which MR-Clust counted variants twice is marked as outdated, others are not", is.null(a) && length(b$notes) == 1L && grepl("^OUTDATED.*add up to too many variants", b$notes[[1]]$text) && is.null(w)) })
local({
  e1 <- function(nm, b, s) list(list(method_name = nm, estimand = "causal_effect", estimate = b, se = s, ci_lower = b - 2 * s, ci_upper = b + 2 * s, n_ivs_used = 9))
  con <- c("=== 01_robust_ivw.R ===", "Warning message:", "In lmrob.S(x, y) : S refinements did not converge", "FAILED : subscript out of bounds")
  est <- list(robust_ivw = list(), presso = e1("MR-PRESSO", .5, .05)); dg <- list(presso = list(list(name = "presso_raw_estimate", value = .5, note = "every variant was called an outlier, so there is no corrected estimate")))
  z <- tryCatch(method_notes(est, dg, NULL, list(), con), error = function(e) list())
  expect("Round 140 A-607: a method that failed after a warning of its package does not take away the remarks on the other methods", "robust_ivw" %in% names(.console_warnings(con)) && length(z) == 1L && grepl("do not use this estimate", z[[1]]$text, fixed = TRUE))
  h <- studio_new("Round 140 notes"); on.exit(DBI::dbDisconnect(h$con)); p <- pair_input("expA", "outA"); r <- studio_run(h, p$exposure_label, p$outcome_label, p$input, "ivw_mre", idx = 1L)
  keep <- method_notes; on.exit(assign("method_notes", keep, envir = environment(pair_payload)), add = TRUE); assign("method_notes", function(...) stop("made up fault"), envir = environment(pair_payload)); q <- pair_payload(h$dir, r$pair_folder)$method_notes
  expect("Round 140 A-607: when the remarks on the results cannot be made, this is said and not passed over", length(q) == 1L && grepl("could not be made (made up fault)", q[[1]]$text, fixed = TRUE)) })
if (nzchar(Sys.which("node"))) local({
  o <- r118_node(r"---(const line = (p, k) => { const i = src.indexOf(p); return src.slice(src.lastIndexOf('\n', i) + 1, src.indexOf('\n', i)); };
const V = (c) => { try { (0, eval)(c.replace(/^const /gm, 'var ')); } catch (e) { console.log('ERR ' + e.message); } };
global.esc = esc; global.MCOL = {}; global.MSHORT = (m) => ({ egger: 'MR-Egger', ivw_mre: 'IVW', wm: 'Weighted median', presso: 'MR-PRESSO', hetpen: 'HetPen' })[m] || m; global.fpr = (p) => String(p); global.pEq = (p) => '= ' + p; global.orF = (x) => String(x); global.S = {}; global.ciL = () => '95% CI';
if (src.indexOf('const has = (x) => x != null') > 0) V(line('const has = (x) => x != null'));
V(line('const fxDig = ') || ''); V(line('const fx = ')); V(line('const ciN = '));
['causal', 'eggerIc', 'tabDig', 'niceTicks', 'tickTxt', 'pairLevel', 'forest'].forEach((n) => { if (src.indexOf('function ' + n + '(') >= 0) V(grab(n)); });
const E = (m, b, lo, hi, p, k) => ({ method: m, estimand: k || 'causal_effect', estimate: b, se: b == null ? null : 0.1, ci_lower: lo, ci_upper: hi, p: p, scale: 'beta', n_ivs_used: b == null ? null : 10 });
const bad = { estimates: [E('ivw_mre', 0.3, 0.1, 0.5, 0.01), E('wm', 0.25, 0.05, 0.45, 0.02), E('hetpen', 0.28, 0.1, 0.4, null), E('egger', null, null, null, null), E('egger', null, null, null, null, 'pleiotropy_intercept')] };
const ok = { estimates: [E('ivw_mre', 0.3, 0.1, 0.5, 0.01), E('egger', 0.2, 0.1, 0.3, 0.03), E('egger', 0.04, 0.01, 0.07, 0.01, 'pleiotropy_intercept')] };
const f = forest(bad).replace(/<[^>]+>/g, '|'), g = forest(ok).replace(/<[^>]+>/g, '|');
console.log('FOREST', /\|0\.000\|/.test(f), /MR-Egger ran but gave no estimate for these variants, so it is not drawn/.test(f), /no estimate/.test(g), f.indexOf('HetPen') > 0);
const ic = line("const ce = causal(pay), iv = ce.find("), tl = line("tile('Heterogeneity'");
const say = (pay) => { const pair = {}, seP = () => ''; const r = new Function('pay', 'pair', ic + '\nconst i = ' + "ic;\nconst het = false, tile = (a, b, c) => a + b + c;\nreturn " + tl.trim().replace(/\+\s*$/, '') + ");"); return r(pay, pair).replace(/<[^>]+>/g, '|'); };
let a = '', b = ''; try { a = say(bad); b = say(ok); } catch (e) { console.log('ERR say ' + e.message); }
console.log('TILE', /directional pleiotropy suggested/.test(a), /MR-Egger intercept/.test(a), /directional pleiotropy suggested/.test(b));
const ln = ['const nullIv = !!iv', 'const same = iv ?', 'const reps = iv &&', 'const oth = ce.filter', 'const sameO = iv ?'].map((x) => line(x)).join('\n');
const cnt = new Function('pay', ic + '\n' + ln + '\nreturn sameO + "/" + oth.length + "/" + sigO;');
const nul = { estimates: [E('ivw_mre', 0.1, -0.1, 0.3, 0.3), E('wm', 0.1, -0.1, 0.3, 0.3), E('egger', null, null, null, null)] };
console.log('COUNT', cnt(bad), cnt(nul), cnt(ok)); )---")
  get <- function(k) sub(paste0("^", k, " "), "", grep(paste0("^", k, " "), o, value = TRUE))
  if (!any(grepl("^COUNT", o))) cat(utils::head(o, 12), sep = "\n")
  expect("Round 141 A-608: an MR-Egger result without numbers does not make the Results page speak of directional pleiotropy", identical(get("TILE"), "false false true") && !any(grepl("^ERR", o)))
  expect("Round 141 A-609: a method that gave no estimate is not drawn at 0 and not counted in the agreement; the forest plot names it", identical(get("FOREST"), "false true false true") && identical(get("COUNT"), "2/2/2 1/1/0 1/1/1")) })
expect("Round 136 A-570: a very small or large trait standard deviation keeps its figures in the data check", identical(vapply(c(1.8e-06, 178777.4, 1.752, .63, .017), .sd_num, ""), c("1.8e-06", "180,000", "1.75", "0.63", "0.017")))
expect("Round 136 A-473: a damaged compressed file is refused with a plain message as soon as it is chosen", {
  f <- tempfile(fileext = ".csv.gz"); con <- gzfile(f, "wb"); writeLines(c("SNP,effect_allele,other_allele,beta,se", sprintf("rs%d,A,G,%.4f,0.01", 1:3000, rnorm(3000))), con); close(con)
  b <- readBin(f, "raw", 1e7); b[40:400] <- as.raw(255L); writeBin(b, f); m <- tryCatch({ import_read_head(f, "x.csv.gz"); "" }, error = conditionMessage); ok <- grepl("^The compressed file is damaged and cannot be read", m); if (!ok) cat(m, "\n"); ok })
expect("Round 142 A-610: the Methods give the size of the random subset that was left out, also for several pairs of different size", {
  dg <- function(n, v, note = "") list(method = "loo", name = n, value = v, note = note)
  p <- function(m, k) list(pay = list(diagnostics = list(dg("dominant_share", 0.2, "rs1"), dg("loo_estimate", 0.3, "rs1"), dg("lso_repeats", 200, if (is.na(m)) "" else sprintf("%d of %d variants left out each time", m, k)))))
  says <- function(x, l) grepl(x, .lso_methods(l), fixed = TRUE)
  says("of the variants (11 of 40), 200 times", list(p(11L, 40L))) && says("of the variants (11 of 40), 200 times", list(p(11L, 40L), p(11L, 40L))) && says("(3 of 10 and 11 of 40)", list(p(11L, 40L), p(3L, 10L))) &&
    says("(from 3 of 10 to 30 of 100, depending on the pair)", list(p(11L, 40L), p(3L, 10L), p(30L, 100L), p(6L, 20L))) && says("of the variants, 200 times", list(p(NA, 1L))) })
cat(sprintf("\n%d passed, %d failed\n", n_pass, n_fail))
cat(sprintf("%d groups of tests skipped\n", n_skip))
cat(sprintf("%d tests cannot run on this system\n", n_away))
