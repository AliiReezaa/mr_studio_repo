'use strict';
// p8_standin.js: it must be required BEFORE p8_base.js. It copies the engine with the stand-in for OpenGWAS (invented data, no connection) and makes the tests of
// this process use the copy. Needs P8FILES (the folder with make_standin_engine.py and ogw_standin.R), python3, and CONTRACTS when it is not ../../contracts of ENGINE.
const cp = require('child_process'), fs = require('fs'), os = require('os'), path = require('path');
const real = process.env.ENGINE, FILES = process.env.P8FILES || path.join(__dirname, '..', 'phases', 'phase8_files'), top0 = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'standin_')));
cp.execFileSync(process.env.PYTHON || 'python3', [path.join(FILES, 'make_standin_engine.py'), top0, '--engine', real, '--contracts', process.env.CONTRACTS || path.join(real, '..', '..', 'contracts')], { stdio: 'inherit' });
const top = path.join(top0, 'engine_standin'), F = (n) => path.join(top, n);
// added to the copy: every request is written down, it can be made slow, and every dataset number gives the same invented instruments
fs.appendFileSync(path.join(top, 'engine', 'ogw_standin.R'), `
standin_top <- dirname(getOption("mrstudio.standin_case"))
standin_fail0 <- standin_fail
standin_fail <- function() { cat(format(Sys.time(), "%H:%M:%S"), standin_case(), "\\n", file = file.path(standin_top, "calls.txt"), append = TRUE)
  f <- file.path(standin_top, "slow.txt"); s <- if (file.exists(f)) suppressWarnings(as.numeric(readLines(f, n = 1L, warn = FALSE))) else 0; if (length(s) && is.finite(s) && s > 0) Sys.sleep(s); standin_fail0() }
standin_backend0 <- standin_backend
standin_backend <- function() { b <- standin_backend0(); hits <- b$tophits; info <- b$info
  b$info <- function(jwt, id = NULL) { r <- info(jwt, id); if (!is.null(id) && !nrow(r)) { r <- standin_catalogue[1, ]; r$id <- id; r$trait <- paste("Stand-in", id) }; r }
  b$files <- function(id, jwt) { standin_fail(); f <- file.path(standin_top, "files.txt"); if (file.exists(f)) as.list(readLines(f, warn = FALSE)) else list() }
  b$tophits <- function(id, ...) { d <- hits(id, ...); d$id <- rep(id, nrow(d)); if (!(id %in% standin_catalogue$id)) d$trait <- rep(paste("Stand-in", id), nrow(d)); d }
  b }
`);
process.env.ENGINE = path.join(top, 'engine');
const answer = (k) => fs.writeFileSync(F('case.txt'), k + '\n'), slow = (s) => fs.writeFileSync(F('slow.txt'), String(s) + '\n'), calls = () => (fs.existsSync(F('calls.txt')) ? fs.readFileSync(F('calls.txt'), 'utf8').split('\n').filter(Boolean).length : 0);
// text with the shape of a token (the app checks the shape and the date). It is no credential and opens nothing.
function token(days) { const b = (x) => Buffer.from(x).toString('base64').replace(/=/g, '').replace(/\+/g, '-').replace(/\//g, '_'); return [b('{"alg":"none","typ":"JWT"}'), b(JSON.stringify({ iss: 'stand-in', sub: 'nobody', iat: 1, exp: Math.round(Date.now() / 1000) + (days || 5) * 86400 })), b('this is not a signature')].join('.'); }
// ---- steps on the page; P is p8_base.js
function steps(P) {
  const { st, act, tap } = P;
  const sign = async (t, p) => { if (await st(p, '!!(S.ogw.token && S.ogw.token.set)')) return; await t.go(p, 'settings'); await t.until(() => p.locator('#ogw_tok:visible').count(), 20000, 'the field for the token'); await p.locator('#ogw_tok:visible').first().fill(token()); await act(p, 'ogw_tok_save'); await t.until(() => st(p, '!!(S.ogw.token && S.ogw.token.set)'), 30000, 'the token in the memory of the engine'); };
  const catalogue = async (t, p) => { if (await st(p, '!!(S.ogw.cat && S.ogw.cat.have)')) return; await t.go(p, 'settings'); await t.until(() => P.has(p, 'ogw_cat_update'), 20000, 'the button of the catalogue'); await act(p, 'ogw_cat_update'); await t.until(() => st(p, '!S.ogw.busyCat && !!S.ogw.cat.have'), 120000, 'the catalogue'); await t.idle(p, 5000); };
  const search = async (t, p, q) => { await P.home(t, p); await t.go(p, 'library'); await P.type(p, '#oq', q); await t.until(() => st(p, '!S.ogw.busySearch && Array.isArray(S.ogw.res)'), 30000, 'the answer of the search'); await t.idle(p, 3000); };
  const panel = async (t, p, side) => { await search(t, p, 'Stand-in ' + side); await act(p, side === 'exposure' ? 'ogw_use_ex' : 'ogw_use_out', side === 'exposure' ? 'sim-exp-1' : 'sim-out-1'); await t.until(() => st(p, '!!S.ogw.panel'), 20000, 'the window of the download'); };
  const check = async (t, p) => { await tap(p, 'ogw_dl'); await t.until(() => st(p, '!S.ogw.busyDl && !!(S.ogw.panel && S.ogw.panel.check)'), 180000, 'the answer of the check'); await t.idle(p, 3000); return st(p, 'S.ogw.panel.check.ok'); };
  const save = async (t, p) => { const n = P.libDirs({ studies: await st(p, 'S.root') }).length; await tap(p, 'ogw_dl'); await t.until(() => st(p, '!S.ogw.busyDl'), 180000, 'the end of the download'); await t.idle(p, 5000); return n; };
  const get = async (t, p, side) => { await panel(t, p, side); if (!(await check(t, p))) throw new Error('the check was refused: ' + await st(p, 'S.ogw.panel.check.msg')); await save(t, p); };
  const list = async (t, p, n) => { await P.home(t, p); await t.go(p, 'data'); await act(p, 'exl_open'); await t.until(() => st(p, '(S.exl.lists || []).length > 0'), 60000, 'the ready lists'); const s = p.locator('select[data-f="exl_key"]'), v = (await s.locator('option').evaluateAll((l) => l.map((x) => x.value))).filter(Boolean); await s.selectOption(v[0]); await t.until(() => p.locator('[data-a="exl_t"]').count(), 60000, 'the datasets of the list'); const ids = (await p.locator('[data-a="exl_t"]').evaluateAll((l) => l.map((x) => x.getAttribute('data-v')))).slice(0, n); for (const x of ids) await p.locator(P.sel('exl_t', x)).click(); await t.idle(p, 3000); return ids; };
  return { sign, catalogue, search, panel, check, save, get, list };
}
const link = (u) => fs.writeFileSync(F('files.txt'), u + '\n');      // the address of the complete GWAS that the stand-in gives; it must end with .vcf.gz
// exact replacements in one file of the copy, before the app is started; each text must be there once
function patch(file, list) { const f = path.join(top, 'engine', file); let s = fs.readFileSync(f, 'utf8'); for (const [x, y] of list) { if (s.split(x).length !== 2) throw new Error(file + ' does not hold this text once: ' + x); s = s.split(x).join(y); } fs.writeFileSync(f, s); }
module.exports = { link, patch, top, answer, slow, calls, token, steps, real };
