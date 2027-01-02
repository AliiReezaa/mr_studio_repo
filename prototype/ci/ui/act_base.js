'use strict';
// act_base.js: shared steps of t_actions_1.js, t_actions_2.js, ... (it holds no test). Each step is done with real clicks and keys on the visible page.
// The invented data are made here from fixed numbers, so an expected value can be worked out in the test without MR Studio.
const B = require('./ui_base.js'), fs = require('fs'), os = require('os'), path = require('path'), cp = require('child_process');
const q = (s) => String(s).replace(/\\/g, '\\\\').replace(/"/g, '\\"');
const sel = (a, v) => '[data-a="' + a + '"]' + (v === undefined ? '' : '[data-v="' + q(v) + '"]');
const loc = (p, a, v) => p.locator(sel(a, v));
const mk = (d) => { fs.mkdirSync(d, { recursive: true }); return d; };
// ---- start: own temporary folders, the first-start screens already done (o.first = true keeps them), LD folders that are never the real ones, and an
// "open" command first in PATH that only writes down what it was asked to open. Only the window of the system is replaced by it, not a part of MR Studio.
async function begin(t, o) {
  o = o || {}; const dir = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'act_'))), d = { dir, studies: mk(path.join(dir, 'MR Studio')), config: mk(path.join(dir, 'config')), bin: mk(path.join(dir, 'bin')), ld: mk(path.join(dir, 'ld')), ldsc: mk(path.join(dir, 'ldsc')), files: mk(path.join(dir, 'files')), home: mk(path.join(dir, 'home')), openedFile: path.join(dir, 'opened.txt') };
  if (o.seed) { const s = path.join(process.env.SEEDS || '', o.seed); if (!process.env.SEEDS || !fs.existsSync(s)) throw new Error('no seed ' + o.seed); fs.cpSync(path.join(s, 'studies'), d.studies, { recursive: true }); fs.cpSync(path.join(s, 'config'), d.config, { recursive: true }); }
  for (const n of ['open', 'xdg-open', 'browser']) fs.writeFileSync(path.join(d.bin, n), '#!/bin/sh\nprintf \'%s\\n\' "$*" >> "' + d.openedFile + '"\nexit 0\n', { mode: 0o755 });
  if (!o.first) setSetting(d.config, Object.assign({ setup_done: true }, o.settings || {}));
  if (o.before) await o.before(d);
  d.env = Object.assign({ PATH: d.bin + path.delimiter + process.env.PATH, R_BROWSER: path.join(d.bin, 'browser'), MRGUI_LD_DIR: d.ld, MRGUI_LDSC_DIR: d.ldsc }, o.env || {});
  const a = await t.start({ studies: d.studies, config: d.config, env: d.env }); Object.assign(a, { act: d, win: o.win || {} }); await t.open(a, a.win); return a;
}
async function again(t, a) { const n = await t.reopen(a, Object.assign({}, a.win, { env: a.act.env })); n.act = a.act; n.win = a.win; return n; }   // quit and start again on the same folders
function setSetting(config, o) { const f = path.join(config, 'settings.json'), s = fs.existsSync(f) ? JSON.parse(fs.readFileSync(f, 'utf8')) : {}; fs.writeFileSync(f, JSON.stringify(Object.assign(s, o), null, 2)); }
const settings = (a) => { const f = path.join(a.config, 'settings.json'); return fs.existsSync(f) ? JSON.parse(fs.readFileSync(f, 'utf8')) : {}; };
const opened = (a) => (fs.existsSync(a.act.openedFile) ? fs.readFileSync(a.act.openedFile, 'utf8').split('\n').filter(Boolean) : []);   // what the system was asked to open, oldest first
const openedWait = (t, a, n, ms) => t.until(() => opened(a).length >= n && opened(a), ms || 30000, 'request number ' + n + ' to open something');
// ---- presses ------------------------------------------------------------------------------------------------------------------------------
const act = async (p, a, v, ms) => { await p.locator(sel(a, v) + ':visible').first().click({ timeout: 20000 }); await B.idle(p, ms || 5000); };
const twice = async (p, a, v) => { const l = p.locator(sel(a, v) + ':visible').first(); await l.scrollIntoViewIfNeeded(); const b = await l.boundingBox(); await p.mouse.dblclick(b.x + b.width / 2, b.y + b.height / 2); await B.idle(p, 5000); };   // two presses at one place, as a hand does
const dark = async (p, a) => { await p.locator('.modal-bg' + sel(a)).click({ position: { x: 4, y: 4 } }); await B.idle(p, 5000); };                    // the dark area beside a window
const inside = async (p) => { await p.locator('[aria-modal="true"]').last().click({ position: { x: 10, y: 10 } }); await B.idle(p, 5000); };               // the empty edge inside the window
const modal = (p) => p.locator('[aria-modal="true"]').count();
const esc = async (p) => { await p.keyboard.press('Escape'); await B.idle(p, 5000); };
// CHANGED (T-0700 and every typed box): a redraw that was still on its way took the typed text away; the click is given time to settle, and the box is read before the test goes on
const type = async (p, s, v) => { const l = p.locator(s).first(); await l.click({ timeout: 15000 }); await B.sleep(700); await B.idle(p, 3000); if (!(await l.evaluate((e) => e === document.activeElement))) await l.click({ timeout: 15000 }); await p.keyboard.press('ControlOrMeta+a'); await p.keyboard.press('Backspace'); if (String(v) !== '') await p.keyboard.type(String(v)); await B.idle(p, 3000); };
const val = (p, s) => p.locator(s).first().inputValue();
const off = async (p, a, v) => { const l = loc(p, a, v); if (!(await l.count())) throw new Error('no control ' + sel(a, v)); return l.first().isDisabled(); };
const has = async (p, a, v) => (await p.locator(sel(a, v) + ':visible').count()) > 0;
const attr = (p, a, v, n) => loc(p, a, v).first().getAttribute(n);
const body = async (p) => (await p.evaluate(() => document.body.innerText)).replace(/\s+/g, ' ');
const sees = async (p, s) => { const b = await body(p); return s instanceof RegExp ? s.test(b) : b.indexOf(s) >= 0; };
const wait = (t, p, s, ms) => t.until(() => sees(p, s), ms || 60000, 'the text ' + s);
const st = (p, f, a) => B.state(p, f, a);
const notice = (p) => st(p, '(S.notice && S.notice.msg) || ""');
async function chooseFile(t, p, a, v, file) { const [fc] = await Promise.all([p.waitForEvent('filechooser', { timeout: 20000 }), p.locator(sel(a, v) + ':visible').first().click()]); if (file) await fc.setFiles(file); await t.idle(p, 5000); return fc; }   // the press opens the file window of the browser; file = null: nothing is chosen
// ---- files on the disk ----------------------------------------------------------------------------------------------------------------------
const isStudy = (d) => fs.existsSync(path.join(d, '.engine', 'project.sqlite'));
function studyDirs(root) { const out = []; for (const a of fs.readdirSync(root, { withFileTypes: true })) { if (!a.isDirectory()) continue; const d = path.join(root, a.name); if (isStudy(d)) { out.push(a.name); continue; } for (const b of fs.readdirSync(d, { withFileTypes: true })) if (b.isDirectory() && isStudy(path.join(d, b.name))) out.push(a.name + '/' + b.name); } return out.sort(); }
const libDir = (a) => path.join(a.studies, 'Data library');
const libDirs = (a) => (fs.existsSync(libDir(a)) ? fs.readdirSync(libDir(a)).filter((x) => x[0] !== '.' && fs.existsSync(path.join(libDir(a), x, 'recipe.json'))).sort() : []);
function walk(d, rx) { const out = [], go = (x) => { if (!fs.existsSync(x)) return; for (const e of fs.readdirSync(x, { withFileTypes: true })) { const f = path.join(x, e.name); if (e.isDirectory()) go(f); else if (!rx || rx.test(f)) out.push(f); } }; go(d); return out.sort(); }
function csv(file, sep) { const s = fs.readFileSync(file, 'utf8').replace(/^\uFEFF/, ''), S = sep || ',', rows = []; let r = [], c = '', inq = false;
  for (let i = 0; i < s.length; i++) { const ch = s[i]; if (inq) { if (ch === '"') { if (s[i + 1] === '"') { c += '"'; i++; } else inq = false; } else c += ch; } else if (ch === '"') inq = true; else if (ch === S) { r.push(c); c = ''; } else if (ch === '\n') { r.push(c.replace(/\r$/, '')); rows.push(r); r = []; c = ''; } else c += ch; }
  if (c !== '' || r.length) { r.push(c); rows.push(r); } const h = rows.shift(); return rows.filter((x) => x.length === h.length).map((x) => Object.fromEntries(h.map((k, i) => [k, x[i]]))); }
function trash(name) {      // where the system keeps what was moved to the Trash; true when something with this name is there
  const H = os.homedir(), L = process.platform === 'darwin' ? [path.join(H, '.Trash')] : [path.join(process.env.XDG_DATA_HOME || path.join(H, '.local/share'), 'Trash/files')];
  return L.some((d) => { try { return fs.readdirSync(d).some((x) => x === name || x.indexOf(name) === 0); } catch (e) { return false; } });
}
// ---- steps through the app -------------------------------------------------------------------------------------------------------------------
// starting point of a part: windows that an earlier, broken part left open are closed with Escape, then Home
async function home(t, p) { for (let i = 0; i < 4 && (await modal(p)); i++) await esc(p); await t.go(p, 'home'); }
async function newStudy(t, p, name, kind, aim) {
  await home(t, p); await act(p, 'new'); if (kind && kind !== 'basic') await act(p, 'kind', kind); await type(p, '#nm', name); if (aim) await type(p, '#aim', aim);
  await act(p, 'q_next'); await t.until(() => st(p, '!!S.study && S.screen === "data"'), 60000, 'the Data step of ' + name); await t.idle(p, 5000);
}
async function pick(p, ex, out, med) { for (const x of [].concat(ex || [])) await act(p, 'pick_ex', x); for (const x of [].concat(med || [])) await act(p, 'pick_med', x); for (const x of [].concat(out || [])) await act(p, 'pick_out', x); }
const checked = (t, p, ms) => t.until(() => st(p, 'S.screen === "check" && !S.factsBusy && !S.validBusy && !!S.valid && ((S.facts || []).length > 0 || (S.factErr || []).length > 0)'), ms || 240000, 'the result of the Check step');
async function toCheck(t, p, ms) { await act(p, 'd_next'); await checked(t, p, ms); await t.idle(p, 5000); }
// CHANGED (T-0604 and every study with several exposures): Continue on Check opens the questions on the overlap of the exposures until every pair has an answer (studio.js 4410). They are answered with different cohorts; then the data validation runs again (4802) and, until it is done, still blocks (4410, studio_core.R 2788); then Continue is pressed again
async function toMethods(t, p) { await t.until(() => t.state(p, '!S.validBusy && !S.validMore'), 180000, 'the data validation'); await act(p, 'c_next'); if (await t.state(p, 'S.screen === "check" && !!S.mvoOpen')) { const L = await p.locator('[data-a="mvo_ans"][data-v$="|none"]').evaluateAll((x) => x.map((e) => e.getAttribute('data-v'))), keys = L.map((x) => x.slice(0, x.lastIndexOf('|'))); for (const v of L) { await act(p, 'mvo_ans', v); await t.until(() => t.state(p, '!!S.mvov && !!S.mvov[a] && S.mvov[a].answer === "none"', v.slice(0, v.lastIndexOf('|'))), 30000, 'the answer'); await t.sleep(700); await t.idle(p); } await t.until(() => t.state(p, 'a.every((k) => S.mvov[k] && S.mvov[k].answer === "none") && !S.validBusy && !S.validMore', keys), 180000, 'the data validation with the new answers'); if (await t.state(p, '!!S.mvoOpen')) await act(p, 'mvo_close'); await act(p, 'c_next'); } await t.until(() => st(p, 'S.screen === "methods"'), 60000, 'the Methods step'); await t.until(() => st(p, '!!S.feas'), 60000, 'the feasibility of the methods'); await t.idle(p, 5000); }
async function setMethods(p, ids, o) {          // exactly these methods; o.steiger, o.loo (default off, which is faster)
  o = o || {}; for (const m of ids) if (!(await st(p, 'S.methods.indexOf(a) >= 0', m))) await act(p, 'pick_method', m);
  for (const [k, w] of [['steiger', !!o.steiger], ['loo', !!o.loo]]) if ((await has(p, k + '_toggle')) && (await st(p, '!!S[a]', k)) !== w) await act(p, k + '_toggle');
  // CHANGED (T-0597): a locked method cannot be pressed, so it is not taken off by a click (a locked card is never run)
  for (const m of await st(p, 'S.methods')) if (ids.indexOf(m) < 0 && (await has(p, 'pick_method', m)) && !(await off(p, 'pick_method', m))) await act(p, 'pick_method', m);
}
const runDone = (t, p, ms) => t.until(() => st(p, '!!S.run && S.run.state === "done"'), ms || 600000, 'the end of the run');
async function runAll(t, p, ms) { await act(p, 'm_next'); await runDone(t, p, ms); await t.until(() => st(p, 'S.pairs.every((x) => !x.folder || S.payloads[x.folder])'), 60000, 'the results of the pairs'); await t.idle(p, 5000); }
async function study(t, p, o) {                 // a finished study through the page: name, kind, ex, out, med, methods, steiger, loo; ends on Results
  await newStudy(t, p, o.name, o.kind, o.aim); await pick(p, o.ex, o.out, o.med); await toCheck(t, p); await toMethods(t, p); await setMethods(p, o.methods || ['ivw_mre', 'egger', 'wm'], o); await runAll(t, p, o.ms);
  await act(p, 'to_results'); await t.until(() => st(p, 'S.screen === "results"'), 30000, 'the Results step'); await t.idle(p, 8000);
}
async function openStudy(t, p, name) { await home(t, p); await t.go(p, 'studies'); await act(p, 'open', name); await t.until(() => st(p, 'S.study && S.study.name === a', name), 90000, 'the study ' + name + ' open'); await t.idle(p, 8000); }
const pairDir = async (a, p, i) => path.join(a.studies, await st(p, 'S.study.name'), '03_pairs', await st(p, 'S.pairs[a].folder', i || 0));
const est = (p, folder, m) => st(p, '((S.payloads[a[0]] || {}).estimates || []).find((e) => e.method === a[1] && e.estimand === "causal_effect") || null', [folder, m || 'ivw_mre']);
// ---- import -------------------------------------------------------------------------------------------------------------------------------------
async function impStart(t, p, file) { await home(t, p); await t.go(p, 'library'); await act(p, 'imp_new'); await chooseFile(t, p, 'imp_choose', undefined, file); await t.until(() => st(p, 'S.imp && S.imp.step === 2 && !!S.imp.head'), 60000, 'the columns of ' + path.basename(file)); await t.idle(p, 5000); }
const fact = async (p, k, v) => { await p.locator('[data-a="imp_fact"][data-k="' + k + '"][data-v="' + v + '"]').click(); await B.idle(p, 3000); };
async function impFacts(t, p, f) { await act(p, 'imp_next'); await t.until(() => st(p, 'S.imp.step === 3'), 20000, 'the questions of the import'); await t.idle(p, 3000); for (const k of Object.keys(f.chips || {})) await fact(p, k, f.chips[k]); for (const k of Object.keys(f.boxes || {})) await type(p, '#' + k, f.boxes[k]); }
async function impCheck(t, p) { await act(p, 'imp_next'); await t.until(() => st(p, 'S.imp.step === 4 && !!S.imp.report'), 120000, 'the report on the file'); await t.idle(p, 3000); }
async function impSave(t, p) { await act(p, 'imp_save'); await t.until(() => st(p, '!!S.imp.saved'), 120000, 'the saved dataset'); await t.idle(p, 3000); }
async function importFile(t, p, file, f) { await impStart(t, p, file); await impFacts(t, p, f); await impCheck(t, p); if (!(await st(p, 'S.imp.report.ok'))) throw new Error('the file was refused: ' + await st(p, 'S.imp.report.errors.join(" ")')); await impSave(t, p); await act(p, 'imp_done'); await t.until(() => st(p, 'S.screen === "library"'), 20000, 'the Data library'); }
const facts = (role, name, chips, boxes) => ({ chips: Object.assign({ role, kind: 'continuous', unit_kind: 'sd', strand: 'forward', build: '37', scope: 'selected' }, role === 'outcome' ? {} : { independent: 'yes' }, chips || {}), boxes: Object.assign({ f_name: name }, boxes || {}) });
// ---- invented GWAS --------------------------------------------------------------------------------------------------------------------------------
function rng(seed) { let s = seed >>> 0; return () => { s = (s + 0x6D2B79F5) >>> 0; let x = s; x = Math.imul(x ^ (x >>> 15), x | 1); x ^= x + Math.imul(x ^ (x >>> 7), x | 61); return ((x ^ (x >>> 14)) >>> 0) / 4294967296; }; }
function erfc(x) { const z = Math.abs(x), t = 1 / (1 + 0.5 * z); const r = t * Math.exp(-z * z - 1.26551223 + t * (1.00002368 + t * (0.37409196 + t * (0.09678418 + t * (-0.18628806 + t * (0.27886807 + t * (-1.13520398 + t * (1.48851587 + t * (-0.82215223 + t * 0.17087277))))))))); return x >= 0 ? r : 2 - r; }
const pOf = (b, se) => erfc(Math.abs(b / se) / Math.SQRT2);      // two-sided P value, relative error about 1e-7
// n variants far apart (independent), each with both traits. o: n, seed, theta (effect), nx, ny, cases (number of cases: a binary outcome, log odds), outliers {row: size in SE},
// pal {row: [ea, oa, eaf]}, prefix of the rsID number. Returns rows with snp chr pos ea oa eaf bx sx px by sy py.
function gwas(o) {
  o = Object.assign({ n: 30, seed: 11, theta: 0.3, nx: 200000, ny: 200000, cases: 0, outliers: {}, pal: {}, prefix: 9100000 }, o || {}); const u = rng(o.seed), nor = () => Math.sqrt(-2 * Math.log(1 - u())) * Math.cos(2 * Math.PI * u()), rows = [], AL = [['A', 'G'], ['C', 'T'], ['G', 'A'], ['T', 'C'], ['A', 'C'], ['G', 'T']];
  for (let i = 0; i < o.n; i++) { const al = o.pal[i] || AL[i % AL.length], f = o.pal[i] ? o.pal[i][2] : Math.round((0.15 + 0.7 * u()) * 1000) / 1000, h = 2 * f * (1 - f), k = o.cases ? o.cases / o.ny : 0;
    const sx = 1 / Math.sqrt(h * o.nx), sy = 1 / Math.sqrt(h * o.ny * (o.cases ? k * (1 - k) : 1)), bx = (i % 2 ? -1 : 1) * (0.03 + 0.05 * u()), by = o.theta * bx + nor() * sy + (o.outliers[i] || 0) * sy;
    rows.push({ snp: 'rs' + (o.prefix + 37 * i), chr: 1 + i % 22, pos: 10000000 + 12000000 * Math.floor(i / 22), ea: al[0], oa: al[1], eaf: f, bx, sx, px: pOf(bx, sx), by, sy, py: pOf(by, sy), nx: o.nx, ny: o.ny }); }
  return rows;
}
const num = (x) => (Math.abs(x) < 1e-4 && x !== 0 ? x.toExponential(8) : String(Number(x.toPrecision(10))));
function write(file, rows, side, o) {           // side x or y; o.noeaf, o.noN, o.cols {ours: heading}, o.map(row) changes one row
  o = o || {}; const H = Object.assign({ snp: 'SNP', chr: 'CHR', pos: 'POS', ea: 'EA', oa: 'OA', eaf: 'EAF', b: 'BETA', s: 'SE', p: 'P', n: 'N' }, o.cols || {}), keys = ['snp', 'chr', 'pos', 'ea', 'oa', 'eaf', 'b', 's', 'p', 'n'].filter((k) => !(o.noeaf && k === 'eaf') && !(o.noN && k === 'n') && (o.drop || []).indexOf(k) < 0);
  const L = rows.map((r) => { let x = { snp: r.snp, chr: r.chr, pos: r.pos, ea: r.ea, oa: r.oa, eaf: r.eaf, b: num(side === 'x' ? r.bx : r.by), s: num(side === 'x' ? r.sx : r.sy), p: num(side === 'x' ? r.px : r.py), n: side === 'x' ? r.nx : r.ny }; if (o.map) x = o.map(x) || x; return keys.map((k) => x[k]).join(','); });
  fs.writeFileSync(file, keys.map((k) => H[k]).join(',') + '\n' + L.join('\n') + '\n'); return file;
}
const ivw = (rows) => { let a = 0, b = 0; for (const r of rows) { a += r.bx * r.by / (r.sy * r.sy); b += r.bx * r.bx / (r.sy * r.sy); } return a / b; };   // inverse-variance weighted estimate, by hand
async function addPair(t, p, a, o) {            // writes and imports "<tag> exposure" and "<tag> outcome"; o: gwas() settings and tag, xo, yo (write settings), xf, yf (chips), xb, yb (boxes)
  const rows = o.rows || gwas(o), tag = o.tag || 'Alpha', fx = write(path.join(a.act.files, tag + '_x.csv'), rows, 'x', o.xo), fy = write(path.join(a.act.files, tag + '_y.csv'), rows, 'y', o.yo);
  await importFile(t, p, fx, facts('exposure', tag + ' exposure', o.xf, o.xb)); await importFile(t, p, fy, facts('outcome', tag + ' outcome', o.yf, o.yb)); return { rows, ex: 'lib:' + tag + ' exposure', out: 'lib:' + tag + ' outcome' };
}
// ---- an invented LD reference panel (PLINK .bed, .bim, .fam) for clumping and frequencies on this computer; the variants are independent --------------
function panel(dir, rows, people) {
  const n = people || 500, R = rng(20270102), S = rows.slice().sort((x, y) => x.chr - y.chr || x.pos - y.pos), nb = Math.ceil(n / 4), bed = Buffer.alloc(3 + nb * S.length), freq = {}; fs.mkdirSync(dir, { recursive: true }); bed[0] = 0x6c; bed[1] = 0x1b; bed[2] = 1;
  S.forEach((r, j) => { let c = 0; for (let i = 0; i < n; i++) { const g = (R() < r.eaf ? 1 : 0) + (R() < r.eaf ? 1 : 0); c += g; bed[3 + j * nb + (i >> 2)] |= (g === 2 ? 0 : g === 1 ? 2 : 3) << (2 * (i & 3)); } freq[r.snp] = c / (2 * n); });
  fs.writeFileSync(path.join(dir, 'EUR.bed'), bed); fs.writeFileSync(path.join(dir, 'EUR.bim'), S.map((r) => [r.chr, r.snp, 0, r.pos, r.ea, r.oa].join('\t')).join('\n') + '\n');
  fs.writeFileSync(path.join(dir, 'EUR.fam'), Array.from({ length: n }, (x, i) => ['F' + i, 'I' + i, 0, 0, 1, -9].join(' ')).join('\n') + '\n'); return freq;      // the frequency of ea in the panel
}
function rcode(code) { const f = path.join(fs.mkdtempSync(path.join(os.tmpdir(), 'actr_')), 'x.R'); fs.writeFileSync(f, code); return cp.execFileSync(process.env.RBIN, ['--no-echo', '--no-restore', '--vanilla', '--file=' + f], { encoding: 'utf8' }); }
// the saved table of a dataset of the Data library, read from the file itself: {snp, beta, se, eaf} with all digits
function table(a, name, tab) {
  const f = path.join(libDir(a), name, (tab || 'standardised') + '.parquet'), o = rcode('d <- as.data.frame(nanoparquet::read_parquet(' + JSON.stringify(f) + ')); g <- function(k) if (k %in% names(d)) sprintf("%.17g", as.numeric(d[[k]])) else rep("NA", nrow(d)); cat(paste(d$snp, g("beta"), g("se"), g("eaf"), sep = ","), sep = "\n")');
  return o.trim().split('\n').map((l) => { const x = l.split(','); return { snp: x[0], beta: Number(x[1]), se: Number(x[2]), eaf: x[3] === 'NA' ? null : Number(x[3]) }; });
}
// one file of a .zip, .docx or .xlsx as text; docx = its words, one line for each paragraph
function zipText(file, entry) { const to = fs.mkdtempSync(path.join(os.tmpdir(), 'actz_')); rcode('utils::unzip(' + JSON.stringify(file) + ', files = ' + JSON.stringify(entry) + ', exdir = ' + JSON.stringify(to) + ')'); return fs.readFileSync(path.join(to, entry), 'utf8'); }
const docx = (file) => zipText(file, 'word/document.xml').replace(/<\/w:p>/g, '\n').replace(/<w:tab\/>/g, '\t').replace(/<[^>]+>/g, '').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&apos;/g, "'").replace(/&amp;/g, '&');
// the background task of this kind that is running now in a folder of this test: its process can be held (SIGSTOP), let go (SIGCONT) or ended (SIGKILL).
// Only processes that the engine of this test started are found, because only the folders of this test are read.
async function jobOf(t, root, kind, ms) { return t.until(() => { for (const f of walk(root, /status\.json$/)) { let s; try { s = JSON.parse(fs.readFileSync(f, 'utf8')); } catch (e) { continue; } const k = [].concat(s.t)[0], w = [].concat(s.state)[0], pid = Number([].concat(s.pid)[0]); if (k === kind && w === 'running' && pid > 1) { try { process.kill(pid, 0); } catch (e) { continue; } return { pid, file: f }; } } return null; }, ms || 30000, 'the background task ' + kind); }
// a package through the page: only these parts; returns its folder
async function pack(t, p, a, items, ms) {
  await act(p, 'nav', 'export'); for (const x of await st(p, 'S.xsel')) if (items.indexOf(x) < 0) await act(p, 'xpick', x); for (const x of items) if (!(await st(p, 'S.xsel.indexOf(a) >= 0', x))) await act(p, 'xpick', x);
  const pub = path.join(a.studies, await st(p, 'S.study.name'), '05_publication'), had = fs.existsSync(pub) ? fs.readdirSync(pub) : []; await act(p, 'build_package'); await t.until(() => st(p, '!S.pkgBusy && !!S.pkg'), ms || 400000, 'the package'); await t.idle(p, 5000);
  if (!(await st(p, 'S.pkg.ok'))) throw new Error('no package: ' + await st(p, 'S.pkg.msg')); const d = await st(p, 'S.pkg.folder'); if (had.indexOf(d) >= 0) throw new Error('the package took the folder of an earlier one: ' + d); return path.join(pub, d);
}
const near = (x, y, r) => isFinite(x) && isFinite(y) && Math.abs(x - y) <= (r || 1e-6) * Math.max(1e-12, Math.abs(y));
module.exports = { B, fs, os, path, cp, q, sel, loc, mk, begin, again, setSetting, settings, opened, openedWait, act, twice, dark, inside, modal, esc, type, val, off, has, attr, body, sees, wait, st, notice, chooseFile, isStudy, studyDirs, libDir, libDirs, walk, csv, trash, home, newStudy, pick, checked, toCheck, toMethods, setMethods, runDone, runAll, study, openStudy, pairDir, est, impStart, fact, impFacts, impCheck, impSave, importFile, facts, rng, erfc, pOf, gwas, num, write, ivw, addPair, near, panel, rcode, table, zipText, docx, jobOf, pack };
