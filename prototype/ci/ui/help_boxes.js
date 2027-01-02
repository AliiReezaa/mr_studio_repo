'use strict';
// help_boxes.js: shared steps of t_boxes_1.js, t_boxes_2.js, ... (it holds no test). Everything a step does, it does with clicks and keys on the visible page;
// the invented data are made here from fixed numbers, so each expected result can be calculated in the test without MR Studio.
const fs = require('fs'), path = require('path');
const q = (s) => String(s).replace(/\\/g, '\\\\').replace(/"/g, '\\"');
const act = (p, a, v) => p.locator('[data-a="' + a + '"]' + (v === undefined ? '' : '[data-v="' + q(v) + '"]'));          // a control by its action and value
const click = async (t, p, a, v) => { await act(p, a, v).first().click(); await t.idle(p); };
const twice = async (p, a, v) => { const l = act(p, a, v).first(); await l.scrollIntoViewIfNeeded(); const b = await l.boundingBox(); await p.mouse.dblclick(b.x + b.width / 2, b.y + b.height / 2); };   // two presses at the same place, as a hand does
const clear = async (p, sel) => { await p.locator(sel).first().click(); await p.keyboard.press('ControlOrMeta+a'); await p.keyboard.press('Backspace'); };
const type = async (p, sel, v) => { await clear(p, sel); if (v !== '') await p.keyboard.type(String(v)); };                 // real keys; the page may redraw after each letter
const typeOut = async (t, p, sel, v) => { await type(p, sel, v); await p.keyboard.press('Tab'); await t.idle(p); };         // and leave the box, which sends "change"
const val = (p, sel) => p.locator(sel).first().inputValue();
const body = async (p) => (await p.evaluate(() => document.body.innerText)).replace(/\s+/g, ' ');                            // the visible text in one line
const sees = async (p, s) => (await body(p)).indexOf(s) >= 0;
const focus = (p) => p.evaluate(() => ({ id: document.activeElement ? document.activeElement.id : '', at: document.activeElement && 'selectionStart' in document.activeElement ? document.activeElement.selectionStart : null }));
const notice = (t, p) => t.state(p, 'S.notice ? S.notice.msg : ""');
// studies on the disk: folders with a study database, also inside project folders
function studyDirs(root) {
  const out = []; if (!fs.existsSync(root)) return out; const is = (d) => fs.existsSync(path.join(d, '.engine', 'project.sqlite'));
  for (const a of fs.readdirSync(root, { withFileTypes: true })) { if (!a.isDirectory()) continue; const d = path.join(root, a.name); if (is(d)) { out.push(a.name); continue; }
    for (const b of fs.readdirSync(d, { withFileTypes: true })) if (b.isDirectory() && is(path.join(d, b.name))) out.push(a.name + '/' + b.name); }
  return out.sort();
}
const libDirs = (root) => { const d = path.join(root, 'Data library'); return fs.existsSync(d) ? fs.readdirSync(d).filter((x) => x[0] !== '.' && fs.existsSync(path.join(d, x, 'recipe.json'))).sort() : []; };
const recipe = (root, name) => JSON.parse(fs.readFileSync(path.join(root, 'Data library', name, 'recipe.json'), 'utf8'));
const files = (d, rx) => { const out = [], go = (x) => { if (!fs.existsSync(x)) return; for (const e of fs.readdirSync(x, { withFileTypes: true })) { const f = path.join(x, e.name); if (e.isDirectory()) go(f); else if (!rx || rx.test(f)) out.push(f); } }; go(d); return out; };
function csv(file, sep) {                       // a table as objects; quotes as in the files of MR Studio
  const s = fs.readFileSync(file, 'utf8').replace(/^\uFEFF/, ''), rows = []; let r = [], c = '', inq = false; const S = sep || ',';
  for (let i = 0; i < s.length; i++) { const ch = s[i]; if (inq) { if (ch === '"') { if (s[i + 1] === '"') { c += '"'; i++; } else inq = false; } else c += ch; }
    else if (ch === '"') inq = true; else if (ch === S) { r.push(c); c = ''; } else if (ch === '\n') { r.push(c.replace(/\r$/, '')); rows.push(r); r = []; c = ''; } else c += ch; }
  if (c !== '' || r.length) { r.push(c); rows.push(r); }
  const h = rows.shift(); return rows.filter((x) => x.length === h.length).map((x) => Object.fromEntries(h.map((k, i) => [k, x[i]])));
}
// ---- steps ------------------------------------------------------------------------------------------------------------------------------
async function newStudy(t, p, name, kind, aim) {          // from Home to the Data step
  await t.go(p, 'home'); await click(t, p, 'new'); if (kind && kind !== 'basic') await click(t, p, 'kind', kind);
  await type(p, '#nm', name); if (aim) await type(p, '#aim', aim); await click(t, p, 'q_next');
  await t.until(() => t.state(p, '!!S.study && S.screen === "data"'), 60000, 'the study ' + name); await t.idle(p);
}
async function pick(t, p, ex, out, med) { for (const x of [].concat(ex || [])) await click(t, p, 'pick_ex', x); for (const x of [].concat(med || [])) await click(t, p, 'pick_med', x); for (const x of [].concat(out || [])) await click(t, p, 'pick_out', x); }
async function toCheck(t, p) { await click(t, p, 'd_next'); await t.until(() => t.state(p, 'S.screen === "check" && !S.factsBusy && !S.validBusy && ((S.facts || []).length > 0 || (S.factErr || []).length > 0)'), 180000, 'the result of Check'); await t.idle(p); }
// CHANGED (T-0765, T-0767, T-1683, T-1692, T-1693, T-1694, T-1707): Continue on Check opens the questions on the overlap of the exposures until every pair has an answer (studio.js 4410). They are answered with different cohorts; then the data validation runs again (4802) and, until it is done, still blocks (4410, studio_core.R 2788); then Continue is pressed again
async function toMethods(t, p) { await t.until(() => t.state(p, '!S.validBusy && !S.validMore'), 180000, 'the data validation'); await click(t, p, 'c_next'); if (await t.state(p, 'S.screen === "check" && !!S.mvoOpen')) { const L = await p.locator('[data-a="mvo_ans"][data-v$="|none"]').evaluateAll((x) => x.map((e) => e.getAttribute('data-v'))), keys = L.map((x) => x.slice(0, x.lastIndexOf('|'))); for (const v of L) { await click(t, p, 'mvo_ans', v); await t.until(() => t.state(p, '!!S.mvov && !!S.mvov[a] && S.mvov[a].answer === "none"', v.slice(0, v.lastIndexOf('|'))), 30000, 'the answer'); await t.sleep(700); await t.idle(p); } await t.until(() => t.state(p, 'a.every((k) => S.mvov[k] && S.mvov[k].answer === "none") && !S.validBusy && !S.validMore', keys), 180000, 'the data validation with the new answers'); if (await t.state(p, '!!S.mvoOpen')) await click(t, p, 'mvo_close'); await click(t, p, 'c_next'); } await t.until(() => t.state(p, 'S.screen === "methods"'), 60000, 'the Methods step'); await t.idle(p); }
// CHANGED (T-0905): the middle of the card of IVW lies under its switches for Steiger and leave-one-out (studio.js 1527), which belong to another button; the card is pressed at its top, as by hand
async function setMethods(t, p, ids) { for (const m of await t.state(p, 'S.methods')) if (ids.indexOf(m) < 0 && await act(p, 'pick_method', m).count()) { await act(p, 'pick_method', m).first().click({ position: { x: 40, y: 14 } }); await t.idle(p); } for (const m of ids) if (!(await t.state(p, 'S.methods.indexOf(a) >= 0', m))) await click(t, p, 'pick_method', m); }
async function runAll(t, p, ms) { await click(t, p, 'm_next'); await t.until(() => t.state(p, '!!S.run && S.run.state === "done"'), ms || 400000, 'the end of the run'); await t.until(() => t.state(p, 'S.pairs.every((x) => !x.folder || S.payloads[x.folder])'), 60000, 'the saved results'); await t.idle(p); }
async function study(t, p, o) {                 // a finished study: o.name, o.kind, o.ex, o.out, o.med, o.methods; ends on Results
  await newStudy(t, p, o.name, o.kind); await pick(t, p, o.ex, o.out, o.med); await toCheck(t, p); await toMethods(t, p); await setMethods(t, p, o.methods || ['ivw_mre']); await runAll(t, p, o.ms);
  await click(t, p, 'to_results'); await t.until(() => t.state(p, 'S.screen === "results"'), 30000, 'Results'); await t.idle(p);
}
async function openStudy(t, p, name) { await t.go(p, 'studies'); await click(t, p, 'open', name); await t.until(() => t.state(p, 'S.study && S.study.name === a', name), 60000, 'the study ' + name + ' open'); await t.idle(p); }
const pairDir = async (t, p, a, i) => path.join(a.studies, await t.state(p, 'S.study.name'), '03_pairs', await t.state(p, 'S.pairs[a].folder', i || 0));
const est = (t, p, folder, m) => t.state(p, '((S.payloads[a[0]] || {}).estimates || []).find((e) => e.method === a[1] && e.estimand === "causal_effect")', [folder, m || 'ivw_mre']);
// ---- import ------------------------------------------------------------------------------------------------------------------------------
async function impStart(t, p, file) {            // to step 2 (columns)
  await t.go(p, 'library'); await click(t, p, 'imp_new'); await p.locator('#impfile').setInputFiles(file);
  await t.until(() => t.state(p, 'S.imp && S.imp.step === 2 && !!S.imp.head'), 60000, 'the columns of ' + path.basename(file)); await t.idle(p);
}
const fact = async (t, p, k, v) => { await p.locator('[data-a="imp_fact"][data-k="' + k + '"][data-v="' + v + '"]').click(); await t.idle(p); };
async function impFacts(t, p, f) {               // step 3: f.chips {key: value}, f.boxes {id: text}
  await click(t, p, 'imp_next'); await t.until(() => t.state(p, 'S.imp.step === 3'), 30000, 'the questions of the import'); await t.idle(p);
  for (const k of Object.keys(f.chips || {})) await fact(t, p, k, f.chips[k]); for (const k of Object.keys(f.boxes || {})) await type(p, '#' + k, f.boxes[k]);
}
async function impCheck(t, p) { await click(t, p, 'imp_next'); await t.until(() => t.state(p, 'S.imp.step === 4 && !!S.imp.report'), 120000, 'the report on the file'); await t.idle(p); }
async function impSave(t, p) { await click(t, p, 'imp_save'); await t.until(() => t.state(p, '!!S.imp.saved'), 120000, 'the saved dataset'); await t.idle(p); await click(t, p, 'imp_done'); }
async function importFile(t, p, file, f) { await impStart(t, p, file); await impFacts(t, p, f); await impCheck(t, p); await impSave(t, p); }
const EXPO = (name, more) => ({ chips: Object.assign({ role: 'exposure', kind: 'continuous', unit_kind: 'sd', strand: 'forward', build: '37', independent: 'yes', scope: 'selected' }, more || {}), boxes: { f_name: name } });
const OUTC = (name, more) => ({ chips: Object.assign({ role: 'outcome', kind: 'continuous', unit_kind: 'sd', strand: 'forward', build: '37' }, more || {}), boxes: { f_name: name } });
// ---- invented GWAS ------------------------------------------------------------------------------------------------------------------------
function erfc(x) { const z = Math.abs(x), t = 1 / (1 + 0.5 * z), r = t * Math.exp(-z * z - 1.26551223 + t * (1.00002368 + t * (0.37409196 + t * (0.09678418 + t * (-0.18628806 + t * (0.27886807 + t * (-1.13520398 + t * (1.48851587 + t * (-0.82215223 + t * 0.17087277))))))))); return x >= 0 ? r : 2 - r; }
const pOf = (b, se) => erfc(Math.abs(b / se) / Math.SQRT2);                   // two-sided P value, relative error 1e-7
const Phi = (x) => 0.5 * erfc(-x / Math.SQRT2);
function qnorm(p) { let a = -40, b = 40; for (let i = 0; i < 200; i++) { const m = (a + b) / 2; if (Phi(m) < p) a = m; else b = m; } return (a + b) / 2; }
// base(n): n variants on different places of the 22 chromosomes, in known order; wobble(i): fixed numbers between -1 and 1 in place of chance
const wobble = (i, k) => Math.sin(i * 12.9898 + (k || 1) * 78.233);
function base(n, from) { const AL = [['A', 'G'], ['C', 'T'], ['G', 'A'], ['T', 'C'], ['A', 'C'], ['G', 'T']]; return Array.from({ length: n }, (x, i) => ({ snp: 'rs' + ((from || 8000000) + i * 7), chr: 1 + (i % 22), pos: 10000000 + 15000000 * Math.floor(i / 22) + i * 1000, ea: AL[i % 6][0], oa: AL[i % 6][1], eaf: Number((0.15 + 0.6 * ((i * 7) % n) / n).toFixed(3)) })); }
function gwas(v, o) { return v.map((x, i) => { const se = o.se(i, x), b = o.b(i, x); return Object.assign({}, x, { beta: Number(b.toFixed(6)), se: Number(se.toFixed(6)), n: o.n || 200000 }); }).map((r) => Object.assign(r, { p: pOf(r.beta, r.se) })); }
function write(file, rows, noN) { fs.writeFileSync(file, 'SNP,chr,pos,effect_allele,other_allele,eaf,beta,se,pval' + (noN ? '' : ',n') + '\n' + rows.map((r) => [r.snp, r.chr, r.pos, r.ea, r.oa, r.eaf === null ? '' : r.eaf, r.beta, r.se, Math.max(r.p, 1e-300).toExponential(6)].concat(noN ? [] : [r.n]).join(',')).join('\n') + '\n'); return file; }
function vcf(file, rows, noN) {                  // a small GWAS-VCF; the effect belongs to the ALT allele
  const k = 'ES:SE:LP:AF' + (noN ? '' : ':SS') + ':ID'; fs.writeFileSync(file, '##fileformat=VCFv4.2\n##contig=<ID=1,length=249250621,assembly=GRCh37>\n#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tINVENTED\n' +
    rows.map((r) => [r.chr, r.pos, r.snp, r.oa, r.ea, '.', 'PASS', 'AF=' + r.eaf, k, [r.beta, r.se, (-Math.log10(Math.max(r.p, 1e-300))).toFixed(6), r.eaf].concat(noN ? [] : [r.n], [r.snp]).join(':')].join('\t')).join('\n') + '\n'); return file; }
// ---- the formulas ---------------------------------------------------------------------------------------------------------------------------
// inverse-variance weighted estimate over rows of {bx, by, sy}: slope through the origin, standard error with the residual factor of at least 1
function ivw(d) { let a = 0, c = 0; for (const r of d) { a += r.bx * r.by / r.sy ** 2; c += r.bx ** 2 / r.sy ** 2; } const b = a / c; let Q = 0; for (const r of d) Q += (r.by - b * r.bx) ** 2 / r.sy ** 2;
  const s = d.length > 1 ? Math.sqrt(Q / (d.length - 1)) : 1, se = Math.max(1, s) / Math.sqrt(c); return { b, se, n: d.length, Q, p: erfc(Math.abs(b / se) / Math.SQRT2) }; }
const close = (x, y, tol) => x !== null && x !== undefined && isFinite(Number(x)) && Math.abs(Number(x) - y) <= (tol || 1e-6) * Math.max(1e-12, Math.abs(y));   // relative difference
// harmonise by hand: outcome effect for the allele of the exposure
function merged(X, Y) { const m = new Map(Y.map((r) => [r.snp, r])); return X.filter((x) => m.has(x.snp)).map((x) => { const y = m.get(x.snp), same = x.ea === y.ea && x.oa === y.oa, flip = x.ea === y.oa && x.oa === y.ea; return { snp: x.snp, bx: x.beta, sx: x.se, px: x.p, eaf: x.eaf, nx: x.n, pal: /^(AT|TA|CG|GC)$/.test(x.ea + x.oa), by: same ? y.beta : flip ? -y.beta : NaN, sy: y.se, yeaf: y.eaf === null ? null : same ? y.eaf : 1 - y.eaf }; }); }
// ---- an invented LD reference panel (PLINK .bed/.bim/.fam) for clumping on this computer: rows {snp, chr, pos, ea, oa, eaf}; like = {snp: [other snp, share of people who keep its genotype]}
function rng(seed) { let a = seed >>> 0; return () => { a = (a + 0x6D2B79F5) >>> 0; let t = a; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
function panel(dir, rows, like, people) {
  const n = people || 500, R = rng(20270102), G = {}, L = like || {}; fs.mkdirSync(dir, { recursive: true });
  for (const r of rows) { const o = L[r.snp], f = r.eaf; G[r.snp] = Array.from({ length: n }, (x, i) => { const keep = R(), g = (R() < f ? 1 : 0) + (R() < f ? 1 : 0); return o && keep < o[1] ? G[o[0]][i] : g; }); }
  const S = rows.slice().sort((x, y) => x.chr - y.chr || x.pos - y.pos), nb = Math.ceil(n / 4), bed = Buffer.alloc(3 + nb * S.length); bed[0] = 0x6c; bed[1] = 0x1b; bed[2] = 1;
  S.forEach((r, j) => G[r.snp].forEach((g, i) => { bed[3 + j * nb + (i >> 2)] |= (g === 2 ? 0 : g === 1 ? 2 : 3) << (2 * (i & 3)); }));
  fs.writeFileSync(path.join(dir, 'EUR.bed'), bed); fs.writeFileSync(path.join(dir, 'EUR.bim'), S.map((r) => [r.chr, r.snp, 0, r.pos, r.ea, r.oa].join('\t')).join('\n') + '\n');
  fs.writeFileSync(path.join(dir, 'EUR.fam'), Array.from({ length: n }, (x, i) => ['F' + i, 'I' + i, 0, 0, 1, -9].join(' ')).join('\n') + '\n');
  return (a, b) => { const x = G[a], y = G[b], mx = x.reduce((p, q) => p + q, 0) / n, my = y.reduce((p, q) => p + q, 0) / n; let u = 0, vx = 0, vy = 0; for (let i = 0; i < n; i++) { u += (x[i] - mx) * (y[i] - my); vx += (x[i] - mx) ** 2; vy += (y[i] - my) ** 2; } return u * u / (vx * vy); };   // r2 of two variants
}
// ---- parts that do not depend on each other: after a part that broke, MR Studio is started again on the same folders, so the next part does not begin in a window that was left open.
// get() gives the running app, set(app) takes the new one; env as for the first start; ready() brings a part inside another one back to the study they share.
function guard(t, get, set, env, ready) { return (ids, f) => t.part(ids, async () => { try { if (t._broken) { set(await t.reopen(get(), { env })); t._broken = false; if (ready) await ready(); } await f(); } catch (e) { t._broken = true; throw e; } }); }
// ---- the package: the items of o (report, figs, tables, text ...) are ticked, the others not; gives the folder of the new package
const packs = (a, study) => { const d = path.join(a.studies, study, '05_publication'); return fs.existsSync(d) ? fs.readdirSync(d, { withFileTypes: true }).filter((x) => x.isDirectory() && x.name[0] !== '.').map((x) => x.name).sort() : []; };
async function pack(t, p, a, items) {
  if (await t.state(p, 'S.screen') !== 'export') { await p.locator('nav [data-a="nav"][data-v="export"]').click(); await t.idle(p); }
  for (const x of await t.state(p, 'S.xsel')) if (items.indexOf(x) < 0) await click(t, p, 'xpick', x); for (const x of items) if (!(await t.state(p, 'S.xsel.indexOf(a) >= 0', x))) await click(t, p, 'xpick', x);
  const n = await t.state(p, 'S.study.name'), had = packs(a, n); await click(t, p, 'build_package'); await t.until(() => t.state(p, '!S.pkgBusy && !!S.pkg'), 600000, 'the package'); await t.idle(p);
  const now = packs(a, n).filter((x) => had.indexOf(x) < 0); if (now.length !== 1) throw new Error('no new package: ' + JSON.stringify(await t.state(p, 'S.pkg'))); return path.join(a.studies, n, '05_publication', now[0]);
}
// ---- sizes read from the figure files themselves
function pngInfo(f) { const b = fs.readFileSync(f), o = { w: b.readUInt32BE(16), h: b.readUInt32BE(20), dpi: 0 }; for (let i = 8; i < b.length;) { const n = b.readUInt32BE(i), k = b.toString('latin1', i + 4, i + 8); if (k === 'pHYs') { o.dpi = b[i + 16] === 1 ? b.readUInt32BE(i + 8) * 0.0254 : 0; break; } i += 12 + n; } return o; }
function tifInfo(f) { const b = fs.readFileSync(f), le = b.toString('latin1', 0, 2) === 'II', u2 = (i) => le ? b.readUInt16LE(i) : b.readUInt16BE(i), u4 = (i) => le ? b.readUInt32LE(i) : b.readUInt32BE(i); if (u2(2) !== 42) throw new Error('not a TIFF file: ' + f);
  const d = u4(4), o = {}; for (let k = 0; k < u2(d); k++) { const e = d + 2 + 12 * k, tag = u2(e), v = u2(e + 2) === 3 ? u2(e + 8) : u4(e + 8); if (tag === 256) o.w = v; if (tag === 257) o.h = v; if (tag === 282) o.dpi = u4(v) / u4(v + 4); if (tag === 296) o.unit = v; } if (o.unit === 3) o.dpi *= 2.54; return o; }
function pdfMm(f) {                              // width of the first page in mm; the page entry may stand in a compressed part of the file
  const b = fs.readFileSync(f), s = b.toString('latin1'), rx = /\/MediaBox\s*\[\s*([-0-9.]+)\s+([-0-9.]+)\s+([-0-9.]+)\s+([-0-9.]+)\s*\]/; let m = rx.exec(s);
  for (let i = s.indexOf('stream'); !m && i >= 0; i = s.indexOf('stream', i + 6)) { if (s.slice(i - 3, i) === 'end') continue; const q0 = s[i + 6] === '\r' ? i + 8 : i + 7; try { m = rx.exec(require('zlib').inflateSync(b.subarray(q0)).toString('latin1')); } catch (e) { /* another kind of stream */ } }
  if (!m) throw new Error('no page size in ' + f); return (Number(m[3]) - Number(m[1])) * 25.4 / 72; }
function svgMm(f) { const m = /<svg[^>]* width=["']([0-9.]+)(pt|px)?["']/.exec(fs.readFileSync(f, 'utf8')); if (!m) throw new Error('no width in ' + f); return Number(m[1]) * 25.4 / (m[2] === 'px' ? 96 : 72); }
const plain = (html) => html.replace(/<[^>]*>/g, ' ').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&#39;/g, "'").replace(/&amp;/g, '&').replace(/\s+/g, ' ');   // the text of a page of the report
module.exports = { packs, pack, pngInfo, tifInfo, pdfMm, svgMm, plain, guard, rng, panel, fs, path, act, click, twice, clear, type, typeOut, val, body, sees, focus, notice, studyDirs, libDirs, recipe, files, csv, newStudy, pick, toCheck, toMethods, setMethods, runAll, study, openStudy, pairDir, est, impStart, fact, impFacts, impCheck, impSave, importFile, EXPO, OUTC, pOf, Phi, qnorm, wobble, base, gwas, write, vcf, ivw, close, merged, erfc };
