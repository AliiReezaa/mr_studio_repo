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
async function toMethods(t, p) { await click(t, p, 'c_next'); await t.until(() => t.state(p, 'S.screen === "methods"'), 60000, 'the Methods step'); await t.idle(p); }
async function setMethods(t, p, ids) { for (const m of await t.state(p, 'S.methods')) if (ids.indexOf(m) < 0 && await act(p, 'pick_method', m).count()) await click(t, p, 'pick_method', m); for (const m of ids) if (!(await t.state(p, 'S.methods.indexOf(a) >= 0', m))) await click(t, p, 'pick_method', m); }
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
module.exports = { fs, path, act, click, twice, clear, type, typeOut, val, body, sees, focus, notice, studyDirs, libDirs, recipe, files, csv, newStudy, pick, toCheck, toMethods, setMethods, runAll, study, openStudy, pairDir, est, impStart, fact, impFacts, impCheck, impSave, importFile, EXPO, OUTC, pOf, Phi, qnorm, wobble, base, gwas, write, vcf, ivw, close, merged, erfc };
