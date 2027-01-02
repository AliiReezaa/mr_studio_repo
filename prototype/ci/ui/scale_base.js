'use strict';
// scale_base.js: a study with a binary outcome on the 0/1 (linear) scale that can be converted to log odds ratios; used by t_p8_f_5.js, t_p8_f_7.js and t_p8_c_1.js (it holds no test).
const P = require('./p8_base.js'), { path, st, act } = P, K = 0.1, FACTOR = 1 / (K * (1 - K));
// the data: 16 variants; the outcome is a case-control trait with 20,000 cases and 180,000 controls
function data(seed) { const rows = P.gwas({ n: 16, seed: seed || 21, cases: 20000 }); return { rows, linear: rows.map((r) => Object.assign({}, r, { by: r.by * K * (1 - K), sy: r.sy * K * (1 - K) })) }; }
const exposure = async (t, p, a, D) => { if (P.libDirs(a).indexOf('Scale exposure') < 0) await P.importFile(t, p, P.write(path.join(a.act.files, 'sx.csv'), D.rows, 'x'), P.facts('exposure', 'Scale exposure')); return 'lib:Scale exposure'; };
const outcome = async (t, p, a, D, name) => { if (P.libDirs(a).indexOf(name) < 0) await P.importFile(t, p, P.write(path.join(a.act.files, 'sy.csv'), D.linear, 'y'), P.facts('outcome', name, { kind: 'binary', unit_kind: 'logodds' })); return 'lib:' + name; };
const rest = (t, p) => P.checked(t, p).then(() => t.idle(p, 8000)), state = (p, y) => st(p, '((S.valid || {}).scale || []).find((x) => x.id === a) || {}', y);
async function onCheck(t, p, study) { await P.openStudy(t, p, study); await t.go(p, 'check'); await rest(t, p); }
// the study on its Check step with the counts saved, so that Convert can be pressed after the tick
async function ready(t, p, a, D, study, name) {
  const x = await exposure(t, p, a, D), y = await outcome(t, p, a, D, name); if (P.studyDirs(a.studies).indexOf(study) < 0) { await P.newStudy(t, p, study); await P.pick(p, x, y); await P.toCheck(t, p); await rest(t, p); } else await onCheck(t, p, study);
  const s = await state(p, y); if (!s.can && s.state !== 'converted') { const by = (f) => 'input[data-scm="' + y + '"][data-f="' + f + '"]'; await P.type(p, by('ncase'), '20000'); await P.type(p, by('ncontrol'), '180000'); await P.type(p, by('src'), 'Table 1'); await act(p, 'scale_counts', y); await rest(t, p); await t.until(async () => (await state(p, y)).can, 60000, 'the counts on the page'); }
  return y;
}
async function convert(t, p, y) { if (!(await p.locator(P.sel('scale_tick', y)).isChecked())) await act(p, 'scale_tick', y, 1500); await P.tap(p, 'scale_conv', y); }
const folder = (a, name) => path.join(P.libDir(a), name), recipe = (a, name) => P.json(path.join(folder(a, name), 'recipe.json'));
// old: every effect as in the file; new: every effect divided by k (1 - k); anything else is a half or a double conversion. The recipe must say the same.
function scaleOf(a, name, D) {
  const T = P.table(a, name), b = new Map(D.linear.map((r) => [r.snp, r])), on = !!recipe(a, name).scale_conversion, is = (f) => T.length === D.linear.length && T.every((r) => P.near(r.beta, b.get(r.snp).by * f, 1e-6) && P.near(r.se, b.get(r.snp).sy * f, 1e-6));
  return is(1) ? (on ? 'old values, but the recipe says converted' : 'old') : is(FACTOR) ? (on ? 'new' : 'new values, but the recipe says not converted') : 'neither old nor new: first ratio ' + (T.length ? T[0].beta / b.get(T[0].snp).by : 'no rows') + ', rows ' + T.length;
}
module.exports = { K, FACTOR, data, exposure, outcome, rest, state, onCheck, ready, convert, folder, recipe, scaleOf };
