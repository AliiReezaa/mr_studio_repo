'use strict';
// gw_kill.js: shared by t_p8_gw_1.js to t_p8_gw_3.js (it holds no test). A pair of two complete GWAS with a known answer (the case "known" of sim_genomewide.py) in the real page, with the real LD scores
// and the real European panel. Needs P8SIM (the folder that holds genomewide/known/X.tsv.gz and Y.tsv.gz), P8LDSC (w_hm3.snplist and eur_w_ld_chr) and P8LD (EUR.bed, .bim, .fam).
const P = require('./p8_base.js'), { fs, path, st, act, tap } = P;
const GONE = 'The run stopped (the app or the computer was closed). Run it again.', NAME = 'Genome-wide pair';
function need() { for (const k of ['P8SIM', 'P8LDSC', 'P8LD']) if (!process.env[k] || !fs.existsSync(process.env[k])) throw new Error(k + ' is not set or not there'); return path.join(process.env.P8SIM, 'genomewide', 'known'); }
async function start(t) { need(); return P.begin(t, { env: { MRGUI_LDSC_DIR: process.env.P8LDSC, MRGUI_LD_DIR: process.env.P8LD } }); }
async function pair(t, p, a) {
  const d = need(); for (const [n, f] of [['Known X', 'X.tsv.gz'], ['Known Y', 'Y.tsv.gz']]) if (P.libDirs(a).indexOf(n) < 0) {
    await P.impStart(t, p, path.join(d, f)); await P.impFacts(t, p, P.facts('either', n, { scope: 'genomewide', ancestry: 'EUR' })); await act(p, 'imp_next'); await t.until(() => st(p, 'S.imp.step === 4 && !!S.imp.report'), 900000, 'the report on ' + f); if (!(await st(p, 'S.imp.report.ok'))) throw new Error('refused: ' + await st(p, 'S.imp.report.errors.join(" ")'));
    await act(p, 'imp_save'); await t.until(() => st(p, '!!S.imp.saved'), 900000, 'the saved dataset'); await act(p, 'imp_done'); await t.until(() => st(p, 'S.screen === "library"'), 20000, 'the Data library'); }
  if (P.studyDirs(a.studies).indexOf(NAME) < 0) await P.study(t, p, { name: NAME, ex: 'lib:Known X', out: 'lib:Known Y', methods: ['ivw_mre'], ms: 900000 }); else { await P.openStudy(t, p, NAME); await t.go(p, 'results'); await t.idle(p, 8000); }
}
const folder = (p) => st(p, 'S.pairs[0].folder'), file = (a, m, f) => path.join(P.dirOf(a, NAME), '04_across_pairs', m, f);
// 7 comparisons for MRlap, CAUSE or MR-APSS: working, text, no result, button, the second run ends with a result, tables, the study opens. key: the place of the result in S
async function killed(t, p, a, id, m, button, key, after) {
  const f = await folder(p), S0 = () => P.json(file(a, m, f + '_status.json')), R = file(a, m, f + '_results.csv'), before = P.snap(P.dirOf(a, NAME)); if (fs.existsSync(R)) throw new Error('there is already a result of ' + m);
  await t.until(() => P.usable(p, button), 120000, 'the button ' + button); await tap(p, button); await t.until(() => S0().pid, 180000, 'the process of ' + m); const pid = S0().pid; await t.sleep(after); const on = P.alive(pid) && S0().state === 'running'; await P.end(t, a, pid);
  t.ok(id, m + ': its process was working when it was ended', on, JSON.stringify(S0())); t.ok(id, m + ': the page says: ' + GONE, await P.shows(t, p, GONE, 60000), await P.say(p)); t.ok(id, m + ': there is no result table and the page shows none', !fs.existsSync(R) && !(await st(p, '((S[a[0]][a[1]] || {}).rows || []).length', [key, f])), fs.existsSync(R));
  const b = await P.usable(p, button); t.ok(id, m + ': the button can be used again', b); const t0 = Date.now(); await tap(p, button); await t.until(() => S0().pid && S0().pid !== pid, 180000, 'the second process'); await t.until(() => S0().state !== 'running', 1200000, 'the end of the second run'); await t.until(() => st(p, '((S[a[0]][a[1]] || {}).rows || []).length > 0', [key, f]), 60000).catch(() => null);
  t.ok(id, m + ': started again it ends with a result', S0().state === 'done' && fs.existsSync(R) && P.csv(R).length >= 1 && (await st(p, '((S[a[0]][a[1]] || {}).rows || []).length > 0', [key, f])), JSON.stringify(S0())); console.log(m + ' took ' + Math.round((Date.now() - t0) / 1000) + ' s');
  P.kept(t, id, 'no finished table of the pair changed', before, P.dirOf(a, NAME)); await P.openStudy(t, p, NAME); t.ok(id, 'the study opens with its result', (await P.results(p)) === 1, await P.results(p));
}
module.exports = { P, start, pair, folder, file, killed, NAME };
