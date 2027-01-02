'use strict';
// t_p8_f_4.js: Phase 8, F28, F30 to F33, F36 and F37: the tasks that prepare the Check step of each kind of study, and the two that combine finished pairs, are ended in the middle.
const P = require('./p8_base.js'), { st, tap } = P, M = ['ivw_mre', 'egger', 'wm', 'mvivw'];
P.B.run('t_p8_f_4', { 'T-2263': 8, 'T-2255': 8, 'T-2257': 8, 'T-2258': 8, 'T-2259': 8, 'T-2260': 8, 'T-2264': 9 }, async (t) => {
  // three traits with effects of their own at the same 24 variants, and one outcome: each trait can be exposure, mediator or outcome
  const base = P.gwas({ n: 24, seed: 41 }), u = P.rng(77), nor = () => Math.sqrt(-2 * Math.log(1 - u())) * Math.cos(2 * Math.PI * u()), W = ['A', 'B'].map(() => base.map((r) => { const b = (u() < 0.5 ? -1 : 1) * (0.035 + 0.05 * u()); return Object.assign({}, r, { bx: b, px: P.pOf(b, r.sx) }); }));
  const Y = base.map((r, i) => { const b = 0.3 * W[0][i].bx + 0.15 * W[1][i].bx + nor() * r.sy; return Object.assign({}, r, { by: b, py: P.pOf(b, r.sy) }); }), id = (x) => 'lib:Trait ' + x, OUT = 'lib:Outcome Y';
  let a = await P.begin(t, { before: (d) => { P.panel(d.ld, base); } }), p = a.page; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again()), F = (n) => require('path').join(a.act.files, n + '.csv');
  const all = ['T-2263', 'T-2255', 'T-2257', 'T-2258', 'T-2259', 'T-2260', 'T-2264'];
  await part(all, async () => {             // the data, and one finished study whose tables must never change
    for (const [i, n] of ['A', 'B'].entries()) await P.importFile(t, p, P.write(F(n), W[i], 'x'), P.facts('either', 'Trait ' + n)); await P.importFile(t, p, P.write(F('y'), Y, 'y'), P.facts('outcome', 'Outcome Y'));
    await P.study(t, p, { name: 'Finished before', ex: id('A'), out: OUT });
  });
  const open = async (n) => { await P.home(t, p); await P.openStudy(t, p, n); };
  // the preparation starts when Check is opened; nothing of it may be used when it was cut
  const prep = (rid, action, kind, name, ex, out, med, good, more) => part(rid, async () => {
    await P.newStudy(t, p, name, kind); await P.pick(p, ex, out, med); await P.home(t, p); const press = async () => { await open(name); await p.evaluate(() => window.__MRS.go('check')); };
    await P.killed(t, p, a, rid, { action, dir: P.dirOf(a, name), root: a.studies, name, after: 300, press, back: () => P.usable(p, 'job_retry'),
      extra: async () => { const n = await st(p, '(S.facts || []).length'), next = (await P.has(p, 'c_next')) && await P.usable(p, 'c_next'); t.ok(rid, 'nothing half prepared is used: no check result, and Methods does not open', n === 0 && !next, n + ', Continue ' + next); if (more) await more(); },
      last: async () => { const ok = await P.checked(t, p).then(() => true, () => false); t.ok(rid, 'the second start leads to the whole Check step', ok && await st(p, '(S.facts || []).length > 0 && !(S.factErr || []).length') && await good(), await st(p, '[(S.facts || []).length, (S.factErr || []).join(" ")]')); } });
  });
  await prep('T-2263', 'out_prepare', 'basic', 'Cut outcome', id('A'), OUT, null, async () => (await st(p, 'S.facts.length')) === 1);
  await prep('T-2264', 'facts', 'basic', 'Cut facts', id('A'), OUT, null, async () => (await st(p, 'S.facts.length')) === 1, async () => { await P.tap(p, 'nav', 'run').catch(() => null); t.ok('T-2264', 'Run is not offered as if all were checked', !(await P.has(p, 'm_next')) || !(await P.usable(p, 'm_next')), await st(p, 'S.screen')); await p.evaluate(() => window.__MRS.go('check', true)); });
  await prep('T-2255', 'mv_prepare', 'multi', 'Cut joint', [id('A'), id('B')], OUT, null, () => st(p, 'S.facts.some((f) => Array.isArray(f.exposures) ? f.exposures.length === 2 : /\\+/.test(String(f.exposure)))'));
  await prep('T-2258', 'med_prepare', 'mediation', 'Cut mediators', id('A'), OUT, id('B'), () => st(p, 'S.pairs.length === S.facts.length && S.pairs.length >= 3'));
  await prep('T-2259', 'bidir_prepare', 'bidir', 'Cut reverse', id('A'), id('B'), null, () => st(p, 'S.pairs.filter((x) => x.rev).length === 1 && S.facts.length === 2'));
  // the two tasks that run after the pairs, and each time the finished study is opened
  const after = (rid, action, kind, name, pick, methods, pairs, none, whole) => part(rid, async () => {
    await P.study(t, p, Object.assign({ name, kind, methods }, pick)); const d = P.dirOf(a, name); await t.until(() => P.jobs(d, action).length > 0 && P.jobs(d, action).every((j) => P.status(j).state !== 'running'), 300000, 'the first ' + action); await P.home(t, p);
    await P.killed(t, p, a, rid, { action, dir: d, root: a.studies, name, pairs, after: 1200, press: async () => { await P.home(t, p); await t.go(p, 'studies'); await tap(p, 'open', name); }, back: () => P.usable(p, 'job_retry'),
      extra: async () => t.ok(rid, none[0], await none[1](), await P.say(p)), last: async () => t.ok(rid, whole[0], !!(await t.until(whole[1], 30000).catch(() => false)), await P.say(p)) });
  });
  await part('T-2257', async () => {        // a mediation study: the question about the overlap of exposure and mediator is answered on the Check step first
    const name = 'Cut mediation', rid = 'T-2257'; await P.newStudy(t, p, name, 'mediation'); await P.pick(p, id('A'), OUT, id('B')); await P.toCheck(t, p); await P.act(p, 'mvo_open'); await P.act(p, 'mvo_ans', [id('A'), id('B')].sort().join(' & ') + '|zero'); if (await st(p, '!!S.mvoOpen')) await P.act(p, 'mvo_close'); await P.toMethods(t, p); await P.setMethods(p, M); await P.runAll(t, p);
    const d = P.dirOf(a, name), n = await P.results(p); await t.until(() => P.jobs(d, 'mediation').length > 0 && P.jobs(d, 'mediation').every((j) => P.status(j).state !== 'running'), 300000, 'the first mediation');
    await P.killed(t, p, a, rid, { action: 'mediation', dir: d, root: a.studies, name, pairs: n, after: 1200, press: async () => { await P.home(t, p); await t.go(p, 'studies'); await tap(p, 'open', name); }, back: () => P.usable(p, 'job_retry'),
      extra: async () => { const r = await st(p, '((S.medRes || {}).rows || []).filter((x) => /indirect/i.test(JSON.stringify(x))).length'); t.ok(rid, 'no indirect effect without its interval', r === 0, r); },
      last: async () => t.ok(rid, 'the second start shows the indirect effect with its interval', !!(await t.until(() => st(p, '((S.medRes || {}).rows || []).filter((x) => /indirect/i.test(JSON.stringify(x)) && isFinite(Number(x.ci_lower)) && isFinite(Number(x.ci_upper)) && Number(x.ci_lower) < Number(x.ci_upper)).length >= 1'), 30000).catch(() => false)), await st(p, 'JSON.stringify(S.medRes || null).slice(0, 300)')) });
  });
  await after('T-2260', 'bidir_cml', 'bidir', 'Cut both ways', { ex: id('A'), out: id('B') }, ['ivw_mre', 'wm'], 2, ['no result of one direction only', () => st(p, '!(S.bcml || []).length')], ['the second start gives both directions', () => st(p, '(S.bcml || []).length >= 2')]);
});
