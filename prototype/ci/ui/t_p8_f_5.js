'use strict';
// t_p8_f_5.js: Phase 8, F4 and F38: the Check step. The engine or the task is ended during the preparation, at each write of a conversion to log odds
// ratios and at each write of the filling of frequencies. A dataset must then be old or new as a whole.
const P = require('./p8_base.js'), Z = require('./scale_base.js'), { fs, path, st, act, tap } = P;
const MOMENTS = [['scale01', /_scale01\./], ['logodds', /_logodds\./], ['mark', /^\.scale_swap/], ['recipe', /^recipe\.json/]];
P.B.run('t_p8_f_5', { 'T-0976': 14, 'T-2265': 9 }, async (t) => {
  const D = Z.data(), plain = P.gwas({ n: 16, seed: 51, prefix: 7000000 }); let a = await P.begin(t, { before: (d) => { P.panel(d.ld, D.rows.concat(plain)); } }), p = a.page; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  await part(['T-0976', 'T-2265'], async () => { const q = await P.addPair(t, p, a, { rows: plain, tag: 'Plain' }); await P.study(t, p, { name: 'Finished before', ex: q.ex, out: q.out }); });
  // after a cut the next reader (the Check step) completes it; then the dataset is whole, and Convert can be pressed when it is still old
  const settle = async (study, name) => { await P.home(t, p); await Z.onCheck(t, p, study); return Z.scaleOf(a, name, D); };
  await part('T-0976', async () => {
    await P.newStudy(t, p, 'Prepared'); await P.pick(p, 'lib:Plain exposure', 'lib:Plain outcome'); const d = P.dirOf(a, 'Prepared'), c = await P.caught(t, a, d, 'facts', () => tap(p, 'd_next'), 800); await P.killEngine(t, a); if (P.alive(c.pid)) await P.end(t, a, c.pid); await again(); await Z.onCheck(t, p, 'Prepared');
    t.ok('T-0976', 'killed during the preparation: Check is whole when it is opened again', c.running && (await st(p, '(S.facts || []).length')) === 1 && !(await st(p, '(S.factErr || []).join(" ")')), await st(p, '(S.factErr || []).join(" ")'));
  });
  for (const [n, rx] of MOMENTS) await part('T-0976', async () => {       // the engine and the conversion are ended at the same moment
    const name = 'Engine ' + n, study = 'Scale engine ' + n, y = await Z.ready(t, p, a, D, study, name), c = await P.cutAt(t, a, Z.folder(a, name), rx, () => Z.convert(t, p, y), { dir: P.dirOf(a, study), action: 'scale_convert' }); await P.killEngine(t, a); await again();
    const s = await settle(study, name); t.ok('T-0976', 'conversion cut at ' + n + ' (' + c.hit + '): old or new as a whole', !!c.hit && (s === 'old' || s === 'new'), s);
    if (s === 'old') { await Z.convert(t, p, y); await t.until(() => st(p, '!S.scaleBusy'), 90000, 'the conversion'); await Z.rest(t, p); } const z = Z.scaleOf(a, name, D); t.ok('T-0976', 'conversion cut at ' + n + ': in the end converted once', z === 'new', z);
  });
  // the filling of frequencies runs in the engine itself
  const blank = async (name, study) => { await P.importFile(t, p, P.write(path.join(a.act.files, 'nf.csv'), plain, 'x', { noeaf: true }), P.facts('exposure', name)); await P.newStudy(t, p, study); await P.pick(p, 'lib:' + name, 'lib:Plain outcome'); await P.toCheck(t, p); await Z.rest(t, p); };
  const full = (name) => { const T = P.table(a, name), n = T.filter((r) => r.eaf !== null).length, said = (Z.recipe(a, name).facts || {}).eaf_fill === 'panel'; return T.length !== 16 ? T.length + ' rows' : n === 0 ? (said ? 'no frequencies, but the recipe says filled' : 'old') : n === 16 ? (said ? 'new' : 'filled, but the recipe does not say that the frequencies come from the panel') : n + ' of 16 filled'; };
  for (const [n, rx] of [['the table', /^standardised/], ['the recipe', /^recipe\.json/]]) await part('T-0976', async () => {
    const name = 'Blank at ' + n, study = 'Fill at ' + n; await blank(name, study); const c = await P.cutAt(t, a, Z.folder(a, name), rx, () => tap(p, 'eaf_panel', name), { pid: a.proc.pid }); a.proc.exitCode = 137; await again(); await Z.onCheck(t, p, study); const s = full(name);
    t.ok('T-0976', 'filling cut at ' + n + ' (' + c.hit + '): old or new as a whole', !!c.hit && (s === 'old' || s === 'new'), s); if (s === 'old') { await tap(p, 'eaf_panel', name); await t.until(() => st(p, '!S.eafBusy'), 60000, 'the filling'); await Z.rest(t, p); }
    t.ok('T-0976', 'filling cut at ' + n + ': in the end filled, and its source is named', full(name) === 'new', full(name));
  });
  await part('T-0976', async () => { await P.openStudy(t, p, 'Finished before'); t.ok('T-0976', 'the finished study still has the number worked out by hand', P.near(Number((await P.est(p, await st(p, 'S.pairs[0].folder'))).estimate), P.ivw(plain), 1e-6)); });
  // F38: only the task is ended; the message, Retry and the dataset
  await part('T-2265', async () => {
    const name = 'Task only', study = 'Scale task', y = await Z.ready(t, p, a, D, study, name), dir = P.dirOf(a, study); await act(p, 'scale_tick', y, 1500);
    const reset = async () => { await Z.rest(t, p); if (Z.scaleOf(a, name, D) === 'new') { await act(p, 'scale_undo', y); await t.until(() => st(p, '!S.scaleBusy'), 60000, 'the first values'); await Z.rest(t, p); } await act(p, 'scale_tick', y, 1500); };
    await P.killed(t, p, a, 'T-2265', { action: 'scale_convert', dir, root: a.studies, name: study, after: 800, reset, press: () => tap(p, 'scale_conv', y), back: () => P.usable(p, 'job_retry'),
      extra: async () => { const s = Z.scaleOf(a, name, D); t.ok('T-2265', 'the dataset is old or new as a whole', s === 'old' || s === 'new', s); t.ok('T-2265', 'the page does not wait for the conversion', await st(p, '!S.scaleBusy')); },
      last: async () => { await t.until(() => st(p, '!S.scaleBusy'), 30000, 'the end'); const s = Z.scaleOf(a, name, D); t.ok('T-2265', 'after the second start converted once, one beta and all others', s === 'new', s); } });
  });
});
