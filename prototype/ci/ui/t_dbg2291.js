'use strict';
// t_p8_f_7.js: Phase 8, F57, F58, F60, F62, F63, F64: a run, a package or a sensitivity analysis is started while another task works. The second is refused
// with its reason, nothing is started, and the first ends with the right numbers.
const P = require('./p8_base.js'), D = require('./during_base.js'), { fs, path, st, act, tap } = P;
const BUSY = 'An analysis of this study is still running. Nothing was built; build the package when it ends, so that every table, figure and script comes from the same run.';
const PAUSED = 'The run of this study is paused, so some pairs have no result yet and the package would hold only a part of the run. Nothing was built. Go to the Run step and press Resume to finish the run, or Stop and keep results to end it there; then build the package.';
P.B.run('t_dbg2291', { 'T-2291': 12 }, async (t) => {
  let a = await P.begin(t), p = a.page, M = null; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again()), dir = (n) => P.dirOf(a, n);
  // a new study up to its Methods step with the three quick methods, nothing run yet
  const fresh = async (name, outs) => { await P.newStudy(t, p, name); await P.pick(p, M.ex, outs); await P.toCheck(t, p); await P.toMethods(t, p); await P.setMethods(p, ['ivw_mre', 'egger', 'wm']); };
  const over = async () => { await P.runDone(t, p); await t.until(() => st(p, 'S.pairs.every((x) => !x.folder || S.payloads[x.folder])'), 60000, 'the results'); await t.idle(p, 5000); };
  const built = (n) => { const d = path.join(dir(n), '05_publication'); return fs.existsSync(d) ? fs.readdirSync(d).length : 0; };
  await part(['T-2284', 'T-2285', 'T-2287', 'T-2289', 'T-2290', 'T-2291'], async () => { M = await P.many(t, p, a, { tag: 'Run', outcomes: 3 }); await P.study(t, p, { name: 'Finished', ex: M.ex, out: M.outs[0] }); });
  // F64: pause after pair 1 of 3
  const half = async (name) => {
    await fresh(name, M.outs); await P.startRun(t, p, dir(name), 1); await tap(p, 'run_toggle'); await t.until(() => st(p, 'S.run.paused && S.run.busy === false && S.run.done >= 1'), 300000, 'the pause after a pair'); await t.sleep(3000); const js = P.jobs(dir(name), 'run_pair');
    t.ok('T-2291', name + ': paused after pair 1 of 3 and nothing runs', js.length === 1 && P.status(js[0]).state === 'done' && P.pairDirs(a, name).length === 1, js.length + ' tasks, ' + P.pairDirs(a, name).join()); await t.go(p, 'export');
    await D.refused(t, p, 'T-2291', name, PAUSED, dir(name), 'build_package', () => D.hand(t, p, 'build_package', undefined, 'build_package', { items: ['text'], width_mm: 180 })); t.ok('T-2291', name + ': no package folder', built(name) === 0, built(name)); await t.go(p, 'run');
  };
  const text = async () => P.docx(path.join(await P.pack(t, p, a, ['text']), 'draft_methods_results_limitations.docx')), named = (x) => [1, 2, 3].filter((i) => x.indexOf('Run_y' + i) >= 0).join();   // CHANGED (T-2291): an imported file that states no trait is named by its file name in every final document (rule I-124), not by its name in the Data library
  await part('T-2291', async () => { await half('Resumed'); await act(p, 'run_toggle'); await over(); const x = await text(); fs.writeFileSync(path.join(process.env.OUT, 'dbg2291.txt'), x); t.ok('T-2291', 'Resume: 3 pairs have a result', (await P.results(p)) === 3, await P.results(p)); t.ok('T-2291', 'Resume: the package holds 3 pairs and misses none', named(x) === '1,2,3' && !/have no result|has no result/.test(x), named(x) + ' | ' + x.length + ' | ' + (x.match(/[^\n]*outcome[^\n]*/i) || [''])[0].slice(0, 400)); });
  await part('T-2291', async () => { await half('Ended'); await act(p, 'run_stop'); await act(p, 'run_stop_yes'); await over(); t.ok('T-2291', 'Stop and keep results: 1 pair has a result', (await P.results(p)) === 1, await P.results(p)); const x = await text(), m = x.match(/The planned analysis of [^\n]*? has no result, because its run failed or was stopped/g) || []; t.ok('T-2291', 'Stop and keep results: the package names the 2 pairs without a result', m.length === 2 && m.map(named).sort().join() === '2,3', m.length ? m.join(' | ') : named(x)); });
});
