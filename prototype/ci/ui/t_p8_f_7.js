'use strict';
// t_p8_f_7.js: Phase 8, F57, F58, F60, F62, F63, F64: a run, a package or a sensitivity analysis is started while another task works. The second is refused
// with its reason, nothing is started, and the first ends with the right numbers.
const P = require('./p8_base.js'), D = require('./during_base.js'), { fs, path, st, act, tap } = P;
const BUSY = 'An analysis of this study is still running. Nothing was built; build the package when it ends, so that every table, figure and script comes from the same run.';
const PAUSED = 'The run of this study is paused, so some pairs have no result yet and the package would hold only a part of the run. Nothing was built. Go to the Run step and press Resume to finish the run, or Stop and keep results to end it there; then build the package.';
P.B.run('t_p8_f_7', { 'T-2284': 7, 'T-2285': 5, 'T-2287': 6, 'T-2289': 5, 'T-2290': 5, 'T-2291': 12 }, async (t) => {
  let a = await P.begin(t), p = a.page, M = null; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again()), dir = (n) => P.dirOf(a, n);
  // a new study up to its Methods step with the three quick methods, nothing run yet
  const fresh = async (name, outs) => { await P.newStudy(t, p, name); await P.pick(p, M.ex, outs); await P.toCheck(t, p); await P.toMethods(t, p); await P.setMethods(p, ['ivw_mre', 'egger', 'wm']); };
  const over = async () => { await P.runDone(t, p); await t.until(() => st(p, 'S.pairs.every((x) => !x.folder || S.payloads[x.folder])'), 60000, 'the results'); await t.idle(p, 5000); };
  const built = (n) => { const d = path.join(dir(n), '05_publication'); return fs.existsSync(d) ? fs.readdirSync(d).length : 0; };
  await part(['T-2284', 'T-2285', 'T-2287', 'T-2289', 'T-2290', 'T-2291'], async () => { M = await P.many(t, p, a, { tag: 'Run', outcomes: 3 }); await P.study(t, p, { name: 'Finished', ex: M.ex, out: M.outs[0] }); });
  await part('T-2284', async () => {
    await fresh('Waiting', [M.outs[2]]); await fresh('Running', [M.outs[0], M.outs[1]]);
    await D.during(t, a, 'T-2284', dir('Running'), 'run_pair', null, async () => {
      await D.toMethods(t, p, 'Waiting');
      const n0 = P.jobs(dir('Waiting'), 'run_pair').length, W = 'The study "Running" is running. One analysis runs at a time'; t.ok('T-2284', 'the page: says "' + W + '" and has no Run button', await P.shows(t, p, W, 45000) && await p.locator('[data-a="m_next"]:visible').count() === 0, await P.say(p)); await t.sleep(3000); t.ok('T-2284', 'the page: nothing is started', P.jobs(dir('Waiting'), 'run_pair').length === n0);   // the page takes the button away and says why
      await D.refused(t, p, 'T-2284', 'the engine', 'A run is already going on in "Running". Wait until it ends, or stop it there, before starting another.', dir('Waiting'), 'run_pair', () => P.force(p, 'run_all', { study: 'Waiting', total: 1, pairs: [{ ex: M.ex, out: M.outs[2], methods: ['ivw_mre'] }], design: [] }));   // the page stops this press itself, so the engine is asked directly
    }, { job: () => P.startRun(t, p, dir('Running'), 1) });
    await t.until(() => P.jobs(dir('Running'), 'run_pair').filter((j) => P.status(j).state === 'done').length === 2, 300000, 'both pairs of the first run'); await P.openStudy(t, p, 'Running'); for (const i of [0, 1]) await P.right(t, p, 'T-2284', 'pair ' + (i + 1) + ' of the first run has the number worked out by hand', M.rows[i], i);
  });
  await part('T-2285', async () => {
    await D.at(t, p, 'Finished', 'export'); const n = built('Finished');
    await D.during(t, a, 'T-2285', dir('Finished'), 'build_package', () => tap(p, 'build_package'), async () => { await D.toMethods(t, p, 'Finished'); await D.refused(t, p, 'T-2285', 'a run', 'The publication package of this study is being built from the saved results. Start the run when the package is ready.', dir('Finished'), 'run_pair', () => tap(p, 'm_next')); });
    await t.until(() => st(p, '!S.pkgBusy'), 30000, 'the end of the package on the page'); t.ok('T-2285', 'the package is built', (await st(p, '!!S.pkg && S.pkg.ok === true')) && built('Finished') === n + 1, built('Finished') + ' packages'); await P.openStudy(t, p, 'Finished'); await P.right(t, p, 'T-2285', 'the study has the number worked out by hand', M.rows[0]);
  });
  await part('T-2287', async () => {
    await fresh('Package early', [M.outs[1]]); await D.during(t, a, 'T-2287', dir('Package early'), 'run_pair', null, async () => { await t.go(p, 'export'); await D.refused(t, p, 'T-2287', 'the package', BUSY, dir('Package early'), 'build_package', () => D.hand(t, p, 'build_package', undefined, 'build_package', { items: ['text'], width_mm: 180 })); t.ok('T-2287', 'there is no package folder', built('Package early') === 0, built('Package early')); }, { job: () => P.startRun(t, p, dir('Package early'), 1) });
    await over(); await P.right(t, p, 'T-2287', 'the run ends with the number worked out by hand', M.rows[1]); await P.pack(t, p, a, ['text']); t.ok('T-2287', 'afterwards the package can be built', built('Package early') === 1, built('Package early'));
  });
  await part('T-2289', async () => {
    await D.review(t, p, 'Finished'); const n = await st(p, '(S.sens || []).length'); await act(p, 'sel_top'); const gone = await st(p, 'S.sel.slice()'), x = await D.pairArgs(p);
    await D.during(t, a, 'T-2289', dir('Finished'), 'run_sens', () => tap(p, 'run_sens'), async () => { await D.refused(t, p, 'T-2289', 'a second sensitivity analysis', 'Another sensitivity analysis of this study is still running. Nothing was started; start this one when it ends.', dir('Finished'), 'run_harm', () => D.hand(t, p, 'run_palcmp', undefined, 'run_harm', Object.assign({ actions: [1, 3] }, x))); });
    await t.until(async () => (await st(p, '(S.sens || []).length')) > n, 60000, 'the set'); await t.idle(p, 5000); const f = await st(p, 'S.sens[S.sens.length - 1].folder'), e = await P.est(p, f), left = M.rows[0].filter((r) => gone.indexOf(r.snp) < 0);
    t.ok('T-2289', 'the first ends with the number worked out by hand without the ' + gone.length + ' variants', gone.length > 0 && left.length === M.rows[0].length - gone.length && !!e && P.near(Number(e.estimate), P.ivw(left), 1e-6), 'app ' + (e && e.estimate) + ', by hand ' + P.ivw(left)); t.ok('T-2289', 'only one set was added', (await st(p, '(S.sens || []).length')) === n + 1, await st(p, '(S.sens || []).length'));
  });
  await part('T-2290', async () => {
    await D.at(t, p, 'Finished', 'export'); const n = built('Finished');
    await D.during(t, a, 'T-2290', dir('Finished'), 'build_package', () => tap(p, 'build_package'), async () => { await D.review(t, p, 'Finished'); await act(p, 'sel_top'); const x = await D.pairArgs(p), rm = await st(p, 'S.sel'); await D.refused(t, p, 'T-2290', 'a sensitivity analysis', 'The publication package of this study is being built. Nothing was started; start this one when it ends.', dir('Finished'), 'run_sens', () => D.hand(t, p, 'run_sens', undefined, 'run_sens', Object.assign({ remove: rm, why: 'test' }, x))); });
    await t.until(() => st(p, '!S.pkgBusy'), 30000, 'the end of the package on the page'); t.ok('T-2290', 'the package is built', (await st(p, '!!S.pkg && S.pkg.ok === true')) && built('Finished') === n + 1, built('Finished') + ' packages'); await P.openStudy(t, p, 'Finished'); await P.right(t, p, 'T-2290', 'the study has the number worked out by hand', M.rows[0]);
  });
  // F64: pause after pair 1 of 3
  const half = async (name) => {
    await fresh(name, M.outs); await P.startRun(t, p, dir(name), 1); await tap(p, 'run_toggle'); await t.until(() => st(p, 'S.run.paused && S.run.busy === false && S.run.done >= 1'), 300000, 'the pause after a pair'); await t.sleep(3000); const js = P.jobs(dir(name), 'run_pair');
    t.ok('T-2291', name + ': paused after pair 1 of 3 and nothing runs', js.length === 1 && P.status(js[0]).state === 'done' && P.pairDirs(a, name).length === 1, js.length + ' tasks, ' + P.pairDirs(a, name).join()); await t.go(p, 'export');
    await D.refused(t, p, 'T-2291', name, PAUSED, dir(name), 'build_package', () => D.hand(t, p, 'build_package', undefined, 'build_package', { items: ['text'], width_mm: 180 })); t.ok('T-2291', name + ': no package folder', built(name) === 0, built(name)); await t.go(p, 'run');
  };
  const text = async () => P.docx(path.join(await P.pack(t, p, a, ['text']), 'draft_methods_results_limitations.docx')), named = (x) => [1, 2, 3].filter((i) => x.indexOf('Run_y' + i) >= 0).join();   // CHANGED (T-2291): an imported file that states no trait is named by its file name in every final document (rule I-124), not by its name in the Data library
  await part('T-2291', async () => { await half('Resumed'); await act(p, 'run_toggle'); await over(); const x = await text(); t.ok('T-2291', 'Resume: 3 pairs have a result', (await P.results(p)) === 3, await P.results(p)); t.ok('T-2291', 'Resume: the package holds 3 pairs and misses none', named(x) === '1,2,3' && !/have no result|has no result/.test(x), named(x) + ' | ' + x.length + ' | ' + (x.match(/[^\n]*outcome[^\n]*/i) || [''])[0].slice(0, 400)); });
  await part('T-2291', async () => { await half('Ended'); await act(p, 'run_stop'); await act(p, 'run_stop_yes'); await over(); t.ok('T-2291', 'Stop and keep results: 1 pair has a result', (await P.results(p)) === 1, await P.results(p)); const x = await text(), m = x.match(/The planned analysis of [^\n]*? has no result, because its run failed or was stopped/g) || []; t.ok('T-2291', 'Stop and keep results: the package names the 2 pairs without a result', m.length === 2 && m.map(named).sort().join() === '2,3', m.length ? m.join(' | ') : named(x)); });
});
