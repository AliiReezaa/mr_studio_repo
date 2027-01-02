'use strict';
// t_p8_f_2.js: Phase 8, F8, F20 to F25, F43 and F46: each task of the Results and Instrument review steps is ended in the middle and started again.
const P = require('./p8_base.js'), H = require('./help_boxes.js'), { fs, path, st, act, tap } = P;
const NAME = 'Results tasks', TIED = ['rs9990001', 'rs9990002'];

{
  const W = { 'T-0980': 6, 'T-2247': 8, 'T-2248': 8, 'T-2249': 8, 'T-2250': 8, 'T-2251': 8, 'T-2252': 8, 'T-2270': 7, 'T-2273': 8 };
  P.B.run('t_p8_f_2', W, async (t) => {
    // 30 independent variants with an effect of 0.3, two of them palindromic, one far away from the others; and two neighbours with the same P value, of which the second has the larger |beta/SE|
    const rows = P.gwas({ n: 30, seed: 21, theta: 0.3, outliers: { 4: 12 }, pal: { 6: ['A', 'T', 0.2], 9: ['C', 'G', 0.3] } }), a0 = Object.assign({}, rows[0], { snp: TIED[0], chr: 21, pos: 40000000, ea: 'A', oa: 'G', eaf: 0.3, bx: 0.05, by: 0.016 }), b0 = Object.assign({}, a0, { snp: TIED[1], pos: 40020000, bx: 0.056, by: 0.017 }), all = rows.concat([a0, b0]);
    const same = (x) => { if (TIED.indexOf(x.snp) >= 0) x.p = '1e-60'; return x; };
    let a = await P.begin(t, { before: (d) => { H.panel(d.ld, all, { [TIED[1]]: [TIED[0], 0.99] }); } }), p = a.page; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again()); let dir = '', main = 0;
    await part(Object.keys(W), async () => {
      const q = await P.addPair(t, p, a, { rows: all, tag: 'Tied', xf: { independent: 'clump' }, xo: { map: same } }); await P.study(t, p, { name: NAME, ex: q.ex, out: q.out, methods: ['ivw_mre', 'egger', 'wm', 'cook', 'studres'] }); dir = P.dirOf(a, NAME); main = Number((await P.est(p, await st(p, 'S.pairs[0].folder'))).estimate);
    });
    const results = async () => { if ((await st(p, 'S.study && S.study.name')) !== NAME) await P.openStudy(t, p, NAME); await t.go(p, 'results'); }, review = async () => { await results(); await act(p, 'to_outliers'); await t.until(() => st(p, 'S.screen === "outliers" && (S.inst || []).length > 0'), 60000, 'the variants'); await t.idle(p, 8000); };
    const sets = () => st(p, '(S.sens || []).length'), whole = () => st(p, '(S.sens || []).every((x) => !!S.payloads[x.folder] && S.payloads[x.folder].estimates.filter((e) => e.estimand === "causal_effect" && isFinite(Number(e.estimate))).length >= 2)');
    const set = (id, action, button, o) => part(id, async () => {
      await review(); if (o && o.before) await o.before(); const n = await sets(); await P.killed(t, p, a, id, Object.assign({ action, dir, name: NAME, pairs: 1, press: () => tap(p, button), back: () => P.usable(p, button),
        extra: async () => { await t.sleep(1000); t.ok(id, 'no half set in Results', (await sets()) === n, n + ' sets before, ' + await sets() + ' after'); },
        last: async () => { await t.until(async () => (await sets()) > n, 30000).catch(() => null); t.ok(id, 'the second start gives a whole set', (await sets()) > n && await whole(), n + ' sets before, ' + await sets() + ' after'); } }, o || {}));
    });
    await set('T-2247', 'run_sens', 'run_sens', { before: async () => { await act(p, 'sel_top'); } });
    await set('T-2249', 'run_ties', 'run_ties');
    await set('T-2250', 'run_harm', 'run_palcmp');
    await part('T-2248', async () => {
      await review(); const f = await st(p, 'S.pairs[0].folder'), have = () => st(p, '((S.outl[a] || {}).scenarios || []).length', f); await P.killed(t, p, a, 'T-2248', { action: 'run_outliers', dir, name: NAME, pairs: 1, press: () => tap(p, 'run_outliers'), back: () => P.usable(p, 'run_outliers'),
        extra: async () => { t.ok('T-2248', 'no half outlier table', (await have()) === 0, await have()); },
        last: async () => { await t.until(async () => (await have()) >= 2, 30000).catch(() => null); t.ok('T-2248', 'the second start gives the table of the sets', (await have()) >= 2, await have()); } });
    });
    await part('T-2270', async () => {
      await review(); await t.until(() => P.has(p, 'out_lookup'), 30000, 'the button for the look-up (after the outlier analysis)'); const f = await st(p, 'S.pairs[0].folder');
      await P.killed(t, p, a, 'T-2270', { action: 'outlier_lookup', dir, name: NAME, pairs: 1, after: 500, press: () => tap(p, 'out_lookup'), back: () => P.usable(p, 'out_lookup'),
        extra: async () => { const b = await P.body(p); t.ok('T-2270', 'not looked up is not shown as nothing found', !(await st(p, '(S.outl[a] || {}).lookup || null', f)) && !/no (other )?(associations|traits|genes?) (was |were )?found|nothing found/i.test(b), await st(p, 'JSON.stringify((S.outl[a] || {}).lookup || null)', f)); } });
    });
    await part('T-2251', async () => {
      await results(); await act(p, 'cr_open'); await t.until(() => st(p, '((S.cr || {}).runs || []).length >= 2'), 180000, 'the list of runs'); await t.idle(p, 5000); const cmp = () => P.walk(path.join(dir, '06_comparisons'), /\.(csv|xlsx|json|svg|pdf)$/);
      const s = p.locator('select[data-f="cr_b"]'), v = await s.locator('option').evaluateAll((l) => l.map((x) => x.value)), now = await p.locator('select[data-f="cr_a"]').inputValue(); await s.selectOption(v.filter((x) => x && x !== now)[0]); await t.idle(p, 3000);
      await P.killed(t, p, a, 'T-2251', { action: 'compare_run', dir, name: NAME, pairs: 1, press: () => tap(p, 'cr_run'), back: () => P.usable(p, 'cr_run'),
        extra: async (c) => { const n = cmp().filter((x) => x.indexOf('.part/') < 0), full = ['comparison.xlsx', 'comparison_forest.pdf', 'comparison_forest.svg'].every((x) => n.some((y) => y.endsWith('/' + x))); t.ok('T-2251', 'no half table in 06_comparisons: none, or the complete set', n.length === 0 || (full && P.walk(path.join(dir, '06_comparisons'), /\.part\//).length === 0), c.job + ': ' + n.join(', ')); },
        last: async () => { await t.until(() => cmp().length > 0, 20000).catch(() => null); t.ok('T-2251', 'the second start writes the comparison and shows it', cmp().length > 0 && await st(p, '!!(S.cr.res && (S.cr.res.estimates || []).length)'), cmp().join(', ')); } });
    });
    await part('T-2252', async () => {
      await results(); await act(p, 'grid_open'); await t.until(() => st(p, '!!S.grid && Object.values(S.grid).some((g) => !!g.opt)'), 300000, 'the choices of the grid'); await t.idle(p, 5000);
      // CHANGED (T-2252): the number of combinations came later than the next tick, so 144 were ticked and the app refused the run (at most 96). Now the number is awaited after each tick
      const n = () => st(p, 'Object.values(S.grid)[0].n'), tick = async (c) => { await p.evaluate(() => { Object.values(window.__MRS.S.grid)[0].n = -1; }); await c.click(); await t.until(async () => (await n()) !== -1, 180000, 'the number of combinations'); await t.idle(p, 5000); };
      for (const k of ['pal', 'fmin', 'pthr', 'clump_r2']) if ((await n()) < 4) { const c = p.locator('[data-a="grid_v"][data-k="' + k + '"]:not(:checked):visible'); if (await c.count()) await tick(c.first()); }
      const all = await n(); if (!(all >= 3 && all <= 96)) throw new Error('3 to 96 combinations are needed, ticked: ' + all);
      const second = (job) => t.until(() => (fs.readFileSync(path.join(job, 'events.jsonl'), 'utf8').match(/grid_progress/g) || []).length >= 2, 180000, 'the second combination').catch((e) => { throw new Error(e.message + ' | events: ' + fs.readFileSync(path.join(job, 'events.jsonl'), 'utf8').slice(-900) + ' | status: ' + JSON.stringify(P.status(job))); });
      await P.killed(t, p, a, 'T-2252', { action: 'grid_run', dir, name: NAME, pairs: 1, after: second, ms: 900000, press: () => tap(p, 'grid_run'), back: () => P.usable(p, 'grid_run'),
        extra: async () => { const ok = await P.shows(t, p, /still to run|Run the remaining combinations/, 20000), g = await st(p, '[Object.values(S.grid)[0].left, Object.values(S.grid)[0].n]'); t.ok('T-2252', 'the finished combination is kept and the grid is called incomplete', ok && g[0] > 0 && g[0] < g[1], g + ' | ' + await P.say(p)); },
        last: async () => { t.ok('T-2252', 'the second start makes the rest', !!(await t.until(() => st(p, 'Object.values(S.grid)[0].left === 0 && !!Object.values(S.grid)[0].view'), 60000).catch(() => false)), await st(p, 'Object.values(S.grid)[0].left')); } });
    });
    await part('T-2273', async () => {
      await results(); const f = await st(p, 'S.pairs[0].folder'), pics = () => p.locator('figure[data-fig]').count(), T = 'The figures could not be drawn: ' + P.stopped('pair_figs');
      await P.killed(t, p, a, 'T-2273', { action: 'pair_figs', dir, name: NAME, pairs: 1, after: 3000, text: T, retry: false, press: () => tap(p, 'pair_figs'), back: () => P.usable(p, 'pair_figs'), second: () => tap(p, 'pair_figs'),
        extra: async () => { t.ok('T-2273', 'no cut picture', (await pics()) === 0 && !(await st(p, '((S.figs[a] || {}).figs || []).length', f)), await pics()); },
        last: async () => { await t.until(async () => (await pics()) > 0, 60000).catch(() => null); t.ok('T-2273', 'the second start shows the figures', (await pics()) > 0 && await st(p, '!S.figs[a].msg', f), await st(p, 'S.figs[a].msg || ""', f)); } });
    });
    // F8: the engine itself is ended, once in a sensitivity run and once while figures are drawn; the task is ended too in the second case
    await part('T-0980', async () => {
      await review(); const before = P.snap(dir), n = await sets(); await act(p, 'sel_clear').catch(() => null); await p.locator(P.sel('sel_var') + ':visible').nth(3).click(); await t.idle(p, 3000); const c = await P.caught(t, a, dir, 'run_sens', () => tap(p, 'run_sens'), 1500); await P.killEngine(t, a); const s = await P.ended(t, c.job);
      await again(); await P.openStudy(t, p, NAME); const now = Number((await P.est(p, await st(p, 'S.pairs[0].folder'))).estimate);
      t.ok('T-0980', 'killed in a sensitivity run: the main result is the same', c.running && now === main, main + ' | ' + now); P.kept(t, 'T-0980', 'no finished table changed', before, dir);
      t.ok('T-0980', 'no half row: the set is there as a whole or not at all', (await whole()) && (await sets()) - n === (s.state === 'done' ? 1 : 0), n + ' sets before, ' + await sets() + ' after, task ' + s.state);
      await results(); const b2 = P.snap(dir), d = await P.caught(t, a, dir, 'pair_figs', () => tap(p, 'pair_figs'), 3000); await P.killEngine(t, a); if (P.alive(d.pid)) await P.end(t, a, d.pid); await again(); await P.openStudy(t, p, NAME);
      t.ok('T-0980', 'killed while figures are drawn: the main result is the same', d.running && Number((await P.est(p, await st(p, 'S.pairs[0].folder'))).estimate) === main); P.kept(t, 'T-0980', 'no finished table changed there either', b2, dir);
      await results(); await tap(p, 'pair_figs'); t.ok('T-0980', 'the figures can be drawn afterwards', !!(await t.until(async () => (await p.locator('figure[data-fig]').count()) > 0, 240000).catch(() => false)), await P.say(p));
    });
  });
}
