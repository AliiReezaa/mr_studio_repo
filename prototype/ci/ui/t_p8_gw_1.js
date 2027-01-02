'use strict';
// t_p8_gw_1.js: Phase 8, F68, Q8 and F53: LD score regression and MRlap of a pair are ended in the middle; M7: their scripts are then run by hand from a copy of the study folder.
const K = require('./gw_kill.js'), { P } = K, { fs, path, st, tap } = P;
P.B.run('t_p8_gw_1', { 'T-1062': 4, 'T-1074': 4, 'T-2280': 7, 'T-2366': 7 }, async (t) => {
  let a = await K.start(t), p = a.page; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again()), nums = (f) => P.csv(f).map((r) => Object.values(r).join(',')).join('\n');
  const press = async () => { await t.until(() => P.usable(p, 'ldsc_run'), 120000, 'the button of LD score regression'); await tap(p, 'ldsc_run'); }, whole = async (dir, old) => { const j = await P.newJob(t, dir, 'ldsc', old), s = await P.ended(t, j, 900000); await t.idle(p, 8000); return s.state; };
  await part(['T-1074', 'T-2366'], async () => {
    await K.pair(t, p, a); const f = await K.folder(p), dir = P.dirOf(a, K.NAME), R = K.file(a, 'ldsc', f + '_results.csv'), before = P.snap(dir); let c = await P.caught(t, a, dir, 'ldsc', press, 5000); const on1 = c.running; await P.end(t, a, c.pid);
    t.ok('T-1074', 'the page says: ' + P.stopped('ldsc'), on1 && await P.shows(t, p, P.stopped('ldsc'), 45000), await P.say(p)); t.ok('T-1074', 'there is no result table', !fs.existsSync(R)); await t.idle(p, 5000);
    let old = P.jobs(dir, 'ldsc'); await press(); const s = await whole(dir, old), first = fs.existsSync(R) ? nums(R) : ''; t.ok('T-1074', 'the second run ends with a table', s === 'done' && first.split('\n').length >= 6, s); const shown = () => st(p, '((S.ldsc[a] || {}).rows || []).length', f), n = await shown();
    // the same pair again: an earlier result is there now
    c = await P.caught(t, a, dir, 'ldsc', press, 5000); await P.end(t, a, c.pid); t.ok('T-2366', 'its process was working when it was ended', c.running, JSON.stringify(P.status(c.job))); t.ok('T-2366', 'the page says that the LD score regression stopped', await P.shows(t, p, /The LD score regression stopped|The background task \(ldsc\) stopped before it finished/, 45000), await P.say(p)); await t.idle(p, 5000);
    t.ok('T-2366', 'the earlier result is kept, in the folder and on the page', fs.existsSync(R) && nums(R) === first && n > 0 && (await shown()) === n, n + ' rows before, ' + await shown() + ' after'); t.ok('T-2366', 'the button can be used again', await P.usable(p, 'ldsc_run'));
    old = P.jobs(dir, 'ldsc'); await press(); const z = await whole(dir, old); t.ok('T-2366', 'started again it ends without an error', z === 'done', z); t.ok('T-1074', 'an undisturbed run gives the same table as the run after the stop', first !== '' && fs.existsSync(R) && nums(R) === first);
    P.kept(t, 'T-2366', 'no finished table of the pair changed', before, dir); await P.openStudy(t, p, K.NAME); t.ok('T-2366', 'the study opens with its result', (await P.results(p)) === 1, await P.results(p));
  });
  await part('T-2280', async () => { await K.pair(t, p, a); await K.killed(t, p, a, 'T-2280', 'mrlap', 'mrlap_start', 'mrlap', 15000); });
  for (const m of ['ldsc', 'mrlap']) await part('T-1062', async () => {       // the folder of the study as it is on the disk; the script says itself: run from the study folder
    await K.pair(t, p, a); const f = await K.folder(p), c = path.join(a.act.dir, 'by hand ' + m), old = K.file(a, m, f + '_results.csv'); if (!fs.existsSync(old)) throw new Error('there is no result of ' + m); fs.cpSync(P.dirOf(a, K.NAME), c, { recursive: true }); const d = path.join(c, '04_across_pairs', m), R = path.join(d, f + '_results.csv'), X = fs.readdirSync(d).filter((x) => /\.R$/.test(x) && x.indexOf(f) === 0)[0]; if (!X) throw new Error('there is no script of ' + m); fs.rmSync(R);
    const r = P.cp.spawnSync(process.env.RBIN, ['--no-echo', '--no-restore', '--vanilla', '--file=' + path.join('04_across_pairs', m, X)], { cwd: c, encoding: 'utf8', timeout: 900000, maxBuffer: 1e8 }), out = (r.stdout || '') + (r.stderr || ''); t.ok('T-1062', m + ': the script runs by hand', r.status === 0 && fs.existsSync(R), out.slice(-300)); t.ok('T-1062', m + ': it gives the table of the app', fs.existsSync(R) && nums(R) === nums(old), fs.existsSync(R) ? nums(R).slice(0, 200) : 'no table');
  });
});
