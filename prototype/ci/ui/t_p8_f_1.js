'use strict';
// t_p8_f_1.js: Phase 8, F1, F2, F5, F6, F7, F11, F17, F19 and L5: the engine, the task of a pair or both are ended at the steps Question, Methods and Run.
const P = require('./p8_base.js'), { B, fs, path, st, act, tap } = P, cp = require('child_process'), crypto = require('crypto');
const M3 = ['ivw_mre', 'egger', 'wm'], INTR = 'The last run was interrupted', STILL = 'A run is still finishing';
// F11: the engine with a parent process of the test instead of the test itself (as ui_base.js start(), only parent_pid is another one)
async function childOf(a, ppid) {
  const env = Object.assign({}, process.env, { MRGUI_STUDIES_DIR: a.studies, MRGUI_CONFIG_DIR: a.config, MRGUI_PUBMED: 'off', OMP_NUM_THREADS: '1' }, a.act.env), log = path.join(process.env.OUT || '.', 'engine_f11.log'), token = crypto.randomBytes(32).toString('hex');
  const proc = cp.spawn(process.env.RBIN, ['--no-echo', '--no-restore', '--vanilla', '--file=' + path.join(process.env.ENGINE, 'main.R')], { env, cwd: a.act.dir, stdio: ['pipe', 'pipe', fs.openSync(log, 'w')] });
  proc.stdin.write(JSON.stringify({ secret: crypto.randomBytes(32).toString('hex'), login_token: token, parent_pid: ppid }) + '\n'); proc.stdin.end(); let b = ''; proc.stdout.on('data', (d) => { b += d; });
  await B.until(() => /\{"ready".*?\}/.test(b), 180000, 'the engine of F11'); const port = JSON.parse(b.match(/\{"ready".*?\}/)[0]).port;
  return { dir: a.dir, studies: a.studies, config: a.config, port, token, proc, log, url: 'http://127.0.0.1:' + port, act: a.act, win: {} };
}
B.run('t_p8_f_1', { 'T-0973': 2, 'T-0974': 7, 'T-0977': 2, 'T-0978': 12, 'T-0979': 4, 'T-0983': 4, 'T-0989': 6, 'T-2246': 8, 'T-1052': 2 }, async (t) => {
  let a = await P.begin(t), p = a.page; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  await part('T-0973', async () => {
    await P.home(t, p); await act(p, 'new'); await P.type(p, '#nm', 'Half named'); await P.killEngine(t, a); await again();
    t.ok('T-0973', 'the window comes back at the start', (await st(p, 'S.screen')) === 'home' && !(await st(p, 'S.study')), await st(p, 'S.screen'));
    t.ok('T-0973', 'no half study', !fs.existsSync(P.dirOf(a, 'Half named')) && !P.studyDirs(a.studies).length, fs.readdirSync(a.studies).join(', '));
  });
  // the study is there and opens, or its name can still be used. The first five kills come after a time; the last two at the moment the folder is made,
  // which is the time between the folder and its database
  const F2 = [0, 50, 200, 400, 1000, 'folder', 'folder'];
  for (let i = 0; i < F2.length; i++) await part('T-0974', async () => {
    const w = F2[i], name = 'Kill ' + (i + 1); await P.home(t, p); await act(p, 'new'); await P.type(p, '#nm', name); let hit = null;
    const made = w === 'folder' ? new Promise((ok) => { const W = fs.watch(a.studies, (e, f) => { if (String(f) === name) { W.close(); ok(true); } }); setTimeout(() => { W.close(); ok(false); }, 30000); }) : null;
    await tap(p, 'q_next'); if (made) hit = await made; else await t.sleep(w); await P.killEngine(t, a); const folder = fs.existsSync(P.dirOf(a, name)), db = P.isStudy(P.dirOf(a, name)); await again();
    const listed = await t.until(() => st(p, '(S.studies || []).some((x) => x.name === a)', name), 8000).catch(() => false); let good = false;
    try { if (listed) await P.openStudy(t, p, name); else { await P.home(t, p); await act(p, 'new'); await P.type(p, '#nm', name); await act(p, 'q_next'); await t.until(() => st(p, '!!S.study && S.study.name === a && S.screen === "data"', name), 20000); } good = (await st(p, 'S.study.name')) === name; } catch (e) { }
    t.ok('T-0974', 'killed ' + (made ? 'when the folder appeared' : w + ' ms after Continue') + ': the study opens, or its name can be used', good && (!made || hit), 'folder ' + folder + ', database ' + db + ', listed ' + listed + ', page: ' + await st(p, 'String(S.err || (S.notice && S.notice.msg) || "")'));
  });
  let D = null; await part(['T-0977', 'T-0978', 'T-0979', 'T-2246', 'T-0989'], async () => { await P.home(t, p); D = await P.many(t, p, a, { tag: 'Ten', outcomes: 10 }); });
  await part('T-0977', async () => {
    await P.newStudy(t, p, 'Ticks'); await P.pick(p, D.ex, D.outs[0]); await P.toCheck(t, p); await P.toMethods(t, p); await P.setMethods(p, ['ivw_mre', 'wm'], { steiger: false, loo: true }); await t.sleep(1000); const want = (await st(p, 'S.methods')).slice().sort().join();
    await P.killEngine(t, a); await again(); await P.openStudy(t, p, 'Ticks'); await P.ready(t, p); const have = (await st(p, 'S.methods')).slice().sort().join();
    t.ok('T-0977', 'the ticked methods are kept', want === 'ivw_mre,wm' && have === want, want + ' | ' + have); t.ok('T-0977', 'the leave-one-out switch is kept', (await st(p, '!!S.loo')) === true && !(await st(p, '!!S.steiger')), await st(p, '[S.loo, S.steiger]'));
  });
  const fill = async (name, outs) => { await P.newStudy(t, p, name); await P.pick(p, D.ex, outs); await P.toCheck(t, p); await P.toMethods(t, p); await P.setMethods(p, M3); };
  await part('T-0978', async () => {
    const name = 'Run three', dir = P.dirOf(a, name); await fill(name, D.outs.slice(0, 3)); const j2 = await P.startRun(t, p, dir, 2); await t.sleep(1500); const pid = P.status(j2).pid, one = P.snap(dir); P.freeze(a, pid);      // held, so that the restart surely falls into the run
    await P.killEngine(t, a); await t.sleep(3000); t.ok('T-0978', 'the task of pair 2 lives on without the engine', P.alive(pid) && P.status(j2).state === 'running', JSON.stringify(P.status(j2)));
    await again(); await P.openStudy(t, p, name); t.ok('T-0978', 'the run is found again: ' + STILL, await P.shows(t, p, STILL, 30000), await P.say(p)); P.thaw(a, pid); const s = await P.ended(t, j2);
    t.ok('T-0978', 'pair 2 ends in its own process and its result is there', s.state === 'done' && !!(await t.until(async () => (await P.results(p)) === 2, 60000).catch(() => false)), s.state + ', ' + await P.results(p));
    await P.runAgain(t, p); const log = (await st(p, '(S.run.log || []).join(" | ")')); t.ok('T-0978', 'pair 1 is reused', log.indexOf('Pair 1: nothing changed, saved results reused') >= 0, log); P.kept(t, 'T-0978', 'the tables of pair 1 are the same', one, dir);
    for (let i = 0; i < 3; i++) await P.right(t, p, 'T-0978', 'pair ' + (i + 1) + ' has the number worked out by hand', D.rows[i], i);
    const n2 = 'Run both', d2 = P.dirOf(a, n2); await fill(n2, D.outs.slice(0, 3)); const k2 = await P.startRun(t, p, d2, 2); await t.sleep(1500); const q = P.status(k2).pid, o2 = P.snap(d2); await P.killEngine(t, a); await P.end(t, a, q); await again(); await P.openStudy(t, p, n2);      // the engine and the task
    t.ok('T-0978', 'engine and task ended: ' + INTR, await P.shows(t, p, INTR, 30000), await P.say(p)); t.ok('T-0978', 'with Later and Go to Methods', (await P.has(p, 'dialog_close')) && (await P.has(p, 'intr_methods')), await P.say(p));
    await act(p, 'intr_methods'); t.ok('T-0978', 'Go to Methods opens Methods', !!(await t.until(() => st(p, 'S.screen === "methods" && !!S.feas'), 120000).catch(() => false)), await st(p, 'S.screen')); await P.runAll(t, p);
    t.ok('T-0978', 'the run then has all 3 pairs and pair 1 is unchanged', (await P.results(p)) === 3 && Object.keys(o2).length > 0 && !P.changed(o2, P.snap(d2)).length, await P.results(p) + ' ' + P.changed(o2, P.snap(d2)).join());
  });
  await part(['T-0979', 'T-2246', 'T-1052'], async () => {
    const name = 'Task killed', dir = P.dirOf(a, name), T = P.stopped('run_pair', 'Run the study again to finish it.'); await fill(name, D.outs.slice(0, 2)); const j2 = await P.startRun(t, p, dir, 2); await t.sleep(1500); const one = P.snap(dir), on = P.status(j2).state === 'running', d2 = P.pairDirs(a, name); await P.end(t, a, P.status(j2).pid);
    const saw = await P.shows(t, p, T, 45000); t.ok('T-0979', 'the page says: ' + T, saw, await P.say(p)); t.ok('T-1052', 'a task that the system ends: the same text', saw, await P.say(p)); await P.runDone(t, p, 120000).catch(() => null);
    t.ok('T-0979', 'the run ends, it does not wait for ever', await st(p, '!!S.run && S.run.state === "done"'), await st(p, 'S.run && S.run.state')); t.ok('T-1052', 'the engine goes on', a.proc.exitCode === null && (await P.results(p)) === 1, await P.results(p));
    t.ok('T-2246', 'the process of run_pair was working when it was ended', on, JSON.stringify(P.status(j2))); t.ok('T-2246', 'the text of F7', saw); P.kept(t, 'T-2246', 'the finished pair keeps its SHA-256', one, dir);
    await P.ready(t, p); t.ok('T-2246', 'Run analysis can be pressed again', await P.usable(p, 'm_next')); await P.runAll(t, p); P.kept(t, 'T-2246', 'also after the second run', one, dir); await P.right(t, p, 'T-2246', 'the pair is calculated again as a whole', D.rows[1], 1);
    const e = P.walk(dir, P.TAB).filter((f) => f.indexOf(path.sep + (P.pairDirs(a, name)[1] || '?') + path.sep) >= 0); t.ok('T-2246', 'its tables are there', e.length > 0 && P.pairDirs(a, name).length === 2, d2.join() + ' | ' + P.pairDirs(a, name).join());
    t.ok('T-0979', 'after the second run both pairs have a result', (await P.results(p)) === 2, await P.results(p)); await P.openStudy(t, p, name); t.ok('T-2246', 'the study opens', (await P.results(p)) === 2, await P.results(p)); t.ok('T-0979', 'nothing of the finished pair was calculated again', !P.changed(one, P.snap(dir)).length);
  });
  await part('T-0989', async () => {
    const name = 'Run ten', dir = P.dirOf(a, name); await fill(name, D.outs); const j2 = await P.startRun(t, p, dir, 2); await t.sleep(1000); await P.killEngine(t, a); const s = await P.ended(t, j2); await t.sleep(15000);
    t.ok('T-0989', 'pair 2 ends in its own process', s.state === 'done', JSON.stringify(s)); t.ok('T-0989', 'the other 8 were not started', P.jobs(dir, 'run_pair').length === 2, P.jobs(dir, 'run_pair').length); const two = P.snap(dir);
    await again(); await P.openStudy(t, p, name); const b = await P.body(p); t.ok('T-0989', 'the page says that 8 pairs are missing', /\b8 (of (the )?10 )?(pairs?|analyses)\b/i.test(b) || /\b2 of 10\b/.test(b), b.slice(0, 300));
    await P.runAgain(t, p, 900000); const log = await st(p, '(S.run.log || []).filter((x) => x.indexOf("saved results reused") >= 0).length'); t.ok('T-0989', 'a new run reuses 2 pairs', log === 2, log); t.ok('T-0989', 'and has all 10', (await P.results(p)) === 10, await P.results(p)); P.kept(t, 'T-0989', 'pairs 1 and 2 are not changed', two, dir);
  });
  await part('T-0983', async () => {
    const name = 'Window killed', dir = P.dirOf(a, name); await fill(name, D.outs.slice(0, 2)); await t.stop(a); const par = cp.spawn(process.execPath, ['-e', 'setInterval(() => {}, 1000)'], { stdio: 'ignore' }), w = await childOf(a, par.pid);
    try { await t.open(w, {}); const q = w.page; await P.openStudy(t, q, name); await P.ready(t, q); const j = await P.startRun(t, q, dir, 1); await t.sleep(1500); const pid = P.status(j).pid; par.kill('SIGKILL');
      t.ok('T-0983', 'the engine ends by itself', !!(await t.until(() => w.proc.exitCode !== null || w.proc.signalCode !== null, 20000).catch(() => false)), w.proc.exitCode);
      const s = await P.ended(t, j, 300000).catch(() => P.status(j)); t.ok('T-0983', 'the task goes on to its end, or it is stopped', s.state === 'done' || s.state === 'error' || !P.alive(pid), JSON.stringify(s)); t.ok('T-0983', 'no process stays', !!(await t.until(() => !P.alive(pid), 30000).catch(() => false)) && !P.alive(w.proc.pid));
    } finally { par.kill('SIGKILL'); await t.stop(w); }
    a = await P.again(t, a); p = a.page; await P.openStudy(t, p, name); t.ok('T-0983', 'the study opens with pair 1, or says that the run was interrupted', (await P.results(p)) === 1 || await P.sees(p, INTR), await P.say(p));
  });
});
