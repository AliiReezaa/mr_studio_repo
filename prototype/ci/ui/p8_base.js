'use strict';
// p8_base.js: shared steps of the t_p8_*.js files (it holds no test): ending, freezing and watching the processes that the test itself started, and
// comparing the saved tables before and after. A process is touched only by its number, and only when its command line names the folder of this test.
const A = require('./act_base.js'), { B, fs, path, cp, st } = A, crypto = require('crypto');
const json = (f) => { try { return JSON.parse(fs.readFileSync(f, 'utf8')); } catch (e) { return {}; } };
const sha = (f) => crypto.createHash('sha256').update(fs.readFileSync(f)).digest('hex');
// ---- processes ---------------------------------------------------------------------------------------------------------------------------------
const alive = (pid) => { try { process.kill(pid, 0); } catch (e) { return false; } const s = cp.spawnSync('ps', ['-o', 'stat=', '-p', String(pid)], { encoding: 'utf8' }).stdout.trim(); return s !== '' && s[0] !== 'Z'; };
const command = (pid) => cp.spawnSync('ps', ['-ww', '-o', 'command=', '-p', String(pid)], { encoding: 'utf8' }).stdout.trim();
function mine(a, pid) { let env = ''; try { env = fs.readFileSync('/proc/' + pid + '/environ', 'utf8'); } catch (e) { /* only on Linux */ } const c = command(pid) + ' ' + env, k = path.basename(a.act.dir); const own = path.basename(a.studies || ''); if (!(pid > 1) || (c.indexOf(k) < 0 && !(/^Studies \d+$/.test(own) && c.indexOf(own) >= 0))) throw new Error('process ' + pid + ' was not started by this test: ' + c.slice(0, 200)); return pid; }
const gone = (t, pid) => t.until(() => !alive(pid), 20000, 'the end of process ' + pid);
async function end(t, a, pid) { process.kill(mine(a, pid), 'SIGKILL'); await gone(t, pid); }
const freeze = (a, pid) => process.kill(mine(a, pid), 'SIGSTOP');        // the process stays, but does nothing until thaw(): a task that "takes long"
const thaw = (a, pid) => { if (alive(pid)) process.kill(mine(a, pid), 'SIGCONT'); };
async function killEngine(t, a) {               // the engine of this test ends at once, without a goodbye; the page stays open until again()
  const pid = a.proc.pid, e = new Promise((r) => a.proc.once('exit', r)); if (a.proc.exitCode !== null) throw new Error('the engine had already ended'); a.proc.kill('SIGKILL'); await Promise.race([e, B.sleep(15000)]); if (alive(pid)) throw new Error('the engine is still there'); a.proc.exitCode = 137;
}
// ---- background tasks: <study>/.engine/jobs/<action>_<date>-<time>_<number>/status.json ------------------------------------------------------------
const jobsOf = (dir) => path.join(dir, '.engine', 'jobs');
const status = (job) => json(path.join(job, 'status.json'));
function jobs(dir, action) { const d = jobsOf(dir); return !fs.existsSync(d) ? [] : fs.readdirSync(d).filter((x) => new RegExp('^' + action + '_\\d{8}-\\d{6}_\\d{4}$').test(x)).map((x) => path.join(d, x)); }
const freeJobs = (a) => path.join(a.config, 'background');               // tasks that belong to no study
const newJob = (t, dir, action, before, ms) => t.until(() => jobs(dir, action).find((j) => before.indexOf(j) < 0 && status(j).pid), ms || 90000, 'the process of ' + action);
const ended = (t, job, ms) => t.until(() => status(job).state !== 'running' && status(job), ms || 600000, 'the end of ' + path.basename(job));
const tap = (p, a, v) => p.locator(A.sel(a, v) + ':visible').first().click({ timeout: 20000 });      // a press without waiting for the page to rest
async function caught(t, a, dir, action, press, after) {                 // press, wait for the process of the task, let it work for `after` ms
  const before = jobs(dir, action); await press(); const job = await newJob(t, dir, action, before), pid = status(job).pid; if (typeof after === 'function') await after(job); else await B.sleep(after === undefined ? 1500 : after);
  return { job, pid, running: status(job).state === 'running' && alive(pid) };
}
// the process is ended at the very moment a file with this name appears, changes or goes in the folder: between two writes of one action. o.pid: a number known before
// (the engine), or null: the process of the task `action` started by press(). Gives {hit: the file, pid}
async function cutAt(t, a, watchDir, rx, press, o) {
  let pid = o.pid || 0, hit = '', over = null; const wait = new Promise((r) => { over = r; }), before = o.pid ? [] : jobs(o.dir, o.action);
  const W = fs.watch(watchDir, (e, f) => { if (hit || !pid || !rx.test(String(f))) return; try { process.kill(pid, 'SIGKILL'); hit = String(f); } catch (x) { hit = 'the process had ended: ' + f; } W.close(); over(); });
  try { await press(); if (!pid) { const j = await newJob(t, o.dir, o.action, before); pid = mine(a, status(j).pid); } await Promise.race([wait, B.sleep(o.ms || 60000)]); } finally { W.close(); } if (pid && hit) await gone(t, pid).catch(() => null);
  return { hit, pid };
}
const secs = (s) => (Date.parse(String(s.finished).replace(' ', 'T')) - Date.parse(String(s.started).replace(' ', 'T'))) / 1000;
// ---- what must not change ------------------------------------------------------------------------------------------------------------------------
const TAB = /[\\/]03_pairs[\\/][^\\/]+[\\/]04_tables[\\/]/;
const snap = (dir, rx) => Object.fromEntries(A.walk(dir, rx || TAB).map((f) => [path.relative(dir, f), sha(f)]));
const changed = (b, n) => Object.keys(b).filter((k) => n[k] !== b[k]);   // changed or gone
const kept = (t, id, what, before, dir, rx) => { const c = changed(before, snap(dir, rx)), n = Object.keys(before).length; return t.ok(id, what + ' (' + n + ' files compared)', n > 0 && !c.length, n ? c.join(', ') : 'no file to compare'); };
// ---- texts ---------------------------------------------------------------------------------------------------------------------------------------
const stopped = (action, how) => 'The background task (' + action.replace(/_/g, ' ') + ') stopped before it finished: its R process ended without a result. What was saved is kept. ' + (how || 'Use Retry to start it again.');
const shows = async (t, p, s, ms) => { try { return await t.until(() => A.sees(p, s), ms || 40000, String(s)); } catch (e) { return false; } };
const say = async (p) => { const n = await A.notice(p); return (n ? 'notice: ' + n + ' | ' : '') + 'page: ' + (await A.body(p)).slice(0, 200); };
const force = (p, name, msg) => p.evaluate(([n, m]) => window.Shiny.setInputValue('act', Object.assign({ t: n, nonce: Math.random() }, m || {}), { priority: 'event' }), [name, msg]);   // only where the page hides the button for this situation
const usable = async (p, a, v) => { const l = p.locator(A.sel(a, v) + ':visible').first(); return (await l.count()) > 0 && (await l.isEnabled()) && (await l.getAttribute('aria-disabled')) !== 'true'; };
// ---- one task is ended in the middle -----------------------------------------------------------------------------------------------------------
// 6 comparisons: it was running when it was ended; the text; the button works again; no finished table changed; the second start ends well; the study opens.
// o: action, dir (folder whose jobs are looked at), root (folder of the tables), press, after (ms), text, back (async: can the button be pressed?),
//    retry (false: the own button is pressed again by o.second), second, name (the study opened at the end), pairs (number of results in it), extra (async, after the end; own comparisons), last (async, after the second start; own comparisons), ms
async function killed(t, p, a, id, o) {
  const dir = o.dir, root = o.root || o.dir, before = o.keep === false ? null : snap(root); let c = null;
  for (const w of [o.after === undefined ? 1500 : o.after, 300, 0]) { c = await caught(t, a, dir, o.action, o.press, w); if (c.running) break; console.log(o.action + ': it had already ended, tried again with less time'); await ended(t, c.job); await t.idle(p, 8000); if (o.reset) await o.reset(); }
  const t0 = Date.now(); if (c.running) await end(t, a, c.pid); t.ok(id, o.action + ': its process was working when it was ended', c.running, JSON.stringify(status(c.job)).slice(0, 200));
  const text = o.text || stopped(o.action, o.how); t.ok(id, 'the page says: ' + text, await shows(t, p, text, 45000), await say(p)); await t.idle(p, 5000);
  const back = await t.until(() => o.back(), 15000, 'the button').catch(() => false); t.ok(id, 'the button can be used again', !!back, await say(p));
  if (o.extra) await o.extra(c);
  if (before) kept(t, id, 'no finished table changed', before, root); else t.ok(id, 'the task left the state "running"', status(c.job).state === 'error', JSON.stringify(status(c.job)).slice(0, 200));
  const old = jobs(dir, o.action); if (o.retry === false) await o.second(); else await tap(p, 'job_retry');
  const j = await newJob(t, dir, o.action, old).then((x) => ended(t, x, o.ms).then((s) => ({ s, x })), (e) => ({ s: { state: String(e) } })); t.ok(id, 'started again it ends without an error', j.s.state === 'done', JSON.stringify(j.s).slice(0, 300));
  if (j.s.finished) console.log(o.action + ': ended after about ' + Math.round((t0 - Date.parse(String(status(c.job).started).replace(' ', 'T'))) / 1000) + ' s; the whole task takes ' + secs(j.s) + ' s'); await t.idle(p, 8000);
  if (o.last) await o.last(j);
  if (o.name) { await A.openStudy(t, p, o.name); const n = await results(p); t.ok(id, 'the study opens' + (o.pairs === undefined ? '' : ' with ' + o.pairs + ' results'), (await st(p, 'S.study.name')) === o.name && (o.pairs === undefined || n === o.pairs), n); }
  else { await A.home(t, p); t.ok(id, 'Home opens', (await st(p, 'S.screen')) === 'home', await st(p, 'S.screen')); }
  return c;
}
// ---- data ------------------------------------------------------------------------------------------------------------------------------------------
// one exposure and several outcomes of the same variants; o: tag, n, seed, outcomes, thetas, every gwas() setting. Returns {rows: [one list for each outcome], ex, outs}
async function many(t, p, a, o) {
  const k = o.outcomes || 3, th = o.thetas || [0.3, 0.1, -0.2, 0, 0.25, 0.15, -0.1, 0.05, 0.2, -0.3], tag = o.tag || 'Many', R = [];
  for (let i = 0; i < k; i++) R.push(A.gwas(Object.assign({ n: 30, seed: 11 }, o, { theta: th[i % th.length] })));
  const u = A.rng(99); R.forEach((r, i) => { if (i) r.forEach((x, j) => { Object.assign(x, { eaf: R[0][j].eaf, bx: R[0][j].bx, sx: R[0][j].sx, px: R[0][j].px, sy: R[0][j].sy, by: th[i % th.length] * R[0][j].bx + (u() + u() + u() + u() + u() + u() - 3) * Math.SQRT2 * R[0][j].sy }); x.py = A.pOf(x.by, x.sy); }); });
  await A.importFile(t, p, A.write(path.join(a.act.files, tag + '_x.csv'), R[0], 'x'), A.facts('exposure', tag + ' exposure', o.xf));
  const outs = []; for (let i = 0; i < k; i++) { const n = tag + ' outcome ' + (i + 1); await A.importFile(t, p, A.write(path.join(a.act.files, tag + '_y' + (i + 1) + '.csv'), R[i], 'y'), A.facts('outcome', n, o.yf, o.yb)); outs.push('lib:' + n); }
  return { rows: R, ex: 'lib:' + tag + ' exposure', outs };
}
const dirOf = (a, name) => path.join(a.studies, name);
const pairDirs = (a, name) => { const d = path.join(a.studies, name, '03_pairs'); return fs.existsSync(d) ? fs.readdirSync(d).filter((x) => /^P\d+/.test(x)).sort() : []; };
const right = async (t, p, id, what, rows, i) => { const f = await st(p, '(S.pairs[a] || {}).folder || ""', i || 0), e = f && await A.est(p, f), w = A.ivw(rows); return t.ok(id, what, !!e && A.near(Number(e.estimate), w, 1e-6), 'app ' + (e && e.estimate) + ', by hand ' + w); };
const ready = async (t, p) => { await t.go(p, 'check'); await A.checked(t, p); await t.idle(p, 5000); await A.toMethods(t, p); };      // the open study up to its Methods step
const runAgain = async (t, p, ms) => { await ready(t, p); await A.runAll(t, p, ms); };
const startRun = async (t, p, dir, n) => { const b = jobs(dir, 'run_pair'); await tap(p, 'm_next'); return t.until(() => { const j = jobs(dir, 'run_pair').filter((x) => b.indexOf(x) < 0 && status(x).pid); return j.length >= n && j.sort((x, y) => fs.statSync(x).birthtimeMs - fs.statSync(y).birthtimeMs || (x < y ? -1 : 1))[n - 1]; }, 300000, 'the process of pair ' + n); };   // Run analysis, then the job folder of the n-th pair of this run
const results = (p) => st(p, '(S.pairs || []).filter((x) => x.folder && (S.payloads || {})[x.folder]).length');
// t.part() that first starts the app again when an earlier, broken part left it without an engine or without a page
const guard = (t, get, again) => (ids, f) => t.part(ids, async () => { const a = get(); if (a.proc.exitCode !== null || a.proc.signalCode !== null || !a.page || a.page.isClosed()) await again(); await f(); });
module.exports = Object.assign({}, A, { guard, ready, runAgain, startRun, results, json, sha, alive, command, mine, end, freeze, thaw, killEngine, jobsOf, status, jobs, freeJobs, newJob, ended, tap, caught, cutAt, snap, changed, kept, stopped, shows, say, force, usable, killed, many, dirOf, pairDirs, right, TAB });
