'use strict';
// during_base.js: a second start while a first task works; used by t_p8_f_7.js and t_p8_f_10.js (it holds no test).
// The first task is stopped for a while (SIGSTOP on its own process) and goes on afterwards (SIGCONT), so "while it works" does not depend on the speed of the machine.
const P = require('./p8_base.js'), { st, act, tap } = P;
// press() starts the task `action` of the folder dir (or o.job() gives the folder of the task); f(job) is done while it is held. 1 comparison: it was still going on at the end of f
async function during(t, a, id, dir, action, press, f, o) {
  const before = P.jobs(dir, action); let job; if (o && o.job) job = await o.job(); else { await press(); job = await P.newJob(t, dir, action, before); } const pid = P.status(job).pid; P.freeze(a, pid); let on = false;
  try { if (P.status(job).state !== 'running') throw new Error(action + ' had ended before it could be held'); await f(job); on = P.status(job).state === 'running' && P.alive(pid); } finally { P.thaw(a, pid); }
  for (const x of [].concat(id)) t.ok(x, 'the first task (' + action + ') was going on all the time', on, JSON.stringify(P.status(job)).slice(0, 200)); const s = await P.ended(t, job); if (s.state !== 'done') throw new Error(action + ' ended with: ' + JSON.stringify(s).slice(0, 300)); return job;
}
const clear = (p) => p.evaluate(() => { const S = window.__MRS.S; S.notice = null; S.scaleMsg = ''; if (S.pkg && S.pkg.ok === false) S.pkg = null; window.__MRS.render(); });   // the message of an earlier refusal goes, so that it cannot answer for this one
// 2 comparisons: the text, and that no task `action` was started in dir
async function refused(t, p, id, what, text, dir, action, press) {
  await clear(p); await t.until(async () => !(await P.sees(p, text)), 10000, 'the page without the earlier message'); const n = P.jobs(dir, action).length; await press();
  t.ok(id, what + ': "' + text + '"', await P.shows(t, p, text, 45000), await P.say(p)); await t.sleep(3000); t.ok(id, what + ': nothing is started', P.jobs(dir, action).length === n, P.jobs(dir, action).length + ' tasks, before ' + n);
}
// a real press when the page allows one; otherwise (the page has already switched the button off) the same request is sent to the engine, which must refuse it too
async function hand(t, p, button, v, name, args) { if (await P.usable(p, button, v)) return tap(p, button, v); console.log(button + ' is switched off on the page; the request is sent without it'); return P.force(p, name, args); }
const pairArgs = (p) => st(p, '((x) => ({ folder: x.folder, ex: x.ex, out: x.out, pthr: x.pthr || null, methods: ["ivw_mre"], params: S.params }))(S.pairs[0])');
const at = async (t, p, name, s) => { if ((await st(p, 'S.study && S.study.name')) !== name) await P.openStudy(t, p, name); await t.go(p, s); await t.idle(p, 5000); };
const review = async (t, p, name) => { await at(t, p, name, 'results'); await act(p, 'to_outliers'); await t.until(() => st(p, 'S.screen === "outliers" && (S.inst || []).length > 0'), 60000, 'the variants'); await t.idle(p, 8000); };
const toMethods = async (t, p, name) => { await at(t, p, name, 'check'); await P.checked(t, p); await t.idle(p, 5000); await P.toMethods(t, p); };
module.exports = { during, clear, refused, hand, pairArgs, at, review, toMethods };
