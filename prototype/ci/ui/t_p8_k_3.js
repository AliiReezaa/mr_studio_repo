'use strict';
// t_p8_k_3.js: Phase 8, K12: MR Studio is open and idle for one hour (P8IDLE minutes, default 60): the memory does not grow. An hour of its own job: start it alone.
const P = require('./p8_base.js'), { st, cp } = P, MIN = Number(process.env.P8IDLE || 60);
const rss = (pid) => { const r = cp.spawnSync('ps', ['-o', 'rss=', '-p', String(pid)], { encoding: 'utf8' }); return Number(r.stdout.trim()) / 1024; };
P.B.run('t_p8_k_3', { 'T-1047': 5 }, async (t) => {
  let a = await P.begin(t), p = a.page; await t.part('T-1047', async () => {
    const M = await P.many(t, p, a, { tag: 'Idle', outcomes: 2 }); await P.study(t, p, { name: 'Idle', ex: M.ex, out: M.outs }); await t.go(p, 'results'); await t.idle(p, 8000); await t.sleep(120000); const js = () => p.evaluate(() => (performance.memory ? performance.memory.usedJSHeapSize / 1048576 : 0)), start = rss(a.proc.pid), page0 = await js(), L = [start]; console.log('after two quiet minutes: engine ' + start.toFixed(0) + ' MB, page ' + page0.toFixed(0) + ' MB');
    if (MIN < 60) throw new Error('the row asks for one hour'); for (let i = 1; i <= MIN; i++) { await t.sleep(60000); L.push(rss(a.proc.pid)); if (i % 10 === 0) console.log(i + ' min: engine ' + L[i].toFixed(0) + ' MB, page ' + (await js()).toFixed(0) + ' MB'); }
    const last = L.slice(-5).reduce((x, y) => x + y, 0) / 5, page1 = await js(); t.ok('T-1047', 'the engine was measured every minute and is still there', L.length === MIN + 1 && L.every((x) => x > 0) && a.proc.exitCode === null); t.ok('T-1047', 'the memory of the engine has not grown by more than 10 percent and 30 MB', last <= Math.max(start * 1.1, start + 30), start.toFixed(0) + ' MB at the start, ' + last.toFixed(0) + ' MB at the end'); t.ok('T-1047', 'the memory of the page has not doubled', page0 > 0 && page1 < 2 * page0 + 20, page0.toFixed(0) + ' MB, ' + page1.toFixed(0) + ' MB');
    await P.openStudy(t, p, 'Idle'); t.ok('T-1047', 'after the hour the app answers', (await st(p, '(S.study || {}).name')) === 'Idle'); await P.right(t, p, 'T-1047', 'with the right number', M.rows[0]);
  });
});
