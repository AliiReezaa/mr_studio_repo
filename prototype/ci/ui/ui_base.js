'use strict';
// ui_base.js: the real engine and the real page of MR Studio in a real browser, as the desktop window does it (main.R, one-time login, page).
// Only the window itself is missing: file chooser, title bar, key store. Every test starts its own engine with its own copies of the folders.
const { spawn } = require('child_process'), fs = require('fs'), os = require('os'), path = require('path'), crypto = require('crypto'), pw = require('playwright');
const ENG = process.env.ENGINE, RBIN = process.env.RBIN, OUT = process.env.OUT || '.', SEEDS = process.env.SEEDS || '', BROWSER = process.env.BROWSER || 'chromium';
const sleep = (ms) => new Promise((r) => setTimeout(r, ms)), apps = [];
async function start(o) {                       // o.seed: a folder in SEEDS with studies/ and config/ (copied); o.studies, o.config: folders used as they are; o.env
  o = o || {}; const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'ui_')), st = o.studies || path.join(dir, 'MR Studio'), cf = o.config || path.join(dir, 'config');
  if (o.seed) { const s = path.join(SEEDS, o.seed); if (!fs.existsSync(s)) throw new Error('no seed ' + o.seed); fs.cpSync(path.join(s, 'studies'), st, { recursive: true }); fs.cpSync(path.join(s, 'config'), cf, { recursive: true }); }
  fs.mkdirSync(st, { recursive: true }); fs.mkdirSync(cf, { recursive: true });
  const env = Object.assign({}, process.env, { MRGUI_STUDIES_DIR: st, MRGUI_CONFIG_DIR: cf, MRGUI_PUBMED: 'off', OMP_NUM_THREADS: '1' }, o.env || {}), log = path.join(OUT, 'engine_' + path.basename(dir) + '.log');
  const p = spawn(RBIN, ['--no-echo', '--no-restore', '--vanilla', '--file=' + path.join(ENG, 'main.R')], { env, cwd: dir, stdio: ['pipe', 'pipe', fs.openSync(log, 'w')] }), token = crypto.randomBytes(32).toString('hex');
  p.stdin.write(JSON.stringify({ secret: crypto.randomBytes(32).toString('hex'), login_token: token, parent_pid: process.pid }) + '\n'); p.stdin.end();
  const port = await new Promise((ok, no) => { let b = ''; const t = setTimeout(() => no(new Error('the engine was not ready after 180 s, see ' + log)), 180000);
    p.stdout.on('data', (d) => { b += d; const m = b.match(/\{"ready".*?\}/); if (m) { clearTimeout(t); ok(JSON.parse(m[0]).port); } }); p.on('exit', (c) => { clearTimeout(t); no(new Error('the engine ended with ' + c + ', see ' + log)); }); });
  const app = { dir, studies: st, config: cf, port, token, proc: p, log, url: 'http://127.0.0.1:' + port }; apps.push(app); return app;
}
async function open(app, o) {                   // one window; o.browser, o.width, o.height, o.zoom (device scale), o.dark
  o = o || {}; app.browser = await pw[o.browser || BROWSER].launch(); const cx = await app.browser.newContext({ viewport: { width: o.width || 1389, height: o.height || 868 }, deviceScaleFactor: o.zoom || 1, colorScheme: o.dark ? 'dark' : 'light' });
  const pg = await cx.newPage(); pg._errors = []; pg.on('pageerror', (e) => pg._errors.push(String(e))); pg.on('console', (m) => { if (m.type() === 'error') pg._errors.push(m.text()); });
  await pg.goto(app.url + '/auth?t=' + app.token); await pg.waitForFunction(() => window.__MRS && window.__MRS.S && document.querySelector('button'), null, { timeout: 60000 }); await idle(pg); app.page = pg; return pg;
}
async function reopen(app, o) {                 // quits the app (engine too) and starts it again on the same folders
  await stop(app); const sf = path.join(app.config, 'settings.json');
  if (!(o || {}).first) { let v = {}, good = true; try { if (fs.existsSync(sf)) v = JSON.parse(fs.readFileSync(sf, 'utf8')); } catch (e) { good = false; } if (good && !v.setup_done) { v.setup_done = true; fs.writeFileSync(sf, JSON.stringify(v)); } }
  const n = await start({ studies: app.studies, config: app.config, env: (o || {}).env }); await open(n, o); return n;
}
async function stop(app) { try { if (app.browser) await app.browser.close(); } catch (e) { } if (app.proc.exitCode === null) { const e = new Promise((r) => app.proc.once('exit', r)); app.proc.kill('SIGTERM'); await Promise.race([e, sleep(8000).then(() => app.proc.kill('SIGKILL'))]); } }
async function idle(pg, ms) {                   // the page has not changed for 400 ms and the engine is not busy
  const end = Date.now() + (ms || 30000); let last = '', same = 0; while (Date.now() < end) { const h = await pg.evaluate(() => document.body.innerHTML.length + '|' + document.documentElement.className + '|' + (document.activeElement ? document.activeElement.id : '')); same = h === last ? same + 1 : 0; last = h; if (same >= 4) return true; await sleep(100); } return false;
}
const state = (pg, f, a) => pg.evaluate(([s, b]) => (new Function('S', 'a', 'return (' + s + ')'))(window.__MRS.S, b), [f, a]);   // state(pg, 'S.screen')
const go = async (pg, screen) => { await pg.evaluate((s) => window.__MRS.go(s), screen); await idle(pg); };
const text = (pg) => pg.evaluate(() => document.body.innerText);
const button = (pg, name, exact) => pg.getByRole('button', { name, exact: exact !== false });
async function until(f, ms, what) { const end = Date.now() + (ms || 60000); let v; while (Date.now() < end) { try { v = await f(); if (v) return v; } catch (e) { } await sleep(250); } throw new Error('not seen in time: ' + (what || f)); }
const shot = async (pg, name) => { const f = path.join(OUT, name.replace(/[^A-Za-z0-9_.-]+/g, '_') + '.png'); await pg.screenshot({ path: f }); return f; };
// run(name, {id: number of comparisons, ...}, body): every id of the master list gives exactly the number of comparisons written down; fewer, more, none or an error = failed
function run(name, want, body) {
  const got = {}, rows = []; for (const k in want) got[k] = { n: 0, bad: 0, why: [] };
  const ok = (id, what, good, seen) => { if (!got[id]) got[id] = { n: 0, bad: 0, why: [], extra: true }; got[id].n++; if (!good) { got[id].bad++; got[id].why.push(what); } rows.push([good ? 'PASS' : 'FAIL', id, what, good ? '' : String(seen === undefined ? '' : seen).slice(0, 300)]); console.log(rows[rows.length - 1].filter(Boolean).join(' | ')); return !!good; };
  const part = async (ids, f) => { try { await f(); } catch (e) { for (const id of [].concat(ids)) ok(id, 'the test ran to its end', false, e && e.stack ? e.stack.split('\n').slice(0, 3).join(' ') : e); for (const x of apps) { if (!x.page || x.page.isClosed()) continue; try { console.log('WHERE | ' + [].concat(ids).join() + ' | ' + await x.page.evaluate(() => window.__MRS.S.screen + ' | ' + document.body.innerText.replace(/\s+/g, ' ').slice(0, 1500))); } catch (y) { } } } };   // one broken test does not hide the others
  (async () => { let err = null; try { await body({ ok, part, start, open, reopen, stop, idle, state, go, text, button, until, shot, sleep }); } catch (e) { err = e; console.log('ERROR ' + (e && e.stack || e)); }
    for (const a of apps) await stop(a);
    const ids = Object.keys(got), pass = ids.filter((k) => !got[k].extra && got[k].n === want[k] && !got[k].bad && !err); for (const k of ids) console.log((pass.indexOf(k) >= 0 ? 'ROW PASS ' : 'ROW FAIL ') + k + ' expected ' + (want[k] || 0) + ', run ' + got[k].n + ', failed ' + got[k].bad + (got[k].why.length ? ': ' + got[k].why.join('; ').slice(0, 300) : ''));
    const E = Object.values(want).reduce((a, b) => a + b, 0), R = rows.length, F = rows.filter((r) => r[0] === 'FAIL').length; fs.writeFileSync(path.join(OUT, name + '.json'), JSON.stringify({ name, want, got, rows }, null, 1));
    console.log('expected ' + E + ', run ' + R + ', passed ' + (R - F) + ', failed ' + F + ', skipped ' + Math.max(0, E - R)); console.log(ids.length + ' rows, ' + (ids.length - pass.length) + ' failed'); process.exit(!err && ids.length === pass.length && E === R && R > 0 ? 0 : 1); })();
}
module.exports = { run, start, open, reopen, stop, idle, state, go, text, button, until, shot, sleep };
