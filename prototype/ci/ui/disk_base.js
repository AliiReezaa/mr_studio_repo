'use strict';
// disk_base.js: a small test disk; used by t_p8_c_1.js, t_p8_c_2.js and t_p8_c_3.js (it holds no test). Needs P8DISK: the mount point of an ext4 image of 400 MB to 2 GB that the user of the test may write
// (t_p8_c_2.js also P8IMAGE, the image file, and sudo without a password). Never a working disk: it is refused when it shares the device of / or of the home folder, or is larger than 4 GB.
const os = require('os'), fs = require('fs'), path = require('path'), P = require('./p8_base.js'), { st } = P;
const DISK = process.env.P8DISK || '';
function check() { if (!DISK || !fs.existsSync(DISK)) throw new Error('P8DISK is not set or not there'); const d = fs.statSync(DISK).dev, s = fs.statfsSync(DISK); if ([os.homedir(), '/', __dirname].some((x) => fs.statSync(x).dev === d)) throw new Error('P8DISK is a working disk'); if (s.blocks * s.bsize > 4 * 1024 ** 3) throw new Error('P8DISK is larger than 4 GB'); }
const free = () => { const s = fs.statfsSync(DISK); return s.bavail * s.bsize; }, ball = () => path.join(DISK, 'p8_ballast');
// fills the disk until at most `leave` bytes are free; the last bytes are taken one by one block
function fill(leave) { check(); fs.mkdirSync(ball(), { recursive: true }); const n = fs.readdirSync(ball()).length, f = fs.openSync(path.join(ball(), 'B' + n), 'wx'), z = Buffer.alloc(1048576); let k = z.length; for (;;) { const w = Math.min(k, free() - (leave || 0)); if (w < 1 && leave) break; try { const q = fs.writeSync(f, z, 0, Math.max(512, Math.min(k, w > 0 ? w : 512))); if (q < 512) break; } catch (e) { if (e.code !== 'ENOSPC') throw e; if (k <= 4096) break; k = 4096; } } fs.fsyncSync(f); fs.closeSync(f); console.log('free on the test disk: ' + free() + ' bytes'); return free(); }
function release() { if (fs.existsSync(ball())) fs.rmSync(ball(), { recursive: true, force: true }); return free(); }
// the whole test folder (studies, settings, library) is on the test disk; the temporary files of R and of the browser are not
async function begin(t, o) { check(); release(); const was = process.env.TMPDIR, back = () => { if (was === undefined) delete process.env.TMPDIR; else process.env.TMPDIR = was; }; process.env.TMPDIR = DISK; try { return await P.begin(t, Object.assign({}, o, { env: Object.assign({ TMPDIR: was || '/tmp' }, (o || {}).env || {}), before: async (d) => { back(); if ((o || {}).before) await o.before(d); } })); } finally { back(); } }
// press() starts the task; its process is stopped as soon as it is known (or when a file with the name rx appears in watchDir), f() is done, then it goes on. Gives the folder of the task and whether it was held
async function held(t, a, dir, action, press, f, o) {
  const before = P.jobs(dir, action); let pid = 0, hit = o ? '' : 'at the start', W = null, over = null; const wait = new Promise((r) => { over = r; });
  if (o) W = fs.watch(o.dir, (e, n) => { if (hit || !pid || !o.rx.test(String(n))) return; try { process.kill(pid, 'SIGSTOP'); hit = String(n); } catch (x) { hit = ''; } over(); });
  let job; try { await press(); job = await P.newJob(t, dir, action, before); pid = P.mine(a, P.status(job).pid); if (o) await Promise.race([wait, P.B.sleep(o.ms || 60000)]); else P.freeze(a, pid); } finally { if (W) W.close(); }
  const on = !!hit && P.status(job).state === 'running' && P.alive(pid); try { await f(); } finally { P.thaw(a, pid); } return { job, on, hit };
}
const FULL = /Free some space on the disk/, seen = async (t, p, rx, ms) => { const x = await P.shows(t, p, rx || FULL, ms || 60000); return !!x; };
module.exports = { DISK, check, free, fill, release, begin, held, FULL, seen };
