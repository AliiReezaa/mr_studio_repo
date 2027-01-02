'use strict';
// serve_base.js: a small web server on this computer (127.0.0.1 only) that gives files slowly, in parts, or stops in the middle; used by t_p8_f_8.js, t_p8_f_9.js and t_p8_a_1.js (it holds no test).
// s.files[name] = path. s.ms: wait after each 256 KB (0: as fast as possible). s.cut: after this many bytes of one answer the connection is closed and the server then closes every new
// connection until s.cut is null. s.log: one entry for each request {name, method, start (-1: no range asked for), status, sent}.
const http = require('http'), fs = require('fs'), STEP = 262144;
async function serve() {
  const s = { files: {}, ms: 0, cut: null, down: false, log: [] };
  const srv = http.createServer((q, r) => {
    const name = decodeURIComponent(q.url.split('?')[0].slice(1)), m = /^bytes=(\d+)-(\d*)$/.exec(q.headers.range || ''), e = { name, method: q.method, start: m ? Number(m[1]) : -1, status: 0, sent: 0 }; s.log.push(e); if (s.down) { q.socket.destroy(); return; }
    if (!s.files[name]) { e.status = 404; r.writeHead(404); r.end(); return; } const b = fs.readFileSync(s.files[name]), n = b.length, from = m ? Number(m[1]) : 0, to = m && m[2] !== '' ? Math.min(n - 1, Number(m[2])) : n - 1;
    if (from >= n) { e.status = 416; r.writeHead(416, { 'Content-Range': 'bytes */' + n }); r.end(); return; }
    e.status = m ? 206 : 200; r.writeHead(e.status, Object.assign({ 'Content-Type': 'application/octet-stream', 'Content-Length': to - from + 1, 'Accept-Ranges': 'bytes' }, m ? { 'Content-Range': 'bytes ' + from + '-' + to + '/' + n } : {})); if (q.method === 'HEAD') { r.end(); return; }
    let at = from; const next = () => { if (r.destroyed) return; if (at > to) { r.end(); return; } if (s.cut !== null && at - from >= s.cut) { s.down = true; q.socket.destroy(); return; } const x = b.subarray(at, Math.min(to + 1, at + STEP)); at += x.length; e.sent += x.length; r.write(x, () => setTimeout(next, s.ms)); }; next();
  });
  await new Promise((ok) => srv.listen(0, '127.0.0.1', ok)); s.port = srv.address().port; s.url = (n) => 'http://127.0.0.1:' + s.port + '/' + n; s.again = () => { s.cut = null; s.down = false; }; s.close = () => { srv.closeAllConnections && srv.closeAllConnections(); srv.close(); }; return s;
}
module.exports = { serve };
