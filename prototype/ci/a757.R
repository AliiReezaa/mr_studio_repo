r118_node <- function(code) {   # runs a node snippet with grab()/block() over studio.js; returns its stdout lines
  if (!nzchar(Sys.which("node"))) return(NULL)
  f <- tempfile(fileext = ".js"); on.exit(unlink(f))
  writeLines(c(r"---(const src = require('fs').readFileSync(process.argv[2], 'utf8');
const grab = (n) => { const i = src.indexOf('function ' + n + '('); if (i < 0) throw new Error('no function ' + n); let d = 0, j = src.indexOf('{', i); for (;; j++) { if (src[j] == '{') d++; if (src[j] == '}') { d--; if (!d) break; } } return src.slice(i, j + 1) + '\n'; };
const block = (p, q) => { const i = src.indexOf(p); return src.slice(i, src.indexOf(q, i)).replace(/^const /gm, 'var '); };
eval(block('const STEIGER_WHERE = ', '\n'));
var esc = (x) => String(x == null ? '' : x).replace(/&/g, '&amp;').replace(/</g, '&lt;'); const isLib = (id) => String(id).indexOf('lib:') === 0;
if (src.indexOf('function whyGrey(') > 0) eval(grab('whyGrey'));)---", code), f)
  system2("node", c(shQuote(f), shQuote(normalizePath(file.path(args_dir, "ui", "studio.js")))), stdout = TRUE, stderr = TRUE)
}
if (nzchar(Sys.which("node"))) expect("Round 146 (A-757): after a study was dragged the page is drawn again, although the web engine of the Mac reports no release of the mouse button", {
  o_ <- r118_node(r"---(const H = {}, on = (t, f) => { (H[t] = H[t] || []).push(f); }, document = { addEventListener: on }, window = { addEventListener: on }, PTR = { down: false, at: 0, pending: false }, out = []; let n = 0;
const a = src.indexOf('const ptrUp = '), c = src.slice(a, src.indexOf("// Round 136 (A-460): a file above 2 GB", a)); (new Function('document', 'window', 'PTR', 'setTimeout', 'newsDraw', c))(document, window, PTR, (f) => f(), () => { n++; });
for (const t of ['pointerup', 'drop', 'dragend']) { PTR.down = true; PTR.pending = true; n = 0; (H[t] || []).forEach((f) => f({})); (H.dragend || []).forEach((f) => f({})); out.push(t, n, PTR.down, PTR.pending); } console.log(JSON.stringify(out));)---")
  identical(utils::tail(o_, 1), '["pointerup",1,false,false,"drop",1,false,false,"dragend",1,false,false]') })
