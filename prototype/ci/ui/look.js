'use strict';
// look.js: what an eye checks on a page, measured: contrast of every text on a screenshot, and text or buttons that are cut or cannot be reached
const { PNG } = require('pngjs'), B = require('./ui_base.js');
const lin = (c) => { c /= 255; return c <= 0.04045 ? c / 12.92 : Math.pow((c + 0.055) / 1.055, 2.4); }, lum = (c) => 0.2126 * lin(c[0]) + 0.7152 * lin(c[1]) + 0.0722 * lin(c[2]);
const ratio = (a, b) => { const x = lum(a), y = lum(b); return (Math.max(x, y) + 0.05) / (Math.min(x, y) + 0.05); };
// every element with text of its own inside `root` (default: the whole page): box, colour with the opacity of its parents, switched off or not
const texts = (pg, root) => pg.evaluate((root) => { const R = document.querySelector(root || 'body'), out = []; const off = (e) => !!e.closest('[disabled],[aria-disabled=true]');
  const w = document.createTreeWalker(R, NodeFilter.SHOW_TEXT); let n; while ((n = w.nextNode())) { const t = n.textContent.trim(), e = n.parentElement; if (!t || !e || e.closest('svg,script,style,.js-plotly-plot')) continue;
    const r = document.createRange(); r.selectNodeContents(n); const b = [...r.getClientRects()].find((q) => q.width > 2 && q.height > 2), cs = getComputedStyle(e); if (!b || cs.visibility === 'hidden') continue;
    let a = 1, dim = false; for (let p = e; p; p = p.parentElement) { const o = Number(getComputedStyle(p).opacity); a *= o; if (getComputedStyle(p).pointerEvents === 'none') dim = true; }
    const m = cs.color.match(/[\d.]+/g).map(Number); out.push({ t: t.slice(0, 60), x: b.left + scrollX, y: b.top + scrollY, w: b.width, h: b.height, c: m.slice(0, 3), a: a * (m.length > 3 ? m[3] : 1), off: off(e) || (dim && a < 1) }); }
  return out; }, root);
async function contrast(pg, root, full) {       // the background is the most frequent colour of the text's box on the picture; the text colour is laid over it with its opacity
  const L = await texts(pg, root), png = PNG.sync.read(await pg.screenshot({ fullPage: full !== false })), sc = await pg.evaluate(() => devicePixelRatio), off = full === false ? await pg.evaluate(() => [scrollX, scrollY]) : [0, 0], bad = []; let n = 0, skippedOff = 0, hidden = 0;
  for (const q of L) { const x0 = Math.round((q.x - off[0]) * sc), y0 = Math.round((q.y - off[1]) * sc), x1 = Math.round((q.x - off[0] + q.w) * sc), y1 = Math.round((q.y - off[1] + q.h) * sc); if (x0 < 0 || y0 < 0 || x1 > png.width || y1 > png.height) { hidden++; continue; }
    const H = new Map(); for (let y = y0; y < y1; y++) for (let x = x0; x < x1; x++) { const i = (y * png.width + x) * 4, k = (png.data[i] << 16) | (png.data[i + 1] << 8) | png.data[i + 2]; H.set(k, (H.get(k) || 0) + 1); }
    let bk = 0, bn = -1; for (const [k, c] of H) if (c > bn) { bn = c; bk = k; } const bg = [bk >> 16, (bk >> 8) & 255, bk & 255], fg = q.c.map((v, i) => v * q.a + bg[i] * (1 - q.a)); if (q.off) { skippedOff++; continue; }
    n++; const r = ratio(fg, bg); if (r < 4.495) bad.push(r.toFixed(2) + ' "' + q.t + '"'); }
  return { n, bad, off: skippedOff, hidden };
}
// sideways scrolling, text that is cut without "..." and name on hover, controls outside the window; the main button (.cta) can be scrolled into view and pressed
const layout = (pg, root) => pg.evaluate((root) => { const R = document.querySelector(root || 'body'), W = innerWidth, cut = [], out = [], scrolls = (e) => { for (let p = e.parentElement; p && p !== document.body; p = p.parentElement) { const o = getComputedStyle(p).overflowX; if ((o === 'auto' || o === 'scroll') && p.scrollWidth > p.clientWidth) return true; } return false; };
  for (const e of R.querySelectorAll('*')) { const cs = getComputedStyle(e), r = e.getBoundingClientRect(); if (!r.width || !r.height || cs.visibility === 'hidden' || e.closest('svg')) continue;
    const own = [...e.childNodes].some((n) => n.nodeType === 3 && n.textContent.trim()), hid = /hidden|clip/.test(cs.overflowX), named = !!e.closest('[title]') || !!e.getAttribute('aria-label');
    if (own && hid && e.scrollWidth > e.clientWidth + 1 && e.clientWidth > 2 && !(cs.textOverflow === 'ellipsis' && named) && !/INPUT|SELECT|TEXTAREA/.test(e.tagName)) cut.push(e.innerText.slice(0, 50)); 
    if (own && /hidden|clip/.test(cs.overflowY) && e.scrollHeight > e.clientHeight + 3 && e.clientHeight > 2 && !named && !/TEXTAREA|SELECT/.test(e.tagName)) cut.push('height: ' + e.innerText.slice(0, 50));
    if ((own || /BUTTON|INPUT|SELECT|TEXTAREA/.test(e.tagName)) && (r.right > W + 1 || r.left < -1) && !scrolls(e) && e.clientWidth > 2) out.push((e.innerText || e.id || e.tagName).slice(0, 50) + ' ' + Math.round(r.right)); }
  const over = []; const bt = [...R.querySelectorAll('button')].filter((e) => { const r = e.getBoundingClientRect(); return r.width > 2 && r.height > 2; });
  for (let i = 0; i < bt.length; i++) for (let j = i + 1; j < bt.length; j++) { if (bt[i].contains(bt[j]) || bt[j].contains(bt[i])) continue; const a = bt[i].getBoundingClientRect(), b = bt[j].getBoundingClientRect(), x = Math.min(a.right, b.right) - Math.max(a.left, b.left), y = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top); if (x > 3 && y > 3 && getComputedStyle(bt[i]).position !== 'fixed' && getComputedStyle(bt[j]).position !== 'fixed' && !bt[i].closest('aside,nav') && !bt[j].closest('aside,nav')) over.push((bt[i].innerText || '').slice(0, 20) + ' / ' + (bt[j].innerText || '').slice(0, 20)); }
  return { side: document.documentElement.scrollWidth - W, cut, out, over }; }, root);
async function reach(pg, root) {                // the main button, or every button of a window, can be brought into view and lies on top at its centre
  const sel = (root || '') + (root ? ' button' : ' button.cta'), n = await pg.locator(sel).count(), bad = []; let k = 0; for (let i = 0; i < n; i++) { const b = pg.locator(sel).nth(i); if (!(await b.isVisible())) continue; k++; await b.scrollIntoViewIfNeeded();
    const o = await b.evaluate((e) => { const r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, h = document.elementFromPoint(x, y); return { in: r.top >= -1 && r.left >= -1 && r.right <= innerWidth + 1 && (r.bottom <= innerHeight + 1 || r.height > innerHeight), top: !!h && (e.contains(h) || h.contains(e) || getComputedStyle(e).pointerEvents === 'none'), t: (e.innerText || e.getAttribute('aria-label') || '').slice(0, 40) }; }); if (!o.in || !o.top) bad.push(o.t + ' ' + JSON.stringify(o)); }
  return { n: k, bad };
}
const SCREENS = ['setup', 'home', 'studies', 'library', 'settings', 'import', 'question', 'data', 'check', 'methods', 'run', 'results', 'outliers', 'export'];
async function sampleDone(t, o) {               // the built-in sample study, run through the page with a few fast methods
  const a = await t.start(), p = await t.open(a, o); await t.go(p, 'home'); await p.getByRole('button', { name: /sample study/i }).first().click(); await t.until(() => t.state(p, '!!S.study && (S.pairs||[]).length>0'), 120000, 'the sample study'); await t.idle(p);
  for (const s of ['question', 'data', 'check']) await t.go(p, s); await t.until(() => t.state(p, '!!(S.facts && S.facts.length)'), 120000, 'the checked pair'); await t.shot(p, 'flow_check'); await t.go(p, 'methods'); await t.until(() => t.state(p, '!!S.feas'), 60000, 'the list of methods'); await t.shot(p, 'flow_methods'); await p.getByRole('button', { name: /standard publication set/i }).first().click(); await t.idle(p); await p.getByRole('button', { name: /^(Continue to run|Run analysis|Continue)/i }).last().click(); await t.idle(p);
  if (await t.state(p, 'S.screen') === 'run') { const b = p.getByRole('button', { name: /^(Run analysis|Run)/i }); if (await b.count() && await b.first().isEnabled()) await b.first().click().catch(() => { }); }
  await t.until(async () => (await p.getByRole('button', { name: /View results/i }).count()) > 0, 900000, 'the end of the run'); await t.go(p, 'results'); await t.idle(p); return { a, p };
}
const WINDOWS = {                               // the 15 windows; opened through the state of the page (the starting point, not the thing tested)
  dialog: "S.dialog={title:'Remove this template?',body:'The template \\\"A\\\" is deleted. Datasets you imported with it are not affected.',buttons:[['Cancel','dlg_close'],['Delete','dlg_close']]}",
  remove: "S.rm={kind:'studies',names:[(S.study||{}).name||'Sample'],items:null,mode:'app',busy:false,err:null}", project: "S.pj={mode:'new',name:'',err:null,move:[]}", hidden: "S.hid={kind:'studies',items:null,studies:[],library:[]}", why: "S.why=a", validation: null,
  palindromic: "S.palOpen=true", customise: "S.custom=a", overlap: null, mvoverlap: "S.mvoOpen=true", gwas: "S.fg={id:'ieu-a-2',trait:'Body mass index',busy:false,plan:null,msg:'',keep:true,name:''}", vcf: "S.vcf={head:{format:['ES','SE','LP','AF'],trait:'Trait'},name:'Trait',anc:'EUR',kind:'binary',ncase:'',ncontrol:'',n:''}", lists: "S.exl=Object.assign(S.exl||{},{open:true,msg:''})", download: "S.ogw.panel={role:'exposure',row:{id:'ieu-a-2',trait:'Body mass index',sample_size:339224,population:'European'}}", lost: "S.lost=true" };
module.exports = { contrast, layout, reach, SCREENS, WINDOWS, sampleDone, ratio };
