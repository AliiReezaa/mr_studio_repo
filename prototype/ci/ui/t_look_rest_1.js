'use strict'; const B = require('./ui_base.js'), L = require('./look.js'), R = require('./look_rest.js');
// T-1880 to T-1894: each of the 15 windows at 1024 x 700, the smallest size of the window of MR Studio: 7 comparisons each. T-0843: the page behind never gets wider than the window (one for each window; its 14 screens are T-1866 to T-1879).
const want = { 'T-0843': 15 }, id = (k) => 'T-' + (1880 + R.KEYS.indexOf(k)); for (const k of R.KEYS) want[id(k)] = 7;
B.run('look_rest_1', want, async (t) => { const a = await t.start({ seed: 'keys_cat' }), p = await t.open(a, { width: 1024, height: 700 });
  await R.windows(t, a, (k, f) => t.part([id(k), 'T-0843'], f), async (k, T, main) => { const n = id(k), w = R.NAMES[k] + ': '; await t.shot(p, 'size_window_' + k); const f = await R.frame(p), tt = await R.title(p, T), m = await R.main(p, main);
    t.ok(n, w + 'its title is in view when it opens', tt === '', tt + ' | ' + f.text.slice(0, 120)); t.ok(n, w + 'its main button is there', m !== '', main);
    t.ok(n, w + 'the whole window is inside the page', f.inside && f.sw <= f.cw + 1, JSON.stringify([f.l, f.t, f.r, f.b, f.w, f.h, f.sw, f.cw].map(Math.round)));
    const o = await L.layout(p, R.M); t.ok(n, w + 'no text and no control is cut', o.cut.length + o.out.length + o.over.length === 0, o.cut.concat(o.out, o.over).join(' | ')); const s = await R.scrolls(p); t.ok(n, w + 'it scrolls inside, and its end comes into view', s === '', s);
    const c = await R.onTop(p, R.M); t.ok(n, w + 'nothing lies on top of a button or field', c.n > 0 && c.bad.length === 0, c.n + ' controls; ' + c.bad.join(' | ')); const r = await L.reach(p, R.M); t.ok(n, w + 'every button can be reached', r.n > 0 && r.bad.length === 0, r.n + ' buttons; ' + r.bad.join(' | '));
    const side = (await L.layout(p)).side; t.ok('T-0843', w + 'no sideways scrolling of the page', side <= 0, side); await t.shot(p, 'size_window_' + k + '_end'); }); });
