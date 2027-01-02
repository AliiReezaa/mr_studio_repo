'use strict';
// help_keys.js: shared steps of t_keys_1.js, t_keys_2.js, ... (it holds no test). Keys are real keys of the browser; what has the focus is read from
// document.activeElement; what the page asks of the engine, and what the engine answers, is only listened to, never changed.
const fs = require('fs'), path = require('path');
const q = (s) => String(s).replace(/\\/g, '\\\\').replace(/"/g, '\\"');
const A = (a, v) => '[data-a="' + a + '"]' + (v === undefined ? '' : '[data-v="' + q(v) + '"]');
const MODAL = '[aria-modal="true"]';
const act = (p, a, v) => p.locator(A(a, v));
const click = async (t, p, a, v) => { await act(p, a, v).first().click(); await t.idle(p); };
const type = async (p, sel, v) => { await p.locator(sel).first().click(); await p.keyboard.press('ControlOrMeta+a'); await p.keyboard.press('Backspace'); if (v !== '') await p.keyboard.type(String(v)); };
const body = async (p) => (await p.evaluate(() => document.body.innerText)).replace(/\s+/g, ' ');
const sees = async (p, s) => (await body(p)).indexOf(s) >= 0;
const box = (p) => p.evaluate((m) => { const e = document.querySelector(m); return e ? { name: e.getAttribute('aria-label') || (document.getElementById(e.getAttribute('aria-labelledby') || '') || {}).innerText || '', role: e.getAttribute('role'), text: e.innerText.replace(/\s+/g, ' ') } : null; }, MODAL);   // the open window, or null
const notice = (t, p) => t.state(p, 'S.notice ? S.notice.msg : ""');

// ---- listening ------------------------------------------------------------------------------------------------------------------------------
async function spy(p) {                          // what the page sends ('act') and what the engine sends back
  await p.evaluate(() => { if (window.__sent) return; window.__sent = []; const f = window.Shiny.setInputValue; window.Shiny.setInputValue = function (n, v) { if (n === 'act') window.__sent.push(JSON.parse(JSON.stringify(v))); return f.apply(this, arguments); }; });
  await p.evaluate(() => { if (window.__got) return; window.__got = []; window.jQuery(document).on('shiny:message', (e) => { const c = (e.message || {}).custom || {}; let m = c.ev || null; if (!m && c.evraw) { try { m = JSON.parse(c.evraw.j); } catch (x) { m = { t: 'not JSON' }; } } if (m) window.__got.push(m); }); });
}
const QUIET = ['draft_save', 'sel_save', 'export_save', 'live', 'annot_refresh', 'feas', 'validate', 'ld', 'fullgwas_jobs'];   // asked by the page itself at a redraw; none of them does what a button does
const sent = (p, all) => p.evaluate(([a, z]) => (window.__sent || []).filter((m) => a || z.indexOf(m.t) < 0).map((m) => m.t), [!!all, QUIET]);
const sentOf = (p, k) => p.evaluate((x) => (window.__sent || []).filter((m) => m.t === x), k);
const forget = (p) => p.evaluate(() => { window.__sent = []; window.__got = []; });
const got = (p, k) => p.evaluate((x) => (window.__got || []).filter((m) => m.t === x), k);
const gotOne = (t, p, k, ms, n) => t.until(async () => { const l = await got(p, k); return l.length >= (n || 1) ? l[l.length - 1] : null; }, ms || 60000, 'the message ' + k);

// ---- the keyboard ---------------------------------------------------------------------------------------------------------------------------
const active = (p) => p.evaluate((m) => { const e = document.activeElement; if (!e || e === document.body) return { tag: 'BODY' }; const c = getComputedStyle(e); return { tag: e.tagName, role: e.getAttribute('role'), type: e.type || '', id: e.id, a: e.getAttribute('data-a'), v: e.getAttribute('data-v'), f: e.getAttribute('data-f'), t: e.getAttribute('data-t'), inModal: !!e.closest(m), line: c.outlineStyle !== 'none' && parseFloat(c.outlineWidth) >= 2, outline: c.outlineStyle + ' ' + c.outlineWidth, text: (e.getAttribute('aria-label') || e.innerText || e.value || '').trim().slice(0, 50) }; }, MODAL);
const on = (p, sel) => p.evaluate((s) => !!document.activeElement && document.activeElement !== document.body && document.activeElement.matches(s), sel);
const top = (p) => p.evaluate(() => { const d = document.createElement('span'); d.tabIndex = -1; document.body.prepend(d); d.focus({ preventScroll: true }); d.remove(); });   // the next Tab goes to the first control, as after the page has opened
async function tabTo(p, sel, o) {                // real Tab presses until the control has the focus; gives their number, or -1
  o = o || {}; for (let i = 0; i <= (o.max || 400); i++) { if (i && await on(p, sel)) return i; await p.keyboard.press(o.back ? 'Shift+Tab' : 'Tab'); } return -1;
}
async function keyTo(t, p, sel, key, o) { const n = await tabTo(p, sel, o); if (n < 0) throw new Error('Tab does not reach ' + sel); if (key) { await p.keyboard.press(key); await t.idle(p); } return n + (key ? 1 : 0); }
// every control of the page (or of `root`) that a person can use, in the order of the page; one of each group of radio buttons
const controls = (p, root) => p.evaluate((s) => { const r = s ? document.querySelector(s) : document.body, seen = {}; if (!r) return [];
  return Array.from(r.querySelectorAll('button,a[href],input,select,textarea,summary,[tabindex="0"]')).filter((e) => { const c = getComputedStyle(e), b = e.getBoundingClientRect(); if (e.disabled || e.tabIndex < 0 || c.visibility === 'hidden' || c.display === 'none' || !e.getClientRects().length || b.width === 0 || e.type === 'hidden') return false;
    if (e.type === 'radio' && e.name) { if (seen[e.name]) return false; seen[e.name] = 1; } return true; }).map((e) => { if (!e.__k) { window.__kn = (window.__kn || 0) + 1; e.__k = window.__kn; } return e.__k; }); }, root || '');
const nameOf = (p, k) => p.evaluate((n) => { const e = Array.from(document.querySelectorAll('*')).find((x) => x.__k === n); return e ? e.tagName + ' ' + (e.getAttribute('data-a') || '') + ' ' + (e.id || '') + ' ' + (e.getAttribute('aria-label') || e.innerText || '').trim().slice(0, 40) : '?'; }, k);
async function walk(p, max) {                    // from the top of the page with real Tab presses to the end; the numbers of `controls`, in the order of the focus
  await top(p); const out = []; for (let i = 0; i < (max || 600); i++) { await p.keyboard.press('Tab'); const k = await p.evaluate(() => { const e = document.activeElement; if (!e || e === document.body || e === document.documentElement) return 0; if (!e.__k) { window.__kn = (window.__kn || 0) + 1; e.__k = window.__kn; } return e.__k; }); if (!k || out.indexOf(k) >= 0) break; out.push(k); } return out;
}

// ---- a busy engine --------------------------------------------------------------------------------------------------------------------------
// "While it runs" lasts a moment with small data. The engine process is held still (as on a very slow computer) while the page is looked at, and goes on afterwards.
async function hold(app, f) { app.proc.kill('SIGSTOP'); try { return await f(); } finally { app.proc.kill('SIGCONT'); } }

// ---- a greyed control: four comparisons -----------------------------------------------------------------------------------------------------
// 1 Tab and Shift+Tab pass it; 2 Enter and Space do nothing; 3 a screen reader says that it is not available; 4 a word near it says why (pattern written in the test)
async function greyed(t, p, id, sel, why, o) {
  o = o || {}; const l = p.locator(sel).first(), what = o.what || sel; if (!(await l.count())) throw new Error('not on the page: ' + sel);
  await l.scrollIntoViewIfNeeded();
  const near = await p.evaluate(([s]) => { const e = document.querySelector(s), L = Array.from(document.querySelectorAll('button,a[href],input,select,textarea,summary,[tabindex="0"]')).filter((x) => !x.disabled && x.type !== 'radio' && x.tabIndex >= 0 && x.getClientRects().length && getComputedStyle(x).visibility !== 'hidden' && x !== e);
    const before = L.filter((x) => x.compareDocumentPosition(e) & 4 && !x.contains(e)).pop(); if (before) before.focus({ preventScroll: true }); else { const d = document.createElement('span'); d.tabIndex = -1; document.body.prepend(d); d.focus({ preventScroll: true }); d.remove(); } return !!before; }, [sel]);
  await p.keyboard.press('Tab'); const fwd = await on(p, sel), a1 = await active(p); await p.keyboard.press('Shift+Tab'); const bwd = await on(p, sel);
  t.ok(id, what + ': Tab and Shift+Tab go past it', !fwd && !bwd && a1.tag !== 'BODY', 'with Tab ' + fwd + ', with Shift+Tab ' + bwd + ', then ' + JSON.stringify(a1) + ', a control before it ' + near);
  const sig = () => p.evaluate(([s]) => { const e = document.querySelector(s), S = window.__MRS.S; return JSON.stringify([S.screen, S.dialog ? S.dialog.title : '', !!document.querySelector('[aria-modal="true"]'), e ? [e.checked, e.value, e.getAttribute('aria-pressed'), e.getAttribute('aria-checked')] : 'gone', S.methods, S.pop, S.maxStep]); }, [sel]);
  await spy(p); const n0 = (await sent(p)).length, s0 = await sig();
  for (const k of ['Enter', 'Space']) { await p.evaluate(([s]) => { if (document.activeElement) document.activeElement.blur(); const e = document.querySelector(s); if (e) e.focus({ preventScroll: true }); }, [sel]); await p.keyboard.press(k); await t.sleep(300); }
  const s1 = await sig(), s2 = (await sent(p)).slice(n0); t.ok(id, what + ': Enter and Space do nothing', s0 === s1 && s2.length === 0, 'asked ' + s2.join(', ') + '; before ' + s0 + ', after ' + s1);
  const role = o.role || await p.evaluate(([s]) => { const e = document.querySelector(s); return e.getAttribute('role') || (e.tagName === 'INPUT' ? (e.type === 'checkbox' ? 'checkbox' : e.type === 'radio' ? 'radio' : 'textbox') : e.tagName === 'SELECT' ? 'combobox' : 'button'); }, [sel]);
  t.ok(id, what + ': it is read as not available', (await l.and(p.getByRole(role, { disabled: true })).count()) === 1, role + ' ' + await p.evaluate(([s]) => document.querySelector(s).outerHTML.slice(0, 200), [sel]));
  const txt = await p.evaluate(([s, c]) => { const e = document.querySelector(s), own = (e.innerText || '').trim(), w = e.closest(c) || e.parentElement, d = (e.getAttribute('aria-describedby') || '').split(/\s+/).filter(Boolean).map((i) => (document.getElementById(i) || {}).innerText || ''); let x = w.innerText || ''; if (own && own.length > 2) x = x.split(own).join(' '); return [e.title || '', e.getAttribute('aria-description') || '', e.getAttribute('aria-label') || ''].concat(d, x).join(' ').replace(/\s+/g, ' '); }, [sel, o.near || 'section,aside,header,article,[role="dialog"],[role="alertdialog"],nav,main']);
  t.ok(id, what + ': a word near it says why', why.test(txt), 'looked for ' + why + ' in: ' + txt.slice(0, 260));
}

// ---- the ways out of a window -----------------------------------------------------------------------------------------------------------------
// o.open opens it by real clicks; o.name its title (pattern); o.trig the selector of the button that opened it; o.close the selector of its Close or Cancel button;
// o.fill fills something in; o.kept reads what was filled in; o.sig the state that must not change; o.may messages that leaving may send by design
async function outOf(t, p, id, how, o) {        // 4 comparisons
  await o.open(); await t.idle(p); const b0 = await box(p), w = o.what || ''; t.ok(id, w + 'the window is open', !!b0 && o.name.test(b0.name), JSON.stringify(b0 && b0.name));
  if (o.fill) { await o.fill(); await t.idle(p); } await spy(p); await forget(p); const sig = o.sig || SIG, s0 = await t.state(p, sig);
  if (how === 'button') await p.locator(o.close).last().click(); else if (how === 'dark') await dark(p); else await p.keyboard.press('Escape');
  await t.idle(p); const b1 = await box(p), s1 = await t.state(p, sig), m = (await sent(p)).filter((x) => (o.may || []).indexOf(x) < 0);
  t.ok(id, w + 'it closes (' + how + ')', b1 === null, JSON.stringify(b1 && b1.name)); t.ok(id, w + 'nothing is done', s0 === s1 && m.length === 0, 'asked ' + m.join(', ') + '; ' + s0.slice(0, 120) + ' / ' + s1.slice(0, 120));
  t.ok(id, w + 'the focus is back on the button that opened it', await on(p, o.trig), JSON.stringify(await active(p)));
}
async function inside(t, p, id, o) {            // 2 comparisons
  await o.open(); await t.idle(p); if (o.fill) { await o.fill(); await t.idle(p); } const k0 = o.kept ? await o.kept() : await p.locator(MODAL).innerText(), r = await p.locator(MODAL).first().boundingBox();
  await p.mouse.click(r.x + 10, r.y + 10); await t.idle(p); const b = await box(p); t.ok(id, 'a click inside leaves it open', !!b && o.name.test(b.name), JSON.stringify(b && b.name));
  const k1 = o.kept ? await o.kept() : await p.locator(MODAL).innerText().catch(() => null); t.ok(id, 'nothing that was filled in is lost', k0 === k1 && String(k0).length > 0, JSON.stringify([k0, k1]).slice(0, 250));
  await p.keyboard.press('Escape'); await t.idle(p);
}
const SIG = 'JSON.stringify([S.screen, (S.studies || []).map((x) => x.name + x.status), S.projects, S.hidN, (S.lib || []).map((x) => x.trait), S.ex, S.out, S.kind, S.study ? S.study.name : "", (S.pairs || []).length, S.methods, S.theme])';
async function dark(p) { const where = await p.evaluate(() => { const e = document.elementFromPoint(5, 5); return !!e && e.classList.contains('modal-bg'); }); if (!where) throw new Error('the dark area is not at the corner of the page'); await p.mouse.click(5, 5); }

// ---- steps through the page -------------------------------------------------------------------------------------------------------------------
async function sample(t, p) { await t.go(p, 'home'); await act(p, 'sample_study').first().click(); await t.until(() => t.state(p, '!!S.study'), 90000, 'the sample study'); await t.idle(p); }
async function newStudy(t, p, name, kind, aim) {          // from Home to the Data step
  await t.go(p, 'home'); await click(t, p, 'new'); if (kind && kind !== 'basic') await click(t, p, 'kind', kind);
  await type(p, '#nm', name); if (aim) await type(p, '#aim', aim); await click(t, p, 'q_next'); await t.until(() => t.state(p, '!!S.study && S.screen === "data"'), 60000, 'the study ' + name); await t.idle(p);
}
async function pick(t, p, ex, out, med) { for (const x of [].concat(ex || [])) await click(t, p, 'pick_ex', x); for (const x of [].concat(med || [])) await click(t, p, 'pick_med', x); for (const x of [].concat(out || [])) await click(t, p, 'pick_out', x); }
const checked = (t, p) => t.until(() => t.state(p, 'S.screen === "check" && !S.factsBusy && !!S.validAsked && !S.validBusy && (S.facts || []).length > 0'), 180000, 'the result of Check');
async function toCheck(t, p) { await click(t, p, 'd_next'); await checked(t, p); await t.idle(p); }
async function toMethods(t, p) { await click(t, p, 'c_next'); await t.until(() => t.state(p, 'S.screen === "methods" && !!S.feas'), 120000, 'the Methods step'); await t.idle(p); }
async function setMethods(t, p, ids) { for (const m of await t.state(p, 'S.methods')) if (ids.indexOf(m) < 0 && await act(p, 'pick_method', m).count()) await click(t, p, 'pick_method', m); for (const m of ids) if (!(await t.state(p, 'S.methods.indexOf(a) >= 0', m))) await click(t, p, 'pick_method', m); }
const ended = (t, p, ms) => t.until(() => t.state(p, '!!S.run && S.run.state === "done"'), ms || 400000, 'the end of the run');
async function runAll(t, p, ms) { await click(t, p, 'm_next'); await ended(t, p, ms); await t.until(() => t.state(p, 'S.pairs.some((x) => x.folder) && S.pairs.every((x) => !x.folder || S.payloads[x.folder])'), 60000, 'the saved results'); await t.idle(p); }
async function toResults(t, p) { await click(t, p, 'to_results'); await t.until(() => t.state(p, 'S.screen === "results"'), 30000, 'Results'); await t.idle(p); }
async function study(t, p, o) {                 // a finished study: o.name, o.kind, o.ex, o.out, o.med, o.methods; ends on Results
  await newStudy(t, p, o.name, o.kind); await pick(t, p, o.ex, o.out, o.med); await toCheck(t, p); await toMethods(t, p); await setMethods(t, p, o.methods || FAST); await runAll(t, p, o.ms); await toResults(t, p);
}
const FAST = ['ivw_mre', 'egger', 'wm'];
async function openStudy(t, p, name) { await t.go(p, 'studies'); await click(t, p, 'open', name); await t.until(() => t.state(p, 'S.study && S.study.name === a && !S._opening', name), 90000, 'the study ' + name + ' open'); await t.idle(p); }
const step = async (t, p, s) => { await click(t, p, 'nav', s); await t.until(() => t.state(p, 'S.screen === a', s), 30000, 'the step ' + s); await t.idle(p); };   // by its name in the sidebar
async function restart(t, app, o) { const n = await t.reopen(app, o); await spy(n.page); return n; }
async function make(t, app, name, ex, out, kind) { const p = app.page; await newStudy(t, p, name, kind); await pick(t, p, ex, out); await t.idle(p); }

// ---- invented datasets and the import -----------------------------------------------------------------------------------------------------------
function erfc(x) { const z = Math.abs(x), u = 1 / (1 + 0.5 * z), r = u * Math.exp(-z * z - 1.26551223 + u * (1.00002368 + u * (0.37409196 + u * (0.09678418 + u * (-0.18628806 + u * (0.27886807 + u * (-1.13520398 + u * (1.48851587 + u * (-0.82215223 + u * 0.17087277))))))))); return x >= 0 ? r : 2 - r; }
const wob = (i, k) => Math.sin(i * 12.9898 + k * 78.233);      // fixed numbers between -1 and 1 in place of chance
// n variants: exposure effects of 0.05 to 0.11 with SE 0.006, so F is at least 69; o.slope the true effect, o.se the SE of the outcome, o.pal every how many a palindromic variant (EAF near 0.5)
function rows(n, o) { o = o || {}; const AL = [['A', 'G'], ['C', 'T'], ['G', 'A'], ['T', 'C'], ['A', 'C'], ['G', 'T']], out = [];
  for (let i = 0; i < n; i++) { const pal = o.pal && i % o.pal === 0, al = pal ? ['A', 'T'] : AL[i % 6], bx = 0.05 + 0.06 * ((i * 7) % n) / n, ex = o.slope === undefined, se = ex ? 0.006 : (o.se || 0.01), b = ex ? bx : o.slope * bx + se * wob(i, o.k || 2) + (o.odd && i === o.odd ? 12 * se : 0);
    out.push({ snp: 'rs' + (8000000 + i * 7), chr: 1 + (i % 22), pos: 10000000 + 15000000 * Math.floor(i / 22) + i * 1000, ea: al[0], oa: al[1], eaf: pal ? 0.49 : 0.15 + 0.6 * ((i * 7) % n) / n, b, se, n: o.n || 200000 }); } return out; }
function write(file, r) { fs.writeFileSync(file, 'SNP,chr,pos,effect_allele,other_allele,eaf,beta,se,pval,n\n' + r.map((x) => [x.snp, x.chr, x.pos, x.ea, x.oa, x.eaf.toFixed(4), x.b.toFixed(6), x.se.toFixed(6), Math.max(erfc(Math.abs(x.b / x.se) / Math.SQRT2), 1e-300).toExponential(6), x.n].join(',')).join('\n') + '\n'); return file; }
const chip = async (t, p, k, v) => { await p.locator('[data-a="imp_fact"][data-k="' + k + '"][data-v="' + v + '"]').click(); await t.idle(p); };
async function impStart(t, p, file) { await t.go(p, 'library'); await click(t, p, 'imp_new'); await p.locator('#impfile').setInputFiles(file); await t.until(() => t.state(p, 'S.imp && S.imp.step === 2 && !!S.imp.head'), 60000, 'the columns of the file'); await t.idle(p); }
async function impFacts(t, p, name, chips, boxes) { await click(t, p, 'imp_next'); await t.until(() => t.state(p, 'S.imp.step === 3'), 30000, 'the questions of the import'); await t.idle(p); for (const k of Object.keys(chips)) await chip(t, p, k, chips[k]); await type(p, '#f_name', name); for (const k of Object.keys(boxes || {})) await type(p, '#' + k, boxes[k]); }
async function impReport(t, p) { await click(t, p, 'imp_next'); await t.until(() => t.state(p, 'S.imp.step === 4 && !!S.imp.report'), 120000, 'the report on the file'); await t.idle(p); }
async function impSave(t, p) { await click(t, p, 'imp_save'); await t.until(() => t.state(p, '!!S.imp.saved'), 120000, 'the saved dataset'); await t.idle(p); }
async function imp(t, p, file, name, chips, boxes) { await impStart(t, p, file); await impFacts(t, p, name, chips, boxes); await impReport(t, p); await impSave(t, p); await click(t, p, 'imp_done'); }
const EXPO = { role: 'exposure', kind: 'continuous', unit_kind: 'sd', strand: 'forward', build: '37', independent: 'yes', scope: 'selected' }, OUTC = { role: 'outcome', kind: 'continuous', unit_kind: 'sd', strand: 'forward', build: '37' };
// two datasets in the library: "Key exposure" and "Key outcome"; o.pal, o.odd as in rows()
async function twoSets(t, app, o) { o = o || {}; const p = app.page, n = o.size || 30; await imp(t, p, write(path.join(app.dir, 'x.csv'), rows(n, { pal: o.pal })), 'Key exposure', EXPO); await imp(t, p, write(path.join(app.dir, 'y.csv'), rows(n, { pal: o.pal, slope: 0.3, k: 2, odd: o.odd, n: 150000 })), 'Key outcome', OUTC); }
const pairPath = async (t, p, app, i) => path.join(app.studies, await t.state(p, 'S.study.name'), '03_pairs', await t.state(p, 'S.pairs[a].folder', i || 0));
function filesIn(d, rx) { const out = [], f = (x) => { if (!fs.existsSync(x)) return; for (const e of fs.readdirSync(x, { withFileTypes: true })) { const y = path.join(x, e.name); if (e.isDirectory()) f(y); else if (!rx || rx.test(y)) out.push(y); } }; f(d); return out.sort(); }
module.exports = { fs, path, A, MODAL, act, click, type, body, sees, box, notice, spy, sent, sentOf, forget, got, gotOne, active, on, top, tabTo, keyTo, controls, nameOf, walk, hold, greyed, outOf, inside, dark, SIG, sample, newStudy, pick, checked, toCheck, toMethods, setMethods, ended, runAll, toResults, study, FAST, openStudy, step, restart, make, rows, write, chip, impStart, impFacts, impReport, impSave, imp, EXPO, OUTC, twoSets, pairPath, filesIn };
