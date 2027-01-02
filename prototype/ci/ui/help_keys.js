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
  return Array.from(r.querySelectorAll('button,a[href],input,select,textarea,summary,[tabindex="0"]')).filter((e) => { const c = getComputedStyle(e), b = e.getBoundingClientRect(); if (e.disabled || e.tabIndex < 0 || (e.checkVisibility && !e.checkVisibility()) || c.visibility === 'hidden' || c.display === 'none' || !e.getClientRects().length || b.width === 0 || e.type === 'hidden') return false;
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
  await p.evaluate(([s]) => { const e = document.querySelector(s); if (e) e.scrollIntoView({ block: 'center' }); }, [sel]);
  const near = await p.evaluate(([s]) => { const e = document.querySelector(s), L = Array.from(document.querySelectorAll('button,a[href],input,select,textarea,summary,[tabindex="0"]')).filter((x) => !x.disabled && x.type !== 'radio' && x.tabIndex >= 0 && x.getClientRects().length && getComputedStyle(x).visibility !== 'hidden' && x !== e);
    const before = L.filter((x) => x.compareDocumentPosition(e) & 4 && !x.contains(e)).pop(); if (before) before.focus({ preventScroll: true }); else { const d = document.createElement('span'); d.tabIndex = -1; document.body.prepend(d); d.focus({ preventScroll: true }); d.remove(); } return [!!before, L.filter((x) => e.compareDocumentPosition(x) & 4 && !e.contains(x)).length]; }, [sel]);
  await p.keyboard.press('Tab'); const fwd = await on(p, sel), a1 = await active(p); await p.keyboard.press('Shift+Tab'); const bwd = await on(p, sel);
  t.ok(id, what + ': Tab and Shift+Tab go past it', !fwd && !bwd && (a1.tag !== 'BODY' || near[1] === 0), 'with Tab ' + fwd + ', with Shift+Tab ' + bwd + ', then ' + JSON.stringify(a1) + ', a control before it ' + near[0] + ', controls after it ' + near[1]);
  const sig = () => p.evaluate(([s]) => { const e = document.querySelector(s), S = window.__MRS.S; return JSON.stringify([S.screen, S.dialog ? S.dialog.title : '', !!document.querySelector('[aria-modal="true"]'), e ? [e.checked, e.value, e.getAttribute('aria-pressed'), e.getAttribute('aria-checked')] : 'gone', S.methods, S.pop, S.maxStep]); }, [sel]);
  await spy(p); const n0 = (await sent(p)).length, s0 = await sig();
  for (const k of ['Enter', 'Space']) { await p.evaluate(([s]) => { if (document.activeElement) document.activeElement.blur(); const e = document.querySelector(s); if (e) e.focus({ preventScroll: true }); }, [sel]); await p.keyboard.press(k); await t.sleep(300); }
  const s1 = await sig(), s2 = (await sent(p)).slice(n0); t.ok(id, what + ': Enter and Space do nothing', s0 === s1 && s2.length === 0, 'asked ' + s2.join(', ') + '; before ' + s0 + ', after ' + s1);
  const role = o.role || await p.evaluate(([s]) => { const e = document.querySelector(s); return e.getAttribute('role') || (e.tagName === 'INPUT' ? (e.type === 'checkbox' ? 'checkbox' : e.type === 'radio' ? 'radio' : 'textbox') : e.tagName === 'SELECT' ? 'combobox' : 'button'); }, [sel]);
  t.ok(id, what + ': it is read as not available', (await l.and(p.getByRole(role, { disabled: true })).count()) === 1, role + ' ' + await p.evaluate(([s]) => document.querySelector(s).outerHTML.slice(0, 200), [sel]));
  const txt = await p.evaluate(([s, c, keep]) => { const e = document.querySelector(s), own = (e.innerText || '').trim(), w = e.closest(c) || e.parentElement, d = (e.getAttribute('aria-describedby') || '').split(/\s+/).filter(Boolean).map((i) => (document.getElementById(i) || {}).innerText || ''); let x = w.innerText || ''; if (!keep && own && own.length > 2) x = x.split(own).join(' '); return [e.title || '', e.getAttribute('aria-description') || '', e.getAttribute('aria-label') || ''].concat(d, x).join(' ').replace(/\s+/g, ' '); }, [sel, o.near || 'section,aside,header,article,[role="dialog"],[role="alertdialog"],nav,main', !!o.own]);   // o.own: the label itself changes to a word that says why (for example "Calculating")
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
  await o.open(); await t.idle(p); if (o.fill) { await o.fill(); await t.idle(p); } const k0 = o.kept ? await o.kept() : await p.locator(MODAL).innerText();
  await emptyClick(p, MODAL); await t.idle(p); const b = await box(p); t.ok(id, 'a click inside leaves it open', !!b && o.name.test(b.name), JSON.stringify(b && b.name));
  const k1 = o.kept ? await o.kept() : await p.locator(MODAL).innerText().catch(() => null); t.ok(id, 'nothing that was filled in is lost', k0 === k1 && String(k0).length > 0, JSON.stringify([k0, k1]).slice(0, 250));
  await p.keyboard.press('Escape'); await t.idle(p);
}
// a click on an empty place of a box: the middle of its top edge, 3 px down (the corners are round). The point must belong to the box itself and not to a control in it or to the page behind.
async function emptyClick(p, sel) { const r = await p.evaluate((s) => { const e = document.querySelector(s); if (!e) return 'not on the page'; const b = e.getBoundingClientRect(), L = [[b.left + b.width / 2, b.top + 3], [b.left + b.width / 2, b.bottom - 3], [b.left + 3, b.top + b.height / 2]]; for (const [x, y] of L) if (document.elementFromPoint(x, y) === e) return [x, y]; return 'no empty place: ' + L.map(([x, y]) => { const q = document.elementFromPoint(x, y); return q ? q.tagName + '.' + q.className : 'outside'; }).join(', '); }, sel); if (!Array.isArray(r)) throw new Error(sel + ': ' + r); await p.mouse.click(r[0], r[1]); }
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
// CHANGED (T-1794, and every study with several exposures): Continue on Check opens the questions on the overlap of the exposures until every pair has an answer (studio.js 4410). They are answered with different cohorts; then the data validation runs again (4802) and, until it is done, still blocks (4410, studio_core.R 2788); then Continue is pressed again
async function toMethods(t, p) { await t.until(() => t.state(p, '!S.validBusy && !S.validMore'), 180000, 'the data validation'); await click(t, p, 'c_next'); await t.until(() => t.state(p, 'S.screen === "methods" || !!S.mvoOpen'), 120000, 'the Methods step or the questions on the overlap'); if (await t.state(p, 'S.screen === "check" && !!S.mvoOpen')) { const L = await p.locator('[data-a="mvo_ans"][data-v$="|none"]').evaluateAll((x) => x.map((e) => e.getAttribute('data-v'))), keys = L.map((x) => x.slice(0, x.lastIndexOf('|'))); for (const v of L) { await click(t, p, 'mvo_ans', v); await t.until(() => t.state(p, '!!S.mvov && !!S.mvov[a] && S.mvov[a].answer === "none"', v.slice(0, v.lastIndexOf('|'))), 30000, 'the answer'); await t.sleep(700); await t.idle(p); } await t.until(() => t.state(p, 'a.every((k) => S.mvov[k] && S.mvov[k].answer === "none") && !S.validBusy && !S.validMore', keys), 180000, 'the data validation with the new answers'); if (await t.state(p, '!!S.mvoOpen')) await click(t, p, 'mvo_close'); await click(t, p, 'c_next'); } await t.until(() => t.state(p, 'S.screen === "methods" && !!S.feas'), 120000, 'the Methods step'); await t.idle(p); }
async function setMethods(t, p, ids) { for (const m of await t.state(p, 'S.methods')) if (ids.indexOf(m) < 0 && await act(p, 'pick_method', m).count()) { await act(p, 'pick_method', m).first().click({ position: { x: 24, y: 22 } }); await t.idle(p); } /* the switches inside the IVW card are not hit */ for (const m of ids) if (!(await t.state(p, 'S.methods.indexOf(a) >= 0', m))) await click(t, p, 'pick_method', m); }
const ended = (t, p, ms) => t.until(() => t.state(p, '!!S.run && S.run.state === "done"'), ms || 400000, 'the end of the run');
async function runAll(t, p, ms) { await click(t, p, 'm_next'); await ended(t, p, ms); await t.until(() => t.state(p, 'S.pairs.some((x) => x.folder) && S.pairs.every((x) => !x.folder || S.payloads[x.folder])'), 60000, 'the saved results'); await t.idle(p); }
async function toResults(t, p) { await click(t, p, 'to_results'); await t.until(() => t.state(p, 'S.screen === "results"'), 30000, 'Results'); await t.idle(p); }
async function study(t, p, o) {                 // a finished study: o.name, o.kind, o.ex, o.out, o.med, o.methods; ends on Results
  await newStudy(t, p, o.name, o.kind); await pick(t, p, o.ex, o.out, o.med); await toCheck(t, p); await toMethods(t, p); await setMethods(t, p, o.methods || FAST); await runAll(t, p, o.ms); await toResults(t, p);
}
const FAST = ['ivw_mre', 'egger', 'wm'];
async function openStudy(t, p, name) { await t.go(p, 'studies'); await click(t, p, 'open', name); await t.until(() => t.state(p, 'S.study && S.study.name === a && !S._opening', name), 90000, 'the study ' + name + ' open'); await t.idle(p); }
const step = async (t, p, s) => { if (await t.state(p, 'S.screen') !== s) await click(t, p, 'nav', s); await t.until(() => t.state(p, 'S.screen === a', s), 30000, 'the step ' + s); await t.idle(p); };   // by its name in the sidebar
// CHANGED (T-1714 to T-1716, T-2030): a new start keeps the folder of the small invented panel, which a joint set of imported exposures needs (mv_core.R 52)
async function restart(t, app, o) { const e = (o && o.env) || app.keysEnv, n = await t.reopen(app, e ? Object.assign({}, o, { env: e }) : o); n.keysEnv = e; await spy(n.page); return n; }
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
// ---- an invented GWAS-VCF, and the lists shipped with the engine ----------------------------------------------------------------------------------
function vcf(file) { const L = ['##fileformat=VCFv4.2', '##FORMAT=<ID=ES,Number=A,Type=Float,Description="Effect size">', '##FORMAT=<ID=SE,Number=A,Type=Float,Description="Standard error">', '##FORMAT=<ID=LP,Number=A,Type=Float,Description="-log10 P">', '##FORMAT=<ID=AF,Number=A,Type=Float,Description="Allele frequency">', '##FORMAT=<ID=SS,Number=A,Type=Float,Description="Sample size">', '##SAMPLE=<ID=inv-v-1,TotalVariants=40,TotalControls=40000,TotalCases=10000,StudyType=CaseControl>', ['#CHROM', 'POS', 'ID', 'REF', 'ALT', 'QUAL', 'FILTER', 'INFO', 'FORMAT', 'inv-v-1'].join('\t')];
  for (const r of rows(40, { slope: 1, se: 0.01 })) L.push([r.chr, r.pos, r.snp, r.oa, r.ea, '.', 'PASS', '.', 'ES:SE:LP:AF:SS', [r.b.toFixed(6), r.se.toFixed(6), (-Math.log10(Math.max(erfc(Math.abs(r.b / r.se) / Math.SQRT2), 1e-300))).toFixed(4), r.eaf.toFixed(4), 50000].join(':')].join('\t')); fs.writeFileSync(file, L.join('\n') + '\n'); return file; }
function shipped(name) { const s = fs.readFileSync(path.join(process.env.ENGINE, 'data', 'exposure_lists', name), 'utf8').split('\n').filter(Boolean), cut = (l) => { const o = []; let c = '', i = false; for (const ch of l.replace(/\r$/, '')) { if (ch === '"') i = !i; else if (ch === ',' && !i) { o.push(c); c = ''; } else c += ch; } o.push(c); return o; }; const h = cut(s[0]); return s.slice(1).map((l) => { const v = cut(l); return Object.fromEntries(h.map((k, j) => [k, v[j]])); }); }
// a state that needs the access token or the internet, set by hand as a starting point: the page is drawn as the app draws it in that state
const put = async (t, p, f, arg) => { await p.evaluate(([s, x]) => { (new Function('S', 'a', s))(window.__MRS.S, x); window.__MRS.render(); }, [f, arg]); await t.idle(p); };
const PLAN = { id: 'inv-a-1', bytes: 5e8, have_bytes: 0, nsnp: 9000000, std_bytes: 9e8, need_bytes: 1.5e9, free_bytes: 5e10, folder: 'Data library', mem_gb: 3, level: 'ok', msg: 'There is enough space.', mem_msg: '', existing: '', name: 'Invented height', note: 'Invented example.' };
// the library page with the saved catalogue searched for a word (seed keys_cat)
async function search(t, p, word) { await t.go(p, 'library'); await type(p, '#oq', word); await t.until(() => t.state(p, 'S.ogw.q.trim() === a && !!S.ogw.res && !S.ogw.busySearch', word), 30000, 'the result of the search'); await t.idle(p); }
async function choose(p, sel, file) { const [c] = await Promise.all([p.waitForEvent('filechooser', { timeout: 20000 }), p.locator(sel).first().click()]); await c.setFiles(file); }   // the system window is answered by the browser
Object.assign(module.exports, { vcf, shipped, put, PLAN, search, choose });
// ---- leaving a study in three ways and coming back, with real clicks. Gives the app (a new one after quitting) -----------------------------------------
const BIN = { role: 'outcome', kind: 'binary', unit_kind: 'logodds', strand: 'forward', build: '37' };
async function toList(t, p) { await step(t, p, 'studies'); }
async function openBy(t, p, name) { await act(p, 'open', name).first().click(); await t.until(() => t.state(p, 'S.study && S.study.name === a && !S._opening', name), 90000, 'the study ' + name + ' open'); await t.idle(p); }
async function leaveAndBack(t, a, how, name, other) {
  let p = a.page; if (how === 'quit') { a = await restart(t, a); p = a.page; await toList(t, p); await openBy(t, p, name); return a; }
  await toList(t, p); if (how === 'other') { await openBy(t, p, other); await toList(t, p); await openBy(t, p, name); return a; }
  await step(t, p, 'home'); await openBy(t, p, name); return a;
}
Object.assign(module.exports, { BIN, toList, openBy, leaveAndBack });
// the focus of the keyboard is kept over a longer walk: the presses are counted in K.keys.n
const keys = { n: 0 };
async function press(t, p, sel, key, o) { keys.n += await keyTo(t, p, sel, key, o); }
async function write_(t, p, sel, text) { const n = await tabTo(p, sel); if (n < 0) throw new Error('Tab does not reach ' + sel); await p.keyboard.press('ControlOrMeta+a'); await p.keyboard.press('Backspace'); await p.keyboard.type(text); await t.idle(p); keys.n += n + 2 + text.length; }
Object.assign(module.exports, { keys, press, write_ });
// ---- an outcome with cases and controls whose effects are on the 0/1 scale (10% cases, 200,000 people), and the counts that are typed on Check -------------
const ZERO = 'lib:Key zero one';
function zeroOne(n) { const C = 0.1 * 0.9; return rows(n, { slope: 0.4, k: 3 }).map((r, i) => { const se = Math.sqrt(C) / Math.sqrt(2 * r.eaf * (1 - r.eaf) * 200000), bx = 0.05 + 0.06 * ((i * 7) % n) / n; return Object.assign(r, { se, b: 0.4 * bx * C + 0.5 * se * wob(i, 3), n: 200000 }); }); }
async function zeroStudy(t, app, name) { const p = app.page; if (!(await t.state(p, 'S.lib.some((x) => x.trait === "Key exposure")'))) await imp(t, p, write(path.join(app.dir, 'x.csv'), rows(30)), 'Key exposure', EXPO); if (!(await t.state(p, 'S.lib.some((x) => x.trait === "Key zero one")'))) await imp(t, p, write(path.join(app.dir, 'z.csv'), zeroOne(30)), 'Key zero one', BIN, { f_pmid: '30000001' });
  await newStudy(t, p, name); await pick(t, p, 'lib:Key exposure', ZERO); await toCheck(t, p); await t.until(() => t.state(p, '((S.valid || {}).scale || []).length === 1'), 60000, 'the question on the 0/1 scale'); await t.idle(p); }
const scm = (f) => '[data-scm="' + ZERO + '"][data-f="' + f + '"]';
async function typeCounts(t, p) { await type(p, scm('ncase'), '20000'); await type(p, scm('ncontrol'), '180000'); await type(p, scm('src'), 'Invented table 1'); await t.idle(p); }
const scaled = (t, p, f) => t.until(() => t.state(p, '!S.scaleBusy && !S.validBusy && ((S.valid || {}).scale || []).some((x) => ' + f + ')'), 120000, 'the scale of the effects');
async function saveCounts(t, p) { await typeCounts(t, p); await click(t, p, 'scale_counts', ZERO); await scaled(t, p, 'x.can'); await t.idle(p); }
Object.assign(module.exports, { ZERO, zeroOne, zeroStudy, scm, typeCounts, scaled, saveCounts });
Object.assign(module.exports, { emptyClick });
// ---- three files in the form of a PLINK reference panel (EUR.bed, .bim, .fam), in the order of the chromosomes. The European panel of 1000 Genomes has 503 people, so these files
// have 503 too; the genotypes are invented (fixed numbers in place of chance) and follow the allele frequencies of rows(n, o) ------------------------------------------------
const PEOPLE = 503;
function panel(dir, n, o) { fs.mkdirSync(dir, { recursive: true }); const V = rows(n, o).sort((x, y) => x.chr - y.chr || x.pos - y.pos), nb = Math.ceil(PEOPLE / 4), bed = Buffer.alloc(3 + nb * V.length); bed[0] = 0x6c; bed[1] = 0x1b; bed[2] = 1;
  V.forEach((r, j) => { for (let i = 0; i < PEOPLE; i++) { const g = ((i * 31 + j * 17) % 100 < r.eaf * 100 ? 1 : 0) + ((i * 53 + j * 29) % 100 < r.eaf * 100 ? 1 : 0); bed[3 + j * nb + (i >> 2)] |= (g === 2 ? 0 : g === 1 ? 2 : 3) << (2 * (i & 3)); } });
  fs.writeFileSync(path.join(dir, 'EUR.bed'), bed); fs.writeFileSync(path.join(dir, 'EUR.bim'), V.map((r) => [r.chr, r.snp, 0, r.pos, r.ea, r.oa].join('\t')).join('\n') + '\n'); fs.writeFileSync(path.join(dir, 'EUR.fam'), Array.from({ length: PEOPLE }, (x, i) => ['F' + i, 'I' + i, 0, 0, 1, -9].join(' ')).join('\n') + '\n'); }
// programs of the system that only write down what they were asked to open; gives the folder to put first in PATH
function fakes(dir, names) { const bin = path.join(dir, 'bin'), out = path.join(dir, 'asked.txt'); fs.mkdirSync(bin, { recursive: true }); for (const n of names) fs.writeFileSync(path.join(bin, n), '#!/bin/sh\nprintf \'%s\\n\' "$*" >> "' + out + '"\nexit 0\n', { mode: 0o755 }); return { bin, out, path: bin + path.delimiter + process.env.PATH, asked: () => fs.existsSync(out) ? fs.readFileSync(out, 'utf8').split('\n').filter(Boolean) : [] }; }
const tempDir = (n) => fs.realpathSync(fs.mkdtempSync(path.join(require('os').tmpdir(), n)));
// clicks a button and gives the message of the engine that answers it
async function after(t, p, type, f, ms) { await spy(p); await forget(p); await f(); const m = await gotOne(t, p, type, ms); await t.idle(p); return m; }
// CHANGED (T-1765 to T-1768, T-0816, T-0828, T-1714 to T-1716, T-2030): the questions on overlap have a button on Check only for imported datasets (studio.js 1835, 1841), so a joint set of two imported exposures is made here, in the way T-2038 does it
const JOINT = { ex: ['lib:Key either A', 'lib:Key either B'], out: 'lib:Key outcome AB', key: 'lib:Key either A & lib:Key either B' };
const jointEnv = () => { const ld = path.join(tempDir('keysld_'), 'ld'); panel(ld, 60); return { MRGUI_LD_DIR: ld }; };
async function jointSets(t, app) { const p = app.page, E = Object.assign({}, EXPO, { role: 'either' }), two = (first) => rows(60).map((r, i) => Object.assign(r, (i < 30) === first ? {} : { b: 0.006 * (i % 3) })), A1 = two(true), B1 = two(false);
  await imp(t, p, write(path.join(app.dir, 'ja.csv'), A1), 'Key either A', E); await imp(t, p, write(path.join(app.dir, 'jb.csv'), B1), 'Key either B', E); await imp(t, p, write(path.join(app.dir, 'jab.csv'), rows(60, { slope: 0.3, k: 5 }).map((r, i) => Object.assign(r, { b: 0.3 * A1[i].b + 0.2 * B1[i].b + 0.005 * Math.sin(i * 12.9898), n: 150000 }))), 'Key outcome AB', OUTC); }
Object.assign(module.exports, { panel, fakes, tempDir, after, JOINT, jointEnv, jointSets });
