'use strict';
// t_p8_f_6.js: Phase 8, F3, F34, F35, F39, and A6, B4, B7: checks and downloads from OpenGWAS with the stand-in; the engine or the task is ended, or the answer changes in the middle of a list.
const O = require('./p8_standin.js'), P = require('./p8_base.js'), { fs, path, st, act, tap } = P, G = O.steps(P);
P.B.run('t_p8_f_6', { 'T-0923': 5, 'T-0932': 4, 'T-0935': 4, 'T-0975': 8, 'T-2261': 14, 'T-2262': 16, 'T-2266': 8 }, async (t) => {
  let a = await P.begin(t), p = a.page; const again = async () => { O.answer('ok'); O.slow(0); a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  const plain = P.gwas({ n: 16, seed: 51, prefix: 7000000 }), lib = () => { const d = P.libDir(a); return fs.existsSync(d) ? fs.readdirSync(d).filter((x) => x[0] !== '.' && fs.statSync(path.join(d, x)).isDirectory()).sort() : []; }, HOW = 'Start it again from its own button.';
  await part(['T-2261', 'T-2262', 'T-2266', 'T-0975'], async () => { const q = await P.addPair(t, p, a, { rows: plain, tag: 'Plain' }); await P.study(t, p, { name: 'Finished before', ex: q.ex, out: q.out }); });
  const jobs = () => P.freeJobs(a), base = { root: '', name: 'Finished before', pairs: 1, how: HOW, retry: false, after: 2500 };
  // a dataset folder is whole when its recipe names as many rows as its table has; the stand-in gives 40
  const whole = (n) => { const r = P.json(path.join(P.libDir(a), n, 'recipe.json')); if (!Object.keys(r).length) return 'no recipe'; const k = P.table(a, n).length; return k === 40 ? 'whole' : k + ' rows'; };
  const halves = (old) => lib().filter((n) => old.indexOf(n) < 0).map((n) => n + ': ' + whole(n)).filter((x) => !/: whole$/.test(x));
  await part('T-2266', async () => {
    O.answer('ok'); O.slow(0); await G.sign(t, p); await G.catalogue(t, p); O.slow(6); await t.go(p, 'settings'); const n = await st(p, 'S.ogw.cat.n || S.ogw.cat.rows || S.ogw.cat.date || ""');
    await P.killed(t, p, a, 'T-2266', Object.assign({}, base, { action: 'ogw_catalogue_update', dir: jobs(), root: a.studies, press: () => tap(p, 'ogw_cat_update'), second: () => tap(p, 'ogw_cat_update'), back: () => P.usable(p, 'ogw_cat_update'),
      extra: async () => { t.ok('T-2266', 'the old catalogue is still there', (await st(p, '!!S.ogw.cat.have')) && (await st(p, 'S.ogw.cat.n || S.ogw.cat.rows || S.ogw.cat.date || ""')) === n); await G.search(t, p, 'Stand-in'); t.ok('T-2266', 'and it is searched', (await st(p, '(S.ogw.res || []).length')) === 2, await st(p, '(S.ogw.res || []).length')); await t.go(p, 'settings'); } })); O.slow(0);
  });
  const two = (id, side, action, saving) => part(id, async () => {
    O.answer('ok'); O.slow(0); await G.sign(t, p); await G.catalogue(t, p); if (side === 'outcome' && lib().indexOf('Stand-in exposure') < 0) await G.get(t, p, 'exposure'); const old = lib(); await G.panel(t, p, side); if (saving && !(await G.check(t, p))) throw new Error('the check was refused'); O.slow(saving ? 0 : 6);
    await P.killed(t, p, a, id, Object.assign({}, base, { action, dir: jobs(), root: a.studies, after: saving ? 1200 : 3500, press: () => tap(p, 'ogw_dl'), second: () => tap(p, 'ogw_dl'), back: () => P.usable(p, 'ogw_dl'),
      extra: async () => { t.ok(id, side + ': nothing half is in the Data library', !halves(old).length && (saving || lib().length === old.length), halves(old).join('; ') || lib().join(', ')); },
      last: saving ? async () => { await t.until(() => lib().length > old.length, 20000).catch(() => null); const n = lib().filter((x) => old.indexOf(x) < 0); t.ok(id, side + ': the second start saves the whole dataset', n.length === 1 && whole(n[0]) === 'whole', n.join(', ')); } : undefined })); O.slow(0);
  });
  await two('T-2261', 'exposure', 'ogw_check_exposure', false); await two('T-2262', 'exposure', 'ogw_dl_exposure', true); await two('T-2261', 'outcome', 'ogw_check_outcome', false); await two('T-2262', 'outcome', 'ogw_dl_outcome', true);
  // F3: the engine is ended too; the download is cut when its folder appears in the Data library
  for (const side of ['exposure', 'outcome']) await part('T-0975', async () => {
    O.answer('ok'); O.slow(0); await G.sign(t, p); await G.catalogue(t, p); if (side === 'outcome' && lib().indexOf('Stand-in exposure') < 0) await G.get(t, p, 'exposure'); let old = lib(); await G.panel(t, p, side); O.slow(6); const c = await P.caught(t, a, jobs(), 'ogw_check_' + side, () => tap(p, 'ogw_dl'), 3500); await P.killEngine(t, a); if (P.alive(c.pid)) await P.end(t, a, c.pid); await again();
    t.ok('T-0975', side + ', killed during the check: nothing new in the Data library', c.running && lib().join() === old.join(), lib().join(', ')); await G.sign(t, p); await G.panel(t, p, side); t.ok('T-0975', side + ', the check can be done afterwards', (await G.check(t, p)) === true, await st(p, 'S.ogw.panel.check.msg'));
    const name = 'Cut ' + side; if (await p.locator('#og_name').count()) await P.type(p, '#og_name', name); old = lib(); const d = await P.cutAt(t, a, P.libDir(a), /^[^.]/, () => tap(p, 'ogw_dl'), { dir: jobs(), action: 'ogw_dl_' + side }); await P.killEngine(t, a); await again();
    const seen = await st(p, '(S.lib || []).map((x) => x.trait)'), h = halves(old); t.ok('T-0975', side + ', killed during the saving (' + d.hit + '): no half dataset is offered', !!d.hit && h.every((x) => seen.indexOf(x.split(':')[0]) < 0), h.join('; ') + ' | offered: ' + seen.join(', '));
    await G.sign(t, p); await G.panel(t, p, side); await G.check(t, p); if (await p.locator('#og_name').count()) await P.type(p, '#og_name', name); await G.save(t, p); const n = lib().filter((x) => old.indexOf(x) < 0); t.ok('T-0975', side + ', the download works afterwards and is whole', n.length >= 1 && n.every((x) => whole(x) === 'whole'), n.map((x) => x + ': ' + whole(x)).join('; ') + ' | ' + await P.notice(p));
  });
  // a ready list of 5: the answer changes after the second dataset was saved
  const five = (id, code, text, stop, n) => part(id, async () => {
    O.answer('ok'); O.slow(0); await G.sign(t, p); await G.catalogue(t, p); if (P.studyDirs(a.studies).indexOf('List ' + code) < 0) await P.newStudy(t, p, 'List ' + code); else await P.openStudy(t, p, 'List ' + code); const old = lib(), ids = await G.list(t, p, 5); O.slow(2); const c0 = O.calls();
    await tap(p, 'exl_dl'); await t.until(() => lib().filter((x) => old.indexOf(x) < 0).length >= 2, 120000, 'two datasets'); O.answer(code); await t.until(() => st(p, '!S.exl.busy'), 180000, 'the end of the list'); await t.idle(p, 3000); const b = await P.body(p), got = lib().filter((x) => old.indexOf(x) < 0), q = O.calls() - c0;
    t.ok(id, 'the text: ' + stop, b.indexOf(stop) >= 0, await st(p, 'S.exl.msg')); t.ok(id, 'the reason: ' + text, b.indexOf(text) >= 0, await st(p, 'S.exl.msg')); t.ok(id, 'what was loaded is kept and whole', got.length >= 2 && got.length < 5 && got.every((x) => whole(x) === 'whole'), got.map((x) => x + ': ' + whole(x)).join('; '));
    console.log(code + ': ' + q + ' requests'); if (n) return n(ids, got, old); t.ok(id, 'the list stopped at once: the later datasets were not asked for', (await st(p, '((S.exl.done || {}).failed || []).length')) === 1, await st(p, 'JSON.stringify((S.exl.done || {}).failed || [])'));
  });
  await five('T-0923', 'dns', 'Cannot reach OpenGWAS. Check the internet connection (it may be slow or unstable, or a firewall or proxy may block it) and try again. Imported files and saved studies still work.', 'Stopped after three connection failures in a row:', async (ids, got, old) => {
    O.answer('ok'); O.slow(0); await tap(p, 'exl_dl').catch(async () => { for (const x of ids) if (!(await p.locator(P.sel('exl_t', x)).isChecked())) await p.locator(P.sel('exl_t', x)).click(); await tap(p, 'exl_dl'); }); await t.until(() => st(p, '!S.exl.busy && !!S.exl.done'), 180000, 'the second run of the list'); const n = lib().filter((x) => old.indexOf(x) < 0);
    t.ok('T-0923', 'the other 3 go on', n.length === 5 && n.every((x) => whole(x) === 'whole'), n.join(', ')); t.ok('T-0923', 'the 2 that were there are not replaced', got.every((x) => n.indexOf(x) >= 0) && (await st(p, 'S.exl.done.failed.length')) === 0, await st(p, 'JSON.stringify(S.exl.done)'));
  });
  await five('T-0932', '401', 'OpenGWAS did not accept the access token. It may be missing, mistyped or expired (tokens last for a limited time). Create a new token at api.opengwas.io and paste it in Settings.', 'Stopped: every later request would fail the same way.');
  await five('T-0935', '429', 'OpenGWAS has limited how many requests this token can make for now. Nothing was lost. Wait a while and try again.', 'Stopped: every later request would fail the same way.');
});
