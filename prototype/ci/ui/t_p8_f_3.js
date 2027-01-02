'use strict';
// t_p8_f_3.js: Phase 8, F9, F26, F27, F40, F41, F42, F44, F45, F47, F48: the tasks of the package, the checks and the look-ups are ended in the middle.
// The look-ups (F40, F42, F44, F45) ask public servers without a token: the process is ended while it works, so no answer is needed for the message.
const P = require('./p8_base.js'), { fs, path, st, act, tap } = P, NAME = 'Package tasks';
const MARK = 'This package was not finished';
P.B.run('t_p8_f_3', { 'T-0981': 5, 'T-2253': 8, 'T-2254': 9, 'T-2267': 7, 'T-2268': 9, 'T-2269': 7, 'T-2271': 7, 'T-2272': 7, 'T-2274': 9, 'T-2275': 8 }, async (t) => {
  let a = await P.begin(t), p = a.page, dir = '', good = ''; const again = async () => { a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  await part(['T-0981', 'T-2253', 'T-2254', 'T-2267', 'T-2268', 'T-2269', 'T-2271', 'T-2272', 'T-2274', 'T-2275'], async () => {
    const q = await P.addPair(t, p, a, { tag: 'Pack', n: 24, seed: 31 }); await P.study(t, p, { name: NAME, ex: q.ex, out: q.out }); dir = P.dirOf(a, NAME);
  });
  const at = async (s) => { if ((await st(p, 'S.study && S.study.name')) !== NAME) await P.openStudy(t, p, NAME); await t.go(p, s); await t.idle(p, 8000); };
  const review = async () => { await at('results'); await act(p, 'to_outliers'); await t.until(() => st(p, 'S.screen === "outliers" && (S.inst || []).length > 0'), 60000, 'the variants'); await t.idle(p, 8000); };
  const packs = () => { const d = path.join(dir, '05_publication'); return fs.existsSync(d) ? fs.readdirSync(d).filter((x) => x[0] !== '.' && fs.statSync(path.join(d, x)).isDirectory()).sort().map((x) => path.join(d, x)) : []; };
  const has = (d, f) => fs.existsSync(path.join(d, f)), whole = (d) => !has(d, 'NOT_COMPLETE.txt') && has(d, 'README.txt') && has(d, 'SHA256SUMS.txt'), marked = (d) => has(d, 'NOT_COMPLETE.txt') && fs.readFileSync(path.join(d, 'NOT_COMPLETE.txt'), 'utf8').indexOf(MARK) >= 0;
  const begun = (old) => () => t.until(() => packs().some((d) => old.indexOf(d) < 0 && P.walk(d).length >= 4), 240000, 'the first files of the package');
  await part('T-2274', async () => {
    await at('export'); const old = packs(); let bad = '';
    await P.killed(t, p, a, 'T-2274', { action: 'build_package', dir, name: NAME, pairs: 1, ms: 900000, after: begun(old), press: () => tap(p, 'build_package'), back: () => P.usable(p, 'build_package'),
      extra: async () => { bad = packs().filter((d) => old.indexOf(d) < 0)[0] || ''; t.ok('T-2274', 'the folder is marked: NOT_COMPLETE.txt', !!bad && marked(bad), bad + ': ' + (bad ? fs.readdirSync(bad).join(', ') : 'no folder')); t.ok('T-2274', 'the page does not say that a package was built', !(await P.sees(p, 'PACKAGE BUILT')) && !(await st(p, '!!(S.pkg && S.pkg.ok)')), await P.say(p)); },
      last: async () => { good = packs().filter((d) => old.indexOf(d) < 0 && d !== bad).pop() || ''; t.ok('T-2274', 'the second start gives a whole package with a new number', !!good && whole(good) && marked(bad), good + ': ' + (good ? fs.readdirSync(good).join(', ') : 'no second folder')); } });
  });
  await part('T-0981', async () => {
    await at('export'); let old = packs(); const before = P.snap(dir), c = await P.caught(t, a, dir, 'build_package', () => tap(p, 'build_package'), begun(old)); await P.killEngine(t, a); const s = await P.ended(t, c.job, 900000); const one = packs().filter((d) => old.indexOf(d) < 0)[0] || '';
    t.ok('T-0981', 'only the engine is killed: the package is whole, or it is marked', c.running && !!one && (whole(one) || marked(one)) && (s.state !== 'done' || whole(one)), s.state + ', ' + one + ': ' + (one ? fs.readdirSync(one).join(', ') : ''));
    await again(); await at('export'); old = packs(); const d = await P.caught(t, a, dir, 'build_package', () => tap(p, 'build_package'), begun(old)); await P.killEngine(t, a); await P.end(t, a, d.pid); const two = packs().filter((x) => old.indexOf(x) < 0)[0] || '';
    t.ok('T-0981', 'engine and task are killed: NOT_COMPLETE.txt is in the folder', d.running && !!two && marked(two), two + ': ' + (two ? fs.readdirSync(two).join(', ') : '')); await again(); await at('export'); P.kept(t, 'T-0981', 'no finished table changed', before, dir);
    const was = two ? P.snap(two, /./) : {}, n = packs(); await tap(p, 'build_package'); await t.until(() => st(p, '!!S.pkg && !S.pkgBusy'), 900000, 'the next package'); const three = packs().filter((x) => n.indexOf(x) < 0)[0] || '';
    t.ok('T-0981', 'the next package gets a new number and is whole', !!three && whole(three), three); t.ok('T-0981', 'and nothing is written into the unfinished one', Object.keys(was).length > 0 && !P.changed(was, P.snap(two, /./)).length, P.changed(was, P.snap(two || dir, /./)).join()); good = three || good;
  });
  await part('T-2253', async () => {
    await at('export'); const n = () => st(p, '((S.rev || {}).rows || []).length'); await P.killed(t, p, a, 'T-2253', { action: 'reviewer_check', dir, name: NAME, pairs: 1, press: () => tap(p, 'reviewer_check'), back: () => P.usable(p, 'reviewer_check'),
      extra: async () => { t.ok('T-2253', 'no list that looks complete', (await n()) === 0 && !(await P.sees(p, /\d+ for review, \d+ not run, \d+ OK/)), await n()); }, last: async () => { await t.until(async () => (await n()) > 0, 20000).catch(() => null); t.ok('T-2253', 'the second start gives the list', (await n()) > 5, await n()); } });
  });
  await part('T-2254', async () => {
    if (!good) throw new Error('no whole package to check'); await t.go(p, 'home'); await P.type(p, '#verify_path', good); const V = path.join(a.config, 'verification_reports'), none = () => st(p, '!(S.ver.res && (S.ver.res.report || S.ver.res.ok))');
    await P.killed(t, p, a, 'T-2254', { action: 'verify_run', dir: V, root: dir, name: NAME, pairs: 1, ms: 900000, after: 4000, how: 'Start it again from its own button.', retry: false, press: () => tap(p, 'verify_go'), second: () => tap(p, 'verify_go'), back: () => P.usable(p, 'verify_go'),
      extra: async () => { t.ok('T-2254', 'never "verified"', (await none()) && !(await P.sees(p, /every (saved )?(number|estimate) (matches|was reproduced)|all (numbers|estimates) match|\bverified\b/i)), await P.say(p)); t.ok('T-2254', 'Retry is not offered', !(await P.has(p, 'job_retry'))); },
      last: async () => { t.ok('T-2254', 'the second start gives the report', !!(await t.until(async () => !(await none()), 20000).catch(() => false)), await st(p, '(S.ver.res || {}).msg || ""')); } });
  });
  await part('T-2275', async () => {          // the check of the study runs by itself when the Check step is opened
    const press = async () => { await P.home(t, p); await P.openStudy(t, p, NAME); await p.evaluate(() => window.__MRS.go('check')); }, rows = () => st(p, '!S.validBusy && Array.isArray(S.valid) ? S.valid.length : (S.valid && S.valid.rows ? S.valid.rows.length : (S.valid ? Object.keys(S.valid).length : 0))');
    await P.killed(t, p, a, 'T-2275', { action: 'validate', dir, name: NAME, pairs: 1, after: 500, press, reset: async () => { await t.go(p, 'home'); }, back: () => P.usable(p, 'job_retry'),
      extra: async () => { t.ok('T-2275', 'no list that looks complete: the page says that the results are not shown', await P.sees(p, 'its background task stopped before it finished, so the results of an earlier check are not shown. Use Retry.'), await P.say(p)); },
      last: async () => { t.ok('T-2275', 'the second start gives the list', !!(await t.until(async () => (await rows()) > 0 && !(await P.sees(p, 'its background task stopped before it finished')), 20000).catch(() => false)), await rows()); } });
  });
  const look = (id, action, button, o) => part(id, async () => { await o.at(); await P.killed(t, p, a, id, Object.assign({ action, dir, name: NAME, pairs: 1, after: 700, press: () => tap(p, button), back: () => P.usable(p, button), ms: 600000 }, o)); });
  await look('T-2269', 'genes_lookup', 'genes_lookup', { at: review, extra: async () => { t.ok('T-2269', '"not looked up" is not shown as "no gene"', (await P.sees(p, 'Nearest genes not looked up yet.')) && !(await P.sees(p, /no gene/i)), await P.say(p)); } });
  await look('T-2272', 'pop_closest', 'pop_closest', { at: async () => { await at('check'); await P.checked(t, p); await t.until(() => P.has(p, 'pop_closest'), 20000, 'the button of the population check'); }, extra: async () => { t.ok('T-2272', 'no population is shown as found', !Object.keys(await st(p, 'S.popClose || {}')).length && !(await P.sees(p, /closest to [A-Z]{3}\b/)), await st(p, 'JSON.stringify(S.popClose || {})')); } });
  await look('T-2271', 'prior_check', 'prior_check', { at: async () => { await at('export'); await t.until(() => st(p, '!(S.prior || {}).busy'), 300000, 'the end of the look-up that starts by itself'); await t.until(() => P.usable(p, 'prior_check'), 20000, 'its button'); },
    extra: async () => { const b = await P.body(p), m = b.match(/.{0,80}(no (earlier|published) (studies|evidence|analyses|MR)[^.]*|nothing (was )?found).{0,60}/i); t.ok('T-2271', '"not looked up" is not shown as "nothing found"', !m || await st(p, '!!(S.prior && S.prior.msg) || ((S.prior.res || {}).pairs || []).every((r) => r.mreve_checked || r.pubmed_checked)'), m && m[0]); } });
  await part('T-2267', async () => {
    await review(); const l = p.locator('[data-a="scr_run"]:visible').first(); await l.scrollIntoViewIfNeeded(); await P.killed(t, p, a, 'T-2267', { action: 'screen_run', dir, name: NAME, pairs: 1, ms: 900000, after: 2000, press: () => tap(p, 'scr_run'), back: () => P.usable(p, 'scr_run'),
      extra: async () => { const b = await P.body(p), m = b.match(/\d+ variants (screened|asked) on [^:]*: 0 associations.{0,80}/); t.ok('T-2267', '"not looked up" is not shown as "nothing found"', !m || /Incomplete screen/.test(b), m && m[0]); } });
  });
  // F41: a saved screen in the form of an earlier version (the hits inside the saved state, above 5 MB) is written into the study; its move starts when the study is opened
  await part('T-2268', async () => {
    await P.home(t, p); await t.stop(a); const db = path.join(dir, '.engine', 'project.sqlite'), R = (code) => P.rcode('con <- DBI::dbConnect(RSQLite::SQLite(), ' + JSON.stringify(db) + '); RSQLite::sqliteSetBusyHandler(con, 20000L)\n' + code + '\nDBI::dbDisconnect(con)\n').trim();
    R('n <- 60000L; i <- seq_len(n); h <- paste0("{\\"query_snp\\":\\"rs", 9100000 + 37 * (i %% 24), "\\",\\"trait\\":\\"Invented trait number ", i, " with a name of some length\\",\\"category\\":\\"Other\\",\\"catalogue\\":\\"Invented catalogue\\",\\"dataset_id\\":\\"sim-", i, "\\",\\"p\\":", 1e-9 / i, ",\\"beta\\":", i / 1e6, ",\\"se\\":0.001,\\"n\\":1000,\\"source\\":\\"Invented\\",\\"related\\":false}", collapse = ",")\n' +
      'v <- paste0("{\\"old screen\\":{\\"res\\":{\\"date\\":\\"2026-11-01\\",\\"variants\\":[\\"rs9100000\\"],\\"hits\\":[", h, "]}}}")\nDBI::dbExecute(con, "INSERT OR REPLACE INTO ui_state(key, value_json, updated_at) VALUES (\'screen\', ?, \'2026-11-01T00:00:00Z\')", params = list(v))');
    const hits = () => R('o <- DBI::dbGetQuery(con, "SELECT json_extract(value_json, \'$.\\"old screen\\".res.hits\') AS h FROM ui_state WHERE key = \'screen\'")$h; form <- "old"; if (length(o) != 1L || is.na(o) || nchar(o) < 1000) { form <- "new"; o <- DBI::dbGetQuery(con, "SELECT hits_json AS h FROM screen_hits WHERE skey = \'old screen\'")$h }; n <- DBI::dbGetQuery(con, "SELECT json_array_length(?) AS n", params = list(o))$n; f <- tempfile(); writeBin(charToRaw(DBI::dbGetQuery(con, "SELECT json(?) AS j", params = list(o))$j), f); cat(n, unname(tools::md5sum(f)), form)').split(' ');
    const h0 = hits(); await again(); const moving = (job) => t.until(() => fs.readFileSync(path.join(job, 'events.jsonl'), 'utf8').indexOf('"live"') >= 0, 60000, 'the start of the move').then(() => t.sleep(150));
    await P.killed(t, p, a, 'T-2268', { action: 'screen_store_move', dir, name: NAME, pairs: 1, after: moving, press: async () => { await P.home(t, p); await t.go(p, 'studies'); await tap(p, 'open', NAME); }, back: () => P.usable(p, 'job_retry'),
      extra: async () => { const h = hits(); t.ok('T-2268', 'the same hits after the kill', h0[0] === '60000' && h0[2] === 'old' && h[0] === h0[0] && h[1] === h0[1], h0 + ' | ' + h); },
      last: async () => { const h = hits(); t.ok('T-2268', 'the move is completed by the second start', h[2] === 'new', h.join()); t.ok('T-2268', 'with the same hits', h[0] === h0[0] && h[1] === h0[1], h0 + ' | ' + h); } });
  });
});
