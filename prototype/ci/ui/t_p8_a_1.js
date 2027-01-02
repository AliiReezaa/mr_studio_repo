'use strict';
// t_p8_a_1.js: Phase 8, A11: the connection is cut while the LD panel and the LD scores are downloaded (small invented files from a server on this computer). The files of the LHC-MR authors are not part of this test.
const { P, W, refs } = require('./ref_base.js'), { fs, path, st, tap } = P;
P.B.run('t_p8_a_1', { 'T-0928': 9 }, async (t) => {
  const R = await refs(), s = R.s, user = fs.mkdtempSync(path.join(P.os.tmpdir(), 'user_')); let a = await P.begin(t, { env: { R_USER_DATA_DIR: user } }), p = a.page; const again = async () => { s.again(); a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  await part('T-0928', async () => {
    const ld = a.act.ld, has = () => st(p, '!!((S.ld || {}).installed || {}).EUR'), full = R.size('panel.tgz'); await t.go(p, 'settings'); s.cut = 4 * 1048576; await tap(p, 'ld_download');
    // the app tries 50 times and waits 10 s after each, so the reason comes after about 9 minutes
    const told = await t.until(async () => { const m = (await P.body(p)).match(/The download stopped at (\d+) of (\d+) bytes\. Start it again to continue where it stopped\./); return m && Number(m[1]) < full && Number(m[2]) === full && m[0]; }, 780000, 'the reason').catch(() => ''); t.ok('T-0928', 'LD panel: the page gives the reason', !!told, told || await P.say(p));
    t.ok('T-0928', 'LD panel: the cut file is not counted as installed', !(await has()) && !fs.existsSync(path.join(ld, 'EUR.bed')), fs.readdirSync(ld).join()); s.again(); t.ok('T-0928', 'LD panel: the button can be used again', await P.usable(p, 'ld_download')); await tap(p, 'ld_download'); await t.until(has, 180000, 'the installed panel').catch(() => null); t.ok('T-0928', 'LD panel: a new start works, the files are the ones of the archive', (await has()) && R.same(ld), fs.readdirSync(ld).join());
  });
  await part('T-0928', async () => {
    if (!R.same(a.act.ld)) for (const x of ['EUR.bed', 'EUR.bim', 'EUR.fam']) fs.copyFileSync(path.join(R.pan, x), path.join(a.act.ld, x)); s.again(); await W.full(t, p, a, 'Two complete'); await t.go(p, 'results'); await t.until(() => st(p, '!!S.ldscRef && S.ldscRef.official !== undefined'), 60000, 'the state of the LD scores'); await t.idle(p, 8000); s.cut = 1572864; await tap(p, 'ldsc_fetch');
    t.ok('T-0928', 'LD scores: the page gives the reason', await P.shows(t, p, /The download stopped after 5 attempts \([^)]+\)\. What arrived is kept: click Download again to continue where it stopped\./, 240000), await P.say(p)); t.ok('T-0928', 'LD scores: the cut file is not counted as installed', (await st(p, 'S.ldscRef.official')) === false && !fs.existsSync(path.join(a.act.ldsc, 'eur_w_ld_chr', '22.l2.ldscore.gz')), fs.readdirSync(a.act.ldsc).join());
    s.again(); t.ok('T-0928', 'LD scores: the button can be used again', await P.usable(p, 'ldsc_fetch')); await tap(p, 'ldsc_fetch'); await t.until(() => st(p, 'S.ldscRef.official === true'), 120000, 'the installed LD scores').catch(() => null); t.ok('T-0928', 'LD scores: a new start works', (await st(p, 'S.ldscRef.official')) === true, JSON.stringify(P.json(path.join(a.act.ldsc, 'fetch_status.json'))));
  });
  await part('T-0928', async () => { t.ok('T-0928', 'nothing was written into the reference folder of the user', P.walk(user).length === 0, P.walk(user).join()); });
  s.close();
});
