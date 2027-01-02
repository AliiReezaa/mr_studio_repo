'use strict';
// t_p8_win_0.js: makes the study that t_p8_win_1.js opens on Windows (Phase 8, D6 and E7). Start it on macos-latest or ubuntu-latest; it writes OUT/other_system/studies, which the workflow hands to the Windows job (P8MAC = other_system).
const P = require('./p8_base.js'), { fs, path } = P, X = 'Gr\u00f6\u00dfe', Y = '\u9ad4\u91cd';
P.B.run('t_p8_win_0', { 'T-0962': 2 }, async (t) => {
  const a = await P.begin(t), p = a.page; await t.part('T-0962', async () => {
    const R = P.gwas({ n: 20, seed: 201 }); await P.importFile(t, p, P.write(path.join(a.act.files, 'x.csv'), R, 'x'), P.facts('exposure', X)); await P.importFile(t, p, P.write(path.join(a.act.files, 'y.csv'), R, 'y'), P.facts('outcome', Y)); await P.study(t, p, { name: 'From another system', ex: 'lib:' + X, out: 'lib:' + Y, methods: ['ivw_mre', 'egger', 'wm', 'mode'] }); await P.right(t, p, 'T-0962', 'the study of this system has the right number', R); await P.home(t, p); await t.stop(a);
    const o = path.join(process.env.OUT || '.', 'other_system'); if (fs.existsSync(o)) throw new Error(o + ' is there already'); fs.cpSync(a.studies, path.join(o, 'studies'), { recursive: true }); t.ok('T-0962', 'the folder for Windows is written', P.walk(o, /project\.sqlite$/).length === 1 && P.walk(o, /_estimates\.csv$/).length >= 4);
  });
});
