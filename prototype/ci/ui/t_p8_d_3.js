'use strict';
// t_p8_d_3.js: Phase 8, D9: two studies whose names differ only in capitals. Only on a computer whose disk takes such names for one (macos-latest, windows-latest): on Linux they are two folders and the test stops with an error.
const P = require('./p8_base.js'), { fs, path, st, act } = P;
P.B.run('t_p8_d_3', { 'T-0965': 5 }, async (t) => {
  const a = await P.begin(t), p = a.page; await t.part('T-0965', async () => {
    const probe = path.join(a.act.dir, 'Probe'); fs.writeFileSync(probe, 'x'); if (!fs.existsSync(path.join(a.act.dir, 'pROBE'))) throw new Error('this disk tells capitals apart: start this test on macOS or Windows'); await P.newStudy(t, p, 'case test'); const q = await P.addPair(t, p, a, { tag: 'Case', n: 14, seed: 33 }); await P.openStudy(t, p, 'case test'); await t.go(p, 'data'); await P.pick(p, q.ex, q.out); await P.toCheck(t, p); await P.toMethods(t, p); await P.setMethods(p, ['ivw_mre', 'egger', 'wm']); await P.runAll(t, p); const before = P.snap(a.studies);
    await P.home(t, p); await act(p, 'new'); await P.type(p, '#nm', 'Case Test'); await act(p, 'q_next'); const said = await P.shows(t, p, /A folder named "Case Test" already exists in .*Choose another name, or open that study\./, 30000); t.ok('T-0965', 'the second name is refused with the text', said, await P.say(p)); t.ok('T-0965', 'there is one study', P.studyDirs(a.studies).join() === 'case test', P.studyDirs(a.studies).join()); P.kept(t, 'T-0965', 'its tables are unchanged', before, a.studies); await P.openStudy(t, p, 'case test'); await P.right(t, p, 'T-0965', 'and it opens with its number', q.rows);
    await act(p, 'nav', 'home'); await act(p, 'new'); await P.type(p, '#nm', 'Another test'); await act(p, 'q_next'); await t.until(() => st(p, 'S.study && S.study.name === "Another test"'), 30000, 'the other study').catch(() => null); t.ok('T-0965', 'another name can be used at once', P.isStudy(path.join(a.studies, 'Another test')));
  });
});
