'use strict';
// t_actions_2.js: the Question step (kind, plan, name) and the choices on the Data step.
const A = require('./act_base.js'), B = A.B, { act, st } = A;
const DET = ['presso', 'radial', 'radegger', 'cook', 'studres'], same = (x, y) => JSON.stringify([...x].sort()) === JSON.stringify([...y].sort());
const on = (p, a, v) => A.attr(p, a, v, 'aria-pressed').then((x) => x === 'true');
B.run('actions_2', { 'T-0541': 13, 'T-0542': 4, 'T-0543': 14, 'T-0544': 10, 'T-0545': 7, 'T-0546': 5, 'T-0547': 7, 'T-0549': 10 }, async (t) => {
  let a = await A.begin(t), p = a.page;
  const fresh = async () => { await t.go(p, 'home'); await act(p, 'new'); }, press = async (nm) => { await A.type(p, '#nm', nm); await act(p, 'q_next'); await t.sleep(1500); await t.idle(p, 5000); };
  await t.part('T-0543', async () => {
    await fresh(); await press(''); t.ok('T-0543', 'empty name: the reason', await A.sees(p, 'Give the study a name.')); t.ok('T-0543', 'empty name: nothing is made', A.studyDirs(a.studies).length === 0 && await st(p, 'S.screen') === 'question', A.studyDirs(a.studies));
    await press('     '); t.ok('T-0543', 'only spaces: the reason', await A.sees(p, 'Give the study a name.')); t.ok('T-0543', 'only spaces: nothing is made', A.studyDirs(a.studies).length === 0, A.studyDirs(a.studies));
  });
  await t.part('T-0543', async () => {
    await fresh(); await A.type(p, '#aim', 'First words of the aim'); await press('A/B\\C:D*E?F'); await t.until(() => st(p, 'S.study && S.screen === "data"'), 60000, 'the study with signs in its name'); t.ok('T-0543', 'signs that a folder cannot have are removed', A.studyDirs(a.studies).join() === 'A B C D E F', A.studyDirs(a.studies));
    await act(p, 'nav', 'question'); t.ok('T-0543', 'the name of a study that exists cannot be changed here', await p.locator('#nm').isDisabled()); await A.type(p, '#aim', 'Second words of the aim'); await act(p, 'q_next'); await t.idle(p, 5000);
    await A.newStudy(t, p, 'In between'); await A.openStudy(t, p, 'A B C D E F'); await act(p, 'nav', 'question'); t.ok('T-0543', 'the changed aim is kept', await A.val(p, '#aim') === 'Second words of the aim', await A.val(p, '#aim')); t.ok('T-0543', 'with the name of the study', await A.val(p, '#nm') === 'A B C D E F', await A.val(p, '#nm'));
  });
  await t.part('T-0543', async () => {
    const long = 'L' + '123456789 '.repeat(10).trim().replace(/ /g, 'x'); await fresh(); await A.type(p, '#nm', long); const shown = await A.val(p, '#nm'); await act(p, 'q_next'); await t.until(() => st(p, 'S.study && S.screen === "data"'), 60000, 'the study with the long name');
    t.ok('T-0543', '100 characters: cut at 60', A.studyDirs(a.studies).indexOf(long.slice(0, 60)) >= 0 && long.length === 100, A.studyDirs(a.studies)); t.ok('T-0543', 'and the box shows the cut name before the press', shown === long.slice(0, 60), shown);
  });
  await t.part('T-0543', async () => {
    // the sentence of app.R for a study that exists; studio_core.R has a second one ("A folder named ..."), which a name typed on this page does not reach
    await A.newStudy(t, p, 'Taken name'); const before = A.studyDirs(a.studies).join(); await fresh(); await press('Taken name'); t.ok('T-0543', 'a name that exists: refused, and the sentence names it and the two ways on', await A.sees(p, 'A study named "Taken name" already exists. Choose another name, or open it from Studies.') && await st(p, 'S.screen === "question" && !S.study'), await st(p, 'S.err')); t.ok('T-0543', 'a name that exists: no second study', A.studyDirs(a.studies).join() === before, A.studyDirs(a.studies));
  });
  await t.part('T-0543', async () => {
    await fresh(); await A.type(p, '#nm', 'Good name'); await A.twice(p, 'q_next'); await t.until(() => st(p, 'S.study && S.study.name === "Good name" && S.screen === "data"'), 60000, 'the study Good name'); await t.sleep(3000); await t.idle(p, 5000);
    t.ok('T-0543', 'pressed twice: one study', A.studyDirs(a.studies).filter((x) => /^Good name/.test(x)).join() === 'Good name', A.studyDirs(a.studies)); await act(p, 'nav', 'question'); t.ok('T-0543', 'pressed twice: no message that the name exists', !(await A.sees(p, 'already exists')), await st(p, 'S.err'));
  });
  await t.part('T-0542', async () => {
    // with traits chosen: a study without any opens on Question, where the steps after it are still off in the side bar
    const sw = () => A.attr(p, 'prereg', undefined, 'aria-checked'); await A.newStudy(t, p, 'Plan'); await A.pick(p, 'expA', 'outA'); await A.toCheck(t, p); await act(p, 'nav', 'question'); await act(p, 'prereg'); t.ok('T-0542', 'the switch moves at once', await sw() === 'true'); await act(p, 'q_next'); await t.idle(p, 5000);
    a = await A.again(t, a); p = a.page; await A.openStudy(t, p, 'Plan'); await act(p, 'nav', 'question'); t.ok('T-0542', 'saved with Continue: on after a new start', await sw() === 'true');
    await act(p, 'prereg'); t.ok('T-0542', 'the switch goes off', await sw() === 'false'); await act(p, 'nav', 'data'); await t.idle(p, 5000); a = await A.again(t, a); p = a.page; await A.openStudy(t, p, 'Plan'); await act(p, 'nav', 'question'); t.ok('T-0542', 'left by the side bar: off after a new start', await sw() === 'false');
  });
  await t.part('T-0544', async () => {
    await A.newStudy(t, p, 'Ticks'); t.ok('T-0544', 'nothing chosen: 0 and the sentence on what will be checked', (await A.body(p)).split('0 selected').length === 3 && await A.sees(p, 'this shows what will be checked for them')); await A.pick(p, ['expA', 'expC']);
    t.ok('T-0544', 'the count follows', await A.sees(p, '2 selected')); t.ok('T-0544', 'the chosen names follow', await A.sees(p, 'Selected: Simulated exposure A, Simulated exposure C'), (await A.body(p)).match(/Selected: .{0,80}/)); t.ok('T-0544', 'the list of what will be checked follows', await A.sees(p, 'Genome build harmonised') && !(await A.sees(p, 'this shows what will be checked for them')));
    await A.pick(p, [], 'outA'); t.ok('T-0544', 'the number of pairs follows', /(^| )2 exposure.outcome pairs/.test(await A.body(p)), (await A.body(p)).match(/.{20}exposure.outcome pair.{5}/));
    await A.type(p, '#q', 'exposure B'); t.ok('T-0544', 'the search hides the others', !(await A.has(p, 'pick_ex', 'expD')) && await A.has(p, 'pick_ex', 'expB')); await A.pick(p, 'expB'); t.ok('T-0544', 'a tick made in the search counts', await A.sees(p, '3 selected')); await A.type(p, '#q', '');
    t.ok('T-0544', 'the ticks survive the search', await on(p, 'pick_ex', 'expA') && await on(p, 'pick_ex', 'expB') && await on(p, 'pick_ex', 'expC') && !(await on(p, 'pick_ex', 'expD'))); await A.pick(p, 'expC'); t.ok('T-0544', 'unticking takes one off', await A.sees(p, '2 selected') && !(await on(p, 'pick_ex', 'expC')));
  });
  await t.part('T-0545', async () => {
    await A.newStudy(t, p, 'Ticks on the right'); await A.pick(p, 'expA', ['outA', 'outC', 'outD']); t.ok('T-0545', 'the count and the names follow', await A.sees(p, '3 selected') && await A.sees(p, 'Selected: Simulated outcome A, Simulated outcome C, Simulated outcome D')); await A.type(p, '#q', 'outcome B'); await A.pick(p, [], 'outB'); await A.type(p, '#q', '');
    t.ok('T-0545', 'the ticks survive the search', (await Promise.all(['outA', 'outB', 'outC', 'outD'].map((x) => on(p, 'pick_out', x)))).every(Boolean)); await A.pick(p, [], 'outD'); t.ok('T-0545', 'unticking takes one off', await A.sees(p, '3 selected') && !(await on(p, 'pick_out', 'outD')));
  });
  await t.part(['T-0544', 'T-0545'], async () => {
    await A.newStudy(t, p, 'Ticks kept'); await A.pick(p, ['expA', 'expB'], ['outA', 'outB', 'outC']); await t.sleep(1500); a = await A.again(t, a); p = a.page; await A.openStudy(t, p, 'Ticks kept'); await act(p, 'nav', 'data'); t.ok('T-0544', 'the ticks are kept with the study', (await Promise.all(['expA', 'expB', 'expC', 'expD'].map((x) => on(p, 'pick_ex', x)))).join() === 'true,true,false,false');
    t.ok('T-0545', 'the ticks are kept with the study', (await Promise.all(['outA', 'outB', 'outC', 'outD'].map((x) => on(p, 'pick_out', x)))).join() === 'true,true,true,false');
  });
  await t.part('T-0547', async () => {
    await A.newStudy(t, p, 'Population'); await A.pick(p, 'expA', 'outA');
    const b = (n) => p.locator('aside button', { hasText: new RegExp('^' + n + '$') }), col = (n) => b(n).evaluate((e) => getComputedStyle(e).backgroundColor); t.ok('T-0547', 'European is on and marked', await b('EUR').isEnabled() && await col('EUR') !== await col('EAS'), await col('EUR')); const c0 = await col('EUR'); await b('EUR').click(); await t.idle(p, 3000); t.ok('T-0547', 'pressing it keeps it', await col('EUR') === c0 && await st(p, 'S.pop') === 'EUR');
    for (const n of ['EAS', 'AFR']) { t.ok('T-0547', n + ' is off', await b(n).isDisabled()); t.ok('T-0547', n + ' says why', await b(n).getAttribute('title') === 'The simulated traits are European only', await b(n).getAttribute('title')); }
    await A.newStudy(t, p, 'No traits'); t.ok('T-0547', 'shown only with simulated traits', await b('EAS').count() === 0);
  });
  await t.part('T-0541', async () => {
    await A.newStudy(t, p, 'Kinds'); await A.pick(p, 'expA', 'outA'); await A.toCheck(t, p); await A.toMethods(t, p); await A.setMethods(p, ['ivw_mre', 'wm']); await act(p, 'nav', 'question'); const pics = {};
    for (const [k, want, why] of [['bidir', ['ivw_mre', 'wm'], 'the chosen methods stay'], ['multi', ['mvivw', 'mvegger', 'mvmedian'], 'its default set'], ['mediation', ['ivw_mre', 'egger', 'wm', 'mvivw'].concat(DET), 'its default set'], ['basic', ['ivw_mre', 'egger', 'wm'].concat(DET), 'only its own methods stay']]) {
      await act(p, 'kind', k); t.ok('T-0541', k + ' is marked, and no other', (await p.locator('[data-a="kind"][aria-pressed="true"]').evaluateAll((x) => x.map((e) => e.getAttribute('data-v')))).join() === k);
      await t.until(() => p.locator('[role="img"][aria-label="Study design diagram: ' + k + '"] svg').count(), 60000, 'the diagram of ' + k); pics[k] = await p.locator('[role="img"][aria-label="Study design diagram: ' + k + '"]').innerHTML(); t.ok('T-0541', k + ': its diagram is drawn', pics[k].length > 500); const ms = await st(p, 'S.methods'); t.ok('T-0541', k + ': ' + why, same(ms, want), ms); }
    t.ok('T-0541', 'the four diagrams differ', new Set(Object.values(pics)).size === 4);
  });
  // eight small imported datasets that can take any role
  const ds = [1, 2, 3, 4, 5, 6, 7, 8].map((i) => 'lib:Trait ' + i);
  const traits = async () => { for (let i = 1; i <= 8; i++) { if (A.libDirs(a).indexOf('Trait ' + i) >= 0) continue; const rows = A.gwas({ n: 14, seed: 40 + i }); await A.importFile(t, p, A.write(A.path.join(a.act.files, 'trait' + i + '.csv'), rows, 'x'), A.facts('either', 'Trait ' + i)); } };      // each part that needs them asks for them, and only what is missing is imported
  await t.part('T-0545', async () => {
    await traits(); await A.newStudy(t, p, 'Same on both sides'); await A.pick(p, ds[0], ds[0]); await A.toCheck(t, p); t.ok('T-0545', 'the same trait on both sides: blocked by the data validation', (await st(p, 'S.valid.rows.filter((r) => r.level === "BLOCK").length')) > 0, await st(p, 'S.valid.rows')); await act(p, 'c_next'); t.ok('T-0545', 'Continue does not open Methods', await st(p, 'S.screen') === 'check' && await A.modal(p) === 1, await st(p, 'S.screen')); t.ok('T-0545', 'and the window names it', await A.sees(p, 'Same GWAS on both sides'));
  });
  await t.part('T-0546', async () => {
    await traits(); await A.newStudy(t, p, 'Steps between', 'mediation'); await A.pick(p, ds[0], ds[7], ds[1]); await act(p, 'd_next'); t.ok('T-0546', '1 mediator: Check opens', await st(p, 'S.screen') === 'check', await A.notice(p)); await act(p, 'nav', 'data');
    await A.pick(p, [], [], ds[1]); await act(p, 'nav', 'check'); t.ok('T-0546', '0 mediators: the reason, and Data stays', await A.sees(p, 'Choose at least one mediator.') && await st(p, 'S.screen') === 'data', await A.notice(p));      // the button itself is off without a mediator, so the step in the side bar asks for Check
    await A.pick(p, [], [], ds.slice(1, 6)); await act(p, 'd_next'); t.ok('T-0546', '5 mediators: Check opens', await st(p, 'S.screen') === 'check', await A.notice(p)); await act(p, 'nav', 'data'); await A.pick(p, [], [], ds[6]); await act(p, 'd_next'); t.ok('T-0546', '6 mediators: the reason, and Data stays', await A.sees(p, 'Choose no more than five mediators.') && await st(p, 'S.screen') === 'data', await A.notice(p));
  });
  await t.part('T-0546', async () => {
    // on the Data step a trait chosen as the exposure leaves the mediators by itself; the two meet when the exposure is changed while the study is of another kind
    await traits(); await A.newStudy(t, p, 'Exposure between', 'mediation'); await A.pick(p, ds[0], ds[7], ds[1]); await act(p, 'd_next'); await t.until(() => st(p, 'S.screen === "check"'), 30000, 'the Check step'); await act(p, 'nav', 'question'); await act(p, 'kind', 'basic'); await act(p, 'q_next'); await t.until(() => st(p, 'S.screen === "data"'), 30000, 'the Data step'); await A.pick(p, ds[0]); await A.pick(p, ds[1]);
    await act(p, 'nav', 'question'); await act(p, 'kind', 'mediation'); if (!(await st(p, 'S.ex.join() === a && S.med.join() === a', ds[1]))) throw new Error('the starting point was not reached: ' + await st(p, 'S.ex.join() + " | " + S.med.join()')); await act(p, 'nav', 'check'); t.ok('T-0546', 'the exposure as a mediator: the reason, and Data opens instead of Check', await A.sees(p, 'The exposure cannot also be a mediator.') && await st(p, 'S.screen') === 'data', await A.notice(p));
  });
  await t.part('T-0549', async () => {
    await traits(); await A.newStudy(t, p, 'Go on'); t.ok('T-0549', 'nothing chosen: Continue to check is off', await A.off(p, 'd_next')); await A.pick(p, 'expA'); t.ok('T-0549', 'one exposure only: off', await A.off(p, 'd_next')); await A.pick(p, [], ds[7]);
    t.ok('T-0549', 'a simulated with an imported trait: the reason', await A.sees(p, 'A simulated trait cannot be paired with an imported one.')); t.ok('T-0549', 'a simulated with an imported trait: off', await A.off(p, 'd_next')); await A.pick(p, 'expA'); await act(p, 'nav', 'question'); await act(p, 'kind', 'multi'); await act(p, 'nav', 'data');
    await A.pick(p, ds[0]); await act(p, 'd_next'); t.ok('T-0549', 'multivariable with 1 exposure: the reason', await A.sees(p, 'Multivariable MR needs two to six exposures. Choose at least one more.') && await st(p, 'S.screen') === 'data', await A.notice(p));
    await A.pick(p, ds.slice(1, 7)); await act(p, 'd_next'); t.ok('T-0549', 'multivariable with 7 exposures: the reason', await A.sees(p, 'Multivariable MR needs two to six exposures. Choose no more than six.') && await st(p, 'S.screen') === 'data', await A.notice(p));
    await A.newStudy(t, p, 'Sixteen pairs'); await A.pick(p, ['expA', 'expB', 'expC', 'expD'], ['outA', 'outB', 'outC', 'outD']); await A.toCheck(t, p); t.ok('T-0549', 'good: Check opens and works through the 16 pairs', await st(p, 'S.screen') === 'check' && await st(p, 'S.facts.length') === 16, await st(p, 'S.facts.length'));
    await A.toMethods(t, p); await A.setMethods(p, ['ivw_mre', 'egger', 'wm']); await act(p, 'm_next'); await t.until(() => st(p, 'S.run && S.run.state === "running" && S.run.done >= 1'), 180000, 'the first saved pair'); await act(p, 'nav', 'data'); await A.pick(p, 'expD');
    await act(p, 'd_next'); const n = await st(p, 'S.run.state'); t.ok('T-0549', 'the run was going on at the press', n === 'running', n); t.ok('T-0549', 'during a run: the reason', await A.sees(p, 'The analysis of the earlier selection is not finished. The new selection can be used when it has ended.'), await A.notice(p)); t.ok('T-0549', 'during a run: Data stays', await st(p, 'S.screen') === 'data', await st(p, 'S.screen'));
  });
});
