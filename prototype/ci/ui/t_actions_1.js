'use strict';
// t_actions_1.js: moving through the app, themes, the first-start screens, new, sample and opened studies.
const A = require('./act_base.js'), B = A.B, { act, st } = A;
const STEP = ['question', 'data', 'check', 'methods', 'run', 'results', 'export'], SAMPLE = 'Sample study insomnia on Alzheimer disease';
// the background of each theme, written down from the design
const BG = { aurora: 'rgb(11, 15, 20)', graphite: 'rgb(19, 19, 20)', ocean: 'rgb(8, 18, 31)', paper: 'rgb(245, 243, 238)', rose: 'rgb(251, 244, 245)', lilac: 'rgb(247, 244, 252)', sage: 'rgb(243, 246, 241)', peach: 'rgb(255, 246, 240)' };
const bg = (p) => p.evaluate(() => getComputedStyle(document.getElementById('root')).backgroundColor);
const cur = (p, v) => p.locator('[data-a="nav"][data-v="' + v + '"][aria-current="page"]').count();
B.run('actions_1', { 'T-0458': 20, 'T-0459': 6, 'T-0460': 26, 'T-0469': 13, 'T-0470': 4, 'T-0471': 5, 'T-0472': 3, 'T-0473': 8, 'T-0474': 6, 'T-0475': 3, 'T-0476': 5 }, async (t) => {
  let a = await A.begin(t), p = a.page;
  await t.part('T-0459', async () => {
    await A.home(t, p); const th = await st(p, 'S.theme'); await act(p, 'theme_menu'); t.ok('T-0459', 'the menu opens', await p.locator('#theme_menu').isVisible());
    const f = await p.evaluate(() => { const e = document.activeElement; return [e.getAttribute('data-a'), e.getAttribute('data-v'), e.getAttribute('aria-checked')]; }); t.ok('T-0459', 'the current theme has the focus', f[0] === 'theme' && f[1] === th && f[2] === 'true', f);
    await A.esc(p); t.ok('T-0459', 'Escape closes the menu', await p.locator('#theme_menu').count() === 0);
    t.ok('T-0459', 'the focus is back on the button', await p.evaluate(() => document.activeElement.getAttribute('data-a')) === 'theme_menu', await p.evaluate(() => document.activeElement.outerHTML.slice(0, 200)));
    await act(p, 'theme_menu'); t.ok('T-0459', 'the menu opens again', await p.locator('#theme_menu').isVisible()); await p.locator('main h1').first().click(); await t.idle(p, 3000);
    t.ok('T-0459', 'a click elsewhere closes it', await p.locator('#theme_menu').count() === 0);
  });
  await t.part('T-0460', async () => {
    await A.home(t, p);
    for (const k of ['aurora', 'graphite', 'ocean', 'rose', 'lilac', 'sage', 'peach', 'paper']) { await act(p, 'theme_menu'); await p.locator('#theme_menu [data-a="theme"][data-v="' + k + '"]').click(); await t.idle(p, 3000); t.ok('T-0460', 'menu: the window changes to ' + k, await bg(p) === BG[k], await bg(p)); }
    await act(p, 'nav', 'settings');
    for (const k of ['aurora', 'graphite', 'ocean', 'paper', 'rose', 'lilac', 'peach', 'sage']) { await p.locator('.tc[data-a="theme"][data-v="' + k + '"]').click(); await t.idle(p, 3000); t.ok('T-0460', 'Settings: the window changes to ' + k, await bg(p) === BG[k], await bg(p)); t.ok('T-0460', 'Settings: only ' + k + ' is marked', (await p.locator('.tc[aria-pressed="true"]').evaluateAll((x) => x.map((e) => e.getAttribute('data-v')))).join() === k); }
    await t.until(() => A.settings(a).theme === 'sage', 15000, 'the saved theme'); a = await A.again(t, a); p = a.page; t.ok('T-0460', 'the choice from Settings is remembered after a new start', await bg(p) === BG.sage, await bg(p));
    await act(p, 'theme_menu'); await p.locator('#theme_menu [data-a="theme"][data-v="ocean"]').click(); await t.until(() => A.settings(a).theme === 'ocean', 15000, 'the saved theme'); a = await A.again(t, a); p = a.page; t.ok('T-0460', 'the choice from the menu is remembered after a new start', await bg(p) === BG.ocean, await bg(p));
  });
  await t.part('T-0458', async () => {
    await A.home(t, p);
    for (const [k, h] of [['studies', 'studies'], ['library', 'library'], ['settings', 'settings'], ['home', 'home']]) { await act(p, 'nav', k); t.ok('T-0458', 'sidebar: ' + h, await st(p, 'S.screen') === k && await cur(p, k) === 1, await st(p, 'S.screen')); }
    await A.newStudy(t, p, 'Walk', 'basic'); await A.pick(p, 'expA', 'outA'); t.ok('T-0458', 'a step beyond the furthest one reached is off', await A.off(p, 'nav', 'methods'));
    await p.locator('[data-a="nav"][data-v="methods"]').click({ force: true }); await t.idle(p, 3000); t.ok('T-0458', 'pressing it does nothing', await st(p, 'S.screen') === 'data', await st(p, 'S.screen'));
    await A.toCheck(t, p); await A.toMethods(t, p); await p.locator('[data-a="nav"][data-v="run"]').click({ force: true }); await t.idle(p, 3000); t.ok('T-0458', 'Run does nothing before any run', await st(p, 'S.screen') === 'methods', await st(p, 'S.screen'));
    await act(p, 'nav', 'question'); await A.type(p, '#aim', 'Typed and left by the sidebar'); await act(p, 'nav', 'data'); await act(p, 'nav', 'question'); t.ok('T-0458', 'text typed on a screen is still there after leaving it', await A.val(p, '#aim') === 'Typed and left by the sidebar', await A.val(p, '#aim'));
    await act(p, 'nav', 'data'); await A.pick(p, [], 'outB'); await act(p, 'nav', 'check'); await A.checked(t, p); t.ok('T-0458', 'leaving Data with a changed selection builds the pairs again', JSON.stringify(await st(p, 'S.pairs.map((x) => x.ex + ">" + x.out)')) === JSON.stringify(['expA>outA', 'expA>outB']), await st(p, 'S.pairs.map((x) => x.ex + ">" + x.out)'));
    await act(p, 'nav', 'data'); await A.pick(p, 'expA'); await act(p, 'nav', 'check'); t.ok('T-0458', 'with a selection that cannot be used it stays on Data', await st(p, 'S.screen') === 'data', await st(p, 'S.screen')); t.ok('T-0458', 'and says why', await A.sees(p, 'Choose at least one exposure and one outcome.'), await A.notice(p));
    await A.pick(p, 'expA', 'outB'); await A.toCheck(t, p); await A.toMethods(t, p); await A.setMethods(p, ['ivw_mre', 'egger']); await A.runAll(t, p);
    for (const k of STEP) { await act(p, 'nav', k); t.ok('T-0458', 'after a run the step opens: ' + k, await st(p, 'S.screen') === k && await cur(p, k) === 1, await st(p, 'S.screen')); }
    await act(p, 'nav', 'studies'); t.ok('T-0458', 'All studies opens Studies', await st(p, 'S.screen') === 'studies', await st(p, 'S.screen')); t.ok('T-0458', 'with the study in the list', await A.has(p, 'open', 'Walk'));
  });
  await t.part('T-0475', async () => {
    await A.study(t, p, { name: 'Finished', ex: 'expA', out: 'outA', methods: ['ivw_mre', 'egger'] }); await A.home(t, p); t.ok('T-0475', 'Home offers the results of the complete study', await A.has(p, 'open_results', 'Finished')); await act(p, 'open_results', 'Finished'); await t.until(() => st(p, 'S.study && S.screen === "results"'), 60000, 'the Results step');
    t.ok('T-0475', 'the Results step of that study', await st(p, 'S.study.name') === 'Finished'); await t.idle(p, 8000); t.ok('T-0475', 'with its table of estimates', await A.sees(p, 'MR-Egger') && await st(p, 'Object.keys(S.payloads).length') === 1);
  });
  await t.part('T-0473', async () => {
    await A.newStudy(t, p, 'Open before', 'basic', 'An aim'); await A.home(t, p); await act(p, 'new'); t.ok('T-0473', 'Home: the Question step', await st(p, 'S.screen') === 'question'); t.ok('T-0473', 'the fields are empty, also after a study was open', await A.val(p, '#nm') === '' && await A.val(p, '#aim') === '', await A.val(p, '#nm'));
    t.ok('T-0473', 'only step 1 is open', (await Promise.all(STEP.map((k) => A.off(p, 'nav', k)))).join() === 'false,true,true,true,true,true,true');
    await act(p, 'nav', 'studies'); await act(p, 'pj_new'); await A.type(p, '#pj_name', 'Group one'); await act(p, 'pj_save'); await t.until(() => A.has(p, 'sp', 'Group one'), 20000, 'the project'); await act(p, 'sp', 'Group one');
    t.ok('T-0473', 'the button names the project', /New study in Group one/.test(await A.loc(p, 'new').first().innerText()), await A.loc(p, 'new').first().innerText()); await act(p, 'new'); await A.type(p, '#nm', 'Inside'); await act(p, 'q_next'); await t.until(() => st(p, 'S.study && S.screen === "data"'), 60000, 'the study in the project');
    t.ok('T-0473', 'the new study belongs to the project', A.isStudy(A.path.join(a.studies, 'Group one', 'Inside')), A.studyDirs(a.studies)); await A.pick(p, 'expB', 'outB');
    await act(p, 'nav', 'studies'); await act(p, 'sp', ''); await act(p, 'new'); t.ok('T-0473', 'while a study is open: empty fields', await A.val(p, '#nm') === '' && await st(p, 'S.ex.length + S.out.length') === 0); await A.type(p, '#nm', 'Outside'); await act(p, 'q_next'); await t.until(() => st(p, 'S.study && S.study.name === "Outside" && S.screen === "data"'), 60000, 'the study outside the project');
    t.ok('T-0473', 'without a project it is beside the projects', A.isStudy(A.path.join(a.studies, 'Outside')), A.studyDirs(a.studies)); t.ok('T-0473', 'nothing is chosen in it', await p.locator('[data-a^="pick_"][aria-pressed="true"]').count() === 0);
  });
  await t.part('T-0474', async () => {
    await A.home(t, p); await act(p, 'nav', 'studies'); await act(p, 'pj_new'); await A.type(p, '#pj_name', 'Group two'); await act(p, 'pj_save'); await t.until(() => A.has(p, 'sp', 'Group two'), 20000, 'the project'); await act(p, 'sp', 'Group two'); await act(p, 'new'); await A.type(p, '#nm', 'Within'); await act(p, 'q_next'); await t.until(() => st(p, 'S.study && S.screen === "data"'), 60000, 'the study in the project'); await A.pick(p, 'expB', 'outB'); await act(p, 'nav', 'studies'); await act(p, 'sp', '');
    await A.newStudy(t, p, 'Left at Methods'); await A.pick(p, 'expC', 'outC'); await A.toCheck(t, p); await A.toMethods(t, p); await act(p, 'nav', 'studies');
    await p.evaluate(() => { const f = Shiny.setInputValue; window.__asked = []; Shiny.setInputValue = function (n, v) { if (v && v.t === 'study_open') window.__asked.push(v.name); return f.apply(this, arguments); }; });   // only writes down what the page asks
    await A.twice(p, 'open', 'Left at Methods'); await t.until(() => st(p, 'S.study && S.study.name === "Left at Methods" && S.screen !== "studies"'), 60000, 'the study'); await t.idle(p, 8000);
    t.ok('T-0474', 'two presses in Studies open it once', await p.evaluate(() => window.__asked.length) === 1, await p.evaluate(() => window.__asked)); t.ok('T-0474', 'at the step where it was left', await st(p, 'S.screen') === 'methods', await st(p, 'S.screen')); t.ok('T-0474', 'with its datasets', await st(p, 'S.ex.join() + S.out.join()') === 'expCoutC');
    await act(p, 'nav', 'studies'); await act(p, 'nav', 'home'); await p.evaluate(() => { window.__asked = []; }); await A.twice(p, 'open', 'Group two/Within'); await t.until(() => st(p, 'S.study && S.study.name === "Group two/Within" && S.screen !== "home"'), 60000, 'the study in the project'); await t.idle(p, 8000);
    t.ok('T-0474', 'two presses on Home open it once', await p.evaluate(() => window.__asked.length) === 1, await p.evaluate(() => window.__asked)); t.ok('T-0474', 'at the Data step, where it was left', await st(p, 'S.screen') === 'data', await st(p, 'S.screen')); t.ok('T-0474', 'its selection is still there', await st(p, 'S.ex.join() + S.out.join()') === 'expBoutB', await st(p, 'S.ex.join() + S.out.join()'));
  });
  await t.part('T-0476', async () => {
    await A.home(t, p); await A.twice(p, 'sample_study'); await t.until(() => st(p, 'S.study && S.study.name.indexOf("Sample study") === 0'), 120000, 'the sample study'); await t.sleep(8000); await t.idle(p, 8000);
    const one = A.studyDirs(a.studies).filter((x) => x.indexOf('Sample study') === 0); t.ok('T-0476', 'two presses make one study', one.length === 1, one); t.ok('T-0476', 'with its name', one[0] === SAMPLE, one); t.ok('T-0476', 'its two datasets are in the library', A.libDirs(a).join() === 'Sample Alzheimer disease,Sample insomnia', A.libDirs(a));
    await act(p, 'nav', 'studies'); await act(p, 'nav', 'home'); const before = one.length; await act(p, 'sample_study'); await t.until(() => A.studyDirs(a.studies).filter((x) => x.indexOf('Sample study') === 0).length === before + 1, 120000, 'the next sample study');
    t.ok('T-0476', 'the next one gets the number 2', A.studyDirs(a.studies).filter((x) => x.indexOf('Sample study') === 0).sort().join('|') === SAMPLE + '|' + SAMPLE + ' 2', A.studyDirs(a.studies)); t.ok('T-0476', 'the library still has each dataset once', A.libDirs(a).length === 2, A.libDirs(a));
  });
  await t.stop(a);
  // the first-start screens, each time on empty folders, in a low window so that a step can be scrolled
  await t.part(['T-0469', 'T-0470'], async () => {
    a = await A.begin(t, { first: true, win: { width: 1100, height: 420 } }); p = a.page; const top = () => p.evaluate(() => window.scrollY), down = () => p.evaluate(() => window.scrollTo(0, 9999)); let n = 0;
    const H = { 1: 'Welcome to MR Studio', 2: 'Choose how MR Studio looks', 3: 'Getting your workspace ready', 4: 'You are ready' }, see = async (k) => { t.ok('T-0469', 'press ' + n + ': step ' + k + ' is shown', (await p.locator('h1:visible').first().innerText()).trim() === H[k], await p.locator('h1:visible').first().innerText()); if (n) t.ok('T-0469', 'press ' + n + ': from its top', await top() === 0, await top()); n++; };
    await see(1); for (const k of [2, 3, 4, 3, 2, 3]) { await down(); await act(p, 'setup_go', String(k)); await see(k); }
    await act(p, 'setup_go', '4'); t.ok('T-0470', 'the last step offers Go to Home', /Go to Home/.test(await A.loc(p, 'setup_done').first().innerText())); await act(p, 'setup_done'); t.ok('T-0470', 'Home opens', await st(p, 'S.screen') === 'home', await st(p, 'S.screen'));
    await t.until(() => A.settings(a).setup_done === true, 15000, 'the saved setting'); a = await A.again(t, a); p = a.page; t.ok('T-0470', 'after a new start Home opens', await st(p, 'S.screen') === 'home', await st(p, 'S.screen')); t.ok('T-0470', 'the first-start screens do not come back', !(await A.has(p, 'setup_go')) && !(await A.sees(p, 'Welcome to MR Studio'))); await t.stop(a);
  });
  await t.part('T-0471', async () => {
    a = await A.begin(t, { first: true }); p = a.page; for (const k of ['2', '3', '4']) await act(p, 'setup_go', k); await act(p, 'setup_sample'); await t.until(() => st(p, 'S.study && S.screen === "data"'), 120000, 'the sample study'); await t.idle(p, 8000);
    t.ok('T-0471', 'the sample study opens', await st(p, 'S.study.name') === SAMPLE, await st(p, 'S.study.name')); t.ok('T-0471', 'its exposure and outcome are chosen', await st(p, 'S.ex.join() + "|" + S.out.join()') === 'lib:Sample insomnia|lib:Sample Alzheimer disease', await st(p, 'S.ex.join() + "|" + S.out.join()'));
    const want = ['ivw_mre', 'egger', 'presso', 'radial', 'radegger', 'cook', 'studres', 'wmode_nome', 'wm', 'mode'], ms = await st(p, 'S.methods'); t.ok('T-0471', 'its methods are chosen', want.every((m) => ms.indexOf(m) >= 0) && ms.filter((m) => m !== 'steiger' && m !== 'loo').length === want.length, ms); t.ok('T-0471', 'with the direction test and leave-one-out', await st(p, 'S.steiger && S.loo'));
    await t.until(() => A.settings(a).setup_done === true, 15000, 'the saved setting'); t.ok('T-0471', 'the first start is done', A.settings(a).setup_done === true); await t.stop(a);
  });
  await t.part('T-0472', async () => {
    a = await A.begin(t, { first: true }); p = a.page; for (const k of ['2', '3', '4']) await act(p, 'setup_go', k); await act(p, 'setup_new'); await t.until(() => st(p, 'S.screen === "question"'), 20000, 'the Question step'); await t.idle(p, 3000);
    t.ok('T-0472', 'the Question step of a new study', await p.locator('#nm').isVisible() && await st(p, 'S.study === null')); t.ok('T-0472', 'with an empty name', await A.val(p, '#nm') === ''); await t.until(() => A.settings(a).setup_done === true, 15000, 'the saved setting'); t.ok('T-0472', 'the first start is done', A.settings(a).setup_done === true); await t.stop(a);
  });
});
