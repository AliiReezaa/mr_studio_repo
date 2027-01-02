'use strict';
// MR Studio, typed boxes 1: names, searches, projects, filters, folders and paths; empty states of the general screens; simple double clicks.
const B = require('./ui_base.js'), H = require('./help_boxes.js'), { fs, path } = H;
const LONG = 'The study name is longer than the box allows and goes on and on';          // 64 characters
B.run('boxes_1', {
  'T-0742': 8, 'T-0743': 7, 'T-0744': 6, 'T-0745': 10, 'T-0747': 5, 'T-0752': 3, 'T-0769': 14, 'T-0770': 8, 'T-0776': 9, 'T-0777': 8, 'T-0783': 8,
  'T-0896': 4, 'T-0897': 9, 'T-0898': 2, 'T-0899': 4, 'T-0900': 4, 'T-0901': 2, 'T-0903': 4, 'T-2104': 4, 'T-2109': 4, 'T-2110': 4, 'T-2111': 7, 'T-2112': 5
}, async (t) => {
  // CHANGED (T-0896, T-0900): an app started with empty settings shows its four first pages, which have no side bar; they are left with their buttons
  let a = await t.start(), p = await t.open(a); if (await t.state(p, 'S.screen') === 'setup') { for (const n of ['2', '3', '4']) await H.click(t, p, 'setup_go', n); await H.click(t, p, 'setup_done'); } const part = H.guard(t, () => a, (n) => { a = n; p = n.page; });
  // the starting point of each part. Normally the part before has left it; when that part broke, the same studies and projects are made in new, empty folders
  const DEF = { 'Aim study': ['basic', 'expA', 'outA'], 'Blue whale': ['basic', 'expB', 'outB'], 'Zebra joint': ['multi', ['expA', 'expB'], 'outA'] }, projs = () => fs.readdirSync(a.studies).filter((x) => fs.existsSync(path.join(a.studies, x, '.mrstudio_project'))).sort();
  const stage = async (studies, projects) => {
    // CHANGED (the new start after a broken part): an app started with empty settings shows its four first pages, which have no side bar; they are left with their buttons
    if (H.studyDirs(a.studies).sort().join() === studies.slice().sort().join() && projs().join() === projects.slice().sort().join()) return; await t.stop(a); a = await t.start(); p = await t.open(a); if (await t.state(p, 'S.screen') === 'setup') { for (const n of ['2', '3', '4']) await H.click(t, p, 'setup_go', n); await H.click(t, p, 'setup_done'); }
    for (const x of studies) { const n = x.split('/').pop(), d = DEF[n]; await H.newStudy(t, p, n, d[0]); await H.pick(t, p, d[1], d[2]); await H.toCheck(t, p); }
    for (const x of projects) { await H.click(t, p, 'nav', 'studies'); if (await H.act(p, 'sp', '').count()) await H.click(t, p, 'sp', ''); await H.click(t, p, 'pj_new'); await H.type(p, '#pj_name', x); await H.click(t, p, 'pj_save'); await t.until(() => projs().indexOf(x) >= 0, 20000, 'the project ' + x); await t.idle(p); }
    for (const x of studies) if (x.indexOf('/') > 0) { const k = x.split('/'); await H.click(t, p, 'sp', ''); await H.act(p, 'pick', 'studies|' + k[1]).check(); await t.idle(p); await p.locator('#mv_to').selectOption(k[0]); await t.idle(p); await H.click(t, p, 'mv_go'); await t.until(() => fs.existsSync(path.join(a.studies, k[0], k[1])), 30000, 'the study in its project'); await t.until(() => t.state(p, 'S.studies.some((s) => s.name === a)', x), 20000, 'the list'); await t.idle(p); }
  };
  // CHANGED (T-0898, T-0903, T-0743, T-0744, T-0769, T-0899): Data is greyed in the side bar as long as the study has no pairs (studio.js 211, 4764); from Question the step is reached with Continue
  const aim = async (chosen) => { if (H.studyDirs(a.studies).indexOf('Aim study') < 0) await H.newStudy(t, p, 'Aim study'); await H.openStudy(t, p, 'Aim study'); if (await t.state(p, 'S.screen') === 'question') { await H.click(t, p, 'q_next'); await t.until(() => t.state(p, 'S.screen === "data"'), 30000, 'the Data step'); } else if (await t.state(p, 'S.screen') !== 'data') await H.act(p, 'nav', 'data').first().click(); await t.idle(p); if (chosen && !(await t.state(p, 'S.ex.length'))) await H.pick(t, p, 'expA', 'outA'); }, ALL3 = Object.keys(DEF);
  // ---- empty states before anything is made
  await part('T-0896', async () => {
    const s = await H.body(p); t.ok('T-0896', 'Home names the empty list and the folder', s.indexOf('No studies yet. MR Studio saves your studies in a folder it made for you: ' + a.studies) >= 0, s.slice(0, 600));
    t.ok('T-0896', 'it says where to change the folder', s.indexOf('You can change it in Settings.') >= 0);
    t.ok('T-0896', 'a button starts a study', await H.act(p, 'new').first().isVisible()); t.ok('T-0896', 'a button opens the sample study', await H.act(p, 'sample_study').first().isVisible());
  });
  await part('T-0900', async () => {
    await H.click(t, p, 'nav', 'library'); const s = await H.body(p); t.ok('T-0900', 'nothing imported: the sentence', s.indexOf('Nothing imported yet. Files you import are checked, saved with a recipe of how they were read, and listed here.') >= 0, s.slice(0, 600));
    t.ok('T-0900', 'a button for the next step is there', await H.act(p, 'imp_new').first().isVisible());
  });
  await part('T-0901', async () => {
    await H.click(t, p, 'nav', 'library');
    t.ok('T-0901', 'no template: the sentence', await H.sees(p, 'No templates yet. After an import you can save the column mapping as a template for files with the same layout.'));
    t.ok('T-0901', 'no template is listed', await H.act(p, 'tmpl_delete').count() === 0);
  });
  // ---- Question: name and aim
  await part('T-0742', async () => {
    await H.click(t, p, 'nav', 'home'); await H.click(t, p, 'new'); await H.type(p, '#nm', LONG); t.ok('T-0742', 'the name box stops at 60 characters', await H.val(p, '#nm') === LONG.slice(0, 60), await H.val(p, '#nm'));
    await H.type(p, '#nm', 'Aim study'); await H.type(p, '#aim', 'First aim, with a comma.'); await H.click(t, p, 'kind', 'multi'); await H.click(t, p, 'kind', 'basic');   // two redraws
    t.ok('T-0742', 'the name is kept over a redraw', await H.val(p, '#nm') === 'Aim study'); t.ok('T-0742', 'the aim is kept over a redraw', await H.val(p, '#aim') === 'First aim, with a comma.', await H.val(p, '#aim'));
    await H.click(t, p, 'q_next'); await t.until(() => t.state(p, 'S.screen === "data" && !!S.study'), 60000, 'Data');
    t.ok('T-0742', 'the study has the typed name', await t.state(p, 'S.study.name') === 'Aim study'); await H.click(t, p, 'nav', 'question'); t.ok('T-0742', 'the aim is there after going on and back', await H.val(p, '#aim') === 'First aim, with a comma.');
    await H.type(p, '#aim', 'Second aim'); await H.click(t, p, 'nav', 'data'); await H.click(t, p, 'nav', 'question'); t.ok('T-0742', 'a changed aim is kept when the step is left by the side bar', await H.val(p, '#aim') === 'Second aim', await H.val(p, '#aim'));
    await H.type(p, '#aim', 'Third aim'); await H.click(t, p, 'nav', 'studies'); await H.openStudy(t, p, 'Aim study'); await H.click(t, p, 'nav', 'question');
    t.ok('T-0742', 'a changed aim is kept when the study is left by the side bar', await H.val(p, '#aim') === 'Third aim', await H.val(p, '#aim')); t.ok('T-0742', 'the name of a study that exists is fixed', await p.locator('#nm').isDisabled());
  });
  await part('T-0898', async () => {
    await aim(); await H.click(t, p, 'nav', 'studies'); t.ok('T-0898', 'a study without a design says so', await H.sees(p, 'No exposures or outcomes chosen yet'), (await H.body(p)).slice(0, 800)); t.ok('T-0898', 'and has its button Open', await H.act(p, 'open', 'Aim study').first().isVisible());
  });
  // ---- Data: nothing chosen, search
  const NONE = 'Nothing is chosen yet. Once you pick exposures and outcomes, this shows what will be checked for them.';
  await part('T-0903', async () => {
    await aim(); t.ok('T-0903', 'nothing chosen: the sentence', await H.sees(p, NONE)); t.ok('T-0903', 'Continue to check is off', await H.act(p, 'd_next').first().isDisabled());
    await H.pick(t, p, 'expA', 'outA'); t.ok('T-0903', 'the sentence is gone after a choice', !(await H.sees(p, NONE))); t.ok('T-0903', 'Continue to check is on', await H.act(p, 'd_next').first().isEnabled());
  });
  await part('T-0743', async () => {
    await aim(true); await H.clear(p, '#q'); await p.keyboard.type('Simulated exposure B', { delay: 0 }); await t.idle(p); const f = await H.focus(p);
    t.ok('T-0743', 'no letter is lost with quick typing', await H.val(p, '#q') === 'Simulated exposure B', await H.val(p, '#q')); t.ok('T-0743', 'focus and cursor stay', f.id === 'q' && f.at === 20, JSON.stringify(f));
    t.ok('T-0743', 'only the matching exposure is listed', await H.act(p, 'pick_ex').count() === 1 && await H.act(p, 'pick_ex', 'expB').count() === 1, await H.act(p, 'pick_ex').count());
    await H.type(p, '#q', 'Crème brûlée é'); await t.idle(p); t.ok('T-0743', 'accents stay as typed', await H.val(p, '#q') === 'Crème brûlée é', await H.val(p, '#q'));
    t.ok('T-0743', 'no match is said with the typed text, for both lists', (await H.body(p)).split('No trait matches "Crème brûlée é".').length === 3); t.ok('T-0743', 'ticked traits stay ticked during the search', await t.state(p, 'S.ex.join() + "/" + S.out.join()') === 'expA/outA');
    await H.clear(p, '#q'); await t.idle(p); t.ok('T-0743', 'they are shown as ticked afterwards', await H.act(p, 'pick_ex', 'expA').first().getAttribute('aria-pressed') === 'true' && await H.act(p, 'pick_out', 'outA').first().getAttribute('aria-pressed') === 'true');
  });
  // ---- Studies: three studies of two kinds, search, filters, sort
  const shown = () => p.evaluate(() => [...document.querySelectorAll('[data-drag]')].map((x) => x.getAttribute('data-drag')));
  // CHANGED (T-0770, T-0783): "Move to" is only a choice; the move starts with the button Move beside it
  const moveTo = async (v) => { await p.locator('#mv_to').selectOption(v); await t.idle(p); await H.click(t, p, 'mv_go'); };
  const sel = async (id, v) => { await p.locator('#' + id).selectOption(v); await t.idle(p); };
  await part(['T-0744', 'T-0769', 'T-0899'], async () => {
    await aim(true); await H.toCheck(t, p); await H.newStudy(t, p, 'Blue whale', 'basic'); await H.pick(t, p, 'expB', 'outB'); await H.toCheck(t, p);
    await H.newStudy(t, p, 'Zebra joint', 'multi'); await H.pick(t, p, ['expA', 'expB'], 'outA'); await H.toCheck(t, p); await H.click(t, p, 'nav', 'studies');
    await t.until(() => t.state(p, 'S.studies.length === 3 && S.studies.every((s) => ((s.facts || {}).exposures || []).length > 0)'), 30000, 'the facts of the three studies');
    await t.part('T-0744', async () => {
      await H.clear(p, '#sq'); await p.keyboard.type('blue outcome', { delay: 0 }); await t.idle(p); const f = await H.focus(p); t.ok('T-0744', 'no letter is lost', await H.val(p, '#sq') === 'blue outcome', await H.val(p, '#sq')); t.ok('T-0744', 'the focus stays', f.id === 'sq' && f.at === 12, JSON.stringify(f));
      t.ok('T-0744', 'both words match one study (name and outcome)', (await shown()).join() === 'Blue whale', (await shown()).join()); await H.type(p, '#sq', 'blue zebra'); await t.idle(p); t.ok('T-0744', 'two words that are in different studies match none', (await shown()).length === 0, (await shown()).join());
      t.ok('T-0744', 'that is said', await H.sees(p, 'No study matches')); await H.click(t, p, 'sq_clear'); t.ok('T-0744', 'the cross empties the search and shows all', await H.val(p, '#sq') === '' && (await shown()).length === 3);
    });
    await t.part('T-0769', async () => {
      const is = async (what, want) => { const s = await shown(); t.ok('T-0769', what, s.slice().sort().join() === want.slice().sort().join(), s.join()); };
      await sel('f_sk', 'multi'); await is('kind: multivariable', ['Zebra joint']); await sel('f_sk', 'basic'); await is('kind: two-sample', ['Aim study', 'Blue whale']); await sel('f_sk', 'all');
      await sel('f_sx', 'Simulated exposure B'); await is('exposure B', ['Blue whale', 'Zebra joint']); await sel('f_sx', '');
      await sel('f_so', 'Simulated outcome A'); await is('outcome A', ['Aim study', 'Zebra joint']); await sel('f_so', '');
      await sel('f_sd', '7'); await is('made in the last 7 days', ['Aim study', 'Blue whale', 'Zebra joint']); await sel('f_sd', 'older'); await is('made over a year ago', []); await sel('f_sd', 'any');
      const order = async (v, want, what) => { await sel('f_ss', v); const s = await shown(); t.ok('T-0769', what, s.join() === want.join(), s.join()); };
      await order('name', ['Aim study', 'Blue whale', 'Zebra joint'], 'sorted by name'); await order('oldest', ['Aim study', 'Blue whale', 'Zebra joint'], 'oldest first'); await order('created', ['Zebra joint', 'Blue whale', 'Aim study'], 'newest first');
      await sel('f_sk', 'basic'); await sel('f_sx', 'Simulated exposure B'); await sel('f_so', 'Simulated outcome B'); await sel('f_sd', '30'); await is('all four together', ['Blue whale']); t.ok('T-0769', 'the count says 1 study', await H.sees(p, '1 study shown'));
      await H.click(t, p, 'sf_clear'); await is('Clear shows all', ['Aim study', 'Blue whale', 'Zebra joint']);
      const v = {}; for (const k of ['f_sk', 'f_sx', 'f_so', 'f_sd']) v[k] = await H.val(p, '#' + k); t.ok('T-0769', 'Clear puts the four lists back', JSON.stringify(v) === JSON.stringify({ f_sk: 'all', f_sx: '', f_so: '', f_sd: 'any' }), JSON.stringify(v)); t.ok('T-0769', 'and the link Clear is gone', await H.act(p, 'sf_clear').count() === 0);
    });
    await t.part('T-0899', async () => {
      await sel('f_sk', 'multi'); await sel('f_so', 'Simulated outcome B'); t.ok('T-0899', 'filters without a match say so', await H.sees(p, 'No study matches')); t.ok('T-0899', 'and what to do next', await H.sees(p, 'Try fewer words or clear the filters.'));
      t.ok('T-0899', 'the button for it is there', await H.act(p, 'sf_clear').first().isVisible()); await H.click(t, p, 'sf_clear'); t.ok('T-0899', 'it brings the three studies back', (await shown()).length === 3);
    });
  });
  // ---- projects
  await part('T-0747', async () => {
    await stage(ALL3, []);
    await H.click(t, p, 'nav', 'studies'); await H.click(t, p, 'pj_new'); await p.keyboard.type('P'.repeat(61)); t.ok('T-0747', 'the project name stops at 60 characters', (await H.val(p, '#pj_name')) === 'P'.repeat(60), (await H.val(p, '#pj_name')).length);
    await H.type(p, '#pj_name', 'Thesis'); await p.keyboard.press('Enter'); await t.until(() => t.state(p, 'S.projects.length > 0'), 20000, 'the project'); await t.idle(p);
    t.ok('T-0747', 'one project in the list', await t.state(p, 'S.projects.join("|")') === 'Thesis', await t.state(p, 'S.projects.join("|")')); t.ok('T-0747', 'one folder on the disk', fs.readdirSync(a.studies).filter((x) => fs.existsSync(path.join(a.studies, x, '.mrstudio_project'))).join() === 'Thesis');
    t.ok('T-0747', 'the window is closed', await p.locator('#pj_name').count() === 0); t.ok('T-0747', 'no message', await H.notice(t, p) === '' && !(await H.sees(p, 'already exists')), await H.notice(t, p));
  });
  await part('T-2110', async () => {
    await stage(ALL3, ['Thesis']); await H.click(t, p, 'nav', 'studies'); await H.click(t, p, 'sp', ''); await H.click(t, p, 'pj_new'); await H.type(p, '#pj_name', 'Second project'); await H.twice(p, 'pj_save'); await t.until(() => t.state(p, 'S.projects.length > 1'), 20000, 'the second project'); await t.sleep(1500); await t.idle(p);
    t.ok('T-2110', 'the project is in the list once', await t.state(p, 'S.projects.join("|")') === 'Second project|Thesis', await t.state(p, 'S.projects.join("|")')); t.ok('T-2110', 'there are two project folders', fs.readdirSync(a.studies).filter((x) => fs.existsSync(path.join(a.studies, x, '.mrstudio_project'))).length === 2);
    t.ok('T-2110', 'no message', await H.notice(t, p) === '' && !(await H.sees(p, 'already exists')), await H.notice(t, p)); t.ok('T-2110', 'the window is closed', await p.locator('#pj_name').count() === 0);
  });
  await part('T-0770', async () => {
    await stage(ALL3, ['Thesis', 'Second project']); await H.click(t, p, 'nav', 'studies'); await H.click(t, p, 'sp', ''); await H.act(p, 'pick', 'studies|Blue whale').check(); await t.idle(p); await moveTo('Thesis'); await t.until(() => fs.existsSync(path.join(a.studies, 'Thesis', 'Blue whale')), 30000, 'the move to Thesis');
    t.ok('T-0770', 'moved into the project on the disk', H.studyDirs(a.studies).join() === 'Aim study,Thesis/Blue whale,Zebra joint', H.studyDirs(a.studies).join()); await t.until(() => t.state(p, 'S.studies.some((s) => s.name === "Thesis/Blue whale")'), 20000, 'the new name in the list'); t.ok('T-0770', 'the list shows its project', true);
    await t.idle(p); await H.act(p, 'pick', 'studies|Thesis/Blue whale').check(); await t.idle(p); await moveTo('~'); await t.until(() => fs.existsSync(path.join(a.studies, 'Blue whale')), 30000, 'the move back'); t.ok('T-0770', 'No project: back in the studies folder', H.studyDirs(a.studies).join() === 'Aim study,Blue whale,Zebra joint', H.studyDirs(a.studies).join());
    await t.until(() => t.state(p, 'S.studies.some((s) => s.name === "Blue whale")'), 20000, 'the list'); await t.idle(p); await H.act(p, 'pick', 'studies|Blue whale').check(); await H.act(p, 'pick', 'studies|Zebra joint').check(); await t.idle(p); await moveTo('+');
    t.ok('T-0770', 'New project… opens the window', await p.locator('#pj_name').isVisible()); t.ok('T-0770', 'it says that the two studies go with it', await H.sees(p, 'The 2 selected studies will be moved into it.')); t.ok('T-0770', 'nothing has moved yet', H.studyDirs(a.studies).join() === 'Aim study,Blue whale,Zebra joint');
    await H.type(p, '#pj_name', 'Third'); await H.click(t, p, 'pj_save'); await t.until(() => fs.existsSync(path.join(a.studies, 'Third', 'Zebra joint')) && fs.existsSync(path.join(a.studies, 'Third', 'Blue whale')), 30000, 'the new project with two studies');
    t.ok('T-0770', 'both are in the new project', H.studyDirs(a.studies).join() === 'Aim study,Third/Blue whale,Third/Zebra joint', H.studyDirs(a.studies).join()); await t.idle(p); t.ok('T-0770', 'the list has three studies, each once', await t.state(p, 'S.studies.map((s) => s.name).sort().join()') === 'Aim study,Third/Blue whale,Third/Zebra joint', await t.state(p, 'S.studies.map((s) => s.name).join()'));
  });
  // ---- dragging with the mouse of a real browser
  await part('T-0783', async () => {
    await stage(['Aim study', 'Third/Blue whale', 'Third/Zebra joint'], ['Thesis', 'Second project', 'Third']); await H.click(t, p, 'nav', 'studies'); await H.click(t, p, 'sp', ''); const row = (n) => p.locator('[data-drag="' + n + '"]'), zone = (n) => p.locator('[data-drop="' + n + '"]'), now = () => H.studyDirs(a.studies).join();
    await row('Aim study').dragTo(zone('Thesis'), { sourcePosition: { x: 70, y: 12 } }); await t.until(() => fs.existsSync(path.join(a.studies, 'Thesis', 'Aim study')), 30000, 'the dragged study'); t.ok('T-0783', 'one study dragged onto a project is moved', now() === 'Thesis/Aim study,Third/Blue whale,Third/Zebra joint', now());
    await t.until(() => t.state(p, 'S.studies.some((s) => s.name === "Thesis/Aim study")'), 20000, 'the list'); await t.idle(p); for (const n of ['Third/Blue whale', 'Third/Zebra joint']) await H.act(p, 'pick', 'studies|' + n).check(); await t.idle(p);
    await row('Third/Blue whale').dragTo(zone('Thesis'), { sourcePosition: { x: 70, y: 12 } }); await t.until(() => H.studyDirs(path.join(a.studies, 'Thesis')).length === 3, 30000, 'the three studies'); t.ok('T-0783', 'several ticked studies go together', now() === 'Thesis/Aim study,Thesis/Blue whale,Thesis/Zebra joint', now());
    await t.until(() => t.state(p, 'S.studies.every((s) => s.name.indexOf("Thesis/") === 0)'), 20000, 'the list'); await t.idle(p);
    const before = now(); await row('Thesis/Blue whale').dragTo(p.locator('h1').first(), { sourcePosition: { x: 70, y: 12 } }); await t.sleep(2500); t.ok('T-0783', 'dropped outside a project: nothing moves', now() === before, now()); t.ok('T-0783', 'and no message comes', await H.notice(t, p) === '' && !(await t.state(p, '!!S.dialog')));
    const box = await row('Thesis/Blue whale').boundingBox(), zb = await zone('Third').boundingBox(); await p.mouse.move(box.x + 70, box.y + 12); await p.mouse.down(); await p.mouse.move(box.x + 90, box.y + 30, { steps: 5 }); await p.mouse.move(zb.x + 60, zb.y + 12, { steps: 12 });
    // CHANGED (T-0783): the pointer moves on a little over the project, as a hand does, and the mark is waited for; what the page knows is written when it does not come
    for (let i = 0; i < 20 && await p.locator('.drop-on').count() !== 1; i++) { await p.mouse.move(zb.x + 60 + i % 2 * 4, zb.y + 12 + i % 2 * 3); await t.sleep(150); } t.ok('T-0783', 'the project under the mouse is marked during the drag', await p.locator('.drop-on').count() === 1, await p.locator('.drop-on').count() + ' / ' + await p.evaluate(([x, y]) => JSON.stringify([window.__MRS.S.drag, (document.elementFromPoint(x, y) || {}).outerHTML]).slice(0, 250), [zb.x + 60, zb.y + 12])); await p.keyboard.press('Escape'); await p.mouse.up(); await t.sleep(2500);
    t.ok('T-0783', 'Escape during the drag: nothing moves', now() === before, now()); t.ok('T-0783', 'the mark is gone', await p.locator('.drop-on').count() === 0); t.ok('T-0783', 'no drag is left over', await t.state(p, 'S.drag == null'));
  });
  await part('T-0752', async () => {
    await H.click(t, p, 'nav', 'home'); const v = '/no folder here/a package (2).zip'; await H.type(p, '#verify_path', v); t.ok('T-0752', 'the path is shown as typed', await H.val(p, '#verify_path') === v); await H.click(t, p, 'nav', 'studies'); await H.click(t, p, 'nav', 'home');
    t.ok('T-0752', 'it is kept after another screen', await H.val(p, '#verify_path') === v, await H.val(p, '#verify_path')); await H.click(t, p, 'nav', 'settings'); await H.click(t, p, 'nav', 'library'); await H.click(t, p, 'nav', 'home'); t.ok('T-0752', 'and after two others', await H.val(p, '#verify_path') === v);
  });
  // ---- paths of the reference panel
  await part('T-0777', async () => {
    await H.click(t, p, 'nav', 'settings'); const d = path.join(a.dir, 'panel files'); fs.mkdirSync(d); const tgz = path.join(d, '1kg.v3.tgz'), txt = path.join(d, 'EUR.txt'); fs.writeFileSync(tgz, '12345'); fs.writeFileSync(txt, 'x');
    await p.locator('[data-a="ld_own_toggle"]').click(); await t.idle(p); const own = async (v, want, what) => { await H.type(p, '#ld_path', v); await H.click(t, p, 'ld_use_path'); await t.until(() => t.state(p, '!!(S.ldFile || {}).err'), 20000, 'an answer on the archive'); await t.idle(p); const s = await H.body(p); t.ok('T-0777', what, s.indexOf(want) >= 0, await t.state(p, 'S.ldFile.err')); };
    await own('', 'Paste the path of the downloaded 1kg.v3.tgz file first.', 'archive, empty: what to do'); await own('   ' + path.join(d, 'not there.tgz') + '   ', 'No file was found at that path.', 'archive that is not there');
    await own('   ' + tgz + '  ', 'The file has 5 bytes, but the panel archive has', 'archive with spaces in front and behind: the file itself is read'); await own('"' + tgz + '"', 'The file has 5 bytes, but the panel archive has', 'archive in quotes: the same');
    await p.locator('[data-a="ld_unp_toggle"]').click(); await t.idle(p); const unp = async (v, want, what) => { await H.type(p, '#ld_unp_path', v); await H.click(t, p, 'ld_copy_path'); await t.until(() => t.state(p, '!!(S.ldUnp || {}).err'), 20000, 'an answer on the files'); await t.idle(p); const s = await H.body(p); t.ok('T-0777', what, s.indexOf(want) >= 0, await t.state(p, 'S.ldUnp.err')); };
    await unp('', 'Paste the path of the .bed file (or its folder) first.', 'files, empty: what to do'); await unp('  ' + path.join(d, 'nowhere') + ' ', 'No file or folder was found at that path.', 'files that are not there');
    await unp('  ' + txt + '   ', 'Give the .bed file of the panel (it needs its .bim and .fam next to it).', 'files with spaces in front and behind: the file is found'); await unp("'" + d + "'", 'This folder has no .bed file named after a 1000 Genomes ancestry (for example EUR.bed).', 'a folder in quotes is found');
  });
  // ---- Data library search: the two datasets of the sample study and one own file
  await part(['T-2109', 'T-0745', 'T-0900'], async () => {
    await H.click(t, p, 'nav', 'home'); const n0 = H.studyDirs(a.studies).length; await H.twice(p, 'sample_study'); await t.until(() => t.state(p, '!!S.study && /sample/i.test(S.study.name)'), 90000, 'the sample study'); await t.sleep(4000); await t.idle(p);
    await t.part('T-2109', async () => { const d = H.studyDirs(a.studies); t.ok('T-2109', 'one new study folder', d.length === n0 + 1, d.join()); t.ok('T-2109', 'one new study in the list', await t.state(p, 'S.studies.filter((s) => /sample/i.test(s.name)).length') === 1, await t.state(p, 'S.studies.map((s) => s.name).join()'));
      t.ok('T-2109', 'its two datasets are there once', H.libDirs(a.studies).length === 2, H.libDirs(a.studies).join()); t.ok('T-2109', 'no message', await H.notice(t, p) === '', await H.notice(t, p)); });
    const v = H.base(12), f = H.write(path.join(a.dir, 'quokka_table.csv'), H.gwas(v, { b: (i) => 0.06 + 0.004 * i, se: () => 0.006 })); await H.importFile(t, p, f, H.EXPO('Invented stature'));
    const ids = await t.state(p, 'S.lib.map((r) => r.trait)'), cards = async () => { const s = []; for (const x of ids) if (await H.act(p, 'pick', 'library|' + x).count()) s.push(x); return s; }, smp = ids.filter((x) => x !== 'Invented stature');
    await t.part('T-0745', async () => {
      const look = async (w, want, what) => { await H.clear(p, '#lq'); await p.keyboard.type(w, { delay: 0 }); await t.idle(p); const c = await cards(); t.ok('T-0745', what, c.slice().sort().join('|') === want.slice().sort().join('|'), c.join('|')); };
      t.ok('T-0745', 'three datasets to search', ids.length === 3, ids.join('|')); await look('stature', ['Invented stature'], 'by trait'); const f1 = await H.focus(p); t.ok('T-0745', 'the focus stays', f1.id === 'lq' && f1.at === 7, JSON.stringify(f1)); await look('quokka', ['Invented stature'], 'by file name');
      await look('ukb-b-3957', await t.state(p, 'S.lib.filter((r) => r.source && r.source.id === "ukb-b-3957").map((r) => r.trait)'), 'by OpenGWAS ID'); t.ok('T-0745', 'that ID belongs to one dataset', (await cards()).length === 1); const y = String(new Date().getFullYear()), want = await t.state(p, 'S.lib.filter((r) => String(r.saved_at || "").indexOf(a) >= 0).map((r) => r.trait)', y);
      t.ok('T-0745', 'the own file was saved this year', want.indexOf('Invented stature') >= 0, want.join('|')); await H.clear(p, '#lq'); await p.keyboard.type(y); await t.idle(p); t.ok('T-0745', 'by year: the datasets saved in it are shown', want.every((x) => ids.indexOf(x) >= 0) && (await cards()).indexOf('Invented stature') >= 0, (await cards()).join('|'));
      await look('stature ukb-b-3957', [], 'two words that are in different datasets match none'); t.ok('T-0745', 'that is said', await H.sees(p, 'No dataset matches. Try fewer words or another filter.'));
    });
    await t.part('T-0900', async () => { await H.type(p, '#lq', 'zzzz'); await t.idle(p); t.ok('T-0900', 'nothing found: the sentence and what to do', await H.sees(p, 'No dataset matches. Try fewer words or another filter.')); await H.clear(p, '#lq'); await t.idle(p); t.ok('T-0900', 'an empty search shows all again', (await cards()).length === ids.length && smp.length === 2); });
  });
  await part('T-2104', async () => {
    await H.click(t, p, 'nav', 'home'); const n0 = H.studyDirs(a.studies).length; await H.click(t, p, 'new'); await H.type(p, '#nm', 'Twice pressed'); await H.twice(p, 'q_next'); await t.until(() => t.state(p, 'S.screen === "data" && !!S.study'), 60000, 'Data'); await t.sleep(3000); await t.idle(p);
    const d = H.studyDirs(a.studies); t.ok('T-2104', 'one new folder', d.length === n0 + 1 && d.filter((x) => /Twice pressed/.test(x)).join() === 'Twice pressed', d.join()); t.ok('T-2104', 'one new study in the list', await t.state(p, 'S.studies.filter((s) => /Twice pressed/.test(s.name)).length') === 1);
    t.ok('T-2104', 'no message on the page', await H.notice(t, p) === '' && !(await H.sees(p, 'already exists')), await H.notice(t, p)); await H.click(t, p, 'nav', 'question'); t.ok('T-2104', 'nor on Question afterwards', !(await H.sees(p, 'already exists')));
  });
  // ---- removal: a stand-in for the trash of the desktop (gio) writes down each call, so "once" can be counted; on a Mac the real Trash is looked at
  await part(['T-2111', 'T-2112'], async () => {
    const bin = path.join(a.dir, 'bin'), log = path.join(a.dir, 'trash.log'), tr = path.join(a.dir, 'trashed'); fs.mkdirSync(bin); fs.mkdirSync(tr); fs.writeFileSync(path.join(bin, 'gio'), '#!/bin/sh\necho "$1 $2" >> "' + log + '"\nmv "$2" "' + tr + '/"\n'); fs.chmodSync(path.join(bin, 'gio'), 0o755);
    // CHANGED (the second app of this part): an app started with empty settings shows its four first pages, which have no side bar; they are left with their buttons
    const b = await t.start({ env: { PATH: bin + path.delimiter + process.env.PATH } }), r = await t.open(b), nm = 'Removed ' + Date.now(); if (await t.state(r, 'S.screen') === 'setup') { for (const n of ['2', '3', '4']) await H.click(t, r, 'setup_go', n); await H.click(t, r, 'setup_done'); } await H.newStudy(t, r, nm); await H.newStudy(t, r, 'Stays'); await H.click(t, r, 'nav', 'studies');
    const remove = async (mode, dbl) => { await H.act(r, 'pick', 'studies|' + nm).check(); await t.idle(r); await H.click(t, r, 'rm_open', 'studies'); if (mode === 'trash') await H.click(t, r, 'rm_mode', 'trash'); await t.until(() => t.state(r, '!!(S.rm && S.rm.items)'), 20000, 'the sizes'); await t.idle(r); if (dbl) await H.twice(r, 'rm_go'); else await H.act(r, 'rm_go').click(); await t.until(() => t.state(r, 'S.toasts.length > 0 && S.rm == null'), 20000, 'the message'); };
    await t.part('T-2112', async () => {
      await remove('app'); const u = r.locator('[data-t="undo"]').first(), x = await u.boundingBox(); await r.mouse.dblclick(x.x + x.width / 2, x.y + x.height / 2); await t.until(() => t.state(r, 'S.studies.some((s) => s.name === a)', nm), 20000, 'the study back in the list'); await t.sleep(2000); await t.idle(r);
      t.ok('T-2112', 'the study is back, once', await t.state(r, 'S.studies.filter((s) => s.name === a).length', nm) === 1); t.ok('T-2112', 'its folder is there', H.studyDirs(b.studies).indexOf(nm) >= 0); t.ok('T-2112', 'no window "Too late to undo"', !(await t.state(r, '!!S.dialog')), await t.state(r, 'JSON.stringify(S.dialog)'));
      await t.sleep(11000); t.ok('T-2112', 'after 11 seconds it is still there', await t.state(r, 'S.studies.filter((s) => s.name === a).length', nm) === 1 && H.studyDirs(b.studies).indexOf(nm) >= 0); t.ok('T-2112', 'nothing is hidden', await t.state(r, 'S.hidN.studies') === 0, await t.state(r, 'S.hidN.studies'));
    });
    await t.part('T-2111', async () => {
      await remove('trash', true); await t.sleep(700); t.ok('T-2111', 'one message with Undo', await t.state(r, 'S.toasts.length') === 1 && await r.locator('[data-t="undo"]').count() === 1, await t.state(r, 'S.toasts.map((x) => x.text).join("|")')); t.ok('T-2111', 'it names one study', await t.state(r, 'S.toasts[0].text') === '1 study removed', await t.state(r, 'S.toasts[0].text'));
      t.ok('T-2111', 'the folder is still there while Undo is offered', H.studyDirs(b.studies).indexOf(nm) >= 0); await t.until(() => !fs.existsSync(path.join(b.studies, nm)), 40000, 'the folder gone'); await t.sleep(2500); await t.idle(r);
      t.ok('T-2111', 'no error window', !(await t.state(r, '!!S.dialog')), await t.state(r, 'JSON.stringify(S.dialog)')); t.ok('T-2111', 'the other study is untouched', H.studyDirs(b.studies).join() === 'Stays' && await t.state(r, 'S.studies.map((s) => s.name).join()') === 'Stays');
      if (process.platform === 'darwin') { const home = path.join(process.env.HOME, '.Trash'); t.ok('T-2111', 'the folder is once in the Trash', fs.readdirSync(home).filter((x) => x.indexOf(nm) === 0).length === 1); }
      else { const l = fs.readFileSync(log, 'utf8').trim().split('\n'); t.ok('T-2111', 'the trash was called once, for this folder', l.length === 1 && l[0] === 'trash ' + fs.realpathSync(b.studies) + '/' + nm && fs.readdirSync(tr).join() === nm, l.join('|')); }
      t.ok('T-2111', 'no message is left', await t.state(r, 'S.toasts.length') === 0);
    });
    await t.stop(b);
  });
  // ---- the studies folder in Settings. The folder comes from the settings file here, not from the start of the engine, as on a computer of a user
  await part('T-0776', async () => {
    const d = fs.mkdtempSync(path.join(a.dir, 'set_')), one = path.join(d, 'First folder'), two = path.join(d, 'Second folder'), cf = path.join(d, 'config'); for (const x of [one, two, cf]) fs.mkdirSync(x); fs.writeFileSync(path.join(d, 'a file.txt'), 'x');
    const S = path.join(cf, 'settings.json'), root = () => JSON.parse(fs.readFileSync(S, 'utf8')).studies_root; fs.writeFileSync(S, JSON.stringify({ studies_root: one, setup_done: true }));
    // CHANGED (T-0776, if the folder of settings is new): an app started with empty settings shows its four first pages, which have no side bar; they are left with their buttons
    const b = await t.start({ config: cf, env: { MRGUI_STUDIES_DIR: '' } }), r = await t.open(b); if (await t.state(r, 'S.screen') === 'setup') { for (const n of ['2', '3', '4']) await H.click(t, r, 'setup_go', n); await H.click(t, r, 'setup_done'); } await H.click(t, r, 'nav', 'settings'); t.ok('T-0776', 'the start: the first folder', await t.state(r, 'S.root') === one, await t.state(r, 'S.root'));
    await H.click(t, r, 'folder_edit'); await H.type(r, '#folder', two); await H.click(t, r, 'folder_cancel'); t.ok('T-0776', 'Cancel changes nothing', root() === one && await t.state(r, 'S.root') === one && await r.locator('#folder').count() === 0, root());
    await H.click(t, r, 'folder_edit'); t.ok('T-0776', 'after Cancel the box has the folder in use', await H.val(r, '#folder') === one, await H.val(r, '#folder')); await H.type(r, '#folder', two); await r.keyboard.press('Enter'); await t.sleep(1500); t.ok('T-0776', 'Enter alone does not save', root() === one && await t.state(r, 'S.root') === one, root());
    const bad = '/Users/x/Library/CloudStorage/Dropbox/Studies'; await H.type(r, '#folder', bad); await H.click(t, r, 'folder_save'); await t.until(() => t.state(r, '!!S.folderErr'), 20000, 'the reason'); t.ok('T-0776', 'a refused path: the reason is on the page', await H.sees(r, 'The studies folder was not changed.') && await H.sees(r, 'cloud service'), await t.state(r, 'S.folderErr'));
    t.ok('T-0776', 'the old folder stays', root() === one && await t.state(r, 'S.root') === one, root()); t.ok('T-0776', 'the typed path stays in the box', await H.val(r, '#folder') === bad, await H.val(r, '#folder'));
    await H.type(r, '#folder', two); await H.click(t, r, 'folder_save'); await t.until(() => t.state(r, 'S.root === a', two), 20000, 'the second folder'); t.ok('T-0776', 'Save changes the folder', root() === two && await r.locator('#folder').count() === 0, root());
    await H.newStudy(t, r, 'In the second'); t.ok('T-0776', 'a new study is made in it', H.studyDirs(two).join() === 'In the second' && H.studyDirs(one).length === 0, H.studyDirs(two).join()); await t.stop(b);
  });
  // ---- the studies folder is gone
  await part('T-0897', async () => {
    // CHANGED (T-0897): an app started with empty settings shows its four first pages, which have no side bar; they are left with their buttons
    const gone = path.join(a.dir, 'Disk that is not connected', 'MR Studio'), b = await t.start({ env: { MRGUI_STUDIES_DIR: gone } }), r = await t.open(b), bar = 'The studies folder ' + gone + ' was not found.'; if (await t.state(r, 'S.screen') === 'setup') { for (const n of ['2', '3', '4']) await H.click(t, r, 'setup_go', n); await H.click(t, r, 'setup_done'); }
    await H.click(t, r, 'nav', 'home'); t.ok('T-0897', 'Home', await H.sees(r, 'Your studies cannot be shown, because the studies folder was not found: ' + gone), (await H.body(r)).slice(0, 900)); t.ok('T-0897', 'the bar on Home, with what to do', await H.sees(r, bar) && await H.sees(r, 'if it was moved or renamed, choose it in Settings'));
    await H.click(t, r, 'nav', 'studies'); t.ok('T-0897', 'Studies', await H.sees(r, 'Your studies cannot be shown, because the studies folder was not found.')); t.ok('T-0897', 'the bar on Studies', await H.sees(r, bar));
    await H.click(t, r, 'nav', 'library'); t.ok('T-0897', 'Data library', await H.sees(r, 'Your files cannot be shown, because the studies folder, which holds the data library, was not found.')); t.ok('T-0897', 'the bar on Data library', await H.sees(r, bar));
    await H.click(t, r, 'nav', 'settings'); t.ok('T-0897', 'the bar on Settings', await H.sees(r, bar)); t.ok('T-0897', 'the button to choose the folder is there', await H.act(r, 'folder_edit').first().isVisible()); t.ok('T-0897', 'looking at the screens made no empty folder', !fs.existsSync(gone)); await t.stop(b);
  });
});
