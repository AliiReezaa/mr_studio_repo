'use strict'; const B = require('./ui_base.js');
B.run('smoke', { start: 3, sample: 2, clean: 1 }, async (t) => {
  const a = await t.start(), p = await t.open(a); t.ok('start', 'a first start opens the setup', await t.state(p, 'S.screen') === 'setup', await t.state(p, 'S.screen')); await t.shot(p, 'home');
  t.ok('start', 'the page says MR Studio', /MR Studio/.test(await t.text(p))); t.ok('start', 'the studies folder is the temporary one', require('fs').existsSync(a.studies));
  console.log('BUTTONS ' + JSON.stringify(await p.evaluate(() => [...document.querySelectorAll('button,[role=button]')].map((b) => (b.getAttribute('aria-label') || b.innerText).trim().slice(0, 50)))));
  for (const s of ['studies', 'library', 'settings', 'setup']) { await t.go(p, s); console.log('SCREEN ' + s + ' -> ' + await t.state(p, 'S.screen')); await t.shot(p, s); }
  await t.go(p, 'home'); await p.getByRole('button', { name: /sample study/i }).first().click(); await t.until(() => t.state(p, '!!S.study'), 90000, 'the sample study'); await t.idle(p);
  t.ok('sample', 'the sample study is open', await t.state(p, '!!S.study')); for (const s of ['question', 'data', 'check', 'methods', 'run', 'results', 'export']) { await t.go(p, s); console.log('SCREEN ' + s + ' -> ' + await t.state(p, 'S.screen')); await t.shot(p, 'sample_' + s); }
  t.ok('sample', 'it has a pair', await t.state(p, '(S.pairs||[]).length') > 0, await t.state(p, 'JSON.stringify(Object.keys(S)).slice(0,1500)')); t.ok('clean', 'no error in the page', p._errors.length === 0, p._errors.join(' || '));
});
