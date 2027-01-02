'use strict';
// t_p8_f_8.js: Phase 8, F12, F29, F49, F50: the download of a complete GWAS (stand-in and a slow server on this computer), the import of a GWAS-VCF, the import of a
// large table, clumping and the correlation of two exposures are ended in the middle.
const O = require('./p8_standin.js'), P = require('./p8_base.js'), W = require('./gw_base.js'), { serve } = require('./serve_base.js'), { fs, path, st, act, tap } = P, G = O.steps(P);
const HALT = 'Stopped when MR Studio or the computer was closed. Resume continues where it stopped.';
P.B.run('t_p8_f_8', { 'T-0984': 8, 'T-2256': 8, 'T-2276': 8, 'T-2277': 7 }, async (t) => {
  const s = await serve(); let a = await P.begin(t, { before: (d) => { P.panel(d.ld, W.top); } }), p = a.page; const again = async () => { O.answer('ok'); s.again(); a = await P.again(t, a); p = a.page; }, part = P.guard(t, () => a, () => again());
  const V = W.vcf(path.join(a.act.files, 'gwas.vcf.gz'), 'x'), file = (k) => path.join(P.libDir(a), '.downloads', k, 'status.json'), job = (k) => P.json(file(k)), jobs = () => st(p, '(S.fgjobs || []).map((j) => ({ key: j.key, state: j.state, name: j.name }))'); s.files['gwas.vcf.gz'] = V.file; O.link(s.url('gwas.vcf.gz'));
  const big = W.rows().reduce((z, r) => z + r.bx, 0), whole = (n, sum) => { const x = W.sumOf(a, n); return x.rows === V.rows && Math.abs(x.sum - sum) < 1e-3 ? 'whole' : x.rows + ' of ' + V.rows + ' rows, sum ' + x.sum + ', expected ' + sum; }; let before = null;
  await part(['T-0984', 'T-2256', 'T-2276', 'T-2277'], async () => { const q = await P.addPair(t, p, a, { tag: 'Plain', n: 16, seed: 51, prefix: 7000000 }); await P.study(t, p, { name: 'Finished before', ex: q.ex, out: q.out }); before = P.snap(a.studies); });
  const fine = async (id) => { P.kept(t, id, 'no finished table changed', before, a.studies); await P.openStudy(t, p, 'Finished before'); t.ok(id, 'the study opens with its result', (await P.results(p)) === 1, await P.results(p)); };
  const over = (k, ms) => t.until(() => ['done', 'error', 'cancelled'].indexOf(job(k).state) >= 0 && job(k), ms || 400000, 'the end of ' + k);
  // the download of sim-exp-1 or sim-out-1 up to the moment when a part has arrived; gives {pid, size}
  const load = async (k) => {
    O.answer('ok'); await G.sign(t, p); await G.catalogue(t, p); await G.search(t, p, k === 'sim-exp-1' ? 'Stand-in exposure' : 'Stand-in outcome'); s.ms = 500; await act(p, 'fg_open', k); await t.until(() => st(p, '!!(S.fg && S.fg.plan) || !!(S.fg && S.fg.msg)'), 90000, 'the size of the file'); const name = await p.locator('#fg_name').inputValue(); await tap(p, 'fg_go');
    const f = path.join(path.dirname(file(k)), 'gwas.vcf.gz.part'), size = () => (fs.existsSync(f) ? fs.statSync(f).size : 0); await t.until(() => size() > 0 && job(k).pid, 120000, 'the first part of the file'); return { pid: job(k).pid, size, name };
  };
  await part('T-2276', async () => {
    const d = await load('sim-exp-1'), on = P.alive(d.pid) && job('sim-exp-1').state === 'running'; await P.end(t, a, d.pid); const n = d.size(); t.ok('T-2276', 'its process was working when it was ended, a part had arrived', on && n > 0 && n < fs.statSync(V.file).size, n); await t.go(p, 'library');
    t.ok('T-2276', 'the page says: ' + HALT, await P.shows(t, p, HALT, 60000), await P.say(p)); t.ok('T-2276', 'Resume can be pressed', await P.usable(p, 'fg_resume', 'sim-exp-1')); t.ok('T-2276', 'there is no dataset and no half one', P.libDirs(a).indexOf(d.name) < 0 && !W.halves(a).length, W.halves(a).join());
    const c = s.log.length; s.ms = 0; await tap(p, 'fg_resume', 'sim-exp-1'); await over('sim-exp-1'); t.ok('T-2276', 'Resume goes on where it was', s.log.slice(c).some((x) => x.method === 'GET' && x.start === n), s.log.slice(c).map((x) => x.method + ' ' + x.start).join()); t.ok('T-2276', 'the dataset is whole', whole(d.name, V.sum) === 'whole', whole(d.name, V.sum)); await fine('T-2276');
  });
  // the import of a GWAS-VCF; the process is ended while it reads
  const vcf = async (name) => { await P.home(t, p); await t.go(p, 'library'); await act(p, 'imp_new'); await P.chooseFile(t, p, 'imp_choose', undefined, V.file); await t.until(() => st(p, '!!S.vcf'), 60000, 'the window of the VCF'); await P.type(p, '#vcf_name', name); await tap(p, 'vcf_go'); await t.until(() => job('vcf_' + name.replace(/[^A-Za-z0-9._-]/g, '_')).pid, 90000, 'the process of the import'); return 'vcf_' + name.replace(/[^A-Za-z0-9._-]/g, '_'); };
  await part('T-2277', async () => {
    const k = await vcf('VCF one'), pid = job(k).pid; await t.sleep(700); const on = P.alive(pid) && job(k).state === 'running'; await P.end(t, a, pid); t.ok('T-2277', 'its process was working when it was ended', on, JSON.stringify(job(k)).slice(0, 200));
    t.ok('T-2277', 'the page says that it stopped', await P.shows(t, p, 'Stopped when MR Studio or the computer was closed.', 60000), await P.say(p)); const says = await P.sees(p, HALT); t.ok('T-2277', 'the way to go on that the page names is there', says ? await P.usable(p, 'fg_resume', k) : await P.sees(p, /again/), says ? 'it names Resume, and Resume is ' + ((await P.has(p, 'fg_resume', k)) ? 'there' : 'not there') : await P.say(p));
    t.ok('T-2277', 'there is no dataset with fewer rows', P.libDirs(a).indexOf('VCF one') < 0 && !W.halves(a).length, W.halves(a).join()); await vcf('VCF one'); await over(k); t.ok('T-2277', 'imported again it is whole', whole('VCF one', V.sum) === 'whole', whole('VCF one', V.sum)); await fine('T-2277');
  });
  // F12: the engine and the process are ended
  await part('T-0984', async () => {
    const d = await load('sim-out-1'); await P.killEngine(t, a); if (P.alive(d.pid)) await P.end(t, a, d.pid); const n = d.size(); await again(); await G.sign(t, p); await t.go(p, 'library'); t.ok('T-0984', 'complete GWAS: after the new start the page says: ' + HALT, await P.shows(t, p, HALT, 60000), await P.say(p));
    t.ok('T-0984', 'complete GWAS: no half dataset', P.libDirs(a).indexOf(d.name) < 0 && !W.halves(a).length, W.halves(a).join()); s.ms = 0; const c = s.log.length; await tap(p, 'fg_resume', 'sim-out-1'); await over('sim-out-1'); t.ok('T-0984', 'complete GWAS: Resume goes on and gives the whole dataset', s.log.slice(c).some((x) => x.start === n) && whole(d.name, V.sum) === 'whole', whole(d.name, V.sum) + '; ' + s.log.slice(c).map((x) => x.start).join());
  });
  await part('T-0984', async () => { const k = await vcf('VCF two'); await t.sleep(700); const pid = job(k).pid; await P.killEngine(t, a); if (P.alive(pid)) await P.end(t, a, pid); await again(); await t.go(p, 'library'); t.ok('T-0984', 'VCF: after the new start no half dataset, and the page says that it stopped', P.libDirs(a).indexOf('VCF two') < 0 && !W.halves(a).length && await P.shows(t, p, 'Stopped when MR Studio or the computer was closed.', 60000), W.halves(a).join() + ' | ' + await P.say(p)); });
  await part('T-0984', async () => {
    const name = 'Table one', f = P.write(path.join(a.act.files, 't1.csv'), W.rows(), 'x'); await P.impStart(t, p, f); await P.impFacts(t, p, P.facts('either', name, { scope: 'genomewide', ancestry: 'EUR' })); await act(p, 'imp_next'); await t.until(() => st(p, 'S.imp.step === 4 && !!S.imp.report'), 400000, 'the report');
    const c = await P.cutAt(t, a, P.libDir(a), /Table one/, () => tap(p, 'imp_save'), { pid: a.proc.pid }); a.proc.exitCode = 137; await again(); t.ok('T-0984', 'large table, ended while it was saved (' + c.hit + '): no half dataset is offered', !!c.hit && (await st(p, '(S.lib || []).map((x) => x.trait)')).indexOf(name) < 0, (await st(p, '(S.lib || []).map((x) => x.trait)')).join());
    await W.big(t, p, a, name, 'x'); t.ok('T-0984', 'large table: imported again it is whole', whole(name, big) === 'whole', whole(name, big));
  });
  await part('T-0984', async () => {
    if (P.libDirs(a).indexOf('Table one') < 0) await W.big(t, p, a, 'Table one', 'x'); await P.importFile(t, p, P.write(path.join(a.act.files, 'c_y.csv'), W.top, 'y'), P.facts('outcome', 'Clump outcome')); await P.newStudy(t, p, 'Clumped'); await P.pick(p, 'lib:Table one', 'lib:Clump outcome'); const d = P.dirOf(a, 'Clumped'), c = await P.caught(t, a, d, 'facts', () => tap(p, 'd_next'), 3500); await P.killEngine(t, a); if (P.alive(c.pid)) await P.end(t, a, c.pid); await again();
    await P.openStudy(t, p, 'Clumped'); await t.go(p, 'check'); await P.checked(t, p, 600000); t.ok('T-0984', 'clumping: the Check step is whole when it is opened again', c.running && (await st(p, '(S.facts || []).length')) === 1 && !(await st(p, '(S.factErr || []).join(" ")')), await st(p, '(S.factErr || []).join(" ")'));
    await P.toMethods(t, p); await P.setMethods(p, ['ivw_mre']); await P.runAll(t, p); await P.right(t, p, 'T-0984', 'clumping: the result is the one of the 24 strong variants', W.top);
  });
  await part('T-2256', async () => {
    for (const [n, side] of [['Joint one', 'x'], ['Joint two', 'y']]) await W.big(t, p, a, n, side); if (P.libDirs(a).indexOf('Clump outcome') < 0) await P.importFile(t, p, P.write(path.join(a.act.files, 'c_y.csv'), W.top, 'y'), P.facts('outcome', 'Clump outcome'));
    const key = 'lib:Joint one & lib:Joint two', ov = () => st(p, '(S.mvov || {})[a] || {}', key); await P.newStudy(t, p, 'Joint', 'multi'); await P.pick(p, ['lib:Joint one', 'lib:Joint two'], 'lib:Clump outcome'); await P.toCheck(t, p, 600000); await t.idle(p, 8000); await act(p, 'mvo_open');
    await P.killed(t, p, a, 'T-2256', { action: 'mv_corr', dir: P.dirOf(a, 'Joint'), root: a.studies, name: 'Joint', press: async () => { if ((await ov()).answer !== 'some') await tap(p, 'mvo_ans', key + '|some'); else await tap(p, 'mvo_calc', key); }, back: async () => { if (!(await P.has(p, 'mvo_calc', key))) await act(p, 'mvo_open'); return P.usable(p, 'mvo_calc', key); },
      extra: async () => { const r = (await ov()).r; t.ok('T-2256', 'the field stays empty, no value 0', r === undefined || r === null || r === '', r); }, last: async () => { await t.until(async () => (await ov()).r != null, 30000).catch(() => null); const r = (await ov()).r; t.ok('T-2256', 'the second start gives a correlation', r !== undefined && r !== null && r !== '' && isFinite(Number(r)) && Math.abs(Number(r)) < 0.1, r); } });
  });
  s.close();
});
