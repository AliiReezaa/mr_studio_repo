'use strict';
// CHANGED (T-0576 to T-0578): the first exposure is European, because the joint clumping needs a population for it; the second stays mixed
// t_actions_12.js: the correlation between two exposure studies that share participants, calculated from their complete GWAS, and the choice of an LD panel for a sample of mixed ancestry.
// Two invented complete GWAS of 205,000 variants are imported, so the steps are slow: the time limits are long.
const A = require('./act_base.js'), B = A.B, { act, st, fs, path } = A;
B.run('actions_12', { 'T-0576': 7, 'T-0577': 3, 'T-0578': 4 }, async (t) => {
  // without any effect the z-scores of the two studies correlate by RHO, as with shared participants; 24 strong variants are the instruments of both
  const top = A.gwas({ n: 24, seed: 41 }), RHO = 0.3, N = 205000, u = A.rng(909), nor = () => Math.sqrt(-2 * Math.log(1 - u())) * Math.cos(2 * Math.PI * u()), AL = [['A', 'G'], ['C', 'T'], ['G', 'A'], ['T', 'C'], ['A', 'C'], ['G', 'T']], G = top.map((r) => Object.assign({}, r)), Z = [];
  for (let i = 0; i < N; i++) { const f = 0.05 + 0.9 * u(), s = 1 / Math.sqrt(2 * f * (1 - f) * 200000), z1 = nor(), z2 = RHO * z1 + Math.sqrt(1 - RHO * RHO) * nor(), al = AL[i % 6]; Z.push([z1, z2]); G.push({ snp: 'rs' + (20000000 + i), chr: 1 + Math.floor(i / 9400), pos: 1000000 + 7000 * (i % 9400), ea: al[0], oa: al[1], eaf: Math.round(f * 1e4) / 1e4, bx: z1 * s, sx: s, px: A.pOf(z1, 1), by: z2 * s, sy: s, py: A.pOf(z2, 1), nx: 200000, ny: 200000 }); }
  // the expected value, worked out here: the correlation of the z-scores among the variants with P > 0.5 in both, and then the correlation of the whole normal distribution that gives it
  const c = 0.6744897501960817, kept = Z.filter((z) => Math.abs(z[0]) < c && Math.abs(z[1]) < c), cor = (L) => { let n = L.length, a = 0, b = 0, aa = 0, bb = 0, ab = 0; for (const [x, y] of L) { a += x; b += y; aa += x * x; bb += y * y; ab += x * y; } return (ab - a * b / n) / Math.sqrt((aa - a * a / n) * (bb - b * b / n)); };
  const cut = (r) => { const m = 200, h = 2 * c / m; let w = 0, xx = 0, xy = 0; for (let i = 0; i < m; i++) for (let j = 0; j < m; j++) { const x = -c + (i + 0.5) * h, y = -c + (j + 0.5) * h, d = Math.exp(-(x * x - 2 * r * x * y + y * y) / (2 * (1 - r * r))); w += d; xx += d * x * x; xy += d * x * y; } return xy / xx; };
  const r0 = cor(kept); let lo = -0.9, hi = 0.9; for (let i = 0; i < 40; i++) { const m = (lo + hi) / 2; if (cut(m) < r0) lo = m; else hi = m; } const want = (lo + hi) / 2;
  let a = await A.begin(t, { before: (d) => { A.panel(d.ld, top); } }), p = a.page; const F = (n) => path.join(a.act.files, n + '.csv'), one = 'lib:Full one', two = 'lib:Full two', key = one + ' & ' + two;
  const big = async (n, side, anc) => { await A.impStart(t, p, A.write(F(n), G, side)); const f = A.facts('either', n, { scope: 'genomewide', ancestry: anc }); await A.impFacts(t, p, f); await act(p, 'imp_next'); await t.until(() => st(p, 'S.imp.step === 4 && !!S.imp.report'), 400000, 'the report on the large file'); if (!(await st(p, 'S.imp.report.ok'))) throw new Error('the large file was refused: ' + await st(p, 'S.imp.report.errors.join(" ")')); await act(p, 'imp_save'); await t.until(() => st(p, '!!S.imp.saved'), 400000, 'the saved large dataset'); await act(p, 'imp_done'); await t.until(() => st(p, 'S.screen === "library"'), 20000, 'the Data library'); };
  await big('Full one', 'x', 'EUR'); await big('Full two', 'y', 'Mixed'); await A.importFile(t, p, A.write(F('y'), top, 'y'), A.facts('outcome', 'Outcome Y'));
  const ov = () => st(p, '(S.mvov || {})[a] || {}', key), win = () => p.locator('[role="dialog"][aria-label="Overlap between the exposure studies"]'), ready = () => t.until(() => st(p, '!S.mvoBusy'), 600000, 'the end of the calculation').then(() => t.idle(p, 8000));
  // starting point: the study with both on the Check step, its window open and the answer "some" given; a value is calculated by itself the first time
  const start = async () => {
    if (A.studyDirs(a.studies).indexOf('Joint') < 0) { await A.newStudy(t, p, 'Joint', 'multi'); await A.pick(p, [one, two], 'lib:Outcome Y'); await A.toCheck(t, p, 600000); } else { await A.openStudy(t, p, 'Joint'); await t.go(p, 'check'); await A.checked(t, p, 600000); }
    await t.idle(p, 8000); await act(p, 'mvo_open'); if ((await ov()).answer !== 'some') await act(p, 'mvo_ans', key + '|some'); await t.until(async () => (await ov()).r != null, 600000, 'the correlation'); await ready();
  };
  const calc = async () => { const was = (await ov()).computed_at; await t.sleep(1200); await act(p, 'mvo_calc', key); await t.until(async () => (await ov()).computed_at !== was, 600000, 'the new result'); await ready(); return ov(); };
  await t.part('T-0576', async () => {
    await start(); const o = await ov(), x = (await win().innerText()).replace(/\s+/g, ' ');
    t.ok('T-0576', 'the value agrees with the one worked out in this test', Math.abs(Number(o.r) - want) <= 0.005, { r: o.r, want }); t.ok('T-0576', 'the number of variants used is the number with P above 0.5 in both', Number(o.nullz_n) === kept.length, { n: o.nullz_n, want: kept.length });
    t.ok('T-0576', 'its standard error is of the size that theory gives for this number (0.02 to 0.04)', Number(o.nullz_se) > 0.02 && Number(o.nullz_se) < 0.04, o.nullz_se); t.ok('T-0576', 'the window shows the value with its source', x.indexOf('Correlation used: r = ' + Number(o.r).toFixed(3) + ' (correlation of null-variant z-scores (P > 0.5 in both)).') >= 0, x.slice(0, 900));
    t.ok('T-0576', 'and says what LD score regression misses', /LD score regression could not run: .{20,}The null-variant value is used\./.test(x), x.slice(0, 1200)); t.ok('T-0576', 'by name: the study of mixed ancestry has no LD reference', x.indexOf('"Full two" is labelled') >= 0 && x.indexOf('there is no LD reference for') >= 0, o.ldsc_why);
    a = await A.again(t, a); p = a.page; await A.openStudy(t, p, 'Joint'); t.ok('T-0576', 'the value is kept with the study', A.walk(path.join(a.studies, 'Joint'), /\.json$/).some((f) => fs.readFileSync(f, 'utf8').indexOf('null-variant z-scores') >= 0 && fs.readFileSync(f, 'utf8').indexOf(String(o.r)) >= 0), o.r);
  });
  const box = () => win().locator('input[data-a="mvo_acc"]').first(), on = (x) => A.attr(p, 'mvo_pop', key + '|' + x, 'aria-pressed');
  await t.part(['T-0577', 'T-0578'], async () => {
    await start(); if (!(await box().isChecked())) await box().click(); await t.idle(p, 3000); t.ok('T-0578', 'the tick is shown', await box().isChecked()); await box().click(); await t.idle(p, 3000); t.ok('T-0578', 'and goes again', !(await box().isChecked()));
    const o = await calc(); t.ok('T-0578', 'without the tick LD score regression is not calculated, and the reason is given', /tick "I accept this and take responsibility for it"/.test(o.ldsc_why || '') && o.ldsc_r == null, o.ldsc_why);
    await box().click(); await t.idle(p, 3000); await act(p, 'mvo_pop', key + '|AFR'); t.ok('T-0577', 'the chosen panel is marked', await on('AFR') === 'true'); t.ok('T-0577', 'and no other', (await Promise.all(['EUR', 'EAS', 'AMR', 'SAS'].map(on))).every((x) => x === 'false')); t.ok('T-0577', 'the acceptance is asked again', !(await box().isChecked()));
    // with the tick the calculation is no longer refused for the acceptance; the LD scores of this panel are not on this computer, which is the next thing it names
    await box().click(); await t.idle(p, 3000); const k = await calc(); t.ok('T-0578', 'with the tick it goes on to the chosen panel', !/take responsibility/.test(k.ldsc_why || '') && (k.ldsc_why || '').indexOf('LD scores for AFR have not been computed yet.') === 0, k.ldsc_why);
  });
});
