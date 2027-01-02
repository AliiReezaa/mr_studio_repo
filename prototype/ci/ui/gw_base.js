'use strict';
// gw_base.js: two invented complete GWAS of 205,024 variants (24 strong ones, the others without any effect), as text, as GWAS-VCF and as a pair in a study; used by t_p8_f_8.js, t_p8_f_9.js,
// t_p8_a_1.js and t_p8_c_2.js (it holds no test). Importing one takes a minute or two.
const P = require('./p8_base.js'), zlib = require('zlib'), { fs, path, st, act } = P, N = 205000, AL = [['A', 'G'], ['C', 'T'], ['G', 'A'], ['T', 'C'], ['A', 'C'], ['G', 'T']];
const top = P.gwas({ n: 24, seed: 41 }); let all = null;
function rows() { if (all) return all; const u = P.rng(909), nor = () => Math.sqrt(-2 * Math.log(1 - u())) * Math.cos(2 * Math.PI * u()); all = top.map((r) => Object.assign({}, r));
  for (let i = 0; i < N; i++) { const f = Math.round((0.05 + 0.9 * u()) * 1e4) / 1e4, s = 1 / Math.sqrt(2 * f * (1 - f) * 200000), z1 = nor(), z2 = nor(), al = AL[i % 6]; all.push({ snp: 'rs' + (20000000 + i), chr: 1 + Math.floor(i / 9400), pos: 1000000 + 7000 * (i % 9400), ea: al[0], oa: al[1], eaf: f, bx: z1 * s, sx: s, px: P.pOf(z1, 1), by: z2 * s, sy: s, py: P.pOf(z2, 1), nx: 200000, ny: 200000 }); } return all; }
// the same as GWAS-VCF (gzip); the effects are rounded to 6 digits; gives {file, rows, sum: the sum of the effects}
function vcf(file, side) { let sum = 0; const L = ['##fileformat=VCFv4.2', '##contig=<ID=1,length=249250621,assembly=HG19/GRCh37>', '##SAMPLE=<ID=sim,TotalVariants=' + rows().length + ',StudyType=Continuous>', '#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tsim'];
  for (const r of rows()) { const b = Number((side === 'x' ? r.bx : r.by).toFixed(6)), s = Number((side === 'x' ? r.sx : r.sy).toFixed(6)), lp = -Math.log10(Math.max(P.pOf(b, s), 1e-300)); sum += b; L.push([r.chr, r.pos, r.snp, r.oa, r.ea, '.', 'PASS', '.', 'ES:SE:LP:AF:SS:ID', [b.toFixed(6), s.toFixed(6), lp.toFixed(4), r.eaf, 200000, r.snp].join(':')].join('\t')); }
  fs.writeFileSync(file, zlib.gzipSync(L.join('\n') + '\n')); return { file, rows: rows().length, sum }; }
async function big(t, p, a, name, side, chips) {       // a complete GWAS imported as text
  await P.impStart(t, p, P.write(path.join(a.act.files, name + '.csv'), rows(), side)); await P.impFacts(t, p, P.facts('either', name, Object.assign({ scope: 'genomewide', ancestry: 'EUR' }, chips || {}))); await act(p, 'imp_next'); await t.until(() => st(p, 'S.imp.step === 4 && !!S.imp.report'), 400000, 'the report on the large file');
  if (!(await st(p, 'S.imp.report.ok'))) throw new Error('the large file was refused: ' + await st(p, 'S.imp.report.errors.join(" ")')); await act(p, 'imp_save'); await t.until(() => st(p, '!!S.imp.saved'), 400000, 'the saved large dataset'); await act(p, 'imp_done'); await t.until(() => st(p, 'S.screen === "library"'), 20000, 'the Data library'); return 'lib:' + name;
}
async function full(t, p, a, name) {                    // a finished study whose pair has two complete GWAS; ends on its Results step
  for (const [n, side] of [['Full one', 'x'], ['Full two', 'y']]) if (P.libDirs(a).indexOf(n) < 0) await big(t, p, a, n, side);
  if (P.studyDirs(a.studies).indexOf(name) < 0) await P.study(t, p, { name, ex: 'lib:Full one', out: 'lib:Full two', ms: 900000 }); else { await P.openStudy(t, p, name); await t.go(p, 'results'); await t.idle(p, 8000); }
}
// how many rows a dataset has and the sum of its effects, read by R and not by the app
function sumOf(a, name) { const f = path.join(P.libDir(a), name, 'standardised.parquet'); if (!fs.existsSync(f)) return { rows: 0, sum: NaN }; const x = P.rcode('d <- nanoparquet::read_parquet(' + JSON.stringify(f) + '); cat(nrow(d), sprintf("%.8f", sum(d$beta)))').trim().split(/\s+/); return { rows: Number(x[0]), sum: Number(x[1]) }; }
// datasets that the Data library holds or is still writing: half ones would be a folder without a readable recipe
const halves = (a) => { const d = P.libDir(a); return !fs.existsSync(d) ? [] : fs.readdirSync(d).filter((x) => x[0] !== '.' && fs.statSync(path.join(d, x)).isDirectory() && !Object.keys(P.json(path.join(d, x, 'recipe.json'))).length); };
// the R process whose command line names this script or folder; only processes of this test (the line must name its folder)
const pidBy = (a, text) => { const k = path.basename(a.act.dir), l = P.cp.spawnSync('ps', ['-ww', '-A', '-o', 'pid=,command='], { encoding: 'utf8', maxBuffer: 5e7 }).stdout.split('\n').filter((x) => x.indexOf(k) >= 0 && x.indexOf(text) >= 0 && x.indexOf('--file=') >= 0); return l.length ? parseInt(l[l.length - 1], 10) : 0; };
module.exports = { top, rows, vcf, big, full, sumOf, halves, pidBy };
