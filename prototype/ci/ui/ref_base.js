'use strict';
// ref_base.js: must be required before p8_base.js (it loads p8_standin.js). Small invented reference files that take the place of the large public ones: the archive of the LD panel, the list of variants
// and the LD scores. Only the address, the size and the checksum are changed, in the copy of the engine; everything else is the code of the app. Used by t_p8_f_9.js, t_p8_a_1.js, t_p8_c_2.js.
const O = require('./p8_standin.js'), P = require('./p8_base.js'), W = require('./gw_base.js'), { serve } = require('./serve_base.js'), crypto = require('crypto'), zlib = require('zlib'), { fs, path, os, cp } = P;
const sum = (f, k) => crypto.createHash(k).update(fs.readFileSync(f)).digest('hex');
// 10 variants on each chromosome for the LD scores, and the 24 strong ones of gw_base.js
const PAN = W.top.concat(P.gwas({ n: 220, seed: 77, prefix: 8000000 }).map((r) => Object.assign(r, { pos: r.pos + 500000 }))).sort((x, y) => x.chr - y.chr || x.pos - y.pos);
async function refs() {
  const d = fs.mkdtempSync(path.join(os.tmpdir(), 'ref_')), one = (n) => path.join(d, n), pan = one('panel'); fs.mkdirSync(pan); P.panel(pan, PAN); fs.writeFileSync(path.join(pan, 'padding.bin'), crypto.randomBytes(12 * 1048576)); cp.execFileSync('tar', ['-czf', one('panel.tgz'), '-C', pan, 'padding.bin', 'EUR.bed', 'EUR.bim', 'EUR.fam']);
  const ld = one('eur_w_ld_chr'); fs.mkdirSync(ld); for (let c = 1; c <= 22; c++) { const R = PAN.filter((r) => r.chr === c); fs.writeFileSync(path.join(ld, c + '.l2.ldscore.gz'), zlib.gzipSync('CHR\tSNP\tBP\tCM\tMAF\tL2\n' + R.map((r) => [c, r.snp, r.pos, r.pos / 1e6, Math.min(r.eaf, 1 - r.eaf), 1].join('\t')).join('\n') + '\n')); fs.writeFileSync(path.join(ld, c + '.l2.M_5_50'), R.length + '\n'); }
  fs.writeFileSync(path.join(ld, 'padding.bin'), crypto.randomBytes(4 * 1048576)); cp.execFileSync('tar', ['-czf', one('ld.tar.gz'), '-C', d].concat(['eur_w_ld_chr/padding.bin'], Array.from({ length: 22 }, (x, i) => ['eur_w_ld_chr/' + (i + 1) + '.l2.ldscore.gz', 'eur_w_ld_chr/' + (i + 1) + '.l2.M_5_50']).flat()));
  fs.writeFileSync(one('hm3.gz'), zlib.gzipSync('SNP\tA1\tA2\n' + PAN.map((r) => [r.snp, r.ea, r.oa].join('\t')).join('\n') + '\n')); const s = await serve(); Object.assign(s.files, { '1kg.v3.tgz': one('panel.tgz'), '8182036/files/eur_w_ld_chr.tar.gz/content': one('ld.tar.gz'), '7773502/files/w_hm3.snplist.gz/content': one('hm3.gz') });
  const size = (n) => fs.statSync(one(n)).size; O.patch('ld_core.R', [['http://fileserve.mrcieu.ac.uk/ld/1kg.v3.tgz', s.url('1kg.v3.tgz')], ['bytes = 1567805147', 'bytes = ' + size('panel.tgz')], ['06125160770fc65adf0296fe9a461011a910338bd106b4e319add13e81ab3670', sum(one('panel.tgz'), 'sha256')]]);
  O.patch('ldsc_core.R', [['https://zenodo.org/api/records/8182036', s.url('8182036')], ['bytes = 33357890', 'bytes = ' + size('ld.tar.gz')], ['e2f16343c4cfaa76caa7d0c03d26b489', sum(one('ld.tar.gz'), 'md5')], ['https://zenodo.org/api/records/7773502', s.url('7773502')], ['bytes = 5221397', 'bytes = ' + size('hm3.gz')], ['153ecc2bcfa740afafe656e6a384d769', sum(one('hm3.gz'), 'md5')]]);
  return { s, pan, size, same: (dir) => ['EUR.bed', 'EUR.bim', 'EUR.fam'].every((f) => fs.existsSync(path.join(dir, f)) && P.sha(path.join(dir, f)) === P.sha(path.join(pan, f))) };
}
module.exports = { O, P, W, refs };
