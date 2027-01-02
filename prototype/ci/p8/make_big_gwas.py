#!/usr/bin/env python3
"""UNTESTED draft, never run.
Makes one big invented GWAS, in pieces, with 100 variants of known effect. For tests K1, K2, K4, C13 and F12.

  python3 -I make_big_gwas.py OUT --rows 1000000 --format tsv            (also tsv.gz, vcf.gz)
  python3 -I make_big_gwas.py OUT --rows 1000000 --format tsv --trait Y  (the outcome: effect of X on Y is 0.3)

Expected
  rows          exactly --rows variants in each format (1 heading line in tsv; header lines in VCF); no row may be dropped,
                because all alleles are single letters, all rsIDs differ and no value is missing.
  known 100     BIG_X_<rows>_instruments.csv and BIG_Y_<rows>_known.csv hold the 100 variants exactly as they stand in the big
                file. After the import the library must hold the same beta and se (K2). Every other variant has |z| < 5, so
                exactly 100 variants of X reach P < 5e-8.
  X and Y       made with the same --rows have the same variants and alleles. BIG_Y_<rows>_expected.json holds the IVW result of the
                100 known variants: import the X instruments file as exposure ("selected", independent = yes) against the big Y.
  The rsIDs are invented: none is in the LD panel, so clumping the big X on this computer cannot work and is not the test.

Disk   about 60 to 75 bytes a row as tsv (estimate from the format, not measured): 1 million 0.07 GB, 10 million 0.7 GB,
       30 million about 2.1 GB, which can be above the import limit of the app (2 x 1024^3 bytes, app.R 5). The run prints the size.
Memory one piece of 100,000 rows at a time: small. Time: not measured.
"""
import argparse, gzip, json, math, os, random, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

CHR = [249, 243, 198, 191, 180, 171, 159, 146, 141, 135, 135, 133, 115, 107, 102, 90, 81, 78, 59, 63, 48, 51]   # length in Mb (GRCh37, rounded)
SAFE = ["AG", "GA", "CT", "TC", "AC", "CA", "GT", "TG"]                       # not palindromic
ALL = SAFE + ["AT", "TA", "CG", "GC"]
N = {"X": 300000, "Y": 200000}
CAUSAL = 0.3
PIECE = 100000
ENDS = [sum(CHR[:k + 1]) for k in range(len(CHR))]

def position(i, rows):
    at = (i + 0.5) / rows * ENDS[-1]                                          # Mb along the genome
    for k, e in enumerate(ENDS):
        if at < e:
            return k + 1, int((at - (e - CHR[k])) * 1e6) + 1
    return 22, int(CHR[-1] * 1e6)

def main():
    a = argparse.ArgumentParser(); a.add_argument("out"); a.add_argument("--rows", type=int, default=1000000)
    a.add_argument("--format", choices=["tsv", "tsv.gz", "vcf.gz"], default="tsv"); a.add_argument("--trait", choices=["X", "Y"], default="X")
    a = a.parse_args()
    if not 1000 <= a.rows <= 40000000: c.stop("--rows must be between 1,000 and 40,000,000")
    out = c.out_dir(a.out, a.rows * (80 if a.format == "tsv" else 45))
    name = f"BIG_{a.trait}_{a.rows}"; path = os.path.join(out, f"{name}.{a.format}"); part = path + ".part"
    if os.path.exists(path) or os.path.exists(part): c.stop("already there: " + path)
    vcf = a.format == "vcf.gz"
    # separate random streams, so the variants and the effects of X are the same in the X and the Y file
    var, kx, noise = random.Random(f"{c.SEED}|variants"), random.Random(f"{c.SEED}|known"), random.Random(f"{c.SEED}|{a.trait}")
    step = a.rows // 100; known = []; pairs = []
    raw = open(part, "xb"); f = gzip.GzipFile(filename="", mode="wb", fileobj=raw, compresslevel=1, mtime=0) if a.format.endswith("gz") else raw
    if vcf:
        head = ["##fileformat=VCFv4.2", '##FILTER=<ID=PASS,Description="All filters passed">',
                '##FORMAT=<ID=ES,Number=A,Type=Float,Description="Effect size estimate relative to the alternative allele">',
                '##FORMAT=<ID=SE,Number=A,Type=Float,Description="Standard error of effect size estimate">',
                '##FORMAT=<ID=LP,Number=A,Type=Float,Description="-log10 p-value for effect estimate">',
                '##FORMAT=<ID=AF,Number=A,Type=Float,Description="Alternate allele frequency">',
                '##FORMAT=<ID=SS,Number=A,Type=Float,Description="Sample size">', '##FORMAT=<ID=ID,Number=1,Type=String,Description="Variant ID">']
        head += [f"##contig=<ID={k+1},length={L*1000000},assembly=GRCh37>" for k, L in enumerate(CHR)]
        head += [f"##SAMPLE=<ID={name},TotalVariants={a.rows},StudyType=Continuous>", "#" + "\t".join(["CHROM", "POS", "ID", "REF", "ALT", "QUAL", "FILTER", "INFO", "FORMAT", name])]
    else:
        head = ["\t".join(["chr", "pos", "SNP", "effect_allele", "other_allele", "eaf", "beta", "se", "p", "N"])]
    f.write(("\n".join(head) + "\n").encode())
    buf = []
    for i in range(a.rows):
        is_known = i % step == step // 2 and i // step < 100
        al = var.choice(SAFE if is_known else ALL); fr = round(var.uniform(0.05, 0.95), 4); ch, pos = position(i, a.rows); rs = f"rs{100000001 + i}"
        sx = 1 / math.sqrt(2 * fr * (1 - fr) * N["X"]); sy = 1 / math.sqrt(2 * fr * (1 - fr) * N["Y"])
        se = float(f"{(sx if a.trait == 'X' else sy):.6f}")
        if is_known:
            bx = float(f"{kx.choice([-1, 1]) * kx.uniform(8, 15) * sx:.6f}")
            b = bx if a.trait == "X" else float(f"{CAUSAL * bx + noise.gauss(0, sy):.6f}")
        else:
            b = float(f"{max(-4.9, min(4.9, noise.gauss(0, 1))) * se:.6f}")
        p = c.p_two_sided(b, se)
        if vcf: row = f"{ch}\t{pos}\t{rs}\t{al[1]}\t{al[0]}\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t{b:.6f}:{se:.6f}:{abs(math.log10(p)):.4f}:{fr}:{N[a.trait]}:{rs}"
        else: row = f"{ch}\t{pos}\t{rs}\t{al[0]}\t{al[1]}\t{fr}\t{b:.6f}\t{se:.6f}\t{p:.5g}\t{N[a.trait]}"
        buf.append(row)
        if is_known:
            known.append(f"{rs},{al[0]},{al[1]},{fr},{b:.6f},{se:.6f},{p:.5g},{N[a.trait]}")
            if a.trait == "Y": pairs.append((bx, b, se))
        if len(buf) >= PIECE:
            f.write(("\n".join(buf) + "\n").encode()); buf = []
            if (i + 1) % 1000000 == 0: print(f"{i+1:,} rows", flush=True)
    if buf: f.write(("\n".join(buf) + "\n").encode())
    if f is not raw: f.close()
    raw.close(); os.rename(part, path); c.report(path, f"{a.rows:,} variants")
    small = os.path.join(out, f"{name}_{'instruments' if a.trait == 'X' else 'known'}.csv")
    if not os.path.exists(small): c.write_new(small, "SNP,effect_allele,other_allele,eaf,beta,se,p,N\n" + "\n".join(known) + "\n")
    ej = os.path.join(out, name + "_expected.json")
    if a.trait == "Y" and not os.path.exists(ej):
        b, se, k = c.ivw(pairs)
        c.write_new(ej, json.dumps({"method": "IVW, multiplicative random effects", "variants": k, "estimate": b, "se": se, "true_effect": CAUSAL}, indent=1) + "\n")
    if os.path.getsize(path) > 2 * 1024**3: print("NOTE: larger than 2 x 1024^3 bytes, so the app must refuse this file as an upload (test K3).")

main()
