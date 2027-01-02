#!/usr/bin/env python3
"""UNTESTED draft, never run.
Makes 20 exposures and 25 outcomes for 10, 50, 200 and 500 pairs (tests K5 to K7, K10, F17, H2), and for run_damage.R.

  python3 -I make_many_traits.py OUT [--exposures 20] [--outcomes 25] [--variants 40]

Files  many_traits/E01.csv ... E20.csv (40 rows each), many_traits/O01.csv ... O25.csv (800 rows each: every variant of every
       exposure), many_traits/expected_ivw.csv (500 rows).
Expected  every pair keeps 40 variants (same alleles in both files, none palindromic, no variant shared by two exposures).
       IVW with multiplicative random effects equals expected_ivw.csv to 1e-8. The true effect of pair Ei, Oj is
       0.05 * ((i + j) mod 5), so neighbouring pairs differ and a mixed-up pair is seen at once.
       Standard errors differ between the rows on purpose: the app stops datasets of more than 10 variants with one single SE.
Disk about 2 MB (estimate); memory small.
"""
import argparse, os, random, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

SAFE = ["AG", "GA", "CT", "TC", "AC", "CA", "GT", "TG"]; H = "SNP,effect_allele,other_allele,eaf,beta,se,p,N\n"
def line(rs, al, f, b, se, n): return f"{rs},{al[0]},{al[1]},{f:.3f},{b:.6f},{se:.6f},{c.p_two_sided(b, se):.6g},{n}"
def main():
    a = argparse.ArgumentParser(); a.add_argument("out"); a.add_argument("--exposures", type=int, default=20); a.add_argument("--outcomes", type=int, default=25); a.add_argument("--variants", type=int, default=40)
    a = a.parse_args()
    if not (1 <= a.exposures <= 60 and 1 <= a.outcomes <= 60 and 11 <= a.variants <= 200): c.stop("1 to 60 traits, 11 to 200 variants")
    out = os.path.join(c.out_dir(a.out, 50 * 1024**2), "many_traits"); os.makedirs(out)          # stops when it exists
    r = random.Random(c.SEED); E = []
    for i in range(1, a.exposures + 1):
        rows = []
        for k in range(a.variants):
            se = round(r.uniform(0.0045, 0.0065), 6); b = round(r.choice([-1, 1]) * r.uniform(0.04, 0.10), 6)
            rows.append((f"rs{300000000 + i * 1000 + k}", r.choice(SAFE), round(r.uniform(.1, .9), 3), b, se))
        E.append(rows); c.write_new(os.path.join(out, f"E{i:02d}.csv"), H + "\n".join(line(*q, 100000) for q in rows) + "\n")
    exp = ["exposure,outcome,variants,true_effect,ivw_estimate,ivw_se"]
    for j in range(1, a.outcomes + 1):
        L = []
        for i, rows in enumerate(E, 1):
            t = 0.05 * ((i + j) % 5); P = []
            for rs, al, f, bx, _ in rows:
                se = round(r.uniform(0.007, 0.011), 6); by = round(t * bx + r.gauss(0, se), 6)
                P.append((bx, by, se)); L.append(line(rs, al, f, by, se, 80000))
            b, s, k = c.ivw(P); exp.append(f"E{i:02d},O{j:02d},{k},{t:.2f},{b:.12g},{s:.12g}")
        c.write_new(os.path.join(out, f"O{j:02d}.csv"), H + "\n".join(L) + "\n")
    c.write_new(os.path.join(out, "expected_ivw.csv"), "\n".join(exp) + "\n")
main()
