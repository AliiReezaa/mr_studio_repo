#!/usr/bin/env python3
"""UNTESTED draft, never run as a whole (the function expect_ldsc was compared with simulated draws, see below).
Simulates genome-wide summary statistics with a known answer for LDSC, MRlap, CAUSE, LHC-MR and MR-APSS (section Q).

  python3 -I sim_genomewide.py OUT --ldsc LDSC_FOLDER          -> OUT/genomewide/<case>/X.tsv.gz, Y.tsv.gz, truth.json

LDSC_FOLDER is the folder that holds w_hm3.snplist and eur_w_ld_chr/ (files of the LDSC authors, CC BY 4.0, Zenodo 7773502 and
8182036). Real names, alleles, positions (GRCh37) and LD scores; every effect is invented.

Model, for variant j with LD score l_j, on the scale of one SD of each trait:
  with probability PI * l_j / mean(l) the variant acts on X: bx_j ~ N(0, s2x), s2x = H2X * mean(l) / (M * PI); else bx_j = 0
  by_j = alpha * bx_j + own_j (own_j built like bx_j, independent) + eta * bx_j for a share q of the variants that act on X
  zx = sqrt(NX) * bx + ex, zy = sqrt(NY) * by + ey, cor(ex, ey) = c = rho * Ns / sqrt(NX * NY)   (sample overlap)
  Then E(zx^2) = 1 + NX * H2X * l_j / M, the equation of LD score regression. M is the sum of the 22 .l2.M_5_50 files, as in the
  regression. The draws of different variants are independent: real LD between neighbours is not simulated, so these files test the
  calculation and the reading of files, not the handling of LD.

The answer of LDSC is NOT the heritability that went in. GenomicSEM::ldsc removes the variants with Z^2 above max(0.001 x N, 80) (its
default, chisq.max = NA), and the app calls it with this default. A removed variant is a strong one, so the estimate is lower. With
few large effects (PI = 0.005, the first version of this file) about 89% of the heritability of X is lost; with many small effects
(PI = 0.05) about 10%. expect_ldsc() calculates the mean of every LDSC number after this cut-off (truncated normal moments of the
mixture, the weights of the package) and writes it into truth.json as "after_cut"; run_genomewide.R compares with these values.

MRlap has files of its own (mrlap_*): it solves the polygenicity from the sum of squared effects of its instruments and the LDSC
heritability, and this only fits when neighbouring variants share one signal, as in real data. So about M / mean(l) independent
groups of neighbours (one 250 kb window, similar LD score) share the effect and the noise. NX = NY, full overlap c = 0.5.
Before the correction MRlap gives on average alpha * S + c * (1 - S), S = v / (1 + v), v = NX * s2x (weak instruments and winner's
curse together); this is written as "observed_effect". After it: alpha.

Cases              alpha  c     q     eta   what it is for
known              0.20   0     0     0     known answer
overlap            0.20   0.41  0     0     full overlap of the smaller sample
null_overlap       0      0.41  0     0     no effect, with overlap: false alarms
null_pleio         0      0     0.25  0.30  no effect, a quarter of the variants act through a shared factor
mrlap_known        0.20   0     0     0     MRlap, no overlap
mrlap_overlap      0.20   0.50  0     0     MRlap, full overlap
mrlap_null_overlap 0      0.50  0     0     MRlap, no effect: the uncorrected estimate must be wrong, the corrected one right

Expected rows  the variants that are in w_hm3.snplist and in the LD score files: about 1.18 million for each file (the run prints
               the number, the same for all 14 files). Expected results: truth.json; tolerances in run_genomewide.R.
Disk   about 0.6 GB for the 14 files (estimate). Memory: the variant table stays in memory, about 0.6 GB (estimate); rows are
       written in pieces. Time: not measured.
"""
import argparse, collections, gzip, json, math, os, random, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

NX, NY, NS, RHO, H2X, H2OWN, PI = 300000, 200000, 200000, 0.5, 0.40, 0.25, 0.05
OVER = RHO * NS / math.sqrt(NX * NY)
GROUPED = (100000, 100000, 0.30, 0.15, 0.10)         # NX, NY, H2X, H2OWN, PI of the MRlap files
SINGLE = (NX, NY, H2X, H2OWN, PI)
CASES = {"null_clean": (0.0, 0.0, 0.0, 0.0), "null_overlap": (0.0, OVER, 0.0, 0.0)}
_ALL = {"known": (0.20, 0.0, 0.0, 0.0), "overlap": (0.20, OVER, 0.0, 0.0), "null_overlap": (0.0, OVER, 0.0, 0.0), "null_pleio": (0.0, 0.0, 0.25, 0.30),
         "mrlap_known": (0.20, 0.0, 0.0, 0.0), "mrlap_overlap": (0.20, RHO, 0.0, 0.0), "mrlap_null_overlap": (0.0, RHO, 0.0, 0.0)}
WINDOW = 250000

def variants(ref):
    al = {}
    with open(os.path.join(ref, "w_hm3.snplist"), encoding="ascii") as f:
        next(f)
        for l in f:
            q = l.split()
            if len(q) == 3: al[q[0]] = q[1] + q[2]
    V, M = [], 0.0
    for ch in range(1, 23):
        b = os.path.join(ref, "eur_w_ld_chr", str(ch))
        with open(b + ".l2.M_5_50", encoding="ascii") as f: M += float(f.read().split()[0])
        with gzip.open(b + ".l2.ldscore.gz", "rt", encoding="ascii") as f:
            h = f.readline().split(); iS, iB, iL = h.index("SNP"), h.index("BP"), h.index("L2"); iF = h.index("MAF") if "MAF" in h else None
            for l in f:
                q = l.split(); a = al.get(q[iS])
                if a and len(a) == 2: V.append((q[iS], ch, int(q[iB]), a, min(0.5, max(0.01, float(q[iF]))) if iF is not None else 0.3, max(0.0, float(q[iL]))))
    return V, M

def cut_off(N): return max(0.001 * N, 80.0)          # the default of GenomicSEM::ldsc

def box(vx, vy, cxy, a, b, K=400):
    """P, E(zx^2), E(zy^2), E(zx zy), each over |zx| <= a and |zy| <= b, for a two-dimensional normal with mean 0 (Simpson)."""
    dens = lambda x: math.exp(-x * x / 2) / math.sqrt(2 * math.pi)
    cdf = lambda x: 0.5 * math.erfc(-x / math.sqrt(2))
    s = math.sqrt(vx); lim = min(a, 9 * s); h = 2 * lim / K; sd = math.sqrt(vy - cxy * cxy / vx); P = X = Y = C = 0.0
    for k in range(K + 1):
        x = -lim + k * h; w = (1 if k in (0, K) else 4 if k % 2 else 2) * h / 3 * dens(x / s) / s
        m = cxy / vx * x; lo, hi = (-b - m) / sd, (b - m) / sd; p = cdf(hi) - cdf(lo); d = dens(lo) - dens(hi)
        P += w * p; X += w * x * x * p; C += w * x * (m * p + sd * d)
        Y += w * (m * m * p + 2 * m * sd * d + sd * sd * (p + lo * dens(lo) - hi * dens(hi)))
    return P, X, Y, C

def expect_ldsc(scores, M, par, case):
    """Mean of the LDSC numbers after the cut-off of the package. scores: list of (LD score, number of variants)."""
    nx, ny, h2x, h2o, pi = par; alpha, corr, q, eta = case; n = sum(k for _, k in scores); lbar = sum(l * k for l, k in scores) / n
    s2x = h2x * lbar / (M * pi); s2o = h2o * lbar / (M * pi); a, b, far = math.sqrt(cut_off(nx)), math.sqrt(cut_off(ny)), 1e6; comp = []
    for act, own, ple in ((0, 0, 0), (0, 1, 0), (1, 0, 0), (1, 1, 0), (1, 0, 1), (1, 1, 1)):
        e = alpha + eta * ple; vx = 1 + act * nx * s2x; vy = 1 + ny * (act * e * e * s2x + own * s2o); cxy = corr + act * e * s2x * math.sqrt(nx * ny)
        comp.append((act, own, ple, box(vx, vy, cxy, a, far), box(vx, vy, cxy, far, b), box(vx, vy, cxy, a, b)))
    share = []
    for l, _ in scores:
        p = min(1.0, pi * l / lbar); share.append([(p if act else 1 - p) * (p if own else 1 - p) * ((q if ple else 1 - q) if act else 1.0) for act, own, ple, *_ in comp])
    def part(which, *ks):                            # number of variants kept at each LD score, and the mean of the products there
        kept, means = [], [[] for _ in ks]
        for (l, k), sh in zip(scores, share):
            s = sum(p * comp[i][which][0] for i, p in enumerate(sh)); kept.append(s * k)
            for m, kk in zip(means, ks): m.append(sum(p * comp[i][which][kk] for i, p in enumerate(sh)) / s)
        return kept, means
    def weights(kept, chi, N):
        S = sum(kept); mc = sum(k * y for k, y in zip(kept, chi)) / S; ml = sum(k * l for k, (l, _) in zip(kept, scores)) / S
        t = min(1.0, max(0.0, M * (mc - 1) / (ml * N))); return [1 / (2 * (1 + t * N / M * max(l, 1.0)) ** 2) / max(l, 1.0) for l, _ in scores]
    def fit(y, w):
        W = sum(w); mx = sum(v * l for v, (l, _) in zip(w, scores)) / W; my = sum(v * z for v, z in zip(w, y)) / W
        slope = sum(v * (l - mx) * (z - my) for v, (l, _), z in zip(w, scores, y)) / sum(v * (l - mx) ** 2 for v, (l, _) in zip(w, scores)); return slope, my - slope * mx
    k, (y,) = part(3, 1); s, ix = fit(y, [i * j for i, j in zip(k, weights(k, y, nx))]); hx = s * M / nx
    k, (y,) = part(4, 2); s, iy = fit(y, [i * j for i, j in zip(k, weights(k, y, ny))]); hy = s * M / ny
    k, (x, y, xy) = part(5, 1, 2, 3); w = [i * (math.sqrt(u) + math.sqrt(v)) ** 2 for i, u, v in zip(k, weights(k, x, nx), weights(k, y, ny))]; s, ixy = fit(xy, w); cov = s * M / math.sqrt(nx * ny)
    return {"cut_x": cut_off(nx), "cut_y": cut_off(ny), "h2_x": hx, "h2_y": hy, "genetic_covariance": cov, "rg": cov / math.sqrt(hx * hy), "intercept_x": ix, "intercept_y": iy, "cross_trait_intercept": ixy}

def groups(V, M):
    """Group number of every variant: one 250 kb window, similar LD scores, about n * mean(l) / M variants in a group."""
    n = len(V); size = max(1, round(sum(v[5] for v in V) / M)); order = sorted(range(n), key=lambda i: (V[i][1], V[i][2] // WINDOW, V[i][5])); gid = [0] * n; g = a = 0
    while a < n:
        key = (V[order[a]][1], V[order[a]][2] // WINDOW); b = a
        while b < n and (V[order[b]][1], V[order[b]][2] // WINDOW) == key: b += 1
        m = max(1, round((b - a) / size))
        for k in range(a, b): gid[order[k]] = g + (k - a) * m // (b - a)
        g += m; a = b
    return gid, g

def main():
    a = argparse.ArgumentParser(); a.add_argument("out"); a.add_argument("--ldsc", required=True); a = a.parse_args()
    out = os.path.join(c.out_dir(a.out, 800 * 1024**2), "genomewide"); os.makedirs(out)          # stops when it exists
    V, M = variants(a.ldsc); n = len(V)
    if n < 1000000: c.stop(f"only {n:,} variants were read; the LD score files are not complete")
    lbar = sum(v[5] for v in V) / n; scores = sorted(collections.Counter(round(v[5], 2) for v in V).items())
    gid, G = groups(V, M); gl, gn = [0.0] * G, [0] * G
    for v, g in zip(V, gid): gl[g] += v[5]; gn[g] += 1
    print(f"{n:,} variants, M {M:,.0f}, mean LD score {lbar:.3f}, {G:,} groups for MRlap")
    for name, case in CASES.items():
        alpha, corr, q, eta = case; par = GROUPED if name.startswith("mrlap_") else SINGLE; nx, ny, h2x, h2o, pi = par
        s2x = h2x * lbar / (M * pi); s2o = h2o * lbar / (M * pi)
        d = os.path.join(out, name); os.makedirs(d); r = random.Random(f"{os.environ["SIMSEED"]}|{name}"); F = {}
        def draw(l):
            p = min(1.0, pi * l / lbar); bx = r.gauss(0, math.sqrt(s2x)) if r.random() < p else 0.0
            by = (alpha + (eta if bx and r.random() < q else 0.0)) * bx + (r.gauss(0, math.sqrt(s2o)) if r.random() < p else 0.0)
            e1 = r.gauss(0, 1); e2 = corr * e1 + math.sqrt(1 - corr * corr) * r.gauss(0, 1); return math.sqrt(nx) * bx + e1, math.sqrt(ny) * by + e2
        Z = [draw(s / k) for s, k in zip(gl, gn)] if par is GROUPED else None
        for t in "XY":
            raw = open(os.path.join(d, t + ".tsv.gz"), "xb"); F[t] = (raw, gzip.GzipFile(filename="", mode="wb", fileobj=raw, compresslevel=1, mtime=0), [])
            F[t][2].append("SNP\tchr\tpos\teffect_allele\tother_allele\teaf\tbeta\tse\tp\tN")
        for i, (rs, ch, bp, al, fr, l) in enumerate(V, 1):
            zx, zy = Z[gid[i - 1]] if Z else draw(l)
            for t, z, N in (("X", zx, nx), ("Y", zy, ny)):
                se = 1 / math.sqrt(2 * fr * (1 - fr) * N)
                F[t][2].append(f"{rs}\t{ch}\t{bp}\t{al[0]}\t{al[1]}\t{fr:.4f}\t{z * se:.8g}\t{se:.8g}\t{c.p_two_sided(z, 1):.5g}\t{N}")
            if i % 100000 == 0 or i == n:
                for t in "XY": F[t][1].write(("\n".join(F[t][2]) + "\n").encode()); F[t][2].clear()
        for t in "XY": F[t][1].close(); F[t][0].close(); c.report(os.path.join(d, t + ".tsv.gz"), f"{n:,} variants")
        # E(by^2) and E(bx*by), each divided by E(bx^2) = h2x * l / M
        k2 = alpha**2 + q * (2 * alpha * eta + eta**2); k1 = alpha + q * eta; h2y = k2 * h2x + h2o; v = nx * s2x; S = v / (1 + v)
        T = {"case": name, "variants": n, "n_x": nx, "n_y": ny, "alpha": alpha, "h2_x": h2x, "h2_y": h2y, "genetic_covariance": k1 * h2x, "rg": k1 * h2x / math.sqrt(h2x * h2y), "intercept": 1.0, "cross_trait_intercept": corr, "q": q, "eta": eta}
        if Z: T["observed_effect"] = alpha * S + corr * math.sqrt(nx / ny) * (1 - S)
        else: T["after_cut"] = expect_ldsc(scores, M, par, case)
        c.write_new(os.path.join(d, "truth.json"), json.dumps(T, indent=1) + "\n")
if __name__ == "__main__": main()
