"""Compares the fixed study (fixed_study.R and fixed_study_ld.R) of the operating systems, number by number.
A difference counts in units of the standard error of its row (estimates and intervals) or relative to the value (the rest).
Fails when a system or a method is missing, or when any number differs by more than 1e-5.
Usage: python3 compare_fixed_study.py <reports_dir> [number of systems expected]"""
import csv, glob, math, os, sys
root = sys.argv[1]; sets = {}
for d in sorted(glob.glob(os.path.join(root, "report-*"))):
    both = {}   # a system counts only when both files are there and hold numbers
    for name in ("fixed_study.csv", "fixed_study_ld.csv"):
        hit = glob.glob(os.path.join(d, "**", name), recursive=True)
        if not hit: continue
        with open(hit[0], newline="", encoding="utf-8") as f:
            both[name] = {(r["set"], r["method"] + (" random=" + r["random"] if "random" in r else ""), r["item"], r["column"]): r for r in csv.DictReader(f)}
    if len(both) == 2 and all(both.values()): sets[os.path.basename(d).replace("report-", "")] = {**both["fixed_study.csv"], **both["fixed_study_ld.csv"]}
need = int(sys.argv[2]) if len(sys.argv) > 2 else 2
if len(sets) < need:
    print("only %d of %d operating systems saved the fixed study: %s" % (len(sets), need, ", ".join(sets) or "none")); sys.exit(1)
def num(x):
    try: return float(x)
    except ValueError: return math.nan
base, *rest = sets; bad = 0; print("reference:", base, "|", len(sets[base]), "numbers")
for o in rest:
    A, B = sets[base], sets[o]; worst = {}
    for k in sorted(set(A) ^ set(B)):
        print("  only on one system:", o if k in B else base, *k); bad += 1
    for k in set(A) & set(B):
        a, b = num(A[k]["value"]), num(B[k]["value"]); se = num(A[k]["se"])
        if math.isnan(a) and math.isnan(b) or a == b: continue
        if math.isnan(a) != math.isnan(b): d = math.inf
        elif k[3] in ("estimate", "se", "ci_lower", "ci_upper") and se > 0: d = abs(a - b) / se
        else: d = abs(a - b) / max(abs(a), abs(b), 1e-300)
        if d > worst.get(k[:2], (0,))[0]: worst[k[:2]] = (d, k, a, b)
        if d > 1e-5:   # the largest difference of the three systems was 8.2e-08 (a P value of 5e-13), 4e-11 for the methods with LD
            print("  DIFFERENT", o, *k, a, b); bad += 1
    print(o, "|", len(set(A) & set(B)), "numbers compared | largest differences:")
    for m, (d, k, a, b) in sorted(worst.items(), key=lambda z: -z[1][0])[:12]:
        print("   %-28s %.2g  %s %s  %.8g  %.8g" % (" ".join(m), d, k[2], k[3], a, b))
print("fixed study:", "FAILED" if bad else "the same on all systems", "| %d faults" % bad); sys.exit(1 if bad else 0)
