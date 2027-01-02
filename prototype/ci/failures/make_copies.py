#!/usr/bin/env python3
"""UNTESTED draft (only tried on small invented folders).
Many studies and many datasets, for the test of the lists (K9).

  python3 -I make_copies.py SMALL OUT --studies 100 --datasets 300      -> OUT/many_studies/

SMALL = a closed test studies folder with at least one study and one dataset in the Data library (a folder with recipe.json). The first
study and the first dataset (by name) are copied; the copies are called "Copy 001 ..." and "Dataset 001 ...", and the name inside each
recipe.json is changed too. Nothing else is changed, so every copy opens like the original. Links are not followed.
Prints the number of folders made and stops when it is not the number asked for. Disk: the size of one study x 100 + one dataset x 300.
"""
import argparse, json, os, shutil, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

def size(d): return sum(os.path.getsize(os.path.join(r, f)) for r, _, F in os.walk(d) for f in F)
def main():
    a = argparse.ArgumentParser(); a.add_argument("small"); a.add_argument("out"); a.add_argument("--studies", type=int, default=100); a.add_argument("--datasets", type=int, default=300); a = a.parse_args()
    if not (1 <= a.studies <= 999 and 1 <= a.datasets <= 999): c.stop("1 to 999 studies and datasets")
    c.refuse_real_studies(a.small)
    studies = sorted(d for d in os.listdir(a.small) if os.path.isfile(os.path.join(a.small, d, "project.sqlite")))
    sets = sorted(os.path.relpath(r, a.small) for r, _, F in os.walk(a.small) if "recipe.json" in F)
    if not studies or not sets: c.stop("SMALL needs at least one study (project.sqlite) and one dataset (recipe.json)")
    if any(f.endswith(("-wal", "-shm")) for f in os.listdir(os.path.join(a.small, studies[0]))): c.stop("the study is open or was not closed properly; close the app first")
    s, d = os.path.join(a.small, studies[0]), os.path.join(a.small, sets[0]); lib = os.path.dirname(sets[0])
    out = os.path.join(c.out_dir(a.out, size(s) * a.studies + size(d) * a.datasets), "many_studies"); os.makedirs(os.path.join(out, lib))          # stops when it exists
    for i in range(1, a.studies + 1): shutil.copytree(s, os.path.join(out, f"Copy {i:03d} {studies[0]}"[:60].rstrip()), symlinks=True)
    for i in range(1, a.datasets + 1):
        name = f"Dataset {i:03d}"; t = os.path.join(out, lib, name); shutil.copytree(d, t, symlinks=True)
        with open(os.path.join(t, "recipe.json"), encoding="utf-8") as f: r = json.load(f)
        r["trait"] = name
        if isinstance(r.get("facts"), dict): r["facts"]["name"] = name
        with open(os.path.join(t, "recipe.json"), "w", encoding="utf-8", newline="\n") as f: json.dump(r, f, ensure_ascii=False)
    n = sum(os.path.isfile(os.path.join(out, x, "project.sqlite")) for x in os.listdir(out)); m = sum(os.path.isfile(os.path.join(out, lib, x, "recipe.json")) for x in os.listdir(os.path.join(out, lib)))
    print(f"{n} studies and {m} datasets in {out}")
    if n != a.studies or m != a.datasets: c.stop("not the numbers that were asked for")
main()
