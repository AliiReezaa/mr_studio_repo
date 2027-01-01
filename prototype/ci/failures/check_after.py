#!/usr/bin/env python3
"""UNTESTED draft, never run.
Makes no test data: it is the check after every failure test. It only reads files and never opens the database.

  python3 -I check_after.py BEFORE AFTER --expect T     BEFORE = untouched copy of the test studies folder, AFTER = the folder after
                                                        the test, T = number of tables of finished pairs in BEFORE (fixed per study)
  python3 -I check_after.py --longest FOLDER            prints the longest path (D8)

Ends with "expected e, run n, passed p, failed k, skipped s" and "n compared, k failed"; n is always T + 7. Exit code 0 only when k is 0
and the number of tables is T. A folder that is not there stops the check (not run).
  T comparisons  each table of a finished pair (03_pairs/*/04_tables/*.csv) is there with the same SHA-256
  1 comparison   no new file of 0 bytes
  1 comparison   no leftover of an unfinished write (*.tmp-*, *.partial, .scale_swap)
  1 comparison   each study that had a MANIFEST.csv or finished tables before the test has a MANIFEST.csv now, with the columns
                 relative_path and sha256 and at least one row (without this, a lost or empty MANIFEST.csv would pass)
  1 comparison   every project.sqlite of BEFORE is there and is not empty
  1 comparison   every path that stood in a MANIFEST.csv before still stands in it
  1 comparison   every file named in a MANIFEST.csv is there
  1 comparison   and has the SHA-256 written there; a row without a SHA-256 is a failure
Printed as a note: packages without SHA256SUMS.txt, and packages with NOT_COMPLETE.txt (build-122 writes it until a package is finished).
The number of rows that were compared with a MANIFEST.csv is printed. T = 0 is only right for a test that starts without a finished pair.
A leftover can be right while a task still runs: close the app and wait until no job is left, then check. A repeated run writes new
tables on purpose: read the list, do not only count. Rows: none. Disk none; memory small.
"""
import csv, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

def files(root):
    for d, _, F in os.walk(root):
        for f in F:
            p = os.path.join(d, f)
            if not os.path.islink(p): yield os.path.relpath(p, root), p
def is_table(rel):
    q = rel.split(os.sep); return rel.endswith(".csv") and "03_pairs" in q and q[-2] == "04_tables"
def show(title, L):
    for x in L[:40]: print("FAIL", title + ":", x)
    if len(L) > 40: print(f"     ... and {len(L) - 40} more")
def study_of(rel):
    """Folder of the study that a file of a finished pair or a MANIFEST.csv belongs to."""
    q = rel.split(os.sep); return os.sep.join(q[:q.index("03_pairs")] if "03_pairs" in q else q[:-1])
def is_manifest(rel): return os.path.basename(rel) == "MANIFEST.csv" and "05_publication" not in rel.split(os.sep)
def leftover(r): return ".tmp-" in r or r.endswith(".partial") or ".partial" + os.sep in r or os.path.basename(r) == ".scale_swap"
def main():
    a = sys.argv[1:]
    if len(a) == 2 and a[0] == "--longest":
        c.refuse_real_studies(a[1]); L = max((os.path.abspath(p) for _, p in files(a[1])), key=len, default="")
        print(len(L), "characters (limit in the app 240, Windows 260):", L); return
    if len(a) != 4 or a[2] != "--expect": c.stop("give BEFORE AFTER --expect T, or --longest FOLDER")
    for p in a[:2]:
        c.refuse_real_studies(p)
        if not os.path.isdir(p): c.stop("not a folder, nothing was compared: " + p)
    if os.path.realpath(a[0]) == os.path.realpath(a[1]): c.stop("BEFORE and AFTER are the same folder, so every comparison would pass")
    want = int(a[3]); b, n = dict(files(a[0])), dict(files(a[1])); T = sorted(r for r in b if is_table(r))
    gone = [r for r in T if r not in n]; diff = [r for r in T if r in n and c.sha256(n[r]) != c.sha256(b[r])]
    zero = sorted(r for r, p in n.items() if os.path.getsize(p) == 0 and not (r in b and os.path.getsize(b[r]) == 0) and not r.endswith(("events.jsonl", "job.log", "-wal", "-shm")))
    left = sorted(r for r in n if leftover(r) and r not in b); miss, bad, none, rows = [], [], [], 0
    need = {study_of(r) for r in T} | {study_of(r) for r in b if is_manifest(r)}
    for st in sorted(need):
        if os.path.join(st, "MANIFEST.csv") not in n: none.append(os.path.join(st, "MANIFEST.csv") + " is not there")
    for r, p in sorted(n.items()):
        if not is_manifest(r): continue
        with open(p, encoding="utf-8", newline="") as f:
            R = csv.DictReader(f); col = R.fieldnames or []; L = list(R)
        if "relative_path" not in col or "sha256" not in col: none.append(r + " has no column relative_path or sha256"); continue
        if not L: none.append(r + " has no row"); continue
        for q in L:
            rel = q.get("relative_path") or ""; x = os.path.join(os.path.dirname(p), *rel.split("/")); rows += 1
            if not rel: miss.append(r + ": a row without a path")
            elif not os.path.isfile(x): miss.append(os.path.relpath(x, a[1]))
            elif not q.get("sha256") or c.sha256(x) != q["sha256"]: bad.append(os.path.relpath(x, a[1]))
    db = [r for r in sorted(b) if os.path.basename(r) == "project.sqlite" and (r not in n or os.path.getsize(n[r]) == 0)]
    def paths(p):
        with open(p, encoding="utf-8", newline="") as f: return {q.get("relative_path") or "" for q in csv.DictReader(f)}
    short = [f"{r}: {x}" for r, p in sorted(b.items()) if is_manifest(r) and r in n for x in sorted(paths(p) - paths(n[r]))]
    for r, p in sorted((os.path.relpath(d, a[1]), d) for d, _, _ in os.walk(a[1]) if os.path.basename(os.path.dirname(d)) == "05_publication"):
        if os.path.isfile(os.path.join(p, "NOT_COMPLETE.txt")): print("NOTE the package says that it is not complete:", r)
        elif not os.path.isfile(os.path.join(p, "SHA256SUMS.txt")): print("NOTE a package without SHA256SUMS.txt and without NOT_COMPLETE.txt:", r)
    for t, L in (("project.sqlite is gone or empty", db), ("was in MANIFEST.csv, now not", short), ("table missing", gone), ("table changed", diff), ("new file of 0 bytes", zero), ("leftover", left), ("MANIFEST.csv", none), ("in MANIFEST.csv but not there", miss), ("differs from MANIFEST.csv", bad)): show(t, L)
    k = len(gone) + len(diff) + sum(bool(L) for L in (zero, left, none, miss, bad, db, short)); ran = len(T) + 7
    print(f"{rows} rows of MANIFEST.csv were compared with their files, {len(need)} studies had to have one")
    if len(T) != want: print(f"FAIL expected {want} tables before the test, found {len(T)}: the comparison is not the planned one")
    if not n: print("FAIL there is no file in AFTER")
    print(f"expected {want + 7}, run {ran}, passed {ran - k}, failed {k}, skipped {max(0, want + 7 - ran)}")
    print(f"{ran} compared, {k} failed")
    sys.exit(1 if k or len(T) != want or not n else 0)
main()
