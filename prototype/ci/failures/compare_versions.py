#!/usr/bin/env python3
"""UNTESTED draft (only tried on small invented folders).
The same studies, calculated by two versions of the app, or on two systems: every number must be equal, or the difference must be explained.
It only reads files and never opens the database.

  python3 -I compare_versions.py OLD NEW --expect F [--explained FILE]

OLD, NEW = two studies folders; F = number of result tables of finished pairs in OLD (03_pairs/*/04_tables/*_estimates.csv and
*_diagnostics.csv), counted before the test. FILE = a table with two columns separated by a tab, method id and reason, written BEFORE
the run from the list of changes (for example: a method whose version number was raised). Everything else must be equal to 1e-8.

One comparison for each table of OLD: it is in NEW, has the same rows and columns, the same text, and the same numbers (relative 1e-8).
One more: every explained method really shows a difference, else its line is out of date. So n = F + 1.
Ends with "expected e, run n, passed p, failed k, skipped s" and "n compared, k failed".
"""
import csv, math, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c
TOL = 1e-8

def tables(root):
    for d, _, F in os.walk(root):
        q = d.split(os.sep)
        if len(q) > 2 and q[-1] == "04_tables" and q[-3] == "03_pairs":
            for f in F:
                if f.endswith(("_estimates.csv", "_diagnostics.csv")): yield os.path.relpath(os.path.join(d, f), root), os.path.join(d, f)
def read(p):
    with open(p, encoding="utf-8", newline="") as f: return list(csv.reader(f))
def number(x):
    try: return float(x)
    except ValueError: return None
def differ(a, b):
    """'' when equal, else the first difference in words, the number of cells that differ and the largest relative difference."""
    first, k, big = "", 0, 0.0
    if len(a) != len(b): return f"{len(a)} rows, now {len(b)}"
    if not a: return "the table is empty"
    if a[0] != b[0]: return "other columns"
    for i, (x, y) in enumerate(zip(a[1:], b[1:]), 1):
        if len(x) != len(y): return f"row {i}: other number of cells"
        for name, u, v in zip(a[0], x, y):
            p, q = number(u), number(v)
            if p is None or q is None:
                if u != v: k += 1; first = first or f"row {i}, {name}: {u[:40]!r}, now {v[:40]!r}"
            elif not (p == q or (math.isnan(p) and math.isnan(q)) or abs(p - q) <= TOL * max(abs(p), abs(q))):
                k += 1; first = first or f"row {i}, {name}: {u}, now {v}"
                if math.isfinite(p) and math.isfinite(q): big = max(big, abs(p - q) / max(abs(p), abs(q)))
    return f"{first}; {k} cells differ, largest relative difference {big:.2g}" if k else ""
def main():
    a = sys.argv[1:]
    if len(a) not in (4, 6) or a[2] != "--expect" or (len(a) == 6 and a[4] != "--explained"): c.stop("give OLD NEW --expect F [--explained FILE]")
    for p in a[:2]:
        c.refuse_real_studies(p)
        if not os.path.isdir(p): c.stop("not a folder, nothing was compared: " + p)
    if os.path.realpath(a[0]) == os.path.realpath(a[1]): c.stop("OLD and NEW are the same folder")
    want = int(a[3]); why = {}
    if len(a) == 6:
        for r in csv.reader(open(a[5], encoding="utf-8"), delimiter="\t"):
            if len(r) < 2 or not r[0].strip() or len(r[1].strip()) < 10: c.stop("every line of the list needs a method id, a tab and a reason of at least 10 characters")
            why[r[0].strip()] = r[1].strip()
    old, new = dict(tables(a[0])), dict(tables(a[1])); k = 0; used = set()
    for rel in sorted(old):
        method = os.path.basename(rel).rsplit("_", 1)[0]
        if rel not in new: k += 1; print("FAIL not there:", rel); continue
        d = differ(read(old[rel]), read(new[rel]))
        if d and method in why: used.add(method); print(f"EXPLAINED {rel}: {d} ({why[method]})")
        elif d: k += 1; print(f"FAIL {rel}: {d}")
    idle = sorted(set(why) - used)
    if idle: k += 1; print("FAIL explained, but without a difference:", ", ".join(idle))
    more = sorted(set(new) - set(old))
    if more: print(f"NOTE {len(more)} tables are only in NEW, for example {more[0]}")
    n = len(old) + 1
    if len(old) != want: print(f"FAIL expected {want} tables in OLD, found {len(old)}")
    if not old: print("FAIL nothing was compared")
    print(f"expected {want + 1}, run {n}, passed {n - k}, failed {k}, skipped {max(0, want + 1 - n)}"); print(f"{n} compared, {k} failed")
    sys.exit(1 if k or len(old) != want or not old else 0)
main()
