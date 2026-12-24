"""Cross-OS check of the generated scripts and their results (contracts v1.1, C6.2 and C6.5).
For every operating system the pipeline saves the pair folder that the script tests produced.
This compares, against the first operating system (alphabetically):
  1. the generated R scripts: must be byte-identical (they contain no date, user or path);
  2. the analysis data tables: numbers within 1e-12 relative (CSV files, and every sheet of the workbook
     analysis_data.xlsx, read with the standard library so the runner needs no extra package);
  3. the result tables written by running the scripts: numbers within 1e-8 relative.
Usage: python3 compare_scripts.py <reports_dir>"""
import csv, glob, os, re, sys, zipfile
import xml.etree.ElementTree as ET

TOL_DATA, TOL_RESULT = 1e-12, 1e-8
root = sys.argv[1]
pairs = {}
for d in sorted(glob.glob(os.path.join(root, "report-*"))):
    os_id = os.path.basename(d).replace("report-", "")
    hits = glob.glob(os.path.join(d, "**", "script-pair"), recursive=True)
    if hits:
        pairs[os_id] = hits[0]
if len(pairs) < 2:
    print("fewer than two operating systems saved a script pair; nothing to compare"); sys.exit(1)

def read_csv(path):
    with open(path, newline="", encoding="utf-8") as f:
        return list(csv.reader(f))

NS = {"m": "http://schemas.openxmlformats.org/spreadsheetml/2006/main",
      "r": "http://schemas.openxmlformats.org/officeDocument/2006/relationships",
      "pr": "http://schemas.openxmlformats.org/package/2006/relationships"}

def col_index(ref):
    n = 0
    for ch in re.match(r"[A-Z]+", ref).group(0):
        n = n * 26 + ord(ch) - 64
    return n - 1

def read_xlsx(path):
    """Sheets of a workbook as {name: rows}, in workbook order; cells as text, empty cells as ''."""
    z = zipfile.ZipFile(path)
    shared = []
    if "xl/sharedStrings.xml" in z.namelist():
        for si in ET.fromstring(z.read("xl/sharedStrings.xml")).findall("m:si", NS):
            shared.append("".join(t.text or "" for t in si.iter("{%s}t" % NS["m"])))
    rels = {r.get("Id"): r.get("Target") for r in ET.fromstring(z.read("xl/_rels/workbook.xml.rels")).findall("pr:Relationship", NS)}
    out = {}
    for sh in ET.fromstring(z.read("xl/workbook.xml")).find("m:sheets", NS).findall("m:sheet", NS):
        target = rels[sh.get("{%s}id" % NS["r"])].lstrip("/")
        target = target if target.startswith("xl/") else "xl/" + target
        rows = []
        for row in ET.fromstring(z.read(target)).iter("{%s}row" % NS["m"]):
            cells = {}
            for c in row.findall("m:c", NS):
                t, v = c.get("t"), c.find("m:v", NS)
                if t == "inlineStr":
                    val = "".join(x.text or "" for x in c.iter("{%s}t" % NS["m"]))
                elif t == "s":
                    val = shared[int(v.text)]
                else:
                    val = "" if v is None or v.text is None else v.text
                cells[col_index(c.get("r"))] = val
            rows.append([cells.get(j, "") for j in range(max(cells) + 1)] if cells else [])
        out[sh.get("name")] = rows
    return out

def is_num(x):
    try:
        float(x); return True
    except ValueError:
        return False

def compare_tables(ref_path, other_path, tol, label):
    if ref_path.lower().endswith(".xlsx"):
        sa, sb = read_xlsx(ref_path), read_xlsx(other_path)
        if list(sa) != list(sb):
            print(f"FAIL {label}: sheet lists differ ({', '.join(sa)} vs {', '.join(sb)})"); return 1
        return sum(compare_rows(sa[n], sb[n], tol, f"{label} sheet {n}") for n in sa)
    if not ref_path.lower().endswith(".csv"):
        same = open(ref_path, "rb").read() == open(other_path, "rb").read()
        print(f"{'PASS' if same else 'FAIL'} {label}: {'byte-identical' if same else 'files differ'}")
        return 0 if same else 1
    return compare_rows(read_csv(ref_path), read_csv(other_path), tol, label)

def compare_rows(a, b, tol, label):
    if len(a) != len(b) or not a or a[0] != b[0]:
        print(f"FAIL {label}: shape or header differs"); return 1
    worst, bad = 0.0, 0
    for ra, rb in zip(a[1:], b[1:]):
        for x, y in zip(ra, rb):
            if is_num(x) and is_num(y):
                fx, fy = float(x), float(y)
                rel = abs(fx - fy) / max(1.0, abs(fx)); worst = max(worst, rel)
            elif x != y:
                bad += 1
    status = "PASS" if (worst <= tol and bad == 0) else "FAIL"
    print(f"{status} {label}: max relative difference {worst:.2e}, text mismatches {bad}")
    return 0 if status == "PASS" else 1

ref_os = sorted(pairs)[0]
ref = pairs[ref_os]
failures = 0
for other, path in pairs.items():
    if other == ref_os:
        continue
    for sub, kind in (("02_scripts", "script"), ("01_data", "data"), ("04_tables", "result")):
        names = sorted(os.path.basename(p) for p in glob.glob(os.path.join(ref, sub, "*")))
        names_o = sorted(os.path.basename(p) for p in glob.glob(os.path.join(path, sub, "*")))
        if names != names_o:
            print(f"FAIL {sub}: file lists differ between {ref_os} and {other}"); failures += 1; continue
        for n in names:
            pa, pb = os.path.join(ref, sub, n), os.path.join(path, sub, n)
            label = f"{sub}/{n} ({ref_os} vs {other})"
            if kind == "script":
                same = open(pa, "rb").read() == open(pb, "rb").read()
                print(f"{'PASS' if same else 'FAIL'} {label}: byte-identical" if same else f"FAIL {label}: scripts differ")
                failures += not same
            else:
                failures += compare_tables(pa, pb, TOL_DATA if kind == "data" else TOL_RESULT, label)
print(f"\n{failures} failure(s) across {len(pairs)} operating systems")
sys.exit(1 if failures else 0)
