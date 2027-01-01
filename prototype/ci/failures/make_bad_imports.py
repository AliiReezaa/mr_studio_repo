#!/usr/bin/env python3
"""UNTESTED draft, never run.
Makes 13 small damaged or strange import files (tests I9 to I12). run_bad_imports.R checks them with one command.

  python3 -I make_bad_imports.py OUT          -> OUT/bad_imports/

File                     Rows     Expected in the app
good.csv                 60       imports; the reference for the others
gz_damaged.csv.gz        60       "The compressed file is damaged and cannot be read to its end. Download it again." (or the next text)
gz_cut.csv.gz            20,000   "The compressed file is incomplete: it ends before all of its data, as after an interrupted download. Download it again."
xlsx_good.xlsx           60       imports with the numbers of good.csv
xlsx_cut.xlsx            -        "The workbook cannot be opened. It is damaged, protected by a password, or not an Excel file. ..."
xlsx_is_html.xlsx        -        the same text
xlsx_password.xlsx       -        the same text (only the first bytes of a protected workbook; test a real one by hand)
binary.csv               -        refused; no dataset
eaf_one_bad.csv          60       refused: "1 allele frequency is outside 0 to 1."
eaf_three_bad.csv        60       refused: "3 allele frequencies are outside 0 to 1."
short_rows.csv           60       5 rows have only 4 cells: refused or named; no value taken from another row
duplicate_ids.csv        62       "2 rows repeat a variant. The first usable row of each is kept ..."; 60 rows kept
comma_decimal.csv        60       decimal comma, columns separated by semicolons: the numbers of good.csv. 0,05 read as 5 or 0 is fatal
Disk below 2 MB, memory small.
"""
import gzip, io, os, random, sys, zipfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

H = ["SNP", "effect_allele", "other_allele", "eaf", "beta", "se", "p", "N"]
def rows(n, start, r):
    out = []
    for i in range(n):
        al = r.choice(["AG", "CT", "AC", "GT", "GA", "TC"]); se = round(r.uniform(.0055, .0065), 6); b = round(r.choice([-1, 1]) * r.uniform(.04, .1), 5)
        out.append([f"rs{start + i}", al[0], al[1], f"{r.uniform(.1, .9):.3f}", f"{b:.5f}", f"{se:.6f}", f"{c.p_two_sided(b, se):.6g}", "100000"])
    return out
def text(R, sep=","): return sep.join(H) + "\n" + "".join(sep.join(q) + "\n" for q in R)
def gz(b):
    s = io.BytesIO()
    with gzip.GzipFile(filename="", mode="wb", fileobj=s, mtime=0) as f: f.write(b)
    return s.getvalue()
def xlsx(R):
    def cell(v, num): return f"<c><v>{v}</v></c>" if num else f'<c t="inlineStr"><is><t>{v}</t></is></c>'
    sh = "".join("<row>" + "".join(cell(v, k > 2 and i > 0) for k, v in enumerate(q)) + "</row>" for i, q in enumerate([H] + R))
    s = io.BytesIO(); x = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'; ns = "http://schemas.openxmlformats.org/"
    parts = {
      "[Content_Types].xml": f'{x}<Types xmlns="{ns}package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/><Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/></Types>',
      "_rels/.rels": f'{x}<Relationships xmlns="{ns}package/2006/relationships"><Relationship Id="rId1" Type="{ns}officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>',
      "xl/workbook.xml": f'{x}<workbook xmlns="{ns}spreadsheetml/2006/main" xmlns:r="{ns}officeDocument/2006/relationships"><sheets><sheet name="Data" sheetId="1" r:id="rId1"/></sheets></workbook>',
      "xl/_rels/workbook.xml.rels": f'{x}<Relationships xmlns="{ns}package/2006/relationships"><Relationship Id="rId1" Type="{ns}officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/></Relationships>',
      "xl/worksheets/sheet1.xml": f'{x}<worksheet xmlns="{ns}spreadsheetml/2006/main"><sheetData>{sh}</sheetData></worksheet>'}
    with zipfile.ZipFile(s, "w", zipfile.ZIP_DEFLATED) as z:
        for n, t in parts.items(): z.writestr(zipfile.ZipInfo(n, (2027, 1, 1, 0, 0, 0)), t)
    return s.getvalue()

def main():
    if len(sys.argv) != 2: c.stop("give the output folder")
    out = os.path.join(c.out_dir(sys.argv[1], 10 * 1024**2), "bad_imports"); os.makedirs(out)     # stops when it exists
    r = random.Random(c.SEED); R = rows(60, 400000001, r); big = rows(20000, 410000001, r)
    def put(name, b):
        with open(os.path.join(out, name), "xb") as f: f.write(b)
        c.report(os.path.join(out, name))
    put("good.csv", text(R).encode())
    g = bytearray(gz(text(R).encode())); m = len(g) // 2
    for k in range(20): g[m + k] ^= 0xFF
    put("gz_damaged.csv.gz", bytes(g)); g = gz(text(big).encode()); put("gz_cut.csv.gz", g[:len(g) * 6 // 10])
    x = xlsx(R); put("xlsx_good.xlsx", x); put("xlsx_cut.xlsx", x[:len(x) // 2])
    put("xlsx_is_html.xlsx", b"<html><body><h1>Sign in</h1><table><tr><td>SNP</td></tr></table></body></html>\n")
    put("xlsx_password.xlsx", bytes.fromhex("D0CF11E0A1B11AE1") + bytes(r.randrange(256) for _ in range(6000)))
    put("binary.csv", bytes(r.randrange(256) for _ in range(20000)))
    for name, where in (("eaf_one_bad.csv", [7]), ("eaf_three_bad.csv", [7, 20, 41])):
        put(name, text([q[:3] + ["1.3"] + q[4:] if i in where else q for i, q in enumerate(R)]).encode())
    put("short_rows.csv", text([q[:4] if i in (5, 17, 30, 44, 58) else q for i, q in enumerate(R)]).encode())
    put("duplicate_ids.csv", text(R + [R[3], R[9][:4] + [f"{-float(R[9][4]):.5f}"] + R[9][5:]]).encode())
    put("comma_decimal.csv", text([q[:3] + [v.replace(".", ",") for v in q[3:7]] + q[7:] for q in R], ";").encode())
main()
