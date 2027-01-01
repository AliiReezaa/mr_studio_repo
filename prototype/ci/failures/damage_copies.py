#!/usr/bin/env python3
"""UNTESTED draft, never run.
Copies a TEST folder once per kind of damage and damages ONE file in each copy. The source is only read. For group I, J6, C15, F15.

  python3 -I damage_copies.py OUT --source TEST_STUDIES_FOLDER --file "RELATIVE/PATH" [--kinds cut,empty,random,text,byte]

--file may hold * ; the first match in sorted order is used. Close the app first (a database in use cannot be copied whole).
Kinds: cut (first half only) | empty (0 bytes) | random (100 bytes in the middle replaced) | text (one sentence instead of the file)
       byte (one byte in the middle changed) | digit (one digit after the first decimal point of the 2nd line of a CSV changed)
       delete (file removed) | zero (a NEW file of 0 bytes at this path; it must not exist yet)
Result OUT/damaged/<short name of the file>_<kind>/<copy of the source>; start the app with MRGUI_STUDIES_DIR on that copy.

Examples of --file and the test that names the expected result:
  "STUDY/.engine/project.sqlite"                     I4   cut,empty,random,text,byte
  "STUDY/.engine/project.sqlite-wal"                 I5   delete,cut
  "STUDY/.engine/blobs/*/*"                          I6   byte: "failed its integrity check"
  "STUDY/03_pairs/*/04_tables/*.csv"                 I7   digit: the check of the files must say "modified"
  "Data library/X60/recipe.json"                     I2   cut,empty,random,text: the dataset is named as not readable
  "Data library/X60/standardised.parquet"            I3, I17   cut,empty,random,byte
  "Data library/X60/.scale_swap"                     I18  zero
For settings.json give the config folder as --source and "settings.json" as --file (I1); start with MRGUI_CONFIG_DIR on the copy.
Rows: no new data. Disk: size of the source times the number of kinds. Memory: the damaged file is read whole (stops above 200 MB).
"""
import argparse, glob, os, random, re, shutil, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

KINDS = ["cut", "empty", "random", "text", "byte", "digit", "delete", "zero"]
def damage(path, kind, r):
    if kind == "zero":
        open(path, "xb").close(); return
    if kind == "delete":
        os.remove(path); return
    if os.path.getsize(path) > 200 * 1024**2: c.stop("the file is above 200 MB: " + path)
    with open(path, "rb") as f: b = bytearray(f.read())
    m = len(b) // 2; old = bytes(b)
    if kind == "cut": b = b[:m]
    elif kind == "empty": b = bytearray()
    elif kind == "text": b = bytearray(b"This is not the file you expect.\n")
    elif kind == "random":
        for k in range(m, min(m + 100, len(b))): b[k] = r.randrange(256)
    elif kind == "byte":
        if b: b[m] ^= 0x01
    elif kind == "digit":
        nl = old.find(b"\n"); q = re.search(rb"\.(\d)", old[nl + 1:])
        if nl < 0 or not q: c.stop("no number with a decimal point in the 2nd line: " + path)
        k = nl + 1 + q.start(1); b[k] = ord(str((int(chr(b[k])) + 1) % 10))
    if bytes(b) == old: c.stop(f"the damage '{kind}' changed nothing in {path}")
    os.chmod(path, 0o644)
    with open(path, "wb") as f: f.write(b)

def main():
    a = argparse.ArgumentParser(); a.add_argument("out"); a.add_argument("--source", required=True); a.add_argument("--file", required=True); a.add_argument("--kinds", default="cut,empty,random,text,byte")
    a = a.parse_args(); c.refuse_real_studies(a.source); src = os.path.realpath(os.path.expanduser(a.source))
    if not os.path.isdir(src): c.stop("no such folder: " + src)
    if os.path.isabs(a.file) or ".." in a.file.split("/"): c.stop("--file must be a path inside --source")
    kinds = a.kinds.split(",")
    if set(kinds) - set(KINDS): c.stop("unknown kind; known: " + ", ".join(KINDS))
    if "zero" in kinds: rel = a.file
    else:
        hit = sorted(p for p in glob.glob(os.path.join(glob.escape(src), a.file)) if os.path.isfile(p))
        if not hit: c.stop("no file matches " + a.file)
        rel = os.path.relpath(hit[0], src)
    size = sum(os.path.getsize(os.path.join(d, f)) for d, _, F in os.walk(src) for f in F if not os.path.islink(os.path.join(d, f)))
    if (os.path.realpath(os.path.expanduser(a.out)) + os.sep).startswith(src + os.sep): c.stop("the output folder must not be inside the source")
    out = c.out_dir(a.out, size * len(kinds))
    r = random.Random(c.SEED); tag = re.sub(r"[^A-Za-z0-9]+", "_", os.path.basename(rel)).strip("_")
    for k in kinds:
        dst = os.path.join(out, "damaged", f"{tag}_{k}", os.path.basename(src))
        shutil.copytree(src, dst, symlinks=True)                     # stops when the copy exists already
        p = os.path.join(dst, rel); before = c.sha256(p) if os.path.exists(p) else "(not there)"
        damage(p, k, r); print(f"{k:7} before {before}")
        if os.path.exists(p): c.report(p)
        else: print("        removed:", p)
main()
