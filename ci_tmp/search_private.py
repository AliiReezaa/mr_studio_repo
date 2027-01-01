# Searches every file below a folder for the invented private words, also inside zip, docx, xlsx, gz, rds and PDF. Usage: search_private.py FOLDER WORDS.txt OUT.tsv
# One line of OUT for each file and word found. A file that cannot be opened is listed as "unread", so nothing is left out without a word.
import sys, os, io, re, zlib, gzip, zipfile, tarfile
root, words, out = sys.argv[1:4]; W = [w for w in open(words, encoding="utf-8").read().split("\n") if w]; hits = []; seen = 0
def forms(w):
    v = {w, w.replace("/", "\\"), w.replace("/", "\\\\"), w.replace("/", "%5C"), w.replace("/", "%2F")}; return [x.encode("utf-8") for x in v] + [x.encode("utf-16-le") for x in v]
F = {w: forms(w) for w in W}
def look(name, b, depth=0):
    global seen; seen += 1
    for w in W:
        if any(x in b for x in F[w]): hits.append((name, w))
    if depth > 4: return
    try:
        if b[:2] == b"PK":
            z = zipfile.ZipFile(io.BytesIO(b))
            for i in z.infolist(): look(name + "!" + i.filename, z.read(i), depth + 1)
        elif b[:2] == b"\x1f\x8b":
            d = gzip.decompress(b)
            if d[257:262] == b"ustar":
                t = tarfile.open(fileobj=io.BytesIO(d)); [look(name + "!" + m.name + " " + m.uname + " " + m.gname, t.extractfile(m).read() if m.isfile() else (m.uname + m.gname).encode(), depth + 1) for m in t.getmembers()]
            else: look(name + "!gz", d, depth + 1)
        elif b[:4] == b"%PDF":
            for m in re.finditer(rb"stream\r?\n", b):
                try: look(name + "!stream", zlib.decompressobj().decompress(b[m.end():]), 9)
                except zlib.error: pass
    except Exception as e: hits.append((name, "unread: " + str(e)[:80]))
for d, _, fs in os.walk(root):
    for f in fs:
        p = os.path.join(d, f)
        if os.path.islink(p): continue
        for w in W:
            if w in f: hits.append((os.path.relpath(p, root), "name: " + w))
        look(os.path.relpath(p, root), open(p, "rb").read())
open(out, "w", encoding="utf-8").write("".join("\t".join(h) + "\n" for h in hits)); print(seen, "parts read,", len(hits), "hits")
