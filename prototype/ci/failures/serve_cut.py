#!/usr/bin/env python3
"""UNTESTED with the app. A small web server on this computer (127.0.0.1 only) that fails in the middle of a download. Started by run_download.R.

  python3 -I serve_cut.py WORK        (WORK = a folder that exists; the files below must not be there yet)

It makes served.vcf.gz (invented GWAS-VCF, 150,000 variants, about 5 MB), writes served.json (rows, bytes, sha256, sum of the effects, and how
many bytes the cut answers send) and at last port.txt. The file case.txt is read at every request; its first word is the case. A new text in
case.txt starts the counting of the requests again. Every request is one line of requests.txt: case, number, first byte asked for (-1 = no Range), status, bytes sent.
  ok        the whole file, or the part that was asked for (206)
  cut       request 1: half of the file, then the connection is closed; after it as ok
  cut503    request 1 as cut; after it always 503
  cut403    request 1 as cut; after it always 403 (the link has expired)
  norange   request 1 as cut; after it the whole file with 200, also when only a part was asked for
  page      request 1: a small HTML page with status 200; after it as ok
  cut401    request 1: cut so that the number of missing bytes ends with 401; after it as ok
It ends by itself when the file stop.txt is there, and after 40 minutes at the latest. Exit codes: 0 ended, 2 stopped before the start.
"""
import gzip, hashlib, json, math, os, random, re, socket, sys, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

ROWS = 150000
PAGE = b"<!DOCTYPE html>\n<html><body>Please sign in to use this connection.</body></html>\n"
TEXT = {200: "OK", 206: "Partial Content", 403: "Forbidden", 503: "Service Unavailable"}

def vcf():
    """the text of the file, and the sum of the effects"""
    r = random.Random(c.SEED); L = ["##fileformat=VCFv4.2", "##contig=<ID=1,length=249250621,assembly=HG19/GRCh37>", f"##SAMPLE=<ID=sim,TotalVariants={ROWS},StudyType=Continuous>",
         "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\tsim"]; total = 0
    for i in range(ROWS):
        ch, k = i * 22 // ROWS + 1, i; se = r.randint(5000, 20000); b = max(-90000, min(90000, round(r.gauss(0, se)))); total += b
        lp = -math.log10(max(math.erfc(abs(b / se) / math.sqrt(2)), 1e-300)); rs = f"rs{700000000 + k}"; ref, alt = r.choice(("AG", "CT", "AC", "GT", "GA", "TC"))
        L.append(f"{ch}\t{10000 + (i % 6819) * 4000 + r.randint(0, 3999)}\t{rs}\t{ref}\t{alt}\t.\tPASS\t.\tES:SE:LP:AF:SS:ID\t{b / 1e6:.6f}:{se / 1e6:.6f}:{lp:.4f}:{r.uniform(.05, .95):.4f}:250000:{rs}")
    return ("\n".join(L) + "\n").encode("ascii"), total / 1e6

def cuts(size):
    """bytes sent by the cut answers: half (the missing number holds no 401 and no 403), and the one whose missing number ends with 401"""
    half = size // 2
    while re.search("40[13]", str(size - half)): half += 1
    left = size // 2 - (size // 2) % 1000 + 401
    return half, size - left

def answer(case, n, start, data, half, end401):
    """status, head and body of the answer to request n of this case; `start` = first byte asked for, -1 = the whole file"""
    size = len(data); name = case
    if n > 1:
        if case == "cut503": return reply(503, b"", 0)
        if case == "cut403": return reply(403, b"", 0)
        name = "norange" if case == "norange" else "ok"
    elif case == "page": return reply(200, PAGE, len(PAGE), kind="text/html")
    if name == "ok" and start >= 0: return reply(206, data[start:], size - start, f"Content-Range: bytes {start}-{size - 1}/{size}\r\n")
    sent = half if n == 1 and case in ("cut", "cut503", "cut403", "norange") else end401 if n == 1 and case == "cut401" else size
    return reply(200, data[:sent], size)

def reply(status, body, length, more="", kind="application/octet-stream"):
    return status, f"HTTP/1.1 {status} {TEXT[status]}\r\nContent-Type: {kind}\r\nContent-Length: {length}\r\n{more}Connection: close\r\n\r\n".encode("ascii"), body

def first_byte(head):
    m = re.search(rb"(?im)^range:\s*bytes=(\d+)-", head); return int(m.group(1)) if m else -1

def main():
    if len(sys.argv) != 2 or not os.path.isdir(sys.argv[1]): c.stop("give a WORK folder that exists")
    w = lambda n: os.path.join(sys.argv[1], n)
    for n in ("served.vcf.gz", "served.json", "port.txt", "requests.txt", "stop.txt"):
        if os.path.exists(w(n)): c.stop(f"{n} is already in this folder")
    text, total = vcf(); data = gzip.compress(text, 6, mtime=0); half, end401 = cuts(len(data))
    with open(w("served.vcf.gz"), "wb") as f: f.write(data)
    with open(w("served.json"), "w") as f: json.dump(dict(rows=ROWS, bytes=len(data), sha256=hashlib.sha256(data).hexdigest(), sum_beta=round(total, 6), half=half, cut401=end401), f)
    while True:      # a port without 401 or 403 in its number: the app looks for these digits in the text of an error
        s = socket.socket(); s.bind(("127.0.0.1", 0)); port = s.getsockname()[1]
        if not re.search("40[13]", str(port)): break
        s.close()
    s.listen(8); s.settimeout(1)
    with open(w("port.tmp"), "w") as f: f.write(str(port))
    os.replace(w("port.tmp"), w("port.txt")); end = time.time() + 2400; last, n = None, 0
    while time.time() < end and not os.path.exists(w("stop.txt")):
        try: q, _ = s.accept()
        except socket.timeout: continue
        try:
            q.settimeout(20); head = b""
            while b"\r\n\r\n" not in head:
                b = q.recv(4096)
                if not b: break
                head += b
            if not head.startswith(b"GET "): continue
            with open(w("case.txt"), encoding="ascii") as f: case = f.read().strip()
            n = n + 1 if case == last else 1; last = case; start = first_byte(head)
            status, h, body = answer((case.split() or ["ok"])[0], n, start, data, half, end401)
            with open(w("requests.txt"), "a") as f: f.write(f"{case}\t{n}\t{start}\t{status}\t{len(body)}\n")
            q.sendall(h + body); q.shutdown(socket.SHUT_WR)
            while q.recv(4096): pass
        except OSError: pass
        finally: q.close()
    s.close(); return 0

if __name__ == "__main__": sys.exit(main())
