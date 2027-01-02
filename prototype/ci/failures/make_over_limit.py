#!/usr/bin/env python3
"""UNTESTED draft, never run.
Makes a file just above the import limit of 2 x 1024^3 bytes (app.R 5) for test K3.

  python3 -I make_over_limit.py OUT

Expected in the app: a message that names the limit and a way out. To confirm: no such text was found in the page, so the import
screen may wait for ever. The content does not matter, because the app must refuse the file by its size.
Rows: 1 heading and 1,000 good rows; the rest is a hole that APFS does not store (sparse file). Apparent size 2,147,500,000 bytes;
on APFS it takes well under 1 MB. On a disk without sparse files it would take 2.2 GB: the file is then removed again.
Memory: small. Do not copy the file with Finder to another disk (the copy can take the full size).
"""
import os, random, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

SIZE = 2147500000
def main():
    if len(sys.argv) != 2: c.stop("give the output folder")
    out = c.out_dir(sys.argv[1], SIZE); path = os.path.join(out, "OVER_2GB.tsv"); r = random.Random(c.SEED)
    with open(path, "xb") as f:
        f.write(b"SNP\teffect_allele\tother_allele\teaf\tbeta\tse\tp\tN\n")
        for i in range(1000):
            b, se = r.gauss(0, 0.01), r.uniform(0.004, 0.006)
            f.write(f"rs{200000000+i}\tA\tG\t{r.uniform(.1,.9):.3f}\t{b:.6f}\t{se:.6f}\t{c.p_two_sided(b, se):.5g}\t100000\n".encode())
        f.truncate(SIZE)
    used = os.stat(path).st_blocks * 512
    print(f"apparent size {os.path.getsize(path):,} bytes; on disk {used:,} bytes  {path}")
    if used > 100 * 1024**2:
        os.remove(path); c.stop("this disk does not keep sparse files; the file was removed again")
    c.report(path)
main()
