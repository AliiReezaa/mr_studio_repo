#!/usr/bin/env python3
"""UNTESTED draft, never run.
Fills a SMALL TEST VOLUME (a disk image) until a wanted number of bytes is free, and empties it again (group C).
A disk image must be made and attached first (see README.md; needs permission). It never fills a working disk: it stops when the
volume holds the home folder or the system, is larger than 4 GB, or is not the top folder of a mounted volume.

  python3 -I fill_disk.py MOUNT --leave-kb 1024        fills (ballast files BALLAST_*.bin in MOUNT/p8_ballast)
  python3 -I fill_disk.py MOUNT --release              removes only these ballast files

Expected: "free now" is at most --leave-kb plus 1 MB (APFS keeps some room for itself, so 0 is not exact; repeat if needed).
Rows: none. Disk: fills the test volume. Memory: 1 MB. The content is zeros (the seed plays no part).
"""
import argparse, os, shutil, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

def main():
    a = argparse.ArgumentParser(); a.add_argument("mount"); a.add_argument("--leave-kb", type=int, default=1024); a.add_argument("--release", action="store_true")
    a = a.parse_args(); c.refuse_real_studies(a.mount); m = os.path.realpath(a.mount)
    if not os.path.ismount(m): c.stop("this is not the top folder of a mounted volume: " + m)
    work = (os.path.expanduser("~"), os.path.abspath(os.sep), os.path.dirname(os.path.abspath(__file__)))
    if os.stat(m).st_dev in {os.stat(p).st_dev for p in work}: c.stop("this is a working disk, not a test volume")
    total = shutil.disk_usage(m).total
    if total > 4 * 1024**3: c.stop(f"the volume has {total/1e9:.1f} GB; only test volumes up to 4 GB are filled")
    d = os.path.join(m, "p8_ballast")
    if a.release:
        for f in sorted(os.listdir(d)) if os.path.isdir(d) else []:
            if f.startswith("BALLAST_") and f.endswith(".bin"): os.remove(os.path.join(d, f))
        print("free now:", f"{shutil.disk_usage(m).free:,} bytes"); return
    os.makedirs(d, exist_ok=True); leave = a.leave_kb * 1024; n = len(os.listdir(d))
    with open(os.path.join(d, f"BALLAST_{n:03d}.bin"), "xb", buffering=0) as f:
        while True:
            free = shutil.disk_usage(m).free - leave
            if free <= 0: break
            try: f.write(b"\0" * min(c.PIECE, max(free, 512))); os.fsync(f.fileno())
            except OSError as e: print("the volume is full:", e); break
    print("free now:", f"{shutil.disk_usage(m).free:,} bytes")
main()
