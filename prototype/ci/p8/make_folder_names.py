#!/usr/bin/env python3
"""UNTESTED draft, never run.
Makes empty folders with difficult names to be used as studies folder, and a list of study names to type (group D, E1, E2).

  python3 -I make_folder_names.py OUT          -> OUT/folders/ and OUT/study_names.txt

Expected in the app
  folders/ok_*            accepted; the sample study runs to the package (D1, D2)
  folders/long_150/...    accepted; the longest path of a finished package is measured with check_after.py --longest (D8)
  folders/long_245/...    "SYS_PATH_TOO_LONG: the path is N characters; choose a shorter study folder or shorter names: ..." (D7)
  folders/cloud_yes/*     refused: "... Choose a folder on this computer that is not synchronised." (E1, E2)
  folders/cloud_gap/*     accepted although such folders are synchronised: known gap, to be noted (E2)
  folders/cloud_no/*      accepted: the name only contains such a word (whole words count)
Rows: none. Disk below 1 MB, memory small. These are empty folders with such names, not real synchronised folders.
"""
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

OK = ["ok_My MR studies (2026)", "ok_Gr\u00f6\u00dfe", "ok_\u9ad4\u91cd", "ok_\u0648\u0632\u0646", "ok_Ali's data", "ok_a&b", "ok_100%", "ok_#1", "ok_[x]", "ok_e\u0301 decomposed"]
YES = ["OneDrive", "onedrive", "Dropbox", "Google Drive", "Box Sync", "Nextcloud", "ownCloud"]
GAP = ["Seafile", "Syncthing", "MEGA", "Tresorit"]
NO = ["Dropboxes of 1990", "my nextclouds"]
NAMES = ["Normal name", "Gr\u00f6\u00dfe and \u9ad4\u91cd", "\u0648\u0632\u0646", "a&b 100% #1", "CON", "NUL", "aux.txt", "  spaces at both ends  ", "...",
         "A" * 59 + " tail after a space at place 60", "B" * 59 + ". tail after a dot at place 60", "case test", "Case Test"]
def deep(base, total):
    """A folder whose whole path has exactly `total` characters."""
    p = base
    while len(p) < total:
        left = total - len(p) - 1                                    # letters that still fit after the next slash
        n = min(40, left)
        if left - n == 1: n -= 1                                     # never leave room for a slash only
        p = os.path.join(p, "L" * n)
    os.makedirs(p); return p
def main():
    if len(sys.argv) != 2: c.stop("give the output folder")
    out = c.out_dir(sys.argv[1], 1024**2); d = os.path.join(out, "folders"); os.makedirs(d)        # stops when it exists
    for n in OK: os.makedirs(os.path.join(d, n))
    for g, L in (("cloud_yes", YES), ("cloud_gap", GAP), ("cloud_no", NO)):
        for i, n in enumerate(L): os.makedirs(os.path.join(d, g, f"{i:02d}", n, "studies"))         # numbered: OneDrive and onedrive are one folder on a Mac
    for t in (150, 245):
        b = os.path.join(d, f"long_{t}")
        if len(b) + 2 > t: c.stop(f"the output folder is too long for the {t}-character test; choose a shorter one")
        p = deep(b, t); print(len(p), "characters:", p)
    for root, D, _ in os.walk(d):
        if not D: print("folder:", root)
    c.write_new(os.path.join(out, "study_names.txt"), "".join(f"[{n}]\n" for n in NAMES))
    print("Type each study name without the square brackets.")
main()
