"""Check the licences of the Rust crates of the desktop shell (Round 119, I-169).

The source archive published with each installer covers the GPL and LGPL components of the R runtime and PLINK. The shell is
built from the crates in prototype/shell/Cargo.lock, under their own licences; this check makes sure none of them is under a GPL,
LGPL or AGPL licence only (a choice such as "MIT OR LGPL-2.1" is fine: MR Studio uses the permissive one). It fails if one is.
Crates that give a licence file instead of an SPDX expression are listed for review.

Usage: cargo metadata --format-version 1 --locked | python check_crate_licences.py
"""
import json
import re
import sys

COPYLEFT = re.compile(r"\b(A|L)?GPL", re.I)


def only_copyleft(expr):
    """True if every alternative of an SPDX expression (split on OR at the top level) names a GPL licence."""
    alts, depth, cur = [], 0, ""
    for tok in re.split(r"(\(|\)|\s+OR\s+|/)", expr):
        if tok == "(":
            depth += 1
        elif tok == ")":
            depth -= 1
        if tok and (re.fullmatch(r"\s+OR\s+", tok) or tok == "/") and depth == 0:
            alts.append(cur)
            cur = ""
        else:
            cur += tok or ""
    alts.append(cur)
    return all(COPYLEFT.search(a) for a in alts if a.strip())


def main():
    meta = json.load(sys.stdin)
    bad, review = [], []
    for p in meta.get("packages", []):
        lic = p.get("license") or ""
        if not lic:
            review.append(f"{p['name']} {p['version']}: licence file {p.get('license_file') or '(none given)'}")
        elif only_copyleft(lic):
            bad.append(f"{p['name']} {p['version']}: {lic}")
    print(f"{len(meta.get('packages', []))} crates checked")
    if review:
        print("Crates with a licence file instead of an SPDX expression (review):\n  " + "\n  ".join(review))
    if bad:
        print("Crates under a GPL, LGPL or AGPL licence only:\n  " + "\n  ".join(bad))
        sys.exit(1)


if __name__ == "__main__":
    main()
