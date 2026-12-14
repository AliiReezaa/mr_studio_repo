"""Remove the rsnps import from the pinned mr.raps source before it is installed into the bundled runtime (Round 38).

MODIFICATION NOTICE (GNU GPL version 3, section 5a): MR Studio bundles a modified copy of mr.raps (Qingyuan Zhao, GPL-3 as its DESCRIPTION states,
https://github.com/qingyuanzhao/mr.raps, commit dd79b5bd74d10b699503cdd226d70c726f11c796). Modified on 17 November 2026 by
this script: "rsnps" is removed from Imports and Remotes in DESCRIPTION and "import(rsnps)" from NAMESPACE. Nothing else changes.
The script also writes this notice into the package (DESCRIPTION field "Modification" and inst/MODIFIED_BY_MR_STUDIO.txt, installed
with it). The modified source is in the source archive published next to each installer (THIRD_PARTY_LICENSES.md).

mr.raps imports rsnps only for the optional online annotation of its own scatter plot
(mr.raps.scatterplot with annotate = TRUE, which queries NCBI). MR Studio never calls it.
rsnps cannot be installed from conda-forge on Apple silicon (its dependency RJSONIO has no
osx-arm64 build), so the import is removed on every system alike. The estimator code is unchanged.
Usage: python patch_mrraps.py <mr.raps source folder>
"""
import pathlib
import re
import sys

src = pathlib.Path(sys.argv[1])
desc = (src / "DESCRIPTION").read_text(encoding="utf-8")
new = re.sub(r"\n[ \t]*rsnps,", "", desc)
new = re.sub(r"\nRemotes:\n[ \t]*ropensci/rsnps[ \t]*", "", new)
ns = (src / "NAMESPACE").read_text(encoding="utf-8")
new_ns = ns.replace("import(rsnps)\n", "")
if new == desc or new_ns == ns or "rsnps" in new or "rsnps" in new_ns:
    sys.exit("patch_mrraps: the rsnps import was not found as expected; check the pinned mr.raps source")
NOTICE = ("This copy of mr.raps was modified by MR Studio on 17 November 2026 (prototype/ci/patch_mrraps.py): rsnps is removed "
          "from Imports and Remotes in DESCRIPTION and import(rsnps) from NAMESPACE, because rsnps is used only by the optional online "
          "annotation of mr.raps.scatterplot, which MR Studio never calls, and cannot be installed on Apple silicon. The estimator code "
          "is unchanged. Original: https://github.com/qingyuanzhao/mr.raps, commit dd79b5bd74d10b699503cdd226d70c726f11c796.")
new = new.rstrip("\n") + "\nModification: " + NOTICE + "\n"
(src / "inst").mkdir(exist_ok=True)
(src / "inst" / "MODIFIED_BY_MR_STUDIO.txt").write_text(NOTICE + "\n", encoding="utf-8")
(src / "DESCRIPTION").write_text(new, encoding="utf-8")
(src / "NAMESPACE").write_text(new_ns, encoding="utf-8")
print("patch_mrraps: rsnps import removed (used only by the optional plot annotation)")
