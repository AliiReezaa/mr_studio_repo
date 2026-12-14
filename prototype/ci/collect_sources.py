"""Collect the corresponding source of every GPL and LGPL component that an MR Studio installer bundles (Round 119, I-169).

The installer carries binaries of R, R packages, system libraries and PLINK. Their licences (GPL, LGPL) ask that whoever passes
on the binaries also makes the source available. This script builds one archive per installer, published next to it:

- conda-forge packages of the bundled runtime (R itself, CRAN packages, libraries) whose licence names GPL, LGPL or MPL and that
  still have files in the runtime: the upstream source the package was built from (URL and SHA-256 taken from its recipe, the
  download checked against them) and the recipe itself (build scripts and patches), from the package cache;
- the R packages the build installs from pinned GitHub commits (prototype/ci, _pinned/*), as checked out and, for mr.raps,
  as patched by patch_mrraps.py (the patch script is included);
- the source files the build downloads and checks by SHA-256 (CRAN and GitHub archives in the runner's temporary folder);
- PLINK 1.9: the 1.9 folder of chrchang/plink-ng at the commit of the bundled build.

Usage:
  python collect_sources.py --runtime <runtime folder> --pkgs <package cache> --pinned <_pinned folder>
                            --extra <file or folder> ... --system <id> --out <archive.tar.gz> [--dry-run]
--dry-run lists what would be collected (with the source URLs) and downloads nothing.
"""
import argparse
import hashlib
import io
import json
import pathlib
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import time
import urllib.request

PLINK_SRC = ("https://codeload.github.com/chrchang/plink-ng/tar.gz/665f8a68ffe9f7870c5b1888b2bed44304325aa7",
             "665f8a68ffe9f7870c5b1888b2bed44304325aa7")   # "1.9.0-rc3 -> 1.9.0", 27 Sep 2026: the build pinned in the workflow
# GPL and LGPL ask for the source; MPL (data.table) asks for the source of its files too, so those packages are included as well
COPYLEFT = re.compile(r"\b(A|L)?GPL|GNU (Lesser |Library |Affero )?General Public|\bMPL\b|Mozilla Public", re.I)


def sha256(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for b in iter(lambda: f.read(1 << 20), b""):
            h.update(b)
    return h.hexdigest()


def fetch(url, dest, tries=4):
    for i in range(tries):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": "mr-studio-build"})
            with urllib.request.urlopen(req, timeout=120) as r, open(dest, "wb") as f:
                shutil.copyfileobj(r, f)
            return True
        except Exception as e:   # network errors: try again, then report
            last = e
            time.sleep(5 * (i + 1))
    print(f"  download failed: {url} ({last})")
    return False


def recipe_sources(recipe_dir):
    """The source entries of a rendered conda recipe: list of dicts with urls (alternatives), sha256, md5, git_url, git_rev."""
    for name in ("meta.yaml", "recipe.yaml", "rendered_recipe.yaml"):
        p = recipe_dir / name
        if p.exists():
            text = p.read_text(encoding="utf-8", errors="replace")
            break
    else:
        return []
    lines = text.splitlines()
    try:
        start = next(i for i, l in enumerate(lines) if re.match(r"^source:\s*$", l))
    except StopIteration:
        return []
    block = []
    for l in lines[start + 1:]:
        if l and not l[0].isspace() and not l.startswith("#"):
            break
        block.append(l)
    entries, cur, key = [], None, None
    for l in block:
        s = l.strip()
        if not s or s.startswith("#"):
            continue
        m = re.match(r"^-\s+(\w+):\s*(.*)$", s)
        if m and m.group(1) in ("url", "git_url", "path", "git", "sha256", "md5"):
            cur = {"urls": [], "sha256": None, "md5": None, "git_url": None, "git_rev": None}
            entries.append(cur)
            s = f"{m.group(1)}: {m.group(2)}"
        if cur is None:
            cur = {"urls": [], "sha256": None, "md5": None, "git_url": None, "git_rev": None}
            entries.append(cur)
        m = re.match(r"^(\w+):\s*(.*)$", s)
        if m:
            key, val = m.group(1), m.group(2).strip().strip("'\"")
            if key == "url" and val:
                cur["urls"].append(val)
            elif key in ("sha256", "md5") and val:
                cur[key] = val
            elif key in ("git_url", "git"):
                cur["git_url"] = val
            elif key in ("git_rev", "rev", "tag"):
                cur["git_rev"] = val
            continue
        m = re.match(r"^-\s+(\S+)$", s)
        if m and key == "url" and re.match(r"^(https?|ftp|file)://", m.group(1).strip("'\"")):
            cur["urls"].append(m.group(1).strip("'\""))
    return entries   # an entry without a URL is reported as missing by the caller


def conda_components(runtime, pkgs):
    out = []
    for f in sorted((runtime / "conda-meta").glob("*.json")):
        j = json.loads(f.read_text(encoding="utf-8"))
        lic = j.get("license", "") or ""
        if not COPYLEFT.search(lic):
            continue
        files = j.get("files", [])
        if files and not any((runtime / p).exists() for p in files):
            continue   # removed from the runtime (the macOS compiler toolchain): not passed on
        stem = re.sub(r"(\.conda|\.tar\.bz2)$", "", j.get("fn", ""))
        cands = [pathlib.Path(j["extracted_package_dir"])] if j.get("extracted_package_dir") else []
        cands.append(pkgs / stem)
        d = next((c for c in cands if (c / "info").exists()), None)
        out.append({"name": j["name"], "version": j["version"], "build": j.get("build", ""), "license": lic, "pkg": j.get("url", ""),
                    "recipe": (d / "info" / "recipe") if d else None})
    return out


def add_tree(tar, src, arc, exclude=(".git",)):
    for p in sorted(pathlib.Path(src).rglob("*")):
        if any(part in exclude for part in p.relative_to(src).parts) or not p.is_file():
            continue
        tar.add(p, arcname=f"{arc}/{p.relative_to(src).as_posix()}")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--runtime", required=True, type=pathlib.Path)
    ap.add_argument("--pkgs", required=True, type=pathlib.Path)
    ap.add_argument("--pinned", type=pathlib.Path)
    ap.add_argument("--extra", nargs="*", default=[], type=pathlib.Path)
    ap.add_argument("--system", required=True)
    ap.add_argument("--out", required=True, type=pathlib.Path)
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--plink-url", default=PLINK_SRC[0])   # for the tests: a local copy of the plink-ng archive
    a = ap.parse_args()
    root = f"MR-Studio-sources-{a.system}"
    index, missing, stored = [], [], {}   # stored: SHA-256 -> place in the archive (one upstream source serves several packages)
    comps = conda_components(a.runtime, a.pkgs)
    print(f"{len(comps)} GPL, LGPL or MPL conda-forge packages in the runtime")
    work = pathlib.Path(tempfile.mkdtemp())
    tar = None if a.dry_run else tarfile.open(a.out, "w:gz")
    try:
        for c in comps:
            tag = f"{c['name']}-{c['version']}"
            srcs = recipe_sources(c["recipe"]) if c["recipe"] else []
            if not srcs:
                missing.append(f"{tag}: no source in its recipe ({'no recipe' if not c['recipe'] else c['recipe']})")
                continue
            for k, s in enumerate(srcs):
                if not s["urls"] and not s["git_url"]:
                    missing.append(f"{tag}: a source entry of its recipe has no URL")
                    continue
                if s["git_url"] and not s["urls"]:
                    m = re.match(r"https://github\.com/([^/]+/[^/.]+)", s["git_url"])
                    if not (m and s["git_rev"]):
                        missing.append(f"{tag}: git source without a GitHub revision ({s['git_url']})")
                        continue
                    s["urls"] = [f"https://codeload.github.com/{m.group(1)}/tar.gz/{s['git_rev']}"]
                name = re.sub(r"[^A-Za-z0-9._+-]", "_", s["urls"][0].rstrip("/").split("/")[-1]) or f"source{k}"
                if s["sha256"] and s["sha256"] in stored:
                    index.append((tag, c["license"], s["urls"][0], s["sha256"], stored[s["sha256"]]))
                    continue
                if a.dry_run:
                    index.append((tag, c["license"], s["urls"][0], s["sha256"] or "", f"conda/{tag}/{name}"))
                    if s["sha256"]:
                        stored[s["sha256"]] = f"conda/{tag}/{name}"
                    continue
                dest = work / name
                ok = False
                for u in s["urls"]:
                    name = re.sub(r"[^A-Za-z0-9._+-]", "_", u.rstrip("/").split("/")[-1]) or f"source{k}"
                    if fetch(u, dest):
                        got = sha256(dest)
                        md5 = hashlib.md5(dest.read_bytes()).hexdigest() if s["md5"] else None
                        if (s["sha256"] and got != s["sha256"]) or (s["md5"] and md5 != s["md5"]):
                            print(f"  checksum differs for {u}")
                            continue
                        ok = True
                        tar.add(dest, arcname=f"{root}/conda/{tag}/{name}")
                        index.append((tag, c["license"], u, got, f"conda/{tag}/{name}"))
                        stored[got] = f"conda/{tag}/{name}"
                        break
                dest.unlink(missing_ok=True)
                if not ok:
                    missing.append(f"{tag}: source not downloaded or checksum differs ({s['urls'][0]})")
            if tar and c["recipe"]:
                add_tree(tar, c["recipe"], f"{root}/conda/{tag}/recipe")
        if a.pinned and a.pinned.exists():
            for d in sorted(p for p in a.pinned.iterdir() if p.is_dir()):
                rev = subprocess.run(["git", "-C", str(d), "rev-parse", "HEAD"], capture_output=True, text=True).stdout.strip() or "unknown"
                desc = (d / "DESCRIPTION").read_text(encoding="utf-8", errors="replace") if (d / "DESCRIPTION").exists() else ""
                lic = (re.search(r"^License:\s*(.+)$", desc, re.M) or [None, ""])[1]
                index.append((f"{d.name} (GitHub commit {rev})", lic, "", "", f"pinned/{d.name}"))
                if tar:
                    add_tree(tar, d, f"{root}/pinned/{d.name}")
            if tar:
                tar.add(pathlib.Path(__file__).with_name("patch_mrraps.py"), arcname=f"{root}/pinned/patch_mrraps.py")
        for e in a.extra:
            if not e.exists():
                continue
            for p in ([e] if e.is_file() else sorted(q for q in e.rglob("*") if q.is_file())):
                index.append((p.name, "", "", sha256(p), f"downloaded/{p.name}"))
                if tar:
                    tar.add(p, arcname=f"{root}/downloaded/{p.name}")
        url, rev = a.plink_url, PLINK_SRC[1]
        if a.dry_run:
            index.append((f"PLINK 1.9 (plink-ng {rev[:7]})", "GPL-3", url, "", "plink/"))
        else:
            dest = work / "plink-ng.tar.gz"
            if fetch(url, dest):
                with tarfile.open(dest) as src:
                    for m in src.getmembers():
                        parts = m.name.split("/", 1)
                        if len(parts) == 2 and (parts[1].startswith("1.9/") or parts[1] in ("LICENSE", "README.md")) and m.isfile():
                            tar.addfile(m.replace(name=f"{root}/plink/{parts[1]}") if hasattr(m, "replace") else _renamed(m, f"{root}/plink/{parts[1]}"), src.extractfile(m))
                index.append((f"PLINK 1.9 (plink-ng {rev[:7]})", "GPL-3", url, sha256(dest), "plink/"))
            else:
                missing.append("PLINK 1.9: plink-ng source not downloaded")
        lines = ["component\tlicence\tsource URL\tSHA-256 of the downloaded source\tin this archive"] + ["\t".join(r) for r in index]
        readme = (f"Corresponding source of the GPL and LGPL components of the MR Studio installer for {a.system}.\n"
                  "conda/<package>/: the upstream source each conda-forge package was built from, and its recipe (build scripts, patches).\n"
                  "pinned/: R packages installed from pinned GitHub commits; mr.raps as modified by patch_mrraps.py (see THIRD_PARTY_LICENSES.md).\n"
                  "downloaded/: source files the build downloads and checks by SHA-256. plink/: PLINK 1.9 source of the bundled build.\n"
                  "INDEX.tsv lists every component with its licence and origin.\n")
        if tar:
            for name, body in (("INDEX.tsv", "\n".join(lines) + "\n"), ("README.txt", readme)):
                b = body.encode("utf-8")
                ti = tarfile.TarInfo(f"{root}/{name}")
                ti.size, ti.mtime = len(b), int(time.time())
                tar.addfile(ti, io.BytesIO(b))
        else:
            print("\n".join(lines))
    finally:
        if tar:
            tar.close()
        shutil.rmtree(work, ignore_errors=True)
    if missing:
        print("Sources missing:\n  " + "\n  ".join(missing))
        sys.exit(1)
    if not a.dry_run:
        h = sha256(a.out)
        pathlib.Path(str(a.out) + ".sha256").write_text(f"{h}  {a.out.name}\n", encoding="utf-8")
        print(f"{a.out.name}: {a.out.stat().st_size // (1 << 20)} MB, SHA-256 {h}")


def _renamed(m, name):
    n = tarfile.TarInfo(name)
    n.size, n.mtime, n.mode = m.size, m.mtime, m.mode
    return n


if __name__ == "__main__":
    main()
