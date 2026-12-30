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
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import time
import urllib.error
import urllib.request
from concurrent.futures import ThreadPoolExecutor

PLINK_SRC = ("https://codeload.github.com/chrchang/plink-ng/tar.gz/665f8a68ffe9f7870c5b1888b2bed44304325aa7",
             "665f8a68ffe9f7870c5b1888b2bed44304325aa7")   # "1.9.0-rc3 -> 1.9.0", 27 Sep 2026: the build pinned in the workflow
# GPL and LGPL ask for the source; MPL (data.table) asks for the source of its files too, so those packages are included as well
# conda-forge packages that repackage an upstream binary: their recipe's source is that binary, so the program's own source is named here
BINARY_REPACKAGED = {"pandoc": ["https://github.com/jgm/pandoc/archive/refs/tags/{v}.tar.gz", "https://hackage.haskell.org/package/pandoc-{v}/pandoc-{v}.tar.gz"]}
COPYLEFT = re.compile(r"\b(A|L)?GPL|GNU (Lesser |Library |Affero )?General Public|\bMPL\b|Mozilla Public", re.I)


def sha256(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for b in iter(lambda: f.read(1 << 20), b""):
            h.update(b)
    return h.hexdigest()


# Round 119 (I-182): build-79 lost two GNU sources (gettext 1.0, libiconv 1.18): the main server failed and the mirror network sent the
# runner to a mirror without the files (HTTP 404). After the main server and the mirror network, three full GNU mirrors are tried;
# the checksum is still required from each.
GNU_MIRRORS = ("https://mirrors.kernel.org/gnu/", "https://mirrors.ocf.berkeley.edu/gnu/", "https://mirror.csclub.uwaterloo.ca/gnu/")


def gnu_alternatives(urls):
    """The recipe's addresses, then for each GNU one (ftp.gnu.org, /gnu/ or /pub/gnu/) the GNU mirror network and the fixed mirrors."""
    out = list(urls)
    for u in urls:
        m = re.match(r"^(?:https?|ftp)://(?:ftp\.gnu\.org/(?:pub/)?gnu/|ftpmirror\.gnu\.org/(?:gnu/)?|(?:mirrors\.kernel\.org|mirrors\.ocf\.berkeley\.edu|mirror\.csclub\.uwaterloo\.ca)/gnu/)(.+)$", u)
        if m:
            out += ["https://ftpmirror.gnu.org/gnu/" + m.group(1)] + [b + m.group(1) for b in GNU_MIRRORS]
    seen = set()
    return [u for u in out if not (u in seen or seen.add(u))]


def fetch(url, dest, tries=3, deadline=300, quiet=False, timeout=60, errors=None, info=None):
    """Download url to dest. A missing file (HTTP 4xx) or a bad URL fails at once, so the next mirror is tried without waiting;
    network errors are retried. One file may take at most deadline seconds, so a server that trickles cannot stall the build.
    timeout is the socket timeout (connect and each read). Returns "checked" when the server gave the length and all of it arrived,
    "unchecked" when it gave none; on failure None when retrying cannot help (HTTP 4xx, a bad URL) and False after network errors.
    With errors (a list), the reason is added to it instead of printed; with info (a dict), the Content-Type is recorded in it."""
    last, permanent = None, False
    for i in range(tries):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": "mr-studio-build"})
            t0 = time.monotonic()
            with urllib.request.urlopen(req, timeout=timeout) as r, open(dest, "wb") as f:
                want, got = r.headers.get("Content-Length"), 0
                if info is not None:
                    info["type"] = r.headers.get("Content-Type")
                for b in iter(lambda: r.read(1 << 20), b""):
                    f.write(b)
                    got += len(b)
                    if time.monotonic() - t0 > deadline:
                        raise TimeoutError(f"slower than {deadline} s")
            if want and want.isdigit() and got != int(want):   # a connection closed early ends the read without an error
                raise IOError(f"got {got} of {want} bytes")
            return "checked" if want and want.isdigit() else "unchecked"
        except urllib.error.HTTPError as e:
            last = e
            if 400 <= e.code < 500 and e.code not in (408, 429):   # 408 and 429 (busy, rate limit) are worth another try
                permanent = True
                break
        except ValueError as e:
            last, permanent = e, True
            break
        except Exception as e:
            last = e
        if i < tries - 1:
            time.sleep(3 * (i + 1))
    if errors is not None:
        errors.append(f"{url} ({last})")
    elif not quiet:
        print(f"  download failed: {url} ({last})")
    return None if permanent else False


def fetch_source(s, dest, quick=20, patient_mirror=60):
    """Round 119 (I-183, I-185): download one source entry (s: urls, sha256, md5) to dest. Every address first gets one quick try
    (quick seconds to connect or read), so a dead host costs seconds while others remain; the addresses that failed with a network
    error (not a missing file) are then tried again with more patience: the recipe's own with the full retries, mirrors once with
    patient_mirror seconds. The same address is fetched again after a checksum mismatch only when the server gave no length (a
    cut-off download); a complete file with another checksum is a different file. Returns the address, the checksum and the reasons
    for the addresses that failed (printed by the caller only when the whole entry fails)."""
    errors, retry = [], []
    urls = cran_mirrors(gnu_alternatives(cran_current_first(s["urls"])))
    for patient in (False, True):
        for u in (urls if not patient else retry):
            own = u in s["urls"]
            for attempt in (1, 2):
                info = {}
                if not patient:
                    res = fetch(u, dest, tries=1, deadline=300 if own else 120, timeout=quick, errors=errors, info=info)
                elif own:
                    res = fetch(u, dest, errors=errors, info=info)
                else:
                    res = fetch(u, dest, tries=1, deadline=120, timeout=patient_mirror, errors=errors, info=info)
                if res is False and not patient:
                    retry.append(u)   # a network error: tried again, with more patience, after all other addresses
                if not res:
                    break
                got = sha256(dest)
                md5 = hashlib.md5(dest.read_bytes()).hexdigest() if s["md5"] else None
                if (s["sha256"] and got != s["sha256"]) or (s["md5"] and md5 != s["md5"]):
                    errors.append(f"{u} (checksum differs for the file received: {dest.stat().st_size} bytes, {info.get('type') or 'no content type'}, try {attempt})")
                    if res == "checked":
                        break
                    continue
                return u, got, errors
    return None, None, errors


def cran_current_first(urls):
    """Round 119 (I-184): conda-forge R recipes list the CRAN Archive link before the current one, and the Archive holds only versions
    that are no longer current, so for a current version the Archive link always failed first (97 lines per build). The current
    link of the same file is tried first; the order is otherwise kept."""
    def archived(u):
        return bool(re.search(r"/src/contrib/Archive/[^/]+/[^/]+$", u))
    return [u for u in urls if not archived(u)] + [u for u in urls if archived(u)]


def cran_mirrors(urls):
    """Round 125: on 30 December the build stopped because digest 0.6.39 gave HTTP 404 at both of the recipe's CRAN addresses,
    while the file was there minutes later: cloud.r-project.org is a content delivery network, and one of its nodes can answer 404
    for a file that exists. A 404 is permanent to the downloader, so that package was recorded as MISSING and the source archive
    was incomplete. Every CRAN address now carries three alternatives of the same file: the CRAN host itself (no CDN), Posit's
    package manager, and the GitHub mirror of CRAN, which tags every version. The order is kept, so nothing changes when the first
    address answers."""
    out = []
    for u in urls:
        out.append(u)
        m = re.search(r"^https?://[^/]+/src/contrib/(?:Archive/[^/]+/)?([^/]+)_([^/]+)\.tar\.gz$", u)
        if not m:
            continue
        pkg, ver = m.group(1), m.group(2)
        for alt in (f"https://cran.r-project.org/src/contrib/{pkg}_{ver}.tar.gz",
                    f"https://cran.r-project.org/src/contrib/Archive/{pkg}/{pkg}_{ver}.tar.gz",
                    f"https://packagemanager.posit.co/cran/latest/src/contrib/{pkg}_{ver}.tar.gz",
                    f"https://github.com/cran/{pkg}/archive/refs/tags/{ver}.tar.gz"):
            if alt not in urls and alt not in out:
                out.append(alt)
    return out


def recipe_only(recipe_dir):
    """True when no recipe file (the package's own or its parent's) has a source key: the package was built only from its recipe files.
    A recipe that names a source that cannot be read is not this case and stays missing."""
    files = [f for f in recipe_dir.rglob("*") if f.is_file() and f.name in ("meta.yaml", "recipe.yaml", "rendered_recipe.yaml")]
    if not files:
        return False
    # an empty list or map (rattler-build writes "finalized_sources: []" for recipe-only packages) is not a source
    pat = re.compile(r"^[ \t]*(-[ \t]*)?(source|finalized_sources|finalized_cache_sources)[ \t]*:(?![ \t]*(\[\]|\{\}|null|~)[ \t]*(#.*)?$)", re.M)
    return not any(pat.search(f.read_text(encoding="utf-8", errors="replace")) for f in files)


def recipe_sources(recipe_dir):
    """The source entries of a rendered conda recipe: list of dicts with urls (alternatives), sha256, md5, git_url, git_rev.
    rattler-build packages keep their recipe.yaml as a template (urls with ${{ version }}) and the filled-in one in
    rendered_recipe.yaml under a top-level "recipe:" key, so that file is read first; conda-build packages keep the rendered meta.yaml."""
    p = recipe_dir / "rendered_recipe.yaml"
    if p.exists():
        rl = p.read_text(encoding="utf-8", errors="replace").splitlines()

        def block(key, indent):
            k = next((i for i, l in enumerate(rl) if l.rstrip() == " " * indent + key + ":"), None)
            if k is None:
                return []
            out = []
            for l in rl[k + 1:]:
                ind = len(l) - len(l.lstrip())
                if l.strip() and (ind < indent or (ind == indent and not l.lstrip().startswith("- "))):
                    break
                out.append(l[indent:])
            return out
        # recipe.source (one package per recipe), else the sources the build used (recipes with several outputs keep them here)
        for body in (block("source", 2), block("finalized_sources", 0), block("finalized_cache_sources", 0)):
            if any(l.strip() for l in body):
                entries = _parse_sources("\n".join(["source:"] + ["  " + l for l in body]))
                if entries:
                    return entries
    for name in ("meta.yaml", "recipe.yaml"):
        p = recipe_dir / name
        if p.exists():
            return _parse_sources(p.read_text(encoding="utf-8", errors="replace"))
    return []


def _parse_sources(text):
    """Source entries of the top-level source: block. A new entry starts at each list item at the block's own indent,
    whatever its first key (conda-build often starts with folder:); deeper "- " lines are mirrors of the url above them."""
    lines = text.splitlines()
    try:
        start = next(i for i, l in enumerate(lines) if re.match(r"^source:\s*$", l))
    except StopIteration:
        return []
    ind = lambda l: len(l) - len(l.lstrip(" "))
    block = []
    for l in lines[start + 1:]:
        if l.strip() and not l.lstrip().startswith("#") and (ind(l) == 0 and not l.startswith("- ")):
            break
        block.append(l)
    first = next((l for l in block if l.strip() and not l.lstrip().startswith("#")), "")
    item_ind = ind(first) if first.lstrip().startswith("- ") else None
    new = lambda: {"urls": [], "sha256": None, "md5": None, "git_url": None, "git_rev": None}
    entries, cur, key = [], None, None
    for l in block:
        s = l.strip()
        if not s or s.startswith("#"):
            continue
        if item_ind is not None and ind(l) == item_ind and s.startswith("- "):
            cur = new()
            entries.append(cur)
            s = s[2:].strip()
        if cur is None:
            cur = new()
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
    sys.stdout.reconfigure(line_buffering=True)   # progress shows in the build log as it happens
    root = f"MR-Studio-sources-{a.system}"
    index, missing, stored = [], [], {}   # stored: SHA-256 -> place in the archive (one upstream source serves several packages)
    comps = conda_components(a.runtime, a.pkgs)
    print(f"{len(comps)} GPL, LGPL or MPL conda-forge packages in the runtime")
    work = pathlib.Path(tempfile.mkdtemp())
    part = pathlib.Path(str(a.out) + ".part")   # renamed to the final name only when complete, so a killed run leaves no archive to publish
    tar = None if a.dry_run else tarfile.open(part, "w:gz", compresslevel=1)   # the sources are compressed already
    try:
        jobs, dups, planned = [], [], set()   # jobs: one per source entry to download; dups: entries whose source an earlier job fetches
        for c in comps:
            tag = f"{c['name']}-{c['version']}"
            srcs = recipe_sources(c["recipe"]) if c["recipe"] else []
            if c["name"] in BINARY_REPACKAGED:
                srcs = [{"urls": [u.format(v=c["version"]) for u in BINARY_REPACKAGED[c["name"]]], "sha256": None, "md5": None, "git_url": None, "git_rev": None}]
            if not srcs and c["recipe"] and recipe_only(c["recipe"]):
                # Round 119 (I-180): built only from its recipe files (wrapper scripts, symlinks, activation scripts, e.g. gfortran),
                # so the recipe folder added below is its complete source
                index.append((tag, c["license"], "", "", f"conda/{tag}/recipe (built only from its recipe files)"))
                print(f"{tag}: built only from its recipe files, which are included", flush=True)
                continue
            if not srcs:
                missing.append(f"{tag}: no source in its recipe ({'no recipe' if not c['recipe'] else c['recipe']})")
                continue
            for k, s in enumerate(srcs):
                if not s["urls"] and not s["git_url"]:
                    missing.append(f"{tag}: a source entry of its recipe has no URL")
                    continue
                if any("{{" in u for u in s["urls"] + [s["git_url"] or ""]):
                    missing.append(f"{tag}: its recipe has an unfilled template in the source URL ({(s['urls'] or [s['git_url']])[0]})")
                    continue
                if s["git_url"] and not s["urls"]:
                    m = re.match(r"https://github\.com/([^/]+/[^/.]+)", s["git_url"])
                    if not (m and s["git_rev"]):
                        missing.append(f"{tag}: git source without a GitHub revision ({s['git_url']})")
                        continue
                    s["urls"] = [f"https://codeload.github.com/{m.group(1)}/tar.gz/{s['git_rev']}"]
                name = re.sub(r"[^A-Za-z0-9._+-]", "_", s["urls"][0].rstrip("/").split("/")[-1]) or f"source{k}"
                if s["sha256"] and s["sha256"] in planned:
                    dups.append((tag, c["license"], s["urls"][0], s["sha256"]))
                    continue
                if s["sha256"]:
                    planned.add(s["sha256"])
                if a.dry_run:
                    index.append((tag, c["license"], s["urls"][0], s["sha256"] or "", f"conda/{tag}/{name}"))
                    if s["sha256"]:
                        stored[s["sha256"]] = f"conda/{tag}/{name}"
                    continue
                jobs.append((c, tag, s, k))

        def get(n_job):
            n, (c, tag, s, k) = n_job
            return fetch_source(s, work / f"{n}")

        multi = {tag for (c, tag, s, k) in jobs if k > 0}

        done_recipes = set()
        with ThreadPoolExecutor(max_workers=6) as pool:
            for n, ((c, tag, s, k), (u, got, errs)) in enumerate(zip(jobs, pool.map(get, enumerate(jobs))), 1):
                # Round 119 (I-186): a package with several sources says which one; failed addresses are printed when the entry fails
                label = f"{tag} (source {k + 1})" if tag in multi else tag
                dest = work / f"{n - 1}"
                if u is None:
                    missing.append(f"{tag}: source not downloaded or checksum differs ({s['urls'][0]})")
                    print(f"[{n}/{len(jobs)}] {label}: MISSING", flush=True)
                    for e in errs:
                        print(f"  download failed: {e}", flush=True)
                else:
                    name = re.sub(r"[^A-Za-z0-9._+-]", "_", u.rstrip("/").split("/")[-1]) or f"source{k}"
                    if not s["sha256"] and got in stored:
                        index.append((tag, c["license"], u, got, stored[got]))
                    else:
                        tar.add(dest, arcname=f"{root}/conda/{tag}/{name}")
                        index.append((tag, c["license"], u, got, f"conda/{tag}/{name}"))
                        stored[got] = f"conda/{tag}/{name}"
                    print(f"[{n}/{len(jobs)}] {label}", flush=True)
                dest.unlink(missing_ok=True)
                if c["recipe"] and tag not in done_recipes:
                    done_recipes.add(tag)
                    add_tree(tar, c["recipe"], f"{root}/conda/{tag}/recipe")
        for tag, lic, u, h in dups:   # after the downloads, so they point to where the file was stored
            index.append((tag, lic, u, h, stored.get(h, "not stored (its first download failed, listed above)")))
        if tar:
            for c in comps:
                tag = f"{c['name']}-{c['version']}"
                if c["recipe"] and tag not in done_recipes:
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
            extra_files = [("MISSING.txt", "Sources that could not be collected for this build:\n" + "\n".join(missing) + "\n")] if missing else []
            for name, body in [("INDEX.tsv", "\n".join(lines) + "\n"), ("README.txt", readme)] + extra_files:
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
    if not a.dry_run:
        os.replace(part, a.out)
        h = sha256(a.out)
        pathlib.Path(str(a.out) + ".sha256").write_text(f"{h}  {a.out.name}\n", encoding="utf-8")
        print(f"{a.out.name}: {a.out.stat().st_size // (1 << 20)} MB, SHA-256 {h}")
    if missing:   # the archive is still written, with MISSING.txt; the build is marked failed at its end (see the workflow)
        print("Sources missing:\n  " + "\n  ".join(missing))
        for m in missing:
            print(f"::warning::source missing: {m}")
        sys.exit(1)


def _renamed(m, name):
    n = tarfile.TarInfo(name)
    n.size, n.mtime, n.mode = m.size, m.mtime, m.mode
    return n


if __name__ == "__main__":
    main()
