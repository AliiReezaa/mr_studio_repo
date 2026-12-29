#!/usr/bin/env python3
"""Make a conda-built macOS runtime relocatable.

conda writes the build prefix into some Mach-O load commands (for example
libncurses.6.dylib -> /<build prefix>/lib/libtinfo.6.dylib). After the runtime
folder is moved, or installed inside an app bundle, those absolute paths no
longer exist and the program aborts. This script rewrites every load command,
install name and rpath that starts with the build prefix to a path relative to
the file itself (@loader_path/...), then re-signs each changed file ad hoc
(required on Apple Silicon).

It also makes R's own launcher script (lib/R/bin/R) and etc/ldpaths relocatable. conda
writes the build prefix into them as plain text; `R CMD INSTALL`, `Rscript` and `R CMD`
start R through that launcher, so it must find its own folder wherever the runtime lives
(including a folder whose name contains a space, such as /Applications/MR Studio.app).

etc/Renviron and etc/Makeconf are rewritten too (relative to R_HOME), so no text file of R itself names
the build folder.

Run it again, with OLD_PREFIX and NEW_PREFIX both the runtime folder, after the last change to the runtime
(Round 119, I-224): build 80 installed the Fortran compiler after the first run, the solver replaced r-base,
and the reinstalled launcher named the build folder again, so every background job of the installed app
failed ("ldpaths: No such file or directory").

Usage: relocate_macos.py OLD_PREFIX NEW_PREFIX
  OLD_PREFIX  the folder the runtime was built in (as it appears in otool -L)
  NEW_PREFIX  the folder the runtime lives in now
Exit code 1 if any reference to OLD_PREFIX remains in a Mach-O file.
"""
import mmap
import os
import re
import subprocess
import sys

MAGICS = {b"\xcf\xfa\xed\xfe", b"\xce\xfa\xed\xfe", b"\xca\xfe\xba\xbe", b"\xbe\xba\xfe\xca"}


def run(cmd):
    return subprocess.run(cmd, capture_output=True, text=True)


def is_macho(path):
    try:
        with open(path, "rb") as fh:
            return fh.read(4) in MAGICS
    except OSError:
        return False


def mentions(path, needle):
    try:
        if os.path.getsize(path) == 0:
            return False
        with open(path, "rb") as fh, mmap.mmap(fh.fileno(), 0, access=mmap.ACCESS_READ) as mm:
            return mm.find(needle) != -1
    except (OSError, ValueError):
        return False


def deps_and_id(path):
    res = run(["otool", "-L", path])
    if res.returncode != 0:
        return None, None
    lines = res.stdout.splitlines()[1:]
    deps = [ln.strip().split(" (")[0] for ln in lines if ln.strip()]
    res_id = run(["otool", "-D", path])
    ident = None
    if res_id.returncode == 0:
        out = res_id.stdout.strip().splitlines()
        if len(out) >= 2:
            ident = out[1].strip()
    return deps, ident


def rpaths(path):
    res = run(["otool", "-l", path])
    if res.returncode != 0:
        return []
    return re.findall(r"cmd LC_RPATH\n\s+cmdsize \d+\n\s+path (.+?) \(offset \d+\)", res.stdout)


LAUNCHER_HEAD = """# --- MR Studio: relocatable launcher. The install prefix is derived from this file's own location.
MRGUI_SELF="$0"
while [ -L "$MRGUI_SELF" ]; do
  MRGUI_LINK="$(readlink "$MRGUI_SELF")"
  case "$MRGUI_LINK" in /*) MRGUI_SELF="$MRGUI_LINK" ;; *) MRGUI_SELF="$(dirname "$MRGUI_SELF")/$MRGUI_LINK" ;; esac
done
MRGUI_PREFIX="$(cd "$(dirname "$MRGUI_SELF")/../../.." && pwd -P)"
"""


def relocate_text_files(old, new):
    """Rewrite the build prefix in R's launcher script and etc/ldpaths. Returns a list of problems."""
    problems = []
    r_home = os.path.join(new, "lib", "R")
    launcher = os.path.join(r_home, "bin", "R")
    if os.path.isfile(launcher):
        text = open(launcher, encoding="utf-8").read()
        if "MRGUI_PREFIX" not in text:
            lines = text.split("\n", 1)           # keep the #! line first
            body = lines[1].replace(old, "${MRGUI_PREFIX}")
            # the launcher uses ${SED} unquoted, which breaks when the folder name has a space
            # (for example /Applications/MR Studio.app); the system sed is always present
            body = body.replace("SED=${MRGUI_PREFIX}/bin/sed", "SED=sed")
            text = lines[0] + "\n" + LAUNCHER_HEAD + body
            open(launcher, "w", encoding="utf-8").write(text)
        elif old in text:
            # Round 119 (I-235): the header is already there but a later reinstall (or the prefix passed first) left `old` in the
            # body; rewrite it too, so running this twice in any order gives the same relocatable launcher
            i = text.index(LAUNCHER_HEAD) + len(LAUNCHER_HEAD) if LAUNCHER_HEAD in text else 0
            body = text[i:].replace(old, "${MRGUI_PREFIX}").replace("SED=${MRGUI_PREFIX}/bin/sed", "SED=sed")
            open(launcher, "w", encoding="utf-8").write(text[:i] + body)
        if old in open(launcher, encoding="utf-8").read():
            problems.append(launcher)
    # etc/ldpaths is a shell script and etc/Renviron is read by R, and both expand ${R_HOME}; Makeconf is read by make, which
    # expands $(R_HOME) (Round 119, I-224: Renviron and Makeconf added)
    for name, home in (("ldpaths", "${R_HOME}"), ("Renviron", "${R_HOME}"), ("Makeconf", "$(R_HOME)")):
        path = os.path.join(r_home, "etc", name)
        if not os.path.isfile(path):
            continue
        text = open(path, encoding="utf-8").read()
        if name == "Renviron":
            # Round 119 (I-235): R does not expand ${R_HOME} inside a quoted default such as R_BZIPCMD=${R_BZIPCMD-'<prefix>/bin/bzip2'},
            # so a rewritten path would stay literal. A default naming a build folder becomes the plain tool name, found on PATH.
            # (also a default an earlier version of this script had rewritten to '${R_HOME}/...', which stayed literal)
            text = re.sub(r"'((?:/|\$\{R_HOME\})[^']*)'", lambda m: "'" + os.path.basename(m.group(1)) + "'" if (old in m.group(1) or "/Users/runner/" in m.group(1) or "conda-bld" in m.group(1) or m.group(1).startswith("${R_HOME}")) else m.group(0), text)
        text = text.replace(old + "/lib/R", home).replace(old, home + "/../..")
        if name == "Makeconf":
            # Makeconf's first line defines R_HOME itself; rewritten it reads R_HOME=$(R_HOME), which make refuses as a
            # recursive variable (build-81, macOS arm64: mixtools would not compile). R CMD always exports R_HOME, so the line goes.
            text = re.sub(r"(?m)^R_HOME[ \t]*=[ \t]*\$\(R_HOME\)[ \t]*\n?", "", text)
        open(path, "w", encoding="utf-8").write(text)
        if old in text:
            problems.append(path)
    # Round 119 (I-234): bin/R at the top of the runtime is a second copy of the launcher; its own location is one folder higher, so
    # it cannot share the relative header. It becomes a wrapper that runs lib/R/bin/R.
    top = os.path.join(new, "bin", "R")
    if os.path.isfile(top) and not os.path.islink(top):
        with open(top, "rb") as fh:
            head = fh.read(4096)
        if head.startswith(b"#!") and (old.encode() in head or b"MRGUI_PREFIX" in head or b"Shell wrapper for R" in head):
            with open(top, "w", encoding="utf-8") as fh:
                fh.write('#!/bin/sh\n# MR Studio: runs R\'s own launcher, which finds its folder wherever the runtime lives.\n'
                         'exec "$(cd "$(dirname "$0")/.." && pwd -P)/lib/R/bin/R" "$@"\n')
    # Round 125 (I-516): Rscript is a compiled front-end, not a script, so the rewriting above never reached it. It holds the build
    # machine's R_HOME and runs "<that folder>/bin/R", which exists on no other computer, so every call ended in
    # "Rscript execution error: No such file or directory". It reads the folder from the RHOME variable when that is set, so each
    # copy becomes a small wrapper that sets RHOME from its own location and runs the front-end, kept beside it as Rscript.bin.
    for rel, up in (("lib/R/bin/Rscript", ".."), ("bin/Rscript", "../lib/R")):
        rs = os.path.join(new, *rel.split("/"))
        if not os.path.isfile(rs) or os.path.islink(rs):
            continue
        with open(rs, "rb") as fh:
            head = fh.read(2)
        if head == b"#!":
            continue   # already a wrapper (this script run twice on one runtime)
        binary = os.path.join(os.path.dirname(rs), "Rscript.bin")
        os.replace(rs, binary)
        with open(rs, "w", encoding="utf-8") as fh:
            fh.write('#!/bin/sh\n'
                     '# MR Studio: Rscript has the build machine\'s R_HOME compiled in; RHOME points it at this runtime.\n'
                     'RHOME="$(cd "$(dirname "$0")/%s" && pwd -P)"; export RHOME\n'
                     '# Round 125: libcurl and OpenSSL also hold the build machine\'s certificate file, so an HTTPS call from a\n'
                     '# script run through this front-end fails with "error adding trust anchors". The runtime ships its own.\n'
                     'if [ -z "$CURL_CA_BUNDLE" ] && [ -f "$RHOME/../../ssl/cacert.pem" ]; then\n'
                     '  CURL_CA_BUNDLE="$(cd "$RHOME/../../ssl" && pwd -P)/cacert.pem"; export CURL_CA_BUNDLE\n'
                     '  [ -z "$SSL_CERT_FILE" ] && { SSL_CERT_FILE="$CURL_CA_BUNDLE"; export SSL_CERT_FILE; }\n'
                     'fi\n'
                     'exec "$(dirname "$0")/Rscript.bin" "$@"\n' % up)
        os.chmod(rs, 0o755)
    # fontconfig's first cache folder was the build folder (it cannot be written there); the per-user cache folders stay
    fc = os.path.join(new, "etc", "fonts", "fonts.conf")
    if os.path.isfile(fc):
        text = open(fc, encoding="utf-8").read()
        # any absolute cache folder outside the runtime is the build machine's (the build folder may differ from `old`)
        kept = "\n".join(line for line in text.split("\n") if not (re.search(r"<cachedir>\s*/", line) and new not in line))
        if kept != text:
            open(fc, "w", encoding="utf-8").write(kept)
        if old in kept:
            problems.append(fc)
    return problems


def dedupe_rpaths(top):
    """Round 119 (I-337): every Mach-O file under top keeps each LC_RPATH once (dyld rejects a file with a duplicate,
    and running the relocation again must not add one). Returns (path, duplicates left) for files that could not be fixed."""
    left = []
    for root, _dirs, files in os.walk(top, followlinks=False):
        for name in files:
            path = os.path.join(root, name)
            if os.path.islink(path) or not is_macho(path):
                continue
            have = rpaths(path)
            extra = [r for i, r in enumerate(have) if r in have[:i]]
            if not extra:
                continue
            for r in extra:
                run(["install_name_tool", "-delete_rpath", r, path])
            sign = run(["codesign", "--force", "--sign", "-", path])
            if sign.returncode != 0:
                print("WARN codesign", path, sign.stderr.strip(), file=sys.stderr)
            again = rpaths(path)
            still = sorted(set(r for i, r in enumerate(again) if r in again[:i]))
            print("relocate_macos: removed duplicate LC_RPATH", ", ".join(sorted(set(extra))), "from", path)
            left.append((path, still))
    return left


def main():
    old, new = sys.argv[1].rstrip("/"), os.path.realpath(sys.argv[2]).rstrip("/")
    needle = old.encode()
    changed = failed = 0
    for root, _dirs, files in os.walk(new, followlinks=False):
        for name in files:
            path = os.path.join(root, name)
            if os.path.islink(path) or not is_macho(path) or not mentions(path, needle):
                continue
            deps, ident = deps_and_id(path)
            if deps is None:
                continue
            here = os.path.dirname(path)
            cmds = []
            for dep in deps:
                if dep == ident:
                    continue
                if dep.startswith(old + "/"):
                    target = os.path.join(new, os.path.relpath(dep, old))
                    cmds.append(["install_name_tool", "-change", dep,
                                 "@loader_path/" + os.path.relpath(target, here), path])
            if ident and ident.startswith(old + "/"):
                cmds.append(["install_name_tool", "-id", "@rpath/" + os.path.basename(ident), path])
            # Round 119 (I-337): two build rpaths can map to the same relative path, and install_name_tool -rpath then
            # writes a second, identical LC_RPATH; dyld refuses such a file ("duplicate LC_RPATH", mixtools on arm64).
            # An rpath whose new value is already there (or already planned) is deleted instead of rewritten.
            have = rpaths(path)
            keep = set(r for r in have if not r.startswith(old))
            for rp in have:
                if rp.startswith(old):
                    target = os.path.join(new, os.path.relpath(rp, old))
                    rel = "@loader_path/" + os.path.relpath(target, here)
                    if rel in keep:
                        cmds.append(["install_name_tool", "-delete_rpath", rp, path])
                    else:
                        keep.add(rel)
                        cmds.append(["install_name_tool", "-rpath", rp, rel, path])
            if not cmds:
                continue
            ok = True
            for cmd in cmds:
                res = run(cmd)
                if res.returncode != 0:
                    # a duplicate rpath cannot be rewritten; delete it instead
                    if cmd[1] == "-rpath":
                        res = run(["install_name_tool", "-delete_rpath", cmd[2], path])
                    if res.returncode != 0:
                        ok = False
                        print("WARN", " ".join(cmd), res.stderr.strip(), file=sys.stderr)
            sign = run(["codesign", "--force", "--sign", "-", path])
            if sign.returncode != 0:
                ok = False
                print("WARN codesign", path, sign.stderr.strip(), file=sys.stderr)
            changed += 1
            failed += 0 if ok else 1
    dups = dedupe_rpaths(new)
    text_problems = relocate_text_files(old, new)
    for path in text_problems:
        print("  STILL (text):", path)
    # verification: no Mach-O load command may still point at the old prefix
    remaining = []
    for root, _dirs, files in os.walk(new, followlinks=False):
        for name in files:
            path = os.path.join(root, name)
            if os.path.islink(path) or not is_macho(path) or not mentions(path, needle):
                continue
            deps, ident = deps_and_id(path)
            bad = [d for d in (deps or []) if d.startswith(old)] + [r for r in rpaths(path) if r.startswith(old)]
            if bad:
                remaining.append((path, bad))
    remaining += [(path, ["duplicate LC_RPATH " + r for r in d]) for path, d in dups if d]
    print(f"relocate_macos: rewrote {changed} files, {failed} with warnings, {len(remaining)} still reference {old}")
    for path, bad in remaining[:20]:
        print("  STILL:", path, bad[:3])
    sys.exit(1 if (remaining or text_problems) else 0)


if __name__ == "__main__":
    main()
