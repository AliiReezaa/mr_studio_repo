#!/usr/bin/env python3
"""Fail if the built app still names a CI build folder where it matters (Round 119, I-234).

Build 80 shipped R's launcher naming /Users/runner/work/..., so no background job of the installed app could start.
This scans every file of the final artefact (the .app inside the dmg, or the installed Windows app) for build-folder
paths and fails on any TEXT file that is not on the reviewed list below.

Allowed, with the reason:
- files used only to compile software (pkg-config, CMake, *-config scripts, libtool, headers, ICU make files,
  Tcl/Tk build settings, data.table's compiler note): the app never compiles at run time;
- conda's own records (conda-meta) and manual pages;
- R's Java settings (javaconf): MR Studio does not use Java;
- the XML package's shell helper scripts (RSXML.bsh/.csh), which R never runs;
- fontconfig's conf.d README (a text note).
Binary files (programs and libraries) are reported but not failed: their hits are default strings compiled in (for
example Rscript's fallback R home, which the app overrides with RHOME, or libtinfo's terminfo folder). Their load
commands are checked by relocate_macos.py, and the moved-bundle test starts real work from a copy elsewhere.

Usage: check_build_paths.py FOLDER
"""
import fnmatch
import os
import re
import sys

NEEDLES = [b"/Users/runner/", b"/home/runner/", b"D:\\a\\", b"D:/a/", b"d:\\a\\", b"C:\\hostedtoolcache", b"/opt/hostedtoolcache"]
ALLOW = [
    "*/conda-meta/*", "*/share/man/*", "*/share/doc/*", "*/include/*", "*/pkgconfig/*", "*/cmake/*", "*.cmake", "*.pc", "*.la", "*.prl",
    "*/bin/*-config", "*Config.sh", "*/lib/icu/*", "*/Library/lib/icu/*", "*/lib/R/bin/libtool", "*/lib/R/etc/javaconf", "*/etc/javaconf",
    "*/library/XML/scripts/*", "*/library/data.table/cc", "*/etc/fonts/conf.d/README", "*/tdbc*/*", "*/itcl*/*", "*/share/terminfo/*",
    "*/lib/R/etc/Makeconf", "*/Lib/R/etc/*/Makeconf", "*/lib/R/etc/*/Makeconf",
    # command-line tools of the bundled libraries, never run by the app
    "*/bin/hwloc-*", "*/bin/c_rehash", "*/bin/c_rehash.pl", "*-gdb.py", "*/bin/cairo-trace", "*/bin/compile_et", "*/bin/xml2-config", "*/bin/xmlcatalog",
    # the engine's own tests and comments quote build-folder paths on purpose
    "*/engine/test_*.R",
]
# lines that may name a build folder inside a file that is otherwise checked: R's Java defaults (MR Studio does not use Java)
LINE_ALLOW = {"ldpaths": re.compile(r"JAVA")}


def is_text(head):
    if b"\x00" in head:
        return False
    try:
        head.decode("utf-8")
        return True
    except UnicodeDecodeError:
        return False


def main():
    root = os.path.realpath(sys.argv[1])
    bad, allowed, binary = [], 0, 0
    for dirpath, _dirs, files in os.walk(root, followlinks=False):
        for name in files:
            path = os.path.join(dirpath, name)
            if os.path.islink(path):
                continue
            try:
                with open(path, "rb") as fh:
                    data = fh.read()
            except OSError:
                continue
            if not any(n in data for n in NEEDLES):
                continue
            if name in LINE_ALLOW:
                data = b"\n".join(ln for ln in data.split(b"\n") if not LINE_ALLOW[name].search(ln.decode("utf-8", "replace")))
                if not any(n in data for n in NEEDLES):
                    continue
            rel = "/" + os.path.relpath(path, root).replace(os.sep, "/")
            if not is_text(data[:65536]):
                binary += 1
            elif any(fnmatch.fnmatch(rel, g) for g in ALLOW):
                allowed += 1
            else:
                bad.append(rel)
    print(f"check_build_paths: {len(bad)} text files name a build folder outside the reviewed list; {allowed} allowed (compile-only or unused); {binary} binaries with compiled-in strings")
    for rel in bad[:50]:
        print("  BUILD PATH:", rel)
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
