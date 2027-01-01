#!/usr/bin/env python3
"""Takes the steps that install the pinned R packages and PLINK out of the build workflow, so that both use the same versions.

Usage:  python3 steps_from_build.py <prototype.yml> <output folder>
Writes sources.sh (gets the pinned package sources), packages.sh and plink.sh. Stops when a step is not found.
"""
import pathlib, re, sys

wf, out = pathlib.Path(sys.argv[1]).read_text(encoding="utf-8"), pathlib.Path(sys.argv[2])
out.mkdir(parents=True, exist_ok=True)
head = "set -eo pipefail\n"

src = re.findall(r"repository: (\S+), ref: ([0-9a-f]{40}), path: (_pinned/\w+)", wf)
if len(src) != 13:
    sys.exit("13 pinned sources expected, %d found" % len(src))
(out / "sources.sh").write_text(head + "".join(
    'git init -q {p}; git -C {p} fetch -q --depth 1 https://github.com/{r}.git {c}; git -C {p} checkout -q FETCH_HEAD; [ "$(git -C {p} rev-parse HEAD)" = {c} ]\n'.format(p=p, r=r, c=c)
    for r, c, p in src), encoding="utf-8")

def step(name):
    lines = wf.split("\n")
    at = [i for i, x in enumerate(lines) if x.strip() == "- name: " + name]
    if len(at) != 1:
        sys.exit("step not found once: " + name)
    i = at[0] + 1
    while lines[i].strip() != "run: |":
        i += 1
        if lines[i].strip().startswith("- "):
            sys.exit("the step has no script: " + name)
    pad = len(lines[i]) - len(lines[i].lstrip()) + 2
    body = []
    for x in lines[i + 1:]:
        if x.strip() and len(x) - len(x.lstrip()) < pad:
            break
        body.append(x[pad:])
    t = "\n".join(body).rstrip() + "\n"
    t = t.replace("${{ matrix.id }}", "linux-x64")
    if "${{" in t:
        sys.exit("a setting of the build is not known here: " + name)
    return head + t

(out / "packages.sh").write_text(step("Install the pinned MR packages into the runtime"), encoding="utf-8")
(out / "plink.sh").write_text(step("Bundle PLINK 1.9 (pinned official build, checksum checked)"), encoding="utf-8")
names = ["sources.sh", "packages.sh", "plink.sh"]
there = [n for n in names if (out / n).is_file() and (out / n).stat().st_size > len(head)]
print("expected %d, run %d, passed %d, failed %d, skipped 0" % (len(names), len(names), len(there), len(names) - len(there)))
sys.exit(0 if there == names else 1)
