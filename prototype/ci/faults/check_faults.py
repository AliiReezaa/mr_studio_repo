#!/usr/bin/env python3
"""Checks that every fault of faults.json can be made in the given source tree.

Usage:  python3 -I check_faults.py --repo <source tree> [--faults faults.json] [--extra tests_missing.R] [--write-lines]

For each fault: the original text is in its file exactly once; the changed text is different and not there yet;
the named tests are in the test files; a fault without a test has a new test in the --extra file or in the suite.
Only reads the source tree. With --write-lines the line numbers are written into faults.json.
No defect number (a letter, a hyphen and two or three digits) may stand in faults.json or in the new tests, because both go to a public branch.
A test name must be found exactly once, so that the right test is judged.
Ends with "expected, run, passed, failed, skipped" and exit code 1 when something failed or when the numbers are not the expected ones.
"""
import argparse, json, pathlib, re, sys

EXPECTED = 29
SUITES = {"engine": "prototype/engine/test_studio.R", "scripts": "contracts/r/tests/test_scripts.R"}

def main():
    a = argparse.ArgumentParser()
    a.add_argument("--repo", required=True)
    a.add_argument("--faults", default=str(pathlib.Path(__file__).with_name("faults.json")))
    a.add_argument("--extra", default="")
    a.add_argument("--write-lines", action="store_true")
    a = a.parse_args()
    repo = pathlib.Path(a.repo)
    spec = json.loads(pathlib.Path(a.faults).read_text(encoding="utf-8"))
    read = lambda p: (repo / p).read_bytes().decode("utf-8")
    suites = {k: read(v) for k, v in SUITES.items()}
    extra = pathlib.Path(a.extra).read_text(encoding="utf-8") if a.extra else ""
    bad = 0
    ids = [f["id"] for f in spec["faults"]]
    number = re.compile(r"\b[AI]-\d{2,3}[A-Z]?\b")
    for f in spec["faults"]:
        txt, why = read(f["file"]), []
        n = txt.count(f["original"])
        if n != 1:
            why.append("original text found %d times" % n)
        if f["changed"] == f["original"]:
            why.append("changed text is the same")
        if txt.count(f["changed"]) > (1 if f["changed"] in f["original"] else 0):
            why.append("changed text is already there")
        if number.search(json.dumps({k: v for k, v in f.items() if k not in ("original", "changed")})):
            why.append("a defect number stands in the entry")
        if "\n" in f["original"] + f["changed"]:
            why.append("text goes over more than one line")
        line = txt[:txt.find(f["original"])].count("\n") + 1 if n else None
        for t in f["tests"]:
            c = suites[t["suite"]].count(t["name"])
            if c != 1:
                why.append("test name found %d times: %s" % (c, t["name"][:60]))
        if f["new_test"]:
            tag = "Round 136 T%s:" % f["new_test"].split("-")[1]
            if tag not in extra and tag not in suites["engine"]:
                why.append("new test %s not found" % f["new_test"])
        if not f["tests"] and not f["new_test"]:
            why.append("no test and no new test named")
        if f["expected"] not in ("caught", "missed"):
            why.append("expected result must be caught or missed")
        f["line"] = line
        bad += bool(why)
        print("%-5s %-4s %s:%s  %s" % ("FAIL" if why else "ok", f["id"], f["file"], line, "; ".join(why)))
    more = 0
    if number.search(extra):
        print("FAIL  a defect number stands in the file with the new tests"); more += 1
    if len(set(ids)) != len(ids):
        print("FAIL  a fault number is used twice"); more += 1
    if a.write_lines and not bad and not more:
        pathlib.Path(a.faults).write_text(json.dumps(spec, indent=1, ensure_ascii=False) + "\n", encoding="utf-8")
    if len(ids) != EXPECTED or spec.get("expected_faults") != EXPECTED:
        print("FAIL  %d faults in the file, %d expected" % (len(ids), EXPECTED)); more += 1
    print("expected %d, run %d, passed %d, failed %d, skipped %d" % (EXPECTED, len(ids), len(ids) - bad, bad, max(0, EXPECTED - len(ids))))
    return 1 if bad or more else 0

if __name__ == "__main__":
    sys.exit(main())
