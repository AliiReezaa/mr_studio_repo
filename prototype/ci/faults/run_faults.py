#!/usr/bin/env python3
"""Puts one deliberate fault at a time into a copy of the source tree and sees whether the tests notice it.

  run_faults.py list                                   the fault numbers as JSON (for a build matrix)
  run_faults.py run --fault control --repo R ...       no fault: every related test must pass
  run_faults.py run --fault 7 --repo R ... [--full]    one fault
  run_faults.py run --fault all --repo R ... [--full]  the control, then every fault, one after the other
  run_faults.py full-control --repo R ...              no fault, whole suites (the reference for --full)
  run_faults.py collect --results DIR                  joins the result files and gives the final count

Settings as options or environment variables:
  --repo     FAULT_REPO     the unchanged source tree; it is only read
  --rscript  FAULT_RSCRIPT  the Rscript to use (default: Rscript on the PATH)
  --work     FAULT_WORK     an empty or new folder for the copy; it must not lie inside the source tree, nor the reverse
  --out      FAULT_OUT      folder for results and logs
  --extra    FAULT_EXTRA    file with new tests that are not in the suite yet (optional)
  --reference               folder of a full-control run; without it --full makes that run first

For each fault: the related tests run on the unchanged copy (they must all pass, otherwise the fault cannot be judged) and
then on the changed copy. The results are:
  caught               a named test printed FAIL with the fault and PASS without it. Only this counts as passed.
  stopped              no named test printed FAIL, but a block stopped before its test. The reason may have nothing to do with the
                       fault, so this is not caught: the test must be written so that it fails.
  missed               every named test still passes.
  noticed elsewhere    only with --full: the named tests miss it, another test of the suites no longer passes. Not caught: read that
                       test, and name it in faults.json when it is the right one.
  skipped              a program that the test needs (PLINK, node) is not there.
  not judged           a named test does not pass without the fault, or the fault could not be put in.
stopped, missed and noticed elsewhere count as failed; skipped and not judged count as skipped. Both make the exit code 1.
The new tests (T1 to T10) are used when they stand in the suite of the tree, or when --extra gives their file. Without --extra the
run says what the suite of this build alone notices; with --extra, what it would notice with the new tests.
The copy is made again from the source tree, and compared with it, before and after each fault.
Every R process gets its own new folders for studies, settings, LD panel, LD scores and home, so the real ones are never used.
The program "security" (the keychain of macOS) is replaced by a harmless stand-in that stands first on the PATH. The run stops when R would find another
one, because a test of the suite forgets the access token and would delete the entry of the user. Windows has no such program to replace (the token is
kept by the Credential Manager), so on Windows the run starts only on a temporary machine of GitHub.
"""
import argparse, csv, hashlib, json, os, pathlib, re, shutil, subprocess, sys, tempfile, time

HERE = pathlib.Path(__file__).resolve().parent
EXPECTED = 29
SKIP = {".git", "runtime", "node_modules", "_pinned", "target", "__pycache__"}
ENGINE = "prototype/engine/test_studio.R"
NOT_CAUGHT = ("missed", "stopped", "noticed elsewhere")
STAND_IN = """#!/bin/sh
case "${1:-}" in -i) cat > /dev/null; exit 0 ;; find-generic-password|delete-generic-password) exit 44 ;; esac
exit 1
"""
FIELDS = ["id", "result", "stage", "caught_by", "mode", "tests_run", "seconds", "detail"]
LINE = re.compile(r"^(PASS|FAIL)\s+(.*?)\s*$")


def spec(path):
    s = json.loads(pathlib.Path(path).read_text(encoding="utf-8"))["faults"]
    return {f["id"]: f for f in s}


def sha(p):
    return hashlib.sha256(p.read_bytes()).hexdigest()


def files(root):
    for d, sub, names in os.walk(root):
        sub[:] = sorted(x for x in sub if x not in SKIP)
        for n in sorted(names):
            p = pathlib.Path(d) / n
            yield p.relative_to(root).as_posix()


class Job:
    def __init__(self, a):
        self.a = a
        self.repo = pathlib.Path(a.repo).resolve()
        self.work = pathlib.Path(a.work).resolve()
        self.out = pathlib.Path(a.out).resolve()
        if not (self.repo / ENGINE).is_file():
            sys.exit("the source tree was not found: no " + ENGINE)
        for x, y in ((self.work, self.repo), (self.repo, self.work), (self.out, self.repo)):
            if x == y or y in x.parents:
                sys.exit("the work and result folders must be outside the source tree, and the source tree outside them")
        self.mark = self.work / "fault_work_folder"
        if self.work.exists() and any(self.work.iterdir()) and not self.mark.exists():
            sys.exit("the work folder is not empty and was not made by this script: nothing was changed")
        self.work.mkdir(parents=True, exist_ok=True)
        self.mark.touch()
        self.out.mkdir(parents=True, exist_ok=True)
        self.lock = self.work / "lock"
        try:
            os.close(os.open(self.lock, os.O_CREAT | os.O_EXCL))
        except FileExistsError:
            self.lock = None
            sys.exit("another run uses this work folder (file 'lock'); only one job at a time")
        self.tree = self.work / "tree"
        self.clean = {p: sha(self.repo / p) for p in files(self.repo)}
        self.keychain()

    def keychain(self):
        """Puts the stand-in first on the PATH and stops when it is not the one that R finds."""
        self.path = os.environ.get("PATH", "")
        if os.name == "nt":
            if os.environ.get("GITHUB_ACTIONS") != "true":
                self.close()
                sys.exit("on Windows this runs only on a temporary machine of GitHub: the tests can change the saved access token")
            return
        d = self.work / "standin"
        shutil.rmtree(d, ignore_errors=True)
        d.mkdir()
        p = d / "security"
        p.write_text(STAND_IN, encoding="utf-8")
        p.chmod(0o755)
        self.path = str(d) + os.pathsep + self.path
        x = subprocess.run([self.a.rscript, "--vanilla", "-e", 'cat(Sys.which("security"), "\\n")'], env=dict(os.environ, PATH=self.path, HOME=str(d)), stdin=subprocess.DEVNULL,
                           stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, timeout=120).stdout.decode("utf-8", "replace").strip().splitlines()
        if shutil.which("security", path=self.path) != str(p) or not x or x[-1].strip() != str(p):
            self.close()
            sys.exit("the stand-in for the program security is not the one that is found: " + (x[-1] if x else "nothing"))

    def close(self):
        if self.lock:
            self.lock.unlink(missing_ok=True)

    def fresh(self):
        """The copy is the source tree again, file by file."""
        if self.tree.exists():
            shutil.rmtree(self.tree)
        shutil.copytree(self.repo, self.tree, ignore=lambda d, n: [x for x in n if x in SKIP])
        info = self.tree / "prototype/engine/BUILD_INFO.json"
        if not info.exists():
            info.write_text('{"build": "build-0", "commit": "%s"}' % ("0" * 40))
        for p, h in self.clean.items():
            if sha(self.tree / p) != h:
                raise RuntimeError("the copy differs from the source tree: " + p)

    def put(self, f):
        p = self.tree / f["file"]
        t = p.read_bytes().decode("utf-8")
        if t.count(f["original"]) != 1:
            raise RuntimeError("original text found %d times in %s" % (t.count(f["original"]), f["file"]))
        p.write_bytes(t.replace(f["original"], f["changed"]).encode("utf-8"))
        if p.read_bytes().decode("utf-8").count(f["changed"]) < 1:
            raise RuntimeError("the fault was not written")

    def r(self, args, cwd, log, minutes):
        """One R process; returns (test name -> PASS or FAIL, other lines that matter, exit code)."""
        tmp = pathlib.Path(tempfile.mkdtemp(prefix="t", dir=self.work))
        env = {k: v for k, v in os.environ.items() if not k.startswith("MRGUI_")}
        for k in ("MRGUI_PLINK", "MRGUI_GSMR_XMAT"):
            if os.environ.get(k):
                env[k] = os.environ[k]
        new = {k: tmp / v for k, v in dict(MRGUI_CONFIG_DIR="config", MRGUI_STUDIES_DIR="studies", MRGUI_LD_DIR="ld", MRGUI_LDSC_DIR="ldsc", HOME="home",
                                           R_USER_DATA_DIR="r_data", R_USER_CONFIG_DIR="r_config", R_USER_CACHE_DIR="r_cache").items()}
        for k, v in new.items():
            v.mkdir()
            env[k] = str(v)
        if os.name != "nt" and shutil.which("security", path=self.path) != str(self.work / "standin/security"):
            raise RuntimeError("the stand-in for the program security is gone")
        env.update(PATH=self.path, LANG="en_US.UTF-8", LC_ALL="en_US.UTF-8", OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1",
                   MRGUI_PUBMED="off", TMPDIR=str(tmp))
        cmd = ([] if os.name == "nt" else ["nice", "-n", "10"]) + [self.a.rscript, "--vanilla"] + [str(x) for x in args]
        with open(log, "wb") as o:
            try:
                rc = subprocess.run(cmd, cwd=cwd, env=env, stdin=subprocess.DEVNULL, stdout=o, stderr=subprocess.STDOUT, timeout=60 * minutes).returncode
            except subprocess.TimeoutExpired:
                rc = -999
        shutil.rmtree(tmp, ignore_errors=True)
        seen, notes = {}, []
        for x in pathlib.Path(log).read_text(encoding="utf-8", errors="replace").splitlines():
            m = LINE.match(x)
            if m:
                seen[m[2]] = "FAIL" if "FAIL" in (m[1], seen.get(m[2])) else "PASS"
            elif x.startswith(("ERROR", "SKIP", "Error")):
                notes.append(x)
        return seen, notes, rc

    def tag(self, f):
        """The name of the new test of a fault, when it can run: it stands in the suite of the tree, or --extra gives its file."""
        if not f["new_test"]:
            return ""
        t = "Round 136 T%s:" % f["new_test"].split("-")[1]
        return t if self.a.extra or t in (self.repo / ENGINE).read_text(encoding="utf-8") else ""

    def lacks(self, f):
        """The programs that the tests of this fault need and that are not there."""
        plink = os.environ.get("MRGUI_PLINK", "")
        here = {"plink": bool(plink and os.access(plink, os.X_OK)) or any((self.repo / "prototype/engine/tools/plink" / n).is_file() for n in ("plink", "plink.exe")),
                "node": bool(shutil.which("node"))}
        return [n for n in f["needs"] if not here.get(n)]

    def related(self, fs, mode, tag):
        """The named tests of the faults fs: name -> PASS, FAIL or a dash when the test was not reached."""
        want = [(t["suite"], t["name"]) for f in fs for t in f["tests"]]
        want += [("engine", self.tag(f)) for f in fs if self.tag(f)]
        want, seen, notes = sorted(set(want)), {"engine": {}, "scripts": {}}, []
        if any(s == "engine" for s, _ in want):
            names = self.work / "names.txt"
            names.write_text("\n".join(n for s, n in want if s == "engine") + "\n", encoding="utf-8")
            x = [HERE / "pick_blocks.R", ENGINE, names, mode] + ([pathlib.Path(self.a.extra).resolve()] if self.a.extra else [])
            seen["engine"], n, rc = self.r(x, self.tree, self.out / (tag + "_engine.log"), self.a.minutes)
            notes += n + ([] if rc == 0 else ["exit code %d" % rc])
        if any(s == "scripts" for s, _ in want):
            d = self.work / "scripts_out"
            shutil.rmtree(d, ignore_errors=True)
            d.mkdir()
            seen["scripts"], n, rc = self.r(["r/tests/test_scripts.R", d], self.tree / "contracts", self.out / (tag + "_scripts.log"), self.a.minutes)
            notes += n + ([] if rc in (0, 1) else ["exit code %d" % rc])
        res = {}
        for s, n in want:
            hit = [v for k, v in seen[s].items() if n in k]
            res[n] = "-" if not hit else "FAIL" if "FAIL" in hit else "PASS"
        return res, notes

    def whole(self, tag):
        """The four R suites as they are: suite and test name -> PASS or FAIL."""
        res, d = {}, self.work / "suites_out"
        shutil.rmtree(d, ignore_errors=True)
        d.mkdir()
        c = self.tree / "contracts"
        for name, args, cwd in (("contracts", ["r/tests/test_contracts.R", d], c), ("scripts", ["r/tests/test_scripts.R", d], c),
                                ("study", ["r/tests/test_study.R", d], c), ("engine", [ENGINE], self.tree)):
            log = self.out / ("%s_full_%s.log" % (tag, name))
            seen, _, rc = self.r(args, cwd, log, self.a.full_minutes)
            res.update({name + " | " + k: v for k, v in seen.items()})
            res["%s | (the suite ran to its end)" % name] = "PASS" if re.search(r"\d+ passed, \d+ failed", log.read_text(encoding="utf-8", errors="replace")) else "FAIL"
        return res

    def reference(self):
        d = pathlib.Path(self.a.reference) if self.a.reference else self.out
        p = d / "full_control.json"
        if not p.exists():
            self.fresh()
            p = self.out / "full_control.json"
            p.write_text(json.dumps(self.whole("control"), indent=0, ensure_ascii=False), encoding="utf-8")
        return json.loads(p.read_text(encoding="utf-8"))

    def write(self, row):
        row = {k: row.get(k, "") for k in FIELDS}
        with open(self.out / ("result_%s.csv" % row["id"]), "w", newline="", encoding="utf-8") as o:
            w = csv.DictWriter(o, FIELDS)
            w.writeheader()
            w.writerow(row)
        print("%-15s %-8s %s %s" % (row["result"], row["id"], row["caught_by"], row["detail"]), flush=True)
        return row

    def control(self, faults):
        t = time.time()
        self.fresh()
        faults = {k: f for k, f in faults.items() if not self.lacks(f)}
        res, notes = self.related(list(faults.values()), self.a.mode, "control")
        bad = [n for n, v in res.items() if v != "PASS"]
        if bad and self.a.mode == "closure":
            self.fresh()
            res, notes = self.related(list(faults.values()), "prefix", "control_prefix")
            bad = [n for n, v in res.items() if v != "PASS"]
        print("control: expected %d, run %d, passed %d, failed %d, skipped 0" % (len(res), len(res), len(res) - len(bad), len(bad)))
        return self.write(dict(id="control", result="failed" if bad or not res else "passed", stage="related", tests_run=len(res), seconds=round(time.time() - t),
                               detail="; ".join("%s: %s" % (res[n], n[:70]) for n in bad) or "every related test passes without a fault"))

    def fault(self, f):
        t, row = time.time(), dict(id=f["id"], stage="related", mode=self.a.mode)
        tested = bool(f["tests"]) or bool(self.tag(f))
        if self.lacks(f):
            return self.write(dict(row, result="skipped", seconds=0, detail="not there: " + ", ".join(self.lacks(f))))
        try:
            caught, mode, result = [], self.a.mode, "missed"
            if tested:
                for mode in (["closure", "prefix"] if self.a.mode == "closure" else ["prefix"]):
                    self.fresh()
                    base, notes = self.related([f], mode, "%s_clean_%s" % (f["id"], mode))
                    if all(v == "PASS" for v in base.values()):
                        break
                row.update(mode=mode, tests_run=len(base))
                off = [n for n, v in base.items() if v != "PASS"]
                if off:
                    return self.write(dict(row, result="not judged", seconds=round(time.time() - t),
                                           detail="without the fault a related test does not pass: %s %s" % (off[0][:80], "; ".join(notes)[:200])))
                self.put(f)
                now, notes = self.related([f], mode, "%s_fault" % f["id"])
                caught = [n for n, v in now.items() if v == "FAIL"]
                stopped = [n for n, v in now.items() if v == "-"]
                if caught:
                    result = "caught"
                elif stopped:
                    result, row["detail"] = "stopped", "no test failed; stopped before: %s: %s" % (stopped[0][:80], "; ".join(notes)[:200])
            if not caught and self.a.full:
                base = self.reference()
                self.fresh()
                self.put(f)
                now = self.whole(f["id"])
                caught = [n for n, v in base.items() if v == "PASS" and now.get(n) != "PASS"]
                if caught:
                    result = "noticed elsewhere"
                row.update(stage="whole suites", tests_run=len(now), detail="%d tests no longer pass, none of them is named for this fault; read them" % len(caught) if caught else row.get("detail", ""))
            row.update(result=result, caught_by=" || ".join(n[:90] for n in caught[:3]))
            if not caught and not tested:
                row["detail"] = "no related test in the suite of this tree"
        except RuntimeError as e:
            row.update(result="not judged", detail=str(e))
        finally:
            self.fresh()
        return self.write(dict(row, seconds=round(time.time() - t)))


def final(rows, faults):
    """The count of the faults. A control run that fails or is missing takes back every pass, because then no fault was judged."""
    ids, got, twice = list(faults), {}, []
    for r in rows:
        if r["id"] in got:
            twice.append(r["id"])
        got[r["id"]] = r
    res = {i: got.get(i, {}).get("result") or "no result" for i in ids}
    c = got.get("control", {}).get("result", "missing")
    for i in ids:
        if res[i] != "caught":
            print("%s  fault %s: %s. %s" % ("FAIL" if res[i] in NOT_CAUGHT else "SKIPPED", i, res[i], got.get(i, {}).get("detail", "")))
    unknown = [i for i in got if i not in faults and i != "control"]
    wrong = ["control run: " + c] * (c != "passed") + ["%d faults in the list, %d expected" % (len(ids), EXPECTED)] * (len(ids) != EXPECTED)
    wrong += ["two results for fault " + i for i in twice] + ["result for an unknown fault " + i for i in unknown]
    for w in wrong:
        print("FAIL  " + w)
    for k in ("caught", "stopped", "missed", "noticed elsewhere", "skipped", "not judged", "no result"):
        print("%-18s %d" % (k, sum(v == k for v in res.values())))
    other = [i for i in ids if res[i] in ("caught",) + NOT_CAUGHT and (res[i] == "caught") != (faults[i]["expected"] == "caught")]
    print("otherwise than written in faults.json for the suite of build-121 alone: " + (", ".join(other) or "none"))
    passed, failed = sum(v == "caught" for v in res.values()), sum(v in NOT_CAUGHT for v in res.values())
    if wrong:
        passed, failed = 0, passed + failed
    run = passed + failed
    print("expected %d, run %d, passed %d, failed %d, skipped %d" % (EXPECTED, run, passed, failed, max(0, EXPECTED - run)))
    return 0 if passed == EXPECTED and not wrong else 1


def main():
    e = os.environ.get
    a = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    a.add_argument("do", choices=["list", "run", "full-control", "collect"])
    a.add_argument("--fault", default="all")
    a.add_argument("--faults", default=str(HERE / "faults.json"))
    a.add_argument("--repo", default=e("FAULT_REPO", "."))
    a.add_argument("--rscript", default=e("FAULT_RSCRIPT", "Rscript"))
    a.add_argument("--work", default=e("FAULT_WORK", ""))
    a.add_argument("--out", default=e("FAULT_OUT", ""))
    a.add_argument("--extra", default=e("FAULT_EXTRA", ""))
    a.add_argument("--reference", default="")
    a.add_argument("--results", default="")
    a.add_argument("--mode", choices=["closure", "prefix"], default="closure")
    a.add_argument("--full", action="store_true")
    a.add_argument("--minutes", type=int, default=90)
    a.add_argument("--full-minutes", type=int, default=200)
    a = a.parse_args()
    faults = spec(a.faults)
    if a.do == "list":
        print(json.dumps(list(faults)))
        return 0
    if a.do == "collect":
        rows = [r for p in sorted(pathlib.Path(a.results).rglob("result_*.csv")) for r in csv.DictReader(open(p, newline="", encoding="utf-8"))]
        return final(rows, faults)
    if not a.work or not a.out:
        sys.exit("give --work and --out")
    if a.fault not in ("all", "control") and a.fault not in faults:
        sys.exit("there is no fault " + a.fault)
    j = Job(a)
    try:
        if a.do == "full-control":
            j.a.reference = ""
            (j.out / "full_control.json").unlink(missing_ok=True)
            res = j.reference()
            bad = [n for n, v in res.items() if v != "PASS"]
            for n in bad:
                print("does not pass here without a fault, so it is not used as a judge: " + n[:150])
            print("expected %d, run %d, passed %d, failed %d, skipped 0" % (len(res), len(res), len(res) - len(bad), len(bad)))
            return 0 if any(v == "PASS" for v in res.values()) else 1
        if a.fault == "control":
            return 0 if j.control(faults)["result"] == "passed" else 1
        if a.fault == "all":
            return final([j.control(faults)] + [j.fault(f) for f in faults.values()], faults)
        got = j.fault(faults[a.fault])["result"]
        ok, out = got == "caught", got not in ("caught",) + NOT_CAUGHT
        print("expected 1, run %d, passed %d, failed %d, skipped %d" % (not out, ok, not ok and not out, out))
        return 0 if ok else 1
    finally:
        j.close()


if __name__ == "__main__":
    sys.exit(main())
