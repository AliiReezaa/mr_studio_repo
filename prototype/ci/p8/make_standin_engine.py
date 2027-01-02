#!/usr/bin/env python3
"""UNTESTED draft, never run.
Copies the engine folder of the installed app and adds the stand-in for OpenGWAS (ogw_standin.R), for group B in the real window.
The installed app is not changed.

  python3 -I make_standin_engine.py OUT --engine ENGINE_DIR --contracts CONTRACTS_DIR
  Then start the app with MRGUI_ENGINE_DIR=OUT/engine_standin/engine, a test studies folder and a test settings folder, with the
  internet switched off. Write one word into OUT/engine_standin/case.txt to choose the answer: ok 401 403 404 429 500 502 503
  timeout dns cert text page empty half. Background tasks load the same engine copy, so they use the same stand-in.
  The app asks for a token first: paste the made-up text that run_ogw_errors.R uses (standin_token()); never a real one.

Expected: two invented datasets, sim-exp-1 (40 variants) and sim-out-1; the messages of group B. Rows: none.
Disk about 13 MB; memory small. The seed plays no part here.
"""
import argparse, os, shutil, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import p8common as c

def main():
    a = argparse.ArgumentParser(); a.add_argument("out"); a.add_argument("--engine", required=True); a.add_argument("--contracts", required=True); a = a.parse_args()
    for d, f in ((a.engine, "opengwas_core.R"), (a.contracts, os.path.join("r", "study.R"))):
        if not os.path.isfile(os.path.join(d, f)): c.stop(f"{f} is not in {d}")
    top = os.path.join(c.out_dir(a.out, 50 * 1024**2), "engine_standin"); os.makedirs(top)       # stops when it exists
    shutil.copytree(a.engine, os.path.join(top, "engine")); shutil.copytree(a.contracts, os.path.join(top, "contracts"))
    shutil.copyfile(os.path.join(os.path.dirname(os.path.abspath(__file__)), "ogw_standin.R"), os.path.join(top, "engine", "ogw_standin.R"))
    case = os.path.join(top, "case.txt"); c.write_new(case, "ok\n")
    q = lambda s: '"' + s.replace("\\", "/").replace('"', '\\"') + '"'
    f = os.path.join(top, "engine", "opengwas_core.R")
    with open(f, "a", encoding="utf-8", newline="\n") as g:
        g.write(f"\n# test stand-in\noptions(mrstudio.standin_case = {q(case)}); source({q(os.path.join(top, 'engine', 'ogw_standin.R'))}); options(mrgui.ogw_backend = standin_backend())\n")
    c.report(f, "changed copy"); print("engine copy:", os.path.join(top, "engine"))
main()
