# UNTESTED draft, never run. Shared helpers of the Phase 8 file makers. Python 3 standard library only. Makes nothing by itself.
import hashlib, math, os, shutil, sys

SEED = 20270101          # fixed seed of every script
PIECE = 1024 * 1024      # files are read and copied in pieces of 1 MB

def stop(msg):
    sys.exit("STOPPED: " + msg)

def _key(p):
    # the disk of a Mac does not tell capitals apart, so the comparison must not either
    return os.path.realpath(os.path.abspath(os.path.expanduser(p))).casefold()

def refuse_real_studies(path):
    """Stops when path is '~/MR Studio', is inside it, or is a folder that holds it (the home folder, the disk)."""
    p, bad = _key(path), _key("~/MR Studio")
    if p == bad or p.startswith(bad + os.sep):
        stop("this is the real studies folder or a folder inside it: " + path)
    if bad.startswith(p.rstrip(os.sep) + os.sep):
        stop("this folder holds the real studies folder; choose a separate test folder: " + path)

def out_dir(path, need_bytes=0, reserve=2 * 1024**3):
    """The checked output folder. Stops when the disk would keep less than `reserve` bytes after writing."""
    refuse_real_studies(path)
    path = os.path.abspath(os.path.expanduser(path))
    os.makedirs(path, exist_ok=True)
    refuse_real_studies(path)                 # again: now links are resolved too
    free = shutil.disk_usage(path).free
    if need_bytes and free < need_bytes + reserve:
        stop(f"needs about {need_bytes/1e9:.2f} GB and {reserve/1e9:.2f} GB must stay free; free now: {free/1e9:.2f} GB")
    return path

def sha256(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for b in iter(lambda: f.read(PIECE), b""):
            h.update(b)
    return h.hexdigest()

def report(path, extra=""):
    print(f"{os.path.getsize(path):>13,} bytes  {sha256(path)}  {path}{'  ' + extra if extra else ''}", flush=True)

def p_two_sided(b, se):
    return max(math.erfc(abs(b / se) / math.sqrt(2)), 1e-300)

def write_new(path, text):
    """Writes a small text file; stops when it exists already (nothing is overwritten)."""
    with open(path, "x", encoding="utf-8", newline="\n") as f:
        f.write(text)
    report(path)

def ivw(rows):
    """Inverse-variance weighted estimate from (bx, by, sy): estimate, standard error with multiplicative random effects
    (never below the fixed-effect one), number of variants. Written here from the formula, not taken from the app."""
    sw = sum(bx * bx / sy**2 for bx, by, sy in rows)
    b = sum(bx * by / sy**2 for bx, by, sy in rows) / sw
    q = sum(((by - b * bx) / sy) ** 2 for bx, by, sy in rows)
    k = len(rows)
    phi = math.sqrt(q / (k - 1)) if k > 1 else 1.0
    return b, max(1.0, phi) / math.sqrt(sw), k
