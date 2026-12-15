# paths.py: where every Python script finds its inputs and writes its outputs (as Code/paths.R).
# Run each script from the repository's top folder, for example: python Code/04_dropoff_walks.py
import hashlib
import os

ROOT = os.path.abspath(os.environ.get("CDOE_ROOT", "."))
DREC = os.path.abspath(os.environ.get("CDOE_DATA_RECORD", os.path.join(ROOT, "data_record")))
OUTR = os.path.abspath(os.environ.get("CDOE_OUT", os.path.join(ROOT, "outputs")))


def dat(*p):
    """A file in this repository's Data/ folder."""
    return os.path.join(ROOT, "Data", *p)


def drec(*p):
    """A file in the data record."""
    return os.path.join(DREC, *p)


def outp(*p):
    """A file this script writes (its folder is made if needed)."""
    f = os.path.join(OUTR, *p)
    os.makedirs(os.path.dirname(f), exist_ok=True)
    return f


def chk(name):
    """An earlier step's output: outputs/ first, then the data record's checkpoint."""
    f = os.path.join(OUTR, name)
    return f if os.path.exists(f) else os.path.join(DREC, "checkpoints", name)


def ckpt(name, md5=None):
    """The same, MD5-checked when it is the data record's copy."""
    f = chk(name)
    return need(f, md5 if f.startswith(os.path.join(DREC, "checkpoints")) else None)


def md5_8(f):
    h = hashlib.md5()
    with open(f, "rb") as fh:
        for b in iter(lambda: fh.read(1 << 20), b""):
            h.update(b)
    return h.hexdigest()[:8]


def need(f, md5=None):
    """Stop unless the input exists (and is the deposited version)."""
    if not os.path.exists(f):
        raise SystemExit(f"missing input: {f}")
    if md5 is not None and md5_8(f) != md5[:8]:
        raise SystemExit(f"input differs from the deposited version (MD5 {md5_8(f)}, expected {md5[:8]}): {f}")
    return f
