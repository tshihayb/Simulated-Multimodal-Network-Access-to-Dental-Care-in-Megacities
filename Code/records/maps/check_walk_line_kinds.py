# Checks the kinds of the walking network's lines (data record, networks/walk/line_kinds.json with line_a.i32, line_b.i32 and line_kind.u8)
# against the deposited walking network, so that each kind belongs to the line it names.
#
# The walking network is stored as an adjacency list: each line appears twice in adj_u.i32 and adj_v.i32, once from each end, and each
# point's entries are in the order the lines were added. The kinds file lists the lines in that same order. The check rebuilds the
# adjacency from the kinds file's lines and requires that it equals the deposited one entry for entry; that both entries of each line carry
# one length (adj_w.f64); and that the entries of phase 2 (adj_phase.u8) are exactly those of the pavements usable only to start or end a
# walk. It also compares the counts and lengths by kind and the files' MD5s with line_kinds.json.
# Supplementary Appendix Figure 3 (03_network_figure.R) draws the walking lines by kind from these files.
#
# Inputs (data record, networks/walk/): manifest.json, adj_u.i32, adj_v.i32, adj_w.f64, adj_phase.u8, line_kinds.json, line_a.i32,
#   line_b.i32, line_kind.u8
# Output: printed results only; it stops with an error if a check fails.
# Run from the repository's top folder:  python Code/records/maps/check_walk_line_kinds.py   (a few seconds)
import hashlib, json, sys
import numpy as np
sys.path.insert(0, "Code")
from paths import drec, need

F_MAN = need(drec("networks", "walk", "manifest.json"), "4e7232e8")
F_KJ = need(drec("networks", "walk", "line_kinds.json"), "2152ac9d")
man = json.load(open(F_MAN, encoding="utf-8")); kj = json.load(open(F_KJ, encoding="utf-8"))
n, m = man["n_nodes"], kj["n_lines"]


def read(name, dtype, info):
    """A deposited array, after checking its MD5 and length against its description."""
    f = need(drec("networks", "walk", name))
    b = open(f, "rb").read()
    if hashlib.md5(b).hexdigest() != info[name]["md5"]:
        sys.exit(f"{name}: MD5 differs from its description")
    a = np.frombuffer(b, dtype=dtype)
    if a.size != info[name]["n"]:
        sys.exit(f"{name}: {a.size} values, expected {info[name]['n']}")
    return a


au, av = read("adj_u.i32", "<i4", man), read("adj_v.i32", "<i4", man)
aw, ap = read("adj_w.f64", "<f8", man), read("adj_phase.u8", "u1", man)
la, lb, lk = read("line_a.i32", "<i4", kj), read("line_b.i32", "<i4", kj), read("line_kind.u8", "u1", kj)
print(f"walking network: {n:,} points, {au.size:,} adjacency entries; kinds file: {m:,} lines")

# each line gives two entries, one at each end; each point's entries in the order the lines were added
ok_n = kj["n_nodes"] == n and 2 * m == au.size and la.min() >= 0 and lb.min() >= 0 and max(la.max(), lb.max()) < n
node = np.concatenate([la, lb]); other = np.concatenate([lb, la]); line = np.concatenate([np.arange(m), np.arange(m)])
order = np.lexsort((line, node))
ok_adj = ok_n and np.array_equal(node[order], au) and np.array_equal(other[order], av)
print(f"CHECK the lines of the kinds file, each from both ends and in the order added, are the adjacency entry for entry: {'PASS' if ok_adj else 'FAIL'}")
if not ok_adj:
    sys.exit("the kinds file does not describe the deposited walking network")
at = np.empty(2 * m, dtype=np.int64); at[order] = np.arange(2 * m)   # where each line's two entries sit in the adjacency
length = aw[at[:m]]
ok_w = np.array_equal(length, aw[at[m:]])
codes = {int(k): v for k, v in kj["kinds"].items()}
start_end = [k for k, v in codes.items() if v == "pavement usable only to start or end a walk"]
ok_ph = len(start_end) == 1 and np.array_equal(ap[at[:m]], ap[at[m:]]) and np.array_equal(ap[at[:m]] == 2, lk == start_end[0])
print(f"CHECK both entries of each line have one length: {'PASS' if ok_w else 'FAIL'}")
print(f"CHECK the phase-2 entries are exactly those of the pavements usable only to start or end a walk: {'PASS' if ok_ph else 'FAIL'}")

# counts and lengths by kind
ok_k = set(np.unique(lk).tolist()) <= set(codes)
for k in sorted(codes):
    c, km = int((lk == k).sum()), float(length[lk == k].sum()) / 1000.0
    same = c == kj["count"][codes[k]] and abs(km - kj["km"][codes[k]]) < 0.001
    ok_k = ok_k and same
    print(f"   {k:2d} {codes[k]}: {c:,} lines, {km:,.1f} km{'' if same else '  (differs from line_kinds.json)'}")
print(f"   all: {m:,} lines, {float(length.sum()) / 1000.0:,.1f} km")
print(f"CHECK the counts and lengths by kind are those of line_kinds.json: {'PASS' if ok_k else 'FAIL'}")
if not (ok_w and ok_ph and ok_k):
    sys.exit("a check failed")
print("all checks PASS")
