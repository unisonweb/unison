#!/usr/bin/env python3
"""summary.py BASE: compares BASE.on.err (compiled, UNISON_LOOP_TRACE=where) with
BASE.off.err (UNISON_LOOP_IR=off): the tests whose results differ, and the tests
that took the generic path, by the place that refused them."""
import collections, re, sys

base = sys.argv[1]


def report(path):
    tests = collections.OrderedDict()
    cur = None
    for line in open(path, errors="replace"):
        line = line.rstrip("\n")
        if line.startswith("## "):
            cur = line[3:]
            tests[cur] = {"ref": [], "gen": [], "res": None}
        elif line.startswith("== ") and cur:
            tests[cur]["res"] = line[3 + len(cur) + 1:]
        elif cur:
            m = re.search(r"refuse, called at src/Unison/Runtime/(\S+?):(\d+):", line)
            if m:
                tests[cur]["ref"].append(m.group(1).replace("Loop/IR/", "") + ":" + m.group(2))
            m = re.search(r"loop: the walk for (\S+) refused", line)
            if m:
                tests[cur]["gen"].append(m.group(1))
    return tests


on, off = report(base + ".on.err"), report(base + ".off.err")
src = open(base + ".md").read()


def body(name):
    m = re.search(r"^%s = do\n(.*?)\n\n" % name, src, re.S | re.M)
    return m.group(1) if m else "?"


groups = collections.defaultdict(list)
bad = []
for k, v in on.items():
    o = off.get(k)
    if o is None or o["res"] != v["res"]:
        bad.append(k)
    if v["gen"]:
        # (not the try as a whole run, which the general driver follows)
        sites = [s for s in v["ref"] if not s.startswith("Walk.hs:2")]
        groups[sites[-1] if sites else "abandoned"].append(k)
print(f"{len(on)} tests; {sum(len(g) for g in groups.values())} on the generic path; {len(bad)} differ from the generic path")
for b in bad:
    print("DIFF", b, "\n  on :", on[b]["res"], "\n  off:", off.get(b, {}).get("res"), "\n" + body(b))
for site, ks in sorted(groups.items(), key=lambda x: -len(x[1])):
    print(f"--- {site}: {len(ks)}")
    for k in sorted(ks, key=lambda k: len(body(k)))[:3]:
        print(k + ":\n" + body(k))
