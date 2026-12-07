"""Summarize run_mutants.py results.

    python report.py WORK/results.jsonl [--survivors]

Mutation score = (killed + timeout) / (killed + timeout + survived), by
source file and by operator; stillborn and untested mutants are left out.
--survivors lists each surviving mutant (the changes no test noticed).
"""
import json
import sys
from collections import Counter, defaultdict

recs = list({r["id"]: r for r in map(json.loads, open(sys.argv[1]))}.values())  # last run of each
st = Counter(r["status"] for r in recs)
caught = st["killed"] + st["timeout"]
scored = caught + st["survived"]
print(f"{len(recs)} mutants: " + ", ".join(f"{k} {v}" for k, v in st.most_common()))
if scored:
    print(f"mutation score {100 * caught / scored:.1f}% ({caught} of {scored} caught)\n")


def table(key, title):
    d = defaultdict(Counter)
    for r in recs:
        d[key(r)][r["status"]] += 1
    print(f"{title:58s} caught survived  score")
    for k, c in sorted(d.items(), key=lambda kv: -(kv[1]["survived"])):
        n = c["killed"] + c["timeout"] + c["survived"]
        if n:
            print(f"{k:58s} {c['killed'] + c['timeout']:6d} {c['survived']:8d} {100 * (n - c['survived']) / n:5.0f}%")
    print()


table(lambda r: r["file"].replace("SourceCode/IWFM-kernel/", ""), "source file")
table(lambda r: r["op"], "operator")
if "--survivors" in sys.argv:
    for r in sorted(recs, key=lambda r: (r["file"], r["line"])):
        if r["status"] == "survived":
            print(f"{r['file']}:{r['line']} [{r['op']}]\n    - {r['old']}\n    + {r['new']}")
