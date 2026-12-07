"""Merge the per-test-file gcovr JSON files written by map_tests.sh.

    python merge_map.py WORK/map

writes lines.json ({source path: {line: [test file, ...]}}, executed lines
only) and times.json ({test file: [seconds, exit status]}).
"""
import json
import sys
from collections import defaultdict
from pathlib import Path

d = Path(sys.argv[1])
files = d.joinpath("files.txt").read_text().split()
times = {}
for p in d.glob("time_*.txt"):
    f, sec, st = p.read_text().split()
    times[f] = [round(float(sec), 1), int(st)]
lines = defaultdict(lambda: defaultdict(list))
for n, f in enumerate(files, 1):
    p = d / f"cov_{n}.json"
    if not p.exists():
        continue
    for rec in json.loads(p.read_text())["files"]:
        for ln in rec["lines"]:
            if ln.get("count", 0) > 0 and not ln.get("gcovr/noncode", False):
                lines[rec["file"]][str(ln["line_number"])].append(f)
d.joinpath("lines.json").write_text(json.dumps(lines, indent=0, sort_keys=True))
d.joinpath("times.json").write_text(json.dumps(times, indent=1, sort_keys=True))
bad = {f: t for f, t in times.items() if t[1] not in (0, 5)}
print(f"{len(times)} test files, {sum(len(v) for v in lines.values())} executed lines "
      f"in {len(lines)} sources; failing test files: {bad or 'none'}")
