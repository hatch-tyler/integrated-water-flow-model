"""Build and test each mutant from mutants.py; record whether a test caught it.

    python run_mutants.py WORK MUTANTS.json [--slots 3] [--workers 6]

Each slot has its own copy of the source (WORK/slot<k>/src) and its own
Release build (gfortran, library layout, so a changed file recompiles one
object and relinks). For every mutant a slot:
  1. applies the one-line change and rebuilds (a build error = "stillborn");
  2. runs the test files that execute the line (from mutants.json), fastest
     first: the quickest few, then the rest, stopping at the first failure;
  3. restores the line.
Outcomes, appended to WORK/results.jsonl (rerunning skips done mutants):
  killed     a test failed
  timeout    the tests took 4x their normal time (counted as caught)
  survived   every test passed: no test checks what the change broke
  stillborn  the change does not compile
Test files that fail without any mutant (the baseline, run first) are left
out. Environment: IWFM_SAMPLE_MODEL_DIR, PYTHONPATH (pywfm), as for pytest.
"""
import argparse
import json
import os
import shutil
import subprocess
import sys
import threading
import time
from pathlib import Path

TARGETS = ["PreProcessor", "Simulation", "Budget", "ZBudget", "IWFM_C_DLL"]
FIRST = 4            # test files in the first, fast stage


def sh(cmd, cwd, log, timeout=None, env=None):
    with open(log, "a") as f:
        f.write(f"\n$ {' '.join(map(str, cmd))}\n")
        f.flush()
        try:
            return subprocess.run(cmd, cwd=cwd, stdout=f, stderr=subprocess.STDOUT,
                                  timeout=timeout, env=env).returncode
        except subprocess.TimeoutExpired:
            return "timeout"


class Slot:
    def __init__(self, k, work, src, workers):
        self.k, self.dir, self.workers = k, work / f"slot{k}", workers
        self.src, self.build, self.log = self.dir / "src", self.dir / "build", self.dir / "slot.log"
        self.dir.mkdir(parents=True, exist_ok=True)
        if not self.src.exists():
            shutil.copytree(src, self.src, ignore=shutil.ignore_patterns("Bin", "build*", ".git"))
        (self.src / "Bin").mkdir(exist_ok=True)

    def configure(self):
        ar = shutil.which("ar") or shutil.which("gcc-ar")
        rc = sh(["cmake", "-S", self.src, "-B", self.build, "-G", "Ninja", "-DCMAKE_BUILD_TYPE=Release",
                 f"-DCMAKE_AR={ar}", "-DCMAKE_Fortran_COMPILER=gfortran", "-DCMAKE_C_COMPILER=gcc",
                 "-DIWFM_MONOLITHIC_BUILD=OFF", "-DIWFM_BUILD_DLL_HEAP=OFF", "-DIWFM_SHARED_RUNTIME=ON",
                 "-DIWFM_BUILD_TESTS=OFF"], self.dir, self.log)
        return rc == 0 and self.make() == 0

    def make(self):
        return sh(["cmake", "--build", self.build, "--parallel", str(self.workers), "--target", *TARGETS],
                  self.dir, self.log, timeout=1800)

    def lib(self):
        return str(next(p for p in (self.src / "Bin").glob("libiwfm_c*.so") if "heap" not in p.name))

    def pytest(self, files, timeout):
        env = dict(os.environ, IWFM_DLL=self.lib(), OMP_NUM_THREADS="1")
        out = self.dir / "pytest.log"
        out.write_text("")
        n = min(self.workers, len(files))
        cmd = [sys.executable, "-m", "pytest", *files, "-q", "-p", "no:cacheprovider", "--maxfail=1",
               "-x", f"--basetemp={self.dir / 'pt'}"]
        if n > 1:
            cmd += ["-n", str(n), "--dist", "loadfile"]
        rc = sh(cmd, self.src, out, timeout=timeout, env=env)
        shutil.rmtree(self.dir / "pt", ignore_errors=True)
        text = out.read_text(errors="replace")
        failed = [l.split()[1] for l in text.splitlines() if l.startswith(("FAILED ", "ERROR "))][:3]
        # A worker or model run killed from outside (out of memory) is not a test
        # catching the mutant: report it so the mutant is run again
        if rc not in (0, 5, "timeout") and ("node down" in text or "Killed" in text
                                             or "MemoryError" in text or rc in (-9, 137)):
            return "crashed", failed
        return rc, failed


def run_tests(slot, files, times, exclude):
    files = sorted((f for f in files if f not in exclude), key=lambda f: times.get(f, [60])[0])
    if not files:
        return "untested", []
    for stage in (files[:FIRST], files[FIRST:]):
        if not stage:
            continue
        # times are from the coverage build (several times slower than Release)
        budget = max(300, 4 * sum(times.get(f, [120])[0] for f in stage) / min(slot.workers, len(stage)))
        rc, failed = slot.pytest(stage, budget)
        if rc in ("timeout", "crashed"):
            return rc, failed
        if rc not in (0, 5):
            return "killed", failed
    return "survived", []


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("work", type=Path)
    ap.add_argument("mutants", type=Path)
    ap.add_argument("--slots", type=int, default=3)
    ap.add_argument("--workers", type=int, default=6)
    ap.add_argument("--src", type=Path, default=Path(__file__).resolve().parents[2])
    a = ap.parse_args()
    times = json.loads((a.work / "map" / "times.json").read_text())
    mutants = json.loads(a.mutants.read_text())
    res_path = a.work / "results.jsonl"
    # crashed mutants (killed from outside, e.g. out of memory) are run again
    done = {r["id"] for r in map(json.loads, res_path.read_text().splitlines())
            if r["status"] != "crashed"} if res_path.exists() else set()
    todo = [m for m in mutants if m["id"] not in done]
    slots = [Slot(k, a.work, a.src, a.workers) for k in range(a.slots)]
    for s in slots:
        if not s.configure():
            sys.exit(f"slot {s.k}: baseline build failed, see {s.log}")

    # Baseline: test files that fail without a mutant are left out
    base_path = a.work / "baseline_failures.json"
    if base_path.exists():
        exclude = set(json.loads(base_path.read_text()))
    else:
        exclude = set()
        all_files = sorted({f for m in mutants for f in m["tests"]})
        env = dict(os.environ, IWFM_DLL=slots[0].lib())
        out = a.work / "baseline.log"
        sh([sys.executable, "-m", "pytest", *all_files, "-q", "-p", "no:cacheprovider", "-rfE",
            "-n", str(a.slots * a.workers), "--dist", "loadfile", f"--basetemp={a.work / 'pt_base'}"],
           slots[0].src, out, env=env)
        shutil.rmtree(a.work / "pt_base", ignore_errors=True)
        for l in out.read_text(errors="replace").splitlines():
            if l.startswith(("FAILED ", "ERROR ")):
                exclude.add(l.split()[1].split("::")[0])
        base_path.write_text(json.dumps(sorted(exclude)))
    print(f"{len(todo)} mutants to run ({len(done)} done); baseline failures left out: {sorted(exclude)}",
          flush=True)

    lock = threading.Lock()
    queue = list(todo)

    def worker(slot):
        while True:
            with lock:
                if not queue:
                    return
                m = queue.pop(0)
            path = slot.src / m["file"]
            text = path.read_text(encoding="latin-1")
            lines = text.split("\n")
            i = m["line"] - 1
            t0 = time.time()
            if lines[i].rstrip("\r") != m["old"].rstrip("\r"):
                status, failed = "mismatch", []
            else:
                eol = "\r" if lines[i].endswith("\r") else ""
                lines[i] = m["new"].rstrip("\r") + eol
                path.write_text("\n".join(lines), encoding="latin-1")
                if slot.make() != 0:
                    status, failed = "stillborn", []
                else:
                    status, failed = run_tests(slot, m["tests"], times, exclude)
                path.write_text(text, encoding="latin-1")
            rec = {"id": m["id"], "file": m["file"], "line": m["line"], "op": m["op"], "status": status,
                   "failed": failed, "seconds": round(time.time() - t0) if status != "mismatch" else 0,
                   "old": m["old"].strip(), "new": m["new"].strip()}
            with lock:
                with res_path.open("a") as f:
                    f.write(json.dumps(rec) + "\n")
                print(f"{rec['id']:4d} {status:9s} {rec['seconds']:5d}s {m['op']} {m['file'].split('/')[-1]}:"
                      f"{m['line']}", flush=True)

    threads = [threading.Thread(target=worker, args=(s,)) for s in slots]
    for t in threads:
        t.start()
    for t in threads:
        t.join()
    for s in slots:                       # leave each slot's build matching its source
        s.make()
    subprocess.run([sys.executable, str(Path(__file__).with_name("report.py")), str(res_path)])


if __name__ == "__main__":
    main()
