"""Generate mutants (small deliberate bugs) on executed source lines.

    python mutants.py WORK/map/lines.json OUT.json [--n 300] [--seed 1] [--files GLOB ...]

Each mutant changes one line of one source file in one way, on a line that at
least one test file executes (lines.json from map_tests.sh), and lists those
test files: a test that never runs the line cannot detect the change.

Operators:
  AOR  arithmetic operator replaced: + <-> -, * <-> /
  ROR  relational operator replaced: < <-> <=, > <-> >=, == <-> /= (and the
       .LT./.LE./... forms)
  LCR  .AND. <-> .OR.
  NEG  IF (condition) -> IF (.NOT.(condition))
  MXN  MAX <-> MIN
  DEL  an assignment statement removed (replaced by CONTINUE)

Lines that only report errors, write output, allocate memory or set iStat are
left alone: a mutant there changes no computed value, or one that only an
error-path test can see, and the point is to measure how well the physics is
checked. Mutants are sampled in proportion to each file's executable lines.
"""
import argparse
import fnmatch
import json
import random
import re
from pathlib import Path

# Core computation of the simulation (relative to the repository root)
DEFAULT_FILES = [
    "SourceCode/IWFM-kernel/Package_AppGW/*.f90",
    "SourceCode/IWFM-kernel/Package_AppGW/Package_AppSubsidence/*/*.f90",
    "SourceCode/IWFM-kernel/Package_AppGW/Package_AppTileDrain/*.f90",
    "SourceCode/IWFM-kernel/Package_AppGW/Package_AppBC/*.f90",
    "SourceCode/IWFM-kernel/Package_AppGW/Package_AppPumping/*.f90",
    "SourceCode/IWFM-kernel/Package_AppStream/*.f90",
    "SourceCode/IWFM-kernel/Package_AppStream/VERSION_4.0/*.f90",
    "SourceCode/IWFM-kernel/Package_AppStream/VERSION_5.0/*.f90",
    "SourceCode/IWFM-kernel/Package_AppLake/*/*.f90",
    "SourceCode/IWFM-kernel/Package_ComponentConnectors/*.f90",
    "SourceCode/IWFM-kernel/Package_ComponentConnectors/*/*.f90",
    "SourceCode/IWFM-kernel/Package_RootZone/VERSION_4.12/*.f90",
    "SourceCode/IWFM-kernel/Package_RootZone/VERSION_4.1/*.f90",
    "SourceCode/IWFM-kernel/Package_RootZone/*.f90",
    "SourceCode/IWFM-kernel/Package_UnsatZone/*.f90",
    "SourceCode/IWFM-kernel/Package_AppUnsatZone/*.f90",
    "SourceCode/IWFM-kernel/Package_AppSmallWatershed/*/*.f90",
    "SourceCode/IWFM-kernel/Package_Supply/*.f90",
    "SourceCode/IWFM-kernel/Package_Matrix/*.f90",
    "SourceCode/IWFM-kernel/Package_Discretization/*.f90",
    "SourceCode/Package_Model/Package_Model.f90",
]

SKIP = re.compile(r"SetLastMessage|LogMessage|Logger|EchoProgress|\bWRITE\b|\bPRINT\b|FORMAT\s*\("
                  r"|\bALLOCATE\b|DEALLOCATE|\biStat\b|ErrorCode|\bKill\b|\bOPEN\b|\bCLOSE\b"
                  r"|PrintResults|cVersion|\bRETURN\b|\bSTOP\b|\bEXIT\b|\bCYCLE\b|TRIM\(|//",
                  re.IGNORECASE)
NOT_ASSIGN = re.compile(r"^\s*(\d+\s+)?(IF|ELSE|END|DO|SELECT|CASE|CALL|USE|CONTAINS|INTEGER|REAL|"
                        r"LOGICAL|CHARACTER|TYPE|CLASS|PROCEDURE|IMPLICIT|INTENT|ASSOCIATE|"
                        r"CONTINUE|GOTO|GO\s+TO|WHERE|FORALL|NULLIFY|BLOCK|INTERFACE|MODULE|"
                        r"FUNCTION|SUBROUTINE|PURE|ELEMENTAL|RECURSIVE)\b", re.IGNORECASE)
ROR = [(".LT.", ".LE."), (".LE.", ".LT."), (".GT.", ".GE."), (".GE.", ".GT."),
       (".EQ.", ".NE."), (".NE.", ".EQ."), ("<=", "<"), (">=", ">"), ("==", "/="), ("/=", "==")]


def code_part(line):
    """The line without its comment, and with string literals blanked."""
    out, q = [], None
    for ch in line:
        if q:
            out.append(" ")
            if ch == q:
                q = None
        elif ch in "'\"":
            q = ch
            out.append(" ")
        elif ch == "!":
            break
        else:
            out.append(ch)
    return "".join(out)


def binary_ops(code, ops):
    """Positions of binary operators ops in code (not unary, not ** or numeric exponents)."""
    for m in re.finditer("[" + re.escape(ops) + "]", code):
        i, ch = m.start(), m.group()
        if code[i - 1:i + 1] == "**" or code[i:i + 2] == "**" or code[i:i + 2] == "/=" \
                or code[i - 1:i + 1] == "(/" or code[i:i + 2] == "/)" or code[i - 1:i + 1] == "=>":
            continue
        prev = code[:i].rstrip()
        if not prev or prev[-1] in "(=,*/+-<>:" or prev.upper().endswith((".AND.", ".OR.", ".NOT.",
                                                                          ".LT.", ".LE.", ".GT.",
                                                                          ".GE.", ".EQ.", ".NE.")):
            continue                                    # unary sign
        if ch in "+-" and re.search(r"\d\.?\d*[EeDd]$", prev):
            continue                                    # exponent of a literal: 1.0D-6
        yield i, ch


def candidates(line):
    code = code_part(line)
    if not code.strip() or SKIP.search(line) or code.rstrip().endswith("&") and "=" not in code:
        return
    swap = {"+": "-", "-": "+", "*": "/", "/": "*"}
    for i, ch in binary_ops(code, "+-*/"):
        yield "AOR", line[:i] + swap[ch] + line[i + 1:]
    up = code.upper()
    for a, b in ROR:
        for m in re.finditer(re.escape(a), up):
            i = m.start()
            if a == "/=" and (code[i - 1:i] == "(" or code[i + 2:i + 3] == ")"):
                continue                                # (/ ... /) array constructor
            yield "ROR", line[:i] + b + line[i + len(a):]
    for m in re.finditer(r"(?<![<>=/])([<>])(?!=)", code):
        yield "ROR", line[:m.start()] + {"<": "<=", ">": ">="}[m.group(1)] + line[m.end():]
    for a, b in ((".AND.", ".OR."), (".OR.", ".AND.")):
        for m in re.finditer(re.escape(a), up):
            yield "LCR", line[:m.start()] + b + line[m.end():]
    for a, b in (("MAX(", "MIN("), ("MIN(", "MAX(")):
        for m in re.finditer(r"\b" + re.escape(a), up):
            yield "MXN", line[:m.start()] + b + line[m.end():]
    m = re.match(r"^(\s*(?:ELSE\s*)?IF\s*)\(", code, re.IGNORECASE)
    if m:
        depth, j = 0, len(m.group(1))
        for k in range(j, len(code)):
            depth += code[k] == "("
            depth -= code[k] == ")"
            if depth == 0:
                yield "NEG", line[:j] + "(.NOT." + line[j:k + 1] + ")" + line[k + 1:]
                break
    if re.match(r"^\s*[A-Za-z]\w*(\([^=]*\))?(%\w+(\([^=]*\))?)*\s*=[^=]", code) \
            and not NOT_ASSIGN.match(code) and not code.rstrip().endswith("&") and ";" not in code:
        indent = re.match(r"^\s*", line).group()
        yield "DEL", indent + "CONTINUE  !MUTANT deleted: " + line.strip()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("lines_json")
    ap.add_argument("out")
    ap.add_argument("--n", type=int, default=300)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--files", nargs="*", default=DEFAULT_FILES)
    ap.add_argument("--root", default=str(Path(__file__).resolve().parents[2]))
    a = ap.parse_args()
    root = Path(a.root)
    executed = json.loads(Path(a.lines_json).read_text())
    pool = {}
    for path, lines in executed.items():
        rel = Path(path).as_posix()
        rel = "SourceCode/" + rel.split("SourceCode/", 1)[-1]
        if not any(fnmatch.fnmatch(rel, g) for g in a.files):
            continue
        src = (root / rel).read_text(encoding="latin-1").splitlines()
        muts = []
        for ln, tests in lines.items():
            text = src[int(ln) - 1]
            for op, new in candidates(text):
                if new != text:
                    muts.append({"file": rel, "line": int(ln), "op": op, "old": text, "new": new,
                                 "tests": sorted(set(tests))})
        if muts:
            pool[rel] = muts
    rnd = random.Random(a.seed)
    total = sum(len(v) for v in pool.values())
    chosen = []
    for rel, muts in sorted(pool.items()):
        k = max(1, round(a.n * len(muts) / total))
        chosen += rnd.sample(muts, min(k, len(muts)))
    rnd.shuffle(chosen)
    for i, m in enumerate(chosen, 1):
        m["id"] = i
    Path(a.out).write_text(json.dumps(chosen, indent=1))
    ops = {}
    for m in chosen:
        ops[m["op"]] = ops.get(m["op"], 0) + 1
    print(f"{len(chosen)} mutants from {total} candidates in {len(pool)} files; by operator {ops}")


if __name__ == "__main__":
    main()
