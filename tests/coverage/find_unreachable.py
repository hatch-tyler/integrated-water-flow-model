"""List the IWFM procedures that no program or library export can call, for gcovr to leave out
of the coverage figure (tests/coverage/gcovr_unreachable.cfg, read by run_coverage.sh).

    python tests/coverage/find_unreachable.py            # rewrite gcovr_unreachable.cfg
    python tests/coverage/find_unreachable.py --check    # exit 1 if it is out of date

Run it after every upstream merge and review the difference (git diff): code that becomes
unreachable is excluded, code that becomes reachable is counted again.

How a procedure is proven unreachable. Every SUBROUTINE/FUNCTION in SourceCode/ is a node. A
name used in a procedure's body is an edge to every procedure that name can mean: a procedure
of that name (in any module), the procedures bound to a type-bound binding of that name (in any
type) and the procedures of a generic interface or generic binding of that name. The roots are
the PROGRAM bodies, BIND(C) procedures (the library's exports), FINAL procedures, defined
operators and assignments, and procedure pointers initialised in module declarations. A
procedure no root reaches cannot run, whatever the input. Name clashes only add edges, so
the analysis can call a dead procedure reachable but never a reachable one dead.

Only module procedures are listed (gcov names them __<module>_MOD_<name>, unique); procedures
contained in an unreachable procedure stay counted, since gcov's names for them (name.N) are
not unique across files.

Two more kinds of procedure are left out, each with its reason in the list:
- procedures only Simulation_MM reaches: it needs Intel coarrays, so the gfortran coverage
  build cannot compile it and nothing it alone calls can run there;
- CUT below: procedures a call can name but that cannot run, as checked by hand (a generic
  specific no call's arguments match, a branch whose condition is constant). Review CUT after
  an upstream merge too.

Policy (see the 90% coverage goal): dead code the fork adds is deleted instead; this list is
for upstream DWR code, which stays in the source so that upstream releases merge cleanly.
"""
import collections
import os
import re
import sys

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..'))
CFG = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'gcovr_unreachable.cfg')
# Programs run_coverage.sh does not build: their procedures are not in the coverage figure (their
# PROGRAM bodies still count as roots, since they call kernel code)
NOT_BUILT = ('SourceCode/IWFM2OBS/', 'SourceCode/CalcTypeHyd/', 'SourceCode/ResultsExtract/',
             'SourceCode/Simulation_MM/', 'SourceCode/tests/')

# Programs whose procedures only count as reached for the coverage figure if another root reaches
# them too (not compiled by the gfortran coverage build)
NOT_COVERED_ROOTS = ('SourceCode/Simulation_MM/',)

# (module, procedure) that cannot run although a call names them, checked by hand: reason
_RZ_OPEN = ('root zone {v} always keeps its land use area files open for inquiry '
            '(KeepsLandUseFilesOpenForInquiry is .TRUE.), so Model GetLandUseAreasForTimePeriod '
            'never asks it to open them')
CUT = {
    ('package_model', 'setstaticcomponent_alldatasupplied'):
        'specific of the generic Model%New whose arguments no call matches',
    ('package_model', 'setallcomponents_withoutbinfile_alldatasupplied'):
        'specific of the generic Model%New whose arguments no call matches',
}
for _v, _mods in (('v4.0/v4.01', ('rootzone_v40', 'class_nonpondedaglanduse_v40', 'class_pondedaglanduse_v40',
                                  'class_urbanlanduse_v40', 'class_nativeriparianlanduse_v40')),
                  ('v5.0', ('rootzone_v50', 'class_aglanduse_v50', 'class_urbanlanduse_v50',
                            'class_nativeriparianlanduse_v50'))):
    for _m in _mods:
        _p = _m + '_getlanduseareasfortimeperiod_filenotopen' if _m.startswith('rootzone') else 'getareasfortimeperiod_filenotopen'
        CUT[(_m, _p)] = _RZ_OPEN.format(v=_v)

HDR = re.compile(r'^(?:(?:pure|elemental|recursive|impure|non_recursive|module)\s+)*'
                 r'(?:(?:integer|real|logical|character|complex|double\s+precision|type\s*\([^)]*\)|class\s*\([^)]*\))'
                 r'(?:\s*\([^)]*\)|\s*\*\s*\d+)?\s*)?'
                 r'(?:(?:pure|elemental|recursive|impure)\s+)*(subroutine|function)\s+([a-z_]\w*)')
END = re.compile(r'^end(?:\s*(subroutine|function|program|module|interface|type|submodule))?\b'
                 r'(?!\s*(?:if|do|select|where|forall|associate|block|critical|enum))')
TOK = re.compile(r'[a-z_][a-z0-9_]*')


def logical_lines(path):
    """(physical line number, joined lowercase code) with strings and comments removed;
    OpenMP conditional lines (!$ ...) are code."""
    buf, start = '', None
    for n, raw in enumerate(open(path, encoding='latin-1'), 1):
        l = re.sub(r"'[^']*'|\"[^\"]*\"", "''", raw.rstrip('\r\n'))
        s = l.lstrip()
        if s.startswith('!$') and not s.lower().startswith('!$omp'):
            l = l.replace('!$', '  ', 1)
        l = l.split('!')[0].lower()
        s = l.strip()
        if s.startswith('#'):
            continue
        if s.startswith('&'):
            s = s[1:]
        if start is None:
            start = n
        if s.endswith('&'):
            buf += s[:-1] + ' '
            continue
        buf += s
        if buf.strip():
            yield start, n, buf.strip()
        buf, start = '', None


class Proc:
    def __init__(self, rel, name, line, module, host):
        self.rel, self.name, self.line, self.module, self.host = rel, name, line, module, host
        self.end = line
        self.tokens = collections.Counter()

    @property
    def mangled(self):
        return f'__{self.module}_MOD_{self.name}'


def parse():
    procs, byname = [], collections.defaultdict(list)
    alias = collections.defaultdict(set)      # binding / generic name -> procedure or binding names
    root_names, root_procs, root_tokens = set(), [], collections.Counter()
    mm_tokens = collections.Counter()
    for root, _, files in os.walk(os.path.join(REPO, 'SourceCode')):
        for f in sorted(files):
            if not f.lower().endswith(('.f90', '.f')):
                continue
            path = os.path.join(root, f)
            rel = os.path.relpath(path, REPO).replace('\\', '/')
            stack = []       # (kind, payload): mod/prog/type/iface/ifbody/proc
            for n, nlast, l in logical_lines(path):
                top = stack[-1][0] if stack else None
                m_end = END.match(l)
                if m_end and stack:
                    kind = m_end.group(1)
                    if kind == 'interface':
                        while stack and stack[-1][0] != 'iface':
                            stack.pop()
                        if stack:
                            stack.pop()
                        continue
                    e = stack.pop()
                    if e[0] == 'proc':
                        e[1].end = nlast
                    continue
                if re.match(r'^(abstract\s+)?interface\b', l):
                    op = re.match(r'^interface\s+(?:operator|assignment)\s*\(', l)
                    g = re.match(r'^interface\s+([a-z_]\w*)', l)
                    stack.append(('iface', 'op' if op else (g.group(1) if g else None)))
                    continue
                if top == 'iface':
                    mp = re.match(r'^(?:module\s+)?procedure\s*(?:::)?\s*(.+)$', l)
                    if mp:
                        names = TOK.findall(mp.group(1))
                        if stack[-1][1] == 'op':
                            root_names.update(names)
                        elif stack[-1][1]:
                            alias[stack[-1][1]].update(names)
                        continue
                    if HDR.match(l):
                        stack.append(('ifbody', None))
                    continue
                if top == 'ifbody':
                    if HDR.match(l):
                        stack.append(('ifbody', None))
                    continue
                if re.match(r'^program\s+\w+', l):
                    stack.append(('prog', None))
                    continue
                mm = re.match(r'^(?:sub)?module\s+(?!procedure)(\w+)', l)
                if mm:
                    stack.append(('mod', mm.group(1)))
                    continue
                if re.match(r'^type\s*(,[^:]*)?::\s*\w+|^type\s+\w+\s*$', l):
                    stack.append(('type', None))
                    continue
                if top == 'type':
                    bp = re.match(r'^procedure\s*(\([^)]*\))?\s*(,[^:]*)?::\s*(.+)$', l)
                    if bp:
                        if 'deferred' not in (bp.group(2) or ''):
                            for item in bp.group(3).split(','):
                                parts = [p.strip() for p in item.split('=>')]
                                if parts[0] and parts[-1]:
                                    alias[parts[0]].add(parts[-1])
                        continue
                    bg = re.match(r'^generic\s*(,[^:]*)?::\s*(.+?)\s*=>\s*(.+)$', l)
                    if bg:
                        names = TOK.findall(bg.group(3))
                        if bg.group(2).startswith(('operator', 'assignment')):
                            root_names.update(names)
                        else:
                            alias[bg.group(2)].update(names)
                        continue
                    bf = re.match(r'^final\s*::\s*(.+)$', l)
                    if bf:
                        root_names.update(TOK.findall(bf.group(1)))
                    continue
                h = HDR.match(l)
                if h:
                    host = stack[-1][1] if stack and stack[-1][0] == 'proc' else None
                    module = next((e[1] for e in reversed(stack) if e[0] == 'mod'), None)
                    p = Proc(rel, h.group(2), n, module, host)
                    procs.append(p)
                    byname[p.name].append(p)
                    if re.search(r'bind\s*\(\s*c', l):
                        root_procs.append(p)
                    stack.append(('proc', p))
                    continue
                cur = next((e for e in reversed(stack) if e[0] in ('proc', 'prog')), None)
                if cur is None:
                    if '=>' in l:          # module-level procedure pointer initialisation
                        root_tokens.update(TOK.findall(l.split('=>', 1)[1]))
                elif cur[0] == 'prog':
                    (mm_tokens if rel.startswith(NOT_COVERED_ROOTS) else root_tokens).update(TOK.findall(l))
                else:
                    cur[1].tokens.update(TOK.findall(l))
    return procs, byname, alias, root_names, root_procs, root_tokens, mm_tokens


def analyse():
    procs, byname, alias, root_names, root_procs, root_tokens, mm_tokens = parse()
    cache = {}

    def resolve(tok, seen=None):
        if tok in cache:
            return cache[tok]
        seen = set() if seen is None else seen
        if tok in seen:
            return set()
        seen.add(tok)
        out = {id(p) for p in byname.get(tok, ())}
        for a in alias.get(tok, ()):
            out |= resolve(a, seen)
        cache[tok] = out
        return out

    byid = {id(p): p for p in procs}
    callers = collections.defaultdict(set)
    for p in procs:
        for t in p.tokens:
            for q in resolve(t):
                if q != id(p):
                    callers[q].add(id(p))
    cut = {id(p) for p in procs if (p.module, p.name) in CUT}
    found = {(p.module, p.name) for p in procs}
    missing = sorted(k for k in CUT if k not in found)
    if missing:
        sys.exit(f'CUT names procedures that no longer exist: {missing}')

    def reach(tokens):
        work = [id(p) for p in root_procs]
        for t in set(root_names) | set(tokens):
            work += list(resolve(t))
        reached = set()
        while work:
            k = work.pop()
            if k in reached or k in cut:
                continue
            reached.add(k)
            for t in byid[k].tokens:
                work += [q for q in resolve(t) if q not in reached]
        return reached

    reached = reach(root_tokens)
    reached_mm = reach(root_tokens + mm_tokens)
    bound_as = collections.defaultdict(set)
    for b, impls in alias.items():
        for i in impls:
            if i != b:
                bound_as[i].add(b)
    dead = [p for p in procs if id(p) not in reached and p.host is None and p.module and not p.rel.startswith(NOT_BUILT)]
    rows = []
    for p in dead:
        cs = sorted({byid[c].name for c in callers[id(p)]})
        if (p.module, p.name) in CUT:
            why = CUT[(p.module, p.name)]
        elif id(p) in reached_mm:
            why = 'reached only from Simulation_MM (Intel coarrays; not built by the gfortran coverage run)'
        elif cs:
            why = 'called only from unreachable ' + ', '.join(cs[:4]) + (' ...' if len(cs) > 4 else '')
        elif bound_as.get(p.name):
            why = 'type-bound as ' + ', '.join('%' + b for b in sorted(bound_as[p.name])) + ', never called'
        else:
            why = 'never called'
        rows.append((p, why))
    return rows


def render(rows):
    nlines = sum(p.end - p.line + 1 for p, _ in rows)
    out = ['# Upstream procedures no program or library export can call (or only Simulation_MM, which the',
           '# coverage build cannot compile): gcovr leaves them out of',
           '# the coverage figure (run_coverage.sh: --config). Generated by find_unreachable.py; do not',
           '# edit by hand, rerun it after an upstream merge and review the difference.',
           f'# {len(rows)} procedures, {nlines} source lines.',
           '']
    last = None
    for p, why in sorted(rows, key=lambda r: (r[0].rel, r[0].line)):
        if p.rel != last:
            out += ['', f'# {p.rel}']
            last = p.rel
        out.append(f'# {p.line}-{p.end} {p.name}: {why}')
        out.append(f'exclude-function = {p.mangled}')
    return '\n'.join(out) + '\n'


def main():
    text = render(analyse())
    if '--check' in sys.argv:
        current = open(CFG).read() if os.path.exists(CFG) else ''
        if current != text:
            print(f'{CFG} is out of date: run tests/coverage/find_unreachable.py')
            sys.exit(1)
        return
    with open(CFG, 'w', newline='\n') as f:
        f.write(text)
    print(text.splitlines()[3])


if __name__ == '__main__':
    main()
