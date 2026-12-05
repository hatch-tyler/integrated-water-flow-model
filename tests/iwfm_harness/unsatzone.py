"""Edits of the SampleModel's unsaturated zone file (Simulation/UnsatZone.dat,
Package_AppUnsatZone.f90 New / ReadUnsatZoneParameters / ReadInitialConditions).

Layout in the order IWFM reads it: version, NUNSAT, UZCONV, UZITERMX, UZBUDFL,
UZZBUDFL, UZFNFL, NGROUP, factors (FX FD FK), TUNITZ; with NGROUP 0 one row
per element ``IE`` and ``PD PN PI PK PRHC`` for each layer; with NGROUP > 0
the parametric grid groups (element range, NDP, NEP, element rows, node rows
``ID PX PY`` and layer 1's parameters, then one row per further layer); then
the initial moisture: one row ``0`` and a content per layer for all elements,
or one row per element.
"""
from . import _is_comment, _read, _write

PATH = "UnsatZone.dat"


def _lines(model):
    path = model.sim / PATH
    lines = _read(path)
    data = [i for i, l in enumerate(lines) if l.strip() and not _is_comment(l)]
    return path, lines, data


def element_rows(model):
    """{element id: line index} of the NGROUP 0 parameter rows."""
    _, lines, data = _lines(model)
    return {int(lines[i].split()[0]): i for i in data if len(lines[i].split()) == 11 and "/" not in lines[i]}


def layer_parameters(model, element=1):
    """[PD PN PI PK PRHC] of each layer of an element (text)."""
    _, lines, _ = _lines(model)
    f = lines[element_rows(model)[element]].split()[1:]
    return [f[5 * k:5 * k + 5] for k in range(len(f) // 5)]


def set_parameters(model, element, layer, index, value):
    """Set parameter ``index`` (0 PD, 1 PN, 2 PI, 3 PK, 4 PRHC) of a layer (from 1)
    of an element's row."""
    path, lines, _ = _lines(model)
    i = element_rows(model)[element]
    f = lines[i].split()
    f[1 + 5 * (layer - 1) + index] = str(value)
    lines[i] = "    " + "   ".join(f) + "\n"
    _write(path, lines)


def set_element_id(model, element, new_id):
    path, lines, _ = _lines(model)
    i = element_rows(model)[element]
    f = lines[i].split()
    f[0] = str(new_id)
    lines[i] = "    " + "   ".join(f) + "\n"
    _write(path, lines)


def to_parametric_grid(model):
    """Replace the element rows (all alike in the SampleModel) by one parametric
    grid group over every element with one parametric node (NDP 1, NEP 0)
    holding the same parameters."""
    path, lines, _ = _lines(model)
    rows = element_rows(model)
    params = {tuple(lines[i].split()[1:]) for i in rows.values()}
    if len(params) != 1:
        raise ValueError(f"{path}: the element rows differ")
    p = list(params.pop())
    layers = [p[5 * k:5 * k + 5] for k in range(len(p) // 5)]
    ngroup = next(i for i in range(len(lines)) if not _is_comment(lines[i]) and "/ NGROUP" in lines[i])
    lines[ngroup] = "     1                               / NGROUP\n"
    first, last = min(rows.values()), max(rows.values())
    # the element list may run over several lines, up to the next comment line
    group = [f"    1-{max(rows)}\n", "C\n", "    1     / NDP\n", "    0     / NEP\n",
             "    1   0.0   0.0   " + "   ".join(layers[0]) + "\n"]
    group += ["                    " + "   ".join(l) + "\n" for l in layers[1:]]
    lines[first:last + 1] = group
    _write(path, lines)


def initial_row(model):
    """Line index of the initial conditions row for all elements (``0 ...``)."""
    _, lines, data = _lines(model)
    hits = [i for i in data if lines[i].split()[:1] == ["0"] and "/" not in lines[i] and i > max(element_rows(model).values(), default=0)]
    if len(hits) != 1:
        raise ValueError("expected one initial conditions row for all elements")
    return hits[0]


def set_initial_by_element(model, values, ids=None):
    """List the initial moisture by element: ``values`` (one per layer) for each
    element id in ``ids`` (default 1..400)."""
    path, lines, _ = _lines(model)
    i = initial_row(model)
    ids = ids if ids is not None else range(1, 401)
    lines[i:i + 1] = [f"    {e}   " + "   ".join(str(v) for v in values) + "\n" for e in ids]
    _write(path, lines)


def set_entry(model, tag, value):
    path, lines, data = _lines(model)
    hits = [i for i in data if lines[i].split("/")[-1].split()[:1] == [tag]]
    if len(hits) != 1:
        raise ValueError(f"{path}: expected one '/ {tag}' line")
    lines[hits[0]] = f"     {value}   / {tag}\n"
    _write(path, lines)
