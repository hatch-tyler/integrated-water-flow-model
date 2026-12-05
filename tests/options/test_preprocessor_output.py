"""PreProcessor debug output (KDEB 1): the nodes each node is connected to and
the finite element stiffness matrix components of each element
(Package_Model.f90 PrintData_To_PPStandardOutputFile), checked against the
grid of Element.dat. The SampleModel's elements are squares, so each
element's six components (integrals of grad N_i . grad N_j over the element,
i < j, for the bilinear shape functions) are -1/6 for the four pairs of
nodes on an edge and -1/3 for the two pairs across a diagonal, whatever the
size of the square."""
import re
import subprocess

import numpy as np
import pytest

import iwfm_harness as h


@pytest.fixture(scope="module")
def output(sample_source, tmp_path_factory):
    exe = h.executable("PreProcessor")
    if exe is None:
        pytest.skip("no PreProcessor executable next to the library")
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp("pp_kdeb1"))
    h.set_tagged_value(m.pp / m.PP_FILE, "KDEB", "1")
    proc = subprocess.run([str(exe), m.PP_FILE], cwd=m.pp, capture_output=True, text=True,
                          encoding="latin-1", timeout=300, stdin=subprocess.DEVNULL)
    text = (m.pp / "PreprocessorMessages.out").read_text(encoding="latin-1")
    assert proc.returncode == 0, text[-2000:]
    return m, text


def _section(text, title):
    i = text.index(title)
    rows = []
    for line in text[i:].splitlines()[1:]:
        if not line.strip():
            if rows:
                break
            continue
        if not re.match(r"^\s*-?\d", line):
            break
        rows.append(line.split())
    return rows


def test_connected_nodes_are_the_element_neighbours(output):
    """Every node is listed once with its number of active layers, its top
    active layer and the nodes it shares an element with."""
    m, text = output
    ids, verts, _ = m.elements()
    neighbours = {}
    for v in verts:
        v = [n for n in v if n]
        for a in v:
            neighbours.setdefault(a, set()).update(n for n in v if n != a)
    rows = _section(text, "SURROUNDING GW NODES")
    nl = int(h.get_tagged_value(m.pp / "Strata.dat", "NL"))
    assert len(rows) == len(neighbours)
    for r in rows:
        node = int(r[0])
        assert int(r[1]) <= nl and 1 <= int(r[2]) <= nl, r
        assert set(int(x) for x in r[3:]) == neighbours[node], r


def test_square_elements_stiffness_components(output):
    """Each element's six components: four -1/6 (edges) and two -1/3
    (diagonals), printed to two decimals."""
    m, text = output
    ids, _, _ = m.elements()
    rows = _section(text, "ELEMENT MATRIX COMPONENTS")
    assert [int(r[0]) for r in rows] == list(ids)
    comps = np.array([[float(x) for x in r[1:]] for r in rows])
    assert comps.shape == (len(ids), 6)
    np.testing.assert_array_equal(np.sort(comps, axis=1), np.tile([-0.33, -0.33, -0.17, -0.17, -0.17, -0.17],
                                                                  (len(ids), 1)))
