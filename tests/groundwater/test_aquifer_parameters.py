"""Aquifer parameters given three ways: the SampleModel's parametric grid with an
aquifer parameter overwrite file (OVRWRTFL), and every node listed in the
groundwater main file (NGROUP 0) with a hydraulic conductivity anomaly
(NEBK > 0).

The SampleModel's single parametric grid node gives every node and layer
Kh 50 ft/day, Ss 1e-6 /ft, Sy 0.25, aquitard Kv 0.2 and aquifer Kv 1 ft/day.
The overwrite file (Class_AppGW.f90 OverwriteParameters) then changes
single nodes and layers, in its own units (Kh per hour, Kv with a factor of
0.5), skips a node that is not in the model and leaves negative values (and
the subsidence parameters) alone; the anomaly sets Kh at the four vertices of
an element in each layer. The node-by-node file writes the same values
directly. So:

- the two runs are the same model: every output identical;
- both differ from the SampleModel (the changes matter);
- the parameters the library reports (model loaded for inquiry from the
  inputs, and from the inquiry data file, which reads the groundwater file
  again) are the values written, everywhere.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "11/30/1990_24:00"
GW_MAIN = "GW/GW_MAIN.dat"
BASE = {"kh": 50.0, "ss": 1.0e-6, "sy": 0.25, "aqtkv": 0.2, "kv": 1.0}
ANOMALY_ELEMENT = 100              # vertices 104, 105, 126, 125
ANOMALY_KH = (30.0, 48.0)          # ft/day, layers 1 and 2

# overwrite file rows: node, layer, Kh (ft/hour), Ss (x 1e-6), Sy, aquitard Kv, Kv (x 0.5),
# elastic and inelastic storage coefficients; negative = keep
OVERWRITES = [
    (100, 1, 2.5, -1, 0.15, -1, 1.0, -1, -1),
    (101, 2, -1, 3.0, -1, 0.1, -1, -1, -1),
    (99999, 1, 1.0, 1.0, 1.0, 1.0, 1.0, -1, -1),      # not a node: skipped
]


def expected_parameters(model):
    """{name: (layers x nodes)} of the parameters as written (Ss per unit thickness)."""
    ids, _, _ = model.nodes()
    index = {int(n): i for i, n in enumerate(ids)}
    p = {k: np.full((2, len(ids)), v) for k, v in BASE.items()}
    eids, verts, _ = model.elements()
    for n in verts[list(eids).index(ANOMALY_ELEMENT)]:
        if n > 0:
            for layer, kh in enumerate(ANOMALY_KH):
                p["kh"][layer, index[int(n)]] = kh
    p["kh"][0, index[100]] = 2.5 * 24.0
    p["sy"][0, index[100]] = 0.15
    p["kv"][0, index[100]] = 1.0 * 0.5
    p["ss"][1, index[101]] = 3.0e-6
    p["aqtkv"][1, index[101]] = 0.1
    return p


def _anomaly_nodes(model):
    eids, verts, _ = model.elements()
    return [int(n) for n in verts[list(eids).index(ANOMALY_ELEMENT)] if n > 0]


def with_overwrite_file(m):
    """The parametric grid as given, then the overwrite file (with the anomaly's
    conductivities as overwrites at its vertices, in ft/hour)."""
    rows = list(OVERWRITES)
    for n in _anomaly_nodes(m):
        for layer, kh in enumerate(ANOMALY_KH, start=1):
            rows.append((n, layer, kh / 24.0, -1, -1, -1, -1, -1, -1))
    text = ["C  aquifer parameter overwrite file\n",
            f"    {len(rows)}                          / NWRITE\n",
            "C  FKH   FS     FN    FV    FL    FSCE  FSCI\n",
            "   1.0   1E-6   1.0   1.0   0.5   1.0   1.0\n",
            "    1hour                      / TUNITKH\n",
            "    1day                       / TUNITV\n",
            "    1day                       / TUNITL\n"]
    text += ["   " + "  ".join(str(v) for v in r) + "\n" for r in rows]
    h._write(m.sim / "GW" / "Overwrite.dat", text)
    gw.set_entry(m.sim / GW_MAIN, "OVRWRTFL", r"GW\Overwrite.dat")


def node_by_node(m):
    """NGROUP 0: every node's parameters in the groundwater main file (the same
    factors FKH FS FN FV FL as the parametric grid), and the anomaly."""
    path = m.sim / GW_MAIN
    lines = h._read(path)
    data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l) and not l.lstrip().startswith("*")]
    i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
    i_tunitl = next(i for i in data if re.search(r"/\s*TUNITL\b", lines[i]))
    i_nebk = next(i for i in data if re.search(r"/\s*NEBK\b", lines[i]))
    lines[i_group] = lines[i_group].replace("1", "0", 1)
    ids, _, _ = m.nodes()
    p = expected_parameters(m)
    rows = []
    for k, n in enumerate(ids):
        for layer in range(2):
            ss = 3.0 if (int(n), layer) == (101, 1) else 1.0      # times FS = 1e-6
            vals = [p["kh"][layer, k], ss, p["sy"][layer, k], p["aqtkv"][layer, k], p["kv"][layer, k]]
            if int(n) in _anomaly_nodes(m):
                vals[0] = BASE["kh"]                       # the anomaly sets these
            head = f"  {int(n):5d}" if layer == 0 else "       "
            rows.append(head + "".join(f"  {float(v)!r}" for v in vals) + "\n")
    anomaly = [f"     1   {ANOMALY_ELEMENT}   {ANOMALY_KH[0]!r}   {ANOMALY_KH[1]!r}\n"]
    nebk_line = lines[i_nebk].replace("0", "1", 1)
    # remove the parametric grid data between TUNITL and NEBK, and write the nodes there
    keep = [l for j, l in enumerate(lines[i_tunitl + 1:i_nebk], start=i_tunitl + 1) if j not in data]
    after = lines[i_nebk + 1:]
    i_tunith = next(j for j, l in enumerate(after) if re.search(r"/\s*TUNITH\b", l))
    lines = (lines[:i_tunitl + 1] + keep + rows + [nebk_line] + after[:i_tunith + 1] + anomaly
             + after[i_tunith + 1:])
    h._write(path, lines)


def aquifer_parameters(model):
    """The parameters from the model loaded for inquiry from the inputs, and from
    a second one loaded from the inquiry data file the first wrote."""
    import os

    def query(m):
        kh, kv, aqtkv, sy, ss = m.get_aquifer_parameters()
        return {"kh": kh, "kv": kv, "aqtkv": aqtkv, "sy": sy, "ss": ss,
                "kh1": m.get_aquifer_horizontal_k(), "kv1": m.get_aquifer_vertical_k(),
                "aqtkv1": m.get_aquitard_vertical_k(), "sy1": m.get_aquifer_specific_yield(),
                "ss1": m.get_aquifer_specific_storage()}

    out = {"input_" + k: np.asarray(v) for k, v in query(model).items()}
    out["data_file"] = np.array(os.path.exists("IW_ModelData_ForInquiry.bin"))
    return out


def aquifer_parameters_from_data_file(model):
    return {"file_" + k: np.asarray(v) for k, v in {
        "kh": model.get_aquifer_horizontal_k(), "kv": model.get_aquifer_vertical_k(),
        "aqtkv": model.get_aquitard_vertical_k(), "sy": model.get_aquifer_specific_yield(),
        "ss": model.get_aquifer_specific_storage(), "all": np.array(model.get_aquifer_parameters())}.items()}


@pytest.fixture(scope="module")
def runs(scenarios):
    base = scenarios.run("gw_par_base", end=END)[0]
    ovr = scenarios.run("gw_par_overwrite", with_overwrite_file, end=END)[0]
    direct = scenarios.run("gw_par_nodes", node_by_node, end=END)[0]
    return base, ovr, direct


@pytest.fixture(scope="module")
def reported(runs):
    out = {}
    for name, m in zip(("overwrite", "nodes"), runs[1:]):
        r = m.run_api(aquifer_parameters, inquiry=True)
        r.update(m.run_api(aquifer_parameters_from_data_file, inquiry=True, keep_inquiry_data=True))
        out[name] = r
    return out


def test_overwrite_file_is_the_node_by_node_input(runs):
    _, ovr, direct = runs
    diffs = h.output_differences(ovr.dir / "Results", direct.dir / "Results")
    assert not diffs, "; ".join(diffs[:6])


def test_changed_parameters_change_the_heads(runs):
    base, ovr, _ = runs
    diffs = h.output_differences(base.dir / "Results", ovr.dir / "Results")
    assert any(d.startswith("GWHeadAll.out") for d in diffs), diffs


def test_skipped_node_is_reported(runs):
    """The overwrite file's node 99999 is not in the model: skipped, with a message."""
    _, ovr, _ = runs
    log = (ovr.dir / "runner.log").read_text(encoding="latin-1")
    assert "Node number 99999 listed for aquifer parameter overwrite is not part of the model" in log


@pytest.mark.parametrize("name", ["overwrite", "nodes"])
def test_reported_parameters_are_the_values_written(runs, reported, name):
    """Kh, Kv, aquitard Kv and Sy as written, both ways, all at once and one by one;
    the storage coefficient is Ss times the thickness less the 10 ft of interbeds
    in layer 2, and Sy in the unconfined top layer."""
    base, _, _ = runs
    r = reported[name]
    assert bool(r["data_file"])
    p = expected_parameters(base)
    _, gse, tops, bottoms = base.strata()
    stor = p["ss"] * (tops - bottoms - 10.0)
    stor[0] = p["sy"][0]
    p["ss"] = stor
    for k in ("kh", "kv", "aqtkv", "sy", "ss"):
        for key in (f"input_{k}", f"input_{k}1", f"file_{k}"):
            np.testing.assert_allclose(r[key], p[k], rtol=1e-12, atol=0, err_msg=f"{name} {key}")
    for i, k in enumerate(("kh", "kv", "aqtkv", "sy", "ss")):
        np.testing.assert_array_equal(r["file_all"][i], r[f"file_{k}"], err_msg=k)
