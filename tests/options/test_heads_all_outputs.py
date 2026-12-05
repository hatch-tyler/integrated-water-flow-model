"""Groundwater heads at all nodes printed to HEC-DSS, read back by the library
and read again by IWFM as a daily DSS time series input.

GWALLOUTFL with a .dss extension prints the heads of every node and layer as
one daily record per node and layer (/IWFM/L<layer>:GW<node>/HEAD//1DAY/
GW_HEAD_AT_ALL_NODES/; TSDFileHandler.f90 PrepareTSDOutputFile,
Class_DSSFileType.f90 WriteRegularIntervalMatrix_DssOutFile). The model
loaded for inquiry copies that file into HDF (GWHydrograph.f90
TransferAllHeadOut_To_HDF), reading it as a matrix of layers x nodes
(Real2DTSDataInFile_AsDSSFile_New, ReadRegularIntervalMatrix_DssInFile and
its cache): the heads it returns must be the heads the hydrographs (text)
print, within the text precision and single precision rounding.

The same file then serves as an input: the time series specified heads of
the SampleModel's east boundary (BoundTSD.dat column 1, 310 ft) read from the
DSS record of node 412 (GWHyd2) instead, so these nodes must take the heads
node 412 had in the first run, day by day. A run that goes on past the end
of the record (HEC-DSS returns its missing value -901 there) must stop with a
message instead of taking -901 (or anything else) as the specified head.

A text file of heads at all nodes may have any text extension IWFM knows
(.out, .dat, .in, ...): the library names its HDF copy after the file
without its extension, and must look for it under that name (Class_AppGW.f90
GetGWHeads_ForALayer_GivenAppGW used to replace the last three characters, so
GWHeadAll.in was looked for as GWHeadAllhdf and the heads were read again
from the text file, which failed).
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import outputs

END = "11/30/1990_24:00"          # 61 daily steps
NODE = 412                        # GWHyd2, layer 1
EAST = [21, 42, 63, 84, 105, 126, 147, 168, 189, 210, 231, 252, 273, 294, 315, 336, 357, 378, 399,
        420, 441]                 # specified heads from BoundTSD.dat column 1


def _heads_to_dss(m):
    h.set_tagged_value(m.sim / "GW" / "GW_MAIN.dat", "GWALLOUTFL", r"..\Results\GWHeadAll.dss")


@pytest.fixture(scope="module")
def dss_run(scenarios):
    return scenarios.run("dss_heads_all", _heads_to_dss, end=END)[0]


def heads_by_layer(model):
    """Heads of every layer at every time step, from the model loaded for inquiry."""
    out = {}
    for layer in range(1, model.get_n_layers() + 1):
        dates, heads = model.get_gwheads_foralayer(layer)
        out[f"L{layer}"] = np.asarray(heads)
    out["dates"] = np.asarray(dates).astype("datetime64[D]").astype(np.int64)
    out["ids"] = np.asarray(model.get_node_ids())
    return out


@pytest.fixture(scope="module")
def read_back(dss_run):
    return dss_run.run_api(heads_by_layer, inquiry=True)


def _hydrographs(m):
    """{(node, layer): (values, half ulps)} of the hydrographs printed at a node,
    per time step after the initial heads, from GWHyd.out (its LAYER and NODE
    header rows name them; NODE 0 is a hydrograph at x-y)."""
    path = m.dir / "Results" / "GWHyd.out"
    head = {}
    for line in h._read(path):
        mt = re.match(r"^\*\s+(LAYER|NODE)\s+(.*)$", line)
        if mt:
            head[mt.group(1)] = [int(t) for t in mt.group(2).split()]
    rows = outputs.dated_rows(path)
    vals, ulps = zip(*(outputs.tokens_to_arrays(r) for r in list(rows.values())[1:]))
    vals, ulps = np.array(vals), np.array(ulps)
    return {(n, k): (vals[:, j], ulps[:, j]) for j, (n, k) in enumerate(zip(head["NODE"], head["LAYER"]))
            if n > 0}, list(rows)[1:]


def test_dss_file_holds_the_heads(dss_run):
    """The heads are printed to the DSS file, not to a text file."""
    p = dss_run.dir / "Results" / "GWHeadAll.dss"
    assert p.exists() and p.stat().st_size > 0
    assert not (dss_run.dir / "Results" / "GWHeadAll.out").exists()


def test_heads_read_from_dss_are_the_simulated_heads(dss_run, read_back):
    """Every hydrograph at a node equals the head the library reads from the DSS
    file for that node and layer, at every time step (DSS keeps single precision)."""
    hyd, dates = _hydrographs(dss_run)
    assert len(dates) == 61 and len(read_back["dates"]) == 61
    ids = list(read_back["ids"])
    assert len(hyd) >= 30
    bad = []
    for (node, layer), (vals, ulp) in hyd.items():
        dss = read_back[f"L{layer}"][:, ids.index(node)]
        err = np.abs(dss - vals)
        tol = ulp + 2.0 ** -23 * np.abs(vals) + 1e-9
        if np.any(err > tol):
            bad.append(f"node {node} layer {layer}: {dss[np.argmax(err - tol)]} vs {vals[np.argmax(err - tol)]}")
    assert not bad, "; ".join(bad[:5])


def _boundary_from_dss(source):
    def setup(m):
        import shutil
        shutil.copy(source, m.sim / "GW" / "Heads.dss")
        path = m.sim / "GW" / "BoundTSD.dat"
        lines = h._read(path)
        data = h._data_lines(lines)
        # keep NBTSD ... NFQHTS, name the DSS file and give its pathname instead of the rows
        head = [lines[i] for i in data[:5]]
        h._write(path, [ln for i, ln in enumerate(lines) if i < data[0]] + head + [
            "        GW\\Heads.dss         / DSSFL\n",
            f"    1    /IWFM/L1:GW{NODE}/HEAD//1DAY/GW_HEAD_AT_ALL_NODES/\n"])
    return setup


@pytest.fixture(scope="module")
def boundary_run(scenarios, dss_run):
    return scenarios.run("dss_heads_boundary", _boundary_from_dss(dss_run.dir / "Results" / "GWHeadAll.dss"),
                         end=END)[0]


def test_specified_heads_read_from_daily_dss_record(dss_run, read_back, boundary_run):
    """The east boundary nodes, specified heads from BoundTSD.dat column 1, take
    the heads node 412 had in the first run, read day by day from its DSS record."""
    ids = list(read_back["ids"])
    expected = read_back["L1"][:, ids.index(NODE)]
    assert np.ptp(expected) > 0.01        # a head that changes from day to day
    rows = outputs.dated_rows(boundary_run.dir / "Results" / "GWHeadAll.out")
    assert len(rows) == 62                # initial heads and 61 steps
    nn = len(ids)
    got = []
    for tokens in list(rows.values())[1:]:
        layer1 = np.array([float(t) for t in tokens[:nn]])
        got.append(layer1[[ids.index(n) for n in EAST]])
    got = np.array(got)
    np.testing.assert_allclose(got, np.repeat(expected[:, None], len(EAST), axis=1), rtol=0, atol=6e-3)


def test_run_past_the_end_of_the_dss_record_stops(scenarios, dss_run):
    """With the DSS record ending on 11/30/1990, a run to 12/31/1990 stops on
    12/01 with a message naming the data that could not be read."""
    m = scenarios.model("dss_heads_past_end")
    m.set_end("12/31/1990_24:00")
    _boundary_from_dss(dss_run.dir / "Results" / "GWHeadAll.dss")(m)
    with pytest.raises(RuntimeError) as err:
        m.run()
    text = " ".join(str(err.value).replace("\n*", " ").split())
    assert "timeseries boundary conditions data could not be retrieved from the DSS file" in text, text[-1500:]
    assert "TIME STEP 61 AT 11/30/1990_24:00" in text and "TIME STEP 63 AT" not in text


def test_heads_file_with_two_letter_extension(scenarios):
    """Heads printed to GWHeadAll.in are read back for inquiry (from their HDF
    copy GWHeadAll.hdf) as printed, layer 1 at every time step."""
    def setup(m):
        h.set_tagged_value(m.sim / "GW" / "GW_MAIN.dat", "GWALLOUTFL", r"..\Results\GWHeadAll.in")
    m, _ = scenarios.run("heads_all_in", setup, end="10/05/1990_24:00")
    r = m.run_api(heads_by_layer, inquiry=True)
    assert (m.dir / "Results" / "GWHeadAll.hdf").exists()
    nn = len(r["ids"])
    rows = list(outputs.dated_rows(m.dir / "Results" / "GWHeadAll.in").values())[1:]
    vals, ulps = zip(*(outputs.tokens_to_arrays(t[:nn]) for t in rows))
    assert r["L1"].shape == (5, nn)
    assert np.all(np.abs(r["L1"] - np.array(vals)) <= np.array(ulps))
