"""Lake component v5.0: lake outflow from a rating table.

The SampleModel has one lake (v4.0) over ten elements whose ground surface is
250-270 ft. Reach 1 of the streams ends in the lake, and the lake's outflow goes to
stream node 11, the head of reach 2. v4.0 releases water only when the lake would
rise above its largest elevation, read from a time series file (285 ft in the
SampleModel): the excess spills. v5.0 (Class_AppLake_v50.f90) takes the largest
elevation from the last point of an outflow rating table and also releases the
table's outflow while the lake is between the table's first and last elevation.
The lake's storage table ends 10 ft above its highest ground surface, at 280 ft,
and v5.0 requires its rating table to end at or below that, so the tests use 280 ft
as the largest elevation (iwfm_harness.lake describes both input formats).

- With zero outflow at every rating table point, v5.0 is v4.0 with the largest
  elevation 280 ft.
- With a rating table that releases water from 260 ft up, the lake settles where
  the table's outflow balances the inflow from reach 1 (about 272 ft in the dry
  months; it fills to 280 ft and spills in the February floods). The outflow must
  then be the table's value at the lake elevation, the lake must not rise above
  280 ft, its budget must close, and what leaves the lake must arrive at stream
  node 11 (and what leaves reach 1 must arrive at the lake), with v4.0 and with
  v5.0 streams.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import lake, stream

END = "03/31/1991_24:00"   # six months: the dry fall and the February floods
MAX_ELEV = "280.0"         # ft: top of the lake's storage table (highest ground surface + 10 ft)
FLAT = [("260.0", "0.0"), (MAX_ELEV, "0.0")]
RATING = [("260.0", "0.0"), ("270.0", "5.0e7"), (MAX_ELEV, "5.0e8")]   # cu.ft./day


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


def _lake_v50(rating):
    return lambda m: lake.convert_to_v50(m, rating, factq="1.0", tunit="1DAY")


@pytest.fixture(scope="module")
def v40(scenarios):
    return _run(scenarios, "lake_v40_max280", lambda m: lake.set_max_elevation_v40(m, MAX_ELEV))


@pytest.fixture(scope="module")
def v50_flat(scenarios):
    return _run(scenarios, "lake_v50_flat", _lake_v50(FLAT))


@pytest.fixture(scope="module")
def v50_rating(scenarios):
    return _run(scenarios, "lake_v50_rating", _lake_v50(RATING))


@pytest.fixture(scope="module")
def v50_rating_strm_v50(scenarios):
    def setup(m):
        stream.convert_to_v50(m)
        _lake_v50(RATING)(m)
    return _run(scenarios, "lake_v50_rating_strm_v50", setup)


@pytest.fixture(scope="module")
def pywfm():
    import pywfm
    return pywfm


def _budget(pywfm, model, name):
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        return {n: b.get_values(i) for i, n in enumerate(b.get_location_names(), start=1)}
    finally:
        b.close_budget_file()


def _lake(pywfm, model):
    (v,) = _budget(pywfm, model, "LakeBud.hdf").values()
    return v


def _hdf(path):
    import h5py
    out = {}
    with h5py.File(path, "r") as f:
        f.visititems(lambda n, o: out.__setitem__(n, o[()]) if isinstance(o, h5py.Dataset) else None)
    return out


def _version(model, name):
    data = (model.dir / "Results" / name).read_bytes()
    found = set(re.findall(rb"(\d\.\d+)-\d{4}\.\d+\.\d+", data))
    assert len(found) == 1, found
    return found.pop().decode()


def _rating(elev):
    e = np.array([float(x) for x, _ in RATING])
    q = np.array([float(y) for _, y in RATING])
    return np.interp(elev, e, q)


def test_v50_lake_runs_v50(v50_flat):
    assert _version(v50_flat, "LakeBud.hdf") == "5.0"


def test_v50_without_rating_outflow_is_v40(v40, v50_flat):
    """A rating table with zero outflow ending at 280 ft is v4.0 with a largest
    elevation of 280 ft: the spill is computed the same way. The lake evaporation is
    computed differently: v4.0 sums, node by node, the smaller of the potential rate
    and the water depth over the node (Class_BaseAppLake.f90 ComputeLakeETa), v5.0
    takes the smaller of the potential volume over the whole lake area and the water
    in the lake (AppLake_v50_ComputeLakeETa). While every lake node is under water
    deeper than a day's evaporation (the lake stays at 280 ft here, its nodes at
    250-270 ft) both are the potential rate times the lake area, summed in a
    different order: the text outputs must be identical and the budgets equal to
    round-off."""
    diffs = [d for d in h.output_differences(v40.dir / "Results", v50_flat.dir / "Results")
             if not d.split(":")[0].split("/")[0].endswith(".hdf")]
    assert not diffs, "text outputs differ:\n" + "\n".join(diffs[:20])
    bad = []
    for p in sorted((v40.dir / "Results").glob("*.hdf")):
        a, b = _hdf(p), _hdf(v50_flat.dir / "Results" / p.name)
        assert set(a) == set(b), p.name
        for k, x in a.items():
            y = b[k]
            if x.dtype.kind not in "fiu":
                continue
            scale = np.abs(x).max() if x.size else 0.0
            if x.shape != y.shape or (x.size and np.abs(x.astype(float) - y.astype(float)).max() > 1e-10 * scale):
                bad.append(f"{p.name}/{k}")
    assert not bad, "outputs differ beyond round-off: " + ", ".join(bad[:20])


@pytest.mark.parametrize("which", ["v50_flat", "v50_rating", "v50_rating_strm_v50"])
def test_v50_lake_budget_closes(request, pywfm, which):
    """Beginning storage + inflows - evaporation - outflow - ending storage = 0 to the
    convergence of the lake elevation (the budget's discrepancy is within 1e-6 of the
    step's largest term)."""
    v = _lake(pywfm, request.getfixturevalue(which))
    terms = v[[c for c in v.columns if c.endswith("(+)") or c.endswith("(-)")]].abs().to_numpy()
    err = v["Discrepancy (=)"].abs().to_numpy()
    assert np.all(err <= 1e-6 * terms.max(axis=1)), err.max()


@pytest.mark.parametrize("which", ["v50_rating", "v50_rating_strm_v50"])
def test_v50_lake_outflow_follows_rating_table(request, pywfm, which):
    """Below its largest elevation the lake releases the rating table's outflow at its
    elevation (linear between table points). The outflow belongs to the last Newton
    iterate and the printed elevation to the update after it, so they agree to the
    convergence criterion: within 0.1%. The table must be in use for most of the run
    (the lake between 260 and 280 ft), and the lake never above 280 ft."""
    v = _lake(pywfm, request.getfixturevalue(which))
    elev = v["Lake Surface Elevation (FT)"].to_numpy()
    out = v["Lake Outflow (-)"].to_numpy()
    assert np.all(elev <= float(MAX_ELEV) + 1e-6), elev.max()
    below = (elev > 260.0) & (elev < float(MAX_ELEV) - 0.01)
    assert below.sum() > 60, below.sum()
    np.testing.assert_allclose(out[below], _rating(elev[below]), rtol=1e-3)


def test_v50_rating_outflow_lowers_the_lake(pywfm, v50_flat, v50_rating):
    """Releasing water can only lower the lake: with the rating table the lake is never
    higher than without outflow below 280 ft, and its total outflow is larger."""
    a, b = _lake(pywfm, v50_flat), _lake(pywfm, v50_rating)
    assert np.all(b["Lake Surface Elevation (FT)"].to_numpy() <= a["Lake Surface Elevation (FT)"].to_numpy() + 1e-6)
    assert b["Lake Outflow (-)"].sum() > a["Lake Outflow (-)"].sum()


@pytest.mark.parametrize("which", ["v40", "v50_rating", "v50_rating_strm_v50"])
def test_lake_stream_exchange(request, pywfm, which):
    """Reach 1 ends in the lake and the lake flows into stream node 11, the head of
    reach 2 (StrmLakeConnector): the lake's inflow from streams is reach 1's outflow,
    and reach 2's gain from the lake is the lake's outflow, at every time step."""
    model = request.getfixturevalue(which)
    lk = _lake(pywfm, model)
    reaches = list(_budget(pywfm, model, "StrmBud.hdf").values())
    np.testing.assert_allclose(lk["Flow from Streams (+)"].to_numpy(),
                               reaches[0]["Downstream Outflow (-)"].to_numpy(), rtol=1e-12, atol=1e-6)
    np.testing.assert_allclose(reaches[1]["Gain from Lake (+)"].to_numpy(),
                               lk["Lake Outflow (-)"].to_numpy(), rtol=1e-12, atol=1e-6)
    assert lk["Lake Outflow (-)"].max() > 0
