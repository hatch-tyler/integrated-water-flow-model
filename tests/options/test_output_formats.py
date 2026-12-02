"""Output file formats: hydrographs written to HEC-DSS instead of text, and the
budget file format.

Hydrograph output files are text or HEC-DSS by their extension. A run that
writes the groundwater, stream, subsidence, tile drain and boundary flow
hydrographs to .dss files simulates exactly what the text run simulates. The
hydrographs are read back through the library (model loaded for inquiry, which
copies a text or DSS hydrograph file into HDF and returns it in simulation
units), so the DSS values must equal the text values within the text file's
printed precision (DSS stores single precision, about 7 digits).

Requesting a hydrograph at a coarser interval than the time step must return
the values at the end of each interval, as simulated.

Budget files must be HDF5: another extension is an input error.
"""
import numpy as np
import pytest

import iwfm_harness as h

END = "11/30/1990_24:00"
DSS_FILES = {("GW/GW_MAIN.dat", "GWHYDOUTFL"): "GWHyd",
             ("Stream/Stream_MAIN.dat", "STHYDOUTFL"): "StrmHyd",
             ("GW/Subsidence.dat", "SUBHYDOUTFL"): "Subsidence",
             ("GW/TileDrain.dat", "TDOUTFL"): "TileDrainFlows",
             ("GW/BC_MAIN.dat", "BHYDOUTFL"): "BoundaryFlow"}


def _short_stream_unit(m):
    # HEC-DSS units are at most 8 characters; the SampleModel's 'ac.ft./day' is 10
    h.set_tagged_value(m.sim / "Stream" / "Stream_MAIN.dat", "UNITVROU", "AF/DAY")


def _dss(m):
    _short_stream_unit(m)
    for (rel, tag), stem in DSS_FILES.items():
        h.set_tagged_value(m.sim / rel, tag, rf"..\Results\{stem}.dss")


@pytest.fixture(scope="module")
def text_run(scenarios):
    return scenarios.run("opt_hyd_text", _short_stream_unit, end=END)[0]


@pytest.fixture(scope="module")
def dss_run(scenarios):
    return scenarios.run("opt_hyd_dss", _dss, end=END)[0]


def hydrographs(model):
    """Every groundwater, stream, subsidence and tile drain hydrograph of the model's
    output, in simulation units, at the simulation time steps."""
    out = {}
    d = None
    for i in model.get_groundwater_hydrograph_ids():
        d, out[f"gw{i}"] = model.get_groundwater_hydrograph(int(i))
    out["dates"] = np.asarray(d).astype("datetime64[D]").astype(np.int64)
    for i in model.get_stream_hydrograph_ids():
        out[f"st{i}"] = model.get_stream_hydrograph(int(i))[1]
    for i in model.get_subsidence_hydrograph_ids():
        out[f"su{i}"] = model.get_subsidence_hydrograph(int(i))[1]
    td = model.get_location_type_id_tiledrainobs()
    for k, i in enumerate(model.get_tile_drain_hydrograph_ids(), start=1):
        out[f"td{i}"] = model._get_hydrograph(td, k, 1, None, None, 1.0, 1.0)[1]
    return out


@pytest.fixture(scope="module")
def read_back(text_run, dss_run):
    return text_run.run_api(hydrographs, inquiry=True), dss_run.run_api(hydrographs, inquiry=True)


def test_dss_files_are_written(dss_run):
    for stem in DSS_FILES.values():
        p = dss_run.dir / "Results" / f"{stem}.dss"
        assert p.exists() and p.stat().st_size > 0, p.name
        assert not (dss_run.dir / "Results" / f"{stem}.out").exists()


def test_output_format_does_not_change_the_simulation(text_run, dss_run):
    """Budgets (HDF) and the other text outputs are identical."""
    diffs = [d for d in h.output_differences(text_run.dir / "Results", dss_run.dir / "Results")
             if not any(d.startswith(stem + ".") for stem in DSS_FILES.values())]
    assert not diffs, "; ".join(diffs[:6])


def _precision(m):
    """Half a unit in the last printed digit of each text hydrograph, in simulation
    units, as a function of the value: (kind -> f(values))."""
    gw = float(h.get_tagged_value(m.sim / "GW" / "GW_MAIN.dat", "FACTLTOU"))
    st = float(h.get_tagged_value(m.sim / "Stream" / "Stream_MAIN.dat", "FACTVROU"))
    su = float(h.get_tagged_value(m.sim / "GW" / "Subsidence.dat", "FACTLTOU"))
    td = float(h.get_tagged_value(m.sim / "GW" / "TileDrain.dat", "FACTVLOU"))

    def e_format(fact, digits):     # 0.dddE+xx with `digits` digits
        def f(v):
            p = np.abs(v * fact)
            e = np.floor(np.log10(np.where(p > 0, p, 1.0))) + 1
            return 0.5 * 10.0 ** (e - digits) / fact
        return f

    return {"gw": lambda v: 0.0005 / gw + 0 * v,      # F format, 3 decimals
            "st": lambda v: 0.005 / st + 0 * v,       # F format, 2 decimals
            "su": e_format(su, 3),
            "td": e_format(td, 4)}


def test_dss_hydrographs_equal_text_hydrographs(text_run, read_back):
    """Each hydrograph read from DSS equals the one read from text within the text
    precision plus single precision rounding."""
    a, b = read_back
    np.testing.assert_array_equal(a["dates"], b["dates"])
    assert len(a["dates"]) == 61
    prec = _precision(text_run)
    keys = [k for k in a if k != "dates"]
    assert set(keys) == {k for k in b if k != "dates"}
    assert {k[:2] for k in keys} == {"gw", "st", "su", "td"}
    bad = []
    for k in keys:
        x, y = a[k], b[k]
        tol = prec[k[:2]](x) + 2.0 ** -23 * np.abs(x) + 1e-12
        err = np.abs(x - y)
        if x.shape != y.shape or np.any(err > tol):
            i = int(np.argmax(err - tol)) if x.shape == y.shape else 0
            bad.append(f"{k} step {i + 1}: text {x[i]!r} vs DSS {y[i]!r}")
    assert not bad, "; ".join(bad[:6])


def test_dss_unit_longer_than_eight_characters_is_rejected(scenarios):
    """HEC-DSS units have at most 8 characters: the stream hydrograph unit
    'ac.ft./day' with a .dss hydrograph file stops the model with a message."""
    m = scenarios.model("opt_dss_long_unit")
    m.set_end("10/02/1990_24:00")
    h.set_tagged_value(m.sim / "Stream" / "Stream_MAIN.dat", "STHYDOUTFL", r"..\Results\StrmHyd.dss")
    with pytest.raises(RuntimeError) as err:
        m.run()
    assert "DataUnit or DataType is longer than allowed" in str(err.value)


def test_budget_file_must_be_hdf(scenarios):
    """GWBUDFL with a .bin extension is rejected: budget output is HDF5 only."""
    m = scenarios.model("opt_bin_budget")
    m.set_end("10/02/1990_24:00")
    h.set_tagged_value(m.sim / "GW" / "GW_MAIN.dat", "GWBUDFL", r"..\Results\GW.bin")
    with pytest.raises(RuntimeError) as err:
        m.run()
    assert "must be an HDF5 file for budget output" in str(err.value)


# ----------------------------------------------------------------------
# hydrographs at a coarser interval
# ----------------------------------------------------------------------
def sampled_hydrographs(model):
    """Groundwater hydrograph 2 daily, weekly (10/01-11/30) and monthly (10/31-11/30),
    through IW_Model_GetHydrograph with an output interval."""
    import ctypes

    def get(begin, end, interval):
        htype = ctypes.c_int(model.get_location_type_id_gwheadobs())
        index, layer = ctypes.c_int(2), ctypes.c_int(1)
        b = ctypes.create_string_buffer(begin.encode())
        e = ctypes.create_string_buffer(end.encode())
        iv = ctypes.create_string_buffer(interval.encode())
        n = ctypes.c_int(model.get_n_intervals(begin, end, interval))
        dates, vals = (ctypes.c_double * n.value)(), (ctypes.c_double * n.value)()
        unit, nret, status = ctypes.c_int(0), ctypes.c_int(0), ctypes.c_int(0)
        model._call("IW_Model_GetHydrograph", ctypes.byref(htype), ctypes.byref(index), ctypes.byref(layer),
                    ctypes.byref(ctypes.c_int(ctypes.sizeof(b))), b, e,
                    ctypes.byref(ctypes.c_int(ctypes.sizeof(iv))), iv,
                    ctypes.byref(ctypes.c_double(1.0)), ctypes.byref(ctypes.c_double(1.0)),
                    ctypes.byref(n), dates, vals, ctypes.byref(unit), ctypes.byref(nret), ctypes.byref(status))
        assert status.value == 0, model.get_last_message()
        return np.array(dates[:nret.value]), np.array(vals[:nret.value])

    r = {}
    r["d_dates"], r["d_vals"] = get("10/01/1990_24:00", "11/30/1990_24:00", "1DAY")
    r["w_dates"], r["w_vals"] = get("10/01/1990_24:00", "11/30/1990_24:00", "1WEEK")
    r["m_dates"], r["m_vals"] = get("10/31/1990_24:00", "11/30/1990_24:00", "1MON")
    return r


@pytest.fixture(scope="module")
def sampled(text_run):
    return text_run.run_api(sampled_hydrographs, inquiry=True)


def test_daily_request_returns_every_time_step(sampled, read_back):
    """At the simulation interval the request returns the whole hydrograph."""
    a, _ = read_back
    np.testing.assert_array_equal(sampled["d_vals"], a["gw2"])


def test_weekly_request_returns_simulated_values(sampled):
    """Every (date, value) returned at a weekly interval is a time step of the daily
    hydrograph with its value."""
    daily = dict(zip(sampled["d_dates"], sampled["d_vals"]))
    pairs = list(zip(sampled["w_dates"], sampled["w_vals"]))
    assert len(pairs) >= 8
    assert all(d in daily and daily[d] == v for d, v in pairs), pairs


def test_monthly_request_returns_month_end_values(sampled):
    """Monthly values from 10/31 to 11/30 are the simulated heads at 10/31 and 11/30."""
    daily = dict(zip(sampled["d_dates"], sampled["d_vals"]))
    ends = [sorted(daily)[30], sorted(daily)[60]]           # 10/31 and 11/30
    np.testing.assert_array_equal(sampled["m_dates"], ends)
    np.testing.assert_array_equal(sampled["m_vals"], [daily[d] for d in ends])
