"""What a model loaded through the library reports, call by call, to compare
the ways a model can be loaded (for inquiry from its inputs or from the
inquiry data file, for simulation after its run).

``inquiry_report`` runs in the model's process (SampleModel.run_api); np and
pywfm are provided there. ``report_differences`` compares two reports here.
"""
import numpy as np


def inquiry_report(model):
    """What the model reports (a model loaded for simulation first simulates the
    whole period). Values are recorded as arrays under '<call>'; errors as text
    under 'error|<call>'."""
    import pandas as pd

    if not model.is_for_inquiry:
        model.simulate_all()

    def query(m):
        out = {}

        def rec(key, f):
            try:
                v = f()
            except Exception as e:      # recorded: both ways must fail alike
                out["error|" + key] = np.array(f"{type(e).__name__}: {e}")
                return None
            if isinstance(v, tuple):
                for i, x in enumerate(v):
                    put(f"{key}#{i}", x)
            else:
                put(key, v)
            return v

        def put(key, v):
            if isinstance(v, pd.DataFrame):
                out[key + "|cols"] = np.array([str(c) for c in v.columns])
                num = v.drop(columns=["Time"], errors="ignore").select_dtypes("number")
                out[key] = num.to_numpy(dtype=float)
                for c in v.columns:
                    if c != "Time" and c not in num.columns:
                        out[f"{key}|{c}"] = np.array([str(x) for x in v[c]])
                out[key + "|index"] = np.array([str(i) for i in v.index])
                if "Time" in v.columns:
                    out[key + "|time"] = np.array([str(t) for t in v["Time"]])
            elif isinstance(v, pd.Series):
                out[key] = v.to_numpy(dtype=float)
                out[key + "|index"] = np.array([str(i) for i in v.index])
            elif isinstance(v, dict):
                out[key + "|keys"] = np.array([str(k) for k in v])
                out[key] = np.array([int(x) for x in v.values()])
            elif isinstance(v, (list, np.ndarray)) and len(v) and isinstance(np.ravel(v)[0], str):
                out[key] = np.array([str(x).strip() for x in np.ravel(v)])
            else:
                out[key] = np.asarray(v)

        loc = m.get_location_type_ids()
        for name, tid in loc.items():
            rec(f"nloc|{name}", lambda: m._get_n_locations(tid))
            rec(f"locids|{name}", lambda: m._get_location_ids(tid))
        for name in ("subregion", "streamreach", "gwheadobs", "streamhydobs", "subsidenceobs"):
            rec(f"names|{name}", lambda: m._get_names(loc[name]))

        # hydrographs: types, counts, IDs, coordinates and the first and last one
        types = rec("hydtypes", m.get_hydrograph_type_list) or {}
        for tname, tid in types.items():
            tid = int(tid)
            if tid == loc["nodes"]:
                rec("hyd|node2_layer1", lambda: m._get_hydrograph(tid, 2, 1, None, None, 1.0, 1.0))
                continue
            n = rec(f"nhyd|{tid}", lambda: m._get_n_hydrographs(tid))
            rec(f"hydids|{tid}", lambda: m._get_hydrograph_ids(tid))
            rec(f"hydxy|{tid}", lambda: m._get_hydrograph_coordinates(tid))
            for k in sorted({1, n or 1}):
                rec(f"hyd|{tid}|{k}", lambda: m._get_hydrograph(tid, k, 1, None, None, 1.0, 1.0))

        # budgets: every budget, its first and last location, over the run's period
        # (by default the calls take the period from the current date on)
        P = {"begin_date": "10/01/1990_24:00", "end_date": "09/30/1991_24:00"}
        lu = m.get_land_use_type_ids()
        btypes = m.get_budget_type_ids()
        lu_budgets = {btypes[k] for k in ("rootzone", "lwu", "npcrop_rz", "npcrop_lwu", "pcrop_rz", "pcrop_lwu")}
        blist = rec("budget_list", m.get_budget_list)
        out["n_budgets"] = np.array(m.get_n_budgets())
        for _, b in (blist if blist is not None else pd.DataFrame()).iterrows():
            bt, lt = int(b["budget_type_id"]), int(b["location_type_id"])
            nloc = m._get_n_locations(lt)
            lus = [lu["general_ag"], lu["urban"]] if bt in lu_budgets else [0]
            if bt == btypes["rootzone"]:        # no land and water use budget of native vegetation
                lus.append(lu["native_riparian"])
            swc = ["root_zone", "groundwater"] if bt == btypes["smallwatershed"] else ["root_zone"]
            for i in sorted({1, nloc}):
                key = f"bud|{bt}|{i}"
                rec(key + "|ncols", lambda: m.get_budget_n_columns(bt, i))
                rec(key + "|titles", lambda: m.get_budget_column_titles(bt, i))
                rec(key + "|ts", lambda: m.get_budget_time_series(bt, i, **P))
                rec(key + "|ts_mon", lambda: m.get_budget_time_series(bt, i, interval="1MON", **P,
                                                                     volume_factor=2.0))
                for u in lus:
                    for c in swc:
                        k2 = f"{key}|{u}|{c}"
                        rec(k2 + "|annual", lambda: m.get_budget_annual_flows(bt, i, u, c, **P))
                        rec(k2 + "|monthly", lambda: m.get_budget_monthly_average_flows(bt, i, u, c, **P))
        for s in (1, 2):
            rec(f"cumgw|{s}", lambda: m.get_budget_cumulative_gw_storage_change(s, **P))
            rec(f"cumgw_mon|{s}", lambda: m.get_budget_cumulative_gw_storage_change(s, interval="1MON", **P))
            rec(f"cumgw_ann|{s}", lambda: m.get_budget_annual_cumulative_gw_storage_change(s, **P))

        # zone budgets: zones = subregions (horizontal), zones 1 and 2
        elems = np.asarray(m.get_element_ids())
        zones = np.asarray(m.get_subregions_by_element())
        layers = np.ones_like(elems)
        zlist = rec("zbudget_list", m.get_zbudget_list)
        out["n_zbudgets"] = np.array(m.get_n_zbudgets())
        for _, z in (zlist if zlist is not None else pd.DataFrame()).iterrows():
            zt = int(z["zbudget_type_id"])
            for zid in (1, 2):
                key = f"zbud|{zt}|{zid}"
                args = (zt, zid, "horizontal", elems, layers, zones)
                rec(key + "|ncols", lambda: m.get_zbudget_n_columns(*args))
                rec(key + "|titles", lambda: m.get_zbudget_column_titles(*args))
                rec(key + "|ts", lambda: m.get_zbudget_time_series(*args, **P))
                rec(key + "|ts_mon", lambda: m.get_zbudget_time_series(*args, interval="1MON", **P))
                rec(key + "|annual", lambda: m.get_zbudget_annual_flows(*args, land_use_type_id=lu["nonponded_ag"], **P))
                rec(key + "|monthly", lambda: m.get_zbudget_monthly_average_flows(
                    *args, land_use_type_id=lu["nonponded_ag"], **P))
        for zid in (1, 2):
            args = (zid, "horizontal", elems, layers, zones)
            rec(f"zcumgw|{zid}", lambda: m.get_zbudget_cumulative_gw_storage_change(*args, **P))
            rec(f"zcumgw_ann|{zid}", lambda: m.get_zbudget_annual_cumulative_gw_storage_change(*args, **P))

        # by calendar year: a water year run has no whole calendar year
        rec("cy|bud", lambda: m.get_budget_annual_flows(btypes["gw"], 1, calendar_year=True, **P))
        rec("cy|zbud", lambda: m.get_zbudget_annual_flows(m.get_zbudget_type_ids()["gw"], 1, "horizontal",
                                                          elems, layers, zones, calendar_year=True, **P))
        rec("cy|cumgw", lambda: m.get_budget_annual_cumulative_gw_storage_change(1, calendar_year=True, **P))
        rec("cy|zcumgw", lambda: m.get_zbudget_annual_cumulative_gw_storage_change(
            1, "horizontal", elems, layers, zones, calendar_year=True, **P))

        # aquifer parameters, all at once and one by one
        rec("aq|all", m.get_aquifer_parameters)
        rec("aq|kh", m.get_aquifer_horizontal_k)
        rec("aq|kv", m.get_aquifer_vertical_k)
        rec("aq|aqtkv", m.get_aquitard_vertical_k)
        rec("aq|sy", m.get_aquifer_specific_yield)
        rec("aq|ss", m.get_aquifer_specific_storage)
        return out

    return query(model)


PARTIAL_MODEL_REFUSAL = ("Model is instantiated only partially. Hydrograph print-out coordinates "
                         "cannot be retrieved from a partially instantiated model.")


def without_coordinates(a, b):
    """Reports a (loaded for inquiry from the inputs) and b (from the inquiry data
    file) without the hydrograph coordinates. The data file keeps none, so every
    'hydxy|' call of b must fail with PARTIAL_MODEL_REFUSAL (checked here) where
    a's succeeds."""
    xy = sorted({k.split("#")[0] for k in a if k.startswith("hydxy|")})
    refused = sorted(k[len("error|"):] for k in b if k.startswith("error|hydxy|"))
    assert xy and xy == refused, (xy, refused)
    assert not any(k.startswith("hydxy|") for k in b)
    for k in refused:
        assert PARTIAL_MODEL_REFUSAL in " ".join(str(b["error|" + k]).split()), (k, str(b["error|" + k]))
    return ({k: v for k, v in a.items() if not k.startswith("hydxy|")},
            {k: v for k, v in b.items() if not k.startswith("error|hydxy|")})


def report_differences(a, b, keys):
    """Descriptions of the keys whose values differ between reports a and b:
    integers, names and titles exactly, numbers to round-off."""
    bad = []
    for k in keys:
        x, y = a[k], b[k]
        if x.shape != y.shape:
            bad.append(f"{k}: shape {x.shape} vs {y.shape}")
        elif x.dtype.kind in "fc":
            if not np.allclose(x, y, rtol=1e-12, atol=1e-9, equal_nan=True):
                i = np.unravel_index(np.argmax(np.abs(x - y)), x.shape)
                bad.append(f"{k}: {x[i]!r} vs {y[i]!r} at {i}")
        elif not np.array_equal(x, y):
            bad.append(f"{k}: {x.ravel()[:8]} vs {y.ravel()[:8]}")
    return bad
