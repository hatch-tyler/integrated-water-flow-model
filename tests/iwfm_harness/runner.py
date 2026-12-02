"""Run one IWFM simulation through the library and record it, time step by
time step. Run as a script in its own process (see iwfm_harness.run):

    python runner.py SPEC.json

A process can't load a second simulation model after the first one is
killed, and every scenario needs a fresh model, so each run gets its own
process. SPEC is a JSON object:

    model_dir    model folder with Preprocessor/ and Simulation/
    pp_file      preprocessor main file, relative to Preprocessor/
    sim_file     simulation main file, relative to Simulation/
    n_steps      number of time steps to simulate (null: to the end)
    supply_adjust  optional {"step": [diversions_on, pumping_on]} applied
                 with IW_Model_TurnSupplyAdjustOnOff before that 1-based step
    pump_dist_heads  optional: also record, per time step, the heads the model
                 last split pumping among element nodes with and whether they
                 were the start-of-step heads (pd_heads, pd_flag)
    out          .npz file to write

The record holds, per time step: the time stamp, required and actual
pumping at element pumps and wells, required and actual diversions, and
the diversion data columns as the model used them.
"""
import json
import os
import sys

import numpy as np


def main(spec_path):
    with open(spec_path, encoding="utf-8") as f:
        spec = json.load(f)
    import pywfm

    model_dir = spec["model_dir"]
    pp = os.path.join(model_dir, "Preprocessor", spec["pp_file"])
    sim = os.path.join(model_dir, "Simulation", spec["sim_file"])
    switches = {int(k): v for k, v in (spec.get("supply_adjust") or {}).items()}
    os.chdir(os.path.join(model_dir, "Simulation"))
    model = pywfm.IWFMModel(pp, sim, is_for_inquiry=0,
                            log_file=os.path.join(model_dir, "runner.log"))
    n_elem = model.get_n_element_pumps()
    n_well = model.get_n_wells()
    div_ids = list(model.get_diversion_ids()) if model.get_n_diversions() else []
    rec = {k: [] for k in ("dates", "elem_req", "elem_act", "well_req", "well_act",
                           "div_req", "div_act", "div_data")}
    step = 0
    while spec.get("n_steps") is None or step < spec["n_steps"]:
        step += 1
        if step in switches:
            div_on, pump_on = switches[step]
            model.turn_supply_adjustment_on_off(int(div_on), int(pump_on))
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        rec["dates"].append(model.get_current_date_and_time())
        if n_elem:
            rec["elem_req"].append(model.get_pumping_required("element_pumps"))
            rec["elem_act"].append(model.get_pumping_actual("element_pumps"))
        if n_well:
            rec["well_req"].append(model.get_pumping_required("wells"))
            rec["well_act"].append(model.get_pumping_actual("wells"))
        if div_ids:
            rec["div_req"].append(model.get_stream_required_diversions())
            rec["div_act"].append(model.get_actual_stream_diversions_at_some_locations(div_ids))
            rec["div_data"].append(model.get_stream_diversion_data_values())
        if spec.get("pump_dist_heads"):
            flag, heads = model.get_pumping_distribution_heads()
            rec.setdefault("pd_flag", []).append(flag)
            rec.setdefault("pd_heads", []).append(heads)
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    model.kill()
    model.close_log_file()
    arrays = {k: np.array(v) for k, v in rec.items()}
    arrays["div_ids"] = np.array(div_ids, dtype=int)
    np.savez(spec["out"], **arrays)


if __name__ == "__main__":
    main(sys.argv[1])
