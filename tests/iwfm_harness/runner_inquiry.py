"""Load an IWFM model for inquiry through the library and record what the API
reports about it. Run as a script in its own process (see
iwfm_harness.SampleModel.inquire):

    python runner_inquiry.py SPEC.json

SPEC: model_dir, pp_file (relative to Preprocessor/), sim_file (relative to
Simulation/), out (.npz to write).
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
    os.chdir(os.path.join(model_dir, "Simulation"))
    m = pywfm.IWFMModel(pp, sim, is_for_inquiry=1,
                        log_file=os.path.join(model_dir, "inquiry.log"))
    r = {}
    r["node_ids"] = np.asarray(m.get_node_ids())
    r["x"], r["y"] = (np.asarray(v) for v in m.get_node_coordinates())
    r["element_ids"] = np.asarray(m.get_element_ids())
    r["element_config"] = np.array([m.get_element_config(int(e)) for e in r["element_ids"]])
    r["element_areas"] = np.asarray(m.get_element_areas())
    r["subregion_ids"] = np.asarray(m.get_subregion_ids())
    r["subregions_by_element"] = np.asarray(m.get_subregions_by_element())
    r["n_layers"] = np.array(m.get_n_layers())
    r["gse"] = np.asarray(m.get_ground_surface_elevation())
    r["top"] = np.asarray(m.get_aquifer_top_elevation())
    r["bottom"] = np.asarray(m.get_aquifer_bottom_elevation())
    # stratigraphy found by locating each node's coordinates in the grid
    strat = [m.get_stratigraphy_atXYcoordinate(float(x), float(y), 1.0, 5) for x, y in zip(r["x"], r["y"])]
    r["xy_gse"] = np.array([s[0] for s in strat])
    r["xy_top"] = np.array([s[1] for s in strat]).T
    r["xy_bottom"] = np.array([s[2] for s in strat]).T
    reach_ids = np.asarray(m.get_stream_reach_ids())
    r["reach_ids"] = reach_ids
    r["n_stream_nodes"] = np.array(m.get_n_stream_nodes())
    r["reach_nodes"] = np.concatenate([np.asarray(m.get_stream_reach_stream_nodes(int(i))) for i in reach_ids])
    r["reach_sizes"] = np.array([m.get_n_nodes_in_stream_reach(int(i)) for i in reach_ids])
    m.kill()
    np.savez(spec["out"], **r)


if __name__ == "__main__":
    main(sys.argv[1])
