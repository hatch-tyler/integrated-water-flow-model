"""Load an IWFM model for simulation through the library and run a test's own
function on it. Run as a script in its own process (see
iwfm_harness.SampleModel.run_api):

    python runner_api.py SPEC.json

SPEC: model_dir, pp_file (relative to Preprocessor/), sim_file (relative to
Simulation/), source (Python source defining the function), name (its name),
inquiry (load for inquiry instead of simulation), keep_inquiry_data (for inquiry:
load from the inquiry data file an earlier inquiry wrote, instead of deleting
it first and reading the input files), out (.npz to write). The function is called as name(model) with the working
directory set to Simulation/ and returns a dict of arrays, which is saved to
out; it drives the model itself (advance_time, simulate_all, ...).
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
    namespace = {"np": np, "pywfm": pywfm}
    exec(compile(spec["source"], spec["name"], "exec"), namespace)
    os.chdir(os.path.join(model_dir, "Simulation"))
    inquiry = bool(spec.get("inquiry"))
    model = pywfm.IWFMModel(pp, sim, is_for_inquiry=int(inquiry),
                            log_file=os.path.join(model_dir, "inquiry.log" if inquiry else "runner.log"))
    result = namespace[spec["name"]](model)
    model.kill()
    model.close_log_file()
    np.savez(spec["out"], **{k: np.asarray(v) for k, v in result.items()})


if __name__ == "__main__":
    main(sys.argv[1])
