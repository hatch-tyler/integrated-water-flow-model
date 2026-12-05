"""Load an IWFM model for simulation through the library and run a test's own
function on it. Run as a script in its own process (see
iwfm_harness.SampleModel.run_api):

    python runner_api.py SPEC.json

SPEC: model_dir, pp_file (relative to Preprocessor/), sim_file (relative to
Simulation/), source (Python source defining the function), name (its name),
inquiry (load for inquiry instead of simulation), keep_inquiry_data (for inquiry:
load from the inquiry data file an earlier inquiry wrote, instead of deleting
it first and reading the input files; run_api's use_inquiry_data_file is the same),
wsa_file (optional: a water supply adjustment
input file, relative to Simulation/; the model is then loaded with IW_Model_WSA_New,
with routed streams unless routed is false),
out (.npz to write). The function is called as name(model) with the working
directory set to Simulation/ and returns a dict of arrays, which is saved to
out; it drives the model itself (advance_time, simulate_all, ...).
"""
import ctypes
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
    log = os.path.join(model_dir, "inquiry.log" if inquiry else "runner.log")
    keep = inquiry and bool(spec.get("keep_inquiry_data"))
    if spec.get("wsa_file"):
        model = pywfm.IWFMModel(pp, sim, is_for_inquiry=int(inquiry), delete_inquiry_data_file=not keep,
                                log_file=log, instantiate=False)
        model.model_id = ctypes.c_int(wsa_new(model, pp, sim, spec["wsa_file"], inquiry,
                                              spec.get("routed", True)))
    else:
        model = pywfm.IWFMModel(pp, sim, is_for_inquiry=int(inquiry), delete_inquiry_data_file=not keep,
                                log_file=log)
    result = namespace[spec["name"]](model)
    model.kill()
    model.close_log_file()
    np.savez(spec["out"], **{k: np.asarray(v) for k, v in result.items()})


def wsa_new(model, pp, sim, wsa, inquiry, routed=True):
    """IW_Model_WSA_New(PP file, Sim file, WSA file, routed streams, inquiry): the new
    model's ID; raises pywfm's error with the library's last message on failure."""
    import pywfm
    names = [ctypes.create_string_buffer(n.encode("utf-8")) for n in (pp, sim, wsa)]
    lens = [ctypes.c_int(ctypes.sizeof(b)) for b in names]
    model_id, status = ctypes.c_int(0), ctypes.c_int(0)
    model.dll.IW_Model_WSA_New(ctypes.byref(lens[0]), names[0], ctypes.byref(lens[1]), names[1],
                               ctypes.byref(lens[2]), names[2], ctypes.byref(ctypes.c_int(int(routed))),
                               ctypes.byref(ctypes.c_int(int(inquiry))), ctypes.byref(model_id),
                               ctypes.byref(status))
    if status.value != 0:
        raise pywfm.IWFMError(model.get_last_message())
    return model_id.value


if __name__ == "__main__":
    main(sys.argv[1])
