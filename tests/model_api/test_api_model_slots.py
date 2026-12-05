"""Models loaded from the Pre-processor input alone, and the limit of 64
models a process can hold at once (IWFM_Model_Exports_C.f90 IW_Model_New and
IW_Model_WSA_New, Package_Model.f90 SetStaticComponent).

IW_Model_New and IW_Model_WSA_New with no Simulation file (and no WSA file)
build only the static model (grid, stratigraphy, streams, lakes) from the
Pre-processor input; the stream and lake flags (routed streams, for inquiry)
are accepted either way. Each load takes one of 64 model slots: the
65th is refused with 'Maximum number of concurrent models reached!' by
both calls, and a slot freed by IW_Model_Kill can be used again. A
Pre-processor main file without one of its required files (the node file)
is refused with a message naming it. Each case runs in a fresh process
(the slots are the library's).
"""
import ctypes
import json
import os
import subprocess
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))   # when run as the child process
import iwfm_harness as h  # noqa: E402

MAX_MODELS = 64                 # IWFM_Model_Exports_C.f90 MAX_MODEL_SLOTS


def _last_message(lib):
    buf = ctypes.create_string_buffer(1000)
    lib.IW_GetLastMessage(ctypes.byref(ctypes.c_int(1000)), buf, ctypes.byref(ctypes.c_int(0)))
    return " ".join(buf.value.decode("latin-1").split())


def _new(lib, pp, wsa_call, routed, inquiry):
    """IW_Model_New (or IW_Model_WSA_New) with no Simulation file; (model ID, iStat, message)."""
    name = ctypes.create_string_buffer(pp.encode(), len(pp))
    empty = ctypes.create_string_buffer(1)
    model_id, stat = ctypes.c_int(0), ctypes.c_int(-9)
    if wsa_call:
        lib.IW_Model_WSA_New(ctypes.byref(ctypes.c_int(len(pp))), name, ctypes.byref(ctypes.c_int(0)), empty,
                             ctypes.byref(ctypes.c_int(0)), empty, ctypes.byref(ctypes.c_int(routed)),
                             ctypes.byref(ctypes.c_int(inquiry)), ctypes.byref(model_id), ctypes.byref(stat))
    else:
        lib.IW_Model_New(ctypes.byref(ctypes.c_int(len(pp))), name, ctypes.byref(ctypes.c_int(0)), empty,
                         ctypes.byref(ctypes.c_int(routed)), ctypes.byref(ctypes.c_int(inquiry)),
                         ctypes.byref(model_id), ctypes.byref(stat))
    return model_id.value, stat.value, (_last_message(lib) if stat.value else "")


def _child_slots(library, pp_dir):
    """Fill the slots, alternating the two calls and their flags; ask each model
    for its node count; try one more with both calls; free one and load again."""
    lib = ctypes.CDLL(library)
    os.chdir(pp_dir)
    out = {"loads": [], "nodes": []}
    for k in range(MAX_MODELS):
        out["loads"].append(_new(lib, "PreProcessor_MAIN.IN", k % 2 == 1, k % 3 != 0, k % 2))
    for model_id, stat, _ in out["loads"]:
        n, st = ctypes.c_int(0), ctypes.c_int(-9)
        lib.IW_Model_GetNNodes(ctypes.byref(ctypes.c_int(model_id)), ctypes.byref(n), ctypes.byref(st))
        out["nodes"].append([st.value, n.value])
    out["extra_new"] = _new(lib, "PreProcessor_MAIN.IN", False, 1, 0)
    out["extra_wsa"] = _new(lib, "PreProcessor_MAIN.IN", True, 1, 0)
    freed = out["loads"][3][0]
    st = ctypes.c_int(-9)
    lib.IW_Model_Kill(ctypes.byref(ctypes.c_int(freed)), ctypes.byref(st))
    out["kill"] = st.value
    out["again"] = _new(lib, "PreProcessor_MAIN.IN", False, 1, 0)
    out["freed"] = freed
    for model_id in {r[0] for r in out["loads"]} | {out["again"][0]}:
        lib.IW_Model_Kill(ctypes.byref(ctypes.c_int(model_id)), ctypes.byref(st))
    return out


def _child_missing_file(library, pp_dir):
    lib = ctypes.CDLL(library)
    os.chdir(pp_dir)
    return {"load": _new(lib, "PreProcessor_MAIN.IN", False, 1, 0)}


def _run_child(func, pp_dir):
    library = h.library_path()
    proc = subprocess.run([sys.executable, __file__, func, str(library), str(pp_dir)],
                          capture_output=True, text=True, timeout=600, env=h._library_env())
    assert proc.returncode == 0, proc.stderr[-3000:]
    return json.loads(proc.stdout.strip().splitlines()[-1])


@pytest.fixture(scope="module")
def slots(scenarios):
    m = scenarios.model("api_slots")
    return m, _run_child("_child_slots", m.pp)


def test_static_models_fill_every_slot(slots):
    """64 loads from the Pre-processor input alone, by either call and with any
    flags, give 64 different models, each with the SampleModel's nodes."""
    m, r = slots
    ids, _, _ = m.nodes()
    assert [s for _, s, _ in r["loads"]] == [0] * MAX_MODELS, r["loads"]
    assert len({i for i, _, _ in r["loads"]}) == MAX_MODELS
    assert r["nodes"] == [[0, len(ids)]] * MAX_MODELS


@pytest.mark.parametrize("key", ["extra_new", "extra_wsa"])
def test_one_model_too_many_is_refused(slots, key):
    _, r = slots
    _, stat, msg = r[key]
    assert stat == -1 and "Maximum number of concurrent models reached!" in msg, r[key]


def test_freed_slot_is_used_again(slots):
    """After IW_Model_Kill frees a slot, the next load gets it."""
    _, r = slots
    assert r["kill"] == 0
    model_id, stat, msg = r["again"]
    assert stat == 0, msg
    assert model_id == r["freed"]


def test_preprocessor_input_without_node_file_is_refused(scenarios):
    m = scenarios.model("api_slots_no_nodes")
    main = m.pp / m.PP_FILE
    lines = h._read(main)
    i = next(k for k, line in enumerate(lines) if "/ 3:" in line and not h._is_comment(line))
    lines[i] = " " * 51 + lines[i][lines[i].index("/ 3:"):]
    h._write(main, lines)
    r = _run_child("_child_missing_file", m.pp)
    _, stat, msg = r["load"]
    assert stat == -1 and "Node data file is missing" in msg, r["load"]


if __name__ == "__main__":
    print(json.dumps(globals()[sys.argv[1]](sys.argv[2], sys.argv[3])))
