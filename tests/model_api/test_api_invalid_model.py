"""Library calls with a model ID that refers to no model.

Every model export (IWFM_Model_Exports_C.f90) that takes iModelID looks the
model up first and, if the slot is empty or out of range, returns iStat = -1
with the message 'Model ID does not reference an active model!' before it
touches any other argument. This calls each of them, in a fresh process with
no model loaded, with model IDs 1 (an empty slot) and 99 (out of range).

The exports are found by reading the Fortran source, so a new export is
checked without editing this file. Every argument is passed by reference
(BIND(C) without VALUE) as a pointer to a buffer holding the integer 1, so
array and string lengths are 1 (a length of 0 lets some exports return
early, before the model is looked up).
"""
import ctypes
import json
import re
import subprocess
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))   # when run as the child process
import iwfm_harness as h  # noqa: E402

SOURCE = h.REPO / "SourceCode" / "IWFM_DLL" / "IWFM_Model_Exports_C.f90"
MESSAGE = "Model ID does not reference an active model!"


def model_exports():
    """{export name: [argument names]} of the exports that check iModelID."""
    text = SOURCE.read_text(errors="replace")
    text = re.sub(r"&\s*\n\s*&?", " ", text)                      # join continuation lines
    exports = {}
    for m in re.finditer(r"^\s*SUBROUTINE\s+(\w+)\s*\(([^)]*)\)\s*BIND\s*\(\s*C\s*,\s*NAME\s*=\s*['\"](\w+)['\"]",
                         text, re.I | re.M):
        args = [a.strip() for a in m.group(2).split(",") if a.strip()]
        body = text[m.end():text.index("END SUBROUTINE", m.end())]
        # an export may look the model up in a shared helper (GetPumping_C)
        shared = re.search(r"CALL\s+(GetPumping_C)\s*\(\s*iModelID", body, re.I)
        if shared:
            helper = re.search(r"^\s*SUBROUTINE\s+" + shared.group(1) + r"\b", text, re.I | re.M)
            body += text[helper.end():text.index("END SUBROUTINE", helper.end())]
        if "iModelID" in args and MESSAGE in body and "iStat" in args:
            exports[m.group(3)] = args
    return exports


def _call_all(library, model_id):
    """Child process: call every export; returns {name: [iStat, message]}."""
    lib = ctypes.CDLL(str(library))
    msg_buf = ctypes.create_string_buffer(500)
    results = {}
    for name, args in model_exports().items():
        buffers = [ctypes.create_string_buffer(4096) for _ in args]
        for b in buffers:
            ctypes.memmove(b, ctypes.byref(ctypes.c_int(1)), 4)
        model = args.index("iModelID")
        ctypes.memmove(buffers[model], ctypes.byref(ctypes.c_int(model_id)), 4)
        stat = args.index("iStat")
        ctypes.memmove(buffers[stat], ctypes.byref(ctypes.c_int(12345)), 4)
        getattr(lib, name)(*buffers)
        istat = ctypes.c_int.from_buffer(buffers[stat]).value
        msg_buf.value = b""
        mstat = ctypes.c_int(0)
        lib.IW_GetLastMessage(ctypes.byref(ctypes.c_int(500)), msg_buf, ctypes.byref(mstat))
        results[name] = [istat, msg_buf.raw.decode("latin-1")]
    return results


def test_exports_found():
    """The parser finds the model exports (about 160 of them check the ID)."""
    exports = model_exports()
    assert len(exports) > 140
    assert exports["IW_Model_GetNNodes"] == ["iModelID", "NNodes", "iStat"]
    # named in double quotes, and checking the ID in a shared helper
    for name in ("IW_Model_GetBudget_TSData", "IW_Model_GetZBudget_TSData", "IW_Model_GetPumpingActual",
                 "IW_Model_GetPumpingRequired"):
        assert name in exports, name


@pytest.mark.parametrize("model_id", [1, 99])
def test_every_export_refuses_unknown_model(model_id):
    library = h.library_path()
    if library is None:
        pytest.skip("no IWFM library")
    proc = subprocess.run([sys.executable, __file__, str(library), str(model_id)],
                          capture_output=True, text=True, timeout=300, env=h._library_env())
    assert proc.returncode == 0, proc.stderr[-3000:]
    results = json.loads(proc.stdout.strip().splitlines()[-1])
    assert set(results) == set(model_exports())
    wrong = {n: r for n, r in results.items() if r[0] != -1 or MESSAGE not in r[1]}
    assert not wrong, wrong


if __name__ == "__main__":
    print(json.dumps(_call_all(sys.argv[1], int(sys.argv[2]))))
