"""Program start-up: the version page, a log file that can't be opened, and the
library's log file (MessageLogger.f90, Iwfm_f1.f90, Iwfm_f2.f90,
IWFM_Misc_Exports_C.f90).

``PreProcessor -about`` and ``Simulation -about`` print the IWFM and kernel
versions (the library reports the same) and exit with status 0 without
reading a model.

A program that can't open its log file (a folder of that name is in the way)
stops with status 1 and says so on the screen. It must not write its messages
to an unconnected Fortran unit (a stray file ``fort.8``, as it once did): with
no log file, messages go to the screen (and to the default log file
``Message.log`` if that one can be opened).

The library keeps one log file per process: IW_SetLogFile on a name that
can't be opened fails with a message and leaves no log file open, so a later
IW_SetLogFile succeeds; a second IW_SetLogFile while one is open is refused;
after IW_CloseLogFile another one can be opened. IW_GetLastMessage returns
the message cut to the caller's buffer.
"""
import subprocess
import sys
import textwrap

import pytest

import iwfm_harness as h


def _exe(name):
    exe = h.executable(name)
    if exe is None:
        pytest.skip(f"no {name} executable next to the library")
    return exe


def _library_versions(tmp_path):
    code = textwrap.dedent("""
        import ctypes, sys
        lib = ctypes.CDLL(sys.argv[1])
        for fn in ("IW_GetVersion", "IW_IWFMKernel_GetVersion"):
            n, buf, st = ctypes.c_int(300), ctypes.create_string_buffer(300), ctypes.c_int(0)
            getattr(lib, fn)(ctypes.byref(n), buf, ctypes.byref(st))
            print(buf.value.decode().strip())
    """)
    proc = subprocess.run([sys.executable, "-c", code, str(h.library_path())], cwd=tmp_path,
                          capture_output=True, text=True, timeout=60)
    assert proc.returncode == 0, proc.stderr
    return proc.stdout.split("\n")[:2]


@pytest.mark.parametrize("program", ["PreProcessor", "Simulation"])
def test_about_prints_the_versions(program, tmp_path):
    """'-about' prints 'IWFM : <version>' and 'IWFM Kernel: <version>', the versions
    the library reports, and exits with status 0 (no model is read)."""
    exe = _exe(program)
    proc = subprocess.run([str(exe), "-about"], cwd=tmp_path, capture_output=True, text=True,
                          encoding="latin-1", timeout=60, stdin=subprocess.DEVNULL)
    assert proc.returncode == 0, proc.stdout[-2000:] + proc.stderr
    lines = {ln.split(":")[0].strip(): ln.split(":", 1)[1].strip()
             for ln in proc.stdout.splitlines() if ln.startswith("IWFM")}
    iwfm, kernel = _library_versions(tmp_path)
    assert lines.get("IWFM") and lines["IWFM"] in iwfm, (lines, iwfm)
    assert lines.get("IWFM Kernel") and lines["IWFM Kernel"] in kernel, (lines, kernel)


@pytest.mark.parametrize("program,log", [("PreProcessor", "PreprocessorMessages.out"),
                                         ("Simulation", "SimulationMessages.out")])
def test_log_file_that_cannot_be_opened(program, log, tmp_path):
    """A folder named like the log file: the program stops with status 1 and
    'Error in opening the log file!' on the screen, and writes nothing to a
    Fortran default unit file (fort.*)."""
    exe = _exe(program)
    (tmp_path / log).mkdir()
    proc = subprocess.run([str(exe), "Main.in"], cwd=tmp_path, capture_output=True, text=True,
                          encoding="latin-1", timeout=60, stdin=subprocess.DEVNULL)
    screen = proc.stdout + proc.stderr
    assert proc.returncode == 1, screen[-2000:]
    assert "Error in opening the log file!" in screen
    assert log in screen
    stray = sorted(p.name for p in tmp_path.glob("fort.*"))
    assert not stray, f"messages written to an unconnected unit: {stray}"
    # the message is kept in the default log file instead
    assert "Error in opening the log file!" in (tmp_path / "Message.log").read_text(encoding="latin-1")


LOG_SCRIPT = textwrap.dedent("""
    import ctypes, json, sys
    lib = ctypes.CDLL(sys.argv[1])

    def set_log(name):
        b = ctypes.create_string_buffer(name.encode())
        n, st = ctypes.c_int(len(name)), ctypes.c_int(0)
        lib.IW_SetLogFile(ctypes.byref(n), b, ctypes.byref(st))
        return st.value

    def last(size=500):
        n, buf, st = ctypes.c_int(size), ctypes.create_string_buffer(size + 1), ctypes.c_int(0)
        lib.IW_GetLastMessage(ctypes.byref(n), buf, ctypes.byref(st))
        return buf.value.decode("latin-1")

    def close():
        st = ctypes.c_int(0)
        lib.IW_CloseLogFile(ctypes.byref(st))
        return st.value

    out = {}
    out["folder"] = set_log("afolder")
    out["folder_msg"] = last()
    out["folder_short"] = last(12)
    out["first"] = set_log("first.log")
    out["second"] = set_log("second.log")
    out["second_msg"] = last()
    out["close"] = close()
    out["third"] = set_log("third.log")
    out["close3"] = close()
    print(json.dumps(out))
""")


def test_library_log_file(tmp_path):
    """IW_SetLogFile: a folder is refused with 'Error in opening the log file!' and
    leaves no log file, so first.log then opens; second.log is refused while
    first.log is open; after IW_CloseLogFile third.log opens. IW_GetLastMessage
    fills at most the buffer it is given."""
    import json
    (tmp_path / "afolder").mkdir()
    proc = subprocess.run([sys.executable, "-c", LOG_SCRIPT, str(h.library_path())], cwd=tmp_path,
                          capture_output=True, text=True, timeout=60)
    assert proc.returncode == 0, proc.stderr[-2000:]
    r = json.loads(proc.stdout.strip().splitlines()[-1])
    assert r["folder"] == -1
    assert "Error in opening the log file!" in r["folder_msg"]
    assert r["folder_short"].rstrip() == r["folder_msg"][:12].rstrip()
    assert r["first"] == 0, "a failed IW_SetLogFile must not leave a log file 'open'"
    assert r["second"] == -1
    assert "A log file is already created" in r["second_msg"]
    assert r["close"] == 0 and r["third"] == 0 and r["close3"] == 0
    assert (tmp_path / "first.log").exists() and (tmp_path / "third.log").exists()
    assert not (tmp_path / "second.log").exists()
    assert not list(tmp_path.glob("fort.*"))
