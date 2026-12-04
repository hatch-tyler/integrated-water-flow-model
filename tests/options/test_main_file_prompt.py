"""The main input file typed at the prompt (no command-line argument): the
programs read the whole line (Opening_screen GET_MAIN_FILE), so a relative path
with '/' (list-directed input ended a value at a slash), a name with a blank,
and a quoted name all open the file. Absolute paths from the root are not
supported: IWFM reads a '/' at the start of a name as a comment in its input
files, and a main file name starting with '/' (typed or given as an argument)
stops the program with a message.
"""
import shutil
import subprocess

import pytest

import iwfm_harness as h


@pytest.fixture(scope="module")
def preprocessor():
    exe = h.executable("PreProcessor")
    if exe is None:
        pytest.skip("no PreProcessor executable next to the library")
    return exe


def _run(model, exe, typed=None, args=(), cwd=None):
    """Run the PreProcessor with ``typed`` at the prompt or ``args`` on the
    command line; returns (exit status, message file text, screen output)."""
    cwd = cwd or model.dir / "Preprocessor"
    (cwd / "PreprocessorMessages.out").unlink(missing_ok=True)
    proc = subprocess.run([str(exe), *args], cwd=cwd, input=(typed or "") + "\n", capture_output=True,
                          text=True, encoding="latin-1", timeout=600)
    log = cwd / "PreprocessorMessages.out"
    return proc.returncode, log.read_text(encoding="latin-1") if log.exists() else "", proc.stdout + proc.stderr


@pytest.mark.parametrize("form", ["relative_dir", "quoted", "blank"])
def test_main_file_typed_at_the_prompt(scenarios, preprocessor, form):
    m = scenarios.model(f"prompt_{form}")
    pp = m.dir / "Preprocessor"
    cwd = None
    if form == "relative_dir":
        # from the model folder: a path with a '/' in it
        text, cwd = f"Preprocessor/{m.PP_FILE}", m.dir
    elif form == "quoted":
        text = f'"{m.PP_FILE}"'
    else:
        spaced = pp / "PreProcessor MAIN.IN"
        shutil.copy(pp / m.PP_FILE, spaced)
        text = spaced.name
    binary = m.sim / "PreProcessor.bin"     # the SampleModel's binary output
    binary.unlink(missing_ok=True)
    status, messages, _ = _run(m, preprocessor, typed=text, cwd=cwd)
    assert status == 0 and "FATAL" not in messages, messages[-2000:]
    assert binary.stat().st_size > 0


@pytest.mark.parametrize("how", ["typed", "argument"])
def test_main_file_from_the_root_is_refused(scenarios, preprocessor, how):
    m = scenarios.model(f"prompt_root_{how}")
    path = "/" + (m.dir / "Preprocessor" / m.PP_FILE).resolve().as_posix().lstrip("/")
    if how == "typed":
        status, messages, screen = _run(m, preprocessor, typed=path)
    else:
        status, messages, screen = _run(m, preprocessor, args=[path])
    assert status == 1
    assert "Absolute paths from the root are not supported" in messages + screen
