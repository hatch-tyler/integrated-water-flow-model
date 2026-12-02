"""Shared set-up for the input error tests.

Each test copies the SampleModel, breaks one input and checks that the run
stops with a fatal message that names the problem: the library (pywfm, via
SampleModel.run) or the executables must fail, and the message must contain
a phrase of the Fortran message. A crash (no FATAL message), a hang (time
out) or a run that goes on fails the test.
"""
import re
import subprocess

import pytest

import iwfm_harness as h

END = "10/03/1990_24:00"    # three daily steps: input errors stop at start-up


def flat(text):
    """Text with line breaks, the logger's '*' margins and repeated blanks
    collapsed, so a phrase split over lines of a message still matches."""
    text = re.sub(r"\s*\n\s*\*?\s*", " ", text)
    return re.sub(r"[ \t]+", " ", text)


def edit(path, pattern, repl, count=1):
    """Apply re.sub(pattern, repl) to each non-comment line of ``path``; exactly
    ``count`` lines must change (so a test never edits the wrong line)."""
    lines = h._read(path)
    pat = re.compile(pattern)
    changed = 0
    for i, line in enumerate(lines):
        if h._is_comment(line):
            continue
        new = pat.sub(repl, line, count=1)
        if new != line:
            lines[i] = new
            changed += 1
    if changed != count:
        raise ValueError(f"{path}: pattern {pattern!r} changed {changed} lines, expected {count}")
    h._write(path, lines)


class Inputs:
    """Copies, edits and runs models with input errors (the ``inputs`` fixture)."""

    edit = staticmethod(edit)

    def __init__(self, source, tmp_factory):
        self.source = source
        self.tmp = tmp_factory

    def model(self, name):
        """A fresh copy of the SampleModel that ends after three daily steps."""
        m = h.SampleModel(self.source, self.tmp.mktemp(re.sub(r"\W", "_", name)[:40]))
        m.set_end(END)
        return m

    def library_fatal(self, model, phrase, timeout=300):
        """Run through the library; it must fail with a FATAL message containing
        ``phrase``. Returns the flattened message text."""
        try:
            model.run(timeout=timeout)
        except RuntimeError as e:
            text = flat(str(e))
        else:
            pytest.fail(f"the run did not stop (expected a fatal message with {phrase!r})")
        assert "FATAL" in text, f"the run failed without a fatal message (crash?):\n{text}"
        assert flat(phrase) in text, f"fatal message does not contain {phrase!r}:\n{text}"
        return text

    def _exe(self, model, name, folder, input_file, log, timeout):
        exe = h.executable(name)
        if exe is None:
            pytest.skip(f"no {name} executable next to the library")
        (model.dir / folder / log).unlink(missing_ok=True)
        proc = subprocess.run([str(exe), input_file], cwd=model.dir / folder, capture_output=True,
                              text=True, encoding="latin-1", timeout=timeout,
                              stdin=subprocess.DEVNULL)
        path = model.dir / folder / log
        text = path.read_text(encoding="latin-1") if path.exists() else ""
        return proc, text

    def preprocessor_fatal(self, model, phrase, timeout=120, status=False):
        """Run PreProcessor; it must log a FATAL message containing ``phrase``
        in PreprocessorMessages.out (and, with ``status``, exit with status 1:
        test_preprocessor_inputs.py::test_preprocessor_exit_status)."""
        proc, text = self._exe(model, "PreProcessor", "Preprocessor", model.PP_FILE,
                               "PreprocessorMessages.out", timeout)
        return self._check_exe(proc, text, phrase, status)

    def simulation_fatal(self, model, phrase, timeout=300):
        """Run PreProcessor (must succeed) and then Simulation; Simulation must
        exit with status 1 and log a FATAL message containing ``phrase`` in
        SimulationMessages.out."""
        proc, text = self._exe(model, "PreProcessor", "Preprocessor", model.PP_FILE,
                               "PreprocessorMessages.out", timeout)
        assert proc.returncode == 0, f"PreProcessor failed:\n{flat(text)[-2000:]}"
        proc, text = self._exe(model, "Simulation", "Simulation", model.SIM_FILE,
                               "SimulationMessages.out", timeout)
        return self._check_exe(proc, text, phrase)

    @staticmethod
    def _check_exe(proc, text, phrase, status=True):
        text = flat(text)
        out = flat(proc.stdout + proc.stderr)
        assert proc.returncode in ((1,) if status else (0, 1)), (
            f"exit status {proc.returncode}, expected 1 after a fatal error\n{text[-1500:]}\n{out[-1500:]}")
        assert "FATAL" in text, f"no fatal message logged (crash?):\n{text[-1500:]}\n{out[-1500:]}"
        assert flat(phrase) in text, f"fatal message does not contain {phrase!r}:\n{text[-2000:]}"
        return text


@pytest.fixture(scope="session")
def inputs(sample_source, tmp_path_factory):
    return Inputs(sample_source, tmp_path_factory)
