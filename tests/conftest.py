"""pytest configuration for the IWFM behaviour tests.

Each test runs the IWFM 2026 SampleModel (a private copy, edited for the
scenario) through the fork's library in a separate process and checks what
the model did. See tests/README.md.
"""
import os
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent))

import iwfm_harness as h  # noqa: E402

# Tests that read results through the library (budgets) load pywfm in this process:
# point it at the library under test
if h.library_path() is not None:
    os.environ.setdefault("PYWFM_DLL", str(h.library_path()))

# Under pytest-xdist (-n) the workers already use the cores: one OpenMP thread
# per model run instead of up to 16 each
if os.environ.get("PYTEST_XDIST_WORKER"):
    os.environ.setdefault("OMP_NUM_THREADS", "1")


def pytest_configure(config):
    config.addinivalue_line("markers", "slow: runs longer than a minute")


@pytest.fixture(scope="session")
def sample_source():
    if h.library_path() is None:
        pytest.skip("no IWFM library: build the fork (Bin/) or set IWFM_DLL")
    try:
        import pywfm  # noqa: F401
    except ImportError:
        pytest.skip("pywfm is not importable")
    src = h.sample_model_dir()
    if src is None:
        pytest.skip("IWFM 2026 SampleModel not found: set IWFM_SAMPLE_MODEL_DIR")
    return src


class Scenarios:
    """Builds, runs and caches named scenarios of the SampleModel, so tests
    that need the same run share it."""

    def __init__(self, source, tmp_factory):
        self.source = source
        self.tmp = tmp_factory
        self.cache = {}

    def model(self, name):
        return h.SampleModel(self.source, self.tmp.mktemp(name))

    def run(self, name, setup=None, end="09/30/1991_24:00", n_steps=None, supply_adjust=None):
        """Run (once per session) the SampleModel from 10/01/1990 to ``end``
        after ``setup(model)``; returns (model, Run)."""
        if name not in self.cache:
            m = self.model(name)
            m.set_end(end)
            if setup is not None:
                setup(m)
            self.cache[name] = (m, m.run(n_steps=n_steps, supply_adjust=supply_adjust))
        return self.cache[name]


@pytest.fixture(scope="session")
def scenarios(sample_source, tmp_path_factory):
    return Scenarios(sample_source, tmp_path_factory)
