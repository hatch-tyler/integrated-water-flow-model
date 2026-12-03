"""Fixtures of the transport tests: the input error runner of input_errors/
(loaded under its own module name, so that pytest's own import of that
conftest is not disturbed)."""
import importlib.util
from pathlib import Path

import pytest

_spec = importlib.util.spec_from_file_location(
    "transport_input_errors_conftest", Path(__file__).resolve().parent.parent / "input_errors" / "conftest.py")
_errors = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_errors)
Inputs = _errors.Inputs
flat = _errors.flat


@pytest.fixture(scope="session")
def transport_inputs(sample_source, tmp_path_factory):
    return Inputs(sample_source, tmp_path_factory)
