"""A model read from the PreProcessor's binary file is the model read from the
PreProcessor's input files, for every stream and lake version.

The library (IW_Model_New) looks for the binary file the PreProcessor main
file names (..\\Simulation\\PreProcessor.bin); without it, it processes the
PreProcessor inputs itself (Package_Model SetAllComponents_WithoutBinFile),
otherwise it reads the grid, stratigraphy, lakes, streams and connectors
from the file the PreProcessor wrote (SetAllComponents; each component's
WritePreprocessedData and SetStaticComponentFromBinFile). The other tests run
without the binary file. Here the PreProcessor runs first, and the
simulation must give every output of the run without it, bit for bit, for
the SampleModel as given (streams and lakes v4.0) and with its streams in
the other versions (v4.1, v4.21, v5.0 with lakes v5.0), each of which has
its own binary layout.

The other versions also run a whole water year, so the stream and lake
budgets of each version can be read back by the model loaded for inquiry
from the inquiry data file: annual and monthly average flows go through the
version's own budget reader, chosen from the version in the budget file's
titles (Package_AppStream GetBudget_MonthlyFlows_GivenFile); they must be
what the model loaded from its inputs reports.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import lake, stream
from iwfm_harness.reports import inquiry_report, report_differences, without_coordinates

MONTH = "10/31/1990_24:00"
YEAR = "09/30/1991_24:00"

VERSIONS = {
    "v40": (None, MONTH),
    "v41": (stream.convert_to_v41, YEAR),
    "v421": (stream.convert_to_v421, YEAR),
    "v50": (lambda m: (stream.convert_to_v50(m), lake.convert_to_v50(m, [("260.0", "0.0"), ("270.0", "5.0e7"),
                                                                         ("280.0", "5.0e8")])), YEAR),
}


def _with_binary(setup):
    def run_preprocessor(m):
        if setup is not None:
            setup(m)
        proc = m.run_program("PreProcessor", "Preprocessor", m.PP_FILE)
        assert proc.returncode == 0, proc.stdout[-3000:]
        assert (m.sim / "PreProcessor.bin").exists()
    return run_preprocessor


@pytest.fixture(scope="module", autouse=True)
def need_preprocessor(sample_source):
    if h.executable("PreProcessor") is None:
        pytest.skip("no PreProcessor executable next to the library")


def _runs(scenarios, version):
    setup, end = VERSIONS[version]
    a = scenarios.run(f"bin_{version}_inputs", setup, end=end)[0]
    b = scenarios.run(f"bin_{version}_binary", _with_binary(setup), end=end)[0]
    return a, b


@pytest.mark.parametrize("version", list(VERSIONS))
def test_binary_file_model_is_the_input_file_model(scenarios, version):
    a, b = _runs(scenarios, version)
    assert not (a.sim / "PreProcessor.bin").exists()
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "\n".join(diffs[:20])


@pytest.mark.parametrize("version", ["v41", "v421", "v50"])
def test_inquiry_data_file_reads_each_versions_budgets(scenarios, version):
    _, m = _runs(scenarios, version)
    a = m.run_api(inquiry_report, inquiry=True, timeout=1200)
    b = m.run_api(inquiry_report, inquiry=True, timeout=1200, keep_inquiry_data=True)
    a, b = without_coordinates(a, b)
    errors = sorted(f"{k}: {v}" for d in (a, b) for k, v in d.items()
                    if k.startswith("error|") and not k.startswith("error|cy|"))
    assert not errors, "; ".join(errors[:5])
    assert sorted(a) == sorted(b), sorted(set(a) ^ set(b))
    stream_lake = [k for k in a if k.startswith(("bud|1001|", "bud|1002|", "bud|2001|"))
                   and k.endswith(("|annual", "|monthly#0"))]
    assert len(stream_lake) >= 8, stream_lake
    bad = report_differences(a, b, sorted(a))
    assert not bad, "\n".join(bad[:20])
