"""A crop/habitat coefficient file with year-4000 (repeating annual) dates.

The coefficient file (entry 12 of the simulation main file, used by root zone
v4.13) is read with the ET data (Package_PrecipitationET) by the text time
series reader, whose year-4000 logic (Class_AsciiFileType LocateDate) uses one
year of records dated 4000 for every year of the run, rewinding the file at
the end of the year. A review said that such a file stops the run at the
first time step. It did when the file has no comment line between its header
entries (NCFF ... DSSFL) and the data, as iwfm_harness.rootzone writes it: the
rewind skipped the header as a block of lines ended by a comment line, so it
read to the end of the file and stopped the run ('End-of-file reached') at the
first step that needed the next year (the first step, if the run starts after
the last record of the year). The reader now goes back to the line where it
first found the data. Here twelve monthly records dated 4000 are used over two
water years:

- v4.12 reads the file but does not use it: the run reaches the end and is
  the run without the file;
- v4.13 with the year-4000 coefficients is v4.13 with the same coefficients
  dated for every month of the run (and not the run with coefficients 1.0);
- v4.12 and v4.13 computing future demands in the second year, past the end
  of the year (which reads the precipitation, ET, coefficient and root zone
  files ahead and rewinds them to the current date), go on as without it. They
  did not: the SampleModel's year-4000 precipitation comes from DSS, whose
  cache of a year of data (Class_DSSFileType) kept its "recycle the cached
  year" flag across the rewind, so the cache rebuilt for October to December
  was recycled, and from January on every month got the precipitation of the
  month three months earlier.
"""
import json

import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "09/30/1992_24:00"     # two water years: the year-4000 records are used twice, across two new years
KC = [0.6, 0.7, 0.8, 0.9, 1.0, 1.1, 1.2, 1.1, 1.0, 0.9, 0.8, 0.7]   # October to September
MONTHS = [(10, 31), (11, 30), (12, 31), (1, 31), (2, 28), (3, 31), (4, 30), (5, 31), (6, 30), (7, 31), (8, 31),
          (9, 30)]


def _year4000(model):
    """Twelve monthly records dated 4000 (February's is 02/29/4000: the reader takes
    it as the 28th in a year that is not a leap year)."""
    rootzone.set_crop_coefficients(model, [(f"{mo:02d}/{29 if mo == 2 else d:02d}/4000_24:00", [k])
                                           for (mo, d), k in zip(MONTHS, KC)])


def _dated(model):
    records = []
    for wy in (1991, 1992, 1993):
        for (mo, d), k in zip(MONTHS, KC):
            y = wy - 1 if mo >= 10 else wy
            d = 29 if (mo == 2 and y % 4 == 0) else d
            records.append((f"{mo:02d}/{d:02d}/{y}_24:00", [k]))
    rootzone.set_crop_coefficients(model, records)


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


def _same(a, b):
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


def test_v412_runs_with_a_year4000_coefficient_file(scenarios):
    """v4.12 reads the year-4000 file with the ET data at every step of two
    years and is the run without it."""
    plain = _run(scenarios, "kc4000_v412", None)
    kc = _run(scenarios, "kc4000_v412_kc", _year4000)
    _same(plain, kc)


@pytest.fixture(scope="module")
def v413_year4000(scenarios):
    def setup(m):
        rootzone.convert_to_v413(m)
        _year4000(m)
    return _run(scenarios, "kc4000_v413_kc", setup)


def test_v413_year4000_coefficients_are_the_dated_ones(scenarios, v413_year4000):
    """The year-4000 coefficients are used in both years as the same coefficients
    dated for each month; they are used (the run differs from coefficients of 1.0)."""
    def dated(m):
        rootzone.convert_to_v413(m)
        _dated(m)
    _same(_run(scenarios, "kc4000_v413_dated", dated), v413_year4000)
    one = _run(scenarios, "kc4000_v413_one", rootzone.convert_to_v413)
    assert h.output_differences(one.dir / "Results", v413_year4000.dir / "Results"), "coefficients ignored"


def stepped(model):
    """Step to the end; at step ../future.json["step"] (if given) compute future
    demands to its "end" first."""
    import json
    import os
    future = json.load(open("../future.json")) if os.path.exists("../future.json") else None
    out, step = {}, 0
    while True:
        model.advance_time()
        step += 1
        model.read_timeseries_data()
        if future is not None and step == future["step"]:
            model.compute_future_water_demands(future["end"])
            out["future"] = np.array([model.get_future_water_demand_for_diversion(int(d), future["end"])
                                      for d in model.get_diversion_ids()])
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return out


def _stepped_run(sample_source, tmp_path_factory, name, future, version):
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp(name))
    m.set_end(END)
    if version == "4.13":
        rootzone.convert_to_v413(m)
    _year4000(m)
    if future:
        (m.dir / "future.json").write_text(json.dumps(future))
    return m, m.run_api(stepped)


@pytest.mark.parametrize("version", ("4.12", "4.13"))
def test_future_demands_across_the_end_of_a_year(sample_source, tmp_path_factory, version):
    """Future demands computed in the second year, across the end of the
    calendar year (10/20/1991 to 01/10/1992), leave the run unchanged."""
    ref, _ = _stepped_run(sample_source, tmp_path_factory, f"kc4000_v{version}_ref", None, version)
    m, r = _stepped_run(sample_source, tmp_path_factory, f"kc4000_v{version}_future",
                        dict(step=385, end="01/10/1992_24:00"), version)
    assert r["future"].size > 0
    _same(ref, m)
