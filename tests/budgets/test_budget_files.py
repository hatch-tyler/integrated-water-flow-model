"""Budget output files (HDF5) of the SampleModel."""
import h5py
import numpy as np


def _col_width_attrs(path):
    with h5py.File(path, "r") as f:
        if "Attributes" not in f:
            return {}
        return {k: np.asarray(v) for k, v in f["Attributes"].attrs.items() if k.endswith("%iColWidth")}


def test_column_widths_are_set(scenarios):
    """Every column of every budget table has a width (the time column
    and one per data column). A width list one short of the columns left
    the last width uninitialized, a different value on each run, e.g. the
    last column of the ag land and water use budget (LWU_TO.hdf)."""
    model, _ = scenarios.run("budgets", end="10/31/1990_24:00")
    files = sorted((model.dir / "Results").glob("*.hdf"))
    checked, bad = 0, []
    for path in files:
        for name, widths in _col_width_attrs(path).items():
            checked += 1
            if widths.size == 0 or np.any((widths < 1) | (widths > 60)):
                bad.append(f"{path.name} {name}: {widths.tolist()}")
    assert checked, "no budget files with column widths in Results"
    assert not bad, "budget column widths not set: " + "; ".join(bad)
