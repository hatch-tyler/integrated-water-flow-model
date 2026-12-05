"""Budget HDF5 files as the Budget program reads them (Class_HDF5FileType.f90
New_HDF5File and ReadAttribute, Class_BudgetInputFile.f90 ReadHeader).

IWFM keeps the budget header in the attributes of an /Attributes group (with
the area, location name and DSS pathname lists as datasets in it). Files
written by earlier versions keep them as attributes of the root group instead,
the location names as numbered attributes (cLocationName_1, ...), the areas
as an array attribute and the DSS pathnames as numbered attributes (plus a
dataset of the root group, by which IWFM recognises a budget file); IWFM
still reads them. It didn't: the reader joined the 11-character, blank-padded
name of the root group ('/') to the dataset names, so it looked for
'/          /DSSOutput%cPathNames' and refused every such file as "not a
Budget file type" (Class_BudgetInputFile.f90 ReadHeader_FromHDFFile). The same
budget rewritten in that layout (with h5py) must print the same tables.

A budget file that is not an HDF5 file, one that lacks a header attribute and
one that lacks a location's dataset stop the Budget program with a message
naming the problem.
"""
import numpy as np
import pytest

import iwfm_harness as h

h5py = pytest.importorskip("h5py")

END = "10/31/1990_24:00"

MAIN = """C  Budget main input (written by tests/budgets/test_budget_hdf_layout.py)
    1.0                           / FACTLTOU
    ft.                           / UNITLTOU
    0.000022957                   / FACTAROU
    acres                         / UNITAROU
    0.000022957                   / FACTVLOU
    ac.ft.                        / UNITVLOU
    50000                         / CACHE
    09/30/1990_24:00              / BDT
    10/31/1990_24:00              / EDT
    {n}                           / NBUDGET
"""


def _entry(infile, outfile):
    return (f"    {infile}      / HDFFILE\n    {outfile}      / OUTFILE\n"
            "    1DAY         / INTPRNT\n    1     / NLPRNT\n    -1     / LPRNT\n")


def _budget(m, files, name="Layout.in"):
    """Run Budget on [(budget file, output file)]; returns (process, log text)."""
    text = MAIN.format(n=len(files)) + "".join(_entry(a, b) for a, b in files)
    (m.dir / "Budget" / name).write_text(text, encoding="latin-1")
    proc = m.run_program("Budget", "Budget", name)
    log = m.dir / "Budget" / "BudgetMessages.out"
    return proc, " ".join(log.read_text(encoding="latin-1").split()) if log.exists() else ""


def to_root_layout(src, dst):
    """Rewrite a budget HDF5 file with its header on the root group, as earlier
    IWFM versions wrote it."""
    with h5py.File(src, "r") as fi, h5py.File(dst, "w") as fo:
        attrs = fi["Attributes"]
        for k in attrs.attrs:
            v = attrs.attrs.get_id(k)
            fo.attrs.create(k, attrs.attrs[k], dtype=v.dtype)
        if "Areas" in attrs:
            areas = attrs["Areas"][()]
            fo.attrs.create("Areas", areas, dtype=areas.dtype)
        for i, name in enumerate(attrs["cLocationNames"][()], start=1):
            fo.attrs.create(f"cLocationName_{i}", np.bytes_(name))
        fi.copy(attrs["DSSOutput%cPathNames"], fo, name="DSSOutput%cPathNames")
        for i, path in enumerate(attrs["DSSOutput%cPathNames"][()], start=1):
            fo.attrs.create(f"DSSOutput%cPathNames{i}", np.bytes_(path))
        for k in fi:
            if k != "Attributes":
                fi.copy(fi[k], fo, name=k)
        return [n.decode().strip() if isinstance(n, bytes) else str(n).strip()
                for n in attrs["cLocationNames"][()]]


@pytest.fixture(scope="module")
def run(scenarios):
    if h.executable("Budget") is None:
        pytest.skip("no Budget executable next to the library")
    return scenarios.run("budget_hdf_layout", end=END)[0]


@pytest.mark.parametrize("name", ["GW", "LWU", "StrmBud"])
def test_root_group_layout_prints_the_same_tables(run, name):
    """A budget whose header is on the root group (earlier IWFM versions) prints
    the tables the current layout prints, character for character."""
    res = run.dir / "Results"
    names = to_root_layout(res / f"{name}.hdf", res / f"{name}_root.hdf")
    with h5py.File(res / f"{name}_root.hdf", "r") as f:
        assert "Attributes" not in f and "cLocationName_1" in f.attrs
    proc, log = _budget(run, [(rf"..\Results\{name}.hdf", f"{name}_cur.bud"),
                              (rf"..\Results\{name}_root.hdf", f"{name}_root.bud")], name=f"Layout_{name}.in")
    assert proc.returncode == 0 and "Program completed successfully" in log, log[-1500:]
    a = (run.dir / "Budget" / f"{name}_cur.bud").read_text(encoding="latin-1")
    b = (run.dir / "Budget" / f"{name}_root.bud").read_text(encoding="latin-1")
    assert names[0] in a and "10/31/1990_24:00" in a
    assert a == b


def _drop(src, dst, attr=None, dataset=None):
    import shutil
    shutil.copy(src, dst)
    with h5py.File(dst, "r+") as f:
        if attr:
            del f["Attributes"].attrs[attr]
        if dataset:
            del f[dataset]


CASES = {
    # (how the file is broken, phrase of the fatal message)
    "not_hdf5": (lambda src, dst: dst.write_text("not an HDF5 file\n" * 20), "Error in opening HDF5 file"),
    "no_time_unit": (lambda src, dst: _drop(src, dst, attr="TimeStep%Unit"),
                     "Attribute TimeStep%Unit cannot be found in file"),
    "no_location_dataset": (lambda src, dst: _drop(src, dst, dataset="Region2 (SR2)"),
                            "Group/dataset Region2 (SR2) cannot be found in file"),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_broken_budget_file_stops_budget(run, case):
    """A broken budget file stops the Budget program with a message (exit status 1)."""
    breaker, phrase = CASES[case]
    res = run.dir / "Results"
    breaker(res / "GW.hdf", res / f"GW_{case}.hdf")
    proc, log = _budget(run, [(rf"..\Results\GW_{case}.hdf", f"GW_{case}.bud")], name=f"Broken_{case}.in")
    assert proc.returncode == 1, log[-1500:]
    assert "FATAL" in log and phrase in log, log[-1500:]
