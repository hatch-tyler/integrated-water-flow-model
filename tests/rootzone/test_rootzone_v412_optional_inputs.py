"""Initial abstraction (IA) and root depth scaling factors in a v4.12 root zone.

DWR's templates document both for root zone v4.13, but official IWFM reads
them in every v4.1x version (the urban and native/riparian tables take one more
value per land use when IA is given; the scaling factors are the optional last
data set of each land use file), and pyiwfm writes v4.12 files with IA. The fork
reads them the same way: IA of 0.2 (the default) changes nothing, IA of 0 sheds
more runoff, and a scaling row for all elements is used.
"""
import pytest

import iwfm_harness as h

END = "03/31/1991_24:00"
URBAN = "Urban/Urban_MAIN.dat"
NATIVE = "NativeVeg/NativeVeg_MAIN.dat"
NONPONDED = "NonPondedAg/NonPondedAg_MAIN.dat"


def _edit_rows(m, rel, nfields, fn):
    """Replace the fields of every data row with ``nfields`` fields by ``fn(fields)``."""
    path = m.sim / "RootZone" / rel
    lines = h._read(path)
    n = 0
    for i, line in enumerate(lines):
        if not line.strip() or h._is_comment(line):
            continue
        fields = line.split("/")[0].split()
        if len(fields) == nfields:
            lines[i] = "    " + "  ".join(fn(fields)) + "\n"
            n += 1
    assert n > 0, (rel, nfields)
    h._write(path, lines)


def _with_ia(ia):
    def setup(m):
        _edit_rows(m, URBAN, 10, lambda f: f[:3] + [str(ia)] + f[3:])            # IE PERV CNURB [IA] ...
        _edit_rows(m, NATIVE, 6, lambda f: f[:3] + [str(ia), str(ia)] + f[3:])   # IE CNNV CNRV [IANV IARV] ...
    return setup


def _run(scenarios, name, setup=None):
    return scenarios.run(name, setup=setup, end=END)[0]


def _results(m):
    return m.dir / "Results"


@pytest.fixture(scope="module")
def plain(scenarios):
    return _run(scenarios, "rz412_plain")


def test_ia_of_0_2_is_the_default(scenarios, plain):
    """IA columns of 0.2 in the urban and native/riparian tables of a v4.12
    root zone are read and give the same results as no IA (default 0.2)."""
    ia = _run(scenarios, "rz412_ia_0.2", _with_ia(0.2))
    diffs = h.output_differences(_results(plain), _results(ia))
    assert not diffs, "\n".join(diffs[:10])


def test_ia_of_0_is_used(scenarios, plain):
    """IA of 0 in a v4.12 root zone is used: the results change."""
    ia = _run(scenarios, "rz412_ia_0", _with_ia(0.0))
    assert h.output_differences(_results(plain), _results(ia))


def test_scaling_factors_are_used(scenarios, plain):
    """A root depth scaling row for all elements (element ID 0) after the
    initial conditions of a v4.12 non-ponded ag file is read and used."""
    def setup(m):
        path = m.sim / "RootZone" / NONPONDED
        lines = h._read(path)
        ncrops = None
        for line in lines:
            if line.strip() and not h._is_comment(line):
                fields = line.split("/")[0].split()
                if fields and fields[0] == "1" and len(fields) > 2:
                    ncrops = len(fields) - 2          # last table: initial conditions IE FRACPRECIP SOILM(crops)
        h._write(path, lines + ["    0" + "  0.5" * ncrops + "\n"])
    scaled = _run(scenarios, "rz412_scaled", setup)
    assert h.output_differences(_results(plain), _results(scaled))
