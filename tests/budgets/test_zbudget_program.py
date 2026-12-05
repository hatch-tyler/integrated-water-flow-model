"""The ZBudget program's main input and zone definition options, its HEC-DSS
output, and the inputs that must stop it, on a three-month run.

- Zones to print: all (-1), a list (printed in zone order), the undefined
  zone -99 (refused with a warning, the others printed), none (0).
- DSS output (Class_ZBudget.f90 PrepareZoneFlowOutFile): one record per zone
  and column, /IWFM_ZBUD/ZONE:<z>/VOLUME or AREA//<interval>/<column>/ (DSS 7
  writes the E part 1MON as 1Month), with
  the flows from and to each adjacent zone, holding the values of the text
  output.
- Zone definition files (Class_ZoneList.f90 ReadElemZoneInformation) and
  main inputs that must stop the program with a message, and exit status 1.
"""
import re
import subprocess

import numpy as np
import pytest

import iwfm_harness as h

HEAD = """C  ZBudget main input (written by tests/budgets/test_zbudget_program.py)
    2.295684e-5                   / FACTAROU
    ac.                           / UNITAROU
    2.295684e-5                   / FACTVLOU
    ac.ft.                        / UNITVLOU
    500000                        / CACHE
    {bdt}                         / BDT
    {edt}                         / EDT
    {n}                           / NZBUDGET
"""
FACT = 2.295684e-5


def _entry(zdef, hdf, out, interval, zones):
    lines = [f"    {zdef}      / ZDEFFILE", f"    ..\\Results\\{hdf}      / HDFFILE",
             f"    {out}      / OUTFILE", f"    {interval}      / INTPRNT", f"    {len(zones)}     / NZPRNT"]
    lines += [f"    {z}     / ZPRNT" for z in zones]
    return "\n".join(lines) + "\n"


def _main(entries, bdt="09/30/1990_24:00", edt="12/31/1990_24:00"):
    return HEAD.format(bdt=bdt, edt=edt, n=len(entries)) + "".join(entries)


@pytest.fixture(scope="module")
def run(scenarios):
    if h.executable("ZBudget") is None:
        pytest.skip("no ZBudget executable next to the library")
    m, _ = scenarios.run("zbudget_3mon", end="12/31/1990_24:00")
    return m


def _zbudget(m, text, name="Test.in"):
    (m.dir / "ZBudget" / name).write_text(text, encoding="latin-1")
    proc = m.run_program("ZBudget", "ZBudget", name)
    log = m.dir / "ZBudget" / "ZBudgetMessages.out"
    return proc, log.read_text(encoding="latin-1") if log.exists() else ""


def _tables(text):
    """{zone number: [(date, values)]} of a ZBudget text output."""
    out, zone = {}, None
    for line in text.splitlines():
        mz = re.search(r"ZONE\s+(-?\d+)\b", line)
        if mz and "FOR" in line.upper():
            zone = int(mz.group(1))
            out.setdefault(zone, [])
        md = re.match(r"^\s*(\d\d/\d\d/\d{4}_24:00)\s+(.*)$", line)
        if md and zone is not None:
            out[zone].append((md.group(1), np.array([float(v) for v in md.group(2).split()])))
    return out


def test_zone_lists(run):
    """Zones 2 and 1 listed are printed in zone order; -1 prints every zone; a
    list with the undefined zone -99 prints the others and warns; -99 alone
    prints nothing; zone 0 prints nothing."""
    m = run
    entries = [_entry("ZoneDef_SRs.dat", "GW_ZBud.hdf", "GW_list.bud", "1MON", [2, 1]),
               _entry("ZoneDef_SRs.dat", "GW_ZBud.hdf", "GW_all.bud", "1MON", [-1]),
               _entry("ZoneDef_E1_E10.dat", "GW_ZBud.hdf", "GW_undef.bud", "1MON", [1, -99]),
               _entry("ZoneDef_E1_E10.dat", "GW_ZBud.hdf", "GW_only_undef.bud", "1MON", [-99]),
               _entry("ZoneDef_SRs.dat", "GW_ZBud.hdf", "GW_none.bud", "1MON", [0])]
    proc, log = _zbudget(m, _main(entries))
    assert proc.returncode == 0 and "Program completed successfully" in log, log[-2000:]
    d = m.dir / "ZBudget"
    listed = (d / "GW_list.bud").read_text(encoding="latin-1")
    assert listed == (d / "GW_all.bud").read_text(encoding="latin-1")
    t = _tables(listed)
    assert list(t) == [1, 2], list(t)
    assert [r[0] for r in t[1]] == ["10/31/1990_24:00", "11/30/1990_24:00", "12/31/1990_24:00"]
    assert list(_tables((d / "GW_undef.bud").read_text(encoding="latin-1"))) == [1]
    assert log.count("An undefined zone (-99) cannot be processed!") == 2, log[-3000:]
    assert not (d / "GW_only_undef.bud").exists() or not _tables((d / "GW_only_undef.bud").read_text(encoding="latin-1"))
    assert not (d / "GW_none.bud").exists()


def test_not_enough_time_steps_for_the_interval(run):
    """A yearly print-out of a three-month budget: the program says there are
    not enough time steps and prints no rows."""
    m = run
    proc, log = _zbudget(m, _main([_entry("ZoneDef_SRs.dat", "GW_ZBud.hdf", "GW_year.bud", "1YEAR", [-1])]))
    assert proc.returncode == 0, log[-2000:]
    assert "There are not enough print-out timesteps between specified time period" in " ".join(log.split())


def test_dss_output_holds_the_text_output(run):
    """The groundwater zone budget of the subregions, monthly, to DSS: a record
    per zone and column, including the flows from and to the adjacent zone
    and the storage; each column's three monthly values are the text output's
    (printed to 0.1 ac.ft.)."""
    m = run
    entries = [_entry("ZoneDef_SRs.dat", "GW_ZBud.hdf", "GW_ZB.bud", "1MON", [-1]),
               _entry("ZoneDef_SRs.dat", "GW_ZBud.hdf", "GW_ZB.dss", "1MON", [-1])]
    proc, log = _zbudget(m, _main(entries))
    assert proc.returncode == 0 and "Program completed successfully" in log, log[-2000:]
    data = (m.dir / "ZBudget" / "GW_ZB.dss").read_bytes()
    paths = set(p.decode() for p in re.findall(rb"/IWFM_ZBUD/ZONE:\d+/[A-Z]+/[0-9A-Za-z]*/1Month/[A-Z0-9_]+/", data))
    for z, other in ((1, 2), (2, 1)):
        zp = {p.split("/")[6] for p in paths if p.split("/")[2] == f"ZONE:{z}"}
        assert {f"FLOW_FROM_ZONE_{other}", f"FLOW_TO_ZONE_{other}"} <= zp, sorted(zp)
        assert "ABS_STORAGE" in zp or "DISCREPANCY" in zp, sorted(zp)
    floats = np.frombuffer(data[:len(data) // 4 * 4], dtype="<f4").astype(float)
    from numpy.lib.stride_tricks import sliding_window_view
    w = sliding_window_view(floats, 3)
    t = _tables((m.dir / "ZBudget" / "GW_ZB.bud").read_text(encoding="latin-1"))
    checked, missing = 0, []
    for z, rows in t.items():
        vals = np.array([r[1] for r in rows])
        for j in range(vals.shape[1]):
            col = vals[:, j]
            if np.all(np.abs(col) < 10) or len(set(col)) < 3:
                continue
            checked += 1
            if not np.any(np.all(np.abs(w - col) <= 0.051 + 1e-6 * np.abs(col), axis=1)):
                missing.append((z, j, col.tolist()))
    assert checked >= 10, checked
    assert not missing, missing[:5]


def test_about_prints_the_versions(run):
    """-about at the prompt prints the IWFM and kernel versions."""
    proc = subprocess.run([str(h.executable("ZBudget"))], cwd=run.dir / "ZBudget", input="-about\n",
                          capture_output=True, text=True, encoding="latin-1", timeout=120)
    out = proc.stdout + proc.stderr
    assert "VERSION NUMBERS FOR IWFM AND ITS COMPONENTS" in out, out[-2000:]


ZONE_HEAD = "C zone definition (tests/budgets/test_zbudget_program.py)\n"


def _zdef(extent, names, elems):
    text = ZONE_HEAD + f"     {extent}      / ZEXTENT\nC names\n"
    text += "".join(f"     {z}     {n}\n" for z, n in names)
    text += "C elements\n" + "".join("     " + "   ".join(str(v) for v in e) + "\n" for e in elems)
    return text


BAD_ZONES = {
    "extent": (_zdef(2, [(1, "A")], [(1, 1)]), ["Value entered for ZExtent variable is not recognized in file"]),
    "two_names": (_zdef(1, [(1, "A"), (1, "B")], [(1, 1)]), ["Zone number 1 is given two seperate names!"]),
    "element_not_in_model": (_zdef(1, [(1, "A")], [(1, 1), (9999, 1)]), ["Element number 9999 is not in the model!"]),
    "zone_minus_999": (_zdef(1, [(1, "A")], [(1, -999)]), ["-999 cannot be used as a zone number!"]),
    "element_twice": (_zdef(1, [(1, "A")], [(1, 1), (1, 2)]), ["Multiple zone numbers are specified for element 1!"]),
    "element_layer_twice": (_zdef(0, [(1, "A")], [(1, 1, 1), (1, 1, 2)]),
                            ["Multiple zone numbers are specified for element 1 in layer 1!"]),
    "layer_too_large": (_zdef(0, [(1, "A")], [(1, 9, 1)]),
                        ["Zone layer number at element 1 is specified as 9", "when the number of layers simulated is"]),
    "no_elements": (_zdef(1, [(1, "A")], []), ["End-of-file reached in file Zones_no_elements.dat"]),
}


@pytest.mark.parametrize("case", list(BAD_ZONES))
def test_bad_zone_definition_stops_the_program(run, case):
    """A zone definition the program can't use stops it with a message saying
    why, and exit status 1."""
    m = run
    text, phrases = BAD_ZONES[case]
    (m.dir / "ZBudget" / f"Zones_{case}.dat").write_text(text, encoding="latin-1")
    proc, log = _zbudget(m, _main([_entry(f"Zones_{case}.dat", "GW_ZBud.hdf", f"Bad_{case}.bud", "1MON", [-1])]),
                         name=f"Bad_{case}.in")
    flat = " ".join(log.split())
    for p in phrases:
        assert p in flat, (case, log[-1500:])
    assert "Program completed successfully" not in log
    assert proc.returncode == 1, (case, proc.returncode)


BAD_MAIN = {
    "output_type": ("GW_ZBud.hdf", "GW_e.hdf", ["is not a recognized filetype for Z-Budget output!"]),
    "not_a_zbudget_file": ("GW.hdf", "GW_e.bud", ["GW.hdf"]),
    "missing_file": ("Missing_ZBud.hdf", "GW_e.bud", ["Missing_ZBud.hdf"]),
}


@pytest.mark.parametrize("case", list(BAD_MAIN))
def test_bad_main_input_stops_the_program(run, case):
    """A Z-Budget file that is not one, or a file type it can't print to, stops
    the program with a message naming the file, and exit status 1."""
    m = run
    hdf, out, phrases = BAD_MAIN[case]
    proc, log = _zbudget(m, _main([_entry("ZoneDef_SRs.dat", hdf, out, "1MON", [-1])]), name=f"BadMain_{case}.in")
    flat = " ".join(log.split())
    for p in phrases:
        assert p in flat, (case, log[-1500:])
    assert "FATAL" in log and "Program completed successfully" not in log, (case, log[-1500:])
    assert proc.returncode == 1, (case, proc.returncode)
