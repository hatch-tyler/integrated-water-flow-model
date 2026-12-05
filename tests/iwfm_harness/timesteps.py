"""Rewrite the SampleModel to run without tracking dates (BDT given as a number).

With BDT a number, IWFM counts time steps of DELTAT in UNITT instead of dates
and reads its time series text files without time stamps: each row starts with
a number (any) instead of a time stamp, a new row is read every NSP time steps
(rate-type data, e.g. pumping per month, are divided by NSP) and the file is
read again from its first row after NFQ rows (0: never).

``set_not_tracked`` rewrites the daily SampleModel for a short run inside one
month (October 1990 by default): every time-stamped data file keeps only the
rows in force on those days, without the time stamp, with NSP the number of
days of that row's data interval (so rate-type data are divided as the dated
run divides them) and NFQ 1 (a single row read again and again). The dated
run (``set_text_inputs`` alone) and the undated one must then simulate the
same thing.

Precip.dat and UrbanWaterUseSpecs.dat read HEC-DSS, which needs dates:
``set_text_inputs`` replaces them by text files in both runs.
"""
import datetime as dt
import re

from . import _is_comment, _read, _write, set_tagged_value

STAMP = re.compile(r"^(\s*)(\d\d)/(\d\d)/(\d{4})_(\d\d):(\d\d)(?=\s)")

# Time series data files of the daily SampleModel (under Simulation/) with their
# NSP and NFQ tags
TS_FILES = {
    "ET.dat": ("NSPET", "NFQET"),
    "Precip.dat": ("NSPRN", "NFQRN"),
    "IrigFrac.dat": ("NSPIRF", "NFQIRF"),
    "SupplyAdjust.dat": ("NSPADJ", "NFQADJ"),
    "GW/BoundTSD.dat": ("NSPHTS", "NFQHTS"),
    "GW/TSPumping.dat": ("NSPPUMP", "NFQPUMP"),
    "Lake/MaxLakeElev.dat": ("NSPHLMX", "NFQHLMX"),
    "RootZone/IrigPeriod.dat": ("NSPIP", "NFQIP"),
    "RootZone/NativeVeg/NativeVegArea.dat": ("NSPLNVRV", "NFQLNVRV"),
    "RootZone/NonPondedAg/CropAreas.dat": ("NSPLNNP", "NFQLNNP"),
    "RootZone/NonPondedAg/MinMoist.dat": ("NSPSM", "NFQSM"),
    "RootZone/NonPondedAg/RootDepthFrac.dat": ("NSPRDF", "NFQRDF"),
    "RootZone/PondedAg/PondDepth.dat": ("NSPPND", "NFQPND"),
    "RootZone/PondedAg/RiceAreas.dat": ("NSPLNP", "NFQLNP"),
    "RootZone/PondedAg/RiceOps.dat": ("NSPFLW", "NFQFLW"),
    "RootZone/ReturnFlowFrac.dat": ("NSPRT", "NFQRT"),
    "RootZone/ReuseFrac.dat": ("NSPRUF", "NFQRUF"),
    "RootZone/SurfaceFlowDest.dat": ("NSPDSTN", "NFQDSTN"),
    "RootZone/Urban/PerCapWaterUse.dat": ("NSPWU", "NFQWU"),
    "RootZone/Urban/Population.dat": ("NSPPOP", "NFQPOP"),
    "RootZone/Urban/UrbanAreas.dat": ("NSPLNU", "NFQLNU"),
    "Stream/Diversions.dat": ("NSPDV", "NFQDV"),
    "Stream/StreamInflow.dat": ("NSPSTRM", "NFQSTRM"),
    "RootZone/Urban/UrbanWaterUseSpecs.dat": ("NSPURBSP", "NFQURBSP"),
}

PRECIP_ROWS = """\
C   precipitation of the two gages, inches per month (written by iwfm_harness.timesteps)
    09/30/1990_24:00      2.10      1.70
    10/31/1990_24:00      1.30      0.90
    11/30/1990_24:00      3.20      2.60
    12/31/1990_24:00      4.40      3.80
"""
URBAN_SPEC_ROWS = """C   indoor fraction of urban water use (written by iwfm_harness.timesteps)
    09/30/2500_24:00      0.60
"""


def _stamp_date(m):
    """The date of a time stamp match (24:00 is the end of that day); year 4000 kept."""
    mm, dd, yyyy = int(m.group(2)), int(m.group(3)), int(m.group(4))
    return dt.date(yyyy, mm, dd)


def _batches(lines):
    """(first line, last line + 1, date) of each time-stamped record of a data file:
    the stamped line and the data lines after it up to the next stamp or comment."""
    out = []
    for i, line in enumerate(lines):
        if _is_comment(line):
            continue
        m = STAMP.match(line)
        if m:
            out.append([i, i + 1, _stamp_date(m)])
        elif out and out[-1][1] == i and line.strip():
            out[-1][1] = i + 1
    return [tuple(b) for b in out]


def _in_force(batches, first, last):
    """The record in force from day ``first`` to day ``last`` and the days of its data
    interval (None for a single record, which is never divided)."""
    def key(d):          # year 4000 rows repeat every year: compare by month and day
        return (first.year if d.year == 4000 else d.year, d.month, d.day)

    def real(d):
        return dt.date(first.year if d.year == 4000 else d.year, d.month,
                       min(d.day, 28) if d.month == 2 and d.year == 4000 else d.day)

    ordered = sorted(batches, key=lambda b: key(b[2]))
    for k, b in enumerate(ordered):
        if key(b[2]) >= (last.year, last.month, last.day):
            prev = None
            if k > 0:
                prev = real(ordered[k - 1][2])
                if prev >= first:
                    raise ValueError(f"the data change between {first} and {last}")
            elif len(ordered) > 1:   # first record: the interval of the next one
                prev = real(b[2]) - (real(ordered[1][2]) - real(b[2]))
            days = None if prev is None else (real(b[2]) - prev).days
            return b, days
    raise ValueError(f"no record covers {last}")


def set_text_inputs(m):
    """The time series the SampleModel reads from HEC-DSS (Precip.dat: two gages;
    UrbanWaterUseSpecs.dat: the indoor fraction of urban water use) are read from
    text instead."""
    for rel, rows in (("Precip.dat", PRECIP_ROWS), ("RootZone/Urban/UrbanWaterUseSpecs.dat", URBAN_SPEC_ROWS)):
        path = m.sim / rel
        keep = [line for line in _read(path)
                if _is_comment(line) or not re.match(r"^\s*\d+\s+/SAMPLE_PROBLEM/", line)]
        while keep and not keep[-1].strip():      # a blank line would be read as a data row
            keep.pop()
        if keep and not keep[-1].endswith("\n"):
            keep[-1] += "\n"
        _write(path, keep + [rows])
        set_tagged_value(path, "DSSFL", "")


def set_not_tracked(m, first=dt.date(1990, 10, 1), n_days=10, ts_files=TS_FILES):
    """Run n_days daily steps from ``first`` without dates: BDT 0.0, DELTAT 1.0, UNITT
    1DAY, EDT n_days, and every time series file reduced to the undated record in
    force (see the module docstring). The inputs must already be text (set_text_inputs)."""
    last = first + dt.timedelta(days=n_days - 1)
    for rel, (nsp_tag, nfq_tag) in ts_files.items():
        path = m.sim / rel
        lines = _read(path)
        batches = _batches(lines)
        if not batches:
            raise ValueError(f"{path}: no time-stamped data")
        (b0, b1, _), days = _in_force(batches, first, last)
        record = list(lines[b0:b1])
        record[0] = STAMP.sub(lambda mt: mt.group(1) + "1               ", record[0])
        start, end = batches[0][0], max(b[1] for b in batches)
        lines = lines[:start] + record + lines[end:]
        _write(path, lines)
        set_tagged_value(path, nsp_tag, days or 1)
        set_tagged_value(path, nfq_tag, 1)
    _set_main_not_tracked(m, n_days)


def _set_main_not_tracked(m, n_days):
    """BDT 0.0 and the 'not tracked' DELTAT / UNITT / EDT lines instead of the dated
    UNITT / EDT lines (which become comments)."""
    lines = _read(m.main)
    out, seen = [], {}
    for line in lines:
        tag = re.search(r"/\s*(BDT|UNITT|EDT|DELTAT)\b", line)
        if tag and not line.startswith("C"):
            name = tag.group(1)
            seen[name] = seen.get(name, 0) + 1
            label = line[line.index("/"):]
            if name == "BDT":
                line = "        0.0                     " + label
            elif seen[name] == 1 and name in ("UNITT", "EDT"):
                line = "*" + line[1:]          # the dated entries: comments
            elif name == "DELTAT":
                line = "        1.0                     " + label
            elif name == "UNITT":
                line = "        1DAY                    " + label
            elif name == "EDT":
                line = f"        {float(n_days):<24}" + label
        out.append(line)
    _write(m.main, out)
