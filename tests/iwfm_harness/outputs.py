"""Readers for the SampleModel's text and HDF outputs, used to compare runs
whose outputs are printed differently (other units, other file formats, a run
split in two).

Text values carry only the digits they are printed with, so comparisons of
text outputs allow half a unit in the last printed digit of each value
(``half_ulp``) rather than a guessed tolerance.
"""
import re
from pathlib import Path

import numpy as np

DATE = re.compile(r"^\s*(\d\d/\d\d/\d{4}_\d\d:\d\d)")


def _lines(path):
    with open(path, encoding="latin-1") as f:
        return f.read().splitlines()


def is_comment(line):
    return line[:1] in ("C", "c", "*")


def dated_rows(path):
    """{time stamp: [value tokens]} of a time series text output: the tokens after
    the time stamp plus those of the non-comment lines that follow it before the
    next time stamp (e.g. layer 2 of GWHeadAll.out)."""
    rows, cur = {}, None
    for line in _lines(path):
        m = DATE.match(line)
        if m:
            cur = m.group(1)
            rows[cur] = line[m.end():].split()
        elif cur is not None and line.strip() and not is_comment(line):
            rows[cur] += line.split()
    return rows


def final_state(path):
    """Numeric rows (without the ID) of an end-of-simulation file (FinalGWHeads.out,
    ...): every data line that is not a '/ TAG' line."""
    rows = []
    for line in _lines(path):
        if is_comment(line) or "/" in line or not line.strip():
            continue
        rows.append([float(t) for t in line.split()[1:]])
    return np.array(rows)


def half_ulp(token):
    """Half a unit in the last digit of a printed number ('280.0000', '-0.1046E-01',
    '0.200', '-0.00')."""
    t = token.strip().upper()
    mant, _, exp = t.partition("E")
    dec = len(mant.split(".")[1]) if "." in mant else 0
    return 0.5 * 10.0 ** (-dec) * 10.0 ** (int(exp) if exp else 0)


def tokens_to_arrays(tokens):
    """(values, half ulps) of printed number tokens."""
    return (np.array([float(t) for t in tokens]),
            np.array([half_ulp(t) for t in tokens]))


def hdf_datasets(path):
    """{name: array} of every dataset in an HDF5 file."""
    import h5py
    out = {}
    with h5py.File(path, "r") as f:
        f.visititems(lambda n, o: out.__setitem__(n, o[()]) if isinstance(o, h5py.Dataset) else None)
    return out


def text_outputs(results):
    return sorted(p.name for p in Path(results).glob("*.out"))


def hdf_outputs(results):
    return sorted(p.name for p in Path(results).glob("*.hdf"))
