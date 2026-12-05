"""Rewrite a budget HDF5 file (as the model writes it) with another column layout
or title, the way budget files of earlier IWFM versions look.

Readers of budget files written by earlier versions take their layout from the
number of columns (stream budgets: 17 columns with Time before the Diversion
Spills column was added, 18 before the GW Return Flow column, v5.0 stream reach
budgets of 17 columns with Change in Storage and no surface evaporation;
Class_BaseAppStream.f90, Class_StrmNodeBudget.f90, Class_AppStream_v50.f90
GetBudget_MonthlyFlows_GivenFile) and the component version from the titles
(Package_AppStream.f90 GetPackageVersion). ``rewrite_budget`` writes such a file
from a current one: the data columns chosen by title, new columns inserted, the
version text of the titles replaced.
"""
import re

import h5py
import numpy as np


def _strings(values, like):
    """Byte strings with the dtype of the attribute ``like``."""
    return np.array([v if isinstance(v, bytes) else str(v).encode("latin-1") for v in values],
                    dtype=like.dtype)


def column_titles(path):
    """The full column titles of a budget HDF5 file (without Time)."""
    with h5py.File(path, "r") as f:
        return [t.decode("latin-1").strip() for t in f["Attributes"].attrs["LocationData1%cFullColumnHeaders"][1:]]


def rewrite_budget(src, dst, columns, version=None):
    """Write the budget ``src`` as ``dst`` with the data columns ``columns``: each a
    column title of ``src`` or ``(new title, values)`` with ``values`` a
    (time steps,) array or a function (location name, src data) -> array.
    ``version`` (e.g. "4.2") replaces the component version in the titles
    ("(vX.Y-"). Returns {location name: (time steps x columns) data written}."""
    with h5py.File(src, "r") as f, h5py.File(dst, "w") as g:
        a = f["Attributes"].attrs
        if int(a["NLocationData"]) != 1:
            raise ValueError(f"{src}: one column layout for all locations expected")
        full = [t.decode("latin-1").strip() for t in a["LocationData1%cFullColumnHeaders"]]
        nlines = int(a["ASCIIOutput%NColumnHeaderLines"])
        # where each new column comes from: index into src columns (with Time at 0), or values
        picks = [0]
        for c in columns:
            picks.append(full.index(c) if isinstance(c, str) else c)
        names = [n.decode("latin-1").strip() for n in f["Attributes/cLocationNames"][()]]
        nc = len(columns)
        written = {}
        for n in names:
            d = np.asarray(f[n][()], dtype=float)
            cols = []
            for p in picks[1:]:
                if isinstance(p, int):
                    cols.append(d[:, p - 1])
                else:
                    v = p[1](n, d) if callable(p[1]) else p[1]
                    cols.append(np.broadcast_to(np.asarray(v, dtype=float), d.shape[:1]))
            written[n] = np.column_stack(cols)
            src_ds = f[n]
            chunks = (src_ds.chunks[0], nc) if src_ds.chunks else None
            ds = g.create_dataset(n, data=written[n], chunks=chunks, maxshape=(src_ds.maxshape[0], nc))
            for k, v in src_ds.attrs.items():
                ds.attrs[k] = v
            if "ChunkDims" in src_ds.attrs:          # (columns, time steps)
                cd = np.array(src_ds.attrs["ChunkDims"])
                cd[0] = nc
                ds.attrs["ChunkDims"] = cd
        ga = g.create_group("Attributes").attrs
        for k in a:
            ga[k] = a[k]
        ga["LocationData1%NDataColumns"] = nc

        def per_column(key, extra=None):
            old = a[key]
            vals = []
            for p in picks:
                if isinstance(p, int):
                    vals.append(old[p])
                else:
                    vals.append(extra(p[0]) if extra else old[1])
            ga[key] = np.array(vals, dtype=old.dtype)

        per_column("LocationData1%cFullColumnHeaders", lambda t: t.encode("latin-1"))
        per_column("LocationData1%iColWidth")
        types = a["LocationData1%iDataColumnTypes"]       # new columns: volumetric, as the first one
        ga["LocationData1%iDataColumnTypes"] = np.array([types[p - 1] if isinstance(p, int) else types[0]
                                                         for p in picks[1:]], dtype=types.dtype)
        for line in range(1, nlines + 1):
            per_column(f"LocationData1%L{line}_cColumnHeaders", lambda t: b"")
        specs = [s.decode("latin-1") for s in a["LocationData1%cColumnHeadersFormatSpec"]]
        specs = [s.replace(f"{len(full)}A0)", f"{nc + 1}A0)") for s in specs]
        ga["LocationData1%cColumnHeadersFormatSpec"] = _strings(specs, a["LocationData1%cColumnHeadersFormatSpec"])
        # DSS path names: one per location and data column, in location order
        paths = list(f["Attributes/DSSOutput%cPathNames"][()])
        nold = len(full) - 1
        new_paths = []
        for k in range(len(names)):
            block = paths[k * nold:(k + 1) * nold]
            for p in picks[1:]:
                new_paths.append(block[p - 1] if isinstance(p, int) else block[0])
        g["Attributes"].create_dataset("DSSOutput%cPathNames",
                                       data=np.array(new_paths, dtype=f["Attributes/DSSOutput%cPathNames"].dtype))
        ga["DSSOutput%NPathNames"] = len(new_paths)
        g["Attributes"].create_dataset("cLocationNames", data=f["Attributes/cLocationNames"][()])
        if version is not None:
            titles = [t.decode("latin-1") for t in a["ASCIIOutput%cTitles"]]
            titles = [re.sub(r"\(v\d+\.\d+-", f"(v{version}-", t) for t in titles]
            ga["ASCIIOutput%cTitles"] = _strings(titles, a["ASCIIOutput%cTitles"])
    return written
