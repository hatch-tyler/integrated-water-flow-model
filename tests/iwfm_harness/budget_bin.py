"""Write a budget HDF5 file (as the model writes it) as a budget binary file,
the format earlier IWFM versions wrote and the Budget program and library
still read (Class_BudgetInputFile.f90 ReadHeader_FromBinFile, Class_Budget.f90
PrintResults_ReadFromBinFile and ReadData_SelectedColumns_FromBinFile).

The binary file is a Fortran stream file: the header, every item in the order
ReadHeader_FromBinFile reads it (characters at their declared lengths, blank
padded; integers and logicals 4 bytes; reals 8 bytes), then for each time step
the data of each location in turn (its data columns as 8-byte reals).
"""
import struct

import h5py
import numpy as np

# Package_Budget/Budget_Parameters.f90, TimeSeriesUtilities.f90
DESCRIPTOR_LEN, TITLE_LEN, FORMAT_LEN, LOCATION_LEN, HEADER_LEN, PATH_LEN = 100, 1000, 500, 100, 100, 80
TIMESTAMP_LEN, UNIT_LEN = 16, 6


def _text(value, n):
    if isinstance(value, bytes):
        value = value.decode("latin-1")
    value = str(value).rstrip("\x00")
    if len(value) > n:
        raise ValueError(f"{value!r} is longer than {n} characters")
    return value.ljust(n).encode("latin-1")


def hdf_to_bin(hdf_path, bin_path):
    """Write the budget in hdf_path as a binary budget file bin_path; returns
    {location name: (time steps x columns) array} of the data written."""
    out = bytearray()
    i4 = lambda v: out.extend(struct.pack("<i", int(v)))           # noqa: E731
    r8 = lambda v: out.extend(struct.pack("<d", float(v)))         # noqa: E731
    s = lambda v, n: out.extend(_text(v, n))                       # noqa: E731
    with h5py.File(hdf_path, "r") as f:
        a = f["Attributes"].attrs
        names = [n.decode("latin-1").strip() if isinstance(n, bytes) else str(n).strip()
                 for n in f["Attributes/cLocationNames"][()]]
        nt = int(a["NTimeSteps"])
        s(a["Descriptor"], DESCRIPTOR_LEN)
        i4(nt)
        i4(int(a["TimeStep%TrackTime"]) != 0)
        r8(a["TimeStep%DeltaT"])
        i4(a["TimeStep%DeltaT_InMinutes"])
        s(a["TimeStep%Unit"], UNIT_LEN)
        s(a["TimeStep%BeginDateAndTime"], TIMESTAMP_LEN)
        r8(a["TimeStep%BeginTime"])
        areas = np.asarray(f["Attributes/Areas"][()], dtype=float) if int(a["NAreas"]) else np.zeros(0)
        i4(areas.size)
        for v in areas:
            r8(v)
        i4(a["ASCIIOutput%TitleLen"])
        titles = list(a["ASCIIOutput%cTitles"])
        i4(len(titles))
        for t in titles:
            s(t, TITLE_LEN)
        for p in a["ASCIIOutput%lTitlePersist"]:
            i4(int(p) != 0)
        s(a["ASCIIOutput%cFormatSpec"], FORMAT_LEN)
        nlines = int(a["ASCIIOutput%NColumnHeaderLines"])
        i4(nlines)
        i4(len(names))
        for n in names:
            s(n, LOCATION_LEN)
        nlocdata = int(a["NLocationData"])
        i4(nlocdata)
        ncols = []
        for k in range(1, nlocdata + 1):
            p = f"LocationData{k}%"
            nc = int(a[p + "NDataColumns"])
            ncols.append(nc)
            i4(nc)
            i4(8 * nc)                                   # storage units (bytes) of one time step
            for h in a[p + "cFullColumnHeaders"]:
                s(h, HEADER_LEN)
            for t in a[p + "iDataColumnTypes"]:
                i4(t)
            for w in a[p + "iColWidth"]:
                i4(w)
            for line in range(1, nlines + 1):
                hdrs = list(a[f"{p}L{line}_cColumnHeaders"])
                if len(hdrs) != nc + 1:
                    raise ValueError(f"{hdf_path}: {p}L{line} has {len(hdrs)} headers for {nc} columns")
                for h in hdrs:
                    s(h, HEADER_LEN)
            for spec in a[p + "cColumnHeadersFormatSpec"]:
                s(spec, FORMAT_LEN)
        paths = list(f["Attributes/DSSOutput%cPathNames"][()])
        i4(len(paths))
        for pth in paths:
            s(pth, PATH_LEN)
        types = list(a["DSSOutput%iDataTypes"])
        i4(len(types))
        for t in types:
            i4(t)
        data = {}
        for k, n in enumerate(names):
            d = np.asarray(f[n][()], dtype=float)
            nc = ncols[0] if nlocdata == 1 else ncols[k]
            if d.shape != (nt, nc):
                raise ValueError(f"{hdf_path}: {n} has shape {d.shape}, expected {(nt, nc)}")
            data[n] = d
        for t in range(nt):
            for n in names:
                out.extend(np.ascontiguousarray(data[n][t], dtype="<f8").tobytes())
    with open(bin_path, "wb") as g:
        g.write(out)
    return data
