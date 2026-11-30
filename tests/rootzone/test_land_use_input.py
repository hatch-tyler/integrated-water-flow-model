"""Errors in land use input are reported, not crashes."""
import pytest

import iwfm_harness as h


def test_unknown_element_in_land_use_file_is_reported(scenarios):
    """An element that is not in the model, listed in a land use area file,
    stops the run with a message naming it. (Land use files had no message
    logger, so the error crashed the program with an access violation.)"""
    m = scenarios.model("lu_bad_element")
    m.set_end("10/02/1990_24:00")
    path = m.sim / "RootZone" / "NonPondedAg" / "CropAreas.dat"
    lines = h._read(path)
    i = next(k for k, l in enumerate(lines)
             if not h._is_comment(l) and l.split() and l.split()[0] == "2" and "/" not in l)
    lines[i] = lines[i].replace(" 2 ", " 9999 ", 1)
    h._write(path, lines)
    with pytest.raises(RuntimeError, match="9999 listed for non-ponded crop areas is not in the model"):
        m.run()
