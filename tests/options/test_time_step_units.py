"""Time steps other than a day: the SampleModel run monthly (UNITT 1MON,
Simulation_Monthly_MAIN.IN's only difference), daily and hourly (1HOUR).

Rate-type time series data are given per data interval and converted to the
simulation time step (TimeSeriesUtilities.f90 AdjustRateTypeData, the text and
HEC-DSS readers): the monthly diversions of Diversions.dat (text, year 4000
rows) are used as the monthly volume in a monthly run, 1/31 of it on each
October day and 1/744 of it each October hour; the monthly precipitation
(HEC-DSS) and evapotranspiration (text) make the same root zone volumes
whatever the time step: October's monthly precipitation and potential ET of
each land use (root zone budget) are the sums of the 31 daily values, and
the 1 October daily values the sums of 24 hourly ones. Time stamps follow the
step: 10/31/1990_24:00 and 11/30/1990_24:00 monthly, 10/01/1990_01:00 first
hourly.
"""
import h5py
import numpy as np
import pytest

import iwfm_harness as h


def _unit(unit):
    def setup(m):
        m.set_main("UNITT", unit)
    return setup


@pytest.fixture(scope="module")
def runs(scenarios):
    return {"monthly": scenarios.run("unit_monthly", _unit("1MON"), end="11/30/1990_24:00"),
            "daily": scenarios.run("unit_daily", _unit("1DAY"), end="11/30/1990_24:00"),
            "hourly": scenarios.run("unit_hourly", _unit("1HOUR"), end="10/02/1990_24:00")}


def _rootzone_volumes(model):
    """{column name: values per time step} of the root zone budget, whole model."""
    with h5py.File(model.dir / "Results" / "RootZone.hdf", "r") as f:
        names = [x.decode().strip() for x in f["Attributes"].attrs["LocationData1%cFullColumnHeaders"]][1:]
        data = f["ENTIRE MODEL AREA"][()]
    assert data.shape[1] == len(names)
    return {n: data[:, j] for j, n in enumerate(names) if "Precipitation" in n or "Potential ET" in n}


def test_time_stamps_follow_the_step(runs):
    assert list(runs["monthly"][1]["dates"]) == ["10/31/1990_24:00", "11/30/1990_24:00"]
    assert runs["daily"][1].n_steps == 61
    hourly = runs["hourly"][1]["dates"]
    assert len(hourly) == 48 and hourly[0] == "10/01/1990_01:00" and hourly[23] == "10/01/1990_24:00"


def test_diversion_data_per_time_step(runs):
    """Diversions.dat volumes per month: the whole month in a monthly step, 1/31 of
    it on each October day, 1/744 of it each October hour."""
    month = runs["monthly"][1]["div_data"][0]
    assert np.all(month > 0)
    np.testing.assert_allclose(runs["daily"][1]["div_data"][:31], np.tile(month / 31, (31, 1)), rtol=1e-12)
    np.testing.assert_allclose(runs["hourly"][1]["div_data"], np.tile(month / 744, (48, 1)), rtol=1e-12)


def test_precipitation_and_et_volumes_add_up(runs):
    """Precipitation and potential ET volumes of every land use: the October month is
    the sum of its days, 1 October the sum of its hours."""
    monthly = _rootzone_volumes(runs["monthly"][0])
    daily = _rootzone_volumes(runs["daily"][0])
    hourly = _rootzone_volumes(runs["hourly"][0])
    assert len(monthly) == 6, sorted(monthly)       # ag, urban, native: precipitation and potential ET
    for name in monthly:
        assert monthly[name][0] > 0, name
        np.testing.assert_allclose(daily[name][:31].sum(), monthly[name][0], rtol=1e-12, err_msg=name)
        np.testing.assert_allclose(daily[name][31:61].sum(), monthly[name][1], rtol=1e-12, err_msg=name)
        np.testing.assert_allclose(hourly[name][:24].sum(), daily[name][0], rtol=1e-12, err_msg=name)
