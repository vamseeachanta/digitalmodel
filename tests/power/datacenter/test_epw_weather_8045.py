"""Tests for the EPW weather reader and psychrometric wet bulb (#8045 item 1).

Fixture: the 8 header lines and the 24 hourly rows of 6 July from the public
NREL TMY3 file for Golden, Colorado (WMO 724666, station elevation 1829 m),
as shipped in the EnergyPlus repository. Provenance in ``data/epw/README.md``.

Comparator for the wet-bulb values: PsychroLib 2.5.0 (MIT licence, Meyer and
Thevenard 2019, JOSS 4(33) 1137), ``GetTWetBulbFromTDewPoint`` in SI units with
its tolerance set to 1e-6 K. It implements the same ASHRAE Handbook -
Fundamentals (2017) ch. 1 equations (5, 6, 20, 33, 35, 36), so it is an
implementation check, not an independent measurement.
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.power.datacenter import epw_weather
from digitalmodel.power.datacenter.cooling_plant_annual import (
    cooling_plant_annual_energy,
)
from digitalmodel.power.datacenter.epw_weather import (
    epw_weather_bins,
    read_epw,
    saturation_vapour_pressure_pa,
    wet_bulb_from_dew_point_c,
)

FIXTURE = (
    Path(__file__).parent / "data" / "epw" / "USA_CO_Golden-NREL.724666_TMY3_jul06.epw"
)


# (dry bulb degC, dew point degC, station pressure Pa, PsychroLib wet bulb degC)
# Synthetic plant inputs (assumed, as in test_cooling_plant_annual.py).
BASE = dict(
    it_load_kw=1000.0,
    chw_supply_c=15.0,
    chw_return_c=25.0,
    evaporator_approach_k=5.0,
    air_cooled_condenser_approach_k=15.0,
    water_cooled_condenser_approach_k=2.0,
    tower_approach_k=4.0,
    condenser_water_range_k=5.0,
    economizer_approach_k=2.0,
    minimum_lift_k=15.0,
    carnot_efficiency=0.5,
    chw_pump_kw_per_kw=0.02,
    heat_rejection_kw_per_kw=0.03,
    installed_cooling_capacity_kw=1200.0,
    cycles_of_concentration=4.0,
    drift_fraction=0.0005,
    latent_heat_kj_per_kg=2450.0,
    water_specific_heat_kj_per_kgk=4.18,
    water_density_kg_per_m3=1000.0,
)

PSYCHROLIB_CASES = [
    (14.0, 8.0, 82700.0, 10.424566388130152),  # fixture hour 1
    (26.0, 11.0, 82800.0, 16.159849077463168),  # fixture hour 14
    (30.0, 20.0, 101325.0, 22.939216196537075),  # sea level
    (-5.0, -10.0, 82700.0, -6.793349683284777),  # below freezing
]


@pytest.mark.parametrize("db, dp, p, expected", PSYCHROLIB_CASES)
def test_wet_bulb_matches_psychrolib(db, dp, p, expected):
    assert wet_bulb_from_dew_point_c(db, dp, p) == pytest.approx(expected, abs=1e-4)


def test_saturation_pressure_at_20c_matches_psychrolib():
    # PsychroLib 2.5.0 GetSatVapPres(20.0) = 2338.8037000739814 Pa
    assert saturation_vapour_pressure_pa(20.0) == pytest.approx(2338.8037000739814, rel=1e-9)


def test_saturated_air_wet_bulb_equals_dry_bulb():
    assert wet_bulb_from_dew_point_c(20.0, 20.0, 101325.0) == pytest.approx(20.0, abs=1e-6)


def test_dew_point_above_dry_bulb_rejected():
    with pytest.raises(ValueError, match="dew point"):
        wet_bulb_from_dew_point_c(20.0, 21.0, 101325.0)


def test_station_pressure_changes_wet_bulb():
    # Same dry bulb and dew point at 82.8 kPa and at 101.325 kPa: the wet bulb
    # differs by about 0.65 K, which a sea-level fit (Stull 2011) cannot show.
    # PsychroLib 2.5.0 at 101325 Pa: 16.8068783581257 degC.
    low = wet_bulb_from_dew_point_c(26.0, 11.0, 82800.0)
    sea = wet_bulb_from_dew_point_c(26.0, 11.0, 101325.0)
    assert sea == pytest.approx(16.8068783581257, abs=1e-4)
    assert sea - low == pytest.approx(16.8068783581257 - 16.159849077463168, abs=2e-4)


def test_read_epw_location_and_rows():
    wx = read_epw(FIXTURE)
    loc = wx["location"]
    assert loc["wmo"] == "724666"
    assert loc["latitude_deg"] == 39.74
    assert loc["longitude_deg"] == -105.18
    assert loc["time_zone_h"] == -7.0
    assert loc["elevation_m"] == 1829.0
    assert len(wx["dry_bulb_c"]) == 24
    # Hour 1 and hour 14 of 6 July, fields 7 to 10 of the data rows.
    assert wx["dry_bulb_c"][0] == 14.0
    assert wx["dew_point_c"][0] == 8.0
    assert wx["pressure_pa"][0] == 82700.0
    assert wx["dry_bulb_c"][13] == 26.0
    assert wx["wet_bulb_c"][13] == pytest.approx(16.159849077463168, abs=1e-4)
    assert all(wb <= db for wb, db in zip(wx["wet_bulb_c"], wx["dry_bulb_c"]))
    assert all(wb >= dp for wb, dp in zip(wx["wet_bulb_c"], wx["dew_point_c"]))


def test_read_epw_accepts_text():
    wx = read_epw(FIXTURE.read_text())
    assert len(wx["wet_bulb_c"]) == 24


def test_missing_value_code_rejected(tmp_path):
    lines = FIXTURE.read_text().splitlines()
    f = lines[8].split(",")
    f[7] = "99.9"  # EPW missing-value code for dew point
    lines[8] = ",".join(f)
    bad = tmp_path / "bad.epw"
    bad.write_text("\n".join(lines) + "\n")
    with pytest.raises(ValueError, match="missing"):
        read_epw(bad)


@pytest.mark.parametrize("rate", [2, 4])
def test_subhourly_file_rejected(rate):
    # EnergyPlus Auxiliary Programs 24.1 p. 61, DATA PERIODS field 3.
    lines = FIXTURE.read_text().splitlines()
    lines[7] = lines[7].replace("DATA PERIODS,1,1,", f"DATA PERIODS,1,{rate},", 1)
    text = "\n".join(lines[:8] + [row for row in lines[8:] for _ in range(rate)])
    with pytest.raises(ValueError, match="records per hour"):
        read_epw(text)


def test_subhourly_overcount_and_year_limit():
    root = Path(__file__).resolve().parents[3]
    note = root / "changelog.d/8045-epw-subhourly.md"
    text = (note if note.exists() else root / "CHANGELOG.md").read_text(encoding="utf-8")
    assert "bin hours were inflated by the number of records per hour" in " ".join(text.split())
    # The old row count for a full half-hourly year cannot produce annual totals.
    bins = [{"hours": 365 * 24 * 2, "dry_bulb_c": 20, "wet_bulb_c": 14}]
    with pytest.raises(ValueError, match="8784"):
        cooling_plant_annual_energy(weather_bins=bins, plant="water_cooled", **BASE)


def test_short_header_rejected():
    with pytest.raises(ValueError, match="DATA PERIODS"):
        read_epw("LOCATION,x,,,,1,0,0,0,0\n1999,7,6,1,0,x,14,8,67,82700\n")


def test_bins_feed_the_screen():
    bins = epw_weather_bins(FIXTURE, bin_width_k=2.0)
    assert sum(b["hours"] for b in bins) == 24
    assert all(b["wet_bulb_c"] <= b["dry_bulb_c"] for b in bins)
    out = cooling_plant_annual_energy(weather_bins=bins, plant="water_cooled", **BASE)
    # 24 h of 8760: the screen runs and warns that the year is partial.
    assert out["annual_it_energy_mwh"] == pytest.approx(24.0)
    assert any("not a full year" in w for w in out["warnings"])


def _hour_14():
    lines = FIXTURE.read_text().splitlines()
    return lines[:8], lines[8 + 13].split(",")


@pytest.mark.parametrize("pressure", [8280, 30999, 120001, None])
def test_epw_rejects_invalid_or_shifted_pressure(pressure):
    header, fields = _hour_14()
    if pressure is None:
        del fields[9]  # Radiation is now in the pressure column.
    else:
        fields[9] = str(pressure)
    with pytest.raises(ValueError, match="station pressure"):
        read_epw("\n".join(header + [",".join(fields)]))


@pytest.mark.parametrize("token", ["82_800", "invalid", ""])
def test_epw_malformed_pressure_identifies_the_field(token):
    header, fields = _hour_14()
    fields[9] = token
    with pytest.raises(ValueError, match="EPW line 9 field 10"):
        read_epw("\n".join(header + [",".join(fields)]))


def test_epw_station_pressure_endpoints():
    header, fields = _hour_14()
    fields[9] = "31000"
    with pytest.raises(ValueError, match="station pressure"):
        read_epw("\n".join(header + [",".join(fields)]))
    for pressure in (31000.5, 120000):
        fields[9] = str(pressure)
        assert read_epw("\n".join(header + [",".join(fields)]))["pressure_pa"] == [pressure]


def test_wet_bulb_requires_real_temperatures_and_pressure():
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1),
                np.datetime64("2025"), 1 + 0j, "invalid"):
        for index in range(3):
            args = [np.int32(20), np.int32(0), np.int32(82800)]
            args[index] = bad
            with pytest.raises((TypeError, ValueError)):
                wet_bulb_from_dew_point_c(*args)
            with pytest.raises((TypeError, ValueError)):
                epw_weather._w_from_wet_bulb(*args)


def test_wet_bulb_equation_references_by_phase():
    # ASHRAE Fundamentals (2017), SI, ch. 1 section 7.
    assert "eqn 33 (Tw >= 0 degC)" in epw_weather.__doc__
    assert "eqn 35 (Tw < 0 degC)" in epw_weather.__doc__


@pytest.mark.parametrize(
    "field, value, name",
    [
        (1, 13, "month"),
        (2, 32, "day"),
        (3, 0, "hour"),
        (3, 25, "hour"),
        (8, -1, "relative humidity"),
        (8, 111, "relative humidity"),
    ],
)
def test_invalid_epw_hourly_fields_are_not_returned(field, value, name):
    header, fields = _hour_14()
    fields[field] = str(value)
    with pytest.raises(ValueError, match=name):
        read_epw("\n".join(header + [",".join(fields)]))


@pytest.mark.parametrize("humidity", [0, 110])
def test_epw_leap_day_and_humidity_endpoints(humidity):
    header, fields = _hour_14()
    fields[1:4] = ["2", "29", "24"]
    fields[8] = str(humidity)
    assert read_epw("\n".join(header + [",".join(fields)]))[
        "relative_humidity_pct"
    ] == [humidity]
