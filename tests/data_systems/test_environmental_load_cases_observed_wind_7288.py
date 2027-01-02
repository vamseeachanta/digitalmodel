# ABOUTME: Gulf operational load cases with the buoy's own hourly wind (NDBC 42040, #7288).
# ABOUTME: Spot values are the public 42040h2019 and 42040h2023 stdmet records.
"""Observed wind in :func:`generate_operational_case_specs`.

The wind extract ``data/regional_metocean/ndbc_42040_2019_2023_wind_hourly.csv.gz``
keeps, for each UTC hour, the WSPD/WDIR record nearest the hour within 30
minutes. WDIR is a bearing the wind comes from, clockwise from true north, so
the travel heading counterclockwise from east is 270 - WDIR (modulo 360).
"""

from __future__ import annotations

import copy
import datetime
import gzip

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import environmental_load_cases as elc
from digitalmodel.data_systems.regional_metocean import DATA_DIR
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec

from tests.data_systems.test_environmental_load_cases_case_spec import _operational_base

UTC = datetime.timezone.utc
_SHELF = "gom_shelf_edge_ndbc_42040"
_FIRST = datetime.datetime(2019, 1, 1, 1, tzinfo=UTC)
_CURRENT_ONLY = {"collinear": {"current_deg": 0.0}, "spread": {"current_deg": -45.0}}


def _observed(**changes):
    args = dict(region_id=_SHELF, base=_operational_base(), hours_utc=[_FIRST],
                surface_current_m_s=0.5, alignments=_CURRENT_ONLY, observed_wind=True)
    return elc.generate_operational_case_specs(**{**args, **changes})


def test_extract_spot_values_match_the_stdmet_records():
    # 42040h2019 line "2019 01 01 01 00 171  4.6": the 01:00 record itself.
    # 42040h2023 line "2023 03 31 23 00 156  6.6".
    path = DATA_DIR / "ndbc_42040_2019_2023_wind_hourly.csv.gz"
    with gzip.open(path, "rt", encoding="utf-8") as handle:
        lines = handle.read().splitlines()
    assert lines[0] == "time_utc,wspd_ms,wdir_deg"
    assert len(lines) - 1 == 38631
    assert "2019-01-01T01:00:00Z,4.6,171" in lines
    assert "2023-03-31T23:00:00Z,6.6,156" in lines


def test_observed_wind_cases(tmp_path):
    hours = [_FIRST.replace(hour=h) for h in (1, 2, 3)]
    specs = _observed(hours_utc=hours)
    assert len(specs) == 3 * 2
    # (WSPD, WDIR) at 01, 02 and 03 UTC; travel 270 - 171 = 99, 102, 100 deg.
    observed = [(4.6, 171, 99), (5.6, 168, 102), (5.0, 170, 100)]
    for i, path in enumerate(elc.write_case_specs(specs, tmp_path)):
        spec = yaml.safe_load(path.read_text(encoding="utf-8"))
        assert spec == specs[i]
        speed, wdir, heading = observed[i // 2]
        wind = spec["environment"]["wind"]
        assert (wind["speed_m_s"], wind["heading_deg"]) == (speed, heading)
        wave_angle = [117, 118, 117][i // 2]
        assert spec["environment"]["wave"]["heading_deg"] == wave_angle
        assert spec["environment"]["current"]["heading_deg"] == (
            wave_angle if i % 2 == 0 else wave_angle - 45)
        provenance = spec["load_case"]["provenance"]
        assert provenance["wind"] == {
            "citation_id": "ndbc_42040_stdmet_2019_2023_wind",
            "locator": f"42040h2019 WSPD, WDIR at hourly wind extract "
                       f"{hours[i // 2].strftime('%Y-%m-%dT%H:%M:%SZ')}",
            "wdir_from_true_north_deg": wdir,
            "basis": "8-minute mean at 4.1 m anemometer height, not converted",
        }
        assert provenance["combination_basis"].startswith("observed wind")
        assert "observed wind and assumed current" in spec["basis"]["statement"]
    env = to_modular_spec(specs[1]).environment
    assert (env.wind.speed, env.wind.direction) == (4.6, 99)
    assert (env.current.speed, env.current.direction) == (0.5, 72)


@pytest.mark.parametrize("hour, speed, heading", [
    # WDIR 360 -> 270 - 360 = -90, wrapped to 270 deg.
    (datetime.datetime(2019, 1, 10, 21, tzinfo=UTC), 4.7, 270),
    # Last hour of the window.
    (datetime.datetime(2023, 3, 31, 23, tzinfo=UTC), 6.6, 114),
])
def test_observed_wind_edges(hour, speed, heading):
    wind = _observed(hours_utc=[hour])[0]["environment"]["wind"]
    assert (wind["speed_m_s"], wind["heading_deg"]) == (speed, heading)


def test_assumed_wind_path_is_unchanged():
    specs = elc.generate_operational_case_specs(
        _SHELF, _operational_base(), hours_utc=[_FIRST], wind_speed_m_s=8,
        surface_current_m_s=0.5, alignments={"a": {"wind_deg": 30, "current_deg": 0}})
    assert specs[0]["environment"]["wind"]["heading_deg"] == 147
    assert "wind" not in specs[0]["load_case"]["provenance"]
    assert "assumed wind and current" in specs[0]["basis"]["statement"]


@pytest.mark.parametrize("flag", [1, 0, np.bool_(True), "yes", None, float("nan")], ids=repr)
def test_observed_wind_flag_must_be_a_bool(flag):
    with pytest.raises(ValueError, match="observed_wind"):
        _observed(observed_wind=flag)


@pytest.mark.parametrize("speed", [8, 0, float("nan"), True, "8"], ids=repr)
def test_no_caller_wind_speed_with_observed_wind(speed):
    with pytest.raises(ValueError, match="wind_speed_m_s"):
        _observed(wind_speed_m_s=speed)


@pytest.mark.parametrize("alignments", [
    {"a": {"wind_deg": 0, "current_deg": 0}}, {"a": {"wind_deg": 0}}, {"a": {}},
])
def test_observed_wind_alignments_hold_only_current(alignments):
    with pytest.raises(ValueError, match="expected current_deg"):
        _observed(alignments=alignments)


@pytest.mark.parametrize("value", [float("nan"), True, None, 361, "0"], ids=repr)
def test_observed_wind_current_offset_refuses_bad_numbers(value):
    with pytest.raises(ValueError, match="current_deg"):
        _observed(alignments={"a": {"current_deg": value}})


def test_deep_station_wind_not_established():
    with pytest.raises(ValueError, match="hourly wind not established"):
        # 2020-01-01 00 UTC holds a 42001 wave record; the wind is not extracted.
        _observed(region_id="gom_mid_ndbc_42001", base=_operational_base(3195),
                  hours_utc=[datetime.datetime(2020, 1, 1, 0, tzinfo=UTC)])


def test_calm_or_missing_wind_hour_is_refused(monkeypatch):
    # 2019-02-18 07 UTC is a calm (0.0 m/s, no WDIR) with a wave record.
    calm = datetime.datetime(2019, 2, 18, 7, tzinfo=UTC)
    with pytest.raises(ValueError, match="WSPD and WDIR at 2019-02-18 07:00:00.*not established"):
        _observed(hours_utc=[_FIRST, calm])
    monkeypatch.setattr(elc, "_hourly_wind", lambda path: iter(()))
    with pytest.raises(ValueError, match="WSPD and WDIR at 2019-01-01 01:00:00.*not established"):
        _observed()


def test_base_is_not_mutated():
    base = _operational_base()
    before = copy.deepcopy(base)
    _observed(base=base)
    assert base == before
