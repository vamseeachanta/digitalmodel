"""Multi-year wind resource basis (issue 5199, resource item).

The default run keeps the published reference output; the named basis
``isd_44008_1984_2008`` reruns the energy calculation on 18 years of buoy
44008 wind from the NOAA Integrated Surface Database.
"""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.wind_energy.workflow import (
    _yearly,
    load_config,
    load_metocean,
    resource_bases,
    run,
)

ROOT = Path(__file__).resolve().parents[2]
STORED = ROOT / "examples" / "wind_energy" / "fixed_bottom_multiyear_results.json"
BASIS = "isd_44008_1984_2008"
YEARS = [1984, 1985, 1986, 1987, 1988, 1989, 1990, 1991, 1992, 1994, 1995, 1998, 1999, 2000, 2002, 2003,
         2004, 2008]


def _script():
    spec = importlib.util.spec_from_file_location("wind_isd", ROOT / "scripts" / "data" / "wind_isd_44008_hourly.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _isd_line(when: str, lat: str, lon: str, wind: str) -> str:
    # control and mandatory sections laid out at the ISD character positions
    head = "0104" + "992790" + "99999" + when
    line = head + "4" + lat + lon + "FM-18+0003DB27 V020" + wind
    assert line[15:27] == when and line[60:70] == wind
    return line + "9999999N9+00801+99999101061"


def test_isd_parser_keeps_quality_flags_and_calms():
    m = _script()
    ok = _isd_line("199001050700", "+40500", "-069467", "2401N01001")
    t, u, d = m.parse_line(ok)
    assert (t.hour, u, d) == (7, 10.0, 240.0)  # speed field 0100 = 10.0 m/s
    calm = _isd_line("199001050800", "+40500", "-069467", "9991C00001")
    assert m.parse_line(calm)[1:] == (0.0, None)
    assert m.parse_line(_isd_line("199001050900", "+40500", "-069467", "2402N01002")) is None  # suspect
    assert m.parse_line(_isd_line("199001051000", "+40500", "-069467", "9999N99999")) is None  # missing
    assert m.parse_line(_isd_line("200201051000", "+48500", "-069400", "2401N01001")) is None  # position


def test_hourly_takes_the_record_nearest_the_hour():
    from datetime import datetime

    m = _script()
    recs = [(datetime(1990, 1, 1, 0, 50), 5.0, 10.0), (datetime(1990, 1, 1, 1, 5), 6.0, 20.0),
            (datetime(1990, 1, 1, 2, 40), 7.0, 30.0)]
    h = m.hourly(recs)
    assert h[datetime(1990, 1, 1, 1)] == (6.0, 20.0)
    assert h[datetime(1990, 1, 1, 3)] == (7.0, 30.0)
    assert datetime(1990, 1, 1, 2) not in h


def test_yearly_spread_uses_each_calendar_year():
    times = np.array(["2000-01-01T00:00:00Z"] * 2 + ["2001-01-01T00:00:00Z"] * 2)
    farm_kw = np.array([100.0, 300.0, 400.0, 400.0])  # 1 MW farm, 1 turbine
    out = _yearly("x", {}, times, np.ones(4), np.zeros(4, bool), farm_kw, 1, 1.0, farm_kw, 1.0, 1000.0,
                  {"opex_usd_per_kw_yr": 0.0, "fcr_real": 0.1})
    assert [y["net_cf"] for y in out["years"]] == [0.2, 0.4]
    assert out["net_cf_spread"]["mean"] == pytest.approx(0.3)
    assert out["net_cf_spread"]["std"] == pytest.approx(np.std([0.2, 0.4], ddof=1), abs=1e-4)
    # LCOE = 0.1 x 1000 USD/kW / (CF x 8.76 MWh/kW)
    assert out["years"][0]["lcoe_fcr_usd_per_mwh"] == pytest.approx(100.0 / (0.2 * 8.76), abs=0.05)


def test_record_file_holds_the_selected_years():
    cfg = load_config()
    assert resource_bases(cfg) == ["reference", BASIS]
    met = load_metocean(cfg["resource_bases"][BASIS]["metocean_file"])
    years = sorted({int(t[:4]) for t in met["time"]})
    assert years == YEARS
    assert met["time"].size == 136706
    assert np.isnan(met["hs"]).all()  # no waves in the ISD record
    assert np.nanmean(met["wspd"]) == pytest.approx(6.583, abs=5e-4)


def test_unknown_basis_is_refused():
    with pytest.raises(ValueError, match="unknown resource basis"):
        run(load_config(), resource_basis="nope")


@pytest.fixture(scope="module")
def pair():
    cfg = load_config()
    return run(cfg), run(cfg, resource_basis=BASIS)


@pytest.mark.slow
def test_default_output_is_unchanged(pair):
    ref, _ = pair
    assert "resource_basis" not in ref
    assert json.dumps(ref, default=float) == json.dumps(run(load_config(), resource_basis="reference"),
                                                       default=float)


@pytest.mark.slow
def test_multiyear_basis_matches_stored_result(pair):
    _, multi = pair
    gold = json.loads(STORED.read_text())
    for path in [("energy", "net_cf"), ("energy", "gross_cf"), ("resource", "mean_speed_hub_ms"),
                 ("lcoe", "fcr_usd_per_mwh"), ("resource_basis", "net_cf_spread", "std"),
                 ("resource_basis", "lcoe_fcr_spread_usd_per_mwh", "std")]:
        a, b = multi, gold
        for k in path:
            a, b = a[k], b[k]
        assert a == pytest.approx(b, rel=1e-6), path


@pytest.mark.slow
def test_multiyear_values(pair):
    ref, multi = pair
    _check_multiyear_values(multi)
    # only the wind of the energy calculation changes
    assert multi["cost"] == ref["cost"]
    assert multi["foundation"] == ref["foundation"]
    assert multi["installation"] == ref["installation"]


def test_stored_multiyear_values():
    _check_multiyear_values(json.loads(STORED.read_text(encoding="utf-8")))


def _check_multiyear_values(multi):
    rb = multi["resource_basis"]
    assert rb["years_used"] == len(YEARS) == 18
    assert [y["year"] for y in rb["years"]] == YEARS
    assert multi["resource"]["mean_speed_hub_ms"] == pytest.approx(9.507, abs=5e-4)
    assert multi["energy"]["net_cf"] == pytest.approx(0.4775, abs=5e-5)
    assert multi["lcoe"]["fcr_usd_per_mwh"] == pytest.approx(104.1, abs=0.05)
    assert rb["net_cf_spread"]["std"] == pytest.approx(0.0395, abs=5e-5)
    assert (rb["net_cf_spread"]["min"], rb["net_cf_spread"]["max"]) == pytest.approx((0.4199, 0.5337), abs=5e-5)
    assert rb["lcoe_fcr_spread_usd_per_mwh"]["std"] == pytest.approx(8.6, abs=0.05)
    assert (rb["lcoe_fcr_spread_usd_per_mwh"]["min"], rb["lcoe_fcr_spread_usd_per_mwh"]["max"]) == pytest.approx(
        (93.2, 118.4), abs=0.05)


def test_record_sensitivity_applies_to_the_selected_record():
    """The 5 m anemometer case changes the multi-year energy record (#8861 round 2).

    Expected hub mean and net capacity factor are those of the multi-year
    checks, which set the 5 m height on the record itself.
    """
    from digitalmodel.wind_energy.workflow import SENSITIVITIES, run_sensitivities

    label = "Anemometer height 5.0 m (NDBC metadata)"
    rows = run_sensitivities(cases={label: SENSITIVITIES[label]}, resource_basis=BASIS)
    base, five = rows
    checks = json.loads((ROOT / "examples" / "wind_energy" / "fixed_bottom_multiyear_checks.json").read_text())
    stored = checks["sensitivities"]["Anemometer height 5.0 m"]
    assert base["hub_mean_ms"] == pytest.approx(9.507, abs=5e-4)
    assert five["hub_mean_ms"] == pytest.approx(stored["hub_mean_ms"], abs=5e-4)
    assert five["net_cf"] == pytest.approx(stored["net_cf"], abs=5e-5)
    assert five["wake_loss_pct"] == pytest.approx(stored["wake_loss_pct"], abs=5e-3)
