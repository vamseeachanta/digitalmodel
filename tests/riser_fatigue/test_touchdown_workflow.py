"""Synthetic station histograms through the touchdown workflow."""

from hashlib import sha256
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.engine import engine

NAME = "riser_touchdown_fatigue"


@pytest.fixture
def settings():
    wave = dict(histogram_period_years=1, histogram_basis=dict(
        period_years=1, evidence="Synthetic annual counts"), cycles=[10000])
    points = [("tdp", 2100, "touchdown_zone", 60), ("top", 0, "hang_off", 40),
              ("sag", 1300, "sag_bend", 50), ("hog", 1700, "hog_bend", 45),
              ("far", 2200, "touchdown_zone", 55)]
    stations = [dict(id=key, arc_position_m=arc, location=location, outer_diameter_mm=300,
                     wall_thickness_mm=25, scf=1, scf_source=f"{key} <hot spot>",
                     wave=dict(wave, stress_ranges_mpa=[stress]))
                for key, arc, location, stress in points]
    return dict(riser_type="slwr", design_life_years=25, dff=10, stations=stations,
                sn_curve=dict(curve="F1", environment="seawater_cp", basis="Synthetic weld"))


@pytest.mark.parametrize("html", [True, False])
def test_station_outputs(tmp_path, html, settings):
    if html:
        settings["report"] = {"html": True}
    else:
        settings.update(riser_type="scr", stations=settings["stations"][:2])
    path = tmp_path / "case.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}))
    result = engine(inputfile=str(path))[NAME]
    assert (result["governing_station"], result["screening_status"]) == ("tdp", "fail")
    rows = pd.read_csv(result["profile_csv"])
    assert list(rows.station_id) == (["top", "sag", "hog", "tdp", "far"] if html else ["top", "tdp"])
    critical = pd.read_csv(result["summary_csv"]).iloc[-1]
    assert (critical["governs"], critical["scf_source"]) == ("overall", "tdp <hot spot>")
    assert "DNV-RP-C203" in critical["standard"] and critical["sn_class"] == "F1"
    # Assume the existing F1 high-stress intercept for this regression.
    annual = 10000 * 60**3 / 10**11.299
    assert float(critical["design_life_damage"]) == pytest.approx(25 * annual)
    assert float(critical["fatigue_life_years"]) == pytest.approx(1 / annual)
    assert len(pd.read_csv(result["results_csv"])) == len(rows)
    if html:
        page = Path(result["report_html"]).read_text(encoding="utf-8")
        assert "tdp &lt;hot spot&gt;" in page and "FAIL" in page
        assert sha256(path.read_bytes()).hexdigest() in page
        assert "<script" not in page and "cdn." not in page
    else:
        assert "report_html" not in result and not list(tmp_path.rglob("*.html"))


def test_bad_counts_refused_then_knee_at_usage_limit(tmp_path, settings):
    top = settings["stations"][1]
    settings["stations"] = [top]
    top["arc_position_m"] = np.int32(0)
    top["wave"]["stress_ranges_mpa"] = [10 ** ((11.299 - 6) / 3)]
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=str(tmp_path), file_name="knee")}
    for bad in (True, np.bool_(False), np.nan, None, np.ma.masked, 1j, "1",
                np.timedelta64(1, "D"), np.datetime64("2026-01-01")):
        top["wave"]["cycles"] = [bad]
        with pytest.raises(ValueError, match="cycles"):
            engine(cfg=cfg, config_flag=False)
    assert not list(tmp_path.rglob("*.csv"))
    settings["dff"] = top["scf"] = np.cumsum([0.1] * 10)[-1]
    top["wave"]["cycles"] = [np.int32(40000)]
    assert engine(cfg=cfg, config_flag=False)[NAME]["screening_status"] == "pass"
