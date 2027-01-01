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


@pytest.mark.parametrize("key, value, cycles, dff", [
    # Corrected stress 48 MPa would give usage 0.938598 PASS against 2.712650 FAIL at SCF 1.
    ("scf", 0.8, 10000, 10),
    # Usage 0.868048 PASS despite a fatigue life of 23.0402 years against 25.
    ("dff", 0.8, 40000, 1),
    ("scf", 0.999999998, 10000, 10),
    ("dff", 0.999999998, 40000, 1),
])
def test_yaml_factor_below_one_refused_before_export(tmp_path, settings, key, value, cycles, dff):
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], dff=dff, report={"html": True})
    tdp["wave"]["cycles"] = [cycles]
    (tdp if key == "scf" else settings)[key] = value
    path = tmp_path / "low.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
    with pytest.raises(ValueError, match=f"{key} must be at least 1, got"):
        engine(inputfile=str(path))
    assert not list(tmp_path.rglob("*.csv"))
    assert not list(tmp_path.rglob("*.html"))


@pytest.mark.parametrize("scf, dff, cycles, expected_dff", [
    (0.999999999, 10, 10000, 10),
    (1, 0.999999999, 40000, 1),
])
def test_yaml_factor_at_tolerance_exports_fail(tmp_path, settings, scf, dff, cycles, expected_dff):
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], dff=dff, report={"html": True})
    tdp["scf"] = scf
    tdp["wave"]["cycles"] = [cycles]
    path = tmp_path / "limit.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
    result = engine(inputfile=str(path))[NAME]
    assert result["screening_status"] == "fail"
    # The assumed F1 high-stress branch applies at 60 MPa and unity SCF.
    annual = cycles * 60**3 / 10**11.299
    for output in ("profile_csv", "summary_csv"):
        row = pd.read_csv(result[output]).iloc[-1]
        assert (row["scf"], row["dff"]) == (1, expected_dff)
        assert row["pass_fail"] == "FAIL"
        assert row["usage_factor"] == pytest.approx(25 * annual * expected_dff)
        assert row["fatigue_life_years"] == pytest.approx(1 / annual)
    assert "FAIL" in Path(result["report_html"]).read_text(encoding="utf-8")


@pytest.mark.parametrize("column", ["stress_ranges_mpa", "cycles"])
def test_missing_histogram_column_refused(tmp_path, settings, column):
    del settings["stations"][0]["wave"][column]
    path = tmp_path / "missing.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
    with pytest.raises(ValueError, match=column):
        engine(inputfile=str(path))
    assert not list(tmp_path.rglob("*.csv"))


@pytest.mark.parametrize("key", ["scf", "dff"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), np.nan, None, np.ma.masked, 1 + 0j, "1",
                                 np.timedelta64(1, "D"), np.datetime64("2026-01-01")])
def test_factor_type_refused(tmp_path, settings, key, bad):
    settings["stations"] = settings["stations"][:1]
    (settings["stations"][0] if key == "scf" else settings)[key] = bad
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=str(tmp_path), file_name="bad")}
    with pytest.raises((TypeError, ValueError), match=key):
        engine(cfg=cfg, config_flag=False)


def test_factor_at_one_within_tolerance(tmp_path, settings):
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], dff=0.999999999)
    tdp.update(scf=np.float32(1))
    tdp["wave"]["cycles"] = [np.int32(10000)]
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=str(tmp_path), file_name="one")}
    result = engine(cfg=cfg, config_flag=False)[NAME]
    assert result["dff"] == 1.0
    critical = pd.read_csv(result["summary_csv"]).iloc[-1]
    # Same station at DFF 1: 25 * 10000 * 60**3 / 10**11.299 = 0.271265.
    assert float(critical["usage_factor"]) == pytest.approx(25 * 10000 * 60**3 / 10**11.299, rel=1e-6)
