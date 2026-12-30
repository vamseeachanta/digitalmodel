# ABOUTME: Tests for the parametric stiffened-panel buckling sweep (DNV-RP-C201).
# ABOUTME: Validates case count, utilisation/status consistency, governing modes, index round-trip.
"""Tests for digitalmodel.structural.panel_buckling_parametric."""

from __future__ import annotations

import pytest

from digitalmodel.structural.panel_buckling_parametric import (
    DEFAULT_PANEL_SWEEP,
    PanelSweepConfig,
    VALID_MODES,
    run_sweep,
    utility_curves,
    write_outputs,
    _index_key,
)


# A small, fast sub-sweep so the suite stays quick.
SMALL = PanelSweepConfig(
    plate_thicknesses=[10.0, 14.0, 20.0],
    stiffener_spacings=[600.0, 800.0],
    profiles=[
        {"name": "T250x90", "web_height": 250.0, "web_thickness": 10.0,
         "flange_width": 90.0, "flange_thickness": 12.0},
        {"name": "T600x200", "web_height": 600.0, "web_thickness": 10.0,
         "flange_width": 200.0, "flange_thickness": 20.0},
    ],
    load_cases=[(120.0, 0.0), (150.0, 40.0)],
    grades=["Grade A", "AH36"],
)


@pytest.fixture(scope="module")
def small_rows():
    return run_sweep(SMALL)


def test_case_count_equals_product(small_rows):
    assert len(small_rows) == SMALL.n_cases()
    assert len(small_rows) == 2 * 3 * 2 * 2 * 2  # grades*t*spacing*profile*load


def test_n_cases_helper_matches_default():
    rows = run_sweep(DEFAULT_PANEL_SWEEP)
    assert len(rows) == DEFAULT_PANEL_SWEEP.n_cases()
    assert DEFAULT_PANEL_SWEEP.n_cases() == 3 * 7 * 3 * 3 * 4  # == 756


def test_utilization_positive(small_rows):
    assert all(r["utilization"] > 0 for r in small_rows)


def test_status_util_consistency(small_rows):
    for r in small_rows:
        if r["utilization"] <= 1.0:
            assert r["status"] == "PASS"
        else:
            assert r["status"] == "FAIL"


def test_governing_mode_always_valid(small_rows):
    for r in small_rows:
        assert r["governing_mode"] in VALID_MODES


def test_governing_util_is_max_component(small_rows):
    # Total utilisation equals the largest of the three component utilisations.
    for r in small_rows:
        comp_max = max(r["plate_util"], r["column_util"], r["torsional_util"])
        assert r["utilization"] == pytest.approx(comp_max, rel=1e-3, abs=1e-3)


def test_thicker_plate_lowers_plate_mode_util():
    # Hold everything fixed but plate thickness; plate-field utilisation must drop.
    cfg = PanelSweepConfig(
        plate_thicknesses=[8.0, 12.0, 20.0],
        stiffener_spacings=[800.0],
        profiles=[{"name": "T250x90", "web_height": 250.0, "web_thickness": 10.0,
                   "flange_width": 90.0, "flange_thickness": 12.0}],
        load_cases=[(150.0, 0.0)],
        grades=["AH36"],
    )
    rows = sorted(run_sweep(cfg), key=lambda r: r["thickness_mm"])
    plate_utils = [r["plate_util"] for r in rows]
    assert plate_utils[0] > plate_utils[-1]
    assert all(a >= b for a, b in zip(plate_utils, plate_utils[1:]))


def test_index_round_trip(tmp_path):
    rows = run_sweep(SMALL)
    curves = utility_curves(SMALL)
    paths = write_outputs(rows, curves, tmp_path, gamma_m=SMALL.gamma_m)

    import json
    payload = json.loads(paths["results_json"].read_text())
    assert set(payload) >= {"meta", "lookup", "index", "index_mode", "curves"}
    assert payload["meta"]["n_cases"] == len(rows)
    assert payload["meta"]["validated"] is True

    for r in rows:
        key = _index_key(r)
        assert payload["index"][key] == r["utilization"]
        assert payload["index_mode"][key] == r["governing_mode"]


def test_write_outputs_creates_files(tmp_path):
    rows = run_sweep(SMALL)
    curves = utility_curves(SMALL)
    paths = write_outputs(rows, curves, tmp_path)
    assert paths["cases_csv"].exists()
    assert paths["results_json"].exists()
    assert paths["cases_csv"].stat().st_size > 0


def test_curves_mode_split_sums_to_n_cases():
    curves = utility_curves(SMALL)
    split = curves["mode_split"]
    assert set(split) <= set(VALID_MODES)
    assert sum(split.values()) == SMALL.n_cases()


def test_curves_series_lengths_match_thicknesses():
    curves = utility_curves(SMALL)
    n = len(SMALL.plate_thicknesses)
    for grade, s in curves["grades"].items():
        assert len(s["thickness_mm"]) == n
        assert len(s["utilization"]) == n
        assert len(s["governing_mode"]) == n
        assert all(m in VALID_MODES for m in s["governing_mode"])


def _grade_a(loads, **changes):
    from dataclasses import replace

    case = PanelSweepConfig([8.0], [600.0], DEFAULT_PANEL_SWEEP.profiles[:1], loads, ["Grade A"])
    return replace(case, **changes)


def test_lookup_keeps_loads_on_opposite_sides_of_column_limit(tmp_path):
    import json

    loads = [(107.364, 0), (107.361, 0)]
    cfg = _grade_a(loads)
    rows = run_sweep(cfg)
    curves = utility_curves(cfg, 600, "T250x90", loads[0])
    path = write_outputs(rows, curves, tmp_path)["results_json"]
    index = json.loads(path.read_text())["index"]
    # Pure axial loading, column capacity 107.36232052 MPa.
    assert len(index) == 2
    for row, (stress, _) in zip(rows, loads):
        assert row["sigma_x"] == stress
        assert index[_index_key(row)] == pytest.approx(stress / 107.36232052, abs=5e-6)


def test_curve_and_component_do_not_round_a_failure_to_unity():
    cfg = _grade_a([(107.364, 0)])
    row = run_sweep(cfg)[0]
    assert row["status"] == "FAIL"
    assert row["column_util"] == row["utilization"] == 1.00002
    series = utility_curves(cfg, 600, "T250x90", (107.364, 0))["grades"]["Grade A"]
    assert series["column_util"] == series["utilization"] == [1.00002]


@pytest.mark.parametrize("changes", [{"grades": []}, {"profiles": []}, {"load_cases": []},
                                    {"grades": ["unknown"]}, {"plate_thicknesses": []}])
def test_incomplete_sweep_has_no_validated_results(changes):
    with pytest.raises(ValueError):
        run_sweep(_grade_a([(40, 0)], **changes))


def test_published_panel_matches_compression_and_shear_interaction():
    import csv
    import json
    from math import pi, sqrt
    from pathlib import Path

    output = Path(__file__).resolve().parents[2] / "examples/demos/structural/output"
    data = json.loads((output / "panel_results.json").read_text())
    key = "Grade A|12.0|800.0|T600x200|120.0|40.0"
    # Hand check of the plate screen. Elastic stresses are k times C, MPa.
    c = pi**2 * 206000 / (12 * (1 - 0.3**2)) * (12 / 800)**2
    fy, ty = 235, 235 / sqrt(3)
    sx = fy * (1 - fy / (4 * 4 * c))
    shear = ty * (1 - ty / (4 * (5.34 + 4 / 9) * c))
    util = 120 * 1.15 / sx + (40 * 1.15 / shear)**2
    assert data["index"][key] == pytest.approx(util, abs=5e-5)
    with (output / "panel_cases.csv").open() as stream:
        for source in (data["lookup"], csv.DictReader(stream)):
            row = next(r for r in source if _index_key(r) == key)
            assert float(row["utilization"]) == pytest.approx(util, abs=5e-5)
            assert row["status"] == "FAIL"


def test_table_dimensions_preserve_column_capacity():
    import numpy as np

    cfg = _grade_a([(150, 0)], plate_thicknesses=[np.int16(40)],
                   stiffener_spacings=[np.int16(900)])
    # DNV-RP-C201 (October 2010) §7.7.1 is assumed. The licensed text
    # was not verified. This checks the solver's full-width calculation.
    # 900 * 40 = 36000 mm² exceeds int16. Area = 36000 + 2500 + 1080 mm².
    # 150 * 39580 N / (39580 * 140.30850 / 1.15 N) = 1.2294.
    row = run_sweep(cfg)[0]
    assert row["utilization"] == 1.2294
    assert row["status"] == "FAIL"
    curves = utility_curves(cfg, np.int16(900), "T250x90", (150, 0))
    assert curves["grades"]["Grade A"]["utilization"] == [1.2294]


def test_unknown_reference_does_not_select_another_tee():
    cfg = _grade_a([(110, 0)], profiles=DEFAULT_PANEL_SWEEP.profiles[1::-1])
    # T250x90 fails at 110 / 107.36232052. The first tee passes at 0.9677.
    curves = utility_curves(cfg, 600, "T250x90", (110, 0))
    assert curves["grades"]["Grade A"]["utilization"] == [1.0246]
    with pytest.raises(ValueError, match="ref_profile"):
        utility_curves(cfg, 600, "T250x9", (110, 0))
