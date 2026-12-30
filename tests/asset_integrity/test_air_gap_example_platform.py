# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Invented example platform for the air-gap screens (#3443), checked by hand.

Basis (invented, labelled in the data file): deck underside 18.0 m, still
water 2.5 m and crest 12.0 m above it, all on the label "LAT (invented)";
required clearance 1.5 m. Clearance = 18.0 - S - 2.5 - 12.0 = 3.5 - S and
margin = 2.0 - S. Supplied subsidence 0.0, 0.4, 1.0, 1.6, 2.3, 2.9, 3.6, 4.2 m
at 1995, 2000, ..., 2030 gives the first sampled breach at 2015 (S = 2.3,
margin -0.8 m) and a required lift of 2.2 m governed by 2030 (S = 4.2).
Wave in deck at 2030: lowered underside 13.8 m, crest 14.5 m, inundation
0.7 m, area 0.7 x 40 = 28 m2, F = 0.5 x 1025 x 2.5 x 8^2 x 28 = 2 296 000 N
= 2296.0 kN at 13.8 + 0.35 = 14.15 m.
"""

import pytest
import yaml

from digitalmodel.asset_integrity.air_gap_example import (
    EXAMPLE_PATH,
    load_example_platform,
    screen_example_platform,
)


def test_example_is_labelled_invented():
    platform = load_example_platform()
    assert platform["invented"] is True
    assert "invented" in platform["note"].lower()
    assert EXAMPLE_PATH.name == "air_gap_example_platform.yml"


def test_air_gap_history_by_hand():
    out = screen_example_platform()
    clearances = {row.date_label: row.air_gap.clearance_m for row in out["history"].samples}
    expected = {1995: 3.5, 2000: 3.1, 2005: 2.5, 2010: 1.9, 2015: 1.2, 2020: 0.6,
                2025: -0.1, 2030: -0.7}
    assert clearances == pytest.approx(expected, abs=1e-12)
    assert out["history"].first_sampled_breach == 2015


def test_remediation_options_by_hand():
    screen = screen_example_platform()["remediation"]
    assert screen.first_sampled_breach == 2015
    assert screen.required_lift_m == pytest.approx(2.2, abs=1e-12)
    assert screen.governing_label == 2030
    options = {o.name: o for o in screen.options}
    assert options["continue"].air_gap_sufficient is False
    assert options["raise_topside"].air_gap_sufficient is True  # 2.2 m within the 3.0 m capacity
    assert options["decommission"].air_gap_sufficient is None
    assert screen.decision.startswith("not established")


def test_wave_in_deck_at_end_of_life_by_hand():
    load = screen_example_platform()["wave_in_deck"]
    assert load.inundation_m == pytest.approx(0.7, abs=1e-12)
    assert load.area_m2 == pytest.approx(28.0, abs=1e-10)
    assert load.force_kN == pytest.approx(2296.0, abs=1e-6)
    assert load.force_elevation.value_m == pytest.approx(14.15, abs=1e-12)
    assert load.screening_only is True


def test_edited_copy_changes_the_answer(tmp_path):
    text = EXAMPLE_PATH.read_text(encoding="utf-8").replace("capacity_m: 3.0", "capacity_m: 2.0")
    path = tmp_path / "edited.yml"
    path.write_text(text, encoding="utf-8")
    options = {o.name: o for o in screen_example_platform(path)["remediation"].options}
    assert options["raise_topside"].air_gap_sufficient is False  # 2.2 m above 2.0 m


@pytest.mark.parametrize("path", ["", False, 0, []])
def test_invalid_path_cannot_select_example(path):
    # Only the default has the example's 2.2 m lift against 3.0 m capacity.
    with pytest.raises(ValueError, match="path"):
        screen_example_platform(path)


@pytest.mark.parametrize("field, value", [
    ("subsidence_m", None), ("subsidence_m", "unknown"), ("subsidence_m", []),
    ("jacking", None), ("jacking", {}), ("deck_silhouette", None),
    ("deck_silhouette", {}),
])
def test_malformed_screen_inputs_are_refused(tmp_path, field, value):
    platform = load_example_platform()
    platform[field] = value
    path = tmp_path / "incomplete.yml"
    path.write_text(yaml.safe_dump(platform), encoding="utf-8")
    with pytest.raises(ValueError, match=field):
        screen_example_platform(path)


def test_missing_deck_elevation_is_refused(tmp_path):
    platform = load_example_platform()
    del platform["deck_underside_m"]
    path = tmp_path / "missing.yml"
    path.write_text(yaml.safe_dump(platform), encoding="utf-8")
    with pytest.raises(ValueError, match="deck_underside_m"):
        screen_example_platform(path)
