"""After-merge read of #7383: offset sign (near/far) and unique case IDs.

Geometry from the converted public OrcaFlex examples A01/A02 held in
docs/domains/orcaflex/examples/modular/. End A global x = host x +
x_on_host * cos(heading) - y_on_host * sin(heading):

- A01 catenary: -35 + 37 = 2; anchor (End B) at x = 57; span 55 m, 50 m at +5 m.
- A01 lazy wave: -35 + 36 cos 270 - 1.732 sin 270 = -33.27; anchor x = 89.5.
- A01 steep wave: -10 + 10 cos 270 - 11.9132 sin 270 = 1.913; anchor x = 67.
- A02 lazy-S: 7 + 0.9659 cos 135 - 0.2588 sin 135 = 6.134; anchor x = -203.5,
  so a positive offset there is a far offset.
"""

from __future__ import annotations

import datetime
import inspect

import numpy as np
import pytest

from digitalmodel.riser_database.flexible_riser_cases import (
    DATABASE_DIR,
    expand_cases,
    load_flexible_rows,
)

WAVE = {"name": "s", "height_m": 6.0, "period_s": 7.0}


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_flexible_rows(DATABASE_DIR)}


def _end_a_x(case):
    end_a = case["geometry"]["end_a"]
    heading = np.radians(end_a["host_heading_deg"])
    x = (end_a["host_position_m"][0] + end_a["position_on_host_m"][0] * np.cos(heading)
         - end_a["position_on_host_m"][1] * np.sin(heading))
    return x


@pytest.mark.parametrize("row_id, end_a_x, anchor_x, plus", [
    ("orcina-a01-free-hanging-catenary", 2.0, 57.0, "near"),
    ("orcina-a01-lazy-wave", -33.268, 89.5, "near"),
    ("orcina-a01-steep-wave", 1.913, 67.0, "near"),
    ("orcina-a02-lazy-s", 6.134, -203.5, "far"),
])
def test_offset_is_labelled_near_or_far_relative_to_the_anchor(rows, row_id, end_a_x,
                                                               anchor_x, plus):
    cases = expand_cases([rows[row_id]], waves=[WAVE], vessel_offsets_m=[-5.0, 0.0, 5.0])
    minus_case, mean_case, plus_case = cases
    assert _end_a_x(mean_case) == pytest.approx(end_a_x, abs=1e-3)
    # +5 m on host x moves End A 5 m along x, toward the anchor when it lies at larger x.
    assert _end_a_x(plus_case) - _end_a_x(mean_case) == pytest.approx(5.0)
    assert abs(anchor_x - _end_a_x(plus_case)) < abs(anchor_x - end_a_x) if plus == "near" else (
        abs(anchor_x - _end_a_x(plus_case)) > abs(anchor_x - end_a_x))
    other = {"near": "far", "far": "near"}[plus]
    assert [c["load_case"]["offset_relative_to_anchor"] for c in cases] == [other, "mean", plus]


def test_catenary_plus_five_is_near_with_a_50_m_span(rows):
    case = expand_cases([rows["orcina-a01-free-hanging-catenary"]], waves=[WAVE],
                        vessel_offsets_m=[5])[0]
    assert case["geometry"]["end_a"]["host_position_m"][0] == -30.0
    assert 57.0 - _end_a_x(case) == pytest.approx(50.0)
    assert case["load_case"]["offset_relative_to_anchor"] == "near"


def test_docstring_states_the_sign_relative_to_the_anchor():
    doc = " ".join(inspect.getdoc(expand_cases).split())
    assert "positive away from the touchdown" not in doc
    assert "toward the anchor (a near offset) when the anchor lies at larger x" in doc


def test_duplicate_wave_names_are_refused(rows):
    row = rows["orcina-a01-free-hanging-catenary"]
    with pytest.raises(ValueError, match="wave names must be unique"):
        expand_cases([row], waves=[{"name": "s", "height_m": 6, "period_s": 7},
                                   {"name": "s", "height_m": 8, "period_s": 9}],
                     vessel_offsets_m=[0])


def test_case_ids_cannot_differ_only_by_case(rows):
    row = rows["orcina-a01-free-hanging-catenary"]
    waves = [WAVE, {"name": "S", "height_m": 8, "period_s": 9}]
    with pytest.raises(ValueError, match="case IDs must be unique"):
        expand_cases([row], waves=waves, vessel_offsets_m=[0])


def test_offsets_with_the_same_id_tag_are_refused(rows):
    row = rows["orcina-a01-free-hanging-catenary"]
    with pytest.raises(ValueError, match="case IDs must be unique"):
        expand_cases([row], waves=[WAVE], vessel_offsets_m=[2.5, 2.5000001])


def test_negative_zero_offset_gets_the_mean_id(rows):
    row = rows["orcina-a01-free-hanging-catenary"]
    case = expand_cases([row], waves=[WAVE], vessel_offsets_m=[-0.0])[0]
    assert case["case_id"] == "orcina-a01-free-hanging-catenary_s_x0"
    assert case["load_case"]["offset_relative_to_anchor"] == "mean"


def test_numpy_numbers_are_accepted(rows):
    row = rows["orcina-a01-free-hanging-catenary"]
    cases = expand_cases([row], waves=[{"name": "s", "height_m": np.int32(6),
                                        "period_s": np.float32(7.0)}],
                         vessel_offsets_m=np.array([-5, 5], dtype=np.int64))
    assert [c["geometry"]["end_a"]["host_position_m"][0] for c in cases] == [-40.0, -30.0]
    assert cases[0]["environment"]["wave_source"].startswith("cited")
    assert type(cases[0]["load_case"]["vessel_offset_m"]) is float


@pytest.mark.parametrize("offsets", [
    [float("nan")], [None], [True], [np.bool_(False)], [np.timedelta64(5, "s")],
    [np.datetime64("2026-01-01")], [datetime.timedelta(seconds=5)],
    [datetime.datetime(2026, 1, 1)], [1 + 0j], ["5"], "5", [float("inf")],
    np.ma.masked_array([1.0, 2.0], mask=[False, True]), [[1.0, 2.0]], [], [0.0, -0.0],
])
def test_bad_offsets_are_refused(rows, offsets):
    with pytest.raises((TypeError, ValueError)):
        expand_cases([rows["orcina-a01-free-hanging-catenary"]], waves=[WAVE],
                     vessel_offsets_m=offsets)


@pytest.mark.parametrize("key, value", [
    ("height_m", float("nan")), ("height_m", None), ("height_m", True),
    ("height_m", np.bool_(True)), ("height_m", np.timedelta64(6, "s")),
    ("height_m", datetime.timedelta(seconds=6)), ("height_m", 6 + 0j), ("height_m", "6"),
    ("height_m", np.ma.masked), ("period_s", 0), ("period_s", -7.0),
    ("period_s", np.datetime64("2026-01-01")), ("period_s", float("inf")),
    ("name", None), ("name", ""), ("name", "../x"), ("name", "a b"), ("name", 5),
    ("name", True),
])
def test_bad_wave_values_are_refused(rows, key, value):
    with pytest.raises((TypeError, ValueError)):
        expand_cases([rows["orcina-a01-free-hanging-catenary"]],
                     waves=[{**WAVE, key: value}], vessel_offsets_m=[0.0])


@pytest.mark.parametrize("key", ["name", "height_m", "period_s"])
def test_missing_wave_key_is_a_value_error(rows, key):
    wave = {k: v for k, v in WAVE.items() if k != key}
    with pytest.raises(ValueError, match="missing"):
        expand_cases([rows["orcina-a01-free-hanging-catenary"]], waves=[wave],
                     vessel_offsets_m=[0.0])


@pytest.mark.parametrize("waves", [[], "s", {"name": "s"}, [None], [["s", 6, 7]]])
def test_bad_wave_lists_are_refused(rows, waves):
    with pytest.raises(ValueError):
        expand_cases([rows["orcina-a01-free-hanging-catenary"]], waves=waves,
                     vessel_offsets_m=[0.0])
