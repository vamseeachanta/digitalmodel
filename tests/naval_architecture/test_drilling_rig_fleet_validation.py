"""Fleet hull validation with valid, partial and rejected records (#9113).

Synthetic records only; the worldenergydata CSV test in
test_vessel_fleet_adapter.py skips when that file is absent.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.hull_form import (
    classify_rig_hull_geometry,
    summarize_drilling_rig_hull_validation,
    validate_drilling_rig_fleet,
)


def _rig(name, rig_type="drillship", **fields):
    return {"RIG_NAME": name, "RIG_TYPE": rig_type, **fields}


FLEET = [
    # valid, measured
    _rig("DS MEASURED", LOA_M=228, BEAM_M=42, DRAFT_M=12),
    _rig("SEMI MEASURED", "semi_submersible", LOA_M="104", BEAM_M="78", DRAFT_M="21"),
    # partial: draft missing, taken from the depth bracket (8000 ft -> 12 m)
    _rig("DS PARTIAL", LOA_M=228, BEAM_M=42, WATER_DEPTH_RATING_FT=7500),
    # partial: draft and depth missing, generic semi-sub draft 21 m
    _rig("SEMI PARTIAL", "semi_submersible", LOA_M=104, BEAM_M=78, DRAFT_M=""),
    # processed but invalid: semi-sub with ship-shape geometry
    _rig("SEMI SHIPSHAPE", "semi_submersible", LOA_M=200, BEAM_M=40, DRAFT_M=12),
    # rejected: not counted
    _rig("JACKUP", "jackup", LOA_M=70, BEAM_M=70, DRAFT_M=5),
    _rig("", LOA_M=228, BEAM_M=42, DRAFT_M=12),
    _rig("NO BEAM", LOA_M=228, DRAFT_M=12),
    _rig("ESTIMATED", LOA_M=228, BEAM_M=42, DIMENSION_CONFIDENCE=" Estimated "),
    _rig("NEGATIVE", LOA_M=-228, BEAM_M=42),
    _rig("NAN", LOA_M=float("nan"), BEAM_M=42),
    _rig("TEXT", LOA_M="about 228", BEAM_M=42),
]


def test_fleet_batch_keeps_valid_partial_and_drops_rejected():
    results = validate_drilling_rig_fleet(FLEET)
    by_name = {r.rig_name: r for r in results}

    assert list(by_name) == [
        "DS MEASURED",
        "SEMI MEASURED",
        "DS PARTIAL",
        "SEMI PARTIAL",
        "SEMI SHIPSHAPE",
    ]
    assert by_name["DS MEASURED"].dimension_confidence == "measured"
    assert by_name["DS PARTIAL"].draft_m == 12.0
    assert by_name["DS PARTIAL"].dimension_confidence == "estimated"
    assert by_name["SEMI PARTIAL"].draft_m == 21.0
    assert by_name["SEMI PARTIAL"].dimension_confidence == "generic"
    assert by_name["SEMI MEASURED"].aspect_ratio == pytest.approx(104 / 78)
    bad = by_name["SEMI SHIPSHAPE"]
    assert not bad.is_valid
    assert "geometry family ship_shape does not match expected semi_sub" in bad.reason


def test_fleet_summary_counts():
    summary = summarize_drilling_rig_hull_validation(validate_drilling_rig_fleet(FLEET))
    assert summary == {
        "processed": 5,
        "valid": 4,
        "invalid": 1,
        "invalid_rigs": ["SEMI SHIPSHAPE"],
        "by_type": {"drillship": 2, "semi_submersible": 3},
    }


def test_empty_fleet_summary():
    assert summarize_drilling_rig_hull_validation(validate_drilling_rig_fleet([])) == {
        "processed": 0,
        "valid": 0,
        "invalid": 0,
        "invalid_rigs": [],
        "by_type": {},
    }


@pytest.mark.parametrize(
    "loa, beam, draft",
    [
        (np.int32(228), np.int32(42), np.float32(12)),
        (np.int64(228), np.int64(42), np.int64(12)),
        (np.float64(228), np.float64(42), np.float64(12)),
    ],
)
def test_numpy_numbers_are_accepted(loa, beam, draft):
    results = validate_drilling_rig_fleet([_rig("NP", LOA_M=loa, BEAM_M=beam, DRAFT_M=draft)])
    assert len(results) == 1
    assert results[0].dimension_confidence == "measured"
    assert results[0].loa_m == 228.0


@pytest.mark.parametrize(
    "bad",
    [
        float("inf"),
        "inf",
        "-inf",
        np.float64("inf"),
        float("nan"),
        "nan",
        np.float32("nan"),
        True,
        np.bool_(True),
        228 + 0j,
        None,
        np.ma.masked,
        "",
        "1e400",
    ],
)
def test_nonfinite_or_non_numeric_length_rejects_one_record_not_the_batch(bad):
    fleet = [
        _rig("BAD", LOA_M=bad, BEAM_M=42, DRAFT_M=12),
        _rig("GOOD", LOA_M=228, BEAM_M=42, DRAFT_M=12),
    ]
    assert [r.rig_name for r in validate_drilling_rig_fleet(fleet)] == ["GOOD"]


@pytest.mark.parametrize("bad", [float("inf"), "nan", np.bool_(True), 12 + 0j])
def test_bad_draft_falls_back_to_estimate(bad):
    (result,) = validate_drilling_rig_fleet(
        [_rig("D", LOA_M=228, BEAM_M=42, DRAFT_M=bad, WATER_DEPTH_RATING_FT=4000)]
    )
    assert result.draft_m == 10.0
    assert result.dimension_confidence == "estimated"


@pytest.mark.parametrize(
    "loa, beam, family",
    [
        # built from decimal entries: 30.06 * 2.5 and 30.07 * 3
        (75.15, 30.06, "semi_sub"),
        (90.21, 30.07, "ship_shape"),
        (100.0, 40.0, "semi_sub"),
        (120.0, 40.0, "ship_shape"),
        (110.0, 40.0, "ambiguous"),
    ],
)
def test_aspect_ratio_on_limit_counts_as_on_it(loa, beam, family):
    assert classify_rig_hull_geometry(loa, beam) == family


@pytest.mark.parametrize(
    "loa, beam",
    [
        (float("nan"), 40.0),
        (120.0, float("inf")),
        (True, 1.0),
        (np.bool_(True), 1.0),
        (0.0, 40.0),
        (120.0, -1.0),
        (120 + 0j, 40.0),
        (None, 40.0),
        ("120", 40.0),
    ],
)
def test_classify_refuses_bad_inputs(loa, beam):
    with pytest.raises((TypeError, ValueError)):
        classify_rig_hull_geometry(loa, beam)


def test_classify_accepts_numpy_int32():
    assert classify_rig_hull_geometry(np.int32(120), np.int32(40)) == "ship_shape"
