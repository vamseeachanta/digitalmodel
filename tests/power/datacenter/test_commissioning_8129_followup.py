"""Follow-up to #8129 (after-merge read): gap text keeps both values apart,
and a caller's limit is not attributed to a project specification."""

import math

import numpy as np
import pytest

from digitalmodel.power.datacenter.commissioning import energization_readiness_check

_RECORDS = ["visual_and_mechanical_inspection", "insulation_resistance",
            "contact_resistance", "protective_device_test", "ground_resistance"]


def _ready(**kw):
    args = dict(
        equipment_type="switchgear",
        test_records_present=list(_RECORDS),
        grounding_resistance_ohm=3.0,
        protection_settings_set=True,
        as_builts=True,
        safe_work_condition_confirmed=True,
    )
    args.update(kw)
    return energization_readiness_check(**args)


def _numbers(text):
    # The two ohm values as written in the gap text, read back as floats.
    return [float(w) for w in text.replace("(", " ").split() if _is_number(w)]


def _is_number(word):
    try:
        float(word)
    except ValueError:
        return False
    return True


# --- point 1: the gap must carry enough digits to recover both values -------


def test_exceedance_gap_reads_back_both_values_exactly():
    # 1.0 - 0.9999999 = 1e-7 ohm; relative 1e-7 / 1.0 = 1e-7 > 1e-9 tolerance.
    r = _ready(grounding_resistance_ohm=1.0, ground_resistance_limit_ohm=0.9999999)
    assert r["ready"] is False
    (gap,) = r["gaps"]
    assert "measured ground resistance 1 ohm exceeds" in gap["gap"]
    assert "limit of 0.9999999 ohm" in gap["gap"]
    assert _numbers(gap["gap"]) == [1.0, 0.9999999]


def test_missing_reading_gap_names_the_given_limit_exactly():
    r = _ready(grounding_resistance_ohm=None, ground_resistance_limit_ohm=0.9999999)
    (gap,) = r["gaps"]
    assert "the 0.9999999 ohm screen cannot be evaluated" in gap["gap"]
    assert 0.9999999 in _numbers(gap["gap"])


def test_round_values_keep_their_short_text():
    r = _ready(grounding_resistance_ohm=3.0, ground_resistance_limit_ohm=1.0)
    (gap,) = r["gaps"]
    assert "3 ohm exceeds the screening limit of 1 ohm" in gap["gap"]


def test_adjacent_floats_above_tolerance_read_back_distinct():
    # 1e9 against 999_999_998: relative 2e-9 / 1 > 1e-9, so the screen fails;
    # ":g" printed both as 1e+09.
    r = _ready(grounding_resistance_ohm=1e9, ground_resistance_limit_ohm=999_999_998.0)
    (gap,) = r["gaps"]
    assert _numbers(gap["gap"]) == [1e9, 999_999_998.0]


def test_numpy_integer_and_float32_values_read_back_as_accepted():
    r = _ready(grounding_resistance_ohm=np.int64(2),
               ground_resistance_limit_ohm=np.float32(1.1))
    (gap,) = r["gaps"]
    # float32(1.1) is 1.100000023841858 as a float; the text keeps that value.
    assert _numbers(gap["gap"]) == [2.0, float(np.float32(1.1))]
    assert r["ground_resistance_threshold_ohm"] == float(np.float32(1.1))


def test_unscreened_reading_warning_keeps_every_digit():
    r = energization_readiness_check(
        equipment_type=_mechanical_type(),
        test_records_present=[],
        grounding_resistance_ohm=1.0000001,
        protection_settings_set=True,
        as_builts=True,
    )
    assert any("1.0000001 ohm recorded but not screened" in w for w in r["warnings"])


def _mechanical_type():
    from digitalmodel.power.datacenter.commissioning import _EQUIPMENT, _REQUIRED_RECORDS
    return next(t for t in sorted(_EQUIPMENT)
                if "ground_resistance" not in _REQUIRED_RECORDS[t])


# --- point 2: a caller's limit carries a neutral basis ----------------------


@pytest.mark.parametrize("reading", [3.0, None])
def test_caller_limit_is_not_labelled_a_project_specification(reading):
    r = _ready(grounding_resistance_ohm=reading, ground_resistance_limit_ohm=1.0)
    (gap,) = r["gaps"]
    assert r["ground_resistance_limit_basis"] == "caller-supplied limit"
    assert gap["source"] == "caller-supplied limit"
    assert "caller-supplied limit" in r["method_references"]
    assert not any("specification" in ref for ref in r["method_references"])
    assert "specification" not in gap["source"]


def test_missing_record_gap_with_caller_limit_uses_the_neutral_basis():
    records = [x for x in _RECORDS if x != "ground_resistance"]
    r = _ready(test_records_present=records, grounding_resistance_ohm=None,
               ground_resistance_limit_ohm=1.0)
    (gap,) = r["gaps"]
    assert gap["source"] == "caller-supplied limit"


def test_default_basis_is_unchanged():
    r = _ready(grounding_resistance_ohm=6.0)
    assert r["ground_resistance_limit_basis"] == (
        "screening default: assumed pending project confirmation")
    (gap,) = r["gaps"]
    assert "6 ohm exceeds the screening limit of 5 ohm" in gap["gap"]


# --- accepted domain, both numeric inputs -----------------------------------


_BAD = [math.nan, math.inf, -math.inf, None, True, np.bool_(True), "1", "1 ohm",
        1 + 0j, np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
        np.ma.masked_array([1.0], mask=[True])[0]]


@pytest.mark.parametrize("bad", [b for b in _BAD if b is not None])
def test_limit_refuses_values_outside_its_domain(bad):
    with pytest.raises(ValueError, match="ground_resistance_limit_ohm"):
        _ready(ground_resistance_limit_ohm=bad)


@pytest.mark.parametrize("bad", [b for b in _BAD if b is not None])
def test_reading_refuses_values_outside_its_domain(bad):
    with pytest.raises(ValueError, match="grounding_resistance_ohm"):
        _ready(grounding_resistance_ohm=bad)


@pytest.mark.parametrize("bad", [0.0, -1.0, np.int64(0)])
def test_limit_must_be_positive(bad):
    with pytest.raises(ValueError, match="ground_resistance_limit_ohm"):
        _ready(ground_resistance_limit_ohm=bad)
