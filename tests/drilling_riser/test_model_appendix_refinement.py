"""C.5 target-segment and refinement screens from synthetic snapshots (issue 2153).

Targets and the adjacent segment-length limit are caller-stated screening
inputs, not code criteria. Fixture numbers are chosen mathematical inputs.
"""

import datetime
import json

import numpy as np
import pytest

from tests.drilling_riser.test_model_data_appendix import (
    DIGEST, MODEL_BYTES, component)
from digitalmodel.drilling_riser.model_appendix_refinement import refinement_screen
from digitalmodel.drilling_riser.model_data_appendix import build_appendix


def refused(rules, *components):
    """Refusal must come from the rule checks, not an unknown keyword."""
    with pytest.raises((TypeError, ValueError)) as info:
        refine(*(components or (component(),)), rules=rules)
    assert "unexpected keyword" not in str(info.value)


def refine(*components, rules):
    result = build_appendix(
        MODEL_BYTES, components, water_density_kg_m3=8.0,
        water_density_source="synthetic density input",
        discretisation_rules=rules)
    return result


RULES = {"target_segment_length_m": {"upper": 0.5, "lower": 0.2},
         "max_adjacent_segment_ratio": 2.0, "source": "synthetic rule"}


def two(lower_segment=0.25):
    return (component(length_m=5.0, segment_length_m=0.5),
            component("lower", 5, 0, length_m=5.0,
                      segment_length_m=lower_segment))


def test_target_and_ratio_screens_are_hand_checked():
    result = refine(*two(), rules=RULES)
    table = result["tables"]["C.5"]["refinement"]
    upper, lower = table["rows"]
    # upper: 0.5 <= 0.5 meets (on the edge); lower: 0.25 > 0.2 fails.
    assert (upper["meets_target"], lower["meets_target"]) == (True, False)
    assert upper["status"] == lower["status"] == "EVALUATED"
    step = table["interfaces"][0]
    # 0.25 / 0.5 = 0.5; symmetric factor max(0.5, 2) = 2.0, on the 2.0 limit.
    assert step["step_factor"] == 2.0 and step["flag"] is False
    assert DIGEST in table["caption"] and table["source"] == "synthetic rule"
    assert table["screening_is_code_criterion"] is False
    assert not any("Target-segment" in item for item in result["not_evaluated"])
    json.dumps(result, allow_nan=False)


def test_flag_fires_only_above_the_limit():
    step = refine(*two(0.2), rules=RULES)["tables"]["C.5"]["refinement"][
        "interfaces"][0]
    assert step["step_factor"] == 2.5 and step["flag"] is True


def test_decimal_built_edges_count_as_on_the_edge():
    # 0.1 * 3 = 0.30000000000000004 as a target; 0.3 / 0.1 = 2.9999999999999996.
    rules = {"target_segment_length_m": {"upper": 0.1 * 3},
             "max_adjacent_segment_ratio": 3.0, "source": "synthetic rule"}
    table = refine(component(length_m=0.3, segment_length_m=0.3),
                   component("lower", 5, 0, length_m=0.3, segment_length_m=0.1),
                   rules=rules)["tables"]["C.5"]["refinement"]
    assert table["rows"][0]["meets_target"] is True
    assert table["interfaces"][0]["flag"] is False
    # 0.1 * 3 as a supplied segment against a 0.3 target also meets it.
    rules = {"target_segment_length_m": {"upper": 0.3}, "source": "s"}
    row = refine(component(length_m=0.1 * 3, segment_length_m=0.1 * 3),
                 rules=rules)["tables"]["C.5"]["refinement"]["rows"][0]
    assert row["meets_target"] is True


def test_absent_target_limit_or_segment_is_not_evaluated():
    rules = {"target_segment_length_m": {"lower": 0.5}, "source": "s"}
    table = refine(component(segment_length_m=None), component("lower", 5, 0),
                   rules=rules)["tables"]["C.5"]["refinement"]
    upper, lower = table["rows"]
    assert upper["meets_target"] is None and upper["status"] == "NOT_EVALUATED"
    assert lower["meets_target"] is True
    step = table["interfaces"][0]
    assert step["step_factor"] is None and step["flag"] is None
    assert step["status"] == "NOT_EVALUATED"


def test_numpy_integer_inputs_are_accepted():
    rules = {"target_segment_length_m": {"upper": np.int32(1)},
             "max_adjacent_segment_ratio": np.int32(2), "source": "s"}
    table = refine(*two(), rules=rules)["tables"]["C.5"]["refinement"]
    assert table["rows"][0]["target_segment_length_m"] == 1.0
    assert table["interfaces"][0]["limit"] == 2.0
    json.dumps(table, allow_nan=False)


BAD = [True, np.bool_(True), np.ma.masked, float("nan"), float("inf"), None,
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), 1j, "0.5", 0.0, -1.0]


@pytest.mark.parametrize("value", BAD)
def test_bad_target_is_refused(value):
    refused({"target_segment_length_m": {"upper": value}, "source": "s"})


@pytest.mark.parametrize("value", [*BAD, 1.0, 0.5])
def test_bad_ratio_limit_is_refused(value):
    refused({"max_adjacent_segment_ratio": value, "source": "s"})


@pytest.mark.parametrize("rules", [
    {"target_segment_length_m": {"other": 0.5}, "source": "s"},
    {"target_segment_length_m": [0.5], "source": "s"},
    {"max_adjacent_segment_ratio": 2.0},
    {"max_adjacent_segment_ratio": 2.0, "source": " "},
    {"max_adjacent_segment_ratio": 2.0, "source": "s", "extra": 1},
    [("source", "s")],
])
def test_malformed_rules_are_refused(rules):
    refused(rules)


def test_rules_omitted_leave_c5_unchanged():
    result = refine(component(), rules=None)
    assert "refinement" not in result["tables"]["C.5"]
    assert any("Target-segment" in item for item in result["not_evaluated"])


# Follow-up to #7062: max(b/a, a/b) overflows to inf at 1e300 vs 1e-300.

LIMIT_ONLY = {"max_adjacent_segment_ratio": 2.0, "source": "synthetic rule"}


def rows(*segments):
    return [{"component_id": f"c{i}", "segment_length_m": s}
            for i, s in enumerate(segments)]


@pytest.mark.parametrize("segments", [(1e-300, 1e300), (1e300, 1e-300)])
def test_step_factor_out_of_float_range_is_refused(segments):
    with pytest.raises(ValueError, match="step factor"):
        refinement_screen(rows(*segments), LIMIT_ONLY, DIGEST)


def test_step_factor_direct_call_hand_checked():
    # 0.25 / 0.5 = 0.5 and 0.5 / 0.25 = 2; factor 2.0 on the limit, not flagged.
    table = refinement_screen(rows(0.5, 0.25), LIMIT_ONLY, DIGEST)
    assert table["interfaces"][0]["step_factor"] == 2.0
    assert table["interfaces"][0]["flag"] is False
    # Missing or zero segment lengths stay NOT_EVALUATED.
    for gap in (None, 0.0):
        step = refinement_screen(rows(0.5, gap), LIMIT_ONLY, DIGEST)["interfaces"][0]
        assert step["step_factor"] is None and step["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), float("nan"), float("inf"), -0.5, "0.5", 1 + 0j,
    np.timedelta64(1, "s"), datetime.timedelta(seconds=1),
    datetime.datetime(2026, 1, 1), np.ma.masked])
def test_direct_call_refuses_bad_segment_lengths(bad):
    with pytest.raises((TypeError, ValueError)):
        refinement_screen(rows(0.5, bad), LIMIT_ONLY, DIGEST)


def test_direct_call_absent_segment_column_is_not_evaluated():
    table = refinement_screen([{"component_id": "c0"}, {"component_id": "c1"}],
                              LIMIT_ONLY, DIGEST)
    assert table["interfaces"][0]["status"] == "NOT_EVALUATED"
    assert [r["segment_length_m"] for r in table["rows"]] == [None, None]


def test_direct_call_accepts_numpy_integer_lengths():
    # 2 / 1 = 2; factor max(2, 0.5) = 2.0, on the limit.
    step = refinement_screen(rows(np.int64(1), np.int64(2)), LIMIT_ONLY,
                             DIGEST)["interfaces"][0]
    assert step["step_factor"] == 2.0 and step["flag"] is False


# Follow-up to #7467: a zero segment length is missing in C.5, not a pass.

ZERO_RULES = {"target_segment_length_m": {"upper": 0.5, "lower": 0.5},
              "max_adjacent_segment_ratio": 2.0, "source": "s"}


def test_zero_segment_row_is_not_evaluated_like_its_c5_row():
    result = refine(component(length_m=5.0, segment_length_m=0.0),
                    component("lower", 5, 0, length_m=5.0, segment_length_m=0.5),
                    rules=ZERO_RULES)
    c5 = result["tables"]["C.5"]
    zero, lower = c5["refinement"]["rows"]
    assert zero["meets_target"] is None and zero["status"] == "NOT_EVALUATED"
    assert c5["rows"][0]["status"] == "NOT_EVALUATED"
    # lower: 0.5 <= 0.5, on the limit, meets.
    assert lower["meets_target"] is True and lower["status"] == "EVALUATED"
    assert c5["refinement"]["interfaces"][0]["status"] == "NOT_EVALUATED"
    json.dumps(result, allow_nan=False)


@pytest.mark.parametrize("zero", [0.0, -0.0, 0, np.float64(0.0), np.int64(0)])
def test_direct_call_zero_middle_segment_is_not_evaluated(zero):
    rules = {"target_segment_length_m": {"c0": 0.5, "c1": 0.5, "c2": 0.5},
             "max_adjacent_segment_ratio": 2.0, "source": "s"}
    table = refinement_screen(rows(0.25, zero, 0.5), rules, DIGEST)
    first, middle, last = table["rows"]
    assert middle["meets_target"] is None and middle["status"] == "NOT_EVALUATED"
    # first 0.25 <= 0.5 meets; last 0.5 <= 0.5 meets on the limit.
    assert first["meets_target"] is True and last["meets_target"] is True
    assert [i["status"] for i in table["interfaces"]] == ["NOT_EVALUATED"] * 2
    json.dumps(table, allow_nan=False)


def test_direct_call_tiny_positive_segment_still_meets():
    # 1e-300 > 0 and 1e-300 <= 0.5: a real length, evaluated.
    rules = {"target_segment_length_m": {"c0": 0.5}, "source": "s"}
    row = refinement_screen(rows(1e-300), rules, DIGEST)["rows"][0]
    assert row["meets_target"] is True and row["status"] == "EVALUATED"
