"""C.5 discretisation table from synthetic snapshots (issue 2153).

Expected values are hand arithmetic: count = length / segment length,
nodes per component = count + 1, line nodes = sum(counts) + 1.
"""

import json

import numpy as np
import pytest

from tests.drilling_riser.test_model_data_appendix import DIGEST, build, component


def c5(*components):
    return build(*components)["tables"]["C.5"]


def test_counts_nodes_and_interface_refinement():
    table = c5(component(), component("lower", 5, 0, segment_length_m=0.25))
    upper, lower = table["rows"]
    # 5 / 0.5 = 10 segments, 11 nodes; 5 / 0.25 = 20 segments, 21 nodes.
    assert (upper["segment_count"], upper["node_count"]) == (10, 11)
    assert (lower["segment_count"], lower["node_count"]) == (20, 21)
    assert table["line_node_count"] == 31  # 10 + 20 + 1 shared-node line
    interface = table["interfaces"][0]
    assert interface["segment_length_ratio_lower_over_upper"] == 0.5
    assert DIGEST in table["caption"]
    json.dumps(table, allow_nan=False)


def test_decimal_quotient_is_exact():
    # 1.1 / 0.1 is 11.000000000000002 in binary floats; the decimal text is 11.
    row = c5(component(length_m=1.1, segment_length_m=0.1))["rows"][0]
    assert row["segment_count"] == 11


def test_numpy_float_inputs_are_accepted():
    row = c5(component(length_m=np.float64(5.0),
                       segment_length_m=np.float64(0.5)))["rows"][0]
    assert row["segment_count"] == 10


@pytest.mark.parametrize("changes", [
    {"segment_length_m": 0.3}, {"segment_length_m": None},
    {"segment_length_m": 0.0}, {"length_m": None},
])
def test_unresolvable_counts_are_not_evaluated(changes):
    table = c5(component(**changes))
    row = table["rows"][0]
    assert row["segment_count"] is None and row["node_count"] is None
    assert row["status"] == "NOT_EVALUATED" and row["reason"]
    assert table["line_node_count"] is None


def test_missing_segment_length_leaves_interface_not_evaluated():
    table = c5(component(), component("lower", 5, 0, segment_length_m=None))
    assert table["interfaces"][0]["status"] == "NOT_EVALUATED"
    assert table["interfaces"][0]["segment_length_ratio_lower_over_upper"] is None


@pytest.mark.parametrize("bad", [float("nan"), True, np.int32(5), np.bool_(True),
                                 "5", 1 + 0j, float("inf"), -1.0])
def test_invalid_lengths_are_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        build(component(segment_length_m=bad))
    with pytest.raises((ValueError, TypeError)):
        build(component(length_m=bad))


# Follow-up to #7062 and #7533: C.5 refuses a pair of positive segment lengths
# when either quotient, lower/upper or upper/lower, leaves the finite positive
# float range, as C.2 (_transition) and the refinement step factor do.
# 1e-300 / 1e300 underflows to 0.0 and 1e300 / 1e-300 overflows to inf.
# 3e-24 / 1e300 = 3e-324 exactly, below the smallest float (about 4.94e-324),
# so float division returns 4.94e-324, 65 % high; 1e300 / 3e-24 = 3.3e323
# overflows to inf, which is what refuses it.
TINY = dict(length_m=1e-300, segment_length_m=1e-300)
HUGE = dict(length_m=1e300, segment_length_m=1e300)
SUB = dict(length_m=3e-24, segment_length_m=3e-24)


@pytest.mark.parametrize("upper, lower", [(TINY, HUGE), (HUGE, TINY), (HUGE, SUB)],
                         ids=["overflow-inf", "underflow-zero",
                              "partial-underflow-subnormal"])
def test_interface_ratio_out_of_float_range_is_refused(upper, lower):
    with pytest.raises(ValueError, match="segment length ratio"):
        c5(component(**upper), component("lower", 5, 0, **lower))


def test_extreme_but_representable_ratio_is_calculated():
    # 1e150 / 1e-150 = 1e300, below float max (about 1.8e308): kept, JSON-valid.
    table = c5(component(length_m=1e-150, segment_length_m=1e-150),
               component("lower", 5, 0, length_m=1e150, segment_length_m=1e150))
    interface = table["interfaces"][0]
    assert interface["segment_length_ratio_lower_over_upper"] == pytest.approx(1e300)
    assert interface["status"] == "CALCULATED"
    json.dumps(table, allow_nan=False)


# Direct calls of _discretisation_table (build_appendix refuses these values
# earlier, in _number). Every length is None, absent or validate.non_negative.
def direct(*pairs):
    from digitalmodel.drilling_riser.model_data_appendix import _discretisation_table
    sections = [{"component_id": f"c{i}", "properties": props}
                for i, props in enumerate(pairs)]
    return _discretisation_table(sections, DIGEST)


GOOD = {"length_m": 5.0, "segment_length_m": 0.5}


@pytest.mark.parametrize("bad", [
    False, True, np.bool_(False), np.bool_(True), float("nan"), float("inf"),
    -0.5, "0.5", 1 + 0j, complex("nan"), np.timedelta64(0, "s"),
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), np.ma.masked])
@pytest.mark.parametrize("field", ["length_m", "segment_length_m"])
def test_direct_call_refuses_bad_lengths(field, bad):
    with pytest.raises((TypeError, ValueError)):
        direct(GOOD, {**GOOD, field: bad})


def test_direct_call_absent_columns_are_not_evaluated():
    table = direct(GOOD, {})
    assert table["rows"][1]["status"] == "NOT_EVALUATED"
    assert table["interfaces"][0]["status"] == "NOT_EVALUATED"
    assert table["line_node_status"] == "NOT_EVALUATED"


def test_direct_call_numpy_integers_hand_checked():
    # 10 / 1 = 10 segments, 11 nodes; 10 / 2 = 5 segments; ratio 2 / 1 = 2.0.
    table = direct({"length_m": np.int64(10), "segment_length_m": np.int64(1)},
                   {"length_m": np.int32(10), "segment_length_m": np.int32(2)})
    assert [r["segment_count"] for r in table["rows"]] == [10, 5]
    assert table["line_node_count"] == 16  # 10 + 5 + 1
    assert table["interfaces"][0]["segment_length_ratio_lower_over_upper"] == 2.0


def test_direct_call_none_and_zero_stay_not_evaluated():
    for gap in (None, 0, 0.0, -0.0):
        table = direct(GOOD, {**GOOD, "segment_length_m": gap})
        assert table["interfaces"][0]["status"] == "NOT_EVALUATED"
