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


# Follow-up to #7062: float division of two valid segment lengths can overflow
# to inf (1e300 / 1e-300) or underflow to 0.0 (1e-300 / 1e300). Neither is the
# ratio of two positive lengths, so C.5 refuses both, as C.2 does.
TINY = dict(length_m=1e-300, segment_length_m=1e-300)
HUGE = dict(length_m=1e300, segment_length_m=1e300)


@pytest.mark.parametrize("upper, lower", [(TINY, HUGE), (HUGE, TINY)],
                         ids=["overflow-inf", "underflow-zero"])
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
