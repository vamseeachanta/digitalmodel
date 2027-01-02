"""Scatter bin edges, limits and cells are checked on every path (#9851).

Hand value for the accepted case: Hs upper edges [1, 2] m, Tp upper edges
[6, 8] s, counts [[12, 3], [1, 7]], total 23. Hs <= 1.0 m keeps the first
row: (12 + 3) / 23 = 0.6522.
"""

import warnings

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.orcaflex.weather_window import OperabilityInput, ScatterDiagram

COUNTS = [[12, 3], [1, 7]]
BAD_EDGES = [
    [float("nan"), 2.0],
    [1.0, float("inf")],
    [2.0, 1.0],  # unsorted
    [1.0, 1.0],  # repeated
    [-1.0, 2.0],  # negative
    [1.0, True],
    [1.0, "2.0"],
    [1.0, complex(2, 0)],
    [1.0, None],
    [1.0, np.timedelta64(2, "s")],
    np.ma.masked_array([1.0, 2.0], mask=[False, True]),
]


def _scatter(**kw):
    args = dict(hs_bins=[1.0, 2.0], tp_bins=[6.0, 8.0], occurrences=COUNTS)
    args.update(kw)
    return ScatterDiagram(**args)


@pytest.mark.parametrize("field", ["hs_bins", "tp_bins"])
@pytest.mark.parametrize("edges", BAD_EDGES, ids=repr)
def test_bad_edges_refused_at_construction(field, edges):
    with pytest.raises(ValidationError):
        _scatter(**{field: edges})


@pytest.mark.parametrize("field", ["hs_bins", "tp_bins"])
@pytest.mark.parametrize("edges", BAD_EDGES, ids=repr)
def test_bad_edges_assigned_later_refused(field, edges):
    sd = _scatter()
    setattr(sd, field, edges)
    with pytest.raises(ValueError):
        sd.total_probability_below(1.0)


def test_edges_equal_after_decimal_steps_count_as_repeated():
    # 0.1 * 3 = 0.30000000000000004, one rounding step above 0.3, so the
    # pair is increasing by one ulp and counts as a repeated edge.
    with pytest.raises(ValidationError):
        _scatter(hs_bins=[0.3, 0.1 * 3])


def test_zero_first_edge_and_int32_edges_accepted():
    sd = _scatter(hs_bins=np.array([0, 2], dtype=np.int32), tp_bins=[6, 8])
    assert sd.hs_bins == [0.0, 2.0]
    assert sd.total_probability_below(0.0) == 0.6522


@pytest.mark.parametrize("field", ["hs_limit", "tp_limit"])
@pytest.mark.parametrize(
    "bad", [True, np.bool_(True), "1.5", complex(1.5, 0), float("nan"), 0.0, -1.0]
)
def test_operability_limit_not_coerced(field, bad):
    with pytest.raises(ValidationError):
        OperabilityInput(**{field: bad}, scatter=_scatter())


@pytest.mark.parametrize("bad", [True, "1.5", complex(1.5, 0), float("nan"), None])
def test_scatter_limit_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        _scatter().total_probability_below(bad)


def test_operability_limit_assigned_later_refused():
    op = OperabilityInput(hs_limit=1.0, scatter=_scatter())
    op.hs_limit = True
    with pytest.raises((TypeError, ValueError)):
        op.calculate_operability()
    op.hs_limit = -1.0
    with pytest.raises(ValueError):
        op.calculate_operability()


def test_operability_limit_on_edge_and_int32():
    op = OperabilityInput(hs_limit=np.int32(1), tp_limit=np.float32(8), scatter=_scatter())
    assert op.calculate_operability()["operability_pct"] == 65.2


def test_complex_cell_assigned_later_refused_without_warning():
    sd = _scatter()
    sd.occurrences = [[np.complex128(1 + 1j), 3.0], [1.0, 7.0]]
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(ValueError):
            sd.total_probability_below(1.0)


@pytest.mark.parametrize(
    "cell", [np.timedelta64(1, "s"), None, "3", np.ma.masked, complex(3, 0)], ids=repr
)
def test_odd_cells_refused(cell):
    with pytest.raises(ValidationError):
        _scatter(occurrences=[[12.0, cell], [1.0, 7.0]])


def test_set_rows_assigned_later_raise_value_error():
    sd = _scatter()
    sd.occurrences = [{12.0, 3.0}, {1.0, 7.0}]
    with pytest.raises(ValueError):
        sd.total_probability_below(1.0)
