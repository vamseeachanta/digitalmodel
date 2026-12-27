# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fix F1 of the rao_tabulation module report (#8003).

Booleans are not periods, frequencies or headings. Before the fix a query
``heading_deg: True`` was read as 1 deg and ``frequency_rad_s: True`` as
1 rad/s, and a heading axis ``[False, True]`` as 0 and 1 deg, all without
an error.
"""
import math

import pytest

from digitalmodel.hydrodynamics.rao_tabulation import workflow

DATABASE = {
    "frequencies_rad_s": [0.5, 1.0],
    "headings_deg": [0.0, 90.0],
    "amplitudes": [[[0, 0, 1.0, 0, 0, 0], [0, 0, 2.0, 0, 0, 0]],
                   [[0, 0, 3.0, 0, 0, 0], [0, 0, 4.0, 0, 0, 0]]],
    "phases_deg": [[[0.0] * 6, [0.0] * 6], [[0.0] * 6, [0.0] * 6]],
}


@pytest.mark.parametrize("query", [
    {"frequency_rad_s": 0.75, "heading_deg": True},
    {"frequency_rad_s": True, "heading_deg": 45.0},
    {"period_s": True, "heading_deg": 45.0},
    {"frequency_rad_s": float("nan"), "heading_deg": 45.0},
    {"period_s": float("nan"), "heading_deg": 45.0},
])
def test_query_refuses_booleans_and_nan(query):
    with pytest.raises(ValueError, match=r"query_points\[0\]"):
        workflow._query_points({"query_points": [query]})


@pytest.mark.parametrize("axis", ["headings_deg", "frequencies_rad_s"])
def test_axis_refuses_booleans(axis):
    database = dict(DATABASE, **{axis: [False, True] if axis == "headings_deg" else [True, 2.0]})
    with pytest.raises(ValueError, match="must be numbers, not booleans"):
        workflow._rao_data({"rao_database": database})


def test_numeric_query_still_interpolates_bilinearly():
    # Bilinear mid-cell value: (1 + 2 + 3 + 4) / 4 = 2.5.
    rao = workflow._rao_data({"rao_database": DATABASE})
    queries = workflow._query_points({"query_points": [{"frequency_rad_s": 0.75, "heading_deg": 45.0}]})
    row = workflow._interpolated_rows(rao, queries, "linear")[0]
    assert row["heave"] == pytest.approx(2.5, rel=1e-12)


def _end_heading_row(heading, heave, phase=0):
    amplitudes = [[0, 0, a, 0, 0, 0] for a in (1, 2, 3, 2, heave)]
    phases = [[0] * 6 for _ in amplitudes]
    phases[-1][2] = phase
    data = dict(DATABASE, headings_deg=[0, 90, 180, 270, heading],
                amplitudes=[amplitudes] * 2, phases_deg=[phases] * 2)
    query = {"frequency": 0.5, "period_s": 4 * math.pi, "heading_deg": heading}
    return workflow._interpolated_rows(workflow._rao_data(data), [query], "linear")[0]


def test_exact_node_near_wrap():
    assert _end_heading_row(359.999, 1.5)["heave"] == pytest.approx(1.5)


@pytest.mark.parametrize("heave,phase", [(1.5, 0), (1, 90)])
def test_conflicting_periodic_endpoints(heave, phase):
    with pytest.raises(ValueError, match="heading"):
        _end_heading_row(360, heave, phase)
    assert _end_heading_row(360, 1, 360)["heave"] == pytest.approx(1)
