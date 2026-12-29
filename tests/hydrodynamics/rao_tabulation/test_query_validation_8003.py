# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fix F1 of the rao_tabulation module report (#8003).

Booleans are not periods, frequencies or headings. Before the fix a query
``heading_deg: True`` was read as 1 deg and ``frequency_rad_s: True`` as
1 rad/s, and a heading axis ``[False, True]`` as 0 and 1 deg, all without
an error.
"""
import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.interpolator import CoefficientsInterpolator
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


def _end_heading_row(heading, heave, phase=0, *, headings=None):
    if headings is None:
        headings = [0, 90, 180, 270, heading]
    amplitudes = [[0, 0, 2, 0, 0, 0] for _ in headings]
    amplitudes[0][2], amplitudes[-1][2] = 1, heave
    phases = [[0] * 6 for _ in amplitudes]
    phases[-1][2] = phase
    data = dict(DATABASE, headings_deg=headings,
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


@pytest.mark.parametrize("headings", [
    [152.3, 242.3, 332.3, 422.3, 512.3],
    [math.degrees(k * math.pi / 3) for k in range(-2, 5)],
    [0, 90, 180, 270, 360 + 5e-13],
])
def test_rounded_revolution_requires_consistent_endpoints(headings):
    # One turn returns to the first direction, even after floating-point conversion.
    for heave, phase in [(1.5, 0), (1, 90)]:
        with pytest.raises(ValueError, match="conflicting RAOs"):
            _end_heading_row(headings[-1], heave, phase, headings=headings)
    row = _end_heading_row(headings[-1], 1, 360, headings=headings)
    assert row["heave"] == pytest.approx(1)


@pytest.mark.parametrize("field", ["directions", "frequencies", "amplitudes", "phases", "targets"])
def test_interpolator_refuses_invalid_samples_before_conversion(field):
    interp = CoefficientsInterpolator()
    rao = workflow._rao_data(DATABASE)
    interp.load_raos(rao)
    targets = field == "targets"
    source = np.array([0, 90], dtype=np.int32) if targets else getattr(rao, field)
    for bad in (
        True, np.bool_(False), np.nan, None, np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"), 1j, "bad", np.ma.masked,
    ):
        values = source.astype(object)
        if bad is np.ma.masked:
            values = np.ma.array(values, mask=False)
            values.mask.flat[0] = True
        else:
            values.flat[0] = bad
        with pytest.raises(ValueError, match="target directions" if targets else field):
            if targets:
                interp._heading_grid(values)
            else:
                data = workflow._rao_data(DATABASE)
                setattr(data, field, values)
                interp.load_raos(data)


def test_interpolator_refuses_fully_missing_heave_column():
    rao = workflow._rao_data(DATABASE)
    rao.amplitudes[:, :, 2] = np.nan
    with pytest.raises(ValueError, match="amplitudes"):
        CoefficientsInterpolator().load_raos(rao)


def test_bilinear_heave_across_heading_wrap():
    # The closing cell runs from 359.999 to 360 degrees. Its centre gives
    # equal weight to all four heave values and to the two phase vectors.
    rao = workflow._rao_data(dict(DATABASE, headings_deg=[0, 359.999]))
    rao.phases[:, :, 2] = [30, 90]
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    result = interp.interpolate_all_dofs(np.array([0.75]), np.array([359.9995]))
    assert result.amplitudes[0, 0, 2] == pytest.approx(2.5, abs=1e-9)
    assert result.phases[0, 0, 2] == pytest.approx(60.0, abs=1e-8)
