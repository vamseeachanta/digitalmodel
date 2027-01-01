"""Issue #3279 A25: the report refuses invalid component geometry.

Before the fix a supplied ``nominal_id_in=0`` was silently replaced by
OD - 2 * wall, a wall of half the OD or more printed a zero or negative
inside diameter, and NaN, infinite, bool or text sizes were printed as given.
Synthetic inputs only; inches and psi.
"""

import datetime
import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport

_DECISION = {"verdict": "ACCEPT", "rsf": 0.95, "rsf_a": 0.9}


def _report(od=16.0, wt=0.5, t_min=0.3, pressure=1000.0, **kwargs):
    grid = pd.DataFrame(np.full((3, 3), 0.45))
    return FFSReport.generate_html(grid, dict(_DECISION), "X", od, wt, t_min,
                                   "B31.8", pressure, **kwargs)


def _id_cell(page):
    row = page.split("Nominal Inside Diameter</td><td>")[1]
    return row.split("</td>")[0]


def test_level2_report_cites_both_screening_models_as_assumed():
    # ASME FFS-1 (2021) contents, Parts 4 and 5, Level 2.
    page = _report()
    assert "Part 4 §4.4.3 (GML)" in page
    assert "Part 5 §5.4.3 (LML)" in page
    assert "Clause correspondence is assumed" in page
    assert "§5.4.2.2" not in page


def test_zero_inside_diameter_is_refused_not_replaced():
    with pytest.raises(ValueError, match="nominal_id_in"):
        _report(nominal_id_in=0.0)


@pytest.mark.parametrize("bad", [-1.0, math.nan, math.inf, 16.0, 17.0])
def test_nonphysical_inside_diameter_is_refused(bad):
    with pytest.raises(ValueError, match="nominal_id_in"):
        _report(nominal_id_in=bad)


def test_inside_diameter_that_leaves_no_room_for_the_wall_is_refused():
    # 15.5 + 2 * 0.5 = 16.5 > 16.0: the wall cannot fit outside that bore.
    with pytest.raises(ValueError, match="nominal_id_in"):
        _report(nominal_id_in=15.5)


def test_inside_diameter_on_the_wall_edge_is_accepted():
    # OD 0.3, wall 0.1, ID 0.1: ID + 2 * wall is 0.30000000000000004 in
    # floats, which is on the OD edge, so it must count as fitting.
    assert 0.1 + 2 * 0.1 > 0.3
    page = _report(od=0.3, wt=0.1, t_min=0.05, nominal_id_in=0.1)
    assert _id_cell(page) == "0.1000"


def test_wall_on_the_half_od_edge_is_refused_after_float_sums():
    # OD 0.1 + 0.2 = 0.30000000000000004, wall 0.15: 2 * wall is on the OD.
    with pytest.raises(ValueError, match="nominal_wt_in"):
        _report(od=0.1 + 0.2, wt=0.15, t_min=0.05)


def test_wall_of_half_the_outside_diameter_is_refused():
    # Derived ID = 1.0 - 2 * 0.5 = 0, a solid bar, not a pipe.
    with pytest.raises(ValueError, match="nominal_wt_in"):
        _report(od=1.0, wt=0.5, t_min=0.1)


@pytest.mark.parametrize("name, kwargs", [
    ("nominal_od_in", {"od": math.nan}),
    ("nominal_od_in", {"od": 0.0}),
    ("nominal_wt_in", {"wt": -0.5}),
    ("nominal_wt_in", {"wt": math.inf}),
    ("t_min_in", {"t_min": math.nan}),
    ("t_min_in", {"t_min": -0.1}),
    ("design_pressure_psi", {"pressure": math.nan}),
    ("design_pressure_psi", {"pressure": -1.0}),
    ("smys_psi", {"smys_psi": 0.0}),
    ("smys_psi", {"smys_psi": math.nan}),
])
def test_invalid_geometry_and_metadata_are_refused(name, kwargs):
    with pytest.raises(ValueError, match=name):
        _report(**kwargs)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), "12.0", None, 1 + 0j, datetime.timedelta(1),
    datetime.datetime(2026, 1, 1), np.ma.masked,
])
@pytest.mark.parametrize("field", ["od", "wt", "t_min", "pressure", "nominal_id_in",
                                   "smys_psi"])
def test_non_real_values_are_refused_for_every_numeric_input(field, bad):
    if bad is None and field in ("nominal_id_in", "smys_psi"):
        pytest.skip("None means 'not supplied' for the optional inputs")
    names = {"od": "nominal_od_in", "wt": "nominal_wt_in", "t_min": "t_min_in",
             "pressure": "design_pressure_psi"}
    # The message must name the field, so an unrelated format error later
    # in the report (the old masked-value failure) does not count.
    with pytest.raises((TypeError, ValueError), match=names.get(field, field)):
        _report(**{field: bad})


def test_derived_inside_diameter_and_numpy_types_are_accepted():
    page = _report(od=np.int32(16), wt=np.float32(0.5), t_min=np.float64(0.3),
                   pressure=np.int64(1000), smys_psi=np.int32(52000))
    assert _id_cell(page) == "15.0000"
    assert "52,000.0 psi" in page


def test_explicit_inside_diameter_is_shown():
    assert _id_cell(_report(nominal_id_in=14.5)) == "14.5000"
