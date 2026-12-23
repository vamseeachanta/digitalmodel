"""Port headings (180-360 deg) mirror the starboard table with C_Y and C_M negated (#5974).

For a hull symmetric about its centreline, C_X(360 - h) = C_X(h),
C_Y(360 - h) = -C_Y(h) and C_M(360 - h) = -C_M(h). This is a closed-form
symmetry check that does not depend on the table values; the table below is
synthetic and linear in heading so interpolation is exact.
"""

import io
import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    EnvironmentalConditions,
    EnvironmentalForces,
    OCIMFDatabase,
    VesselGeometry,
)

DISP = 100000.0


def _table(headings):
    rows = []
    for disp in (DISP, 2 * DISP):
        for h in headings:
            # Piecewise-linear, positive on the starboard side
            cy = h / 90.0 if h <= 90 else (180.0 - h) / 90.0
            rows.append(
                dict(
                    vessel_type="synthetic",
                    displacement=disp,
                    heading=float(h),
                    CXw=1.0 - h / 90.0,
                    CYw=0.5 * cy,
                    CMw=0.1 * cy,
                    CXc=0.8 - h / 112.5,
                    CYc=0.6 * cy,
                    CMc=0.2 * cy,
                )
            )
    buf = io.StringIO()
    pd.DataFrame(rows).to_csv(buf, index=False)
    buf.seek(0)
    return OCIMFDatabase(buf)


@pytest.fixture(scope="module")
def db():
    return _table(range(0, 181, 15))


@pytest.mark.parametrize(
    "port, stbd",
    [(315, 45), (270, 90), (-45, 45), (225, 135), (np.int32(315), 45),
     (np.float32(270.0), 90), (675, 45)],
)
def test_port_heading_negates_transverse_and_yaw(db, port, stbd):
    p = db.get_coefficients(port, DISP)
    s = db.get_coefficients(stbd, DISP)
    assert s.CYw > 0 and s.CYc > 0
    assert p.CXw == pytest.approx(s.CXw)
    assert p.CXc == pytest.approx(s.CXc)
    assert p.CYw == pytest.approx(-s.CYw)
    assert p.CMw == pytest.approx(-s.CMw)
    assert p.CYc == pytest.approx(-s.CYc)
    assert p.CMc == pytest.approx(-s.CMc)


@pytest.mark.parametrize("heading", [0, 180, 360, -180, 540])
def test_head_and_stern_unchanged(db, heading):
    c = db.get_coefficients(heading, DISP)
    ref = db.get_coefficients(heading % 360 if heading % 360 <= 180 else 0, DISP)
    assert c.CYw == pytest.approx(ref.CYw)
    assert c.CXw == pytest.approx(ref.CXw)


def test_issue_wind_case_port_bow_force_is_to_port(db):
    # Issue case ocimf-wind-315deg-port-bow: 30 m/s, A_L 5000 m2, rho_air 1.225,
    # C_Y(45) = 0.25 -> F_y(315) = -0.5 * 1.225 * 30**2 * 5000 * 0.25
    forces = EnvironmentalForces(db)
    geom = VesselGeometry(loa=300.0, beam=50.0, draft=15.0)
    geom.lateral_area_wind = 5000.0
    cond = EnvironmentalConditions(wind_speed=30.0, wind_direction=315.0,
                                   current_speed=0.0, current_direction=315.0)
    _, fy, mz = forces.calculate_wind_forces(cond, geom, DISP)
    assert fy == pytest.approx(-0.5 * 1.225 * 30.0**2 * 5000.0 * 0.25)
    assert mz < 0


def test_opposite_wind_and_current_partly_cancel(db):
    forces = EnvironmentalForces(db)
    geom = VesselGeometry(loa=300.0, beam=50.0, draft=15.0)
    stbd = forces.calculate_total_forces(
        EnvironmentalConditions(wind_speed=20.0, wind_direction=90.0,
                                current_speed=1.0, current_direction=90.0),
        geom, DISP)
    opposed = forces.calculate_total_forces(
        EnvironmentalConditions(wind_speed=20.0, wind_direction=90.0,
                                current_speed=1.0, current_direction=270.0),
        geom, DISP)
    assert opposed.current_fy == pytest.approx(-stbd.current_fy)
    assert opposed.total_fy == pytest.approx(stbd.wind_fy - stbd.current_fy)


def test_full_circle_table_is_not_folded():
    # A table that already covers 0-360 deg holds its own port data.
    db = _table(range(0, 181, 15))
    data = db.data.copy()
    port = data[(data.heading > 0) & (data.heading < 180)].copy()
    port["heading"] = 360.0 - port["heading"]
    for col in ("CYw", "CMw", "CYc", "CMc"):
        port[col] = -port[col] * 2.0  # deliberately not a mirror image
    buf = io.StringIO()
    pd.concat([data, port]).to_csv(buf, index=False)
    buf.seek(0)
    full = OCIMFDatabase(buf)
    assert full.get_coefficients(315, DISP).CYw == pytest.approx(-0.5)
    assert full.get_coefficients(45, DISP).CYw == pytest.approx(0.25)


def test_nan_heading_propagates_nan(db):
    c = db.get_coefficients(float("nan"), DISP)
    for v in (c.CXw, c.CYw, c.CMw, c.CXc, c.CYc, c.CMc):
        assert math.isnan(v)
