"""Row drag of the lift structure catalogue for oblique flow (#7305).

Comparators, the public OrcaFlex theory pages (Orcina, retrieved 25 Dec 2026):
- "6D buoy theory: Lumped buoy added mass, damping and drag", section "Drag":
  f_Ri = -1/2 p rho Cd_i A_i v_i |v| on each local axis, |v| the magnitude of
  the whole relative velocity;
  https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Lumpedbuoyaddedmass,dampinganddrag.htm
- "6D buoy theory: Spar buoy and towed fish drag", section "Drag forces"
  (cross-flow principle): f_Dx = -1/2 p rho Cdn An v_x |v_n| and likewise for
  y, with v_n the component normal to the cylinder axis, and
  f_Dz = -1/2 p rho Cda Aa v_z |v_z| along the axis;
  https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Sparbuoyandtowedfishdrag.htm
The hand values below use the row's Cd and area with ``math`` only; p = 1
(fully submerged). The tests reverse the velocity convention to fluid relative
to structure. Each nonzero force component has the sign of the corresponding
relative velocity component. The resultant need not be parallel to the flow.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    drag_force_n,
    load_lift_structures,
)

RHO = 1025.0


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_lift_structures(DATABASE_DIR)}


def _lumped(rows):
    return next(r for r in rows.values() if "cylinders" not in r)


def test_lumped_row_uses_the_whole_speed(rows):
    row = _lumped(rows)
    cd, area = row["drag_coefficient"], row["drag_area_m2"]
    v = [1.0, 2.0, -2.0]  # |v| = 3
    expected = [0.5 * RHO * cd[i] * area[i] * v[i] * 3.0 for i in range(3)]
    assert drag_force_n(row, v) == pytest.approx(expected, rel=1e-12)


def test_spar_row_uses_cross_flow(rows):
    row = rows["orcina-f07-suction-anchor"]
    cd, area = row["drag_coefficient"], row["drag_area_m2"]
    v = [3.0, 4.0, -2.0]  # |v_n| = 5, |v_z| = 2
    expected = [0.5 * RHO * cd[0] * area[0] * 3.0 * 5.0,
                0.5 * RHO * cd[1] * area[1] * 4.0 * 5.0,
                0.5 * RHO * cd[2] * area[2] * -2.0 * 2.0]
    assert drag_force_n(row, v) == pytest.approx(expected, rel=1e-12)


def test_single_axis_flow_is_unchanged(rows):
    for row in rows.values():
        cd, area = row["drag_coefficient"], row["drag_area_m2"]
        for axis in range(3):
            v = [0.0, 0.0, 0.0]
            v[axis] = -1.5
            force = drag_force_n(row, v)
            assert force[axis] == pytest.approx(
                -0.5 * RHO * cd[axis] * area[axis] * 1.5 ** 2, rel=1e-12)
            assert [f for i, f in enumerate(force) if i != axis] == [0.0, 0.0]


def test_rejects_non_finite_velocity(rows):
    for bad in ([1.0, math.nan, 0.0], [1.0, 2.0], [math.inf, 0.0, 0.0]):
        with pytest.raises(ValueError):
            drag_force_n(_lumped(rows), bad)


def test_case_drag_check_is_half_rho_cd_a_per_axis(rows):
    from digitalmodel.marine_ops.installation.lift_structure_cases import expand_cases
    for row in rows.values():
        (case, *_) = expand_cases([row], sea_states=[{"name": "source"}],
                                   lowering_depths_m=[0.0])
        check = case["hand_checks"]["drag_per_velocity_squared_n_s2_m2"]
        cd, area = row["drag_coefficient"], row["drag_area_m2"]
        assert check == pytest.approx(
            [0.5 * RHO * cd[i] * area[i] for i in range(3)], rel=1e-12)


def test_cone_drag_is_not_parallel_to_oblique_flow(rows):
    fx, fy, fz = drag_force_n(rows["orcina-f01-lowered-cone"], [1, 2, -2])
    assert (fx, fy, fz) == pytest.approx((68610.9375, 137221.875, -270491.76))
    assert fz / fx == pytest.approx(-3.9424)
    for doc in (__doc__, drag_force_n.__doc__):
        assert "along the flow" not in doc
