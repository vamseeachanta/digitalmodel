"""Item 51: direct actuator-disk forces at zero and near-zero advance.

All dimensions are synthetic. The oracle uses momentum conservation, not the
production velocity or lift helpers. No empirical coefficient is introduced.

Yaw: only the magnitude |N| = x_R * |F_sway| is asserted here. For a rudder
x_R aft the physical moment is N = -x_R * F_sway, of opposite sign to the
existing force models; the method-selection note
(docs/domains/hydrodynamics/propeller-rudder-method-selection.md) records the
sign correction as separate work, so signed yaw is unresolved in this test.
"""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.propeller_rudder import (
    RudderGeometry,
    VesselPropulsion,
    ad_flat_plate_forces,
)


VESSEL = VesselPropulsion(2.0, (math.pi / 8.0,), 0.0, 0.0, 0.0, 1000.0)
RUDDER = RudderGeometry(1.0, 2.0, 3.0)


def forces(**overrides):
    arguments = dict(V_s=0.0, n=1.0, delta_deg=10.0, vessel=VESSEL, rudder=RUDDER)
    arguments.update(overrides)
    return ad_flat_plate_forces(**arguments)


@pytest.mark.parametrize("advance", [0.0, 1e-170, 1e-13, 1e-12, 1e-9, 1e-6])
@pytest.mark.parametrize("n", [1e-12, 1.0, 2.0])
def test_direct_bollard_force_matches_momentum_balance(advance, n):
    # T=rho*n^2*D^4*K_T=2000*pi N, A=pi m^2. At U=0,
    # T=2*rho*A*u_d^2 gives u_d=1 m/s. At x=R the module's
    # spatial law gives U_R=u_d*(1+1/sqrt(2))=1.70710678 m/s.
    # At U>0, T=2*rho*A*u_d*(U+u_d). Solve the quadratic
    # independently, then apply the same spatial law (fixed thrust here).
    induced_at_disk = (math.sqrt(advance**2 + 4.0 * n**2) - advance) / 2.0
    velocity = advance + induced_at_disk * (1.0 + 1.0 / math.sqrt(2.0))
    # Lifting-line law already in propeller_rudder.py: for AR=2,
    # C_L=pi*alpha; q=rho*U_R^2/2. No production helper sets the oracle.
    lift = 500.0 * velocity**2 * math.pi * math.radians(10.0)
    result = forces(V_s=advance, n=n)
    assert result.F_sway == pytest.approx(-lift, rel=1e-12, abs=0.0)
    assert result.F_surge == pytest.approx(
        -lift * math.sin(math.radians(10.0)), rel=1e-12, abs=0.0
    )
    # Magnitude only: signed yaw is unresolved (module docstring).
    assert abs(result.F_yaw) == pytest.approx(3.0 * lift, rel=1e-12, abs=0.0)
    assert result.method == "actuator_disk_flat_plate"


def test_stationary_engine_off_has_exactly_zero_force():
    result = forces(n=0.0)
    assert (result.F_surge, result.F_sway, result.F_yaw) == (0.0, 0.0, 0.0)


@pytest.mark.parametrize("kt", [0.0, -math.pi / 8.0])
@pytest.mark.parametrize("advance", [0.0, 1e-13, 2.0])
def test_nonpositive_thrust_preserves_freestream(kt, advance):
    result = forces(V_s=advance, vessel=replace(VESSEL, kt_coeffs=(kt,)))
    # The existing fallback omits acceleration for braking. At rest there
    # is neither freestream nor positive thrust, hence exactly zero force.
    lift = 500.0 * advance**2 * math.pi * math.radians(10.0)
    assert result.F_sway == pytest.approx(-lift, rel=1e-12, abs=0.0)


def test_engine_off_moving_rudder_retains_freestream_load():
    assert forces(V_s=2.0, n=0.0).F_sway == pytest.approx(
        -500.0 * 2.0**2 * math.pi * math.radians(10.0), rel=1e-12,
    )


@pytest.mark.parametrize("n", [1e-13, 1e-12, 0.5, 2.0])
def test_bollard_force_scales_with_shaft_speed_squared(n):
    lift = 500.0 * (1.0 + 1.0 / math.sqrt(2.0))**2 * n**2 * math.pi**2 / 18.0
    assert forces(n=n).F_sway == pytest.approx(-lift, rel=1e-12, abs=0.0)


@pytest.mark.parametrize("coeffs", [(math.pi / 8.0, 0.0), np.array([math.pi / 8.0, 0.0])])
def test_ahead_force_with_finite_polynomial_coefficients(coeffs):
    # At 2 m/s and 1 rev/s, disk induction is sqrt(2)-1 m/s.
    # At x=R the rudder-plane speed therefore simplifies to 2+1/sqrt(2) m/s.
    rudder_speed = 2.0 + 1.0 / math.sqrt(2.0)
    lift = 500.0 * rudder_speed**2 * math.pi * math.radians(10.0)
    result = forces(V_s=2.0, vessel=replace(VESSEL, kt_coeffs=coeffs))
    assert result.F_sway == pytest.approx(-lift, rel=1e-12, abs=0.0)


def test_full_wake_uses_zero_advance_positive_thrust_limit():
    expected = -500.0 * (1.0 + 1.0 / math.sqrt(2.0))**2 * math.pi**2 / 18.0
    assert forces(V_s=2.0, vessel=replace(VESSEL, w=1.0)).F_sway == pytest.approx(expected)


@pytest.mark.parametrize("angle", [-45.0, -35.0, -10.0, 0.0, 10.0, 35.0, 45.0])
def test_bollard_deflection_sign_zero_and_stall_boundaries(angle):
    clamped = max(-35.0, min(35.0, angle))  # Existing module stall clamp.
    lift = 500.0 * (1.0 + 1.0 / math.sqrt(2.0))**2 * math.pi * math.radians(clamped)
    assert forces(delta_deg=angle).F_sway == pytest.approx(-lift, rel=1e-12, abs=0.0)


@pytest.mark.parametrize("field", ["area", "x_R"])
def test_zero_rudder_area_or_lever_arm(field):
    result = forces(rudder=replace(RUDDER, **{field: 0.0}))
    assert result.F_yaw == 0.0
    if field == "area":
        assert result.F_surge == result.F_sway == 0.0
    else:
        assert result.F_sway < 0.0


@pytest.mark.parametrize("dihedral", [-30.0, 0.0, 30.0])
def test_bollard_force_projects_through_dihedral(dihedral):
    lift = 500.0 * (1.0 + 1.0 / math.sqrt(2.0))**2 * math.pi**2 / 18.0
    result = forces(rudder=replace(RUDDER, gamma_deg=dihedral))
    assert result.F_sway == pytest.approx(-lift * math.cos(math.radians(dihedral)))
    # Independent of the returned sway: lever 3 m times the projected lift.
    # Magnitude only: signed yaw is unresolved (module docstring).
    assert abs(result.F_yaw) == pytest.approx(
        3.0 * lift * math.cos(math.radians(dihedral)), rel=1e-12, abs=0.0
    )


SCALAR_ARGUMENTS = [
    "V_s", "n", "delta_deg", "vessel.D", "vessel.rho", "vessel.w",
    "rudder.area", "rudder.aspect_ratio", "rudder.x_R", "rudder.gamma_deg",
]


def with_argument(argument, value):
    if "." not in argument:
        return forces(**{argument: value})
    owner, field = argument.split(".")
    original = VESSEL if owner == "vessel" else RUDDER
    return forces(**{owner: replace(original, **{field: value})})


@pytest.mark.parametrize("argument", SCALAR_ARGUMENTS)
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, [], "", None])
def test_direct_forces_reject_nonfinite_and_empty_scalars(argument, value):
    with pytest.raises(ValueError, match=argument):
        with_argument(argument, value)


@pytest.mark.parametrize("argument,value", [
    ("V_s", -1.0), ("n", -1.0), ("vessel.D", 0.0), ("vessel.D", -1.0),
    ("vessel.rho", 0.0), ("vessel.rho", -1.0),
    ("vessel.w", 1.1), ("rudder.area", -1.0), ("rudder.aspect_ratio", 0.0),
    ("rudder.aspect_ratio", -1.0), ("rudder.x_R", -1.0),
])
def test_direct_forces_reject_unsupported_domain(argument, value):
    with pytest.raises(ValueError, match=argument):
        with_argument(argument, value)


@pytest.mark.parametrize("coeffs", [
    (), [], None, "", (math.nan,), (math.inf,), (-math.inf,), (1.0, math.nan),
])
def test_direct_forces_reject_empty_or_nonfinite_thrust_polynomial(coeffs):
    with pytest.raises(ValueError, match="vessel.kt_coeffs"):
        forces(vessel=replace(VESSEL, kt_coeffs=coeffs))
