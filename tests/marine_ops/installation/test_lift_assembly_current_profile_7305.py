"""Current profile with depth in the lumped-part drag (#7305).

Comparator, written here without the code under test: the current at each
part's still-water load point z is the linear interpolation between the two
profile points that bracket it, added to the wave velocity there; the drag
per part is then F_p = 1/2 rho |u_p| T_p u_p as in
``test_lift_assembly_wave_drag_7305.py`` (Block B: T = diag(4.6, 4.6, 0) m^2,
rho 1025 kg/m^3, from the F01 Manifold block inputs).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    airy_surface_elevation,
    assembly_lumped_hydrodynamics,
    assembly_wave_drag,
    assembly_wave_kinematics,
)
from digitalmodel.wave_loads.theory import AiryWave

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0
PROFILE = [{"z_m": 0.0, "velocity_m_s": [1.0, 0.2, 0.0]},
           {"z_m": -20.0, "velocity_m_s": [0.4, -0.2, 0.0]},
           {"z_m": -100.0, "velocity_m_s": [0.1, 0.0, 0.0]}]


def _case(height=2.0, parent_depth=5.0, time_s=0.9):
    wave = AiryWave(height=height, period=8.0, depth=100.0, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD, "Main Buoy", parent_depth_m=parent_depth,
        surface_elevation_m=airy_surface_elevation(wave, time_s=time_s))
    return hydro, assembly_wave_kinematics(hydro, wave, time_s=time_s)


def _hand_current(z):
    # Bracketing points of PROFILE, by hand: 0 to -20 m and -20 to -100 m.
    (z1, v1), (z2, v2) = ((0.0, [1.0, 0.2, 0.0]), (-20.0, [0.4, -0.2, 0.0])) if z >= -20.0 \
        else ((-20.0, [0.4, -0.2, 0.0]), (-100.0, [0.1, 0.0, 0.0]))
    t = (z - z1) / (z2 - z1)
    return [a + t * (b - a) for a, b in zip(v1, v2)]


def test_block_b_drag_uses_the_profile_current_at_its_depth():
    hydro, kin = _case()
    drag = assembly_wave_drag(hydro, kin, current_profile=PROFILE)
    b = kin["by_part"]["Block B"]
    current = _hand_current(b["point_m"][2])
    u = [b["velocity_m_s"][i] + current[i] for i in range(3)]
    speed = math.sqrt(sum(c * c for c in u))
    hand = [0.5 * RHO * speed * 4.6 * u[0], 0.5 * RHO * speed * 4.6 * u[1], 0.0]
    assert drag["current_by_part_m_s"]["Block B"] == pytest.approx(current, rel=1e-12)
    assert drag["force_by_part_n"]["Block B"] == pytest.approx(hand, rel=1e-12, abs=1e-12)


def test_uniform_profile_equals_the_uniform_current():
    hydro, kin = _case()
    flat = [{"z_m": 0.0, "velocity_m_s": [0.6, 0.1, 0.0]},
            {"z_m": -100.0, "velocity_m_s": [0.6, 0.1, 0.0]}]
    a = assembly_wave_drag(hydro, kin, current_profile=flat)
    b = assembly_wave_drag(hydro, kin, current_m_s=[0.6, 0.1, 0.0])
    assert a["force_n"] == pytest.approx(b["force_n"], rel=1e-12)
    assert a["moment_nm"] == pytest.approx(b["moment_nm"], rel=1e-12)


def test_profile_order_does_not_matter():
    hydro, kin = _case()
    a = assembly_wave_drag(hydro, kin, current_profile=PROFILE)
    b = assembly_wave_drag(hydro, kin, current_profile=list(reversed(PROFILE)))
    assert a["force_n"] == pytest.approx(b["force_n"], rel=1e-12)


@pytest.mark.parametrize("profile, extra, match", [
    ([{"z_m": 0.0, "velocity_m_s": [1, 0, 0]}], {}, "two"),
    ([{"z_m": 0.0, "velocity_m_s": [1, 0, 0]}, {"z_m": 0.0, "velocity_m_s": [1, 0, 0]}], {},
     "same depth"),
    ([{"z_m": -1.0, "velocity_m_s": [1, 0, 0]}, {"z_m": -2.0, "velocity_m_s": [1, 0, 0]}], {},
     "outside"),
    ([{"z_m": 0.0, "velocity_m_s": [1, 0]}, {"z_m": -100.0, "velocity_m_s": [1, 0, 0]}], {},
     "velocity_m_s"),
    ([{"z_m": 0.0, "speed": 1.0}, {"z_m": -100.0, "velocity_m_s": [1, 0, 0]}], {}, "keys"),
    (PROFILE, {"current_m_s": [0.1, 0.0, 0.0]}, "not both"),
])
def test_bad_profiles_are_refused(profile, extra, match):
    hydro, kin = _case()
    with pytest.raises(ValueError, match=match):
        assembly_wave_drag(hydro, kin, current_profile=profile, **extra)


def test_profile_gap_is_named():
    hydro, kin = _case()
    gaps = " ".join(assembly_wave_drag(hydro, kin, current_profile=PROFILE)["not_established"])
    assert "wave-current interaction" in gaps
    assert "current profile with depth" not in gaps
