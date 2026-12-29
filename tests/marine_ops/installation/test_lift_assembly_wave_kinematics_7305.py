"""Linear (Airy) wave kinematics at the lumped parts of the F01 Manifold block (#7305).

Comparator: a hand calculation written out here without importing the code
under test. Linear regular wave of height H, period T in water depth d, phase
theta = k (x cos(beta) + y sin(beta)) - omega t, z up from still water
(DNV-RP-C205, October 2010, Section 3.2.2, Table 3-1, linear wave theory):

- eta = H/2 cos(theta);
- u = omega H/2 cosh(k(z+d))/sinh(kd) cos(theta), horizontal, along beta;
- w = omega H/2 sinh(k(z+d))/sinh(kd) sin(theta);
- du/dt = omega^2 H/2 cosh(k(z+d))/sinh(kd) sin(theta);
- dw/dt = -omega^2 H/2 sinh(k(z+d))/sinh(kd) cos(theta);
- dispersion omega^2 = g k tanh(kd), g = 9.80665 m/s^2.

The F01 example holds WaterDepth 100 m
(``includes/03_environment.yml``). Block B has its centre of volume at
x 1.7 m, y -1.8 m, z -1.0 m in the Main Buoy axes, height 4 m. With the parent
origin at depth 5 m, Block B is fully wet and its load point is its centre of
volume at z = -5 - 1 = -6 m below still water.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    airy_surface_elevation,
    assembly_lumped_hydrodynamics,
    assembly_wave_kinematics,
)
from digitalmodel.wave_loads.theory import AiryWave

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
G = 9.80665


def _k(period, depth):
    omega = 2.0 * math.pi / period
    k = omega**2 / G
    for _ in range(100):
        f = G * k * math.tanh(k * depth) - omega**2
        df = G * math.tanh(k * depth) + G * k * depth / math.cosh(k * depth) ** 2
        k -= f / df
    return k


def _hand(height, period, depth, x, y, z, heading_deg, time_s):
    k, omega, a = _k(period, depth), 2.0 * math.pi / period, height / 2.0
    beta = math.radians(heading_deg)
    theta = k * (x * math.cos(beta) + y * math.sin(beta)) - omega * time_s
    ch = math.cosh(k * (z + depth)) / math.sinh(k * depth)
    sh = math.sinh(k * (z + depth)) / math.sinh(k * depth)
    u = omega * a * ch * math.cos(theta)
    w = omega * a * sh * math.sin(theta)
    du = omega**2 * a * ch * math.sin(theta)
    dw = -omega**2 * a * sh * math.cos(theta)
    return (a * math.cos(theta), [u * math.cos(beta), u * math.sin(beta), w],
            [du * math.cos(beta), du * math.sin(beta), dw])


def _hydro(wave, parent_depth, heading_deg=0.0, time_s=0.0):
    eta = airy_surface_elevation(wave, heading_deg=heading_deg, time_s=time_s)
    return assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=parent_depth,
                                         surface_elevation_m=eta)


@pytest.mark.parametrize("heading_deg,time_s", [(0.0, 0.0), (0.0, 1.3), (30.0, 2.7)])
def test_block_b_matches_the_hand_airy_values(heading_deg, time_s):
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="none")
    hydro = _hydro(wave, 5.0, heading_deg, time_s)
    kin = assembly_wave_kinematics(hydro, wave, heading_deg=heading_deg, time_s=time_s)
    part = kin["by_part"]["Block B"]
    eta, vel, acc = _hand(2.0, 8.0, 100.0, 1.7, -1.8, -6.0, heading_deg, time_s)
    assert part["surface_elevation_m"] == pytest.approx(eta, abs=1e-12)
    assert part["point_m"][2] == pytest.approx(-6.0, abs=1e-12)
    assert part["velocity_m_s"] == pytest.approx(vel, rel=1e-9, abs=1e-12)
    assert part["acceleration_m_s2"] == pytest.approx(acc, rel=1e-9, abs=1e-12)


def test_deep_water_decay_value():
    # Crest (theta = 0) at Block B: x 1.7 m, so put t so that k x = omega t.
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="none")
    k, omega = _k(8.0, 100.0), 2.0 * math.pi / 8.0
    t = k * 1.7 / omega
    kin = assembly_wave_kinematics(_hydro(wave, 5.0, 0.0, t), wave, time_s=t)
    u = kin["by_part"]["Block B"]["velocity_m_s"][0]
    # Deep water (kd = 6.29): u ~ omega a e^{kz} = 0.785398 x 0.685635 = 0.538496 m/s.
    assert u == pytest.approx(omega * 1.0 * math.exp(k * -6.0), rel=2e-5)
    assert u == pytest.approx(0.538496, abs=2e-5)


def test_wheeler_stretching_uses_the_stretched_elevation():
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="wheeler")
    kin = assembly_wave_kinematics(_hydro(wave, 5.0), wave)
    part = kin["by_part"]["Block B"]
    eta = part["surface_elevation_m"]
    assert "Wheeler stretching Section 3.3.3.1" in kin["method"]
    assert "linear elevation" in kin["method"] and "assumption" in kin["method"]
    z_stretched = 100.0 * (-6.0 - eta) / (100.0 + eta)
    _, vel, acc = _hand(2.0, 8.0, 100.0, 1.7, -1.8, z_stretched, 0.0, 0.0)
    assert part["velocity_m_s"] == pytest.approx(vel, rel=1e-9, abs=1e-12)
    assert part["acceleration_m_s2"] == pytest.approx(acc, rel=1e-9, abs=1e-12)


def test_dry_parts_have_no_kinematics_and_partial_parts_use_the_wetted_centre():
    # Parent 2.1 m above still water: the mud-mat centres sit near the surface,
    # Roof 24 (z +1.1 m) is dry.
    wave = AiryWave(height=0.02, period=8.0, depth=100.0, stretching="none")
    hydro = _hydro(wave, -2.1)
    kin = assembly_wave_kinematics(hydro, wave)
    assert hydro["proportion_wet_by_part"]["Roof 24"] == 0.0
    assert kin["by_part"]["Roof 24"] is None
    assert "Roof 24" in kin["dry_parts"]
    mud = next(p for p in hydro["lumped_drag_parts"] if p["name"] == "MudMat Port 1")
    if 0.0 < mud["proportion_wet"] < 1.0:
        point = kin["by_part"]["MudMat Port 1"]["point_m"]
        assert point[2] == pytest.approx(mud["load_point_m"][2] + 2.1, abs=1e-12)
        assert point[2] <= kin["by_part"]["MudMat Port 1"]["surface_elevation_m"]


def test_refuses_a_surface_from_another_wave():
    wave = AiryWave(height=2.0, period=8.0, depth=100.0)
    flat = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=5.0)
    with pytest.raises(ValueError, match="surface_elevation"):
        assembly_wave_kinematics(flat, wave)
    other = _hydro(AiryWave(height=2.0, period=8.0, depth=100.0), 5.0, time_s=1.0)
    with pytest.raises(ValueError, match="surface elevation"):
        assembly_wave_kinematics(other, wave, time_s=0.0)


def test_refuses_a_wave_depth_other_than_the_example():
    wave = AiryWave(height=2.0, period=8.0, depth=50.0)
    eta = airy_surface_elevation(wave)
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=5.0,
                                          surface_elevation_m=eta)
    assert hydro["water_depth_m"] == 100.0
    with pytest.raises(ValueError, match="depth"):
        assembly_wave_kinematics(hydro, wave)


def test_refuses_a_non_airy_wave_and_bad_inputs():
    wave = AiryWave(height=2.0, period=8.0, depth=100.0)
    hydro = _hydro(wave, 5.0)
    with pytest.raises(ValueError, match="AiryWave"):
        assembly_wave_kinematics(hydro, object())
    for bad in (float("nan"), True, "0"):
        with pytest.raises(ValueError, match="heading_deg"):
            assembly_wave_kinematics(hydro, wave, heading_deg=bad)
        with pytest.raises(ValueError, match="time_s"):
            airy_surface_elevation(wave, time_s=bad)


def test_basis_and_gaps_are_named():
    wave = AiryWave(height=2.0, period=8.0, depth=100.0)
    kin = assembly_wave_kinematics(_hydro(wave, 5.0), wave)
    assert "DNV-RP-C205" in kin["method"]
    assert any("irregular" in s for s in kin["not_established"])
