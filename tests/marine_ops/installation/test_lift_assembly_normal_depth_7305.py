"""Lumped-part depth normal to the tangent plane of a sloped surface (#7305).

Source: Orcina, "6D buoy theory: Overview", section "Buoyancy", "Lumped
buoys" (https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Overview.htm,
retrieved 27 Dec 2026). The lumped-buoy model is "equivalent to considering
the buoy, for buoyancy purposes, as a cylinder of the given volume and
height, which pivots about its centre of volume such that its axis is always
normal to the instantaneous water surface tangent plane". The centre of
wetted volume is (1 - PW) h/2 from the centre of volume, on that axis.

Comparator: a hand calculation from the F01 Manifold block inputs, written
out here without importing the code under test. Block B: centre of volume
x 1.7 m, y -1.8 m, z -1.0 m in the Main Buoy axes, height 4 m. With the surface
eta = 0.1 x and the parent 0.5 m above still water, the vertical depth of
Block B is -0.5 + 1.0 + 0.17 = 0.67 m. The tangent plane at x = 1.7 m has
the upward unit normal n = (-0.1, 0, 1) / sqrt(1.01); the distance from the
centre to that plane along n is 0.67 / sqrt(1.01) = 0.666675 m.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.common import validate
from digitalmodel.marine_ops.installation.lift_structure_cases import (
    airy_surface_elevation,
    airy_surface_slope,
    assembly_lumped_hydrodynamics,
    assembly_wave_drag,
    assembly_wave_kinematics,
)
from digitalmodel.wave_loads.theory import AiryWave

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
NORM = math.sqrt(1.01)


def _sloped(**kwargs):
    return assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5,
                                         surface_elevation_m=lambda x, y: 0.1 * x, **kwargs)


def _block_b(hydro):
    return next(p for p in hydro["lumped_drag_parts"] if p["name"] == "Block B")


def test_normal_depth_of_block_b_by_hand():
    hydro = _sloped(surface_slope=lambda x, y: (0.1, 0.0))
    depth = 0.67 / NORM
    assert depth == pytest.approx(0.666675, abs=1e-6)
    wet = (2.0 + depth) / 4.0
    assert hydro["proportion_wet_by_part"]["Block B"] == pytest.approx(wet, abs=1e-12)
    assert hydro["surface_slope_by_part"]["Block B"] == [0.1, 0.0]
    # Centre of wetted volume: (1 - PW) h/2 from the centre, along -n.
    offset = (1.0 - wet) * 2.0
    point = _block_b(hydro)["load_point_m"]
    assert point == pytest.approx([1.7 + offset * 0.1 / NORM, -1.8, -1.0 - offset / NORM],
                                  abs=1e-12)


def test_vertical_depth_kept_without_a_slope():
    hydro = _sloped()
    assert hydro["proportion_wet_by_part"]["Block B"] == pytest.approx(0.6675, abs=1e-12)
    assert hydro["surface_slope_by_part"] is None
    assert any("vertical depth" in s for s in hydro["not_established"])


def test_zero_slope_equals_the_vertical_depth():
    vertical = _sloped()
    normal = _sloped(surface_slope=lambda x, y: (0.0, 0.0))
    assert normal["proportion_wet_by_part"] == vertical["proportion_wet_by_part"]
    assert _block_b(normal)["load_point_m"] == _block_b(vertical)["load_point_m"]


def test_normal_basis_named_in_not_established():
    hydro = _sloped(surface_slope=lambda x, y: (0.1, 0.0))
    text = " ".join(hydro["not_established"])
    assert "vertical depth" not in text
    assert "normal to the tangent plane" in text


def test_slope_needs_a_surface_elevation():
    with pytest.raises(ValueError, match="surface_slope"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5,
                                      surface_slope=lambda x, y: (0.0, 0.0))


@pytest.mark.parametrize("bad", [(float("nan"), 0.0), (0.0, float("inf")), (True, 0.0),
                                 ("0.1", 0.0), (0.1,), None, 0.1])
def test_rejects_a_bad_slope_value(bad):
    with pytest.raises(ValueError, match="surface_slope"):
        _sloped(surface_slope=lambda x, y: bad)


def test_rejects_a_non_callable_slope():
    with pytest.raises(ValueError, match="surface_slope"):
        _sloped(surface_slope=(0.1, 0.0))


def test_airy_slope_by_hand():
    # eta = H/2 cos(k x cos b + k y sin b - w t); d eta/dx = -H/2 k sin(theta) cos b.
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="none")
    slope = airy_surface_slope(wave, heading_deg=30.0, time_s=1.5)
    x, y = 12.0, -4.0
    b = math.radians(30.0)
    theta = wave.k * (x * math.cos(b) + y * math.sin(b)) - wave.omega * 1.5
    amplitude = -1.0 * wave.k * math.sin(theta)
    assert slope(x, y) == pytest.approx((amplitude * math.cos(b), amplitude * math.sin(b)),
                                        abs=1e-15)


def test_airy_slope_matches_the_elevation_derivative():
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="none")
    eta = airy_surface_elevation(wave, heading_deg=30.0, time_s=1.5)
    slope = airy_surface_slope(wave, heading_deg=30.0, time_s=1.5)
    step = 1e-5
    x, y = 12.0, -4.0
    dx = (eta(x + step, y) - eta(x - step, y)) / (2 * step)
    dy = (eta(x, y + step) - eta(x, y - step)) / (2 * step)
    assert slope(x, y) == pytest.approx((dx, dy), abs=1e-8)


def test_wave_kinematics_accept_the_sloped_snapshot():
    # Codex review on #9238: the load point moves off the vertical through the
    # centre, while eta is held at the centre. The snapshot check reads eta at
    # the centre; the kinematics are evaluated at the load point.
    wave = AiryWave(height=2.0, period=8.0, depth=100.0, stretching="none")
    eta = airy_surface_elevation(wave, time_s=1.5)
    slope = airy_surface_slope(wave, time_s=1.5)
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5,
                                          surface_elevation_m=eta, surface_slope=slope)
    part = _block_b(hydro)
    assert 0.0 < part["proportion_wet"] < 1.0
    assert part["load_point_m"][0] != pytest.approx(1.7, abs=1e-6)
    kin = assembly_wave_kinematics(hydro, wave, time_s=1.5)["by_part"]["Block B"]
    x, y, z_local = part["load_point_m"]
    assert kin["point_m"] == pytest.approx([x, y, z_local + 0.5], abs=1e-12)
    assert kin["surface_elevation_m"] == pytest.approx(eta(x, y), abs=1e-12)
    assert kin["snapshot_surface_elevation_m"] == pytest.approx(eta(1.7, -1.8), abs=1e-12)


def test_f01_lumped_cone_wave_drag_against_original_yaml():
    # The original model is in still water. Apply the test wave to the
    # converted assembly with its parent origin at still water level.
    path = ROOT / "docs/domains/orcaflex/examples/raw/F01/F01 Lowered cone.yml"
    model = yaml.safe_load(path.read_text(encoding="utf-8"))
    env = model["Environment"]
    cone = next(b for b in model["6DBuoys"] if b["Name"] == "Lumped Cone")
    assert model["General"]["UnitsSystem"] == "SI"
    assert validate.non_negative("WaveHeight", env["WaveTrains"][0]["WaveHeight"]) == 0
    depth = validate.positive("WaterDepth", env["WaterDepth"])
    rho = 1000 * validate.positive("Density", env["Density"])
    assert (depth, rho) == (100, 1025)

    wave = AiryWave(height=2, period=8, depth=depth, stretching="none")
    hydro = assembly_lumped_hydrodynamics(
        MANIFOLD.with_name("F01 Lowered cone"), "Lumped Cone", parent_depth_m=0,
        surface_elevation_m=airy_surface_elevation(wave, time_s=1.5),
        surface_slope=airy_surface_slope(wave, time_s=1.5),
    )
    assert hydro["water_density_kg_m3"] == rho
    assert set(hydro["proportion_wet_by_part"]) == {"Lumped Cone", "Slam Buoy"}

    # Original height and centre in metres. For a 1 m amplitude at t = 1.5 s,
    # phase = -3 pi/8 and k = 0.062901655282 per metre from linear dispersion.
    height = validate.positive("Height", cone["Height"])
    x, y, z = validate.finite_values("CentreOfVolume", cone["CentreOfVolume"])
    assert (x, y, z, height) == (0, 0, 2.567, 10)
    phase = -3 * math.pi / 8
    slope = -0.062901655282 * math.sin(phase)
    wet = 0.5 + (math.cos(phase) - z) / (height * math.hypot(1, slope))
    assert wet == pytest.approx(0.281936254, abs=1e-9)
    assert hydro["proportion_wet_by_part"]["Lumped Cone"] == pytest.approx(wet, abs=1e-12)

    kin = assembly_wave_kinematics(hydro, wave, time_s=1.5)
    part = kin["by_part"]["Lumped Cone"]
    assert part["point_m"] == pytest.approx([0.208294745, 0, -1.017271459], abs=1e-9)
    u, w = 0.290824532, -0.676884529
    assert part["velocity_m_s"] == pytest.approx([u, 0, w], abs=1e-9)
    area = validate.non_negative_values("DragArea", cone["DragArea"])[0]
    cd = validate.non_negative_values("DragForceCoefficient", cone["DragForceCoefficient"])[0]
    assert (area, cd) == (52.5, 0.85)
    force = 0.5 * rho * cd * area * wet * math.hypot(u, w) * u
    assert force == pytest.approx(1381.511824, abs=1e-5)
    assert assembly_wave_drag(hydro, kin)["force_n"][0] == pytest.approx(force, abs=1e-5)


@pytest.mark.parametrize("heading, axis", [(0, 0), (90, 1)])
def test_equal_elevation_opposite_slope_is_refused(heading, axis):
    # F01 cone at the origin. At 1.5 s and 6.5 s cos(theta) agrees but
    # sin(theta) changes sign, reversing the horizontal load point offset.
    wave = AiryWave(height=2, period=8, depth=100, stretching="none")
    cone = MANIFOLD.with_name("F01 Lowered cone")

    def snapshot(t):
        return assembly_lumped_hydrodynamics(
            cone, "Lumped Cone", parent_depth_m=0,
            surface_elevation_m=airy_surface_elevation(wave, heading_deg=heading, time_s=t),
            surface_slope=airy_surface_slope(wave, heading_deg=heading, time_s=t),
        )

    hydro = snapshot(1.5)
    kin = assembly_wave_kinematics(hydro, wave, heading_deg=heading, time_s=1.5)
    # F01 drag along the wave = rho * Cd * wet area * speed * u / 2.
    # 1025 * 0.85 * (52.5 * 0.28193625) * hypot(u, w) * u / 2
    # with u = 0.29082453 and w = -0.67688453 m/s at the displaced point.
    force = assembly_wave_drag(hydro, kin)["force_n"]
    assert force[axis] == pytest.approx(1381.512, abs=0.001)
    with pytest.raises(ValueError, match="surface slope"):
        assembly_wave_kinematics(snapshot(6.5), wave, heading_deg=heading, time_s=1.5)
