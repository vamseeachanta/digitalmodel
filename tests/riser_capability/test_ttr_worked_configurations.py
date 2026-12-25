import math

import pytest

from scripts.riser_capability.build_ttr_worked_configurations import (
    calculate, cases, end_stress, main, stretch_change,
)


def test_pressure_stress_and_stretch():
    # OD 4, ID 2. Bore hoop = 5/3 p, radial = -p, axial = p/3.
    # For p=3 MPa the principal stresses are 5, -3 and 1 MPa.
    assert end_stress(4, 1, 0, 3e6, 0) == pytest.approx(4 * math.sqrt(3) * 1e6)
    # Two 5 m sections, areas 1 and 2 m2, E=100 Pa and 2 N increment.
    assert stretch_change(10, 5, 1, 2, 100, 2) == pytest.approx(0.15)


@pytest.mark.parametrize("case", list(cases()), ids=lambda c: str(c["length_m"]))
def test_equilibrium_and_geometry(case):
    r = calculate(case)
    length = case["length_m"]
    # The three radii of the displaced, steel bore and tubing interfaces
    # define weights by difference of cylinders.
    d = case["outer_diameter_m"]
    bore = d - 2 * case["wall_thickness_m"]
    steel = d*d - bore*bore + 0.1**2 - 0.08**2
    w = math.pi/4 * (steel*7850 + (d*d-steel)*850 - d*d*1025) * 9.80665
    assert r["base_N"] == pytest.approx(0.4 * length * w)
    assert r["geometry_m"] == pytest.approx(length * (math.sqrt(1.0004) - 1))
    assert r["stroke_m"] > r["geometry_m"]
    assert r["stress_ratio"] > 0
    assert r["criterion_met"] == (min(r["margins"].values()) >= 0)


def test_committed_outputs():
    assert len(list(cases())) == 3
    assert main(["--check"]) == 0


def test_constant_tension_limits():
    from digitalmodel.drilling_riser.riser_response import solve_static_response

    # Rigid tilt = 20/1000. With no offset and a flexible string,
    # each support reacts half of 30,000 N, so slope tends to 0.015.
    beam = dict(length_m=1000, tension_n=1e6, ei_nm2=1e6, constant_tension=True)
    tilt = solve_static_response(**beam, top_offset_m=20, current_load_n_per_m=0)
    assert tilt.angle_lower_rad == pytest.approx(0.02)
    drag = solve_static_response(**beam, top_offset_m=0, current_load_n_per_m=30)
    assert drag.angle_lower_rad == pytest.approx(0.015, rel=0.003)


def test_bore_stress_by_deviatoric_components():
    for c in cases():
        r = calculate(c)
        radius = c["outer_diameter_m"] / 2
        bore = radius - c["wall_thickness_m"]
        delta = radius**2 - bore**2
        for location, depth in [("top", 0), ("base", c["length_m"])]:
            # Subtract the common Lame mean. Remaining principal stresses
            # are +q, -q, T/A. Hence VM squared = 3 q^2 + (T/A)^2.
            pressure = 1e7 - 175 * 9.80665 * depth
            q = pressure * radius**2 / delta
            axial = r[location + "_N"] / (math.pi * delta)
            assert r[location + "_vm_MPa"] == pytest.approx(math.hypot(math.sqrt(3)*q, axial)/1e6)
