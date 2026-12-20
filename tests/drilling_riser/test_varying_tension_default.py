"""#4860: the lower flex-joint angle uses the tension varying along the riser.

``solve_static_response`` refuses a call without a tension model, so no result
uses a constant tension by accident. The varying-tension result is checked
against three independent values for the issue's West Africa case (2,500 m,
bare joints, 1,200 kg/m3 mud, 2 % offset, 0.9 m/s uniform current):

1. the taut-string formula of the issue, ``C/Tb`` = 7.16 deg;
2. the issue's beam solution (``scipy.integrate.solve_bvp``), 7.05 deg;
3. a Hermite-cubic finite-element beam written in this file, with the
   geometric stiffness of the linearly varying tension integrated exactly.
"""
from __future__ import annotations

import importlib
import math
import sys
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.drilling_riser.envelope import (
    EnvelopeCriteria,
    RiserSection,
    SeaState,
    compute_operating_envelope,
)
from digitalmodel.drilling_riser.riser_response import (
    CONSTANT_TENSION_NOTE,
    SMALL_ANGLE_LIMIT_DEG,
    solve_static_response,
)

ROOT = Path(__file__).resolve().parents[2]

# West Africa case of #4860: 21 in x 0.75 in joint, study drag coefficient 1.2.
LENGTH = 2500.0
OFFSET = 0.02 * LENGTH
EI = 207e9 * math.pi / 64 * (0.5334**4 - 0.4953**4)
LOAD = 0.5 * 1025 * 1.2 * 0.5334 * 0.9**2


@pytest.fixture(scope="module")
def west_africa():
    """Top and bottom tension of the case from the fleet study stack-up."""
    sys.path.insert(0, str(ROOT / "scripts/riser_capability"))
    try:
        tools = importlib.import_module("fleet_brute_force.tools")
        run = importlib.import_module("fleet_brute_force.run")
        matrix = importlib.import_module("fleet_brute_force.matrix")
    finally:
        sys.path.remove(str(ROOT / "scripts/riser_capability"))
    case = next(c for c in matrix.build_cases()
                if c["case_id"] == "R002-MDR-2500m-west_africa_swell-mud1200-foam0-uniform")
    inputs = run.tool_inputs(case)
    basis = tools.drilling_basis(inputs)
    return {"tools": tools, "inputs": inputs, "top": basis["top_kn"] * 1000,
            "bottom": basis["bottom_kn"] * 1000, "mean": basis["mean_kn"] * 1000}


def _hermite_fe_lower_angle(length, offset, top, bottom, ei, load, n_end=240, n_mid=200):
    """Lower end slope of EI y'''' - (T y')' = w, pinned ends, by Hermite-cubic beam elements.

    Weak form: EI y'' v'' + T y' v' = w v. T(z) = Tb + q z is integrated with
    3-point Gauss quadrature, exact for the quintic integrand. The mesh is
    graded towards both ends, where the bending layers are.
    """
    layer = min(60.0 * math.sqrt(ei / bottom), length / 4.0)
    ends = np.geomspace(0.05, layer, n_end)
    nodes = np.unique(np.concatenate([[0.0], ends, np.linspace(layer, length - layer, n_mid),
                                      length - ends[::-1], [length]]))
    q = (top - bottom) / length
    size = 2 * nodes.size
    k = np.zeros((size, size))
    f = np.zeros(size)
    gauss = [(0.5 - math.sqrt(15) / 10, 5 / 18), (0.5, 8 / 18), (0.5 + math.sqrt(15) / 10, 5 / 18)]
    for e in range(nodes.size - 1):
        z0, h = nodes[e], nodes[e + 1] - nodes[e]
        bend = ei / h**3 * np.array([[12, 6 * h, -12, 6 * h], [6 * h, 4 * h * h, -6 * h, 2 * h * h],
                                     [-12, -6 * h, 12, -6 * h], [6 * h, 2 * h * h, -6 * h, 4 * h * h]])
        geo = np.zeros((4, 4))
        for xi, weight in gauss:
            slope = np.array([-6 * xi + 6 * xi**2, h * (1 - 4 * xi + 3 * xi**2),
                              6 * xi - 6 * xi**2, h * (-2 * xi + 3 * xi**2)]) / h
            geo += weight * h * (bottom + q * (z0 + xi * h)) * np.outer(slope, slope)
        dofs = [2 * e, 2 * e + 1, 2 * e + 2, 2 * e + 3]
        k[np.ix_(dofs, dofs)] += bend + geo
        f[dofs] += load * h / 2 * np.array([1, h / 6, 1, -h / 6])
    # y(0) = 0 and y(L) = X; rotations are free (pinned flex joints)
    fixed = {0: 0.0, size - 2: offset}
    free = [i for i in range(size) if i not in fixed]
    for i, value in fixed.items():
        f -= k[:, i] * value
    u = np.linalg.solve(k[np.ix_(free, free)], f[free])
    return u[0]  # rotation at z = 0


def test_solver_refuses_a_call_without_a_tension_model():
    args = dict(length_m=LENGTH, top_offset_m=OFFSET, tension_n=4.0e6, ei_nm2=EI,
                current_load_n_per_m=LOAD)
    with pytest.raises(ValueError, match="bottom_tension_n.*constant_tension=True"):
        solve_static_response(**args)
    with pytest.raises(ValueError, match="not both"):
        solve_static_response(**args, bottom_tension_n=1.5e6, constant_tension=True)
    constant = solve_static_response(**args, constant_tension=True)
    varying = solve_static_response(**args, bottom_tension_n=1.5e6)
    assert constant.tension_model == "constant" and not constant.lower_angle_conservative
    assert CONSTANT_TENSION_NOTE in constant.notes and "not conservative" in CONSTANT_TENSION_NOTE
    assert varying.tension_model == "varying" and varying.lower_angle_conservative
    assert CONSTANT_TENSION_NOTE not in varying.notes


def test_envelope_refuses_a_call_without_a_tension_model():
    args = dict(section=RiserSection(0.5334, 0.0254), water_depth_m=1500.0, length_m=1500.0,
                tension_n=3.0e6, criteria=EnvelopeCriteria(2.0, 4.0, 0.67), offsets_pct=[1.0],
                current_speeds_mps=[0.5], seastates=[SeaState(0.0, 1.0)])
    with pytest.raises(ValueError, match="bottom_tension_n"):
        compute_operating_envelope(**args)
    constant = compute_operating_envelope(**args, constant_tension=True)
    assert constant.tension_model == "constant" and CONSTANT_TENSION_NOTE in constant.notes
    varying = compute_operating_envelope(**args, bottom_tension_n=0.6e6)
    assert varying.tension_model == "varying" and CONSTANT_TENSION_NOTE not in varying.notes


def test_west_africa_lower_angle_against_three_independent_values(west_africa):
    top, bottom = west_africa["top"], west_africa["bottom"]
    r = solve_static_response(length_m=LENGTH, top_offset_m=OFFSET, tension_n=top, ei_nm2=EI,
                              current_load_n_per_m=LOAD, bottom_tension_n=bottom)
    # 1. String formula of #4860: C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb); angle C/Tb.
    q = (top - bottom) / LENGTH
    log = math.log(top / bottom)
    c = (OFFSET + LOAD * (LENGTH / q - bottom * log / q**2)) * q / log
    assert math.degrees(c / bottom) == pytest.approx(7.16, abs=0.01)
    # the beam carries a pinned-end bending layer that the string has not: 1.5 % lower
    assert r.angle_lower_deg == pytest.approx(math.degrees(c / bottom), rel=0.02)
    assert r.angle_lower_deg < math.degrees(c / bottom)
    # 2. Beam solution quoted in #4860 (scipy solve_bvp): 7.05 deg.
    assert r.angle_lower_deg == pytest.approx(7.05, abs=0.005)
    # 3. Hermite-cubic finite elements, written above.
    fe = _hermite_fe_lower_angle(LENGTH, OFFSET, top, bottom, EI, LOAD)
    assert r.angle_lower_rad == pytest.approx(fe, rel=1e-4)
    # The constant mid-length tension of the tool before #4860 gave 3.42 deg.
    constant = solve_static_response(length_m=LENGTH, top_offset_m=OFFSET, tension_n=west_africa["mean"],
                                     ei_nm2=EI, current_load_n_per_m=LOAD, constant_tension=True)
    assert constant.angle_lower_deg == pytest.approx(3.42, abs=0.005)
    assert r.angle_lower_deg / constant.angle_lower_deg > 2.0


def test_fleet_static_response_uses_the_varying_tension(west_africa):
    out = west_africa["tools"].static_response(west_africa["inputs"])
    assert out["lower_angle_deg"] == pytest.approx(7.05, abs=0.005)
    assert out["lower_angle_constant_tension_deg"] == pytest.approx(3.42, abs=0.005)
    assert out["utilisation"] == pytest.approx(out["lower_angle_deg"] / 2.0, rel=1e-12)
    assert out["status"] == "fail" and out["small_angle_exceeded"] is False
    # comparator: string formula with pinned-end layers, within 0.1 %
    assert out["comparator_error"] < 1e-3


def test_fleet_envelope_and_drift_off_pass_the_bottom_tension(west_africa):
    out = west_africa["tools"].operating_envelope(west_africa["inputs"])
    assert out["flexjoint_utilisation"] == pytest.approx(7.0508 / 2.0, rel=1e-4)
    assert out["comparator_error"] < 1e-3


def test_thick_end_layer_case_matches_the_finite_element_beam(west_africa):
    """449.9 m, bare joints, Gulf of America 10-yr: the fleet case where the string
    formula with a first-order end layer differs most from the tool (about 6.8 %).
    The finite-element beam agrees with the tool; the comparator is the weak side."""
    tools = west_africa["tools"]
    sys.path.insert(0, str(ROOT / "scripts/riser_capability"))
    try:
        run = importlib.import_module("fleet_brute_force.run")
        matrix = importlib.import_module("fleet_brute_force.matrix")
    finally:
        sys.path.remove(str(ROOT / "scripts/riser_capability"))
    case = next(c for c in matrix.build_cases()
                if c["case_id"] == "R317-MDR-449.9m-goa_10yr-mud1200-foam0-uniform")
    out = tools.static_response(run.tool_inputs(case))
    b, c = tools.drilling_basis(run.tool_inputs(case)), tools.constants()
    depth = case["water_depth_m"]
    offset = 0.01 * run.tool_inputs(case)["offset_pct"] * depth
    load = 0.5 * c["seawater_density_kg_m3"] * c["drag_coefficient"] * b["foam_od"] * b["speed"] ** 2
    fe = _hermite_fe_lower_angle(depth, offset, b["top_kn"] * 1000, b["bottom_kn"] * 1000,
                                 b["tube"]["ei_nm2"], load)
    assert math.radians(out["lower_angle_deg"]) == pytest.approx(fe, rel=1e-4)
    assert out["comparator_error"] > 0.05


def test_results_above_ten_degrees_carry_the_small_angle_flag():
    # 20 m offset on 500 m with 0.4 MN at the lower flex joint: about 13 deg.
    r = solve_static_response(length_m=500.0, top_offset_m=20.0, tension_n=2.0e6, ei_nm2=EI,
                              current_load_n_per_m=300.0, bottom_tension_n=0.4e6)
    assert SMALL_ANGLE_LIMIT_DEG == 10.0
    assert abs(r.angle_lower_deg) > 10.0 and r.small_angle_exceeded
    assert any("small-angle limit" in note for note in r.notes)
    env = compute_operating_envelope(
        section=RiserSection(0.5334, 0.0254), water_depth_m=500.0, length_m=500.0, tension_n=2.0e6,
        bottom_tension_n=0.4e6, criteria=EnvelopeCriteria(2.0, 4.0, 0.67), offsets_pct=[0.0, 10.0],
        current_speeds_mps=[0.0], seastates=[SeaState(0.0, 1.0)])
    assert env.small_angle_exceeded.tolist() == [[False], [True]]
    assert any("small-angle limit" in note for note in env.notes)
