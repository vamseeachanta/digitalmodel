# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Model-form check of the J-lay flexible-line (natural catenary) result.

``run_jlay`` treats the suspended pipe as a natural catenary: no bending
stiffness. This file solves the stiffened catenary (Euler-Bernoulli beam
under tension and submerged weight, rigid flat seabed) as an independent
numerical reference, and compares ``run_jlay`` against it at equal
horizontal tension H. Rights: equations and solver only, no external data.
It is a model-form check, not physical test data (issue #2765 stays open
for that). Limits and tolerance set: pipelay/docs/jlay-stiffened-catenary-check.md.

Beam equations, arc length s from touchdown, angle theta from horizontal:
EI theta'' = H sin(theta) - (w s + R0) cos(theta), x' = cos, y' = sin.
Touchdown: x = y = theta = theta' = 0 (pipe straight on the seabed, point
reaction R0). Top: y = depth, theta = 90 deg - tower angle (clamp).
Small lambda = sqrt(EI/H) linearises the touchdown layer to
theta = w (s - lambda) / H + (w lambda / H) exp(-s / lambda), so
R0 = -w lambda and the touchdown moves back by lambda; the solver must
reproduce both (test_reference_reproduces_touchdown_layer).
"""

import math
from pathlib import Path

import numpy as np
import pytest
import yaml
from scipy.integrate import solve_bvp

from digitalmodel.pipelay.workflow import run_jlay

ROOT = Path(__file__).resolve().parents[2]

# Tolerance set v1 (24 Dec 2026); see the doc named in the module docstring.
TOP_TENSION_REL = 1e-5
TOUCHDOWN_SHIFT_PER_LAMBDA = 0.1
SMALL_EPS = 0.02
SMALL_EPS_STRAIN_RATIO_MIN = 0.98


def example_settings(depth, angle):
    source = ROOT / "examples/workflows/jlay-pipelay/input.yml"
    settings = yaml.safe_load(source.read_text(encoding="utf-8"))["pipelay"]
    settings.pop("operability")
    settings["config"].update(water_depth_m=depth, tower_angle_deg=angle)
    return settings


def stiffened_catenary(depth, angle_deg, pipe):
    """Solve the stiffened catenary at the natural catenary's H (SI units)."""
    pipe = {k: float(v) for k, v in pipe.items()}  # YAML reads 207.0e9 as text
    d, t, c = (pipe[k] for k in ("outer_diameter", "wall_thickness", "coating_thickness"))
    w = 9.80665 * math.pi / 4 * (
        pipe["steel_density"] * (d*d - (d-2*t)**2)
        + pipe["coating_density"] * ((d+2*c)**2 - d*d)
        - pipe["seawater_density"] * (d+2*c)**2)
    ei = pipe["youngs_modulus"] * math.pi / 64 * (d**4 - (d-2*t)**4)
    theta_top = math.pi / 2 - math.radians(angle_deg)
    u = math.asinh(math.tan(theta_top))
    a = depth / (math.cosh(u) - 1)           # natural catenary, H = w a
    eps = math.sqrt(ei / (w * a)) / a        # lambda / a
    s_nat = math.sinh(u)                     # natural suspended length / a

    # Lengths scaled by a; nodes t in [0, 1]; parameters L (length) and r = R0/H.
    def rhs(tt, y, p):
        length, r = p
        return np.vstack([length*np.cos(y[2]), length*np.sin(y[2]), length*y[3],
                          length*(np.sin(y[2]) - (length*tt + r)*np.cos(y[2])) / eps**2])

    def bc(y0, y1, p):
        return np.array([y0[0], y0[1], y0[2], y0[3], y1[1] - depth/a, y1[2] - theta_top])

    tt = np.linspace(0.0, 1.0, 2001)
    s = s_nat * tt
    guess = np.vstack([np.arcsinh(s), np.sqrt(1 + s*s) - 1, np.arctan(s), 1 / (1 + s*s)])
    sol = solve_bvp(rhs, bc, tt, guess, p=[s_nat + eps, -eps], tol=1e-8, max_nodes=200000)
    assert sol.status == 0, sol.message
    length, r = sol.p
    kappa_max = sol.sol(np.linspace(0.0, 1.0, 20001))[3].max() / a
    return {"w": w, "a": a, "eps": eps, "lam": eps * a,
            "max_strain": d * kappa_max / 2, "R0": r * w * a,
            "suspended_length_m": length * a, "horizontal_offset_m": sol.y[0, -1] * a,
            "top_tension_N": w * a * math.hypot(1.0, length + r)}


def test_reference_reproduces_touchdown_layer():
    """eps = 0.005 case: R0 -> -w lambda and length shift -> lambda (docstring)."""
    pipe = example_settings(3000, 15)["pipe"]
    ref = stiffened_catenary(3000, 15, pipe)
    natural = ref["a"] / math.tan(math.radians(15))  # Tatum 18.2: s = a tan(theta)
    assert ref["eps"] == pytest.approx(0.005, rel=0.01)
    assert ref["R0"] == pytest.approx(-ref["w"] * ref["lam"], rel=0.01)
    assert ref["suspended_length_m"] - natural == pytest.approx(ref["lam"], rel=0.01)


@pytest.mark.parametrize("depth, angle", [(1500, 3), (800, 6), (2000, 10), (3000, 15)])
def test_run_jlay_against_stiffened_catenary(depth, angle):
    """Tension agrees; strain is not under-predicted; touchdown moves by ~lambda.

    run_jlay rounds offset and length to 0.1 m (abs 0.05 m allowed).
    """
    settings = example_settings(depth, angle)
    ref = stiffened_catenary(depth, angle, settings["pipe"])
    settings["config"]["top_tension_kN"] = ref["top_tension_N"] / 1000
    sagbend = run_jlay(settings)["sagbend"]

    assert sagbend["derived_top_tension_kN"] * 1000 == pytest.approx(
        ref["top_tension_N"], rel=TOP_TENSION_REL)
    assert sagbend["sagbend_bending_strain"] >= ref["max_strain"]
    band = TOUCHDOWN_SHIFT_PER_LAMBDA * ref["lam"] + 0.05
    for key in ("suspended_length_m", "horizontal_offset_m"):
        assert ref[key] - sagbend[key] == pytest.approx(ref["lam"], rel=0, abs=band)


@pytest.mark.parametrize("depth, angle, inside", [
    (1500, 3, False), (800, 6, False), (2000, 10, True), (3000, 15, True)])
def test_strain_applicability_limit(depth, angle, inside):
    """Within 2% of the beam result only where eps = lambda/a <= 0.02."""
    settings = example_settings(depth, angle)
    ref = stiffened_catenary(depth, angle, settings["pipe"])
    settings["config"]["top_tension_kN"] = ref["top_tension_N"] / 1000
    ratio = ref["max_strain"] / run_jlay(settings)["sagbend"]["sagbend_bending_strain"]
    assert bool(ref["eps"] <= SMALL_EPS) == inside
    assert bool(ratio >= SMALL_EPS_STRAIN_RATIO_MIN) == inside
