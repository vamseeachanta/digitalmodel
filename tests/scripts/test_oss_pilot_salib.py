"""SALib Morris screening pilot (#5770).

SALib itself is checked against the analytic Sobol indices of the Ishigami
function f = sin x1 + a sin^2 x2 + b x3^4 sin x1, x_i ~ U(-pi, pi), a = 7,
b = 0.1 (Ishigami and Homma 1990; Saltelli et al. 2008, Global Sensitivity
Analysis: The Primer, sec. 4.9):
  V1 = (1 + b pi^4/5)^2 / 2, V2 = a^2/8, V13 = b^2 pi^8 (1/18 - 1/50), V = V1 + V2 + V13
  S1 = V1/V = 0.3139, S2 = V2/V = 0.4424, S3 = 0
  ST1 = (V1 + V13)/V = 0.5576, ST2 = 0.4424, ST3 = V13/V = 0.2437
"""

import importlib.util
import math
import sys
from pathlib import Path

import numpy as np
import pytest

_PILOT = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "salib_morris_screen.py"
_spec = importlib.util.spec_from_file_location("salib_morris_screen", _PILOT)
pilot = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pilot  # dataclasses resolve the module by name
_spec.loader.exec_module(pilot)

# SALib 1.5.1 (the release that installs beside numpy<2) calls pd.unique on a
# list; pandas 2.2 warns and the repository turns warnings into errors.
pytestmark = pytest.mark.filterwarnings("ignore:unique with argument:FutureWarning")


def _ishigami_analytic(a=7.0, b=0.1):
    v1 = (1 + b * math.pi**4 / 5) ** 2 / 2
    v2 = a**2 / 8
    v13 = b**2 * math.pi**8 * (1 / 18 - 1 / 50)
    v = v1 + v2 + v13
    return (v1 / v, v2 / v, 0.0), ((v1 + v13) / v, v2 / v, v13 / v)


def test_analytic_indices_match_the_published_values():
    s1, st = _ishigami_analytic()
    assert s1 == pytest.approx((0.3139, 0.4424, 0.0), abs=1e-4)
    assert st == pytest.approx((0.5576, 0.4424, 0.2437), abs=1e-4)


def test_salib_sobol_reproduces_ishigami():
    pytest.importorskip("SALib")
    from SALib.analyze import sobol as sobol_analyze
    from SALib.sample import sobol as sobol_sample
    from SALib.test_functions import Ishigami

    problem = {"num_vars": 3, "names": ["x1", "x2", "x3"], "bounds": [[-np.pi, np.pi]] * 3}
    X = sobol_sample.sample(problem, 1024, seed=1)
    res = sobol_analyze.analyze(problem, Ishigami.evaluate(X), seed=1)
    s1, st = _ishigami_analytic()
    assert res["S1"] == pytest.approx(s1, abs=0.02)
    assert res["ST"] == pytest.approx(st, abs=0.02)


def test_sloshing_screen_ranks_fill_depth_first():
    pytest.importorskip("SALib")
    # One-at-a-time check (first antisymmetric mode, linear theory): fill depth
    # 2 -> 20 m at L = 40 m moves the period 18.14 -> 7.48 s; length 30 -> 50 m
    # at h = 11 m moves it 6.85 -> 10.34 s. Fill depth should rank first.
    effects = pilot.morris_screen(
        pilot.sloshing_first_period, pilot.DEMO_BOUNDS, trajectories=50, seed=1
    )
    assert [e.name for e in effects] == ["fill_depth_m", "length_m"]
    assert all(e.mu_star > 0 for e in effects)
    again = pilot.morris_screen(
        pilot.sloshing_first_period, pilot.DEMO_BOUNDS, trajectories=50, seed=1
    )
    assert [e.mu_star for e in again] == [e.mu_star for e in effects]


def test_a_dummy_input_has_zero_effect():
    pytest.importorskip("SALib")
    bounds = {**pilot.DEMO_BOUNDS, "unused": (0.0, 1.0)}
    effects = {e.name: e for e in pilot.morris_screen(
        pilot.sloshing_first_period, bounds, trajectories=20, seed=3)}
    assert effects["unused"].mu_star == 0.0


@pytest.mark.parametrize("bounds", [{}, {"x": (1.0, 1.0)}, {"x": (0.0, float("nan"))}])
def test_bad_bounds_are_refused(bounds):
    pytest.importorskip("SALib")
    with pytest.raises(ValueError):
        pilot.morris_screen(lambda r: 0.0, bounds, trajectories=4, seed=1)


def test_non_finite_model_output_is_refused():
    pytest.importorskip("SALib")
    with pytest.raises(ValueError, match="non-finite"):
        pilot.morris_screen(lambda r: float("nan"), {"x": (0.0, 1.0)}, trajectories=4, seed=1)
