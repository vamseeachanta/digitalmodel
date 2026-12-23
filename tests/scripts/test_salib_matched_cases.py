"""Matched sensitivity cases for the SALib pilot (#5770).

SALib is compared with a closed form or with an exact Morris-grid enumeration
on every case. Only the fatigue case also runs digitalmodel on the same input. The
whole module is skipped when SALib is absent (optional, not a dependency).
SALib 1.5.1 is the release that installs beside digitalmodel's numpy<2 pin;
1.6.0 requires numpy>=2.

Hand checks pinned below (unit-range Morris grid, p = 4, Delta = 2/3):
- Ishigami mu*_2: grid x2 in {-pi, -pi/3, pi/3, pi}, sin^2 = {0, 3/4, 3/4, 0};
  both grid pairs change a sin^2 x2 by 7 * 3/4 = 5.25, so mu*_2 = 5.25 / (2/3)
  = 7.875 exactly.
- g-function mu*_1 (a_1 = 0): |4x - 2| changes by 4/3 on both grid pairs;
  grid mean of |4x - 2| is 4/3, so mu*_1 = (4/3) / (2/3) * (7/6)
  * (35/33) * (31/30) * (301/300)^4 = 2.591506 (keep the fractions).
- Fatigue limit state, m = 3, COV 0.1 on S and A: s^2 = ln 1.01 for both, so
  S_stress = 9 s^2 / (10 s^2) = 0.9 and S_sn = 0.1.
"""

import importlib.util
import math
import sys
from pathlib import Path

import numpy as np
import pytest

pytest.importorskip("SALib")

_PILOT = (
    Path(__file__).resolve().parents[2]
    / "scripts"
    / "oss_pilots"
    / "salib_matched_cases.py"
)
_spec = importlib.util.spec_from_file_location("salib_matched_cases", _PILOT)
mc = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = mc  # dataclasses resolve the module by name
_spec.loader.exec_module(mc)

# SALib 1.5.1 calls pd.unique on a list; pandas 2.2 warns (errors in this repo).
pytestmark = pytest.mark.filterwarnings("ignore:unique with argument:FutureWarning")


# --- closed forms -------------------------------------------------------------


def test_ishigami_closed_form_matches_published_values():
    s1, st = mc.ishigami_indices()
    assert s1 == pytest.approx((0.3139, 0.4424, 0.0), abs=1e-4)
    assert st == pytest.approx((0.5576, 0.4424, 0.2437), abs=1e-4)


def test_g_function_closed_form():
    s1, st = mc.g_function_indices()
    assert s1[:4] == pytest.approx((0.7162, 0.1790, 0.0237, 0.0072), abs=1e-4)
    assert st[:4] == pytest.approx((0.7871, 0.2422, 0.0343, 0.0105), abs=1e-4)
    from SALib.test_functions import Sobol_G

    a = np.array(mc.G_A)
    assert s1 == pytest.approx(Sobol_G.sensitivity_index(a), rel=1e-12)
    assert st == pytest.approx(Sobol_G.total_sensitivity_index(a), rel=1e-12)


def test_fatigue_closed_form():
    assert mc.fatigue_indices(3.0, 0.1, 0.1) == pytest.approx((0.9, 0.1), abs=1e-12)


def test_morris_grid_hand_values():
    ish = mc.morris_grid_mu_star(mc.ishigami, mc.ISHIGAMI_BOUNDS)
    assert ish[1] == pytest.approx(7.875, abs=1e-12)
    g = mc.morris_grid_mu_star(mc.g_function, mc.G_BOUNDS)
    hand = (
        2.0
        * (7 / 6)
        * ((4 / 3 + 4.5) / 5.5)
        * ((4 / 3 + 9) / 10)
        * ((4 / 3 + 99) / 100) ** 4
    )
    assert g[0] == pytest.approx(hand, rel=1e-12)
    assert g[0] == pytest.approx(12468774084319 / 4811400000000, rel=1e-12)
    assert g[0] == pytest.approx(2.591506, abs=1e-6)


# --- SALib against the closed forms --------------------------------------------


@pytest.mark.parametrize(
    "func, bounds, indices, tol",
    [
        (mc.ishigami, mc.ISHIGAMI_BOUNDS, mc.ishigami_indices, 0.005),
        (mc.g_function, mc.G_BOUNDS, mc.g_function_indices, 0.002),
    ],
    ids=["ishigami", "g-function"],
)
def test_salib_sobol_matches_closed_form(func, bounds, indices, tol):
    s1, st = indices()
    e1, et, n = mc.salib_sobol(func, bounds, 2**13, seed=1)
    assert n == 2**13 * (len(bounds) + 2)
    assert e1 == pytest.approx(s1, abs=tol)
    assert et == pytest.approx(st, abs=tol)


@pytest.mark.parametrize(
    "func, bounds",
    [(mc.ishigami, mc.ISHIGAMI_BOUNDS), (mc.g_function, mc.G_BOUNDS)],
    ids=["ishigami", "g-function"],
)
def test_salib_morris_matches_grid_population(func, bounds):
    exact = mc.morris_grid_mu_star(func, bounds)
    mu, _ = mc.salib_morris(func, bounds, trajectories=5000, seed=1)
    assert mu == pytest.approx(exact, rel=0.05)


def test_morris_ranks_g_function_like_total_index():
    mu, _ = mc.salib_morris(mc.g_function, mc.G_BOUNDS, trajectories=500, seed=1)
    _, st = mc.g_function_indices()
    assert list(np.argsort(-mu)[:4]) == list(np.argsort(-st)[:4]) == [0, 1, 2, 3]


def test_morris_p4_does_not_reproduce_ishigami_total_ranking():
    # Documented limitation: on the p = 4 grid mu*_2 = 7.875 > mu*_1 = 7.704,
    # while ST_1 = 0.5576 > ST_2 = 0.4424. Morris screens; it does not rank like ST.
    exact = mc.morris_grid_mu_star(mc.ishigami, mc.ISHIGAMI_BOUNDS)
    _, st = mc.ishigami_indices()
    assert exact[1] > exact[0] and st[0] > st[1]
    assert exact[0] == pytest.approx(7.7041, abs=1e-4)
    assert exact[2] == pytest.approx(6.2488, abs=1e-4)


# --- digitalmodel against the same closed form -----------------------------------


def test_salib_reproduces_fatigue_closed_form():
    case = mc.fatigue_case()
    e1, et, _ = mc.salib_fatigue_sobol(case, 2**12, seed=1)
    assert e1 == pytest.approx((0.9, 0.1), abs=0.002)
    assert et == pytest.approx((0.9, 0.1), abs=0.002)


def test_digitalmodel_jansen_converges_to_fatigue_closed_form():
    # Monte Carlo Jansen variant: SD of S_sn is 0.016524 at n = 5000 and
    # 0.005430 at n = 50000 (seeds 0-19), so 0.02 is 3.68 SD.
    case = mc.fatigue_case()
    est, n_eval = mc.digitalmodel_fatigue_sobol(case, 50_000, seed=1)
    assert n_eval == 200_000
    assert est == pytest.approx((0.9, 0.1), abs=0.02)


def test_matched_table_rows():
    rows = mc.matched_table(sobol_n=2**10, morris_r=100)
    assert len(rows) == 9
    assert all(math.isfinite(r.max_abs_error) for r in rows)
    tools = [r.tool for r in rows if r.case == "fatigue limit state"]
    assert tools == ["digitalmodel Jansen variant", "SALib sobol", "SALib sobol"]


@pytest.mark.parametrize(
    "n, dm_sd, salib_sd, dm_rmse, salib_rmse",
    [
        (4096, 0.01320980, 0.00017861, 0.01388699, 0.00018032),
        (5000, 0.01652354, 0.00038907, 0.01657445, 0.00039061),
    ],
)
def test_equal_cost_spread_seeds_0_to_19(n, dm_sd, salib_sd, dm_rmse, salib_rmse):
    # Report Table 3: both methods use 4n evaluations; population SD, seeds 0-19.
    case = mc.fatigue_case()
    dm = [mc.digitalmodel_fatigue_sobol(case, n, s) for s in range(20)]
    sa = [mc.salib_fatigue_sobol(case, n, s) for s in range(20)]
    assert dm[0][1] == sa[0][2] == 4 * n
    x = np.array([r[0][1] for r in dm])
    y = np.array([r[0][1] for r in sa])
    assert x.std() == pytest.approx(dm_sd, abs=1e-8)
    assert y.std() == pytest.approx(salib_sd, abs=1e-8)
    assert np.sqrt(np.mean((x - 0.1) ** 2)) == pytest.approx(dm_rmse, abs=1e-8)
    assert np.sqrt(np.mean((y - 0.1) ** 2)) == pytest.approx(salib_rmse, abs=1e-8)
    assert x.std() / y.std() > 40
