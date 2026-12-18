"""API_TR_5C3 collapse required wall: root solve inside the trial grid (#4629).

The search interpolated D/t linearly between trials against the convex collapse
curve Pe = 46.95e6/(x*(x-1)^2), x = D/t, which returns a wall thinner than required.
Hand case: OD 10.75 in, nominal wall 0.5 in, P_o = 3,000 psi. Solving Pe(x) = 3,000
gives x = 25.6844 and a required wall of 0.41854 in; linear interpolation over the
trials returned 0.40674 in (2.8 % thin).

The fix keeps the trial grid to bracket the root (and for the #4626 edges), then
bisects Pe(D/t) = P_o inside the bracketing pair and returns the thicker end of the
final bracket, so the wall is never below the exact root.

The external_pressure argument now sets the target when given; without it the
load case's ExternalPressure is used, as before.
"""

import importlib
import math

import pytest

MODULES = [
    "digitalmodel.asset_integrity.custom.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.common.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.custom.PipeCapacity",
]
C_OD = 10.75
C_T0 = 0.5


def _collapse_pressure(d_over_t):
    return 46.95e6 / (d_over_t * (d_over_t - 1) ** 2)


def _exact_wall(p_o):
    lo, hi = 1.0001, 1000.0
    for _ in range(300):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if _collapse_pressure(mid) > p_o else (lo, mid)
    return C_OD / ((lo + hi) / 2)


def _collapse(module_name, p_o):
    cfg = {
        "Outer_Pipe": {"Geometry": {"Nominal_OD": C_OD, "Nominal_ID": C_OD - 2 * C_T0,
                                    "Design_WT": C_T0}},
        "Design": [{"InternalPressure": {"Outer_Pipe": 0.0},
                    "ExternalPressure": {"Outer_Pipe": p_o}}],
    }
    return importlib.import_module(module_name).API_TR_5C3(cfg, "Outer_Pipe", 0)


def test_hand_case():
    assert _exact_wall(3000.0) == pytest.approx(0.41854, abs=5e-6)
    assert _collapse_pressure(C_OD / _exact_wall(3000.0)) == pytest.approx(3000.0, rel=1e-12)


@pytest.mark.parametrize("module_name", MODULES)
def test_3000_psi_is_the_exact_root_on_the_conservative_side(module_name):
    wall = _collapse(module_name, 3000.0).get_collapse_minimum_thickness()
    exact = _exact_wall(3000.0)
    # Never below the exact root beyond float rounding (1e-12); was 0.40674 in, 2.8 % thin.
    assert exact * (1 - 1e-12) <= wall <= exact * (1 + 1e-9)
    assert _collapse_pressure(C_OD / wall) >= 3000.0
    assert wall == pytest.approx(0.41854, abs=5e-6)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("p_o", [50.0, 500.0, 3000.0, 9000.0, 10600.0])
def test_in_grid_results_never_fall_below_the_exact_root(module_name, p_o):
    wall = _collapse(module_name, p_o).get_collapse_minimum_thickness()
    exact = _exact_wall(p_o)
    assert exact * (1 - 1e-12) <= wall <= exact * (1 + 1e-9)
    assert _collapse_pressure(C_OD / wall) >= p_o


@pytest.mark.parametrize("module_name", MODULES)
def test_external_pressure_argument_sets_the_target(module_name):
    api = _collapse(module_name, 2000.0)
    with_argument = api.get_collapse_minimum_thickness(external_pressure=3000.0)
    assert with_argument == pytest.approx(_exact_wall(3000.0), rel=1e-9)
    assert api.P_o == 2000.0  # load-case state restored after the call
    without_argument = api.get_collapse_minimum_thickness()
    assert without_argument == pytest.approx(_exact_wall(2000.0), rel=1e-9)
    assert with_argument > without_argument


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("p_o", [float("nan"), float("inf"), -float("inf")])
def test_nonfinite_load_case_is_rejected_and_state_restored(module_name, p_o):
    api = _collapse(module_name, p_o)
    with pytest.raises(ValueError, match="external pressure must be finite, got"):
        api.get_collapse_minimum_thickness()
    if math.isnan(p_o):
        assert math.isnan(api.P_o)
    else:
        assert api.P_o == p_o
    assert api.d_over_t == C_OD / C_T0


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("p_o", [float("nan"), float("inf"), -float("inf")])
def test_nonfinite_argument_is_rejected_and_state_restored(module_name, p_o):
    api = _collapse(module_name, 2000.0)
    with pytest.raises(ValueError, match="external pressure must be finite, got"):
        api.get_collapse_minimum_thickness(external_pressure=p_o)
    assert api.P_o == 2000.0
    assert api.d_over_t == C_OD / C_T0
    assert api.get_collapse_minimum_thickness() == pytest.approx(
        _exact_wall(2000.0), rel=1e-9
    )


@pytest.mark.parametrize("module_name", MODULES)
def test_external_pressure_argument_above_ceiling_restores_load_case(module_name):
    api = _collapse(module_name, 2000.0)
    with pytest.raises(ValueError, match="above the search ceiling"):
        api.get_collapse_minimum_thickness(external_pressure=15000.0)
    assert api.P_o == 2000.0
    assert api.d_over_t == C_OD / C_T0


@pytest.mark.parametrize("module_name", MODULES)
def test_nonfinite_wall_is_rejected_and_load_case_restored(module_name):
    api = _collapse(module_name, 2000.0)
    api.t = float("nan")
    with pytest.raises(ValueError, match="wall thickness must be finite"):
        api.get_collapse_minimum_thickness(external_pressure=3000.0)
    assert api.P_o == 2000.0
