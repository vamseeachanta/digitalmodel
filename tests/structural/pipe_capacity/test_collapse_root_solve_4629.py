"""API_TR_5C3 collapse required wall: root solve inside the trial grid (#4629).

The search interpolated D/t linearly between trials against a convex collapse
curve, which returns a wall thinner than required. Hand case: OD 10.75 in, nominal
wall 0.5 in, SMYS 80,000 psi, P_o = 3,000 psi. The transition regime governs (#4634):
80,000*(1.997535/x - 0.0434017) = 3,000 gives x = D/t = 24.6909 and a required wall
of 0.43538 in. (The elastic formula, used at every D/t before #4634, gave 0.41854 in.)

The fix keeps the trial grid to bracket the root (and for the #4626 edges), then
bisects P_collapse(D/t) = P_o inside the bracketing pair and returns the thicker end of the
final bracket, so the wall is never below the exact root.

The external_pressure argument now sets the target when given; without it the
load case's ExternalPressure is used, as before.
"""

import importlib
import math

import pytest

from .collapse_oracle import SMYS, collapse_psi as _collapse_pressure, exact_wall

MODULES = [
    "digitalmodel.asset_integrity.custom.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.common.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.custom.PipeCapacity",
]
C_OD = 10.75
C_T0 = 0.5


def _exact_wall(p_o):
    return exact_wall(C_OD, p_o)


def _collapse(module_name, p_o):
    cfg = {
        "Outer_Pipe": {"Geometry": {"Nominal_OD": C_OD, "Nominal_ID": C_OD - 2 * C_T0,
                                    "Design_WT": C_T0},
                       "Material": {"SMYS": SMYS}},
        "Design": [{"InternalPressure": {"Outer_Pipe": 0.0},
                    "ExternalPressure": {"Outer_Pipe": p_o}}],
    }
    return importlib.import_module(module_name).API_TR_5C3(cfg, "Outer_Pipe", 0)


def test_hand_case():
    assert _exact_wall(3000.0) == pytest.approx(0.43538, abs=5e-6)
    assert _collapse_pressure(C_OD / _exact_wall(3000.0)) == pytest.approx(3000.0, rel=1e-12)


@pytest.mark.parametrize("module_name", MODULES)
def test_3000_psi_is_the_exact_root_on_the_conservative_side(module_name):
    wall = _collapse(module_name, 3000.0).get_collapse_minimum_thickness()
    exact = _exact_wall(3000.0)
    # The oracle coefficients are rounded, so both sides carry a 1e-9 allowance.
    assert exact * (1 - 1e-9) <= wall <= exact * (1 + 1e-9)
    # The thicker end of the bracket is returned: the module's own capacity holds.
    assert _collapse(module_name, 3000.0).get_collapse_pressure(wall) >= 3000.0
    assert wall == pytest.approx(0.43538, abs=5e-6)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("p_o", [50.0, 500.0, 3000.0, 5000.0, 7000.0])
def test_in_grid_results_never_fall_below_the_exact_root(module_name, p_o):
    wall = _collapse(module_name, p_o).get_collapse_minimum_thickness()
    exact = _exact_wall(p_o)
    assert exact * (1 - 1e-9) <= wall <= exact * (1 + 1e-9)
    assert _collapse(module_name, p_o).get_collapse_pressure(wall) >= p_o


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
