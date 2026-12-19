"""API_TR_5C3 selects the collapse regime by D/t (#4634).

The elastic formula was used at every D/t. It applies only above the
transition/elastic limit (D/t 31.0 at 80 ksi) and overstates collapse resistance
below it. Expected values are the independent hand-check pack on the issue, at
SMYS 80,000 psi unless stated.
"""

import importlib

import pytest

from .collapse_oracle import X_PLASTIC, X_TRANSITION, X_YIELD, collapse_psi, exact_wall

MODULES = [
    "digitalmodel.asset_integrity.custom.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.common.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.custom.PipeCapacity",
]


def _api(module_name, od=10.0, wall=1.0, p_o=0.0, smys=80_000.0):
    cfg = {
        "Outer_Pipe": {
            "Geometry": {"Nominal_OD": od, "Nominal_ID": od - 2 * wall, "Design_WT": wall},
            "Material": {"SMYS": smys},
        },
        "Design": [{"InternalPressure": {"Outer_Pipe": 0.0},
                    "ExternalPressure": {"Outer_Pipe": p_o}}],
    }
    return importlib.import_module(module_name).API_TR_5C3(cfg, "Outer_Pipe", 0)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize(
    "d_over_t, regime, psi",
    [
        (10.0, "yield", 14_400.00),
        (18.0, "plastic", 6_354.91),
        (26.0, "transition", 2_674.13),
        (40.0, "elastic", 771.70),
        (30.9, "transition", 1_699.48),
        (31.1, "elastic", 1_666.26),
    ],
)
def test_hand_values_per_regime(module_name, d_over_t, regime, psi):
    api = _api(module_name, od=d_over_t, wall=1.0)
    assert api.get_collapse_regime() == regime
    assert api.get_collapse_pressure() == pytest.approx(psi, abs=0.006)


@pytest.mark.parametrize("module_name", MODULES)
def test_riser_21_x_0875_in_is_transition_not_elastic(module_name):
    """D/t 24. The elastic formula gave 3,698 psi, 16 % above this value."""
    api = _api(module_name, od=21.0, wall=0.875)
    assert api.get_collapse_regime() == "transition"
    assert api.get_collapse_pressure() == pytest.approx(3_186.32, abs=0.006)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize(
    "limit, psi", [(X_YIELD, 11_060.74), (X_PLASTIC, 3_639.27), (X_TRANSITION, 1_680.09)]
)
def test_pressure_is_continuous_across_each_limit(module_name, limit, psi):
    below = _api(module_name, od=limit - 1e-3)
    above = _api(module_name, od=limit + 1e-3)
    assert below.get_collapse_regime() != above.get_collapse_regime()
    assert below.get_collapse_pressure() == pytest.approx(psi, rel=5e-4)
    assert above.get_collapse_pressure() == pytest.approx(psi, rel=5e-4)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize(
    "smys, limits", [(55_000.0, (14.81, 25.01, 37.21)), (110_000.0, (12.44, 20.41, 26.22))]
)
def test_regime_limits_depend_on_yield(module_name, smys, limits):
    order = ["yield", "plastic", "transition", "elastic"]
    for limit, below, above in zip(limits, order, order[1:]):
        assert _api(module_name, od=limit - 0.02, smys=smys).get_collapse_regime() == below
        assert _api(module_name, od=limit + 0.02, smys=smys).get_collapse_regime() == above


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("p_o", [1_000.0, 2_500.0, 5_000.0, 12_000.0])
def test_minimum_wall_solves_the_governing_regime(module_name, p_o):
    """One target per regime; the returned wall resists p_o and is the exact root."""
    wall = _api(module_name, od=10.75, wall=1.0, p_o=p_o).get_collapse_minimum_thickness()
    assert wall == pytest.approx(exact_wall(10.75, p_o), rel=1e-8)
    assert collapse_psi(10.75 / wall) == pytest.approx(p_o, rel=1e-6)


@pytest.mark.parametrize("module_name", MODULES)
def test_search_never_tries_a_wall_thicker_than_a_solid_bar(module_name):
    """Nominal D/t 3: the trials start at D/t 2, where yield collapse peaks."""
    api = _api(module_name, od=3.0, wall=1.0, p_o=14_400.0)
    assert 3.0 / api.get_collapse_minimum_thickness() == pytest.approx(10.0, rel=1e-8)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("smys", [0.0, -1.0, float("nan"), float("inf")])
def test_invalid_yield_is_refused(module_name, smys):
    with pytest.raises(ValueError, match="SMYS must be finite and positive"):
        _api(module_name, smys=smys).get_collapse_pressure()
