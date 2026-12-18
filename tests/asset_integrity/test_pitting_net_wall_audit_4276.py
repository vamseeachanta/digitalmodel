"""Future-condition pit strength on the synthetic workflow formula anchor."""

import math

import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment import pitting
from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
    FFSComponent,
    assess_component,
)
from .test_pitting_workflow import pitting_cfg


def _assess(route, fca, *, mixed_depth=False, uniform_wall=None):
    cfg = pitting_cfg()
    block = cfg["pitting_assessment"]
    block["fca_in"] = fca
    if mixed_depth:
        # Keep one pit deeper than the others so its wall, not the mean, governs.
        block["grid"][1][1] = 0.280
    if uniform_wall is not None:
        block["grid"] = [[uniform_wall if wall == 0.3 else wall for wall in row]
                         for row in block["grid"]]
    if route == "workflow":
        result = pitting.router(cfg)[cfg["basename"]]
        return result["level2"], result["decision"]["verdict"]

    grid = pd.DataFrame(block["grid"])
    args = {k: block[k] for k in ("nominal_od_in", "nominal_wt_in", "t_min_in", "fca_in")}
    if route == "level2":
        char = pitting.characterize_pit_field(grid, block["nominal_wt_in"])
        return pitting.assess_pitting_level2_equivalent_lta(char, **args), None
    if route == "direct":
        result = pitting.assess_pitting(grid, **args)
        return result["level2"], None

    # Solve the existing B31.8 fixture relation for the pressure giving t_min=0.350 in.
    smys = 52_000.0
    component = FFSComponent(
        component_id=block["component_id"], design_code="B31.8",
        nominal_od_in=block["nominal_od_in"], nominal_wt_in=block["nominal_wt_in"],
        design_pressure_psi=block["t_min_in"] * 2 * smys * 0.72 / block["nominal_od_in"],
        smys_psi=smys, fca_in=fca,
    )
    result = assess_component(component, grid)
    assert result.assessment_type == "PITTING"
    return result.level2, result.verdict


@pytest.fixture(params=["level2", "direct", "coordinator", "workflow"])
def route(request):
    return request.param


@pytest.mark.parametrize("fca,rsf", [(0.000, 0.956992), (0.020, 0.936845)])
def test_strength_uses_mean_net_wall(route, fca, rsf):
    l2, _ = _assess(route, fca)
    assert l2["rsf"] == pytest.approx(rsf, abs=0.5e-6)
    lta = l2["equivalent_lta"]
    assert lta["effective_thickness_in"] == pytest.approx(0.300 - fca)
    assert lta["effective_depth_in"] == pytest.approx(0.500 - (0.300 - fca))


@pytest.mark.parametrize("fca,mixed_depth", [(0.310, False), (0.300, False), (0.280, True)])
def test_consumed_deepest_ligament_has_no_strength(route, fca, mixed_depth):
    l2, decision = _assess(route, fca, mixed_depth=mixed_depth)
    if route == "workflow":
        assert l2["rsf"] is None
        assert l2["verdict"] == "not evaluated"
    else:
        assert math.isnan(l2["rsf"])
        assert l2["verdict"] == "NOT_EVALUATED"
        assert math.isnan(l2["folias_factor"])
        assert l2["equivalent_lta"] is None
    assert "deepest ligament" in l2["assessment_basis"].lower()
    if route in ("coordinator", "workflow"):
        assert decision == "ESCALATE"


def test_ligament_just_above_zero_retains_strength_estimate(route):
    fca = 0.300 - 1e-6
    l2, _ = _assess(route, fca)
    assert l2["equivalent_lta"]["effective_thickness_in"] == 0.300 - fca
    assert 0 < l2["rsf"] < 0.9


def test_ligament_equal_to_fca_after_unit_conversion_is_consumed(route):
    # 7.62 mm is exactly 0.300 in, but the conversion lands one step above it.
    assert 7.62 / 25.4 > 0.300
    l2, _ = _assess(route, 0.300, uniform_wall=7.62 / 25.4)
    assert l2["verdict"].upper().replace(" ", "_") == "NOT_EVALUATED"
    assert "deepest ligament" in l2["assessment_basis"].lower()


def test_mean_wall_never_rounds_below_deepest_reading():
    grid = pd.DataFrame([[0.270] * 20 + [0.500] * 20])
    char = pitting.characterize_pit_field(grid, 0.500)
    mean, deepest = pitting._net_pit_walls(char, 0.270 - 1e-6)
    assert mean >= deepest > 0


@pytest.mark.parametrize("fca", [-0.020, math.nan, math.inf, -math.inf, False, True])
def test_invalid_fca_rejected(route, fca):
    with pytest.raises(ValueError, match="fca_in"):
        _assess(route, fca)
