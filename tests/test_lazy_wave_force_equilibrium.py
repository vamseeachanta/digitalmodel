"""First-principles hang-off force checks for issue #2044."""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis.catenary.lazy_wave import (
    LazyWaveConfiguration,
    LazyWaveSolver,
)

from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import (
    lazyWaveCatenaryEquation,
)


@pytest.fixture
def legacy_inputs():
    return {
        "HangOff": {"q": 30.0, "d": 100.0},
        "HogBendAboveSeabed": 50.0,
        "SagBendElevationAboveSeabed": 20.0,
        "WeightPerUnitLengthWithOutBuoyancy": 100.0,
        "WeightPerUnitLengthWithBuoyancy": -50.0,
    }


def test_legacy_hangoff_force_balances_suspended_weight(legacy_inputs):
    result = lazyWaveCatenaryEquation(legacy_inputs)
    # At 30 degrees from vertical the vertex radius equals the 100 m drop.
    suspended_length = 100.0 * math.sqrt(3.0)
    assert result["HangOff"]["S"] == pytest.approx(suspended_length)
    assert result["Summary"]["Fh"] == pytest.approx(10000.0)
    assert result["Summary"]["Fv"] == pytest.approx(100.0 * suspended_length)
    assert result["BuoyancyToHog"]["BendRadius"] == pytest.approx(200.0)


@pytest.mark.parametrize("buoyed_weight", [50.0, 0.0, math.nan, -math.inf])
def test_legacy_hog_requires_finite_net_upward_weight(legacy_inputs, buoyed_weight):
    legacy_inputs["WeightPerUnitLengthWithBuoyancy"] = buoyed_weight
    with pytest.raises(ValueError, match="buoyed section"):
        lazyWaveCatenaryEquation(legacy_inputs)


REFERENCE_CASES = yaml.safe_load(
    (Path(__file__).parent / "fixtures/test_vectors/mooring_risers/lazy_wave_reference_cases.yaml")
    .read_text()
)["cases"]


@pytest.mark.parametrize("case", REFERENCE_CASES, ids=lambda case: case["id"])
def test_hangoff_force_triangle_recovers_declination(case):
    """The hang-off force triangle reproduces the input angle from vertical."""
    result = LazyWaveSolver().solve(LazyWaveConfiguration(**case["inputs"]))
    angle = math.degrees(math.atan(result.horizontal_force / result.vertical_force))
    assert math.isclose(angle, case["inputs"]["hangoff_angle"], rel_tol=1e-9)


@pytest.mark.parametrize("case", REFERENCE_CASES, ids=lambda case: case["id"])
def test_hangoff_vertical_force_balances_suspended_weight(case):
    """Vertical equilibrium uses the fixture's independently retained length."""
    result = LazyWaveSolver().solve(LazyWaveConfiguration(**case["inputs"]))
    expected = case["inputs"]["weight_without_buoyancy"] * case["expected"]["hangoff_S"]
    assert math.isclose(result.vertical_force, expected, rel_tol=1e-12)
    assert math.isclose(result.summary["Fv"], expected, rel_tol=1e-12)


@pytest.mark.parametrize("case", REFERENCE_CASES, ids=lambda case: case["id"])
def test_hangoff_total_tension_matches_catenary_and_force_triangle(case):
    """Total tension satisfies both the catenary identity and force magnitude."""
    result = LazyWaveSolver().solve(LazyWaveConfiguration(**case["inputs"]))
    expected = case["inputs"]["weight_without_buoyancy"] * (
        case["expected"]["hangoff_bend_radius"] + case["expected"]["hangoff_d"]
    )
    assert math.isclose(result.total_tension, expected, rel_tol=1e-9)
    assert math.isclose(
        result.total_tension, math.hypot(result.horizontal_force, result.vertical_force),
        rel_tol=1e-9,
    )
    assert math.isclose(result.summary["T"], expected, rel_tol=1e-9)


@pytest.mark.parametrize("case", REFERENCE_CASES, ids=lambda case: case["id"])
def test_reference_vertical_force_is_recomputed_from_weight_and_length(case):
    """The corrected reference force is the suspended weight under issue #2044."""
    expected = case["inputs"]["weight_without_buoyancy"] * case["expected"]["hangoff_S"]
    assert math.isclose(case["expected"]["Fv"], expected, rel_tol=1e-12)
