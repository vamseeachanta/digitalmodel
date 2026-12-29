"""A finite water depth is refused unless the placeholder factor is accepted (#4979 PS-04)."""

import math

import pytest

from digitalmodel.hydrodynamics.passing_ship import (
    CalculationConfig,
    EnvironmentalConfig,
    PassingShipCalculator,
    VesselConfig,
    formulations,
)
from digitalmodel.hydrodynamics.passing_ship.workflow import router
from digitalmodel.hydrodynamics.wang_passing_ship import WangVessel, wang_sway

# Midship area 200 x 30 x 12 hull: 30 * 12 * 0.8 = 288 m2.
HULL = {"length": 200.0, "beam": 30.0, "draft": 12.0, "block_coefficient": 2 * 0.8 / 3, "midship_coefficient": 0.8}
SCENARIO = {"separation": 60.0, "stagger": -50.0, "velocity": 3.0}


def _calculator(depth, **calculation):
    return PassingShipCalculator(
        VesselConfig(**HULL),
        VesselConfig(**HULL),
        EnvironmentalConfig(water_depth=depth),
        CalculationConfig(**calculation),
    )


# 14.4 m is h/T = 1.2; 61 m is h/T > 5, where the placeholder returned exactly 1.
@pytest.mark.parametrize("depth", [14.4, 61.0])
def test_finite_depth_is_refused_by_default(depth):
    with pytest.raises(NotImplementedError, match="wang_passing_forces"):
        _calculator(depth).calculate_forces(**SCENARIO)


def test_infinite_depth_matches_wang_far_field():
    """Abeam sway equals the closed form of the kernel for far-apart hulls.

    Integrating by parts twice, the double integral tends to
    (2 L1 / 3)(2 L2 / 3)(-d2/dx2)(y / r^3) at x = 0, which is 3 / y^4 times
    (2 L1 / 3)(2 L2 / 3) for y much larger than L.
    """
    y = 20000.0
    sway = _calculator(None).calculate_forces(y, 0.0, 3.0)["sway"]
    expected = (1 / math.pi) * 1025 * 3.0**2 * 288**2 * (2 * 200 / 3) ** 2 * 3 / y**4
    assert sway == pytest.approx(expected, rel=1e-3)


def test_acceptance_gives_the_labelled_placeholder():
    calc = _calculator(14.4, accept_placeholder_depth_factor=True)
    accepted = calc.calculate_forces(**SCENARIO)["sway"]
    deep = _calculator(None).calculate_forces(**SCENARIO)["sway"]
    # At h/T = 1.2 the series terms are below 1e-5, so the factor is the
    # shallow multiplier 1 + 0.5 (1 - 1.2 / 1.5) = 1.1.
    assert accepted / deep == pytest.approx(1.1, rel=1e-4)
    assert calc.last_result.finite_depth_correction == "placeholder_unqualified"


def test_image_sum_exceeds_the_placeholder():
    """Why the factor is refused: Wang's images give about four times the load.

    The n-th image pair adds 2 (y / y_n) F(y_n) with y_n = sqrt(y^2 + (2 n h)^2)
    to the deep-water force F(y); the expected sum is formed here from the
    deep-water function alone.
    """
    hull = WangVessel(200.0, 288.0)

    def deep(y):
        return wang_sway(-50.0, y, hull, hull, 3.0, 1025.0)

    y, h = 60.0, 14.4
    total = deep(y)
    for n in range(1, 11):
        y_n = math.hypot(y, 2 * n * h)
        total += 2 * (y / y_n) * deep(y_n)
    assert wang_sway(-50.0, y, hull, hull, 3.0, 1025.0, depth=h, n_images=10) == pytest.approx(total)
    assert total / deep(y) > 4.0
    placeholder = formulations.finite_depth_correction(
        h, 12.0, 200.0, y, "sway", accept_placeholder=True
    )
    assert placeholder < 1.11


@pytest.mark.parametrize("accepted", [1, "yes"])
def test_acceptance_must_be_the_boolean_true(accepted):
    with pytest.raises(NotImplementedError):
        formulations.finite_depth_correction(
            30.0, 12.0, 200.0, 60.0, "sway", accept_placeholder=accepted
        )
    with pytest.raises(ValueError):
        CalculationConfig(accept_placeholder_depth_factor=accepted)


def test_standalone_functions_refuse():
    with pytest.raises(NotImplementedError, match="accept_placeholder"):
        formulations.finite_depth_correction(30.0, 12.0, 200.0, 60.0, "sway")
    vessel = {"L": 200.0, "B": 30.0, "T": 12.0, "Cb": 0.60}
    with pytest.raises(NotImplementedError, match="accept_placeholder"):
        formulations.calculate_forces_with_depth(
            vessel, {"U": 3.0, "y": 60.0, "x": -50.0}, water_depth=30.0
        )


def test_workflow_refuses_and_writes_nothing(tmp_path):
    cfg = {
        "_config_dir_path": str(tmp_path),
        "passing_ship": {
            "moored_vessel": HULL,
            "passing_vessel": HULL,
            "environment": {"water_depth": 30.0},
            "calculation": {
                "lateral_separation": 60.0,
                "stagger_distance": -50.0,
                "passing_velocity": 3.0,
            },
        },
    }
    with pytest.raises(NotImplementedError):
        router(cfg)
    assert list(tmp_path.iterdir()) == []
