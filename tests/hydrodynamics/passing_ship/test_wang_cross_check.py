"""Parallel passage under Wang (1975), Dynamic Effects of Ship Passage on
Moored Vessels, as set out in Varyani et al. (2003), Eqs. (2.4)-(2.9) and (2.13)-(2.14).

The direct quadrature below and the existing scalar port
reconstruct the formulas of an independent in-house calculation.
All inputs are generic and in SI units. See REPORT.md for model limitations.
"""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.passing_ship import (
    EnvironmentalConfig,
    PassingShipCalculator,
    VesselConfig,
    generate_time_history,
)
from digitalmodel.hydrodynamics.wang_passing_ship import (
    WangVessel,
    wang_forces_scalar,
    wang_passing_forces,
)


SPEED = 4.0
SEPARATION = 48.0
DENSITY = 1025.0
TIME = np.arange(65) * 2.5
STAGGER = SPEED * (TIME - 80.0)
COMPONENTS = ("Surge", "Sway", "Yaw")
TOLERANCE = 1e-5
REPORT = (
    Path(__file__).resolve().parents[3]
    / "docs/domains/passing_ship/wang_benchmark/REPORT.md"
)


def _direct_integral(depth, *, image_pairs=10):
    """Integrate both hulls numerically, without the port's antiderivatives."""
    nodes, weights = np.polynomial.legendre.leggauss(48)
    # Half lengths 80 and 60 m, midship areas 128 and 72 m².
    x1 = 80 * nodes[:, None]
    x2 = 60 * nodes[None, :]
    area = 128 * (1 - (x1 / 80) ** 2)
    slope1 = -2 * 128 * x1 / 80**2
    slope2 = -2 * 72 * x2 / 60**2
    panel = 80 * 60 * np.outer(weights, weights)
    heights = [0] if depth is None else 2 * depth * np.arange(-image_pairs, image_pairs + 1)
    loads = []
    for offset in STAGGER:
        dx = offset + x2 - x1
        # Project every image onto the physical lateral separation.
        kernel = sum((dx**2 + SEPARATION**2 + z**2) ** -1.5 for z in heights)
        common = panel * slope2 * kernel
        loads.append(
            (
                np.sum(common * slope1 * dx) / 2,
                np.sum(common * slope1) * SEPARATION,
                np.sum(common * (x1 * slope1 + area)) * SEPARATION,
            )
        )
    return np.asarray(loads) * (DENSITY * SPEED**2 / np.pi)


def _differences(actual, reference):
    """Return signed peak bias, RMS error and worst error as peak fractions."""
    peak = np.max(np.abs(reference), axis=0)
    assert np.all(peak > 0)
    residual = (actual - reference) / peak
    return np.column_stack(
        (
            np.max(np.abs(actual), axis=0) / peak - 1,
            np.sqrt(np.mean(residual**2, axis=0)),
            np.max(np.abs(residual), axis=0),
        )
    )


@pytest.fixture(scope="module", params=[None, 12.0], ids=["infinite", "finite"])
def wang_case(request):
    depth = request.param
    args = (
        SEPARATION,
        WangVessel(160, 128),
        WangVessel(120, 72),
        SPEED,
        DENSITY,
        depth,
    )
    reference = np.array([wang_forces_scalar(float(x), *args) for x in STAGGER])
    return depth, args, reference


def test_finite_depth_image_truncation():
    """Use the table's 21-image peak as the denominator for each component."""
    baseline = _direct_integral(12.0)
    extended = _direct_integral(12.0, image_pairs=200)
    worst_percent = 100 * _differences(extended, baseline)[:, 2]
    np.testing.assert_allclose(worst_percent, [1.4162, 0.2613, 0.0728], atol=5e-5)


def test_wang_reference_against_double_integral(wang_case):
    """Check both closed-form paths against the full signed double integral."""
    depth, args, reference = wang_case
    vector = wang_passing_forces(STAGGER, *args)
    direct = _direct_integral(depth)
    for control in (
        reference,
        np.column_stack((vector.surge, vector.sway, vector.yaw)),
    ):
        error = _differences(control, direct)
        assert np.all(np.abs(error) <= TOLERANCE), error


@pytest.fixture(scope="module")
def comparison(wang_case):
    depth, _, reference = wang_case
    calculator = PassingShipCalculator(
        VesselConfig(length=160, beam=20, draft=8, block_coefficient=0.8),
        VesselConfig(length=120, beam=15, draft=6, block_coefficient=0.8),
        EnvironmentalConfig(water_depth=depth, water_density=DENSITY),
    )
    # generate_time_history excludes its upper bound. Include +2L in the grid.
    history = generate_time_history(
        calculator, SPEED, SEPARATION, dt=2.5, x_end_factor=2 + 1 / 16
    )
    np.testing.assert_array_equal(history.time, TIME)
    np.testing.assert_array_equal(history.stagger, STAGGER)
    actual = np.column_stack((history.surge, history.sway, history.yaw))
    return depth, actual, reference


def test_reported_differences(comparison):
    """Check all six rows, including the size of each known discrepancy."""
    depth, actual, reference = comparison
    label = "Infinite" if depth is None else f"{depth:g} m"
    report = REPORT.read_text(encoding="utf-8").splitlines()
    for i, errors in enumerate(_differences(actual, reference)):
        status = "PASS" if np.all(np.abs(errors) <= TOLERANCE) else "FAIL"
        bias, rms, worst = errors * 100
        row = (
            f"| {label} | {COMPONENTS[i]} | {max(abs(reference[:, i])) / 1000:.3f} "
            f"| {max(abs(actual[:, i])) / 1000:.3f} | {bias:+.3f}% "
            f"| {rms:.3f}% | {worst:.3f}% | {status} |"
        )
        print(row)
        assert row in report, row


@pytest.mark.parametrize("component", COMPONENTS)
@pytest.mark.xfail(
    strict=True,
    raises=AssertionError,
    reason="#4672: calculator scaling, yaw integrand and depth correction differ from Wang",
)
def test_calculator_agrees_with_wang(comparison, component):
    """Run with --runxfail to enforce numerical agreement for every component."""
    _, actual, reference = comparison
    errors = _differences(actual, reference)[COMPONENTS.index(component)]
    assert np.all(np.abs(errors) <= TOLERANCE), errors
