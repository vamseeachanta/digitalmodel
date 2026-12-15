"""Coupled natural-period regressions for neutral and filtered modes."""

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import (
    NaturalPeriodAnalyzer,
    VesselMassProperties,
)


def periods(stiffness, band=None):
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(
        VesselMassProperties(1.0, 1.0, 1.0, 1.0, added_mass_factor=1.0)
    )
    analyzer.set_stiffness_matrix(stiffness)
    return analyzer.calculate_natural_periods(frequency_range=band)


@pytest.mark.parametrize("direction", [(1, 2, 3, 0, 0, 0), (1, 2, 3, 4, 5, 6)])
def test_rank_one_stiffness_has_five_neutral_modes(direction):
    result = periods(1000.0 * np.outer(direction, direction))
    values = np.array(list(result.to_dict().values()))
    assert result.unstable_eigenvalues == ()
    assert np.isposinf(values).sum() == 5
    assert values[np.isfinite(values)] == pytest.approx([2 * np.pi / np.linalg.norm(direction)])


@pytest.mark.parametrize("scale", [1.0, 1e-18])
def test_filtered_sway_instability_keeps_its_dof(scale):
    stiffness = np.diag([4.0, -1.0, 9.0, 16.0, 25.0, 36.0])
    stiffness[0, 1] = stiffness[1, 0] = 0.001
    result = periods(1000.0 * scale * stiffness, (10.0, 11.0))
    assert np.isnan(result.sway)
    assert np.isposinf(result.surge)
    expected = scale * np.linalg.eigvalsh(stiffness[:2, :2])[0]
    np.testing.assert_allclose(result.unstable_eigenvalues, [expected], atol=0)


def test_rounding_asymmetry_with_equal_surge_and_sway_has_real_periods():
    # Equal surge/sway stiffness (symmetric spread) with K_xy/K_yx noise of opposite
    # sign: M^-1 K had a complex pair and the general solve raised ValueError.
    stiffness = np.diag([100.0, 100.0, 1e4, 1e6, 1e6, 1e5])
    stiffness[0, 1], stiffness[1, 0] = 1e-12, -1e-12
    result = periods(stiffness)
    assert result.unstable_eigenvalues == ()
    expected = 2 * np.pi / np.sqrt(100.0 / 1000.0)
    assert sorted([result.surge, result.sway]) == pytest.approx([expected, expected])


def test_material_asymmetry_still_has_no_real_squared_frequency():
    stiffness = np.diag([100.0, 100.0, 1e4, 1e6, 1e6, 1e5])
    stiffness[0, 1], stiffness[1, 0] = 1.0, -1.0
    with pytest.raises(ValueError, match="Complex eigenvalues"):
        periods(stiffness)


def test_small_unstable_mode_survives_stiff_neighbour():
    # Finding 1: -1e-8 is exact for a diagonal input, not round-off of the 1e8 mode.
    # The fixture mass matrix is 1000 I, so M^-1 K = diag(-1e-8, 1e8, 1, 2, 3, 4).
    result = periods(1000.0 * np.diag([-1e-8, 1e8, 1.0, 2.0, 3.0, 4.0]))
    assert np.isnan(result.surge)
    np.testing.assert_allclose(result.unstable_eigenvalues, [-1e-8], rtol=1e-12)


@pytest.mark.parametrize("factor", [0.5, 1.01])
def test_asymmetry_threshold_uses_its_diagonal_pair(factor):
    stiffness = np.diag([100.0, 100.0, 1e4, 1e6, 1e6, 1e5])
    threshold = np.sqrt(np.finfo(float).eps) * np.sqrt(stiffness[0, 0] * stiffness[1, 1])
    stiffness[0, 1], stiffness[1, 0] = factor * threshold / 2, -factor * threshold / 2
    if factor > 1:
        with pytest.raises(ValueError, match="Complex eigenvalues"):
            periods(stiffness)
    else:
        result = periods(stiffness)
        expected = 2 * np.pi / np.sqrt(100.0 / 1000.0)
        assert [result.surge, result.sway] == pytest.approx([expected, expected])
