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
