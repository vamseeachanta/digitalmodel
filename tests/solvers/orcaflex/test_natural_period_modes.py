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


def test_added_surge_stiffness_moves_mode_into_long_period_band():
    """Seed 36 proxy. Quadrupling stiffness halves the free period at fixed mass."""
    stiffness = np.diag([1000 * (2 * np.pi / 120) ** 2, 10, 20, 30, 40, 50])
    assert periods(stiffness).surge == pytest.approx(120)
    stiffness[0, 0] *= 4
    assert periods(stiffness, band=(1 / 65, 1 / 55)).surge == pytest.approx(60)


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


def test_small_unstable_mode_survives_stiff_neighbour():
    # Finding 1: -1e-8 is exact for a diagonal input, not round-off of the 1e8 mode.
    # The fixture mass matrix is 1000 I, so M^-1 K = diag(-1e-8, 1e8, 1, 2, 3, 4).
    result = periods(1000.0 * np.diag([-1e-8, 1e8, 1.0, 2.0, 3.0, 4.0]))
    assert np.isnan(result.surge)
    np.testing.assert_allclose(result.unstable_eigenvalues, [-1e-8], rtol=1e-12)


def test_rounding_asymmetry_with_equal_surge_and_sway_has_real_periods():
    # Equal surge/sway stiffness (symmetric spread) with K_xy/K_yx noise of opposite
    # sign: M^-1 K had a complex pair and the general solve raised ValueError.
    stiffness = np.diag([100.0, 100.0, 1e4, 1e6, 1e6, 1e5])
    stiffness[0, 1], stiffness[1, 0] = 1e-12, -1e-12
    result = periods(stiffness)
    assert result.unstable_eigenvalues == ()
    expected = 2 * np.pi / np.sqrt(100.0 / 1000.0)
    assert sorted([result.surge, result.sway]) == pytest.approx([expected, expected])


@pytest.mark.parametrize("i, j, noise, reverse", [
    (0, 1, 0.005, -0.005), (3, 4, 0.001, -0.001),
    (1, 3, 1e-9, -1e-9), (1, 3, 0.001, -0.001), (1, 3, 1e-6, 0),
])
def test_rounding_skew_in_repeated_and_free_mooring_modes(i, j, noise, reverse):
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(
        VesselMassProperties(150000, 1e7, 1e7, 1e9, added_mass_factor=1)
    )
    stiffness = np.diag([250000.0, 250000.0, 0, 0, 0, 5e9])
    stiffness[i, j], stiffness[j, i] = noise, reverse
    analyzer.set_stiffness_matrix(stiffness)
    result = analyzer.calculate_natural_periods()
    # Hand check: T = 2 pi sqrt(150e6 kg / 250000 N/m). Roll and pitch are free.
    assert (result.surge, result.sway) == pytest.approx((153.905980, 153.905980))
    assert np.isposinf(result.roll) and np.isposinf(result.pitch)
    assert result.unstable_eigenvalues == ()


def test_material_asymmetry_still_has_no_real_squared_frequency():
    stiffness = np.diag([100.0, 100.0, 1e4, 1e6, 1e6, 1e5])
    stiffness[0, 1], stiffness[1, 0] = 1.0, -1.0
    with pytest.raises(ValueError, match="Complex eigenvalues"):
        periods(stiffness)


@pytest.fixture
def vessel():
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(
        VesselMassProperties(10000, 1e6, 1e7, 1e7, added_mass_factor=1)
    )
    analyzer.set_stiffness_matrix(np.diag([25000, 30000, 2e6, 1e8, 2e9, 5e7]))
    return analyzer


def test_missing_coupling_cannot_pass_as_diagonal(vessel):
    stiffness = vessel.stiffness_matrix.copy()
    stiffness[0, 1] = stiffness[1, 0] = np.nan
    with pytest.raises(ValueError, match="finite"):
        vessel.set_stiffness_matrix(stiffness)


def test_failed_eigensolve_cannot_pass_as_diagonal(vessel, monkeypatch):
    def failed(*args):
        raise np.linalg.LinAlgError("no convergence")

    monkeypatch.setattr(
        "digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods.eigh", failed
    )
    with pytest.raises(ValueError, match="coupled"):
        vessel.calculate_natural_periods()


def test_pitch_stiffness_cannot_hide_complex_horizontal_modes(vessel):
    vessel.set_vessel_properties(
        VesselMassProperties(100000, 1e7, 1e9, 1e9, added_mass_factor=1)
    )
    stiffness = np.diag([250000, 250000, 2e7, 1e9, 2e11, 5e9])
    stiffness[0, 1], stiffness[1, 0] = 1000, -1000
    vessel.set_stiffness_matrix(stiffness)
    with pytest.raises(ValueError, match="Complex eigenvalues"):
        vessel.calculate_natural_periods()


@pytest.mark.parametrize("axis", ["cog_x", "cog_y", "cog_z"])
def test_diagonal_mass_requires_common_reference(vessel, axis):
    with pytest.raises(ValueError, match=axis):
        vessel.set_vessel_properties(
            VesselMassProperties(10000, 1e6, 1e7, 1e7, added_mass_factor=1, **{axis: 20})
        )


@pytest.mark.parametrize("changes", [
    {"mass": 0}, {"mass": True}, {"inertia_zz": -1}, {"inertia_xx": np.inf},
    {"added_mass": [-2000] + [0] * 5}, {"added_mass": [True] + [0] * 5},
    {"added_mass": [np.nan] + [0] * 5}, {"added_mass_factor": True, "added_mass": None},
])
def test_mass_terms_checked_before_assembly(vessel, changes):
    terms = dict(mass=10000, inertia_xx=1e6, inertia_yy=1e7, inertia_zz=1e7,
                 added_mass=[10000] * 6)
    with pytest.raises(ValueError, match="mass|inertia"):
        vessel.set_vessel_properties(VesselMassProperties(**(terms | changes)))


@pytest.mark.parametrize("coupled", [False, True])
def test_static_compliance_orthogonal_to_free_modes(vessel, coupled):
    stiffness = vessel.stiffness_matrix.copy()
    stiffness[5, 5] = 0
    if coupled:
        stiffness[1:3, 1:3] = 30000  # free differential sway/heave mode
    vessel.set_stiffness_matrix(stiffness)
    _, response = vessel.calculate_frequency_response((0, 0), 1)
    assert response["surge"][0] == pytest.approx(1 / 25000)
    assert np.isinf(response["yaw"][0])
    if coupled:
        assert np.isinf(response["sway"][0]) and np.isinf(response["heave"][0])


def test_range_check_requires_known_vessel_type():
    from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import NaturalPeriods

    result = NaturalPeriods(280, 150, 12, 15, 12, 100)
    assert not result.validate_ranges("lngc")["surge"]  # 280 > 250 s
    for value in (None, "", "other"):
        with pytest.raises(ValueError, match="vessel_type"):
            result.validate_ranges(value)
    with pytest.raises(ValueError, match="vessel_type"):
        result.validate_ranges()


def test_uncoupled_frequency_band_matches_coupled(vessel):
    band = (0.05, 0.1)
    result = vessel.calculate_natural_periods(False, band)
    assert np.isinf(result.surge)
    assert result.heave == pytest.approx(2 * np.pi * np.sqrt(1e7 / 2e6))
    assert result.to_dict() == pytest.approx(vessel.calculate_natural_periods(True, band).to_dict())


def test_failed_mass_update_retains_consistent_periods(vessel):
    with pytest.raises(ValueError, match="added_mass_factor"):
        vessel.set_vessel_properties(
            VesselMassProperties(20000, 1e6, 1e7, 1e7, added_mass_factor="1.2")
        )
    for coupled in (True, False):
        assert vessel.calculate_natural_periods(coupled).surge == pytest.approx(
            2 * np.pi * np.sqrt(1e7 / 25000)
        )
    vessel.set_vessel_properties(
        VesselMassProperties(20000, 1e6, 1e7, 1e7, added_mass_factor=1.2)
    )
    for coupled in (True, False):
        assert vessel.calculate_natural_periods(coupled).surge == pytest.approx(
            2 * np.pi * np.sqrt(24e6 / 25000)
        )


def test_independent_restrained_direction_keeps_finite_compliance(vessel):
    """Second-reader round 2, point 3. Yaw is twice surge, so the free vector is
    proportional to [-2, 0, 0, 0, 0, 1]; sway is uncoupled and keeps 1/30000 m/N."""
    stiffness = np.diag([25000., 30000., 2e6, 1e8, 2e9, 5e7])
    stiffness[0, 4] = stiffness[4, 0] = 20000
    stiffness[5, :] = 2 * stiffness[0, :]
    stiffness[:, 5] = 2 * stiffness[:, 0]
    vessel.set_stiffness_matrix(stiffness)
    _, response = vessel.calculate_frequency_response((0, 0), 1)
    assert response["sway"][0] == pytest.approx(1 / 30000)
    assert response["heave"][0] == pytest.approx(1 / 2e6)
    assert response["roll"][0] == pytest.approx(1 / 1e8)
    assert np.isinf(response["surge"][0]) and np.isinf(response["yaw"][0])
    # Pitch has no share of the free vector. With y = x0 + 2 x5, row 0 gives
    # y = -0.8 x4 and row 4 gives x4 (2e9 - 16000) = 1.
    assert response["pitch"][0] == pytest.approx(1 / (2e9 - 16000))


@pytest.mark.parametrize("cell", [(0, 0), (0, 1)])
def test_masked_stiffness_entry_is_refused(vessel, cell):
    """Point 4. np.asarray would drop the mask and read the hidden value."""
    stiffness = np.ma.array(np.diag([25000., 30000., 2e6, 1e8, 2e9, 5e7]), mask=False)
    stiffness.mask[cell] = True
    with pytest.raises((TypeError, ValueError), match="Stiffness"):
        vessel.set_stiffness_matrix(stiffness)


@pytest.mark.parametrize("bad", [
    np.bool_(True), np.timedelta64(5, "s"), 1 + 0j, "25000",
])
def test_non_real_stiffness_entry_is_refused(vessel, bad):
    stiffness = np.diag([25000., 30000., 2e6, 1e8, 2e9, 5e7]).astype(object)
    stiffness[0, 1] = bad
    with pytest.raises((TypeError, ValueError), match="Stiffness"):
        vessel.set_stiffness_matrix(stiffness)


def test_int32_stiffness_is_accepted(vessel):
    vessel.set_stiffness_matrix(np.diag([25000, 30000, 2000000, 100000000, 2000000000, 50000000]).astype(np.int64))
    vessel.set_stiffness_matrix(np.diag([25000, 30000, 2000000, 100000000, 2000000000, 50000000]).astype(np.int32))
    assert vessel.calculate_natural_periods(False).surge == pytest.approx(2 * np.pi * np.sqrt(1e7 / 25000))


@pytest.mark.parametrize("coupled", [False, True])
@pytest.mark.parametrize("band", [
    (float("nan"), 0.1), (0.05, float("nan")), (0.05, None), (None, 0.1),
    (0.1, 0.05), (-0.01, 0.1), (0.05, float("inf")), (True, 0.1),
    (np.timedelta64(1, "s"), 0.1), ("0.05", 0.1), (0.05,), (0.05, 0.1, 0.2),
])
def test_frequency_band_bounds_checked(vessel, coupled, band):
    """Point 5. A missing bound used to remove every stable mode."""
    with pytest.raises((TypeError, ValueError), match="frequency_range"):
        vessel.calculate_natural_periods(coupled, band)


@pytest.mark.parametrize("coupled", [False, True])
def test_numpy_frequency_band_accepted(vessel, coupled):
    result = vessel.calculate_natural_periods(coupled, (np.int32(0), np.float32(0.1)))
    assert result.heave == pytest.approx(2 * np.pi * np.sqrt(1e7 / 2e6))


def test_zero_stiffness_leaves_every_direction_free(vessel):
    vessel.set_stiffness_matrix(np.zeros((6, 6)))
    _, response = vessel.calculate_frequency_response((0, 0), 1)
    assert all(np.isinf(values[0]) for values in response.values())
