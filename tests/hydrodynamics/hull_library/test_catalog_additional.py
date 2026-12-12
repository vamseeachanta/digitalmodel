from __future__ import annotations

from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library.catalog import (
    HullCatalog,
    SeaStateDefinition,
)
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
    HullStation,
    HullType,
)
from digitalmodel.hydrodynamics.hull_library.rao_database import RAODatabaseEntry
from digitalmodel.hydrodynamics.interpolator import CoefficientsInterpolator
from digitalmodel.hydrodynamics.models import MatrixDOF, RAOData


def _profile(name: str = "synthetic_box") -> HullProfile:
    return HullProfile(
        name=name,
        hull_type=HullType.BARGE,
        stations=[
            HullStation(
                x_position=0.0,
                waterline_offsets=[(0.0, 5.0), (4.0, 5.0)],
            ),
            HullStation(
                x_position=50.0,
                waterline_offsets=[(0.0, 5.0), (4.0, 5.0)],
            ),
        ],
        length_bp=50.0,
        beam=10.0,
        draft=4.0,
        depth=6.0,
        source="test",
    )


def _rao_with_direction_bias() -> RAOData:
    frequencies = np.linspace(0.1, 1.0, 10)
    directions = np.array([0.0, 90.0, 180.0])
    amps = np.zeros((len(frequencies), len(directions), 6))
    phases = np.zeros_like(amps)
    # Distinct heave levels per direction so nearest-direction choice is testable.
    amps[:, 0, 2] = 0.5
    amps[:, 1, 2] = 1.0
    amps[:, 2, 2] = 2.0
    return RAOData(
        frequencies=frequencies,
        directions=directions,
        amplitudes=amps,
        phases=phases,
        vessel_name="synthetic",
    )


def test_load_profiles_skips_invalid_yaml_and_keeps_valid(tmp_path):
    good = _profile("valid_hull")
    good.save_yaml(tmp_path / "valid.yaml")
    (tmp_path / "invalid.yaml").write_text("not: [valid")

    cat = HullCatalog(profiles_dir=tmp_path)
    assert cat.list_hulls() == ["valid_hull"]


def test_interpolate_rao_uses_zero_outside_frequency_range():
    rao_f = np.array([0.5, 1.0])
    rao_a = np.array([1.0, 2.0])
    target = np.array([0.1, 0.5, 0.75, 1.0, 2.0])

    out = HullCatalog._interpolate_rao(rao_f, rao_a, target)
    assert out[0] == 0.0
    assert out[-1] == 0.0
    assert out[1] == pytest.approx(1.0)
    assert out[3] == pytest.approx(2.0)


def test_compute_motions_selects_nearest_heading_direction():
    cat = HullCatalog()
    cat.register_hull(_profile())
    rao = _rao_with_direction_bias()
    sea_95 = SeaStateDefinition(significant_height=3.0, peak_period=10.0, heading=95.0)
    sea_175 = SeaStateDefinition(significant_height=3.0, peak_period=10.0, heading=175.0)

    resp_95 = cat.compute_motions("synthetic_box", sea_95, rao)
    resp_175 = cat.compute_motions("synthetic_box", sea_175, rao)

    assert resp_175.significant_values["heave_sig"] > resp_95.significant_values["heave_sig"]


def test_compute_accelerations_rotation_terms_increase_response():
    cat = HullCatalog()
    cat.register_hull(_profile())

    frequencies = np.linspace(0.1, 1.0, 10)
    directions = np.array([0.0])
    amps = np.zeros((len(frequencies), len(directions), 6))
    phases = np.zeros_like(amps)
    # Rotational RAOs only, so acceleration depends on lever arm.
    amps[:, 0, 3] = 0.2  # roll
    amps[:, 0, 4] = 0.2  # pitch
    rao = RAOData(frequencies=frequencies, directions=directions, amplitudes=amps, phases=phases)
    sea = SeaStateDefinition(significant_height=2.0, peak_period=8.0)

    near = cat.compute_accelerations("synthetic_box", sea, rao, point=(0.0, 0.0, 0.0))
    far = cat.compute_accelerations("synthetic_box", sea, rao, point=(20.0, 10.0, 10.0))

    assert far["vertical"] > near["vertical"]
    assert far["lateral"] >= near["lateral"]


def test_generate_spectrum_rejects_unknown_type():
    cat = HullCatalog()
    cat.register_hull(_profile())
    with pytest.raises(ValueError):
        cat.compute_motions(
            "synthetic_box",
            SeaStateDefinition(
                significant_height=2.0,
                peak_period=8.0,
                spectrum_type="not-a-spectrum",
            ),
            _rao_with_direction_bias(),
        )


def test_get_rao_wraps_heading():
    rao = _rao_with_direction_bias()
    rao.phases[:, 0, 2] = 35.0
    assert rao.get_rao(0.5, 719.0, MatrixDOF.HEAVE) == (0.5, 35.0)


def test_fixed_direction_interpolator_wraps_heading():
    rao = _rao_with_direction_bias()
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    amplitudes, _ = interp.interpolate_rao_1d(np.array([0.55]), 359.0, MatrixDOF.HEAVE)
    assert amplitudes[0] == pytest.approx(0.5)


def test_direction_extraction_wraps_tolerance():
    interp = CoefficientsInterpolator()
    interp.load_raos(_rao_with_direction_bias())
    assert interp.extract_rao_at_direction(359.0, tolerance=1.0)["direction_deg"] == 0.0
    with pytest.raises(ValueError, match="No direction within tolerance"):
        interp.extract_rao_at_direction(359.0, tolerance=0.5)


@pytest.mark.parametrize("method", ["compute_motions", "compute_accelerations"])
def test_catalog_wraps_heading(method):
    cat = HullCatalog()
    cat.register_hull(_profile())
    rao = _rao_with_direction_bias()

    def heave_response(heading):
        sea = SeaStateDefinition(significant_height=3.0, peak_period=10.0, heading=heading)
        if method == "compute_motions":
            return cat.compute_motions("synthetic_box", sea, rao).significant_values["heave_sig"]
        return cat.compute_accelerations("synthetic_box", sea, rao, point=(0, 0, 0))["vertical"]

    at_zero = heave_response(0.0)
    assert at_zero > 0
    assert heave_response(359.0) == pytest.approx(at_zero)


@pytest.mark.parametrize(
    "pitch_phases, expected",
    [([180.0, 180.0], 4.0), ([90.0, 180.0], np.sqrt(10.0))],
)
@pytest.mark.parametrize("rotation_unit", [None, "deg/m"])
def test_point_acceleration_combines_complex_raos(monkeypatch, pitch_phases, expected, rotation_unit):
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=4.0, peak_period=10.0)
    omega = np.array([0.5, 1.0, 1.5])
    # Unit integrated wave variance, all at 1 rad/s under trapezoidal quadrature.
    monkeypatch.setattr(cat, "_generate_spectrum", lambda _: (omega, np.array([0.0, 2.0, 0.0])))
    amps = np.zeros((2, 1, 6))
    amps[:, 0, [2, 4]] = 1.0
    if rotation_unit == "deg/m":
        amps[:, 0, 4] = np.rad2deg(1.0)
    phases = np.zeros_like(amps)
    phases[:, 0, 4] = pitch_phases
    rao = RAOData(omega[[0, 2]], np.array([0.0]), amps, phases)
    if rotation_unit:
        rao = RAODatabaseEntry("pilot", {}, rao, {"rotation_unit": rotation_unit}).rao_data

    vertical = cat.compute_accelerations("synthetic_box", sea, rao, point=(1, 0, 0))["vertical"]
    # At the midpoint pitch is -1 or (-1+i)/2. Significant acceleration is 2|1-pitch|.
    assert vertical == pytest.approx(expected)


def test_point_acceleration_single_frequency(monkeypatch):
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=4.0, peak_period=10.0)
    omega = np.array([0.5, 1.0, 1.5])
    # Nonzero wave energy on either side also tests zero fill.
    monkeypatch.setattr(cat, "_generate_spectrum", lambda _: (omega, np.full(3, 2.0)))
    amps = np.zeros((1, 1, 6))
    amps[0, 0, 2] = 1.0
    rao = RAOData(np.array([1.0]), np.array([0.0]), amps, np.full_like(amps, 90.0))

    result = cat.compute_accelerations("synthetic_box", sea, rao, point=(0, 0, 0))
    assert result == pytest.approx({"vertical": 2.0, "lateral": 0.0, "longitudinal": 0.0})


def test_single_frequency_matches_nominal_spectrum_bin():
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=3.0, peak_period=10.0)
    omega, spectrum = cat._generate_spectrum(sea)
    amps = np.zeros((1, 1, 6))
    amps[0, 0, 2] = 1.0
    rao = RAOData(np.array([0.70]), np.array([0.0]), amps, np.zeros_like(amps))
    result = cat.compute_accelerations("synthetic_box", sea, rao, point=(0, 0, 0))
    # The 35th 0.02 rad/s bin is stored one float above literal 0.70.
    assert omega[34] == pytest.approx(0.70)
    assert result["vertical"] == pytest.approx(2 * 0.70**2 * np.sqrt(spectrum[34] * 0.02))


@pytest.mark.parametrize("method, expected", [("nearest", 0.5), ("linear", 0.5 + 1.5 / 90)])
def test_all_dofs_wraps_heading(method, expected):
    rao = _rao_with_direction_bias()
    rao.directions = np.array([0.0, 135.0, 270.0])
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    result = interp.interpolate_all_dofs(np.array([0.5]), np.array([359.0, -1.0]), method)
    assert result.amplitudes[0, :, 2] == pytest.approx([expected, expected])


@pytest.mark.parametrize("start", [-180.0, 0.0])
def test_closed_grid_preserves_both_endpoints(start):
    rao = _rao_with_direction_bias()
    rao.directions = start + np.array([0.0, 180.0, 360.0])
    rao.amplitudes[:, -1] = rao.amplitudes[:, 0]
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    result = interp.interpolate_all_dofs(rao.frequencies, rao.directions)
    np.testing.assert_allclose(result.amplitudes, rao.amplitudes)


@pytest.mark.parametrize("axis", ["fixed", "frequency", "direction"])
def test_interpolation_preserves_phase_across_wrap(axis):
    rao = _rao_with_direction_bias()
    rao.phases[:, :, 2] = 179.0
    if axis == "direction":
        rao.phases[:, 1:, 2] = -179.0
    else:
        rao.phases[5:, :, 2] = -179.0
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    freq = np.array([0.55])
    if axis == "fixed":
        _, phases = interp.interpolate_rao_1d(freq, 359.0, MatrixDOF.HEAVE, "linear")
        phase = phases[0]
    else:
        result = interp.interpolate_all_dofs(freq, np.array([45.0]))
        phase = result.phases[0, 0, 2]
    assert phase % 360 == pytest.approx(180.0)


def test_phase_wrap_at_one_heading_does_not_depend_on_neighbor():
    rao = _rao_with_direction_bias()
    rao.phases[:5, 1, 2] = 179.0
    rao.phases[5:, 1, 2] = -179.0
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    result = interp.interpolate_all_dofs(np.array([0.55, 0.6]), np.array([90.0]))
    assert result.phases[0, 0, 2] % 360 == pytest.approx(180.0)
    assert result.phases[1, 0, 2] == pytest.approx(-179.0)


def test_unsigned_phase_wrap_does_not_overflow():
    rao = _rao_with_direction_bias()
    rao.phases = rao.phases.astype(np.uint16)
    rao.phases[:5, 0, 2] = 359
    rao.phases[5:, 0, 2] = 1
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    _, phase = interp.interpolate_rao_1d(np.array([0.525]), 0.0, MatrixDOF.HEAVE, "linear")
    assert phase[0] == pytest.approx(359.5)


def test_all_dofs_preserves_single_sample():
    values = np.ones((1, 1, 6))
    rao = RAOData(np.array([1.0]), np.array([0.0]), values, values * 35.0)
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    result = interp.interpolate_all_dofs(rao.frequencies, rao.directions)
    np.testing.assert_allclose(result.amplitudes, rao.amplitudes)
    np.testing.assert_allclose(result.phases, rao.phases)


@pytest.mark.parametrize("heading", [np.nan, np.inf])
def test_invalid_heading_cannot_pass_direction_tolerance(heading):
    interp = CoefficientsInterpolator()
    interp.load_raos(_rao_with_direction_bias())
    with pytest.raises(ValueError, match="finite"):
        interp.extract_rao_at_direction(heading)


def test_replacing_vessel_name_preserves_rotation_unit():
    rao = RAODatabaseEntry("pilot", {}, _rao_with_direction_bias(), {"rotation_unit": "deg/m"}).rao_data
    assert replace(rao, vessel_name="renamed").rotation_unit == "deg/m"


def test_conflicting_rotation_units_cannot_relabel_amplitudes():
    rao = RAODatabaseEntry("pilot", {}, _rao_with_direction_bias(), {"rotation_unit": "deg/m"}).rao_data
    with pytest.raises(ValueError, match="rotation_unit"):
        RAODatabaseEntry("other", {}, rao, {"rotation_unit": "rad/m"})


def test_acceleration_rejects_unsupported_rotation_unit():
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=3.0, peak_period=10.0)
    rao = _rao_with_direction_bias()
    rao.amplitudes[:, :, 4] = 1.0
    rao.rotation_unit = "deg/ft"
    with pytest.raises(ValueError, match="rotation_unit"):
        cat.compute_accelerations("synthetic_box", sea, rao, point=(1, 0, 0))
