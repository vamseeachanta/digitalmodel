from __future__ import annotations

from dataclasses import asdict, replace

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
def test_catalog_wraps_heading(method, monkeypatch):
    cat = HullCatalog()
    cat.register_hull(_profile())
    rao = _rao_with_direction_bias()
    omega = np.array([0.5, 1.0, 1.5])
    # Unit wave variance at 1 rad/s gives significant response twice the RAO.
    monkeypatch.setattr(cat, "_generate_spectrum", lambda _: (omega, np.array([0.0, 2.0, 0.0])))

    def heave_response(heading):
        sea = SeaStateDefinition(significant_height=3.0, peak_period=10.0, heading=heading)
        if method == "compute_motions":
            return cat.compute_motions("synthetic_box", sea, rao).significant_values["heave_sig"]
        return cat.compute_accelerations("synthetic_box", sea, rao, point=(0, 0, 0))["vertical"]

    assert heave_response(359.0) == pytest.approx(1.0)
    assert heave_response(180.0) == pytest.approx(4.0)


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


@pytest.mark.parametrize("rotation_unit", [None, "rad/m", "deg/m"])
@pytest.mark.parametrize("copy_method", ["asdict", "replace"])
def test_rao_dataclass_copy_preserves_rotation_unit(monkeypatch, rotation_unit, copy_method):
    cat = HullCatalog()
    cat.register_hull(_profile())
    omega = np.array([0.5, 1.0, 1.5])
    monkeypatch.setattr(cat, "_generate_spectrum", lambda _: (omega, np.array([0.0, 2.0, 0.0])))
    amps = np.zeros((1, 1, 6))
    amps[0, 0, 4] = 1.0
    # Preserve the established five-positional-argument constructor contract.
    rao = RAOData(np.array([1.0]), np.array([0.0]), amps, np.zeros_like(amps), "synthetic")
    assert rao.vessel_name == "synthetic"
    assert rao.rotation_unit is None
    rao = RAODatabaseEntry("sample", {}, rao, {"rotation_unit": rotation_unit}).rao_data

    copied = RAOData(**asdict(rao)) if copy_method == "asdict" else replace(rao, vessel_name="copy")

    assert copied.rotation_unit == rotation_unit
    assert copied.vessel_name == ("synthetic" if copy_method == "asdict" else "copy")
    sea = SeaStateDefinition(significant_height=4.0, peak_period=10.0)
    expected = np.pi / 90.0 if rotation_unit == "deg/m" else 2.0
    result = cat.compute_accelerations("synthetic_box", sea, copied, point=(1, 0, 0))
    assert result == pytest.approx({"vertical": expected, "lateral": 0.0, "longitudinal": 0.0})
