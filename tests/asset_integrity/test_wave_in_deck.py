# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Independent hand checks for the supplied-coefficient wave-in-deck screen.

Basis (synthetic, shared datum): deck underside D=10, still water W=2,
crest C=3, required clearance 1 metre. Silhouette width B=30 m, drag
coefficient Cd=2.0, velocity V=4 m/s, density rho=1025 kg/m3.

Subsidence S=7: crest elevation W+C=5; lowered underside D-S=3;
inundation h=5-3=2 m (silhouette height 5 m does not cap it); area
A=h*B=60 m2; F=0.5*rho*Cd*V^2*A=0.5*1025*2*16*60=984000 N=984.0 kN,
acting at 3+h/2=4 m.
Silhouette height 1.5 m caps h at 1.5 m: A=45 m2, F=738000 N=738.0 kN,
acting at 3+0.75=3.75 m.
"""

from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.asset_integrity.air_gap import (
    AirGapBasis,
    DeckSilhouette,
    Elevation,
    screen_wave_in_deck,
)


@pytest.fixture
def basis():
    return AirGapBasis(
        deck_underside=Elevation(10.0, "shared datum"),
        still_water=Elevation(2.0, "shared datum"),
        crest_height_m=3.0,
        required_clearance_m=1.0,
    )


@pytest.fixture
def silhouette():
    return DeckSilhouette(
        height_m=5.0, width_m=30.0, drag_coefficient=2.0,
        velocity_m_s=4.0, water_density_kg_m3=1025.0,
    )


def test_inundated_deck_force_matches_hand_calculation(basis, silhouette):
    result = screen_wave_in_deck(basis, 7.0, silhouette)
    assert result.datum == "shared datum"
    assert result.inundation_m == 2.0
    assert result.area_m2 == 60.0
    assert result.force_kN == pytest.approx(984.0, rel=1e-12)
    assert result.force_elevation.value_m == pytest.approx(4.0, rel=1e-12)
    assert result.force_elevation.datum == "shared datum"
    assert result.screening_only is True


def test_inundation_is_capped_at_silhouette_height(basis, silhouette):
    result = screen_wave_in_deck(basis, 7.0, replace(silhouette, height_m=1.5))
    assert result.inundation_m == 1.5
    assert result.area_m2 == 45.0
    assert result.force_kN == pytest.approx(738.0, rel=1e-12)
    assert result.force_elevation.value_m == pytest.approx(3.75, rel=1e-12)


@pytest.mark.parametrize("subsidence", [0.0, 4.0, 5.0])
def test_crest_at_or_below_deck_gives_no_deck_load(basis, silhouette, subsidence):
    # S=5: 10-5-2-3 = 0, crest touches the underside; no wetted silhouette.
    result = screen_wave_in_deck(basis, subsidence, silhouette)
    assert result.inundation_m == 0.0
    assert result.area_m2 == 0.0
    assert result.force_kN == 0.0
    assert result.force_elevation is None


def test_numpy_float64_inputs_are_accepted(basis, silhouette):
    result = screen_wave_in_deck(
        basis, np.float64(7.0), replace(silhouette, velocity_m_s=np.float64(4.0))
    )
    assert result.force_kN == pytest.approx(984.0, rel=1e-12)


@pytest.mark.parametrize("field", [
    "height_m", "width_m", "drag_coefficient", "velocity_m_s",
    "water_density_kg_m3",
])
@pytest.mark.parametrize("value", [
    float("nan"), float("inf"), None, True, np.bool_(True), "2", np.float32(2.0),
])
def test_invalid_silhouette_values_are_rejected(basis, silhouette, field, value):
    with pytest.raises(ValueError, match=field):
        screen_wave_in_deck(basis, 7.0, replace(silhouette, **{field: value}))


@pytest.mark.parametrize("field", [
    "height_m", "width_m", "drag_coefficient", "water_density_kg_m3",
])
@pytest.mark.parametrize("value", [0.0, -1.0])
def test_nonpositive_magnitudes_are_rejected(basis, silhouette, field, value):
    with pytest.raises(ValueError, match=field):
        screen_wave_in_deck(basis, 7.0, replace(silhouette, **{field: value}))


def test_negative_velocity_is_rejected_and_zero_gives_no_load(basis, silhouette):
    with pytest.raises(ValueError, match="velocity_m_s"):
        screen_wave_in_deck(basis, 7.0, replace(silhouette, velocity_m_s=-4.0))
    result = screen_wave_in_deck(basis, 7.0, replace(silhouette, velocity_m_s=0.0))
    assert result.inundation_m == 2.0
    assert result.force_kN == 0.0


@pytest.mark.parametrize("subsidence", [float("nan"), None, True, -1.0])
def test_invalid_subsidence_is_rejected(basis, silhouette, subsidence):
    with pytest.raises(ValueError, match="subsidence_m"):
        screen_wave_in_deck(basis, subsidence, silhouette)


def test_non_silhouette_record_is_rejected(basis):
    with pytest.raises(ValueError, match="DeckSilhouette"):
        screen_wave_in_deck(basis, 7.0, None)


@pytest.mark.parametrize(
    "field, value",
    [
        ("velocity_m_s", 1e200),
        ("velocity_m_s", np.float64(1e200)),
        ("water_density_kg_m3", np.float64(1e308)),
        ("drag_coefficient", np.float64(1e308)),
        ("width_m", np.float64(1e308)),
    ],
)
def test_overflowing_force_is_rejected_with_value_error(basis, silhouette, field, value):
    # 0.5*rho*Cd*V^2*A overflows to inf; the contract is ValueError, not
    # OverflowError or a NumPy RuntimeWarning.
    with pytest.raises(ValueError, match="force_kN"):
        screen_wave_in_deck(basis, 7.0, replace(silhouette, **{field: value}))
