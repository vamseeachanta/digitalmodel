"""Splash-zone envelope input checks and the no-area limit (#7992)."""

from __future__ import annotations

import copy
import math

import pytest

from digitalmodel.installation.installation_pamphlet import calculations as calc

BASE = {
    "id": "SYN-1",
    "hydrodynamic_coefficients": {
        "slamming_coefficient_Cs": 5.0,
        "drag_coefficient_Cd": 2.5,
        "added_mass_coefficient_Ca": 1.0,
    },
    "projected_areas": {"bottom_m2": 10.0},
    "mass_properties": {"displaced_volume_m3": 2.0, "submerged_weight_kn": 500.0},
}


def structure(section=None, key=None, value=None):
    record = copy.deepcopy(BASE)
    if section is not None:
        record[section][key] = value
    return record


@pytest.mark.parametrize(
    ("section", "key", "value"),
    [
        ("mass_properties", "submerged_weight_kn", math.nan),
        ("mass_properties", "submerged_weight_kn", -500.0),
        ("mass_properties", "submerged_weight_kn", 0.0),
        ("mass_properties", "displaced_volume_m3", -2.0),
        ("projected_areas", "bottom_m2", -10.0),
        ("hydrodynamic_coefficients", "slamming_coefficient_Cs", True),
        ("hydrodynamic_coefficients", "drag_coefficient_Cd", -2.5),
        ("hydrodynamic_coefficients", "added_mass_coefficient_Ca", math.inf),
    ],
)
def test_impossible_structure_values_are_refused(section, key, value):
    with pytest.raises((TypeError, ValueError), match=key):
        calc.compute_splashzone_envelope(structure(section, key, value), [8.0])


@pytest.mark.parametrize("tp", [0.0, -8.0, math.nan, True])
def test_impossible_period_is_refused(tp):
    with pytest.raises((TypeError, ValueError), match="tp_grid_s"):
        calc.compute_splashzone_envelope(structure(), [tp])


@pytest.mark.parametrize(
    ("kwargs", "name"),
    [
        ({"v_lowering_ms": -0.5}, "v_lowering_ms"),
        ({"v_lowering_ms": math.nan}, "v_lowering_ms"),
        ({"snap_daf": 0.0}, "snap_daf"),
        ({"snap_daf": -1.3}, "snap_daf"),
    ],
)
def test_impossible_lowering_settings_are_refused(kwargs, name):
    with pytest.raises(ValueError, match=name):
        calc.compute_splashzone_envelope(structure(), [8.0], **kwargs)


def test_periods_that_share_a_display_key_are_refused():
    # 8.0 s and 8.04 s both print as "8.0"; the second used to overwrite the first.
    with pytest.raises(ValueError, match="8.0"):
        calc.compute_splashzone_envelope(structure(), [8.0, 8.04])


def test_no_bottom_area_gives_the_inertia_only_limit():
    # A = 0: no slam or drag, so k_in * 2 pi^2 Hs / Tp^2 = W_sub / DAF is linear in Hs.
    env = calc.compute_splashzone_envelope(
        structure("projected_areas", "bottom_m2", 0.0), [8.0]
    )
    k_in = 1025.0 * (1.0 + 1.0) * 2.0
    expected = (500_000.0 / 1.30) / (k_in * 2.0 * math.pi**2 / 8.0**2)
    assert env["hs_by_tp"]["8.0"] == pytest.approx(round(expected, 2), abs=1e-12)
    assert env["gov_by_tp"]["8.0"] == "inertia"
