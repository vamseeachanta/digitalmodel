"""Closed-form checks for the naval-architecture scaling issues #6239 and #6241.

Every expected value is worked by hand from the published method named in
each test; no expected value is taken from the code under test.
"""

import math

import pytest

from digitalmodel.naval_architecture.compliance import (
    check_displacement_lwl_ratio,
    check_section_modulus,
)
from digitalmodel.naval_architecture.floating_platform_stability import (
    compute_gm,
    compute_gz_curve,
    compute_wind_heel,
    steady_wind_heel_limit_deg,
)


# ---------------------------------------------------------------------------
# #6239 item 1: BM = I / V (box barge, closed form B^2 / (12 T))
# ---------------------------------------------------------------------------
def test_box_barge_gm_uses_inertia_over_volume():
    """Box L 100 m, B 20 m, T 4 m, KG 5 m, rho 1.025 t/m^3.

    Delta = 1.025 * 100 * 20 * 4 = 8200 t, V = 8000 m^3, KB = T/2 = 2 m,
    I = L B^3 / 12 = 66666.667 m^4, BM = I/V = B^2/(12 T) = 8.333 m,
    GM = 2 + 8.333 - 5 = 5.333 m. The A^1.5/(12 V) term gave -2.068 m.
    """
    inertia = 100.0 * 20.0**3 / 12.0
    gm = compute_gm(8200.0, 5.0, 2.0, 2000.0, waterplane_inertia_m4=inertia)
    assert gm == pytest.approx(2.0 + 20.0**2 / (12.0 * 4.0) - 5.0, rel=1e-12)
    assert gm == pytest.approx(5.3333333, rel=1e-7)


# ---------------------------------------------------------------------------
# #6239 item 2: KN linearly interpolated on the supplied grid
# ---------------------------------------------------------------------------
def test_kn_interpolated_on_supplied_grid():
    """KN [0, 1, 2, 3, 4] m on a 10 deg grid, KG 1 m: GZ = KN - KG sin(heel).

    GZ(20) = 2 - sin 20 = 1.658 m (reading KN[4] gave 3.658 m).
    GZ(15) = 1.5 - sin 15 = 1.241 m (KN halfway between 10 and 20 deg).
    """
    curve = dict(compute_gz_curve(
        0.0, heel_angles_deg=[15.0, 20.0], kg_m=1.0,
        kn_values=[0.0, 1.0, 2.0, 3.0, 4.0],
        kn_angles_deg=[0.0, 10.0, 20.0, 30.0, 40.0],
    ))
    assert curve[20.0] == pytest.approx(2.0 - math.sin(math.radians(20.0)), rel=1e-12)
    assert curve[20.0] == pytest.approx(1.658, abs=5e-4)
    assert curve[15.0] == pytest.approx(1.5 - math.sin(math.radians(15.0)), rel=1e-12)


# ---------------------------------------------------------------------------
# #6239 item 3: steady wind heel <= min(16 deg, 0.8 * deck-edge angle)
# 2008 IS Code (MSC.267(85)) Part A 2.3.1.2.
# ---------------------------------------------------------------------------
def _heel_14_deg(**kwargs):
    """Delta 10000 t, GM 1 m, p 1 kPa, lever 10 m; A sized for 14 deg.

    sin(phi) = p A l 1e3 / (Delta 1e3 g GM); A = sin 14 * 9.81e7 / 1e4.
    """
    area = math.sin(math.radians(14.0)) * 10000.0 * 1e3 * 9.81 * 1.0 / (1.0e3 * 10.0)
    return compute_wind_heel(1.0, area, 10.0, 10000.0, 1.0, **kwargs)


@pytest.mark.parametrize(("deck_edge", "limit"), [
    (15.0, 12.0),   # 0.8 * 15 = 12 deg governs
    (20.0, 16.0),   # 0.8 * 20 = 16 deg, equal
    (30.0, 16.0),   # 16 deg governs
    (None, 16.0),   # deck-edge part not evaluated
])
def test_steady_wind_heel_limit(deck_edge, limit):
    assert steady_wind_heel_limit_deg(deck_edge) == pytest.approx(limit, rel=1e-12)


def test_deck_edge_limit_fails_heel_below_16_deg():
    """14 deg heel: passes 16 deg, fails 0.8 * 15 = 12 deg, passes 0.8 * 25 = 20 -> 16 deg."""
    assert _heel_14_deg().heel_angle_deg == pytest.approx(14.0, rel=1e-12)
    assert _heel_14_deg().passing is True
    assert _heel_14_deg(deck_edge_immersion_deg=15.0).passing is False
    assert _heel_14_deg(deck_edge_immersion_deg=25.0).passing is True


@pytest.mark.parametrize("bad", [0.0, -5.0, float("nan"), float("inf")])
def test_invalid_deck_edge_angle_is_refused(bad):
    with pytest.raises(ValueError, match="deck_edge_immersion_deg"):
        _heel_14_deg(deck_edge_immersion_deg=bad)


# ---------------------------------------------------------------------------
# #6241 item 1: displacement/length ratio in long tons and feet
# ---------------------------------------------------------------------------
def test_displacement_length_ratio_uses_long_tons_and_feet():
    """L 150 m, Delta 20000 t: 19684.131 LT, 492.126 ft.

    PNA displacement-length ratio Delta[LT] / (0.01 L[ft])^3
    = 19684.131 / 4.92126^3 = 165.2, inside 30-600. The metric-input form
    20000 / 1.5^3 = 5925.9 failed the same ship.
    """
    expected = (20000.0 / 1.0160469088) / (0.01 * 150.0 / 0.3048) ** 3
    assert expected == pytest.approx(165.153, abs=1e-3)
    result = check_displacement_lwl_ratio(20000.0, 150.0)
    assert result["value"] == pytest.approx(round(expected, 1))
    assert result["status"] == "PASS"
    assert "LT" in result["unit"] and "ft" in result["unit"]


# ---------------------------------------------------------------------------
# #6241 item 2: minimum section modulus C1 C2 L^2 B (Cb + 0.7)
# ---------------------------------------------------------------------------
def test_section_modulus_includes_wave_coefficient():
    """L 150 m, B 25 m, Cb 0.7.

    C1 = 10.75 - ((300 - 150)/100)^1.5 = 10.75 - 1.837117 = 8.912883.
    SM = C1 * 0.01 * 150^2 * 25 * 1.4 = 70188.95 cm^2-m = 7018895 cm^3.
    The coefficient without C1 and the cm^2-m to cm^3 factor gave 7875 cm^3.
    """
    c1 = 10.75 - 1.5**1.5
    expected_cm3 = c1 * 0.01 * 150.0**2 * 25.0 * 1.4 * 100.0
    assert expected_cm3 == pytest.approx(7_018_895.0, abs=1.0)
    below = check_section_modulus(150.0, 25.0, 8.0, 0.7, 7.0e6)
    above = check_section_modulus(150.0, 25.0, 8.0, 0.7, 7.02e6)
    assert below["required"] == pytest.approx(round(expected_cm3), abs=0.5)
    assert below["status"] == "FAIL"
    assert above["status"] == "PASS"


def test_section_modulus_block_coefficient_floor():
    """Cb 0.5 is taken as 0.60: SM = 8.912883 * 150^2 * 25 * 1.3 = 6517546 cm^3."""
    result = check_section_modulus(150.0, 25.0, 8.0, 0.5, 1.0)
    expected = (10.75 - 1.5**1.5) * 150.0**2 * 25.0 * (0.6 + 0.7)
    assert result["required"] == pytest.approx(round(expected), abs=0.5)


@pytest.mark.parametrize("length", [60.0, 89.9, 500.1])
def test_section_modulus_outside_coefficient_range_not_evaluated(length):
    result = check_section_modulus(length, 25.0, 8.0, 0.7, 1.0e9)
    assert result["status"] == "NOT_EVALUATED"
    assert result["pass"] is False
    assert "lwl_m" in result["reason"]


# ---------------------------------------------------------------------------
# #6241: each screen names its source and unit system
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("args", [
    (150.0, 25.0, 8.0, 0.7, 7.02e6),   # evaluated
    (60.0, 25.0, 8.0, 0.7, 1.0e9),     # outside 90-500 m
    (150.0, 25.0, 8.0, None, 7.02e6),  # missing input
])
def test_section_modulus_names_ur_s7_new_ship_basis(args):
    """IACS UR S7 Rev.4 S7.1: Wmin = c L^2 B (Cb + 0.7) k cm^3, c = cn for
    new ships (cs = 0.9 cn applies to ships in service, not screened here)."""
    result = check_section_modulus(*args)
    assert result["code"] == "IACS-UR-S7"
    assert "UR S7 Rev.4" in result["basis"]
    assert "new ships" in result["basis"]
    assert "0.9" in result["basis"] and "k = 1" in result["basis"]


@pytest.mark.parametrize("args", [(20000.0, 150.0), (float("nan"), 150.0)])
def test_displacement_length_band_states_units_and_unsourced_band(args):
    result = check_displacement_lwl_ratio(*args)
    assert result["code"] == "MODULE-SCREEN"
    assert "long tons" in result["basis"] and "feet" in result["basis"]
    assert "not established" in result["basis"]


def test_basis_survives_numpy_and_boolean_inputs():
    """np.int32 inputs evaluate; a NumPy boolean is refused; both keep basis."""
    import numpy as np

    ok = check_section_modulus(np.int32(150), np.int32(25), np.int32(8), 0.7, 7.02e6)
    bad = check_displacement_lwl_ratio(np.True_, np.int32(150))
    assert ok["status"] == "PASS" and ok["code"] == "IACS-UR-S7"
    assert bad["status"] == "NOT_EVALUATED" and bad["code"] == "MODULE-SCREEN"
    assert "not established" in bad["basis"] and "UR S7" in ok["basis"]
