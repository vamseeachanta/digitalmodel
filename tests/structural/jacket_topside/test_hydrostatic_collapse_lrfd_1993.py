"""API RP 2A-LRFD (1993) D.2.5 hoop buckling on the hydrostatic-collapse reference case.

Reference case of row 19 of code variation report CV-2026-001 r2: empty 2000 x 25 mm
tubular, yield 345 MPa, E 200 GPa, 150 m below still water, rings at 4 m.
Pressure 0.01005 MN/m3 x 150 m = 1.5075 MPa (the design head of the case, 60.30 MPa
unfactored hoop stress). Gravity combination, gamma_D = 1.3.

Hand calculation:
    M   = (4000 / 2000) x (2 x 80)^0.5               = 25.298
    M < 0.825 D/t = 66, so Ch = 0.737 / (M - 0.579)   = 0.029815
    Fhe = 2 x 0.029815 x 200000 / 80                 = 149.07 MPa  (< 0.55 Fy = 189.75)
    fh  = 1.3 x 1.5075 x 2000 / 50                   = 78.39 MPa
    UC  = 78.39 / (0.80 x 149.07)                    = 0.657
The report row gives Fhe 149.1 MPa and 0.66, against 0.81 for API RP 2A-WSD (1.23).
With no rings (L = 20 m) it gives 29.6 MPa and 3.31.
"""

import math

import pytest

from digitalmodel.structural.jacket_topside.hydrostatic_checks import (
    api_rp_2a_lrfd_1993_hoop_buckling_uc, hoop_buckling_uc,
)

CASE = {"outer_diameter_mm": 2000.0, "wall_thickness_mm": 25.0, "yield_strength_mpa": 345.0,
        "elastic_modulus_mpa": 200_000.0, "hydrostatic_pressure_mpa": 0.01005 * 150.0}


def _uc(length_mm, factor=1.3, **change):
    return api_rp_2a_lrfd_1993_hoop_buckling_uc(
        **{**CASE, **change}, unstiffened_length_mm=length_mm, pressure_load_factor=factor)


def test_reference_case_rings_at_4_m():
    result = _uc(4000.0)
    M = 2.0 * math.sqrt(160.0)
    Fhe = 2.0 * 0.737 / (M - 0.579) * 200_000.0 / 80.0
    fh = 1.3 * 1.5075 * 2000.0 / 50.0
    assert result["M"] == pytest.approx(25.30, abs=0.005)
    assert result["Fhe_mpa"] == pytest.approx(Fhe)
    assert result["Fhe_mpa"] == pytest.approx(149.1, abs=0.05)
    assert result["Fhc_mpa"] == result["Fhe_mpa"]
    assert result["fh_mpa"] == pytest.approx(fh)
    assert result["unity_check"] == pytest.approx(fh / (0.8 * Fhe))
    assert round(result["unity_check"], 2) == 0.66
    assert result["edition"] == "API RP 2A-LRFD, 1st edition (July 1993)"


def test_ratio_to_wsd_end():
    # API RP 2A-WSD Eq. 3.2.5-1 on the same case, in ksi and inches.
    wsd = hoop_buckling_uc(2000 / 25.4, 25 / 25.4, 345 / 6.894757, 200_000 / 6.894757,
                           1.5075 / 6.894757, 4000 / 25.4)["unity_check"]
    assert round(wsd, 2) == 0.81
    assert wsd / _uc(4000.0)["unity_check"] == pytest.approx(1.23, abs=0.005)


def test_no_rings_and_storm():
    no_rings = _uc(20_000.0)
    assert no_rings["Fhe_mpa"] == pytest.approx(29.6, abs=0.05)
    assert round(no_rings["unity_check"], 2) == 3.31
    # Storm: head 151.37 m, gamma_D 1.1, page 0.56.
    storm = _uc(4000.0, factor=1.1, hydrostatic_pressure_mpa=0.01005 * 151.37)
    assert round(storm["unity_check"], 2) == 0.56


@pytest.mark.parametrize("M, dt, expected", [
    (130.0, 80.0, 0.44 / 80.0),
    (70.0, 80.0, 0.44 / 80.0 + 0.21 * 80.0 ** 3 / 70.0 ** 4),
    (1.6, 80.0, 0.737 / (1.6 - 0.579)),
    (1.59, 80.0, 0.80),
])
def test_ch_ranges(M, dt, expected):
    from digitalmodel.structural.jacket_topside.hydrostatic_checks import (
        lrfd_1993_hoop_buckling_coefficient,
    )
    assert lrfd_1993_hoop_buckling_coefficient(M, dt) == pytest.approx(expected)


def test_inelastic_range():
    # D/t 40, L/D 1: M = (2 x 40)^0.5 = 8.944, Ch = 0.737 / 8.365 = 0.08810,
    # Fhe = 2 x 0.0881 x 200000 / 40 = 881 MPa > 0.55 Fy, so Fhc = min(0.7 Fy (Fhe/Fy)^0.4, Fy) = Fy.
    result = _uc(1000.0, wall_thickness_mm=25.0, outer_diameter_mm=1000.0)
    assert result["Fhe_mpa"] > 0.55 * 345.0
    assert result["Fhc_mpa"] == pytest.approx(345.0)
    mid = _uc(2000.0, wall_thickness_mm=25.0, outer_diameter_mm=1000.0)  # Fhe 425.5 MPa
    expected = min(0.7 * 345.0 * (mid["Fhe_mpa"] / 345.0) ** 0.4, 345.0)
    assert mid["Fhe_mpa"] > 0.55 * 345.0 and mid["Fhc_mpa"] == pytest.approx(expected)
    assert mid["Fhc_mpa"] < 345.0


@pytest.mark.parametrize("change, message", [
    ({"elastic_modulus_mpa": 0.0}, "elastic_modulus_mpa"),
    ({"yield_strength_mpa": math.nan}, "yield_strength_mpa"),
    ({"hydrostatic_pressure_mpa": -0.1}, "hydrostatic_pressure_mpa"),
])
def test_inputs_are_checked(change, message):
    with pytest.raises(ValueError, match=message):
        _uc(4000.0, **change)
    with pytest.raises(ValueError, match="pressure_load_factor"):
        _uc(4000.0, factor=0.0)
