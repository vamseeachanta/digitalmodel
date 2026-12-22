"""DNV-RP-C201 Eq. (6.7) kappa branches and Eq. (7.34) flat-bar fET.

Checked on the page images of DNV-RP-C201 (October 2002, amended October
2008): Sec. 6.3 Eq. (6.6) to (6.9), p. 11; Sec. 7.5.2 Eq. (7.34), p. 19.
"""

import math

import pytest

from digitalmodel.infrastructure.calculations.plate_buckling import (
    UltimateStrengthCalculator,
    dnv_c201_kappa,
)
from digitalmodel.structural.structural_analysis.models import STEEL_AH36
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)


@pytest.mark.parametrize("lambda_c, kappa", [
    (0.1, 1.0),
    (0.2, 1.0),
    # mu = 0.168; (2.168 - sqrt(2.168^2 - 4)) / 2 = (2.168 - 0.836794) / 2
    (1.0, 0.665603),
    # upper branch: 1 / (2 x 4) + 0.07
    (2.0, 0.195),
    # 1 / 18 + 0.07
    (3.0, 0.125556),
])
def test_kappa_branches_hand_checked(lambda_c, kappa):
    assert dnv_c201_kappa(lambda_c) == pytest.approx(kappa, abs=5e-7)


def test_upper_branch_lower_than_quadratic_root_at_two():
    # The quadratic root continued to lambda_c = 2 gives 0.2229; Eq. 6.7 gives 0.195.
    mu = 0.21 * 1.8
    term = 1 + mu + 4
    quadratic = (term - math.sqrt(term ** 2 - 16)) / 8
    assert quadratic == pytest.approx(0.2229, abs=1e-4)
    assert dnv_c201_kappa(2.0) < quadratic


def test_upper_branch_crosses_quadratic_root_above_two():
    # The upper branch is not lower everywhere above 2: the curves cross near
    # lambda_c = 2.4329, and at 3 the upper branch (0.125556) exceeds the
    # continued quadratic root (0.103563).
    mu = 0.21 * 2.8
    term = 1 + mu + 9
    quadratic = (term - math.sqrt(term ** 2 - 36)) / 18
    assert quadratic == pytest.approx(0.103563, abs=1e-6)
    assert dnv_c201_kappa(3.0) > quadratic


def test_transverse_resistance_omitted_and_explicit_k4_factor():
    # Paired regression for the k4_factor default (#5721). Same case as below,
    # t = 10 mm. Omitting the argument applies Eq. (6.7): 69.125 MPa.
    # An explicit 1.0 is kappa = 1, so the bracket is unity: 355 / 1.15 = 308.696 MPa
    # (before #5721 the same call gave 21.854 MPa).
    calc = UltimateStrengthCalculator.calculate_dnv_transverse_resistance
    omitted = calc(355, 206000, 10, 800, 2400, pressure=0.0, material_factor=1.15)
    explicit_one = calc(355, 206000, 10, 800, 2400, k4_factor=1.0, pressure=0.0, material_factor=1.15)
    assert omitted == pytest.approx(69.125, abs=1e-3)
    assert explicit_one == pytest.approx(308.696, abs=1e-3)


def test_transverse_resistance_hand_checked():
    # fy 355 MPa, E 206000 MPa, t 10, s 800, l 2400, no pressure, gamma_M 1.15.
    # lambda_c = 1.1 x 80 x sqrt(355/206000) = 3.65311 -> kappa = 1/(2 x 13.34524) + 0.07 = 0.1074665
    # a = 1.3 x 10/2400 x sqrt(206000/355) = 0.1304823
    # sigma_yRd = (0.1304823 + 0.1074665 x 0.8695177) x 355 / 1.15 = 69.125 MPa
    lam = 1.1 * 80 * math.sqrt(355 / 206000)
    assert lam == pytest.approx(3.65311, abs=1e-5)
    actual = UltimateStrengthCalculator.calculate_dnv_transverse_resistance(355, 206000, 10, 800, 2400, None, 0.0, 1.15)
    assert actual == pytest.approx(69.125, abs=1e-3)


def test_flatbar_fet_includes_eq_7_34_term():
    # Flat bar 250 x 10, l_T = 2400, beta = 1, G = 206000 / 2.6 = 79230.769 MPa:
    # fET = (1 + 2 (250/2400)^2) x 79230.769 x (10/250)^2 = 1.0217014 x 126.76923 = 129.52030 MPa
    # (126.769 MPa without the term).
    stiff = StiffenerGeometry(web_height=250.0, web_thickness=10.0, flange_width=0.0,
                              flange_thickness=0.0, spacing=800.0, section_type="flatbar")
    panel = StiffenedPanelGeometry(plate_length=2400.0, plate_thickness=12.0, stiffener=stiff)
    result = StiffenedPanelBucklingAnalyzer(STEEL_AH36).torsional_buckling(panel, 100.0, beta=1.0)
    assert result["fET"] == pytest.approx(129.52030, abs=1e-4)
