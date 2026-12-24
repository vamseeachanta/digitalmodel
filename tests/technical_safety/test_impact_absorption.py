"""Hand checks for local denting and fender energy (#3840, first slice).

Curve: DNV-RP-C204 (October 2010) Sec. 3.6, Eq. (3.6). Hand values from the
issue: D = 1.0 m, t = 25 mm, f_y = 355 MPa, B/D = 0 (c1 = 22, c2 = 0.55).
"""

import math

import pytest

from digitalmodel.technical_safety.impact_absorption import (
    TubularDentInput,
    dent_depth_for_energy,
    dent_energy_j,
    dent_resistance_n,
    fender_response,
)


def _tube(**kw):
    base = dict(diameter_m=1.0, wall_thickness_m=0.025,
                yield_strength_pa=355e6, contact_width_m=0.0)
    base.update(kw)
    return TubularDentInput(**base)


def test_issue_hand_check_resistance_and_energy():
    tube = _tube()
    assert tube.c1 == 22.0
    assert tube.c2 == pytest.approx(0.55)
    # R_c = 355e6 * 0.025^2 / 4 * sqrt(40) = 0.350815 MN
    assert tube.characteristic_resistance_n == pytest.approx(350815.18, rel=1e-7)
    # R = 0.3508 * 22 * 0.1^0.55 = 2.175 MN
    assert dent_resistance_n(tube, 0.10) / 1e6 == pytest.approx(2.175, abs=5e-4)
    # E = R_c c1 D (0.1)^1.55 / 1.55 = 0.1403 MJ
    assert dent_energy_j(tube, 0.10) / 1e6 == pytest.approx(0.1403, abs=5e-5)


def test_inverse_returns_the_dent_depth():
    tube = _tube()
    result = dent_depth_for_energy(tube, dent_energy_j(tube, 0.10))
    assert result.dent_depth_m == pytest.approx(0.100, rel=1e-12)
    assert result.dent_depth_ratio == pytest.approx(0.100, rel=1e-12)
    assert "DNV-RP-C204" in result.citation


def test_contact_width_constants():
    tube = _tube(contact_width_m=1.0)  # B/D = 1, the Sec. 3.6 default
    assert tube.c1 == pytest.approx(23.2)
    assert tube.c2 == pytest.approx(1.925 / 4.5)


@pytest.mark.parametrize("n, k", [(0.0, 1.0), (0.2, 1.0), (0.4, 0.6), (0.6, 0.0), (0.9, 0.0)])
def test_axial_reduction_factor(n, k):
    assert _tube(axial_utilisation=n).k == pytest.approx(k)


def test_energy_is_integral_of_resistance():
    tube = _tube(contact_width_m=0.5, axial_utilisation=0.3)
    n = 20000
    h = 0.2 / n
    integral = sum(dent_resistance_n(tube, (i + 0.5) * h) for i in range(n)) * h
    assert dent_energy_j(tube, 0.2) == pytest.approx(integral, rel=1e-4)


def test_refusals():
    with pytest.raises(ValueError, match="edition"):
        _tube(edition="NORSOK N-004:uncited")
    with pytest.raises(ValueError, match="B/D"):
        _tube(contact_width_m=2.5)
    with pytest.raises(ValueError, match="w_d/D"):
        dent_resistance_n(_tube(), 0.6)
    with pytest.raises(ValueError, match="exceeds"):
        dent_depth_for_energy(_tube(), 10e6)
    with pytest.raises(ValueError, match="k = 0"):
        dent_depth_for_energy(_tube(axial_utilisation=0.7), 1e5)
    with pytest.raises(ValueError, match="finite"):
        _tube(diameter_m=math.nan)


def test_linear_fender_hand_check():
    # k = 20 MN/m, E = 0.5 MJ: deflection sqrt(2E/k) = 0.2236 m,
    # reaction sqrt(2Ek) = 4.472 MN.
    result = fender_response([0.0, 1.0], [0.0, 20e6], 0.5e6)
    assert result.deflection_m == pytest.approx(math.sqrt(0.05))
    assert result.reaction_n == pytest.approx(math.sqrt(2e13))
    assert result.capacity_j == pytest.approx(10e6)


def test_piecewise_fender_and_bottoming_out():
    x, f = [0.0, 0.1, 0.3], [0.0, 1e6, 1e6]
    # first segment holds 0.05 MJ; then constant 1 MN.
    result = fender_response(x, f, 0.15e6)
    assert result.deflection_m == pytest.approx(0.2)
    assert result.reaction_n == pytest.approx(1e6)
    with pytest.raises(ValueError, match="bottoms out"):
        fender_response(x, f, 0.26e6)
    with pytest.raises(ValueError, match="strictly increasing"):
        fender_response([0.0, 0.1, 0.1], [0.0, 1.0, 2.0], 0.01)
