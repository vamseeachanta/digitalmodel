"""Input sweep #5364 (PRO-58): fender and self-righting checks refuse bad inputs."""

import math

import pytest

from digitalmodel.tug.fendering import berthing_energy
from digitalmodel.tug.stability_girting import angle_of_vanishing_stability, is_self_righting

# E = 0.5 x 3,000 t x 0.3^2 x 1.5 x 0.7 x 1.0 = 141.75 kJ against a 100 kJ fender.
BASE = dict(displacement_t=3_000.0, approach_speed_m_s=0.3, fender_rated_energy_kj=100.0)


def test_valid_berthing_keeps_its_answer():
    r = berthing_energy(**BASE)
    assert r.berthing_energy_kj == pytest.approx(141.75)
    assert r.adequate is False


@pytest.mark.parametrize(
    "name, value",
    [
        ("mass_coefficient", -1.5),          # main: E = -141.75 kJ, adequate
        ("eccentricity_coefficient", -0.7),  # main: adequate
        ("softness_coefficient", -1.0),      # main: adequate
        ("fender_rated_energy_kj", -100.0),
        ("mass_coefficient", math.nan),
        ("displacement_t", math.nan),
        ("approach_speed_m_s", math.nan),
    ],
)
def test_bad_berthing_input_is_refused(name, value):
    with pytest.raises(ValueError, match="must be"):
        berthing_energy(**dict(BASE, **{name: value}))


# Positive GZ up to 60 degrees only: not self-righting at the 90-degree default.
GZ = [(0.0, 0.0), (30.0, 0.3), (60.0, 0.0), (90.0, -0.3)]


def test_valid_threshold_keeps_its_answer():
    assert is_self_righting(GZ) is False
    assert is_self_righting(GZ, threshold_deg=45.0) is True


@pytest.mark.parametrize("threshold", [-90.0, 0.0, math.nan, 270.0])
def test_bad_threshold_is_refused(threshold):
    # Main: a threshold of -90 degrees reports the boat self-righting.
    with pytest.raises(ValueError, match="threshold_deg"):
        is_self_righting(GZ, threshold_deg=threshold)


# Positive GZ to 100 degrees: self-righting at the 90-degree default.
GOOD = [(0.0, 0.0), (30.0, 0.4), (60.0, 0.5), (100.0, 0.0), (120.0, -0.2)]


def test_valid_curve_keeps_its_answer():
    assert angle_of_vanishing_stability(GOOD) == pytest.approx(100.0)
    assert angle_of_vanishing_stability(GZ) == pytest.approx(60.0)
    assert is_self_righting(GOOD) is True


def test_curve_negative_after_upright_has_no_range():
    # Main: the scan only looked for a positive-to-negative step, missed this
    # curve and returned the last heel, 90 degrees -> self-righting.
    capsizing = [(0.0, 0.0), (30.0, -0.3), (60.0, -0.1), (90.0, -0.2)]
    assert angle_of_vanishing_stability(capsizing) == 0.0
    assert is_self_righting(capsizing, threshold_deg=45.0) is False


@pytest.mark.parametrize(
    "curve",
    [
        [(0.0, 0.0), (30.0, math.nan), (60.0, 0.0), (90.0, -0.3)],  # main: self-righting
        [(0.0, 0.0), (math.nan, 0.3), (60.0, 0.0), (90.0, -0.3)],
        [(0.0, 0.0), (60.0, 0.3), (30.0, 0.0), (90.0, -0.3)],
    ],
)
def test_bad_curve_is_refused(curve):
    with pytest.raises(ValueError, match="gz_curve"):
        is_self_righting(curve, threshold_deg=45.0)
