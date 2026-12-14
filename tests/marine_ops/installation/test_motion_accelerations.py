"""Point accelerations from the public ABS example and analytic motion cases."""

import warnings
from dataclasses import replace
from math import pi, radians

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.motion_accelerations import (
    ABSDesign,
    Harmonic,
    abs_accelerations,
    harmonic_accelerations,
    spectral_accelerations,
)


# ABS Guide for Certification of Container Securing Systems (February 2017),
# Appendix 1, pp. 81-82. Use the printed roll motion. Pitch and its centre
# follow 6/3.5.2(b) and do not enter the published Condition A results.
SAMPLE = ABSDesign(
    length_m=215.0,
    beam_m=32.2,
    gm_m=1.0,
    roll_deg=22.04,
    roll_period_s=25.76,
    pitch_deg=6.0,
    pitch_period_s=7.3936,
    centre_m=(96.75, 0.0, 11.125),
)


def test_abs_appendix_1_table_2():
    """Reproduce all four tiers of Appendix 1, Table 2, printed page 82.

    ABS, Guide for Certification of Container Securing Systems, February 2017.
    Allow one last printed digit in g for the rounded angle and period.
    """
    tiers = {
        "first": (22.650, 0.4776),
        "second": (25.266, 0.4836),
        "third": (27.882, 0.4897),
        "fourth": (30.498, 0.4958),
    }
    points = {name: (140.0, 14.88, z) for name, (z, _) in tiers.items()}
    results = abs_accelerations(points, SAMPLE)
    for name, (_, transverse) in tiers.items():
        case = results[name].roll_heave
        assert case.transverse_g == pytest.approx(transverse, abs=0.0001)
        assert case.longitudinal_g == 0
        assert case.vertical_max_g == pytest.approx(1.1481, abs=0.0001)
        assert case.vertical_min_g == 1.0


def test_abs_pitch_arms_and_gravity():
    # Synthetic 30 deg pitch gives sin(phi)=1/2. Both arms are negative.
    design = replace(SAMPLE, pitch_deg=30, pitch_period_s=10)
    case = abs_accelerations({"aft": (76.75, -4, 1.125)}, design)["aft"].pitch_heave
    assert case.transverse_g == 0
    assert case.longitudinal_g == pytest.approx(1.2012 / 2 + 0.2103)
    assert case.vertical_max_g == pytest.approx(1.2012 * np.sqrt(3) / 2 + 0.4206)
    assert case.vertical_min_g == pytest.approx(1.2012 * np.sqrt(3) / 2 - 0.4206)


@pytest.mark.parametrize("beam, a0", [(36.1, 0.15675), (40, 0.1123), (80, 0)])
def test_abs_heave_and_position_factors(beam, a0):
    design = replace(SAMPLE, beam_m=beam, gm_m=4, roll_deg=0)
    cases = abs_accelerations({"ap": (0, 0, 0), "fp": (215, 0, 0)}, design)
    assert cases["ap"].roll_heave.vertical_max_g == pytest.approx(1 + 1.5 * a0)
    assert cases["fp"].roll_heave.vertical_max_g == pytest.approx(1 + 1.7 * a0)


def test_harmonic_distinct_periods_gravity_and_signed_offsets():
    # Journee & Massie (2001), Eqs. 8.58-8.60. At zero time, roll
    # and pitch have angular accelerations -0.1 and -0.8 rad/s^2.
    with pytest.warns(UserWarning, match="10 degrees"):
        results = harmonic_accelerations(
            {"centre": (10, 2, 3), "deck": (15, -2, 9)},
            centre_m=(10, 2, 3),
            roll_deg=Harmonic(np.degrees(0.1), 2 * pi),
            pitch_deg=Harmonic(np.degrees(0.2), pi),
            heave_m=Harmonic(2, 2 * pi),
        )
    assert results["centre"].transverse_m_s2 == pytest.approx(0.1 * 9.81)
    assert results["deck"].transverse_m_s2 == pytest.approx(0.1 * 9.81 + 0.6)
    assert results["deck"].longitudinal_m_s2 == pytest.approx(-0.2 * 9.81 - 4.8)
    assert results["deck"].vertical_m_s2 == pytest.approx(-2 + 0.4 + 4)


@pytest.mark.parametrize("rotation", ["roll_deg", "pitch_deg", "yaw_deg"])
def test_harmonic_warns_above_small_angle_guidance(rotation):
    # The 22 degree roll case exceeds the documented first-order guidance.
    with pytest.warns(UserWarning, match="10 degrees"):
        result = harmonic_accelerations(
            {"p": (0, 0, 0)}, **{rotation: Harmonic(22, 10)}
        )["p"]
    # Guidance must not clip the supplied amplitude or change the linear model.
    expected = radians(22) * 9.81
    if rotation == "roll_deg":
        assert result.transverse_m_s2 == pytest.approx(expected)
    elif rotation == "pitch_deg":
        assert result.longitudinal_m_s2 == pytest.approx(-expected)
    else:
        assert result == (0, 0, 0)


@pytest.mark.parametrize("rotation", ["roll_deg", "pitch_deg", "yaw_deg"])
def test_harmonic_at_small_angle_limit_has_no_warning(rotation):
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        harmonic_accelerations({"p": (0, 0, 0)}, **{rotation: Harmonic(10, 10)})
    assert not caught


def test_harmonic_phase_and_time():
    a = harmonic_accelerations(
        {"p": (4, 5, 0)},
        time_s=pi / 2,
        surge_m=Harmonic(1, 2 * pi, 90),
        sway_m=Harmonic(2, pi),
        yaw_deg=Harmonic(1, 2 * pi, -90),
    )["p"]
    assert a.longitudinal_m_s2 == pytest.approx(1 + 5 * radians(1))
    assert a.transverse_m_s2 == pytest.approx(8 - 4 * radians(1))


@pytest.mark.parametrize("spectrum", ["jonswap", "pm"])
def test_spectral_constant_acceleration_transfer(spectrum):
    # Choose heave RAO so that |H_acc|=5 throughout. RMS=5 Hs/4.
    omega = np.geomspace(0.01, 100, 10001)
    raos = np.zeros((len(omega), 6), complex)
    raos[:, 2] = (3 + 4j) / omega**2
    case = spectral_accelerations(
        {"p": (0, 0, 0)},
        omega,
        raos,
        hs_m=2,
        tp_s=8,
        spectrum_type=spectrum,
    )["p"]
    assert case.rms.vertical_m_s2 == pytest.approx(2.5, rel=1e-6)
    assert case.significant.vertical_m_s2 == pytest.approx(5, rel=1e-6)
    assert case.rms.longitudinal_m_s2 == case.rms.transverse_m_s2 == 0


def test_complex_quadrature_and_cancellation_at_two_points():
    omega = np.geomspace(0.01, 100, 10001)
    raos = np.zeros((len(omega), 6), complex)
    raos[:, 2] = (1 + 1j) / omega**2
    raos[:, 3] = -1j / omega**2
    raos[:, 4] = 1 / omega**2
    results = spectral_accelerations(
        {"origin": (0, 0, 0), "node": (1, 1, 0)}, omega, raos, hs_m=4, tp_s=8
    )
    assert results["origin"].rms.vertical_m_s2 == pytest.approx(np.sqrt(2), rel=1e-6)
    assert results["node"].rms.vertical_m_s2 == pytest.approx(0.0, abs=1e-12)


@pytest.mark.parametrize("args", [(-1, 1), (1, 0), (np.nan, 1), (0, 1, np.inf)])
def test_invalid_harmonic(args):
    with pytest.raises(ValueError):
        Harmonic(*args)


def test_complex_interference_on_irregular_pm_grid():
    omega = np.array([0.5, 1.0, 1.25, 2.0])
    raos = np.zeros((4, 6), complex)
    raos[:, 3] = 0.1j
    raos[:, 4] = -0.2
    raos[:, 5] = 0.3
    # Offset (2, 3, 4) m. Cancel roll in heave, pitch and yaw in surge.
    raos[:, 2] = -0.3j
    raos[:, 0] = 0.8 + 0.9
    raos[:, 1] = -0.6
    case = spectral_accelerations(
        {"p": (12, 3, 6)},
        omega,
        raos,
        centre_m=(10, 0, 2),
        hs_m=4,
        tp_s=2 * pi,
        spectrum_type="pm",
    )["p"]
    # PM with wp=1, Hs=4. Trapezoid weights use the actual intervals.
    weights = np.array([0.25, 0.375, 0.5, 0.375])
    energy = weights * 5 * np.exp(-1.25 / omega**4) / omega**5
    assert case.rms.vertical_m_s2 == pytest.approx(
        np.linalg.norm(0.4 * omega**2 * np.sqrt(energy))
    )
    assert case.rms.longitudinal_m_s2 == pytest.approx(
        0.2 * 9.81 * np.sqrt(energy.sum())
    )
    expected = 0.1 * (9.81 + 4 * omega**2)
    assert case.rms.transverse_m_s2 == pytest.approx(np.sqrt(energy @ expected**2))
    peaked = spectral_accelerations(
        {"p": (12, 3, 6)},
        omega,
        raos,
        centre_m=(10, 0, 2),
        hs_m=4,
        tp_s=2 * pi,
    )["p"]
    assert peaked.rms.vertical_m_s2 != pytest.approx(case.rms.vertical_m_s2)


@pytest.mark.parametrize(
    "bad",
    [
        {"roll_period_s": 0},
        {"pitch_deg": -1},
        {"gm_m": np.nan},
        {"centre_m": (0, 1, 0)},
        {"beam_m": -1},
    ],
)
def test_invalid_design(bad):
    with pytest.raises(ValueError):
        abs_accelerations({"p": (0, 0, 0)}, replace(SAMPLE, **bad))


@pytest.mark.parametrize(
    "bad",
    [
        {"omega_rad_s": [1, 1]},
        {"omega_rad_s": [0, 1]},
        {"omega_rad_s": [1, np.nan]},
        {"raos": np.zeros((6, 2))},
        {"raos": np.full((2, 6), np.inf)},
        {"hs_m": -1},
        {"tp_s": 0},
        {"gamma": 0},
        {"spectrum_type": "JONSWAP", "gamma": np.nan},
        {"spectrum_type": "flat"},
        {"points": {"p": (0, np.inf, 0)}},
        {"points": {" ": (0, 0, 0)}},
    ],
)
def test_invalid_spectral_inputs(bad):
    inputs = dict(
        points={"p": (0, 0, 0)},
        omega_rad_s=[1, 2],
        raos=np.zeros((2, 6)),
        hs_m=3,
        tp_s=8,
    )
    with pytest.raises(ValueError):
        spectral_accelerations(**(inputs | bad))
