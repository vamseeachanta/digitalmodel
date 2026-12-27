"""Initial-penetration backbone of the non-linear seabed soil model (#7322).

Equations from the OrcaFlex help topic "Seabed nonlinear soil model theory"
(Randolph and Quiggin 2009). Expected values are worked by hand below.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.seabed_nonlinear_soil import (
    SeabedSoilModelError,
    bearing_factor,
    initial_penetration_curve,
    initial_penetration_resistance_kn_per_m,
    ultimate_penetration_resistance_kn_per_m,
)

PARAMS = dict(a=6.0, b=0.25)
SOIL = dict(contact_diameter_m=0.5, su_mudline_kpa=2.0, su_gradient_kpa_per_m=1.5, **PARAMS)


def test_bearing_factor_power_law_and_shallow_branch():
    # z/D = 0.5: 6 * 0.5^0.25 = 5.045378491522287
    assert bearing_factor(0.5, **PARAMS) == pytest.approx(6.0 * 0.5**0.25, rel=1e-15)
    # z/D = 0.025 (< 0.1): Nc(0.1) (10 z/D)^0.5 = 6 * 0.1^0.25 * 0.25^0.5
    assert bearing_factor(0.025, **PARAMS) == pytest.approx(6.0 * 0.1**0.25 * 0.5, rel=1e-15)
    assert bearing_factor(0.0, **PARAMS) == 0.0


def test_bearing_factor_is_continuous_at_the_branch_edge():
    # z/D built as callers build it: z = 0.03 m on D = 0.3 m is 0.0999... in floats.
    edge = 6.0 * 0.1**0.25
    assert bearing_factor(0.03 / 0.3, **PARAMS) == pytest.approx(edge, rel=1e-12)
    assert bearing_factor(0.1, **PARAMS) == pytest.approx(edge, rel=1e-15)
    below = bearing_factor(0.1 * (1 - 1e-6), **PARAMS)
    assert below < edge and below == pytest.approx(edge, rel=1e-6)


def test_ultimate_resistance_hand_value():
    # z = 0.1 m, D = 0.5: z/D = 0.2, Nc = 6 * 0.2^0.25, su = 2 + 1.5 * 0.1 = 2.15 kPa
    expected = 6.0 * 0.2**0.25 * 2.15 * 0.5
    assert ultimate_penetration_resistance_kn_per_m(penetration_m=0.1, **SOIL) == pytest.approx(
        expected, rel=1e-14)


def test_initial_penetration_hand_value_and_half_point():
    # Kmax = 200: zeta = 0.1 * 200 / 0.5 = 40, H = 40 / 41
    pu = 6.0 * 0.2**0.25 * 2.15 * 0.5
    p = initial_penetration_resistance_kn_per_m(penetration_m=0.1, k_max=200.0, **SOIL)
    assert p == pytest.approx(40.0 / 41.0 * pu, rel=1e-14)
    # At z = D / Kmax the hyperbolic factor is exactly one half.
    z_half = 0.5 / 200.0
    p_half = initial_penetration_resistance_kn_per_m(penetration_m=z_half, k_max=200.0, **SOIL)
    pu_half = ultimate_penetration_resistance_kn_per_m(penetration_m=z_half, **SOIL)
    assert p_half == pytest.approx(0.5 * pu_half, rel=1e-14)


@pytest.mark.parametrize("z_over_d,published", [(0.001, 167.0), (0.005, 100.0), (0.02, 40.0)])
def test_normalised_secant_stiffness_matches_paper(z_over_d, published):
    # Randolph and Quiggin (2009) p. 5: Kmax = 200 gives 167, 100 and 40.
    d = 0.35
    z = z_over_d * d
    soil = {**SOIL, "contact_diameter_m": d}
    p = initial_penetration_resistance_kn_per_m(penetration_m=z, k_max=200.0, **soil)
    pu = ultimate_penetration_resistance_kn_per_m(penetration_m=z, **soil)
    assert (p / z) / (pu / d) == pytest.approx(published, abs=0.5)
    assert (p / z) / (pu / d) == pytest.approx(200.0 / (1.0 + 200.0 * z_over_d), rel=1e-12)


def test_curve_first_last_and_secant_stiffness():
    z = np.array([0.0, 0.0025, 0.1, 0.25], dtype=np.float32)
    out = initial_penetration_curve(penetrations_m=z, k_max=200.0, **SOIL)
    assert out["resistance_kn_per_m"][0] == 0.0
    assert out["secant_stiffness_kpa"][0] == 0.0  # limit of P/z as z -> 0 (P ~ z^1.5)
    last = initial_penetration_resistance_kn_per_m(penetration_m=float(z[-1]), k_max=200.0, **SOIL)
    assert out["resistance_kn_per_m"][-1] == pytest.approx(last, rel=1e-14)
    assert out["secant_stiffness_kpa"][-1] == pytest.approx(last / 0.25, rel=1e-14)
    assert np.all(np.diff(out["resistance_kn_per_m"]) > 0)
    assert out["clause_locator"] == "not established"


def test_curve_accepts_int32_and_empty():
    out = initial_penetration_curve(penetrations_m=np.array([0, 1], dtype=np.int32),
                                    k_max=np.int32(200), **{**SOIL, "contact_diameter_m": 2})
    assert out["resistance_kn_per_m"][1] == pytest.approx(
        initial_penetration_resistance_kn_per_m(penetration_m=1.0, k_max=200.0,
                                                **{**SOIL, "contact_diameter_m": 2.0}))
    assert initial_penetration_curve(penetrations_m=[], k_max=200.0, **SOIL)[
        "resistance_kn_per_m"].shape == (0,)


BAD_SCALARS = [float("nan"), math.inf, None, True, np.bool_(True), "1.0", 1 + 0j,
               np.timedelta64(1, "s"), np.datetime64("2026-01-01"), np.ma.masked]


@pytest.mark.parametrize("bad", BAD_SCALARS)
@pytest.mark.parametrize("name", ["penetration_m", "contact_diameter_m", "su_mudline_kpa",
                                  "su_gradient_kpa_per_m", "a", "b", "k_max"])
def test_every_scalar_input_refuses_bad_values(name, bad):
    kwargs = dict(penetration_m=0.1, k_max=200.0, **SOIL)
    kwargs[name] = bad
    with pytest.raises(SeabedSoilModelError):
        initial_penetration_resistance_kn_per_m(**kwargs)


@pytest.mark.parametrize("name,value", [("penetration_m", -0.01), ("contact_diameter_m", 0.0),
                                        ("su_mudline_kpa", -1.0), ("su_gradient_kpa_per_m", -0.1),
                                        ("a", 0.0), ("b", 0.0), ("k_max", 0.0)])
def test_out_of_domain_values_are_refused(name, value):
    kwargs = dict(penetration_m=0.1, k_max=200.0, **SOIL)
    kwargs[name] = value
    with pytest.raises(SeabedSoilModelError):
        initial_penetration_resistance_kn_per_m(**kwargs)


def test_zero_strength_profile_is_refused():
    with pytest.raises(SeabedSoilModelError, match="strength"):
        ultimate_penetration_resistance_kn_per_m(
            penetration_m=0.1, **{**SOIL, "su_mudline_kpa": 0.0, "su_gradient_kpa_per_m": 0.0})
    # A zero mudline strength with a gradient is a valid deepwater profile.
    assert ultimate_penetration_resistance_kn_per_m(
        penetration_m=0.1, **{**SOIL, "su_mudline_kpa": 0.0}) > 0.0


@pytest.mark.parametrize("bad", [[0.0, float("nan")], [0.0, -0.1], [0.0, True],
                                 np.ma.array([0.0, 0.1], mask=[False, True]),
                                 np.array([1 + 0j]), ["0.1"], None])
def test_curve_refuses_bad_arrays(bad):
    with pytest.raises(SeabedSoilModelError):
        initial_penetration_curve(penetrations_m=bad, k_max=200.0, **SOIL)
