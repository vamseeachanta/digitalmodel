"""Static pipe embedment from penetration resistance (#7322).

Reference values were computed with groundhog 0.15.0
(``groundhog.pipelinescables.stability.penetration``; functions
``penetratedarea``, ``embedment_undrained_method2`` and ``embedment_drained``
with ``Ngamma_theory='Vesic'``), roots by ``scipy.optimize.brentq``. They are a
second implementation of the same equations, not an independent validation:
the DNV-RP-F114 clause locators are not established in this slice.
"""

import math

import pytest

from digitalmodel.geotechnical.pipe_embedment import (
    PipeEmbedmentError,
    contact_width_m,
    drained_penetration_resistance_kn_per_m,
    penetrated_area_m2,
    static_embedment,
    undrained_penetration_resistance_kn_per_m,
)


def test_contact_width_and_area_match_circular_segment():
    # z = 0.05 m on D = 0.5 m: half-chord 0.15 m, segment r^2 (theta - sin cos theta).
    assert contact_width_m(0.5, 0.05) == pytest.approx(0.3, rel=1e-12)
    theta = math.asin(0.6)
    assert penetrated_area_m2(0.5, 0.05) == pytest.approx(
        0.0625 * (theta - 0.6 * 0.8), rel=1e-12)
    assert penetrated_area_m2(0.5, 0.05) == pytest.approx(0.010218819299580274, rel=1e-9)
    # Beyond half the diameter the displaced area grows by D per metre.
    assert contact_width_m(0.5, 0.3) == 0.5
    assert penetrated_area_m2(0.5, 0.3) == pytest.approx(0.12317477042468103, rel=1e-12)
    assert penetrated_area_m2(0.3239, 0.1) == pytest.approx(0.02163362887593709, rel=1e-9)


@pytest.mark.parametrize("z, su, expected", [
    (0.1, 3.0, 6.270266304913704),
    (0.01, 2.0, 1.5289604111295414),
])
def test_undrained_resistance_matches_groundhog(z, su, expected):
    assert undrained_penetration_resistance_kn_per_m(0.5, z, su, 6.0) == pytest.approx(
        expected, rel=1e-9)


@pytest.mark.parametrize("z, expected", [
    (0.05, 21.612943614074766),   # inside the active zone: z0 = 0
    (0.2, 61.062169332660915),    # depth term active
])
def test_drained_resistance_matches_groundhog(z, expected):
    assert drained_penetration_resistance_kn_per_m(0.5, z, 10.0, 35.0) == pytest.approx(
        expected, rel=1e-9)


def test_static_embedment_undrained_linear_profile():
    result = static_embedment(
        diameter_m=0.5, submerged_weight_kn_per_m=2.0, drainage="undrained",
        su_mudline_kpa=1.0, su_gradient_kpa_per_m=1.5,
        gamma_submerged_kn_per_m3=6.0)
    assert result.penetration_m == pytest.approx(0.056732726899745387, rel=1e-7)
    assert result.z_over_d == pytest.approx(0.11346545379949077, rel=1e-7)
    assert result.resistance_kn_per_m == pytest.approx(2.0, rel=1e-9)
    assert "DNV-RP-F114" in result.reference
    assert result.clause_locator == "not established"


def test_static_embedment_drained():
    result = static_embedment(
        diameter_m=0.5, submerged_weight_kn_per_m=15.0, drainage="drained",
        friction_angle_deg=35.0, gamma_submerged_kn_per_m3=10.0)
    assert result.penetration_m == pytest.approx(0.033472039820880005, rel=1e-7)
    assert result.resistance_kn_per_m == pytest.approx(15.0, rel=1e-9)
    assert result.drainage == "drained"


def test_weight_beyond_valid_range_is_refused():
    # Undrained form is limited to z <= D/2 (resistance may be understated deeper).
    with pytest.raises(PipeEmbedmentError, match="not established"):
        static_embedment(diameter_m=0.5, submerged_weight_kn_per_m=50.0,
                         drainage="undrained", su_mudline_kpa=1.0,
                         su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=6.0)


@pytest.mark.parametrize("kwargs", [
    dict(drainage="undrained", su_mudline_kpa=1.0, gamma_submerged_kn_per_m3=6.0),
    dict(drainage="drained", gamma_submerged_kn_per_m3=10.0),
    dict(drainage="partial", gamma_submerged_kn_per_m3=10.0),
    dict(drainage="undrained", su_mudline_kpa=-1.0, su_gradient_kpa_per_m=0.0,
         gamma_submerged_kn_per_m3=6.0),
])
def test_missing_or_invalid_soil_inputs_are_refused(kwargs):
    with pytest.raises(PipeEmbedmentError):
        static_embedment(diameter_m=0.5, submerged_weight_kn_per_m=1.0, **kwargs)


@pytest.mark.parametrize("bad", [0.0, -0.1, float("nan"), float("inf"), True])
def test_invalid_geometry_is_refused(bad):
    with pytest.raises(PipeEmbedmentError):
        contact_width_m(bad, 0.05)


@pytest.mark.parametrize("diameter", [0.508, 0.3, 0.3239])
def test_undrained_half_diameter_limit(diameter):
    limit = undrained_penetration_resistance_kn_per_m(diameter, diameter / 2, 1.0, 6.0)
    if diameter == 0.508:
        assert limit == pytest.approx(3.475125736068818)
    args = dict(diameter_m=diameter, drainage="undrained", gamma_submerged_kn_per_m3=6.0,
                su_mudline_kpa=1.0, su_gradient_kpa_per_m=0.0)
    for weight in (limit, math.nextafter(limit, 0.0)):
        result = static_embedment(**args, submerged_weight_kn_per_m=weight)
        assert result.penetration_m == pytest.approx(diameter / 2, abs=1e-12)
    with pytest.raises(PipeEmbedmentError, match="method limit"):
        static_embedment(**args, submerged_weight_kn_per_m=math.nextafter(limit, math.inf))
