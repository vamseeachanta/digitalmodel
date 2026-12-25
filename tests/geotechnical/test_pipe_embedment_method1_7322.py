"""DNV-RP-F114 undrained method 1 (bearing capacity) pipe embedment (#7322).

Reference values were computed with groundhog 0.15.0
(``groundhog.pipelinescables.stability.penetration.embedment_undrained_method1``,
roughness 0.67, Nc 5.14, D = 0.5 m, gamma' = 6 kN/m3; root by
``scipy.optimize.brentq``). groundhog interpolates F on a digitised
DNV-RP-F114 figure; this module uses the API RP 2GEO closed-form fit of the
same Davis and Booker (1973) correction. Over k B / su0 in [0, 10] the fit
differs from groundhog's digitised curve by at most 1.56 % (smooth), 1.27 %
(r = 0.67) and 1.16 % (rough), so Qv is compared within 2 %. This is a second
implementation, not an independent validation.
"""

import math

import pytest

from digitalmodel.geotechnical.pipe_embedment import (
    PipeEmbedmentError,
    roughness_factor_f,
    static_embedment_method1,
    undrained_method1_resistance_kn_per_m,
)


@pytest.mark.parametrize("z, su, k, f_gh, qv_gh", [
    (0.05, 1.0, 1.5, 1.0883753521317998, 1.7763203769191651),   # z below the su reference level
    (0.1, 1.0, 1.5, 1.1166605548735746, 2.5483203268380814),
    (0.2, 2.0, 3.0, 1.13100713098619, 7.028055507730119),
    (0.25, 1.0, 10.0, 1.3343469289496785, 8.642391481619898),
])
def test_method1_resistance_within_2_percent_of_groundhog(z, su, k, f_gh, qv_gh):
    out = undrained_method1_resistance_kn_per_m(
        diameter_m=0.5, penetration_m=z, su_mudline_kpa=su, su_gradient_kpa_per_m=k,
        gamma_submerged_kn_per_m3=6.0)
    assert out["F"] == pytest.approx(f_gh, rel=0.0127)
    assert out["resistance_kn_per_m"] == pytest.approx(qv_gh, rel=0.02)


def test_method1_constant_su_hand_calculation():
    # su = 5 kPa, no gradient, z = D/2 = 0.25 m: B = D, z_su0 = z + D/2 (sqrt2 - 1) - B/2.
    out = undrained_method1_resistance_kn_per_m(
        diameter_m=0.5, penetration_m=0.25, su_mudline_kpa=5.0, su_gradient_kpa_per_m=0.0,
        gamma_submerged_kn_per_m3=6.0)
    f0 = 1.372 - math.sqrt(0.128 ** 2 + 0.342 ** 2)        # smooth fit at x = 0
    f = f0 + 0.67 * ((2.56 - math.sqrt(0.713 ** 2 + 1.38 ** 2)) - f0)
    z_su0 = 0.25 * (math.sqrt(2) - 1)
    qv0 = f * 5.14 * 5.0 * 0.5
    d_ca = 0.3 * (5.0 / (qv0 / (0.5 * 5.14))) * math.atan(z_su0 / 0.5)
    abm = math.pi * 0.25 / 8.0
    assert out["z_su0_m"] == pytest.approx(0.10355339059327379, rel=1e-12)
    assert out["F"] == pytest.approx(f, rel=1e-12)
    assert out["resistance_kn_per_m"] == pytest.approx(qv0 * (1 + d_ca) + 6.0 * abm, rel=1e-12)
    # groundhog (F = 1.0 exactly from the figure) gives 14.226315068475985 kN/m.
    assert out["resistance_kn_per_m"] == pytest.approx(14.226315068475985, rel=0.01)


def test_method1_static_embedment_root():
    result = static_embedment_method1(
        diameter_m=0.5, submerged_weight_kn_per_m=2.0, su_mudline_kpa=1.0,
        su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=6.0)
    # groundhog + brentq: 0.06278857960841107 m.
    assert result.penetration_m == pytest.approx(0.06278857960841107, rel=0.02)
    assert result.resistance_kn_per_m == pytest.approx(2.0, rel=1e-9)
    assert result.drainage == "undrained_method1"
    assert result.clause_locator == "not established"


def test_method1_zero_penetration_has_no_resistance():
    out = undrained_method1_resistance_kn_per_m(
        diameter_m=0.5, penetration_m=0.0, su_mudline_kpa=1.0, su_gradient_kpa_per_m=1.5,
        gamma_submerged_kn_per_m3=6.0)
    assert out["resistance_kn_per_m"] == 0.0


def test_roughness_factor_refuses_outside_fit_range():
    with pytest.raises(PipeEmbedmentError, match="not established"):
        roughness_factor_f(10.5, 0.67)
    with pytest.raises(PipeEmbedmentError):
        roughness_factor_f(1.0, 1.2)


def test_method1_refuses_weight_beyond_half_diameter():
    with pytest.raises(PipeEmbedmentError, match="not established"):
        static_embedment_method1(
            diameter_m=0.5, submerged_weight_kn_per_m=50.0, su_mudline_kpa=1.0,
            su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=6.0)
