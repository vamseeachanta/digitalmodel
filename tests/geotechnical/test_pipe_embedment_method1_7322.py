"""DNV-RP-F114 undrained method 1 (bearing capacity) pipe embedment (#7322).

Reference values were computed with groundhog 0.15.0
(``groundhog.pipelinescables.stability.penetration.embedment_undrained_method1``,
roughness 0.67, Nc 5.14, D = 0.5 m, gamma' = 6 kN/m3; root by
``scipy.optimize.brentq``). groundhog interpolates F on a digitised
curve it labels DNV-RP-F114; this module uses the closed-form fit of the
Davis and Booker (1973) correction that groundhog attributes to API RP 2GEO. Over k B / su0 in [0, 10] the fit
differs from groundhog's digitised curve by at most 1.56 % (smooth), 1.28 %
(r = 0.67, at x 1.07) and 1.16 % (rough), so F is compared within 1.3 % and Qv
within 2 %. Both attributions (the DNV figure, the API RP 2GEO fit) are taken
from groundhog and assumed, not read from the standards. groundhog's smooth
x-array is out of order (0.2306 before 0.1108), so its smooth F on x in about
[0.11, 0.23] depends on np.interp's handling of unsorted input; with the array
sorted, the worked root below is 0.0626026 m instead of 0.0627886 m (this
module: 0.0629569 m, 0.57 % above the sorted value). This is a second
implementation, not an independent validation.
"""

import math

import numpy as np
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
    assert out["F"] == pytest.approx(f_gh, rel=0.013)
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


# --- Fix-forward of #7510: bracket trap and input domain ---------------------
# su = 0.05 + 3.0 z kPa: x = rho B / su0 exceeds 10 for z in about
# (0.0143, 0.1594) m and is 4.81 at the root. groundhog + brentq on its
# digitised F: 0.23289828683501138 m.
_SOFT = dict(diameter_m=0.5, su_mudline_kpa=0.05, su_gradient_kpa_per_m=3.0,
             gamma_submerged_kn_per_m3=6.0)


def test_method1_root_past_an_unestablished_shallow_stretch():
    result = static_embedment_method1(submerged_weight_kn_per_m=2.0, **_SOFT)
    assert result.penetration_m == pytest.approx(0.2329, abs=5e-5)
    assert result.penetration_m == pytest.approx(0.23289828683501138, rel=0.02)
    assert result.resistance_kn_per_m == pytest.approx(2.0, rel=1e-9)
    out = undrained_method1_resistance_kn_per_m(penetration_m=result.penetration_m, **_SOFT)
    assert out["strength_group"] == pytest.approx(4.81, abs=0.01)


def test_method1_accepts_weight_above_the_upper_bound_over_the_stretch():
    # With F = 1.847 the stretch's deepest edge (z 0.1594 m) gives Qv 1.2469 kN/m.
    result = static_embedment_method1(submerged_weight_kn_per_m=1.3, **_SOFT)
    assert result.resistance_kn_per_m == pytest.approx(1.3, rel=1e-9)
    assert 0.1594 < result.penetration_m < 0.25


def test_method1_refuses_when_the_crossing_could_lie_in_the_stretch():
    with pytest.raises(PipeEmbedmentError, match="could reach"):
        static_embedment_method1(submerged_weight_kn_per_m=1.2, **_SOFT)


def test_method1_refuses_root_outside_the_fit_range():
    with pytest.raises(PipeEmbedmentError, match="at the root"):
        static_embedment_method1(submerged_weight_kn_per_m=0.5, **_SOFT)


_BASE = dict(diameter_m=0.5, submerged_weight_kn_per_m=2.0, su_mudline_kpa=1.0,
             su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=6.0)
_BAD = [True, np.True_, float("nan"), None, float("inf"), -1.0, 1 + 0j,
        np.timedelta64(1, "s"), np.datetime64("2020-01-01"), "1.0", "abc",
        np.ma.masked, np.array([1.0])]


@pytest.mark.parametrize("bad", _BAD, ids=repr)
@pytest.mark.parametrize("key", list(_BASE) + ["bearing_capacity_factor", "roughness"])
def test_method1_refuses_inputs_outside_the_domain(key, bad):
    with pytest.raises(PipeEmbedmentError):
        static_embedment_method1(**{**_BASE, key: bad})
    terms = {k: v for k, v in _BASE.items() if k != "submerged_weight_kn_per_m"}
    terms["penetration_m"] = 0.1
    with pytest.raises(PipeEmbedmentError):
        undrained_method1_resistance_kn_per_m(
            **{**terms, ("penetration_m" if key == "submerged_weight_kn_per_m" else key): bad})


@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_roughness_factor_refuses_inputs_outside_the_domain(bad):
    with pytest.raises(PipeEmbedmentError):
        roughness_factor_f(bad, 0.67)
    with pytest.raises(PipeEmbedmentError):
        roughness_factor_f(1.0, bad)


def test_method1_accepts_numpy_integers():
    as_int = static_embedment_method1(
        diameter_m=np.int64(1), submerged_weight_kn_per_m=np.int32(2),
        su_mudline_kpa=np.uint8(1), su_gradient_kpa_per_m=np.int16(2),
        gamma_submerged_kn_per_m3=6, roughness=np.int8(1))
    as_float = static_embedment_method1(
        diameter_m=1.0, submerged_weight_kn_per_m=2.0, su_mudline_kpa=1.0,
        su_gradient_kpa_per_m=2.0, gamma_submerged_kn_per_m3=6.0, roughness=1.0)
    assert as_int.penetration_m == as_float.penetration_m


def test_method1_half_diameter_load_round_trip():
    soil = dict(diameter_m=0.508, su_mudline_kpa=0.05, su_gradient_kpa_per_m=3.0,
                gamma_submerged_kn_per_m3=6.0)
    load = undrained_method1_resistance_kn_per_m(
        penetration_m=0.254, **soil)["resistance_kn_per_m"]
    # Bearing term times depth correction plus the displaced half circle.
    assert load == pytest.approx(1.6450112164 * 1.0202094382 + 6 * math.pi * 0.508**2 / 8)
    result = static_embedment_method1(submerged_weight_kn_per_m=load, **soil)
    assert result.penetration_m == pytest.approx(0.254, abs=1e-12)
