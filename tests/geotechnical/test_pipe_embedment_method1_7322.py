"""DNV-RP-F114 undrained method 1 (bearing capacity) pipe embedment (#7322).

Reference values were computed with groundhog 0.15.0
(``groundhog.pipelinescables.stability.penetration.embedment_undrained_method1``,
roughness 0.67, Nc 5.14, D = 0.5 m, gamma' = 6 kN/m3; root by
``scipy.optimize.brentq``). groundhog cites DNV-RP-F114 for the method and
interpolates F on two arrays whose origin it does not state; this module
uses the closed-form fit of the Davis and Booker (1973) correction that
groundhog attributes to API RP 2GEO. Over k B / su0 in [0, 10] the fit
differs from groundhog's F arrays by at most 1.56 % (smooth), 1.28 %
(r = 0.67, at x 1.07) and 1.16 % (rough), so F is compared within 1.3 % and Qv
within 2 %. Both attributions (the arrays' origin in a DNV figure, the API RP
2GEO fit) are assumed, not read from the standards. groundhog's smooth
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
# F arrays: 0.23289828683501138 m.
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


# --- Follow-up to #8099: a bracket that straddles the fit boundary x = 10 ----
# su = su_m + 1.0 z kPa, gamma' = 6 kN/m3, defaults. At z = 0.05 m the su
# reference depth is 0 (0.05 < D/2 (1 - sqrt2/2)) and B = 2 sqrt(D z - z^2):
# D 0.50 m: B = 2 sqrt(0.0225) = 0.30 m, su_m 0.03 kPa, x = 0.30 / 0.03 = 10;
# D 0.85 m: B = 2 sqrt(0.0400) = 0.40 m, su_m 0.04 kPa, x = 0.40 / 0.04 = 10.
# x < 10 for every shallower z, x > 10 just deeper: z = 0.05 m is the first
# fit boundary, so a weight above Qv(0.05) has its root where F is not
# established, and a weight equal to it has its root on the boundary.
_EDGE = [(0.50, 0.03), (0.85, 0.04)]


def _edge_soil(d, su_m):
    return dict(diameter_m=d, su_mudline_kpa=su_m, su_gradient_kpa_per_m=1.0,
                gamma_submerged_kn_per_m3=6.0)


def _edge_load(d, su_m):
    out = undrained_method1_resistance_kn_per_m(penetration_m=0.05, **_edge_soil(d, su_m))
    assert out["strength_group"] == 10.0
    return out["resistance_kn_per_m"]


def test_method1_edge_load_by_hand():
    # F(10) = 1.405556 + 0.67 (1.669735 - 1.405556) = 1.582556; d_ca = 0;
    # Qv0 = F (5.14 0.03 + 0.3 / 4) 0.3 = 0.108817; Abm = 0.0625 acos(0.8) - 0.2 0.15
    # = 0.0102189; Qv = 0.108817 + 6 0.0102189 = 0.170130 kN/m.
    assert _edge_load(0.50, 0.03) == pytest.approx(0.170130, abs=1e-6)
    assert _edge_load(0.50, 0.03) == pytest.approx(0.17012947536766898, rel=1e-12)
    assert _edge_load(0.85, 0.04) == pytest.approx(0.27444291378558905, rel=1e-12)


@pytest.mark.parametrize("d, su_m", _EDGE)
def test_method1_load_on_the_fit_boundary_is_established(d, su_m):
    result = static_embedment_method1(submerged_weight_kn_per_m=_edge_load(d, su_m),
                                      **_edge_soil(d, su_m))
    assert result.penetration_m == pytest.approx(0.05, abs=1e-12 * d)
    out = undrained_method1_resistance_kn_per_m(penetration_m=result.penetration_m,
                                                **_edge_soil(d, su_m))
    assert out["strength_group"] <= 10.0


@pytest.mark.parametrize("d, su_m", _EDGE)
def test_method1_load_just_below_the_fit_boundary_is_established(d, su_m):
    w = _edge_load(d, su_m) * (1 - 1e-9)
    result = static_embedment_method1(submerged_weight_kn_per_m=w, **_edge_soil(d, su_m))
    assert 0.049 < result.penetration_m <= 0.05
    assert result.resistance_kn_per_m == pytest.approx(w, rel=1e-9)


@pytest.mark.parametrize("w", [0.170129475368, 0.17012947536766898 * (1 + 1e-9), 0.171])
def test_method1_refuses_load_just_above_the_fit_boundary(w):
    # Review case: W exceeds Qv(0.05) = 0.17012947536766898 kN/m by 3.3e-13 kN/m;
    # main returned 0.049999999999954525 m. Loads further above have the whole
    # bracket past the boundary and are refused "at the root".
    with pytest.raises(PipeEmbedmentError, match="fit boundary|at the root"):
        static_embedment_method1(submerged_weight_kn_per_m=w, **_edge_soil(0.50, 0.03))


def test_method1_refuses_load_just_above_the_fit_boundary_deeper_pipe():
    with pytest.raises(PipeEmbedmentError, match="fit boundary"):
        static_embedment_method1(submerged_weight_kn_per_m=_edge_load(0.85, 0.04) * (1 + 1e-12),
                                 **_edge_soil(0.85, 0.04))


def test_method1_fit_boundary_with_numpy_integers():
    soil = dict(diameter_m=0.85, su_mudline_kpa=0.04, su_gradient_kpa_per_m=np.int64(1),
                gamma_submerged_kn_per_m3=np.uint8(6), bearing_capacity_factor=5.14,
                roughness=0.67)
    result = static_embedment_method1(submerged_weight_kn_per_m=_edge_load(0.85, 0.04), **soil)
    assert result.penetration_m == pytest.approx(0.05, abs=1e-12)


@pytest.mark.parametrize("bad", [float("nan"), np.nan, None, np.timedelta64(1, "s")], ids=repr)
def test_method1_fit_boundary_case_refuses_non_values(bad):
    with pytest.raises(PipeEmbedmentError):
        static_embedment_method1(submerged_weight_kn_per_m=bad, **_edge_soil(0.85, 0.04))


def test_method1_refuses_loads_just_below_and_at_the_deep_fit_boundary():
    # At x = 10 on the deep side, 0.6 B = z + D/2 (sqrt(2) - 1) + su_m / rho.
    # Use the first float back inside the fit, not the rounded depth.
    z = 0.15937513902460687
    edge = undrained_method1_resistance_kn_per_m(penetration_m=z, **_SOFT)
    assert edge["strength_group"] == 10.0
    with pytest.raises(PipeEmbedmentError, match="outside the fit range"):
        undrained_method1_resistance_kn_per_m(
            penetration_m=math.nextafter(z, 0.0), **_SOFT)

    # The smaller load puts the lower-bound root just outside the fit.
    # Even at equality, F up to 1.847 allows a shallower crossing.
    below = 1.115270976324
    assert below < edge["resistance_kn_per_m"]
    for w in (below, edge["resistance_kn_per_m"]):
        with pytest.raises(PipeEmbedmentError, match="could reach"):
            static_embedment_method1(submerged_weight_kn_per_m=w, **_SOFT)


def test_method1_refuses_former_root_with_a_missed_stretch():
    # Parent of #8099 returned 0.0942997062032 m: its probes missed the
    # x > 10 stretch z in about (0.08664, 0.09332) m, where Qv with F = 1.847
    # reaches 0.79491 kN/m > 0.71 kN/m. The refusal is kept (see changelog).
    with pytest.raises(PipeEmbedmentError, match="could reach"):
        static_embedment_method1(diameter_m=0.5, submerged_weight_kn_per_m=0.71,
                                 su_mudline_kpa=0.1107, su_gradient_kpa_per_m=3.0,
                                 gamma_submerged_kn_per_m3=6.0)
