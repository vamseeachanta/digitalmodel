"""Hand-worked checks of the lift-wire depth helpers (issue #2427)."""
import datetime

import numpy as np
import pytest

from digitalmodel.marine_ops.installation import lift_wire as W

# Illustrative inputs only: 50 t object, 20 t heave added mass, EA 400 MN,
# 25 kg/m wire, 1000 m paid out below the crane tip.
M, A33, EA, MU, L = 50000.0, 20000.0, 4.0e8, 25.0, 1000.0


def test_wire_length_margin():
    # 1200 m on the drum, 30 m tip height, hook 1000 m below the water: 170 m spare.
    assert W.wire_length_margin(1200.0, 30.0, 1000.0) == pytest.approx(170.0)
    assert W.wire_length_margin(1000.0, 30.0, 1000.0) == pytest.approx(-30.0)


def test_wire_self_weight():
    # 9.80665 * 25 * (30 + 1000 * (1 - 1025/7850)) = 9.80665 * 25 * 899.4268 = 220509.08 N
    weight = W.wire_self_weight(MU, 30.0, 1000.0, 7850.0, 1025.0)
    assert weight == pytest.approx(220509.08, abs=0.01)
    assert W.wire_self_weight(MU, 0.0, 0.0, 7850.0, 1025.0) == 0.0


def test_lowering_natural_period_hand_check():
    # k = 4e8 / 1000 = 4e5 N/m; mass = 50000 + 20000 + 25*1000/3 = 78333.33 kg
    # T0 = 2 pi sqrt(78333.33 / 4e5) = 2.78050 s
    assert W.lowering_natural_period(M, A33, EA, L, MU) == pytest.approx(2.78050, abs=1e-5)
    # crane stiffness 2e6 N/m in series: 1/k = 1000/4e8 + 1/2e6 = 3e-6 m/N. The wire
    # top moves f = 5e-7/3e-6 = 1/6 of the object, so the wire mass factor is
    # (1 + f + f^2)/3 = 0.398148 (DNV-RP-H103 5.3.5.2 with kappa_c = 5):
    # mass = 70000 + 25000 * 0.398148 = 79953.70 kg; T0 = 2 pi sqrt(79953.70 * 3e-6) = 3.07723 s
    assert W.lowering_natural_period(M, A33, EA, L, MU, 2.0e6) == pytest.approx(3.07723, abs=1e-5)
    # massless wire: 2 pi sqrt(70000 / 4e5) = 2.62844 s
    assert W.lowering_natural_period(M, A33, EA, L) == pytest.approx(2.62844, abs=1e-5)


def _dnv_period(mass, added, ea, length, mu, k_crane):
    """DNV-RP-H103 (2011) 5.3.5.1-2 written out, crane spring only (no sling, k_s infinite)."""
    kappa_c = k_crane * length / ea
    theta = (1.0 / 3.0 + 1.0 / kappa_c + 1.0 / kappa_c ** 2) / (1.0 + 1.0 / kappa_c) ** 2
    return 2.0 * np.pi * np.sqrt((mass + added + theta * mu * length) * (length / ea + 1.0 / k_crane))


def test_period_with_soft_crane_hand_check():
    # k_c = 2e5 N/m: kappa_c = 2e5 * 1000 / 4e8 = 0.5, theta = (1/3 + 2 + 4) / 9 = 0.703704;
    # 1/k = 2.5e-6 + 5e-6 = 7.5e-6 m/N; mass = 70000 + 25000 * 0.703704 = 87592.59 kg
    # T0 = 2 pi sqrt(87592.59 * 7.5e-6) = 2 pi * 0.810521 = 5.09265 s (main gave 4.81597 s)
    assert W.lowering_natural_period(M, A33, EA, L, MU, 2.0e5) == pytest.approx(5.09265, abs=1e-5)


@pytest.mark.parametrize("ea, length, mu, k_crane, expected", [
    (4.0e8, 1000.0, 25.0, 2.0e6, 3.07723),
    (4.0e8, 1000.0, 25.0, 2.0e5, 5.09265),
    (4.0e8, 3000.0, 25.0, 5.0e4, 11.71462),
    (4.0e8, 3000.0, 60.0, 5.0e4, 14.93196),
])
def test_period_matches_dnv_wire_mass_factor(ea, length, mu, k_crane, expected):
    assert _dnv_period(M, A33, ea, length, mu, k_crane) == pytest.approx(expected, abs=1e-5)
    assert W.lowering_natural_period(M, A33, ea, length, mu, k_crane) == pytest.approx(expected, abs=1e-5)


def test_very_stiff_crane_tends_to_rigid_and_very_soft_to_full_wire_mass():
    rigid = W.lowering_natural_period(M, A33, EA, L, MU)
    assert W.lowering_natural_period(M, A33, EA, L, MU, 1.0e18) == pytest.approx(rigid, rel=1e-9)
    # k_c -> 0: theta -> 1, T0 -> 2 pi sqrt((M + A33 + mu L) / k_c)
    soft = W.lowering_natural_period(M, A33, EA, L, MU, 1.0)
    assert soft == pytest.approx(2.0 * np.pi * np.sqrt((M + A33 + MU * L) * (L / EA + 1.0)), rel=1e-6)


@pytest.mark.parametrize("period, ea, mu, k_crane, expected", [
    (3.07723, 4.0e8, 25.0, 2.0e6, 1000.0),
    (5.09265, 4.0e8, 25.0, 2.0e5, 1000.0),
    (11.71462, 4.0e8, 25.0, 5.0e4, 3000.0),
    (14.93196, 4.0e8, 60.0, 5.0e4, 3000.0),
])
def test_resonant_length_for_dnv_period(period, ea, mu, k_crane, expected):
    # The DNV periods of the table above, rounded to 5 decimals, give back the true lengths
    # (main gave 1021.97, 1263.23, 4718.77 and 5113.57 m).
    assert W.resonant_wire_length(period, M, A33, ea, mu, k_crane) == pytest.approx(expected, abs=0.05)


@pytest.mark.parametrize("crane", [None, 1.0e9, 2.0e6, 2.0e5, 1.0e5, 5.0e4])
@pytest.mark.parametrize("mu", [0.0, 1e-300, MU, 100.0])
@pytest.mark.parametrize("length", [1.0, 1000.0, 3000.0])
def test_resonant_length_inverts_period(crane, mu, length):
    period = W.lowering_natural_period(M, A33, EA, length, mu, crane)
    assert W.resonant_wire_length(period, M, A33, EA, mu, crane) == pytest.approx(length, rel=1e-9)


def test_resonant_length_numpy_types():
    period = W.lowering_natural_period(M, A33, EA, L, MU, 2.0e5)
    value = W.resonant_wire_length(np.float64(period), np.int32(50000), np.int64(20000),
                                   np.int64(400000000), np.int32(25), np.int32(200000))
    assert value == pytest.approx(L, rel=1e-9)


def test_resonant_length_none_when_crane_alone_is_too_soft():
    # crane spring alone: 2 pi sqrt(70000 / 2e5) = 3.717 s, so a 3 s period is never reached
    assert W.resonant_wire_length(3.0, M, A33, EA, MU, 2.0e5) is None


def test_numpy_integer_and_float_types_accepted():
    value = W.lowering_natural_period(np.int32(50000), np.float32(20000), np.int64(400000000), np.int32(1000))
    assert value == pytest.approx(2.62844, abs=1e-5)


BAD = [float("nan"), float("inf"), True, np.bool_(True), None, 1 + 2j, "1000",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("position", range(4))
def test_period_refuses_bad_inputs(bad, position):
    args = [M, A33, EA, L]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        W.lowering_natural_period(*args)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("position", range(5))
def test_self_weight_refuses_bad_inputs(bad, position):
    args = [MU, 30.0, 1000.0, 7850.0, 1025.0]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        W.wire_self_weight(*args)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("position", range(3))
def test_margin_refuses_bad_inputs(bad, position):
    args = [1200.0, 30.0, 1000.0]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        W.wire_length_margin(*args)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("keyword", ["wire_mass_per_length_kg_m", "crane_stiffness_N_m"])
def test_optional_inputs_refuse_bad_values(bad, keyword):
    if bad is None and keyword == "crane_stiffness_N_m":
        pytest.skip("None means a rigid crane")
    # match= on the parameter name: a misspelt keyword raises TypeError without it.
    with pytest.raises((TypeError, ValueError), match=keyword):
        W.lowering_natural_period(M, A33, EA, L, **{keyword: bad})
    with pytest.raises((TypeError, ValueError), match=keyword):
        W.resonant_wire_length(3.0, M, A33, EA, **{keyword: bad})


def test_optional_keyword_names_are_the_signature_names():
    for func in (W.lowering_natural_period, W.resonant_wire_length):
        params = func.__code__.co_varnames[:func.__code__.co_argcount]
        assert "wire_mass_per_length_kg_m" in params
        assert "crane_stiffness_N_m" in params


@pytest.mark.parametrize("call", [
    lambda: W.lowering_natural_period(0.0, A33, EA, L),
    lambda: W.lowering_natural_period(M, -1.0, EA, L),
    lambda: W.lowering_natural_period(M, A33, 0.0, L),
    lambda: W.lowering_natural_period(M, A33, EA, 0.0),
    lambda: W.lowering_natural_period(M, A33, EA, L, -1.0),
    lambda: W.lowering_natural_period(M, A33, EA, L, MU, 0.0),
    lambda: W.resonant_wire_length(0.0, M, A33, EA),
    lambda: W.wire_self_weight(MU, -1.0, 1000.0, 7850.0, 1025.0),
    lambda: W.wire_self_weight(MU, 30.0, 1000.0, 1000.0, 1025.0),  # wire lighter than water
    lambda: W.wire_length_margin(0.0, 30.0, 1000.0),
])
def test_out_of_domain_values_refused(call):
    with pytest.raises(ValueError):
        call()
