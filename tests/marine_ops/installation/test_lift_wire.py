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
    # crane stiffness 2e6 N/m in series: k = 1/(1000/4e8 + 1/2e6) = 3.3333e5 N/m -> 3.04589 s
    assert W.lowering_natural_period(M, A33, EA, L, MU, 2.0e6) == pytest.approx(3.04589, abs=1e-5)
    # massless wire: 2 pi sqrt(70000 / 4e5) = 2.62844 s
    assert W.lowering_natural_period(M, A33, EA, L) == pytest.approx(2.62844, abs=1e-5)


@pytest.mark.parametrize("crane", [None, 2.0e6])
@pytest.mark.parametrize("mu", [0.0, MU])
def test_resonant_length_inverts_period(crane, mu):
    period = W.lowering_natural_period(M, A33, EA, L, mu, crane)
    assert W.resonant_wire_length(period, M, A33, EA, mu, crane) == pytest.approx(L, rel=1e-9)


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
@pytest.mark.parametrize("keyword", ["wire_mass_per_length", "crane_stiffness"])
def test_optional_inputs_refuse_bad_values(bad, keyword):
    if bad is None and keyword == "crane_stiffness":
        pytest.skip("None means a rigid crane")
    with pytest.raises((TypeError, ValueError)):
        W.lowering_natural_period(M, A33, EA, L, **{keyword: bad})
    with pytest.raises((TypeError, ValueError)):
        W.resonant_wire_length(3.0, M, A33, EA, **{keyword: bad})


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
