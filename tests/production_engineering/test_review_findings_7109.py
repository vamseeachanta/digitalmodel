"""Code-review findings for the production_engineering module report (#7109)."""

import math

import pytest

from digitalmodel.production_engineering import (
    CompositeIpr,
    FetkovichIpr,
    LinearIpr,
    ReservoirConditions,
    VogelIpr,
)


def _res(pr=3000.0, pb=2000.0, pi=1.0):
    return ReservoirConditions(pr, pb, pi)


MODELS = {
    "linear": lambda: LinearIpr(_res(), 1.0),
    "vogel": lambda: VogelIpr(_res(2000.0, 2000.0), 1351.0),
    "fetkovich": lambda: FetkovichIpr(_res(), 1e-3, 0.8),
    "composite": lambda: CompositeIpr(_res()),
}


# F1: a non-finite rate was turned into a pressure. Vogel gave Pwf = Pr
# (shut in) for NaN because min(pr, nan) returns pr; Fetkovich gave 0 psi
# because max(0.0, nan) returns 0.0.
@pytest.mark.parametrize("name", sorted(MODELS))
@pytest.mark.parametrize("q", [math.nan, math.inf, -math.inf])
def test_non_finite_rate_is_refused(name, q):
    with pytest.raises(ValueError, match="q_bopd must be finite"):
        MODELS[name]().flowing_pressure(q)


@pytest.mark.parametrize("name", sorted(MODELS))
def test_finite_rate_round_trip_is_unchanged(name):
    model = MODELS[name]()
    q = model.flow_rate(1000.0)
    assert model.flowing_pressure(q) == pytest.approx(1000.0, abs=0.2)


# F2: with Pr below Pb the composite form produced flow at zero drawdown.
# Pr 2000, Pb 2500, PI 1: q(Pwf = Pr) = (2500 / 1.8) x (1 - 0.16 - 0.512)
# = 455.6 bopd although Pr - Pwf = 0.
def test_composite_refuses_reservoir_below_bubble_point():
    with pytest.raises(ValueError, match="VogelIpr"):
        CompositeIpr(_res(2000.0, 2500.0, 1.0))


def test_composite_at_bubble_point_is_pure_vogel():
    model = CompositeIpr(_res(2000.0, 2000.0, 1.0))
    assert model.flow_rate(2000.0) == 0.0
    assert model.flow_rate(0.0) == pytest.approx(2000.0 / 1.8, rel=1e-12)
