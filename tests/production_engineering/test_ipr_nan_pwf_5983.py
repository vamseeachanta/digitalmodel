"""Issue #5983: IPR ``flow_rate`` refuses a non-finite flowing pressure.

Before the fix each model clamped NaN through ``max``/``min`` and returned
0.0 STB/d, which reads as a dead well instead of an upstream failure.
Cases follow ``benchmarks/economics_production/cases.yaml``.
"""

import math

import numpy as np
import pytest

from digitalmodel.production_engineering.ipr_models import (
    CompositeIpr,
    FetkovichIpr,
    LinearIpr,
    ReservoirConditions,
    VogelIpr,
)


def _res(pr=4000.0, pb=3000.0, pi=1.5):
    return ReservoirConditions(
        reservoir_pressure_psi=pr, bubble_point_psi=pb, productivity_index_bopd_psi=pi
    )


MODELS = {
    "vogel": lambda: VogelIpr(_res(pr=2000.0, pb=2000.0), qmax_bopd=162.5),
    "linear": lambda: LinearIpr(_res(), pi_bopd_psi=1.5),
    "fetkovich": lambda: FetkovichIpr(_res(), c_coeff=1e-4, n_exponent=0.8),
    "composite": lambda: CompositeIpr(_res()),
}

BAD_PWF = {
    "nan": math.nan,
    "np.nan float64": np.float64("nan"),
    "np.nan float32": np.float32("nan"),
    "+inf": math.inf,
    "-inf": -math.inf,
}


@pytest.mark.parametrize("model", MODELS, ids=list(MODELS))
@pytest.mark.parametrize("pwf", BAD_PWF.values(), ids=list(BAD_PWF))
def test_flow_rate_refuses_non_finite_pwf(model, pwf):
    with pytest.raises(ValueError, match="pwf_psi"):
        MODELS[model]().flow_rate(pwf)


@pytest.mark.parametrize("model", MODELS, ids=list(MODELS))
def test_flow_rate_accepts_numpy_integer_pwf(model):
    ipr = MODELS[model]()
    assert ipr.flow_rate(np.int32(1000)) == pytest.approx(ipr.flow_rate(1000.0))
    assert ipr.flow_rate(np.int64(0)) == pytest.approx(ipr.flow_rate(0.0))


def test_finite_values_unchanged():
    # Linear: q = J*(Pr - Pwf) = 1.5 * (4000 - 2000) = 3000 STB/d
    assert MODELS["linear"]().flow_rate(2000.0) == pytest.approx(3000.0)
    # Vogel at Pwf = 0 returns qmax
    assert MODELS["vogel"]().flow_rate(0.0) == pytest.approx(162.5)
    # Pwf above Pr still clamps to zero inflow (finite input, not refused)
    assert MODELS["linear"]().flow_rate(4500.0) == 0.0
