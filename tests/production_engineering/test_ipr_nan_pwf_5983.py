"""Issue #5983: IPR ``flow_rate`` refuses a non-finite flowing pressure.

Before the fix each model clamped NaN through ``max``/``min`` and returned
0.0 STB/d, which reads as a dead well instead of an upstream failure.

Sources of the inputs:
- Vogel case: ``tests/production_engineering/fixtures/vogel_1968.json``
  (Vogel 1968, doi:10.2118/1476-PA, p. 89 example: Pr = 2000 psi,
  65 BOPD at 1500 psi, so qmax = 65 / 0.4 = 162.5 BOPD). Pb = Pr is a
  constructed saturated boundary, as the fixture itself notes.
- Linear, Fetkovich and composite cases: arbitrary test data
  (Pr = 4000 psi, Pb = 3000 psi, PI = 1.5 BOPD/psi, C = 1e-4, n = 0.8),
  chosen only to exercise the guard; they come from no benchmark.
"""

import json
import math
import re
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.production_engineering.ipr_models import (
    CompositeIpr,
    FetkovichIpr,
    LinearIpr,
    ReservoirConditions,
    VogelIpr,
)


FIXTURE = Path(__file__).parent / "fixtures" / "vogel_1968.json"
REPO_ROOT = Path(__file__).resolve().parents[2]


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


def test_docstring_cites_only_existing_repo_paths():
    # Review round 2: the docstring once cited a benchmark file that does not exist.
    cited = re.findall(r"``((?:tests|benchmarks|src)/[^`]+)``", __doc__)
    assert cited, "docstring should name its fixture"
    for rel in cited:
        assert (REPO_ROOT / rel).is_file(), rel


def test_vogel_case_matches_fixture_hand_calculation():
    data = json.loads(FIXTURE.read_text())
    hand = data["hand_calculation"]
    inputs = data["published_inputs"]
    # 65 / (1 - 0.2*0.75 - 0.8*0.75**2) = 65 / 0.4 = 162.5 BOPD
    assert hand["qmax_bopd"] == pytest.approx(162.5)
    ipr = VogelIpr(
        _res(pr=inputs["reservoir_pressure_psi"], pb=inputs["reservoir_pressure_psi"]),
        qmax_bopd=hand["qmax_bopd"],
    )
    # Curve 0/500/1500/2000 psi -> 162.5/146.25/65/0 BOPD
    for p, q in zip(hand["curve_pressure_psi"], hand["curve_rate_bopd"]):
        assert ipr.flow_rate(p) == pytest.approx(q)


@pytest.mark.parametrize(
    "model, q_1000, q_0",
    [
        # 1.5 * (4000 - p)
        ("linear", 4500.0, 6000.0),
        # 162.5 * (1 - 0.2r - 0.8r^2), r = p/2000: r=0.5 -> 162.5*0.7
        ("vogel", 113.75, 162.5),
        # 1e-4 * (4000^2 - p^2)^0.8: 1.5e7^0.8, 1.6e7^0.8
        ("fetkovich", 55.06466574, 57.98237309),
        # 1500 + 2500 * (1 - 0.2r - 0.8r^2), r = p/3000; 2500 = 1.5*3000/1.8
        ("composite", 3611.11111111, 4000.0),
    ],
)
def test_numpy_integer_pwf_hand_values(model, q_1000, q_0):
    ipr = MODELS[model]()
    assert ipr.flow_rate(np.int32(1000)) == pytest.approx(q_1000, rel=1e-9)
    assert ipr.flow_rate(np.int64(0)) == pytest.approx(q_0, rel=1e-9)


def test_float32_pwf_is_evaluated_in_float64():
    # The guard converts to Python float, so float32 input no longer rounds
    # the result to float32 precision (old: 55.064674, new: 55.0646657...).
    q = MODELS["fetkovich"]().flow_rate(np.float32(1000))
    assert type(q) is float
    assert q == pytest.approx(1e-4 * (4000.0**2 - 1000.0**2) ** 0.8, rel=1e-15)
