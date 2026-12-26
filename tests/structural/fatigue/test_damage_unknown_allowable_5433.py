"""#5433 D2: every Miner sum refuses an unknown allowable cycle count.

The shared ``digitalmodel.fatigue.damage.miner_damage`` raises when a bin's
allowable cycles are zero or NaN. The structural/fatigue accumulators used to
skip such a bin, so the damage of that bin vanished from the total.
"""

import math

import pandas as pd
import pytest
from pylife.materiallaws.woehlercurve import WoehlerCurve

from digitalmodel.fatigue.damage import miner_damage
from digitalmodel.structural.fatigue.analysis import MultislopeSNCurve
from digitalmodel.structural.fatigue.damage_accumulation import (
    LinearDamageAccumulation,
    ModifiedMinersRule,
    NonlinearDamageAccumulation,
)
from digitalmodel.structural.fatigue.sn_curves import SNCurveBase


class _Curve(SNCurveBase):
    """N = 1e12 / S^3, with a chosen value at S = 80 MPa."""

    def __init__(self, at_80):
        super().__init__("stub")
        self.at_80 = at_80

    def get_allowable_cycles(self, stress_range):
        s = float(stress_range)
        return self.at_80 if s == 80.0 else 1e12 / s**3

    def get_stress_range(self, cycles):
        return (1e12 / float(cycles)) ** (1 / 3)


ACCUMULATORS = [
    LinearDamageAccumulation(),
    ModifiedMinersRule(),
    NonlinearDamageAccumulation("marco_starkey"),
    NonlinearDamageAccumulation("corten_dolan"),
    NonlinearDamageAccumulation("double_linear"),
]
CYCLES = pd.DataFrame({"range": [100.0, 80.0], "mean": [0.0, 0.0],
                       "count": [1e3, 1e3]})


@pytest.mark.parametrize("unknown", [0.0, math.nan, -1.0])
@pytest.mark.parametrize("model", ACCUMULATORS, ids=lambda m: m.name)
def test_unknown_allowable_is_refused(model, unknown):
    with pytest.raises(ValueError, match="allowable cycles"):
        model.calculate_damage(CYCLES, _Curve(unknown))


def test_shared_miner_refuses_the_same_bin():
    """The shared function is the reference behaviour of the family."""
    with pytest.raises(ValueError, match="allowable cycles"):
        hist = pd.DataFrame({"stress_range": [80.0], "cycles": [1e3]})
        curve = WoehlerCurve(pd.Series({"k_1": 3.0, "ND": 0.0, "SD": 80.0}))
        miner_damage(hist, curve)


@pytest.mark.parametrize("model", ACCUMULATORS, ids=lambda m: m.name)
def test_endurance_bin_still_contributes_nothing(model):
    """+inf (below the fatigue limit) is a known life, not an unknown one."""
    result = model.calculate_damage(CYCLES, _Curve(math.inf))
    alone = model.calculate_damage(CYCLES.iloc[:1], _Curve(math.inf))
    assert result["total_damage"] > 0
    assert result["total_damage"] == pytest.approx(alone["total_damage"])


def test_multislope_gap_below_last_transition_is_refused():
    """Two slopes, two transitions: N = 0 for 0 < S <= (10^7)^(1/5) = 25.1 MPa.

    S = 0 returns inf, an endurance bin.
    """
    curve = MultislopeSNCurve("gap", slopes=[3.0, 5.0],
                              constants=[1e12, 1e15],
                              transition_cycles=[1e7, 1e8])
    assert curve.get_allowable_cycles(20.0) == 0.0
    cycles = pd.DataFrame({"range": [20.0], "mean": [0.0], "count": [1e6]})
    with pytest.raises(ValueError, match="allowable cycles"):
        LinearDamageAccumulation().calculate_damage(cycles, curve)
