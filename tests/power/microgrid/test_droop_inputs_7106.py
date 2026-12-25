"""Issue #7106 (power module report): droop control refuses inputs it cannot honour.

Before the fix a NaN load returned 0 kW served with 0 kW unserved; a
non-isochronous generator with 0 % droop carried nothing, so a 1500 kW load on
two 1000 kW machines served 1000 kW and reported 0 kW unserved; a NaN target
split returned a 10 % droop and splits summing to 0.6 were accepted.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.power.microgrid.droop_control import (
    AVRDroop,
    Generator,
    GovernorDroop,
    parallel_load_sharing,
    recommend_droop_settings,
)


def gen(gen_id, rated_kw, droop, iso=False):
    return Generator(gen_id, GovernorDroop(rated_kw, droop), AVRDroop(0.6 * rated_kw, 4.0), iso)


@pytest.mark.parametrize("load", [math.nan, math.inf])
def test_load_sharing_refuses_non_finite_load(load):
    with pytest.raises(ValueError, match="total_load_kw"):
        parallel_load_sharing([gen("a", 1000, 5), gen("b", 1000, 5)], load)


@pytest.mark.parametrize("f_nom", [math.nan, 0.0, -60.0])
def test_load_sharing_refuses_bad_nominal_frequency(f_nom):
    with pytest.raises(ValueError, match="nominal_freq_hz"):
        parallel_load_sharing([gen("a", 1000, 5)], 500.0, nominal_freq_hz=f_nom)


def test_load_sharing_refuses_zero_droop_without_isochronous_flag():
    with pytest.raises(ValueError, match="droop"):
        parallel_load_sharing([gen("a", 1000, 0.0), gen("b", 1000, 5)], 1500.0)


def test_served_plus_unserved_equals_load():
    r = parallel_load_sharing([gen("a", 1000, 4), gen("b", 500, 5)], 1800.0)
    served = sum(o["power_kw"] for o in r["gen_outputs"])
    assert served + r["unserved_kw"] == pytest.approx(1800.0, abs=0.01)


@pytest.mark.parametrize("splits", [[math.nan, 0.5], [0.3, 0.3], [0.5, math.inf]])
def test_recommend_refuses_bad_splits(splits):
    with pytest.raises(ValueError, match="target_splits"):
        recommend_droop_settings([gen("a", 1000, 5), gen("b", 1000, 5)], splits)
