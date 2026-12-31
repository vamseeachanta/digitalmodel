"""Issue #7106 finding F7: a droop governor's no-load speed (frequency) setting.

Before the fix every governor's no-load frequency was the nominal frequency, so
a droop unit carried 0 kW at nominal frequency and a mixed group could not share
load with its droop units. Hand cases on a 60 Hz island, 1000 kW units, 5 % droop
(5 % of 60 Hz = 3 Hz from no load to rated):
P = 1000 kW x (f_nl - f) / 3 Hz, clamped to [0, 1000] kW.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.power.microgrid.droop_control import (
    AVRDroop,
    Generator,
    GovernorDroop,
    parallel_load_sharing,
    power_at_frequency,
    recommend_droop_settings,
)


def gen(gen_id, droop=5.0, iso=False, no_load=None, rated=1000.0):
    return Generator(gen_id, GovernorDroop(rated, droop, no_load_freq_hz=no_load),
                     AVRDroop(600.0, 4.0), iso)


def test_no_load_setting_shifts_the_droop_line():
    gov = GovernorDroop(1000.0, 5.0, no_load_freq_hz=61.5)
    assert power_at_frequency(gov, 60.0) == pytest.approx(500.0, rel=1e-12)  # 1.5 / 3 Hz
    assert power_at_frequency(gov, 61.5) == 0.0
    assert power_at_frequency(gov, 58.5) == pytest.approx(1000.0, rel=1e-12)
    assert power_at_frequency(gov, 50.0) == 1000.0


def test_default_no_load_is_the_nominal_frequency():
    for f in (57.0, 58.2, 59.9, 60.0, 61.0):
        assert power_at_frequency(GovernorDroop(1000.0, 5.0), f) == power_at_frequency(
            GovernorDroop(1000.0, 5.0, no_load_freq_hz=60.0), f)


def test_mixed_group_droop_unit_carries_its_set_load_at_nominal():
    r = parallel_load_sharing([gen("iso", iso=True), gen("d", no_load=61.5)], 1200.0)
    out = {o["gen_id"]: o["power_kw"] for o in r["gen_outputs"]}
    assert r["frequency_hz"] == 60.0
    assert out["d"] == pytest.approx(500.0, rel=1e-12)
    assert out["iso"] == pytest.approx(700.0, rel=1e-12)
    assert r["unserved_kw"] == pytest.approx(0.0, abs=1e-9)


def test_mixed_group_below_the_droop_set_load_runs_above_nominal():
    # 300 kW < 500 kW: the isochronous unit unloads to 0 kW and the droop unit
    # sets the frequency: 61.5 Hz - 0.3 x 3 Hz = 60.6 Hz.
    r = parallel_load_sharing([gen("iso", iso=True), gen("d", no_load=61.5)], 300.0)
    out = {o["gen_id"]: o["power_kw"] for o in r["gen_outputs"]}
    assert r["frequency_hz"] == pytest.approx(60.6, abs=1e-4)  # 0.01 kW power tolerance ~ 3e-5 Hz
    assert out["iso"] == 0.0
    assert out["d"] == pytest.approx(300.0, abs=0.01)
    assert r["unserved_kw"] == 0.0


def test_droop_only_units_with_different_no_load_settings():
    # 1000 (121.5 - 2 f) / 3 = 1000 kW gives f = 59.25 Hz, 750 kW and 250 kW.
    r = parallel_load_sharing([gen("a", no_load=61.5), gen("b")], 1000.0)
    out = {o["gen_id"]: o["power_kw"] for o in r["gen_outputs"]}
    assert r["frequency_hz"] == pytest.approx(59.25, abs=1e-4)
    assert out["a"] == pytest.approx(750.0, abs=0.01)
    assert out["b"] == pytest.approx(250.0, abs=0.01)


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -60.0, True, "61"])
def test_no_load_setting_must_be_finite_and_positive(bad):
    with pytest.raises(ValueError, match="no_load_freq_hz"):
        GovernorDroop(1000.0, 5.0, no_load_freq_hz=bad)


def test_isochronous_unit_refuses_a_no_load_setting():
    with pytest.raises(ValueError, match="no_load_freq_hz"):
        parallel_load_sharing([gen("iso", iso=True, no_load=61.0), gen("d")], 500.0)


def test_recommend_refuses_different_no_load_settings():
    with pytest.raises(ValueError, match="no_load_freq_hz"):
        recommend_droop_settings([gen("a", no_load=61.5), gen("b")], [0.5, 0.5])
