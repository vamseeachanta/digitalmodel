"""Issue #7106 finding F7, isochronous saturation.

Before the fix, a mixed group reported demand above the isochronous rating as
unserved at nominal frequency, even with droop capacity to spare. An
isochronous unit at its rating cannot add power, so the frequency falls and the
droop units carry the excess on their droop lines. Hand cases on a 60 Hz island,
5 % droop (3 Hz from no load to rated): P = rated x (f_nl - f) / 3 Hz.
"""

from __future__ import annotations

import pytest

from digitalmodel.power.microgrid.droop_control import (
    AVRDroop,
    Generator,
    GovernorDroop,
    parallel_load_sharing,
)


def gen(gen_id, rated, iso=False, no_load=None):
    return Generator(gen_id, GovernorDroop(rated, 0.0 if iso else 5.0, no_load_freq_hz=no_load),
                     AVRDroop(600.0, 4.0), iso)


def outputs(result):
    return {o["gen_id"]: o["power_kw"] for o in result["gen_outputs"]}


def test_excess_over_isochronous_rating_goes_to_droop_units():
    # 500 kW isochronous at rating; the droop unit carries 700 kW:
    # f = 60 - 3 x 700 / 1000 = 57.9 Hz. Nothing is unserved.
    r = parallel_load_sharing([gen("iso", 500.0, iso=True), gen("d", 1000.0)], 1200.0)
    assert outputs(r)["iso"] == pytest.approx(500.0, rel=1e-12)
    assert outputs(r)["d"] == pytest.approx(700.0, abs=0.01)
    assert r["frequency_hz"] == pytest.approx(57.9, abs=1e-4)
    assert r["unserved_kw"] == 0.0


def test_saturation_with_a_raised_no_load_setting():
    # Droop unit set to 61.5 Hz carries 500 kW at 60 Hz; at 1200 kW it carries
    # 1200 - 500 = 700 kW: f = 61.5 - 3 x 0.7 = 59.4 Hz.
    r = parallel_load_sharing([gen("iso", 500.0, iso=True), gen("d", 1000.0, no_load=61.5)], 1200.0)
    assert outputs(r)["iso"] == pytest.approx(500.0, rel=1e-12)
    assert outputs(r)["d"] == pytest.approx(700.0, abs=0.01)
    assert r["frequency_hz"] == pytest.approx(59.4, abs=1e-4)
    assert r["unserved_kw"] == 0.0


def test_load_above_all_capacity_is_unserved_at_full_droop():
    # 500 + 1000 kW of capacity against 1800 kW: 300 kW unserved, droop unit at rating.
    r = parallel_load_sharing([gen("iso", 500.0, iso=True), gen("d", 1000.0)], 1800.0)
    assert outputs(r) == pytest.approx({"iso": 500.0, "d": 1000.0}, abs=0.01)
    assert r["unserved_kw"] == pytest.approx(300.0, rel=1e-12)
    assert r["frequency_hz"] <= 57.0 + 1e-9


def test_isochronous_only_group_is_unchanged():
    r = parallel_load_sharing([gen("iso", 500.0, iso=True)], 800.0)
    assert outputs(r) == {"iso": 500.0}
    assert (r["frequency_hz"], r["unserved_kw"]) == (60.0, 300.0)


def test_load_within_isochronous_rating_is_unchanged():
    r = parallel_load_sharing([gen("iso", 500.0, iso=True), gen("d", 1000.0)], 400.0)
    assert outputs(r) == {"iso": 400.0, "d": 0.0}
    assert (r["frequency_hz"], r["unserved_kw"]) == (60.0, 0.0)


def test_overload_frequency_stays_at_or_below_nominal():
    # Droop unit set to 64 Hz is at rating (1000 kW) from 61 Hz down. At 1501 kW
    # both units are at rating and 1 kW is unserved; the frequency must not rise
    # above nominal (an isochronous unit above nominal would unload).
    units = [gen("iso", 500.0, iso=True), gen("d", 1000.0, no_load=64.0)]
    r = parallel_load_sharing(units, 1501.0)
    assert outputs(r) == pytest.approx({"iso": 500.0, "d": 1000.0}, rel=1e-12)
    assert r["unserved_kw"] == pytest.approx(1.0, rel=1e-9)
    assert r["frequency_hz"] <= 60.0
    # The 1800 kW case of a nominal-setting droop unit: full droop is at 57 Hz.
    r = parallel_load_sharing([gen("iso", 500.0, iso=True), gen("d", 1000.0)], 1800.0)
    assert r["frequency_hz"] == pytest.approx(57.0, abs=1e-9)
