"""After-merge read of #8074: fault tolerance and the single-point list agree.

A block-redundant design always lists "transfer switch of each active block:
its failure drops that block's load", so it cannot also be fault tolerant
(Uptime concept: no single failure affects the critical load). The flag and the
list now come from one rule: fault_tolerant = concurrently maintainable and no
single point of failure listed. Two references are marked assumed.

Hand values: block [600] x 4 at 1800 kW is 1800 / 3 = 600 kW per active block;
losing a block moves 600 kW to the 600 kW reserve, shortfall 0, so the design
is concurrently maintainable. 2N [1000, 1000] at 900 kW: one path carries
900 kW alone, shortfall 0.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.power.datacenter.critical_power_capacity import (
    REFERENCES,
    critical_power_capacity_screen as screen,
    power_path_availability,
)

TRANSFER_SWITCH = "transfer switch of each active block"


@pytest.mark.parametrize(
    "load, ratings",
    [
        (1800.0, [600.0] * 4),  # the review's repro: 600 kW share, 600 kW reserve
        (np.int64(1800), [np.int64(600)] * 4),  # NumPy integer types
        (600.0, [600.0, 600.0]),  # one active block and the reserve
    ],
)
def test_block_redundant_with_transfer_switch_is_not_fault_tolerant(load, ratings):
    r = screen(load, "block_redundant", ratings)
    assert r["concurrently_maintainable"] is True
    assert r["worst_single_failure"]["shortfall_kw"] == 0.0
    assert any(e.startswith(TRANSFER_SWITCH) for e in r["single_points_of_failure"])
    assert r["fault_tolerant"] is False


def test_2n_still_fault_tolerant():
    r = screen(900.0, "2N", [1000.0, 1000.0])
    assert r["single_points_of_failure"] == []
    assert r["fault_tolerant"] is True


@pytest.mark.parametrize(
    "load, topology, ratings",
    [
        # Three active blocks at 600 x 0.95 = 570 kW each can carry 1710 kW.
        (np.int32(1710), "block_redundant", [np.int32(600)] * 4),
        (1800.0, "block_redundant", [600.0] * 4),
        (1801.0, "block_redundant", [600.0] * 4),
        (900.0, "2N", [1000.0, 1000.0]),
        (1000.0, "2N", [1000.0, 300.0]),
        (1425.0, "N+1", [500.0] * 4),
        (1000.0, "N", [500.0] * 2),
    ],
)
def test_fault_tolerance_matches_maintainability_and_single_points(load, topology, ratings):
    r = screen(load, topology, ratings, 0.95)
    assert r["fault_tolerant"] is (
        r["concurrently_maintainable"] and not r["single_points_of_failure"]
    )


@pytest.mark.parametrize(
    "bad",
    [
        math.nan,
        None,
        True,
        np.bool_(True),
        np.ma.masked,
        np.timedelta64(5),
        datetime.timedelta(hours=1),
        datetime.datetime(2026, 12, 31),
        1 + 0j,
        "1e3x",
    ],
)
@pytest.mark.parametrize("where", ["load", "rating", "derating"])
def test_block_screen_refuses_unusual_inputs(bad, where):
    args = [1800.0, "block_redundant", [600.0] * 4, 1.0]
    if where == "load":
        args[0] = bad
    elif where == "rating":
        args[2] = [600.0] * 3 + [bad]
    else:
        args[3] = {"ambient": bad}
    with pytest.raises(ValueError):
        screen(*args)


@pytest.mark.parametrize("bad", [None, [], [600.0, None], [600.0, math.nan]])
def test_block_screen_refuses_missing_ratings(bad):
    with pytest.raises(ValueError):
        screen(1800.0, "block_redundant", bad)


@pytest.mark.parametrize("bad", [None, 1, np.bool_(True), "yes"])
def test_block_screen_refuses_non_bool_maintenance_mode(bad):
    with pytest.raises(ValueError):
        screen(1800.0, "block_redundant", [600.0] * 4, 1.0, bad)


def _ref(prefix: str) -> str:
    (ref,) = [r for r in REFERENCES if r.startswith(prefix)]
    return ref


def test_unconfirmed_nec_clause_is_marked_assumed():
    ref = _ref("NEC (NFPA 70)")
    assert "assumed" in ref and "215.2(A)(1)" in ref


def test_billinton_allan_locator_is_marked_assumed():
    ref = _ref("Billinton and Allan")
    assert "assumed" in ref
    assert "doi:10.1007/978-1-4899-1860-4_2" in ref  # chapter 2 by its Crossref record
    availability_refs = power_path_availability([10.0], [0.1], 5.0)["references"]
    assert ref in availability_refs
