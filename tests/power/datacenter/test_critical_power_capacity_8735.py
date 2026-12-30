"""Block-redundant usable capacity and order independence (issue #8735).

Each active block carries load / n_active, so the weakest share limit sets the
capacity: usable = n_active x min(usable rating of each live active block,
reserve rating / blocks lost), and 0 when the reserve is out while a block is
lost. Hand values beside each case.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.power.datacenter.critical_power_capacity import (
    critical_power_capacity_screen as screen,
)


def test_unequal_blocks_usable_is_weakest_share():
    # 2 active blocks [400, 800] + reserve 600 at 1000 kW: 500 kW per block,
    # 400 < 500 leaves 100 kW short; usable = 2 x min(400, 800) = 800 kW (not 1200)
    r = screen(1000.0, "block_redundant", [400.0, 800.0, 600.0])
    assert r["normal_shortfall_kw"] == pytest.approx(100.0)
    assert r["usable_kw"] == pytest.approx(800.0)
    assert r["installed_kw"] == pytest.approx(1800.0)


def test_parity_case_maintenance_usable_and_remaining():
    # [600, 600, 600, 400] at 1200 kW, block 1 out for maintenance:
    # usable = 3 x min(600, 600, 400 / 1) = 1200 kW; a further block lost:
    # 3 x min(600, 400 / 2) = 600 kW
    r = screen(
        1200.0, "block_redundant", [600.0, 600.0, 600.0, 400.0], maintenance_mode=True
    )
    assert r["maintenance_unit"] == "block 1"
    assert r["usable_kw"] == pytest.approx(1200.0)
    assert r["installed_kw"] == pytest.approx(1600.0)
    assert r["worst_single_failure"]["unit"] == "block 2"
    assert r["worst_single_failure"]["remaining_kw"] == pytest.approx(600.0)
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(400.0)


def test_reserve_lost_while_block_out_leaves_nothing_usable():
    # [600, 600, 1000] at 1000 kW (500 kW per block), block 1 out, reserve carries 500:
    # usable = 2 x min(600, 1000 / 1) = 1200 kW; the reserve lost then strands
    # block 1's share, so remaining = 0 and 500 kW is short
    r = screen(1000.0, "block_redundant", [600.0, 600.0, 1000.0], maintenance_mode=True)
    assert r["maintenance_unit"] == "block 1"
    assert r["usable_kw"] == pytest.approx(1200.0)
    assert r["worst_single_failure"]["unit"] == "block 3 (reserve)"
    assert r["worst_single_failure"]["remaining_kw"] == 0.0
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(500.0)


def test_single_failure_remaining_matches_shortfall():
    # 1500 kW on [600, 600, 600, 400]: an active block lost puts 500 kW on a 400 kW
    # reserve, 100 kW short; remaining is the largest equal-share load it can carry,
    # 3 x min(600, 600, 400 / 1) = 1200 kW (old sum of live ratings: 1600 kW)
    r = screen(1500.0, "block_redundant", [600.0, 600.0, 600.0, 400.0])
    assert r["worst_single_failure"]["remaining_kw"] == pytest.approx(1200.0)
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(100.0)


def test_load_exactly_on_weakest_share_edge():
    # load 1200.3 kW over 3 active blocks: share 400.1 kW equals the 400.1 kW reserve
    r = screen(1200.3, "block_redundant", [600.0, 600.0, 600.0, 400.1])
    assert r["worst_single_failure"]["shortfall_kw"] == 0.0
    assert r["worst_single_failure"]["remaining_kw"] == pytest.approx(1200.3)
    assert r["concurrently_maintainable"] is True
    # float 3 * 400.1 = 1200.3000000000002 is a larger decimal input; exact comparison
    # (kept from #8646, test_small_deficits_are_failures) reports that excess as short.
    # The one-float-step allowance of _carries_load (#8890) does not apply: the reserve
    # rating 400.1 at 15 significant digits is below the share 400.1000000000000667
    over = screen(3 * 400.1, "block_redundant", [600.0, 600.0, 600.0, 400.1])
    # excess 2e-13 kW over 3 blocks: the reserve is short 2e-13 / 3 kW
    short = over["worst_single_failure"]["shortfall_kw"]
    assert short == pytest.approx(2e-13 / 3, rel=1e-9, abs=0)
    assert over["concurrently_maintainable"] is False


def test_reserve_out_no_block_lost_uses_weakest_active():
    # reserve is the worst further unit only after maintenance; with nothing lost the
    # usable capacity is 3 x min(500, 600, 700) = 1500 kW
    r = screen(1200.0, "block_redundant", [500.0, 600.0, 700.0, 300.0])
    assert r["usable_kw"] == pytest.approx(1500.0)
    assert r["installed_kw"] == pytest.approx(2100.0)


def test_n_plus_1_firm_exactly_on_load_no_warning():
    # N+1 of [400.1, 400.1, 400.1]: firm 2 x 400.1 = 800.2; load built as 2 * 400.1
    r = screen(2 * 400.1, "N+1", [400.1] * 3)
    assert not [w for w in r["warnings"] if "declared N+1 fails" in w]


def test_numpy_ratings_accepted_and_nan_refused():
    r = screen(np.int32(1000), "block_redundant", [np.int32(400), np.float64(800), 600])
    assert r["usable_kw"] == pytest.approx(800.0)
    for bad in (float("nan"), None, True, np.bool_(True), 1 + 0j, "400"):
        with pytest.raises(ValueError):
            screen(1000.0, "block_redundant", [bad, 800.0, 600.0])


@pytest.mark.parametrize(
    "ratings", [[999.9999999985, 999.9999999992], [999.9999999992, 999.9999999985]]
)
def test_2n_worst_unit_independent_of_order(ratings):
    # the larger shortfall is 1000 - 999.9999999985 = 1.5e-9 kW in either order
    r = screen(1000.0, "2N", ratings)
    assert r["worst_single_failure"]["shortfall_kw"] == pytest.approx(1.5e-9, rel=1e-6)
    assert r["worst_single_failure"]["remaining_kw"] == 999.9999999985
    assert r["concurrently_maintainable"] is False


def test_ten_decimal_modules_sum_exactly():
    # N+1 of ten 700000.1 kW modules: firm 9 x 700000.1 = 6300000.9 kW, exactly the load
    r = screen(6300000.9, "N+1", [700000.1] * 10)
    assert r["concurrently_maintainable"] is True
    assert not [w for w in r["warnings"] if "declared N+1 fails" in w]
    assert r["installed_kw"] == pytest.approx(7000001.0)
