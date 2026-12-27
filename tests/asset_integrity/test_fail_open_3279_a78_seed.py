"""A78 (#3279): the detailed growth seed comes from the approximate result.

A missing approximate row, a None, NaN or non-numeric initial depth, or a
conversion error used to become an arbitrary 0.8 mm seed with no record. The
length is now not assessed, with the reason, and gives no life result.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
import pytest

from tests.asset_integrity.test_fail_open_3279_bs7910 import (
    _GrowthStub,
    _detailed,
)

_LEGACY_CONCAT = pytest.mark.filterwarnings(
    "ignore:The behavior of DataFrame concatenation:FutureWarning")


def _seeded(depths, length=10.0):
    stub = _GrowthStub()
    stub.approximate_flaw_growth_df = pd.DataFrame({
        "component": ["component"] * len(depths),
        "flaw_location": ["external"] * len(depths),
        "flaw_orientation": ["circumferential"] * len(depths),
        "initial_flaw_length": [length] * len(depths),
        "initial_flaw_depth": pd.Series(depths, dtype=object),
    })
    return stub


def _sweep(stub):
    # The sweep records a not-assessed length instead of raising for it.
    return stub._sweep_flaw_lengths(
        "flaw_growth", stub._flaw_growth_for_flaw_lengths, 1.0, 1, 1.0,
        pd.DataFrame({"bins": [0, 1000, 2000], "component": [0, 0, 0]}),
        "external", "circumferential")


@pytest.mark.parametrize("depths", [
    pytest.param([], id="no-approximate-row"),
    pytest.param([None], id="none"),
    pytest.param([float("nan")], id="nan"),
    pytest.param([float("inf")], id="inf"),
    pytest.param([-1.0], id="negative"),
    pytest.param([0.0], id="zero"),
    pytest.param([0.05], id="rounds-to-zero"),
    pytest.param(["1.0"], id="text"),
    pytest.param([True], id="bool"),
    pytest.param([np.bool_(True)], id="numpy-bool"),
    pytest.param([1 + 0j], id="complex"),
    pytest.param([pd.Timedelta(1)], id="timedelta"),
    pytest.param([pd.Timestamp("2026-01-01")], id="datetime"),
    pytest.param([np.ma.masked], id="masked"),
    pytest.param([2.0, 4.0], id="ambiguous-duplicate"),
])
def test_a78_invalid_seed_raises(depths):
    with pytest.raises(ValueError, match="initial flaw depth"):
        _detailed(_seeded(depths), [0, 0, 0])


@_LEGACY_CONCAT
@pytest.mark.parametrize("depth", [None, float("nan")], ids=["none", "nan"])
def test_a78_sweep_records_unseeded_length_not_assessed(depth):
    # c = 5 has no usable approximate depth; c = 10 has 4 mm (seed 3 mm).
    stub = _seeded([4.0])
    stub.approximate_flaw_growth_df.loc[1] = [
        "component", "external", "circumferential", 5.0, depth]
    stub.cfg.default["settings"]["c_array"] = [5.0, 10.0]
    table = _sweep(stub)
    assert set(table.c) == {10.0}
    [entry] = table.attrs["not_assessed"]
    assert entry["flaw_length"] == 5.0 and entry["assessed"] is False
    assert "initial flaw depth" in entry["reason"]


@pytest.mark.parametrize("depth, seed", [
    pytest.param(np.float64(4.0), 3.0, id="float64"),
    pytest.param(np.int32(4), 3.0, id="int32"),
    pytest.param(0.1 * 2, 0.2, id="decimal-built"),
    # 0.0667 * 0.75 = 0.050025 rounds to the 0.1 mm step, the smallest seed.
    pytest.param(0.0667, 0.1, id="smallest-step"),
])
def test_a78_valid_seed_is_three_quarters_of_approximate_depth(depth, seed):
    table = _detailed(_seeded([depth]), [0, 0, 0])
    assert table.a.iloc[0] == pytest.approx(seed, rel=1e-9)


def test_a78_identical_duplicate_rows_give_one_seed():
    table = _detailed(_seeded([4.0, 4.0]), [0, 0, 0])
    assert table.a.iloc[0] == pytest.approx(3.0)


def test_approximate_depth_half_step_preserves_detailed_life():
    from tests.asset_integrity.test_fail_open_3279_bs7910 import _approximate

    class Growth(_GrowthStub):
        def get_flaw_fad_properties(self):
            super().get_flaw_fad_properties()
            self.K_r = self.flaw.dimensions["a"] / 3.65

    stub = Growth()
    stub.cfg.default["settings"]["a_array"] = dict(start=2.4, end=3.4, step=0.1)
    counts = [0, 0, 1280]
    stub.approximate_flaw_growth_df = _approximate(stub, counts)
    assert stub.approximate_flaw_growth_df.initial_flaw_depth.iloc[0] == 3.4
    table = _detailed(stub, counts)
    # 3.4 x 0.75 rounds to 2.6 mm. Growth = 640 x 1e-8 x 25^3 = 0.1 mm/y.
    # Year 7 reaches 3.3 mm, the next step (year 11) exceeds 3.65 mm.
    assert table.a.iloc[0] == 2.6
    assert table.service_life.iloc[-1] == 7
