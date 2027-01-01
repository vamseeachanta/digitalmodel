# ABOUTME: Tests for the BSEE OGOR-A deepwater inventory by first-production year (#891).
# ABOUTME: Synthetic rows: activity, earliest date, area and water-depth filter, bad input.
"""Tests for digitalmodel.well_access.bsee_inventory."""

from __future__ import annotations

import datetime

import numpy as np
import pytest

from digitalmodel.well_access import load_demand_scenario
from digitalmodel.well_access.bsee_inventory import inventory_by_first_year


def _row(api, area="MC  809", date="20160515", days="31", oil="000000100", gas="0"):
    r = ["G1", "A1", "202501", days, "O", oil, gas, "0", api, "08", area]
    return r + ["1", "OP", "F", "0", "S01", date, "", ""]


ROWS = [
    _row("A", date="20120301", days="00", oil="0"),  # older idle completion sets the year
    _row("A", date="20160515"),  # a later date after it must not replace 2012
    _row("B", date="20160101", days="00", oil="0"),  # never active in the year
    _row("C", area="GA  272", date="20160101"),  # shelf area
    _row("D", date="20250101", days="00", oil="0", gas="5"),  # gas only counts as active
    _row("E", date=""),
    _row("E", date="19990731"),  # blank date on another completion is skipped
]
DEPTH = {"A": 1500.0, "D": 1499.9999999999, "E": np.int32(800)}


def test_counts_active_wells_by_earliest_year():
    assert inventory_by_first_year(ROWS) == {1999: 1, 2012: 1, 2025: 1}


def test_water_depth_floor_counts_value_on_edge():
    # D = 1499.9999999999 is on the 1,500 ft edge within rel 1e-9; E (800 ft) is below.
    assert inventory_by_first_year(ROWS, DEPTH, min_water_depth_ft=15 * 100) == {
        2012: 1,
        2025: 1,
    }
    assert inventory_by_first_year(ROWS, DEPTH, min_water_depth_ft=np.int32(1501)) == {}


def test_areas_select_shelf():
    assert inventory_by_first_year(ROWS, areas=("GA",)) == {2016: 1}


@pytest.mark.parametrize(
    "bad",
    [True, np.bool_(True), float("nan"), None, 1j, "1500", -1.0,
     datetime.timedelta(1), datetime.datetime(2025, 1, 1)],
)
def test_bad_depth_floor_and_depth_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        inventory_by_first_year(ROWS, DEPTH, min_water_depth_ft=bad)
    with pytest.raises((TypeError, ValueError)):
        inventory_by_first_year(ROWS, {**DEPTH, "A": bad}, min_water_depth_ft=1.0)


@pytest.mark.parametrize(
    "rows",
    [
        [_row("A", days="-1")],
        [_row("A", oil="nan")],
        [_row("A", oil=None)],
        [_row("A", oil=True)],
        [_row("A", date="2016")],
        [_row("A", date="00160515")],
        [_row("A", date="2016-05-15")],
        [_row("A", date="")],  # active well without a date
        [_row("A")[:16]],  # field 16 missing
        [_row(float("nan"))],  # API missing
        [_row(None)],
        [_row("")],
        [_row("   ")],
        [_row(np.int32(608))],
        [_row("A", area=float("nan"))],  # area missing
        [_row("A", area=None)],
        [_row("A", area="")],
        [_row("A", area="  ")],
        ["not a row of fields, only text"],
    ],
)
def test_malformed_rows_refused(rows):
    with pytest.raises((TypeError, ValueError)):
        inventory_by_first_year(rows)


def test_missing_depth_refused_only_when_floor_set():
    assert inventory_by_first_year(ROWS, {}, min_water_depth_ft=0) == {1999: 1, 2012: 1, 2025: 1}
    with pytest.raises(ValueError, match="no water depth"):
        inventory_by_first_year(ROWS, {"A": 1600.0}, min_water_depth_ft=1)
    with pytest.raises(TypeError):
        inventory_by_first_year(ROWS, areas="MC")


def test_shipped_inventory_is_the_yearly_ogor_snapshot():
    inv = load_demand_scenario()["inventory"]
    assert all(r["first_year"] == r["last_year"] for r in inv)
    years = [r["first_year"] for r in inv]
    assert years == list(range(1990, 2026))
    assert sum(r["wells"] for r in inv) == 870


@pytest.mark.parametrize("order", [1, -1])
def test_producing_row_in_area_counts_in_either_order(order):
    # One producing MC row and an idle shelf row: counted whatever the row order.
    rows = [_row("A", area="MC  809", date="20160101"),
            _row("A", area="GA  272", date="20100101", days="00", oil="0")][::order]
    assert inventory_by_first_year(rows) == {2010: 1}
    assert inventory_by_first_year(rows, areas=("MC",)) == {2010: 1}
    # Producing only outside ``areas``: not counted, in either order.
    assert inventory_by_first_year(rows, areas=("GA",)) == {}
    # Producing in both areas: counted for each area asked.
    both = [_row("B", area="MC  809"), _row("B", area="WD  100")][::order]
    assert inventory_by_first_year(both, areas=("MC",)) == {2016: 1}
    assert inventory_by_first_year(both, areas=("WD",)) == {2016: 1}


@pytest.mark.parametrize("date", ["20161399", "99999999", "20190229", "20250001", "20250100"])
def test_impossible_first_production_date_refused(date):
    with pytest.raises(ValueError, match="first-production date"):
        inventory_by_first_year([_row("A", date=date)])


def test_area_generator_selects_all_matching_wells():
    rows = [_row("A", date="20160229"), _row("B", area="GC  100"), _row("C")]
    assert inventory_by_first_year(rows, areas=iter(["MC", "GC"])) == {2016: 3}


@pytest.mark.parametrize("code", ["", "  ", "M", "MC 809", "12"])
def test_malformed_area_filter_refused(code):
    with pytest.raises(ValueError, match="areas"):
        inventory_by_first_year(ROWS, areas=[code])
