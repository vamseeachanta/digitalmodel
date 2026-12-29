"""Cooling-plant failure data from TM 5-698-5 (US Army, 22 July 2006) (#8044).

Source: TM 5-698-5, Survey of Reliability and Availability Information for
Power Distribution, Power Generation and HVAC Components, appendix B (PREP
database version 4.2), approved for public release. Rows: chillers on page
B-4 (H10-000, H10-200), cooling towers on page B-5 (H14-000), pumps on page
B-9 (H26-000, H26-100). Table 5-1 (page 5-1) defines Ai = MTBF / (MTBF + MTTR)
and failures per year = 8760 / MTBF. The recomputed Ai agrees within 1e-7.
For H14-000 the printed Ai falls below the range allowed by rounding MTBF
and MTTR to the displayed precision. The cause is not established.
"""

import pytest

from digitalmodel.thermal.cooling_redundancy import (
    HOURS_PER_YEAR,
    cooling_redundancy_screen,
    koon_availability,
    unit_availability,
)
from digitalmodel.thermal.cooling_reliability_data import TM_5_698_5, tm5_698_5_unit

PRINTED = {
    # item: (MTBF h, MTTR h, inherent availability, failures per year, page)
    "H10-000": (74109.90, 12.62, 0.999829779, 0.11820, "B-4"),
    "H10-200": (190872.1, 14.52, 0.999923928, 0.04589, "B-4"),
    "H14-000": (272229.7, 80.89, 0.999702865, 0.03218, "B-5"),
    "H26-000": (1387387.0, 7.09, 0.999994889, 0.00631, "B-9"),
    "H26-100": (1507638.0, 6.75, 0.999995523, 0.00581, "B-9"),
}


@pytest.mark.parametrize("item", sorted(PRINTED))
def test_rows_hold_the_printed_values(item):
    mtbf, mttr, ai, per_year, page = PRINTED[item]
    row = tm5_698_5_unit(item)
    assert row["mtbf_h"] == mtbf
    assert row["mttr_h"] == mttr
    assert row["inherent_availability"] == ai
    assert row["failures_per_year"] == per_year
    assert f"page {page}" in row["locator"]


@pytest.mark.parametrize("item", sorted(PRINTED))
def test_table_5_1_formulas_reproduce_the_printed_columns(item):
    row = tm5_698_5_unit(item)
    assert unit_availability(row["mtbf_h"], row["mttr_h"]) == pytest.approx(
        row["inherent_availability"], abs=1e-7)
    assert HOURS_PER_YEAR / row["mtbf_h"] == pytest.approx(row["failures_per_year"], abs=5e-6)


def test_rows_feed_the_screen():
    chiller = tm5_698_5_unit("H10-200")
    out = cooling_redundancy_screen(
        1000.0,
        [{"name": "chillers", "unit_capacity_kw": 500.0, "configuration": "N+1",
          "mtbf_h": chiller["mtbf_h"], "mttr_h": chiller["mttr_h"]}],
        header="looped",
    )
    a = 190872.1 / (190872.1 + 14.52)
    # 2-of-3: 3 a^2 (1 - a) + a^3
    hand = 3 * a ** 2 * (1 - a) + a ** 3
    assert out["subsystems"][0]["availability"] == pytest.approx(hand, rel=1e-12)
    assert koon_availability(3, 2, a) == pytest.approx(hand, rel=1e-12)


def test_every_row_names_its_source_and_item():
    assert set(TM_5_698_5) == set(PRINTED)
    for item, row in TM_5_698_5.items():
        assert row["item"] == item
        assert "TM 5-698-5" in row["source"]


def test_unknown_item_is_refused():
    with pytest.raises(KeyError, match="not held"):
        tm5_698_5_unit("H99-000")


def test_h14_discrepancy_exceeds_input_rounding():
    row = tm5_698_5_unit("H14-000")
    # The lowest possible Ai takes the shortest MTBF and the longest repair.
    minimum = unit_availability(row["mtbf_h"] - 0.05, row["mttr_h"] + 0.005)
    assert minimum == pytest.approx(0.9997029310781924, abs=1e-15)
    assert row["inherent_availability"] < minimum
    assert "H14-000" in __doc__ and "not established" in __doc__
