"""#4396 review P2: the named-family report shows connected allowances.

The audit case (10 m2 at 0.020 A/m2 plus nine connected loads of 2 A) sizes
for 18.2 A. The demand table must show the 18 A allowance between the 0.2 A
zone row and the 18.2 A total, and the demand figure must include it.
"""

import pytest

from digitalmodel.cathodic_protection.b401_family_report import (
    _demand_rows,
    _demand_series,
)
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from tests.cathodic_protection.test_family_zone_demand_audit_4276 import _audit_case


def _results(cfg):
    return run_cathodic_protection(cfg)["results"]


def _rows_by_label(rows):
    return [row for row in rows if str(row[0]).startswith("Connected allowances")]


def test_sole_family_table_shows_connected_row_that_balances_total():
    results = _results(_audit_case("steel"))
    rows = _demand_rows(results)
    connected = _rows_by_label(rows)
    assert connected == [["Connected allowances", "-", "steel", "-", 18.0, 18.0, 18.0]]
    zone = next(row for row in rows if row[0] == "steel")
    total = rows[-1]
    assert total[0] == "Total"
    for col in (4, 5, 6):
        assert zone[col] + connected[0][col] == pytest.approx(total[col])
        assert total[col] == pytest.approx(18.2)


def test_connected_rows_are_per_named_family():
    cfg = _audit_case("first", "second")
    structure = cfg["inputs"]["structure"]
    base = structure["connected_current_allowances"][0]
    structure["connected_current_allowances"] = [
        {**base, "count": 2, "current_A_each": 2, "anode_family": "first"},
        {**base, "count": 7, "current_A_each": 2, "anode_family": "second"},
    ]
    results = _results(cfg)
    all_rows = _demand_rows(results)
    rows = _rows_by_label(all_rows)
    assert rows == [
        # Table labels match the figure series (#4349).
        ["Connected allowances (first)", "-", "first", "-", 4.0, 4.0, 4.0],
        ["Connected allowances (second)", "-", "second", "-", 14.0, 14.0, 14.0],
    ]
    # Two 0.2 A zones + 4 A + 14 A; each family carries its zone plus its allowance.
    assert all_rows[-1][4:] == pytest.approx([18.4, 18.4, 18.4])
    assert [results["anode_families"][n]["current_demand_A"]["mean"] for n in ("first", "second")] == pytest.approx([4.2, 14.2])


def test_demand_figure_includes_connected_allowance():
    results = _results(_audit_case("steel"))
    series = _demand_series(results, float(results["design_life_years"]))
    assert series["Connected allowances"] == [18.0, 18.0]
    assert series["steel"] == pytest.approx([0.2, 0.2])


def test_no_allowance_adds_no_row_or_series():
    cfg = _audit_case("steel")
    cfg["inputs"]["structure"]["connected_current_allowances"] = []
    results = _results(cfg)
    assert _rows_by_label(_demand_rows(results)) == []
    assert "Connected allowances" not in _demand_series(results, 25.0)


def test_multi_family_series_are_labelled_by_family():
    cfg = _audit_case("first", "second")
    structure = cfg["inputs"]["structure"]
    base = structure["connected_current_allowances"][0]
    structure["connected_current_allowances"] = [
        {**base, "count": 2, "current_A_each": 2, "anode_family": "first"},
        {**base, "count": 7, "current_A_each": 2, "anode_family": "second"},
    ]
    series = _demand_series(_results(cfg), 25.0)
    assert series["Connected allowances (first)"] == [4.0, 4.0]
    assert series["Connected allowances (second)"] == [14.0, 14.0]
    assert "Connected allowances" not in series
