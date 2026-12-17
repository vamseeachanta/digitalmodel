"""#4396 review P2: the named-family report shows connected allowances.

The audit case (10 m2 at 0.020 A/m2 plus nine connected loads of 2 A) sizes
for 18.2 A. The demand table must show the 18 A allowance between the 0.2 A
zone row and the 18.2 A total, and the demand figure must include it.
"""

import pytest

from digitalmodel.cathodic_protection.b401_family_report import (
    _demand_rows,
    _demand_series,
    build_b401_family_sections,
)
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.report_adapters import anode_design_report
from digitalmodel.reporting import render_html
from digitalmodel.reporting.spec import FigureBlock, TableBlock
from tests.cathodic_protection.test_family_zone_demand_audit_4276 import _audit_case


def _results(cfg):
    return run_cathodic_protection(cfg)["results"]


def _rows_by_label(rows):
    return [row for row in rows if row[0].startswith("Connected allowances: ")]


def test_sole_family_table_shows_connected_row_that_balances_total():
    results = _results(_audit_case("steel"))
    rows = _demand_rows(results)
    connected = _rows_by_label(rows)
    assert [row[:7] for row in connected] == [
        ["Connected allowances: steel", "-", "steel", "-", 18.0, 18.0, 18.0]
    ]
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
    assert [row[:7] for row in rows] == [
        ["Connected allowances: first", "-", "first", "-", 4.0, 4.0, 4.0],
        ["Connected allowances: second", "-", "second", "-", 14.0, 14.0, 14.0],
    ]
    # Two 0.2 A zones + 4 A + 14 A; each family carries its zone plus its allowance.
    assert all_rows[-1][4:7] == pytest.approx([18.4, 18.4, 18.4])
    assert [results["anode_families"][n]["current_demand_A"]["mean"] for n in ("first", "second")] == pytest.approx([4.2, 14.2])


def test_demand_figure_includes_connected_allowance():
    results = _results(_audit_case("steel"))
    series = _demand_series(results, float(results["design_life_years"]))
    assert series["Connected allowances: steel"] == [18.0, 18.0]
    assert series["steel"] == pytest.approx([0.2, 0.2])


def test_no_allowance_adds_no_row_or_series():
    cfg = _audit_case("steel")
    cfg["inputs"]["structure"]["connected_current_allowances"] = []
    results = _results(cfg)
    assert _rows_by_label(_demand_rows(results)) == []
    assert not any(
        name.startswith("Connected allowances: ")
        for name in _demand_series(results, 25.0)
    )


def test_multi_family_series_are_labelled_by_family():
    cfg = _audit_case("first", "second")
    structure = cfg["inputs"]["structure"]
    base = structure["connected_current_allowances"][0]
    structure["connected_current_allowances"] = [
        {**base, "count": 2, "current_A_each": 2, "anode_family": "first"},
        {**base, "count": 7, "current_A_each": 2, "anode_family": "second"},
    ]
    series = _demand_series(_results(cfg), 25.0)
    assert series["Connected allowances: first"] == [4.0, 4.0]
    assert series["Connected allowances: second"] == [14.0, 14.0]
    assert "Connected allowances" not in series


def test_zone_named_connected_allowances_keeps_its_trace():
    cfg = _audit_case("steel")
    cfg["inputs"]["structure"]["zones"][0]["zone"] = "Connected allowances"
    results = _results(cfg)
    sections = build_b401_family_sections(cfg["inputs"], results)
    demand = next(section for section in sections if section.key == "current-demand")
    table = next(block for block in demand.blocks if isinstance(block, TableBlock))
    figure = next(block for block in demand.blocks if isinstance(block, FigureBlock))
    traces = {trace["name"]: trace["y"] for trace in figure.plotly["data"]}
    assert traces["Connected allowances"] == pytest.approx([0.2, 0.2])
    assert traces["Connected allowances: steel"] == [18.0, 18.0]
    assert sum(trace[0] for trace in traces.values()) == pytest.approx(table.rows[-1][5])


@pytest.mark.parametrize("route", ["single", "family"])
def test_zone_cannot_use_the_connected_allowance_prefix(route):
    cfg = _audit_case(*(() if route == "single" else ("steel",)))
    cfg["inputs"]["structure"]["zones"][0]["zone"] = "Connected allowances: steel"
    with pytest.raises(ValueError, match="reserved.*Connected allowances:"):
        _results(cfg)


def test_allowance_trace_names_the_only_receiving_family():
    cfg = _audit_case("first", "second")
    cfg["inputs"]["structure"]["connected_current_allowances"][0]["anode_family"] = "second"
    series = _demand_series(_results(cfg), 25.0)
    assert series["Connected allowances: second"] == [18.0, 18.0]


def test_each_input_locator_appears_in_demand_table_and_references():
    cfg = _audit_case("steel")
    structure = cfg["inputs"]["structure"]
    base = structure["connected_current_allowances"][0]
    structure["connected_current_allowances"] = [
        {**base, "count": 2, "source": {**base["source"], "locator": "Allowance group one"}},
        {**base, "count": 7, "source": {**base["source"], "locator": "Allowance group two"}},
    ]
    zone = structure["zones"][0]
    zone["density_source"] = {**zone["density_source"], "locator": "Effective density input"}
    structure["zones"].append({
        **zone,
        "zone": "another-zone",
        "density_source": {**zone["density_source"], "locator": "Another density input"},
    })
    results = _results(cfg)
    sections = build_b401_family_sections(cfg["inputs"], results)
    tables = {
        section.key: next(block for block in section.blocks if isinstance(block, TableBlock))
        for section in sections
    }
    demand_table = tables["current-demand"]
    assert demand_table.columns[-1] == "Source"
    rows = {row[0]: row for row in demand_table.rows}
    assert "Effective density input" in rows["steel"][-1]
    assert "Another density input" in rows["another-zone"][-1]
    for locator in ("Allowance group one", "Allowance group two"):
        assert locator in rows["Connected allowances: steel"][-1]
    references = tables["references"].rows
    density_reference = next(row for row in references if row[0] == "steel: design current density")
    assert "Effective density input" in density_reference[1]
    assert any(row[0] == "another-zone: design current density"
               and "Another density input" in row[1] for row in references)
    for locator in ("Allowance group one", "Allowance group two"):
        assert any(
            "Connected allowances: steel" in row[0] and locator in row[1]
            for row in references
        )
    html = render_html(anode_design_report(cfg))
    for locator in ("Effective density input", "Another density input",
                    "Allowance group one", "Allowance group two"):
        assert html.count(locator) >= 2


def test_supplied_concrete_densities_distinguish_maintenance_from_phase_checks():
    cfg = _audit_case("steel")
    zone = cfg["inputs"]["structure"]["zones"][0]
    zone.update(base_zone="concrete_embedded", reinforcement_area_m2=10.0)
    del zone["area_m2"]
    zone["effective_current_density_A_m2"] = dict(zip(
        ("initial", "mean", "final"), (0.01, 0.02, 0.04)
    ))
    results = _results(cfg)
    demand = next(section for section in build_b401_family_sections(cfg["inputs"], results)
                  if section.key == "current-demand")
    table = next(block for block in demand.blocks if isinstance(block, TableBlock))
    figure = next(block for block in demand.blocks if isinstance(block, FigureBlock))
    assert table.rows[0][4:7] == pytest.approx([0.1, 0.2, 0.4])
    assert _demand_series(results, 25.0)["steel"] == pytest.approx([0.2, 0.2])
    assert "mean density" in figure.caption
    assert "initial and final" in figure.caption
    assert "Table x-3" not in figure.caption
