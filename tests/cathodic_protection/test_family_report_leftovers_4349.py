"""#4349 leftovers from the #4396 review: family report series labels and source attribution."""

import pytest

from digitalmodel.cathodic_protection.b401_family_report import (
    _citation_usage,
    _demand_series,
)
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.report_adapters import (
    FIG_DEMAND_VS_TIME,
    anode_design_report,
)
from digitalmodel.reporting import TableBlock
from tests.cathodic_protection.test_family_zone_demand_audit_4276 import _audit_case


def _results(cfg):
    return run_cathodic_protection(cfg)["results"]


def test_zone_named_like_the_allowance_series_keeps_both_series():
    cfg = _audit_case("steel")
    zone = cfg["inputs"]["structure"]["zones"][0]
    zone["zone"] = "Connected allowances"
    zone["anode_family"] = "steel"
    results = _results(cfg)
    series = _demand_series(results, 25.0)
    # The zone keeps its own name; the allowance series is labelled apart.
    assert series["Connected allowances"] == pytest.approx([0.2, 0.2])
    assert series["Connected allowances (connected items)"] == [18.0, 18.0]


def test_references_attribute_published_densities_and_allowances():
    cfg = _audit_case("steel")
    allowance = cfg["inputs"]["structure"]["connected_current_allowances"][0]
    allowance["source"] = {**allowance["source"], "locator": "test-only allowance locator"}
    results = _results(cfg)
    usage = dict(_citation_usage(results))
    density_rows = [k for k in usage if k == "steel: published design current density"]
    assert density_rows, sorted(usage)
    allowance_rows = [k for k in usage if k.startswith("Connected allowances (steel)")]
    assert len(allowance_rows) == 1
    (source,) = [r for r in results["input_sources"] if "current_A_each" in r]
    text = " ".join(str(x) for x in usage[allowance_rows[0]])
    assert source["locator"] == "test-only allowance locator"
    assert source["url"] in text and source["locator"] in text
    density_text = " ".join(str(x) for x in usage["steel: published design current density"])
    assert "test-only allowance locator" not in density_text


# #4413 review leftovers.
from digitalmodel.cathodic_protection.b401_family_report import _demand_rows  # noqa: E402


def _two_colliding_zones():
    cfg = _audit_case("steel")
    zones = cfg["inputs"]["structure"]["zones"]
    zones[0]["zone"] = "Connected allowances"
    zones.append({**zones[0], "zone": "Connected allowances (connected items)", "area_m2": 25.0})
    return _results(cfg)


def test_allowance_label_avoids_every_zone_name():
    results = _two_colliding_zones()
    series = _demand_series(results, 25.0)
    assert series["Connected allowances"] == pytest.approx([0.2, 0.2])
    assert series["Connected allowances (connected items)"] == pytest.approx([0.5, 0.5])
    allowance = [k for k, v in series.items() if v == [18.0, 18.0]]
    assert allowance == ["Connected allowances (connected items 2)"]


def test_demand_table_uses_the_figure_label():
    results = _two_colliding_zones()
    labels = [row[0] for row in _demand_rows(results)]
    assert labels.count("Connected allowances") == 1  # the zone
    assert "Connected allowances (connected items 2)" in labels
    (allowance_row,) = [r for r in _demand_rows(results) if r[4] == 18.0]
    assert allowance_row[0] in _demand_series(results, 25.0)


def test_published_area_source_is_cited():
    results = _results(_audit_case("steel"))
    usage = dict(_citation_usage(results))
    text = " ".join(str(x) for x in usage["steel: published area"])
    assert "Audit assumptions for zone area and effective phase densities (" in text


def test_published_density_zone_has_no_empty_tabulated_row():
    usage = dict(_citation_usage(_results(_audit_case("steel"))))
    assert "steel: design current density" not in usage
    assert usage["steel: published design current density"]


@pytest.mark.parametrize("families", [(), ("steel",)], ids=["single", "family"])
@pytest.mark.parametrize("source_kind", ["area", "density", "both"])
def test_published_sources_without_connected_loads_omit_allowance(families, source_kind):
    cfg = _audit_case(*families)
    structure = cfg["inputs"]["structure"]
    structure["connected_current_allowances"] = []
    zone = structure["zones"][0]
    if source_kind == "area":
        del zone["effective_current_density_A_m2"]
        del zone["density_source"]
    elif source_kind == "density":
        del zone["area_source"]
    results = _results(cfg)
    assert results["input_sources"]
    assert not any("current_A_each" in row for row in results["input_sources"])
    assert "connected_current_allowance_A" not in results


@pytest.mark.parametrize("stored_zero", [False, True], ids=["absent", "legacy-zero"])
def test_single_report_keeps_cited_area_zone_named_like_allowance(stored_zero):
    cfg = _audit_case()
    structure = cfg["inputs"]["structure"]
    structure["connected_current_allowances"] = []
    zone = structure["zones"][0]
    zone["zone"] = "Connected allowances"
    del zone["effective_current_density_A_m2"]
    del zone["density_source"]
    cfg = run_cathodic_protection(cfg)
    if stored_zero:
        cfg["results"]["connected_current_allowance_A"] = 0.0
    spec = anode_design_report(cfg)
    table = next(
        block
        for section in spec.sections
        for block in section.blocks
        if isinstance(block, TableBlock)
        and block.title == "Current density, coating breakdown and demand by zone"
    )
    assert [row[0] for row in table.rows] == ["Connected allowances", "Total"]
    demand = cfg["results"]["current_demand_A"]["Connected allowances"]
    assert table.rows[0][-3:] == pytest.approx(
        [demand[f"I_{phase}_A"] for phase in ("initial", "mean", "final")]
    )
    figure = next(f for f in spec.figure_blocks() if f.figure_id == FIG_DEMAND_VS_TIME)
    assert figure.plotly is not None
    (trace,) = figure.plotly["data"]
    assert trace["name"] == "Connected allowances"
    assert trace["y"] == pytest.approx([demand["I_mean_A"]] * len(trace["x"]))
    assert demand["I_mean_A"] > 0
