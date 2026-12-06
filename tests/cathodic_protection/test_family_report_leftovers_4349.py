"""#4349 leftovers from the #4396 review: family report series labels and source attribution."""

import pytest

from digitalmodel.cathodic_protection.b401_family_report import (
    _citation_usage,
    _demand_series,
)
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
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
    assert "p. 242, Table 1 (" in text


def test_published_density_zone_has_no_empty_tabulated_row():
    usage = dict(_citation_usage(_results(_audit_case("steel"))))
    assert "steel: design current density" not in usage
    assert usage["steel: published design current density"]
