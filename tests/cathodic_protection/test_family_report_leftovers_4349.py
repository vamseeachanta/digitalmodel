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
    results = _results(_audit_case("steel"))
    usage = dict(_citation_usage(results))
    density_rows = [k for k in usage if k == "steel: published design current density"]
    assert density_rows, sorted(usage)
    allowance_rows = [k for k in usage if k.startswith("Connected allowances (steel)")]
    assert len(allowance_rows) == 1
    source = results["input_sources"][-1]
    text = " ".join(str(x) for x in usage[allowance_rows[0]])
    assert source["url"] in text and source["locator"] in text
