# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Independent equilibrium oracle and parsed vertical-riser report checks.

All component inputs are synthetic, following test_suspended_tension.py.
NIST SP 811 (2008), Appendix B.8: foot = 0.3048 m exactly.
BIPM SI Brochure, ninth edition, Appendix 1, third CGPM (1901):
standard gravity = 980.665 cm/s² = 9.80665 m/s² and weight = mass * gravity.
OpenStax University Physics Volume 1, section 12.1: sum of forces = zero.
Source URLs and locators are recorded in the report's sources.json.
No expected value is obtained from the report builder or the module call.
"""
from __future__ import annotations

import importlib.util
import json
import math
import os
import re
import subprocess
import sys
from html.parser import HTMLParser
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.subsea.vertical_riser.vertical_riser_components import VerticalRiser

ROOT = Path(__file__).resolve().parents[3]
REPORT = ROOT / "docs/reports/modules/vertical_riser"
ARTIFACTS = ("report.html", "changes.json", "sources.json")
spec = importlib.util.spec_from_file_location("vertical_riser_report", REPORT / "build_report.py")
builder = importlib.util.module_from_spec(spec)
spec.loader.exec_module(builder)

# Physical comparison only: inherited 5e-4 relative tolerance bounds the legacy
# gravity ratio 9.81/9.80665 - 1. Existing nonzero-overpull tests also bound
# 0.4536*9.81/4.448222 - 1. Both are below 3.59e-4; the larger 5e-4 bound
# covers their nonnegative weighted average. This example has zero overpull.
# Neither this tolerance nor deterministic rebuilding is design acceptance.
FORCE_REL_TOL = 5e-4


def oracle():
    """Hand balance in SI units; synthetic inputs and cited conversion factors."""
    length = 100 * 1 * 0.3048  # ft * joints * m/ft, NIST.
    wet = 10 * 9.80665 / 1000  # kg/m * m/s² / (N/kN), BIPM.
    dry = 20 * 9.80665 / 1000  # Same conversion, synthetic dry mass.
    weight = wet * length  # kN/m * m; fully flooded, equal fluid densities.
    top = 0 + weight  # kN; OpenStax support balance, zero lower overpull.
    legacy_wet = 10 * 9.81 / 1000  # Characterization, not physical truth.
    legacy_top = legacy_wet * length
    difference_pct = 100 * abs(legacy_top - top) / abs(top)
    return {
        "joint_length": (100.0, "ft"), "joint_count": (1.0, "1"),
        "wet_mass": (10.0, "kg/m"), "dry_mass": (20.0, "kg/m"),
        "overpull": (0.0, "kip"), "fluid_density": (1000.0, "kg/m³"),
        "seawater_density": (1000.0, "kg/m³"), "water_depth": (1000.0, "m"),
        "reference_elevation": (0.0, "ft"),
        "placeholder_diameter": (1.0, "m"), "placeholder_area": (1.0, "m²"),
        "placeholder_inertia": (1.0, "m⁴"), "placeholder_axial": (1.0, "kN"),
        "placeholder_bending": (1.0, "kN·m²"),
        "foot_conversion": (0.3048, "m/ft"), "standard_gravity": (9.80665, "m/s²"),
        "legacy_gravity": (9.81, "m/s²"),
        "reference_length": (length, "m"), "reference_wet_force": (wet, "kN/m"),
        "reference_dry_force": (dry, "kN/m"), "reference_wet_force_n": (wet * 1000, "N/m"),
        "reference_weight": (weight, "kN"), "reference_bottom": (0.0, "kN"),
        "reference_top": (top, "kN"), "reference_support": (top, "kN"),
        "computed_length": (length, "m"), "computed_wet_force": (legacy_wet, "kN/m"),
        "computed_dry_force": (20 * 9.81 / 1000, "kN/m"),
        "computed_weight": (legacy_top, "kN"), "computed_bottom": (0.0, "kN"),
        "computed_top": (legacy_top, "kN"), "computed_support": (legacy_top, "kN"),
        "computed_net_contents": (0.0, "kN/m"),
        "difference": (abs(legacy_top - top), "kN"),
        "difference_pct": (difference_pct, "%"),
        # Upward to the next 0.1 percentage point, never nearest rounding.
        "upper_bound_pct": (math.ceil(difference_pct * 10) / 10, "%"),
    }


def roundoff(expected):
    """32 epsilon * max(1, |x|): budget for fewer than 16 arithmetic operations.

    Each multiplication/division/addition contributes at most machine epsilon;
    doubling the operation count allows unit conversion and sentinel-row sums.
    There is no subtractive cancellation in the nonnegative force sum.
    This budget checks arithmetic only, separately from the gravity deviation.
    """
    return 32 * sys.float_info.epsilon * max(1, abs(expected))


def fresh_module_values():
    """Run the established synthetic DataFrame setup without the report helper."""
    riser = VerticalRiser({
        "Analysis": {},
        "stack_up": {"overpull": {"top_tensioned": {
            "bottom_of_component": "Wellhead", "value": 0,
        }}},
        "Material": {"Fluid": {"Rho": 1000}, "SeaWater": {"Rho": 1000}},
    })
    riser.riser_type, riser.support_spring, riser.water_depth = "top_tensioned", True, 1000.0
    riser.stack_up_table = pd.DataFrame({
        "Component": ["Upper end", "Uniform pipe", "Wellhead"],
        "No. Of. Joints": [0, 1, 0], "Component Length": [0, 100, 0],
        "Component Top Elevation above Mudline": [0, 0, 0],
    }, dtype=object)
    riser.riser_joints = pd.DataFrame({"Component": ["Uniform pipe"]})
    pipe = dict.fromkeys(("StressOD", "StressID", "drag_diameter", "buoyancy_diameter",
                          "internal_fluid_ID", "A", "I", "J", "EI", "EA", "GJ"), 1.0)
    pipe.update(Name="Uniform pipe", MassPerUnitLength=20.0, wet_weight_per_unit_length=10.0)
    riser.pipe_properties = [{"section_properties": {"pipe": pipe}}]
    riser.evaluate_stack_up_properties()
    row = riser.stack_up_properties_df.iloc[1]
    return {
        "computed_length": row["stack_length"],
        "computed_wet_force": row["wet_weight_per_unit_length"],
        "computed_dry_force": row["dry_weight_per_unit_length"],
        "computed_weight": row["stack_in_service_weight"],
        "computed_bottom": row["component_bottom_effective_tension"],
        "computed_top": row["component_top_effective_tension"],
        "computed_support": riser.total_support_tension,
        "computed_net_contents": row["internal_fluid_weight_in_seawater_per_unit_length"],
    }


class Page(HTMLParser):
    """Collect visible numeric bindings, units, links and structural evidence."""

    def __init__(self, text):
        super().__init__()
        self.ids, self.links, self.resources, self.numbers, self.visible = [], [], [], [], []
        self.binding = self.hidden = None
        self.feed(text)

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.append(attrs["id"])
        if tag == "a":
            self.links.append(attrs["href"])
        if tag in {"style", "script"}:
            self.hidden = tag
        if tag in {"script", "link", "img", "iframe"}:
            self.resources.extend(attrs[k] for k in ("src", "href") if k in attrs)
        if "data-value" in attrs:
            self.binding = attrs

    def handle_endtag(self, tag):
        if tag == self.hidden:
            self.hidden = None
        if tag == "span":
            self.binding = None

    def handle_data(self, data):
        if not self.hidden:
            self.visible.append(data)
        if self.binding is not None:
            self.numbers.append((self.binding.copy(), data))


def assert_visible_matches(text, expected):
    """Check every displayed number and its printed unit, including repeats."""
    page = Page(text)
    assert page.numbers
    assert {attrs["data-value"] for attrs, _ in page.numbers} == set(expected)
    for attrs, visible in page.numbers:
        value, unit = expected[attrs["data-value"]]
        assert attrs["data-unit"] == unit
        assert attrs["data-source"].startswith("#")
        assert attrs["data-source"][1:] in page.ids
        assert visible == f"{value:.1f} {unit}"
    return page


def test_worked_values_match_independent_calculation():
    """Check all unrounded quantities and units against hand arithmetic."""
    record = builder.calculate()
    expected = oracle()
    assert set(record["values"]) == set(record["units"]) == set(expected)
    for key, (value, unit) in expected.items():
        assert record["units"][key] == unit
        assert record["values"][key] == pytest.approx(value, rel=0, abs=roundoff(value))
    # Independent physical balance: L=100*0.3048 m, w=10*g/1000 kN/m,
    # T_top=T_bottom+w*L=2.98906692 kN, displayed as 3.0 kN.
    assert 9.81 / 9.80665 - 1 < FORCE_REL_TOL
    for computed, reference in (
        ("computed_wet_force", "reference_wet_force"),
        ("computed_dry_force", "reference_dry_force"),
        ("computed_weight", "reference_weight"),
        ("computed_top", "reference_top"),
        ("computed_support", "reference_support"),
    ):
        assert record["values"][computed] == pytest.approx(
            expected[reference][0], rel=FORCE_REL_TOL, abs=roundoff(expected[reference][0])
        )
    values = record["values"]
    assert values["computed_top"] - values["computed_bottom"] == pytest.approx(
        values["computed_weight"], rel=0, abs=roundoff(values["computed_weight"])
    )
    assert values["upper_bound_pct"] >= values["difference_pct"]
    assert values["upper_bound_pct"] - values["difference_pct"] < 0.1


def test_visible_values_follow_computed_results(monkeypatch):
    """A changed production calculation must change the visible report value."""
    expected = oracle()
    for key, value in fresh_module_values().items():
        assert value == pytest.approx(expected[key][0], rel=0, abs=roundoff(value))
        expected[key] = (value, expected[key][1])
    assert_visible_matches((REPORT / "report.html").read_text(encoding="utf-8"), expected)
    original = VerticalRiser.evaluate_stack_up_properties

    def changed(riser):
        original(riser)
        # Deliberate synthetic fault large enough to change one-decimal display.
        riser.stack_up_properties_df.loc[1, "component_top_effective_tension"] += 1.0

    monkeypatch.setattr(VerticalRiser, "evaluate_stack_up_properties", changed)
    record = builder.calculate()
    mutated = dict(expected)
    mutated_top = expected["computed_top"][0] + 1.0
    difference = abs(mutated_top - expected["reference_top"][0])
    difference_pct = 100 * difference / abs(expected["reference_top"][0])
    for key, value in (
        ("computed_top", mutated_top), ("difference", difference),
        ("difference_pct", difference_pct),
        ("upper_bound_pct", math.ceil(difference_pct * 10) / 10),
    ):
        mutated[key] = (value, expected[key][1])
        assert record["values"][key] == pytest.approx(value, rel=0, abs=roundoff(value))
    text = builder.build(record)
    page = assert_visible_matches(text, mutated)
    tops = [text for attrs, text in page.numbers if attrs["data-value"] == "computed_top"]
    assert tops and set(tops) == {f"{expected['computed_top'][0] + 1:.1f} kN"}
    with pytest.raises(AssertionError):
        assert_visible_matches(text, expected)


def test_report_rebuild_is_deterministic(tmp_path):
    """Compare isolated CLI builds, delivered bytes and both JSON records."""
    environment = dict(os.environ, PYTHONPATH=str(ROOT / "src"), PYTHONDONTWRITEBYTECODE="1")
    for directory in (tmp_path / "first", tmp_path / "nested" / "second"):
        subprocess.run([sys.executable, str(REPORT / "build_report.py"),
                        "--output-dir", str(directory)], cwd=tmp_path,
                       env=environment, check=True, capture_output=True, text=True)
        assert {p.name for p in directory.iterdir()} == set(ARTIFACTS)
        for name in ARTIFACTS:
            assert (directory / name).read_bytes() == (REPORT / name).read_bytes(), name
    page = (REPORT / "report.html").read_text(encoding="utf-8")
    embedded = re.search(r'<script type="application/json" id="calculation-record">(.*?)</script>', page, re.S)
    record = json.loads(embedded[1])
    expected = oracle()
    assert record["units"] == {key: unit for key, (_, unit) in expected.items()}
    assert record["values"] == {key: round(value, 1) for key, (value, _) in expected.items()}


def test_scope_limits_and_report_pointers():
    """Require source resolution, ten sections, limits and local report links."""
    text = (REPORT / "report.html").read_text(encoding="utf-8")
    page = assert_visible_matches(text, oracle())
    assert len(page.ids) == len(set(page.ids))
    assert not page.resources
    assert re.findall(r'<section id="section-(\d+)"', text) == [str(n) for n in range(1, 11)]
    assert re.search(r'</section>\s*<div id="revision-history">', text)
    assert text.index('id="section-1"') < text.index('id="revision-history"') < text.index('id="section-2"')
    for link in page.links:
        if link.startswith("#"):
            assert link[1:] in page.ids
        elif not link.startswith("https:"):
            assert (REPORT / link.split("#")[0]).is_file(), link
    sources = json.loads((REPORT / "sources.json").read_text(encoding="utf-8"))["sources"]
    assert {s["url"] for s in sources} == {link for link in page.links if link.startswith("https:")}
    assert all(s["locator"] and s["http_status"] == 200 for s in sources)
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert changes["revision"] == builder.REVISION and changes["changes"]
    assert "engineering-changes" in page.ids
    for key in ("dynamic-response", "real-component-data", "tensioner-geotechnical", "design-acceptance"):
        limit = re.search(rf'<tr id="{key}">(.*?)</tr>', text, re.S)
        assert limit and "NOT_EVALUATED" in " ".join(Page(limit[1]).visible)
    visible = " ".join(page.visible)
    for phrase in ("kg/m", "N/m", "placeholders", "gravity deviation",
                   "roundoff", "reproducibility", "physical validation"):
        assert phrase in visible
    for pointer, target in (
        (REPORT / "README.md", "report.html"),
        (ROOT / "src/digitalmodel/subsea/vertical_riser/README.md",
         "../../../../docs/reports/modules/vertical_riser/report.html"),
    ):
        assert f"]({target})" in pointer.read_text(encoding="utf-8")


def test_only_synthetic_stack_up_path(monkeypatch):
    """Fail if the report enters spreadsheet, preparation or export workflows."""
    def forbidden(*args, **kwargs):
        pytest.fail("Report entered a preparation or export workflow")

    for name in ("prepare_riser_model", "read_riser_input_data", "get_fea_properties",
                 "calculate_joint_properties", "prepare_tensioner_data",
                 "prepare_geotechnical_data", "prepare_fea_model", "build_fea_model",
                 "prepare_shear7_model", "prepare_plots_and_save_data"):
        monkeypatch.setattr(VerticalRiser, name, forbidden)
    builder.calculate()


def test_html_and_embedded_json_are_escaped():
    """Escaping must survive a closing script tag and hostile unit text."""
    record = builder.calculate()
    probe = '</script><img src="invalid" onerror="alert(1)">&'
    record["units"]["computed_top"] = probe
    text = builder.build(record)
    assert probe not in text
    assert not Page(text).resources
    embedded = re.search(r'<script type="application/json" id="calculation-record">(.*?)</script>', text, re.S)
    assert json.loads(embedded[1])["units"]["computed_top"] == probe
