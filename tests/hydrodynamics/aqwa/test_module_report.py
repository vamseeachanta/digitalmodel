# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent synthetic oscillator and report presentation contracts.

The arithmetic basis is derived here from M*q'' + B*q' + K*q = 0;
no expected value is obtained from the report or damping implementation.
"""

import copy
from html.parser import HTMLParser
import importlib.util
import inspect
import json
import math
from pathlib import Path
import subprocess
import sys

import numpy as np
import pytest
from scipy.optimize import brentq


ROOT = Path(__file__).resolve().parents[3]
REPORT = ROOT / "docs/reports/modules/aqwa"
PACKAGE = ROOT / "src/digitalmodel/hydrodynamics/aqwa"


def load_file(name, path):
    """Load only the selected file, following the documented offline pattern."""
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture
def builder():
    return load_file("aqwa_report", REPORT / "build_report.py")


def oracle():
    """Hand calculation; all inputs are synthetic arithmetic choices.

    m=1 kg, a=1 kg, K=18 N/m, B=3 N*s/m; M=m+a=2 kg.
    Undamped harmonic balance: K-M*omega_n**2=0 -> omega_n=3 rad/s.
    Repeated characteristic root: Bcrit**2=4*M*K -> Bcrit=12 N*s/m.
    Thus T=2*pi/3 s, Bn=3 N*s/m, zeta=3/12=1/4, all grid ratios=1/4.
    The grid (1,2,4,5) rad/s strictly brackets 3; exclusion (4,5) does not.
    Algebraic factors, array indexes and display precision are not fitted data.
    """
    values = {
        "base_mass": (1.0, "kg"),
        "added_mass": (1.0, "kg"),
        "effective_mass": (2.0, "kg"),
        "stiffness": (18.0, "N/m"),
        "damping": (3.0, "N*s/m"),
        "natural_frequency": (3.0, "rad/s"),
        "natural_period": (2.0 * math.pi / 3.0, "s"),
        "critical_damping": (12.0, "N*s/m"),
        "resonant_damping": (3.0, "N*s/m"),
        "zeta": (1.0 / 4.0, "1"),
    }
    for index, frequency in enumerate((1.0, 2.0, 4.0, 5.0)):
        values[f"omega_{index}"] = (frequency, "rad/s")
        values[f"grid_ratio_{index}"] = (1.0 / 4.0, "1")
    return values


def roundoff_budget():
    """Derive a budget for this strictly interior root, rather than reuse one.

    brentq guarantees absolute root error <= xtol + rtol*abs(root).
    At root 3, rho=xtol/3+rtol bounds relative error. Reciprocal propagation
    bounds period and damping-ratio error by rho/(1-rho). Add 32 ulps at
    unity for interpolation, products, pi and division. The chosen 1e-12
    relative limit rounds this combined budget upward; absolute limit is zero.
    Constant interpolation and exact integer inputs avoid a data-error term.
    Endpoint snapping does not apply: residuals at 2 and 4 are -10 and 14 N/m.
    This budget does not cover a variable added-mass law or close roots.
    """
    parameters = inspect.signature(brentq).parameters
    rho = parameters["xtol"].default / 3.0 + parameters["rtol"].default
    return rho / (1.0 - rho) + 32.0 * math.ulp(1.0)


def fresh_call():
    helper = load_file("report_test_offline_damping", PACKAGE / "damping_physics.py")
    # Only critical_dof is called; the reader and solver packages stay unloaded.
    return helper.critical_dof(
        np.array([1.0, 2.0, 4.0, 5.0]), np.array([3.0] * 4),
        1.0, 18.0, 1.0, "heave",
    )


class Page(HTMLParser):
    """Read visible bindings separately from embedded data and styling."""

    def __init__(self, text):
        super().__init__()
        self.bindings = []
        self.active = None
        self.hidden = None
        self.visible = []
        self.ids = []
        self.sections = []
        self.links = []
        self.resources = []
        self.feed(text)

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.append(attrs["id"])
        if tag == "section":
            self.sections.append(attrs["id"])
        if tag in {"style", "script"}:
            self.hidden = tag
        if "data-quantity" in attrs:
            assert not self.hidden
            self.active = attrs
        if tag == "a":
            self.links.append(attrs["href"])
        if tag in {"link", "script", "img", "iframe"}:
            self.resources += [attrs[key] for key in ("src", "href") if key in attrs]

    def handle_endtag(self, tag):
        if tag == "span":
            self.active = None
        if tag == self.hidden:
            self.hidden = None

    def handle_data(self, data):
        if not self.hidden:
            self.visible.append(data)
        if self.active is not None:
            self.bindings.append((self.active.copy(), data))


def assert_visible(page, expected):
    """Check every displayed input, result, oracle and relative difference."""
    seen = set()
    for attrs, text in page.bindings:
        key, series = attrs["data-quantity"], attrs["data-series"]
        value, unit = expected[key]
        assert attrs["data-si-unit"] == unit
        scale = 100.0 if unit == "1" else 1.0  # percent definition
        displayed_unit = "%" if unit == "1" else unit
        if series == "difference":
            value, scale, displayed_unit = 0.0, 1.0, "%"
        else:
            assert series in {"computed", "independent"}
        assert attrs["data-unit"] == displayed_unit
        assert text == f"{value * scale:.1f} {displayed_unit}", (key, series)
        seen.add((key, series))
    assert len(page.bindings) == len(expected) * 3
    assert seen == {(key, series) for key in expected
                    for series in ("computed", "independent", "difference")}


def test_worked_values_match_independent_calculation(builder):
    record = builder.calculate()
    assert 0.0 < roundoff_budget() <= record["relative_tolerance"] <= 1e-12
    assert record["absolute_tolerance"] == 0.0
    expected = oracle()
    assert record["quantities"].keys() == expected.keys()
    for key, (value, unit) in expected.items():
        actual = record["quantities"][key]
        assert actual["unit"] == unit
        assert actual["value"] == pytest.approx(value, rel=1e-12, abs=0.0)
        assert actual["independent"] == pytest.approx(value, rel=1e-12, abs=0.0)
        assert actual["equation"]
        assert actual["source"] in {"synthetic", "derivation"}
    fresh = fresh_call()
    for key, helper_key in {
        "effective_mass": "denominator", "natural_frequency": "natural_frequency_rad_s",
        "natural_period": "natural_period_s", "resonant_damping": "damping_at_natural_frequency",
        "zeta": "zeta_at_natural_frequency",
    }.items():
        assert record["quantities"][key]["value"] == fresh[helper_key]
    assert record["quantities"]["critical_damping"]["value"] == (
        2.0 * fresh["denominator"] * fresh["natural_frequency_rad_s"]
    )
    for index, ratio in enumerate(fresh["critical_damping_ratio"]):
        assert record["quantities"][f"grid_ratio_{index}"]["value"] == ratio


def test_above_root_grid_is_refused(builder):
    helper = builder.load_helper()
    with pytest.raises(ValueError, match="heave: expected one resonance inside frequency grid; found 0"):
        helper.critical_dof(np.array([4.0, 5.0]), np.array([3.0, 3.0]),
                            1.0, 18.0, 1.0, "heave")
    assert builder.calculate()["refusal"] == "heave: expected one resonance inside frequency grid; found 0"


def test_visible_values_follow_computed_results(builder, monkeypatch):
    record = builder.calculate()
    expected = oracle()
    assert_visible(Page(builder.build(record)), expected)
    assert_visible(Page((REPORT / "report.html").read_text(encoding="utf-8")), expected)
    fresh = fresh_call()
    fresh_expected = dict(expected)
    for key, helper_key in {
        "effective_mass": "denominator", "natural_frequency": "natural_frequency_rad_s",
        "natural_period": "natural_period_s", "resonant_damping": "damping_at_natural_frequency",
        "zeta": "zeta_at_natural_frequency",
    }.items():
        fresh_expected[key] = (fresh[helper_key], expected[key][1])
    fresh_expected["critical_damping"] = (
        2.0 * fresh["denominator"] * fresh["natural_frequency_rad_s"], "N*s/m",
    )
    fresh_expected["damping"] = (fresh["damping"][0], "N*s/m")
    for index, ratio in enumerate(fresh["critical_damping_ratio"]):
        fresh_expected[f"grid_ratio_{index}"] = (ratio, "1")
    assert_visible(Page(builder.build(record)), fresh_expected)

    # Mutate the calculation boundary, not the render input. A stale renderer
    # must fail the independent visible-value checker even if JSON is updated.
    helper = builder.load_helper()
    original = helper.critical_dof

    def changed(*args, **kwargs):
        result = original(*args, **kwargs)
        result["natural_period_s"] *= 2.0  # deliberate test-only fault
        return result

    monkeypatch.setattr(helper, "critical_dof", changed)
    monkeypatch.setattr(builder, "load_helper", lambda: helper)
    mutated = Page(builder.build(builder.calculate()))
    period = [(attrs, text) for attrs, text in mutated.bindings
              if attrs["data-quantity"] == "natural_period" and attrs["data-series"] == "computed"]
    assert period[0][1] == f"{2.0 * expected['natural_period'][0]:.1f} s"
    with pytest.raises(AssertionError):
        assert_visible(mutated, expected)


def test_report_rebuild_is_deterministic(tmp_path):
    directories = (tmp_path / "first", tmp_path / "different" / "second")
    for directory in directories:
        subprocess.run([sys.executable, "-I", "-B", str(REPORT / "build_report.py"),
                        "--output-dir", str(directory)], cwd=tmp_path,
                       check=True, capture_output=True, text=True, timeout=60)
        assert sorted(path.name for path in directory.iterdir()) == [
            "changes.json", "report.html", "sources.json",
        ]
    for name in ("report.html", "changes.json", "sources.json"):
        assert (directories[0] / name).read_bytes() == (directories[1] / name).read_bytes()
        assert (directories[0] / name).read_bytes() == (REPORT / name).read_bytes()


def test_builder_does_not_import_package_or_solver(tmp_path):
    # Fail before any package, adapter or commercial API can be imported.
    guarded = '''
import importlib.abc
import runpy
import sys

class RejectPackage(importlib.abc.MetaPathFinder):
    def find_spec(self, fullname, path=None, target=None):
        if fullname.split(".")[0] in {"digitalmodel", "OrcFxAPI"}:
            raise AssertionError("Unexpected package or solver import")

sys.meta_path.insert(0, RejectPackage())
sys.argv = [sys.argv[1], "--output-dir", sys.argv[2]]
runpy.run_path(sys.argv[0], run_name="__main__")
'''
    subprocess.run([sys.executable, "-I", "-B", "-c", guarded,
                    str(REPORT / "build_report.py"), str(tmp_path / "guarded")],
                   cwd=tmp_path, check=True, capture_output=True, text=True, timeout=60)
    assert (tmp_path / "guarded" / "report.html").read_bytes() == (REPORT / "report.html").read_bytes()


def test_scope_limits_and_report_pointers(builder):
    text = (REPORT / "report.html").read_text(encoding="utf-8")
    page = Page(text)
    assert page.sections == [f"section-{index}" for index in range(1, 11)]
    assert text.index('</section>') < text.index('id="revision-history"') < text.index('id="section-2"')
    assert "engineering-changes" in page.ids
    assert len(page.ids) == len(set(page.ids))
    assert not page.resources
    assert all(link.startswith("#") and link[1:] in page.ids for link in page.links)
    for limitation in ("actual solver-output validity", "frequency-dependent added-mass qualification",
                       "viscous calibration", "hydrodynamic acceptance"):
        assert f"{limitation}: NOT_EVALUATED" in "".join(page.visible)
    assert "Reproducibility is a software check, not physical validation." in text
    assert "broader numerical qualification remains open" in text
    sources = json.loads((REPORT / "sources.json").read_text(encoding="utf-8"))
    for source in sources["sources"]:
        assert not Path(source["path"]).is_absolute()
        assert (ROOT / source["path"]).is_file()
        assert f"source-{source['id']}" in page.ids
    assert sources == builder.sources()
    assert json.loads((REPORT / "changes.json").read_text(encoding="utf-8")) == builder.CHANGES
    assert "[AQWA module report](report.html)" in (REPORT / "README.md").read_text(encoding="utf-8")
    assert "../../../../docs/reports/modules/aqwa/README.md" in (PACKAGE / "README.md").read_text(encoding="utf-8")


def test_html_and_embedded_json_are_escaped(builder):
    record = copy.deepcopy(builder.calculate())
    hostile = '</script><img src="unexpected" onerror="alert(1)">&'
    record["refusal"] = hostile
    record["quantities"]["base_mass"]["equation"] = hostile
    rendered = builder.build(record)
    page = Page(rendered)
    assert hostile in "".join(page.visible)
    assert not page.resources
    embedded = rendered.split('<script type="application/json" id="calculation-record">', 1)[1].split('</script>', 1)[0]
    assert "<" not in embedded and ">" not in embedded and "&" not in embedded
    assert json.loads(embedded)["refusal"] == hostile
