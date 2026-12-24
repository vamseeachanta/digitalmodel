"""Report contracts: coverage, unaltered results, escaping and unsigned summary."""
from copy import deepcopy
from pathlib import Path
import subprocess
import sys

import numpy as np
import pytest
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import (
    SIGNIFICANT_FIGURES, InputReference, _MOST_DIGITS, fmt_number, input_assessments, render_report,
    write_report,
)

N001 = "DNVGL-ST-N001 (2016-06)"
INPUTS = dict(gross_mass_t=40., plate_thickness_mm=50., pin_diameter_mm=80.,
              hole_diameter_mm=82., outer_radius_mm=100., yield_strength_mpa=355.)


def case():
    return code_sensitivity("lifting_padeye", INPUTS, N001)


def test_worked_example_and_blank_signoff(tmp_path):
    result = case()
    before = deepcopy(result)
    doc = render_report(result)
    assert result == before
    assert "0.8637" in doc and "1.436" in doc  # 4 significant figures
    assert "Comparable codes change the verdict." in doc
    front, appendix = doc.split('<section class="appendix">')
    assert 'class="signoff"' in front
    assert '<th>Prepared</th><th>Checked</th><th>Approved</th><th>Date</th>' in front
    assert '<td></td><td></td><td></td><td></td>' in front
    assert 'page-break-before: always' in doc
    for row in result["codes"]:
        assert row["basis"] in appendix
        for step in row["steps"].values():
            assert f"<td>{fmt_number(step['value'])}</td>" in appendix
    # r2 printed raw floats such as 2.294427190999916 and 1260.4665216477138
    assert "2.294427190999916" not in doc and "1260.4665216477138" not in doc
    assert "<td>1260</td>" in appendix
    path = write_report(result, tmp_path / "report.html")
    assert path.read_text(encoding="utf-8") == doc
    assert b'\r' not in path.read_bytes()
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("value, flagged", [(40., False), (300., False), (39.9, True), (300.1, True)])
def test_inclusive_test_range(value, flagged):
    result = code_sensitivity("lift_dynamic_factor", {"gross_mass_t": value}, N001)
    row = next(a for a in input_assessments(result) if a["name"] == "gross_mass_t")
    assert row["unusual"] is flagged
    assert row["standard_sizes"] == "not established"


def test_single_case_coverage_and_missing_evidence():
    result = case()
    assert not any(a["unusual"] for a in input_assessments(result))
    result["inputs"]["plate_thickness_mm"] = 51
    row = next(a for a in input_assessments(result) if a["name"] == "plate_thickness_mm")
    assert row["unusual"] and "outside" in row["reason"]
    result["inputs"]["new_input"] = 3
    assert input_assessments(result)[-1]["unusual"]
    assert "not established" in input_assessments(result)[-1]["reason"]


@pytest.mark.parametrize("value, flag, position", [(50, False, "at listed size"), (55, True, "between 50 and 60"),
                                                    (20, True, "below catalogue"), (70, True, "above catalogue")])
def test_catalogue_position(value, flag, position):
    reference = InputReference((40, 50, 60), "Synthetic test catalogue", catalogue=True)
    unusual, text = reference.assess(value)
    assert unusual is flag and position in text


def test_html_escapes_all_payloads_and_no_external_assets():
    result = case()
    result["title"] = '<script>alert("x")</script>'
    result["note"] = '<img src=x onerror=alert(1)>'
    doc = render_report(result)
    assert '<script>' not in doc and '<img' not in doc
    assert '&lt;script&gt;' in doc and '&lt;img' in doc
    assert 'src="http' not in doc and '<link' not in doc


def test_zero_unavailable_noncomparable_and_unseparated_cause():
    result = case()
    other = result["codes"][1]
    other.update(value=None, ratio_to_chosen=None, comparable=False, available=False,
                 reason="outside scope", verdict=None)
    doc = render_report(result)
    assert "outside scope" in doc and "not established" in doc
    other.update(value=0., comparable=True, available=True, reason=None, main_cause=None,
                 cause_not_separable=True)
    assert "cause not separable" in render_report(result)


def test_wind_has_no_invented_acceptance_and_preserves_exclusions():
    result = code_sensitivity("wind_basis", {"speed_m_s": 30., "period_s": 600}, "OCIMF MEG4 (2018)")
    doc = render_report(result)
    assert "Capacity and acceptance verdict are not established." in doc
    assert "stochastic excitation" in doc
    assert "averaging_factor" in doc


def test_renderer_import_does_not_need_jinja():
    code = """import sys
sys.modules['jinja2'] = None
from digitalmodel.code_sensitivity.report import render_report
from digitalmodel.reporting import ReportRenderer
assert 'digitalmodel.reporting.engine' not in sys.modules
"""
    subprocess.run([sys.executable, "-c", code], check=True,
                   creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0))


@pytest.mark.parametrize("kwargs", [dict(values=()), dict(values=(2, 1), interval=True),
    dict(values=(float("nan"),), catalogue=True), dict(values=("a", "b"), interval=True)])
def test_invalid_reference_is_rejected(kwargs):
    with pytest.raises(ValueError):
        InputReference(source="Synthetic test evidence", **kwargs)


def test_unknown_reference_is_rejected():
    with pytest.raises(ValueError, match="unknown inputs"):
        input_assessments(case(), {"typo": InputReference((1,), "Synthetic")})


@pytest.mark.parametrize("value, text", [
    # the owner's r2 selection (24 Dec 2026): these four printed with every float digit
    (2.294427190999916, "2.294"), (1260.4665216477138, "1260"), (1.6900000000000002, "1.69"),
    (308.69565217391306, "308.7"), (0.8636642333989586, "0.8637"),
    (2064417.6987599614, "2064418"), (40.0, "40"), (0.0222, "0.0222"), (-0.0012345678, "-0.001235"),
    (0.0, "0"), (3, "3"), (None, "not established"), (True, "True"), ("bulk", "bulk"),
    (float("inf"), "inf"), (99999.6, "100000"),
])
def test_number_style_is_four_significant_figures_without_exponent(value, text):
    """Ecosystem style (fleet-ops reporting/WRITING.md section 8): at most 4 significant figures."""
    assert fmt_number(value) == text
    assert "e+" not in fmt_number(value) and "e-" not in fmt_number(value)


@pytest.mark.parametrize("value, text", [
    (0.99996, "0.99996"), (1.00004, "1.00004"), (0.99951, "0.9995"), (1.0, "1"), (0.9999999999, "0.9999999999"),
])
def test_a_ratio_is_never_rounded_onto_the_limit_of_one(value, text):
    """WRITING.md section 8: a value judged against a limit is never rounded onto the limit."""
    assert fmt_number(value) == text


ROOT = Path(__file__).resolve().parents[2]
_WORDS = {3: "three", 4: "four", 5: "five", 6: "six"}


def number_style_section():
    doc = (ROOT / "docs/domains/lifting/code-spread-report.md").read_text(encoding="utf-8")
    return " ".join(doc.split("## Number style", 1)[1].split("\n## ", 1)[0].split())


def test_number_style_doc_states_the_rule_fmt_number_applies():
    """After-merge read of #6957, point 1: the public doc must state the rule the code applies."""
    text = number_style_section()
    word = _WORDS[SIGNIFICANT_FIGURES]
    assert f"`report.fmt_number`: {word} significant figures" in text
    assert f"A whole number longer than {word} digits keeps all its integer digits" in text
    assert f"(2064417.6987 prints as {fmt_number(2064417.6987)})" in text
    assert "r4 prints 2.2944 and 1260.5" in text  # history, still true
    assert f"r5 prints {fmt_number(2.294427190999916)} and {fmt_number(1260.4665216477138)}" in text
    assert "A value that is not 1 never prints as 1" in text
    assert f"up to {_MOST_DIGITS} significant figures" in text
    assert f"1.00004 prints as {fmt_number(1.00004)}" in text


@pytest.mark.parametrize("value, text", [
    (np.float64(1.00004), "1.00004"), (np.float64(2.294427190999916), "2.294"), (np.int64(2064418), "2064418"),
    (np.int32(3), "3"), (float("nan"), "nan"), (np.nan, "nan"), (None, "not established"),
    (1 + 1e-12, "1"), (1.0000000001, "1.0000000001"),
])
def test_number_style_doc_claims_hold_for_numpy_and_missing_values(value, text):
    """The doc's rules for unusual inputs: numpy scalars, NaN, a missing value, and the 12-figure cap."""
    assert fmt_number(value) == text


def test_template_doc_quotes_the_worked_case_in_the_number_style():
    """After-merge read of #6957, note 5: the template doc quotes the r5 page's figures."""
    doc = " ".join((ROOT / "docs/domains/reporting/calculation-report-template.md").read_text(encoding="utf-8").split())
    n001, dnv = case()["codes"]
    assert f"governing utilisation of {fmt_number(n001['value'])} (PASS)" in doc
    assert f"gives {fmt_number(dnv['value'])} (FAIL)" in doc
    assert doc.count(f"2.7-3 load {fmt_number(1260.4665216477138)} kN |") == 2


def test_metre_thickness_is_not_rounded_to_millimetre_precision():
    result = code_sensitivity("pressure_containment", dict(outside_diameter_m=.508,
        wall_thickness_m=.0222, smys_mpa=450., smts_mpa=531., internal_pressure_mpa=10.), "API RP 1111")
    assert "wall_thickness_m: 0.0222 m" in render_report(result)
