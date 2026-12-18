"""F103 bracelet pitch and utilisation sources, audit items 21 and 24."""

import math

import pytest

from .test_f103_engine_inputs_audit_4276 import _inputs, _run


@pytest.mark.parametrize("limit,count,pitch,governing", [
    (None, 24, 416.667, "mass"),       # No project maximum on the audit line.
    (300, 34, 294.118, "spacing"),     # 33 bracelets would exceed 300 m.
    (250, 40, 250.000, "spacing"),     # Equality is permitted.
    (math.nextafter(250, 0), 41, 243.902, "spacing"),
    (math.nextafter(10000 / 79, 0), 80, 125.000, "spacing"),
    (500, 24, 416.667, "mass"),       # Mass already satisfies the limit.
])
def test_2010_pitch_limit(limit, count, pitch, governing):
    inputs = _inputs("2010")
    if limit is not None:
        inputs["anode"]["max_spacing_m"] = limit
    results = _run(inputs)
    req = results["anode_requirements"]
    spacing = results["anode_spacing_m"]
    assert req["anode_count_by_mass"] == 24
    assert req["anode_count_by_final_current"] == 7
    assert req["anode_count"] == spacing["anode_count"] == count
    assert spacing["spacing_m"] == pitch
    if limit is not None:
        assert req["anode_count_by_project_spacing"] == (count if governing == "spacing" else 20)
        assert spacing["project_max_spacing_m"] == spacing["effective_max_spacing_m"] == limit
        assert inputs["pipeline"]["length_m"] / count <= limit
        assert f"project maximum {limit:g} m" in results["status"]["reason"]
    assert spacing["max_spacing_m"] == pytest.approx(
        2 * results["attenuation_analysis"]["protected_length_m"], abs=0.002
    )
    assert spacing["spacing_ok"] is True
    assert results["status"]["checks"]["spacing"] is True
    assert results["status"]["result"] == "PASS"
    assert results["status"]["governing_case"] == governing


def test_exact_multiple_of_the_pitch_adds_no_bracelet():
    # 1923 / 128.2 is 15, but evaluates to 15.000000000000002.
    inputs = _inputs("2010")
    inputs["pipeline"]["length_m"] = 1923.0
    inputs["anode"]["max_spacing_m"] = 128.2
    assert _run(inputs)["anode_requirements"]["anode_count_by_project_spacing"] == 15


def test_project_pitch_cannot_relax_attenuation_check():
    inputs = _inputs("2010")
    # Force a short protected length using a project voltage-drop allowance.
    inputs["design"] = {"metallic_voltage_drop_V": 0.00001}
    inputs["anode"]["max_spacing_m"] = 300
    results = _run(inputs)
    spacing = results["anode_spacing_m"]
    assert spacing["anode_count"] == 34
    assert spacing["spacing_m"] <= 300
    assert spacing["max_spacing_m"] == pytest.approx(
        2 * results["attenuation_analysis"]["protected_length_m"], abs=0.002
    )
    assert spacing["project_max_spacing_m"] == 300
    assert spacing["effective_max_spacing_m"] == pytest.approx(spacing["max_spacing_m"], abs=0.0005)
    assert spacing["spacing_m"] > spacing["effective_max_spacing_m"]
    assert spacing["spacing_ok"] is False
    assert results["attenuation_analysis"]["protection_adequate"] is False
    assert results["status"]["checks"]["spacing"] is False
    assert results["status"]["result"] == "FAIL"
    assert "project maximum 300 m" in results["status"]["reason"]


@pytest.mark.parametrize("value", [0, -1, math.nan, math.inf, -math.inf, True, None, "invalid", math.ulp(0.0)])
def test_invalid_project_pitch(value):
    inputs = _inputs("2010")
    inputs["anode"]["max_spacing_m"] = value
    with pytest.raises(ValueError, match=r"inputs\.anode\.max_spacing_m"):
        _run(inputs)


@pytest.mark.parametrize("edition,source", [
    ("2010", "dnv-rp-b401 2011 Table 10-8"),
    ("2019", "dnv-rp-f103 2019-09 [6.4.2] (anode utilisation factor)"),
])
@pytest.mark.parametrize("override", [0.70, 0.80])
def test_selected_utilisation_source(edition, source, override):
    inputs = _inputs(edition)
    default = _run(inputs)
    req = default["anode_requirements"]
    assert req["utilization_factor"] == 0.80
    assert req["utilization_factor_source"] == source
    assert source in default["citations"]

    inputs["anode"]["utilization_factor"] = override
    project = _run(inputs)
    req = project["anode_requirements"]
    assert req["utilization_factor"] == override
    assert req["utilization_factor_source"] == "input"
    expected_mass = default["anode_requirements"]["total_anode_mass_kg"] * 0.80 / override
    assert req["total_anode_mass_kg"] == pytest.approx(expected_mass, abs=0.002)
    assert req["anode_count"] == math.ceil(expected_mass / inputs["anode"]["individual_anode_mass_kg"])
    assert set(project["citations"]) == (
        (set(default["citations"]) - {source}) | {"inputs.anode.utilization_factor"}
    )


def test_pitch_and_margin_with_project_utilisation():
    inputs = _inputs("2010")
    inputs["design"] = {"design_margin": 1.1}
    inputs["anode"].update(utilization_factor=0.70, max_spacing_m=300)
    results = _run(inputs)
    req = results["anode_requirements"]
    assert req["anode_count_by_mass"] == 31
    assert req["anode_count_by_final_current"] == 7
    assert req["anode_count"] == 34
    assert results["status"]["governing_case"] == "spacing"


# #4404 open point: the F103 report shows the margin and the sizing current.
def _demand_table(results, inputs):
    from digitalmodel.cathodic_protection.report_adapters import _f103_sections

    for section in _f103_sections(inputs, results):
        for block in getattr(section, "blocks", []):
            if getattr(block, "title", "") == "Current demand":
                return {row[0]: row[1] for row in block.rows}
    raise AssertionError("Current demand table not found")


def test_report_shows_design_margin_and_sizing_current():
    from tests.cathodic_protection.test_f103_engine_inputs_audit_4276 import _inputs, _run

    inputs = _inputs("2010")
    inputs["design"] = {"design_margin": 1.1}
    rows = _demand_table(_run(inputs), inputs)
    assert rows["Mean current demand"] == pytest.approx(6.9957, abs=1e-4)
    assert rows["Design margin"] == 1.1
    assert rows["Mean current for mass sizing (x margin)"] == pytest.approx(7.6953, abs=1e-4)


def test_report_omits_margin_rows_at_unity():
    from tests.cathodic_protection.test_f103_engine_inputs_audit_4276 import _inputs, _run

    inputs = _inputs("2010")
    rows = _demand_table(_run(inputs), inputs)
    assert "Design margin" not in rows
