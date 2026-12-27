"""Decision boundaries for routed CP reports and published checkpoints."""

import json
import math
import re
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.cathodic_protection import reference_data, sensitivity
from digitalmodel.cathodic_protection import report_recommendations as advice
from digitalmodel.cathodic_protection import report_verification as verification
from digitalmodel.cathodic_protection.cp_reporting import generate_assessment_report
from digitalmodel.cathodic_protection.cp_survey import CISSurveyPoint, analyze_cis_survey
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.report_adapters import anode_design_report, build_assessment_spec
from digitalmodel.cathodic_protection.report_elevation import monitoring_conclusion
from digitalmodel.cathodic_protection.report_reference import reference_arrangements, reference_zone_rows
from digitalmodel.reporting import render_html
from digitalmodel.reporting.spec import StatusBlock, TableBlock

FIXTURES = Path(__file__).parents[1] / "fixtures"
INPUTS = FIXTURES / "cathodic_protection/workflow_inputs"


def case(name="published_jacket_84m"):
    return yaml.safe_load((INPUTS / f"{name}.yml").read_text(encoding="utf-8"))


def report(cfg):
    return anode_design_report(run_cathodic_protection(cfg))


def blocks(spec):
    return [b for s in spec.sections for b in s.blocks]


@pytest.fixture
def routed():
    return json.loads((FIXTURES / "reporting/cp_anode_design_result.json").read_text())


@pytest.fixture
def reference(tmp_path):
    config = tmp_path / "reference.yml"
    config.write_bytes((INPUTS / "published_jacket_reference.yml").read_bytes())
    base = tmp_path / "published_jacket_84m.yml"
    base.write_bytes((INPUTS / base.name).read_bytes())
    return config, base


@pytest.mark.parametrize("field,bad", [("criterion_V", False), ("potential_V", True),
                                       ("potential_V", -math.inf)])
def test_monitoring_quantity(field, bad):
    geometry = case()["inputs"]["structure"]["report_geometry"]
    (geometry if field == "criterion_V" else geometry["monitoring"][-1])[field] = bad
    with pytest.raises(ValueError):
        reference_data._potentials(geometry, {"elapsed_days": 518, "deepest": 2})


def test_demand_units(reference):
    config, base = reference
    base.write_text(base.read_text().replace("unit: A", "unit: mA", 1))
    with pytest.raises(ValueError, match="unit"):
        reference_data.build_reference(config)


@pytest.mark.parametrize("printed", ["2688.0", "2688.30"])
def test_printed_digit(reference, printed):
    config, base = reference
    base.write_text(base.read_text().replace("printed: 2688.3", f"printed: {printed}"))
    row = reference_data.build_reference(config)["outputs"][0]
    assert row["value"] == pytest.approx(2688.285)
    assert row["check_status"] == "FAIL"


@pytest.mark.parametrize("index", [0, 1])
def test_reference_overwrite(reference, index):
    output = reference[index]
    original = output.read_bytes()
    with pytest.raises(ValueError):
        reference_data.main([str(reference[0]), "--output", str(output)])
    assert output.read_bytes() == original


def test_changed_resistivity():
    cfg = case()
    cfg["inputs"]["environment"]["seawater_resistivity_ohm_m"] = 0.44
    routed = run_cathodic_protection(cfg)
    ver = routed["results"]["current_output_verification"]
    assert ver["total_anode_current_output_final_A"] == pytest.approx(905.847, abs=0.001)
    assert next(b for b in blocks(anode_design_report(routed)) if isinstance(b, StatusBlock)).status == "FAIL"


def test_empty_assessment():
    spec = build_assessment_spec(generate_assessment_report("P1", "pipeline", []))
    assert "NOT ASSESSED" in spec.model_dump_json()
    assert not any(isinstance(b, StatusBlock) and b.status == "PASS" for b in blocks(spec))


def test_survey_reference():
    points = [CISSurveyPoint(distance_m=x, on_potential_V=-0.8) for x in (0, 10)]
    electrode = "Ag/AgCl/seawater"
    result = analyze_cis_survey(points, reference_electrode=electrode)
    spec = build_assessment_spec(generate_assessment_report("P1", "pipeline", []),
                                 cis_points=points, cis_result=result)
    figure = next(iter(spec.figure_blocks()))
    assert electrode in figure.caption
    assert electrode in str(figure.plotly["layout"]["yaxis"])


def test_fractional_mass():
    cfg = case("jacket_report_example")
    cfg["inputs"]["structure"]["zones"][0]["area_m2"] = 56.5
    anode = cfg["inputs"]["anode"]
    del anode["radius_m"]
    anode.update(count=10, individual_anode_mass_kg=12.4, length_m=0.6)
    items = blocks(report(cfg))
    status = next(b for b in items if isinstance(b, StatusBlock))
    assert status.status == "PASS"
    assert "10 x 12.4 kg" in status.detail
    rows = [r for b in items if isinstance(b, TableBlock) for r in b.rows]
    assert float(next(r[1] for r in rows if r[0] == "Anode net mass")) == 12.4
    assert float(next(r[1] for r in rows if str(r[0]).startswith("Total net anode"))) == 123.735


def test_zinc_alternative():
    cfg = case("jacket_report_example")
    anode = cfg["inputs"]["anode"]
    del anode["radius_m"]
    anode.update(material="zinc", density_kg_m3=7140)
    items = blocks(report(cfg))
    rows = next(b.rows for b in items if isinstance(b, TableBlock) and "dimensioned" in b.title)
    assert rows[1][2] == 1.361
    assert float(rows[3][2]) == pytest.approx(math.sqrt(200 / (math.pi * 1.361 * 7140)), abs=5e-7)
    assert sum("7140 kg/m³" in getattr(b, "markdown", "") for b in items) == 2


@pytest.mark.parametrize("flag", ["spacing_ok", "spacing"])
def test_spacing_flag(flag):
    cfg = case("pipeline")
    cfg["inputs"]["design_data"]["design_life"] = 5
    cfg["inputs"]["design"] = {"metallic_voltage_drop_V": 0.004}
    cfg["inputs"]["anode"].update(individual_anode_mass_kg=100, length_m=1)
    cfg = run_cathodic_protection(cfg)
    spacing = cfg["results"]["anode_spacing_m"]
    assert spacing["spacing_m"] == 750
    assert spacing["max_spacing_m"] == pytest.approx(678.811, abs=0.001)
    (spacing if flag == "spacing_ok" else cfg["results"]["status"]["checks"])[flag] = "False"
    with pytest.raises(ValueError, match="spacing"):
        anode_design_report(cfg)


def test_default_temperature():
    cfg = case("jacket_report_example")
    del cfg["inputs"]["environment"]["seawater_temperature_C"]
    assert "seawater temperature 10 °C" in report(cfg).model_dump_json()


@pytest.mark.parametrize("name,expected", [("jacket", "4.7-4.8"), ("pipeline", "Table 6-2 density, Table A-1")])
def test_source_edition(name, expected):
    assert expected in report(case(name)).model_dump_json()


def test_flush_retrofit():
    cfg = case("jacket_report_example")
    anode = cfg["inputs"]["anode"]
    del anode["radius_m"]
    anode.update(type="flush_mounted", width_m=0.5, thickness_m=0.15, count=60)
    cfg = run_cathodic_protection(cfg)
    items = advice.arrangement_options(cfg["inputs"], cfg["results"])
    text = next(b.markdown for b in items if "### Retrofit" in getattr(b, "markdown", ""))
    assert "52 units" in text and "flush" in text and "stand-off" not in text


@pytest.mark.parametrize("reverse", [False, True])
def test_tied_survey(reverse):
    inputs = case()["inputs"]
    raw = inputs["structure"]["report_geometry"]
    readings = [dict(raw["monitoring"][0], potential_V=v) for v in (-0.910, -0.700)]
    raw["monitoring"] = readings[::-1] if reverse else readings
    assert "do not meet" in monitoring_conclusion(inputs)
    assert verification.measured_failure(inputs)
    assert "-14 m" in verification.measured_statement(inputs)


def test_inconsistent_count(routed):
    result = routed["results"]
    result["current_output_verification"].update(count_by_final_current=100, recommended_anode_count=100)
    text = advice.recommendation_block(result, "overall_status").markdown
    assert "recommended count of 100" not in text
    assert "NOT_EVALUATED" in text


def test_verdict_type(routed):
    routed["results"]["current_output_verification"]["final_meets_demand"] = "False"
    with pytest.raises(ValueError):
        advice.arrangement_options(routed["inputs"], routed["results"])


def test_missing_status(routed):
    del routed["results"]["status"]
    assert "NOT_EVALUATED" in advice.conclusions_block(routed["results"]).markdown


def test_boolean_mass(routed):
    routed["results"]["anode_requirements"]["individual_mass_kg"] = True
    text = advice.recommendation_block(routed["results"], "mass").markdown
    assert "additional net mass: 81" not in text


def test_zero_installed(routed):
    routed["results"]["current_output_verification"].update(
        anode_count=0, total_anode_current_output_initial_A=0, total_anode_current_output_final_A=0)
    items = advice.arrangement_options(routed["inputs"], routed["results"])
    assert "adds 136 units" in str(items)
    assert "geometry alternative" not in str(items)


def test_solid_mass_limit():
    cfg = case("reference_jacket_60m_members")
    cfg["inputs"]["anode"].update(count=370, individual_anode_mass_kg=25)
    with pytest.raises(ValueError, match="mass"):
        reference_arrangements(cfg)
    with pytest.raises(ValueError, match="mass"):
        report(cfg)


def test_output_units():
    cfg = case()
    targets = cfg["inputs"]["structure"]["verification_evidence"]["targets"]
    next(t for t in targets if t["quantity"] == "final_output").update(printed=3000, unit="mA")
    with pytest.raises(ValueError, match="unit"):
        report(cfg)


def test_retrofit_zone():
    cfg = case()
    raw = cfg["inputs"]["structure"]["report_geometry"]
    raw["monitoring"] = [dict(raw["monitoring"][0], elapsed_days=730, potential_V=-0.700)]
    text = report(cfg).model_dump_json()
    assert "63 additional" not in text and "Retrofit sizing is not evaluated" in text
    assert "lower-zone addition" not in text


def test_installed_mass():
    cfg = case()
    cfg["inputs"]["anode"].update(count=550, individual_anode_mass_kg=321.299)
    cfg = run_cathodic_protection(cfg)
    assert cfg["results"]["anode_requirements"]["individual_mass_kg"] == 321.299
    table = verification.aggregate_table(cfg["inputs"], cfg["results"])
    assert table.rows[-1][5] == "FAIL"
    assert float(table.rows[-1][3]) == pytest.approx(176714.45, abs=0.001)


def test_missing_density():
    spec, base = sensitivity.load_sweep(INPUTS / "published_jacket_sweep.yml")
    del base["inputs"]["structure"]["zones"][2]["effective_current_density_A_m2"]
    with pytest.raises(ValueError, match="density"):
        sensitivity.prepare_base(base, spec, "published")


@pytest.mark.parametrize("key,bad", [("embedment_m", -65), ("diameter_m", math.inf)])
def test_pile_dimensions(key, bad):
    cfg = case("reference_jacket_60m_members")
    piles = cfg["initial_pile_estimate"]
    piles[key] = bad
    with pytest.raises(ValueError, match=key):
        reference_zone_rows(cfg["structural_model"], piles)


@pytest.mark.parametrize("missing", ["null", "absent"])
def test_reference_radius_from_mass(missing):
    """A missing radius uses the engine's mass-derived 0.05 m cylinder."""
    cfg = case("reference_jacket_60m_members")
    anode = cfg["inputs"]["anode"]
    if missing == "null":
        anode["radius_m"] = None
    else:
        del anode["radius_m"]
    result = run_cathodic_protection(cfg)
    assert result["results"]["current_output_verification"]["radius_source"] == "mass"
    # sqrt(21.598449 / (pi x 1 m x 2,750 kg/m3)) = 0.05 m
    assert result["results"]["current_output_verification"]["equivalent_radius_initial_m"] == 0.05
    spec = anode_design_report(result)
    rows = next(b for b in blocks(spec) if getattr(b, "title", "") == "Design input sources").rows
    assert next(r for r in rows if r[0] == "Anode radius")[1:] == [
        0.05, "m", "calculated from net mass, length and density"]
    assert reference_arrangements(cfg)["stated"]["status"]["result"] in {"PASS", "FAIL"}


def test_reference_fallback_radius():
    """The fallback path resolves a missing radius the same way."""
    cfg = run_cathodic_protection(case("reference_jacket_60m_members"))
    cfg["inputs"]["anode"]["radius_m"] = None
    cfg["inputs"]["anode"]["count"] = "malformed"  # forces the stated-result fallback
    assert anode_design_report(cfg).sections


@pytest.mark.parametrize("radius", [float("nan"), True, np.bool_(True), np.timedelta64(1, "s"),
                                    complex(0.05, 0), "0.05", -0.05, 0.0, math.inf])
def test_reference_radius_domain(radius):
    cfg = case("reference_jacket_60m_members")
    cfg["inputs"]["anode"]["radius_m"] = radius
    with pytest.raises((TypeError, ValueError)):
        reference_arrangements(cfg)


def test_reference_radius_numpy_integer():
    """A NumPy integer radius is a valid real; 1 m holds far more than 21.6 kg."""
    cfg = case("reference_jacket_60m_members")
    cfg["inputs"]["anode"]["radius_m"] = np.int32(1)
    from digitalmodel.cathodic_protection.report_reference import _check_reference_mass
    _check_reference_mass(cfg)
    cfg["inputs"]["anode"]["individual_anode_mass_kg"] = np.int32(9000)  # pi x 1 x 1 x 2,750 = 8,639.4 kg
    with pytest.raises(ValueError, match="mass"):
        _check_reference_mass(cfg)


@pytest.mark.parametrize("resistivity", [0.22, 0.44, np.float32(0.44)])
def test_reference_numbering_independent_of_basis(resistivity):
    """B401 keeps the References number of the cited paper case, whichever output governs."""
    cfg = case()
    cfg["inputs"]["environment"]["seawater_resistivity_ohm_m"] = resistivity
    spec = anode_design_report(run_cathodic_protection(cfg))
    refs = next(s for s in spec.sections if s.key == "references")
    listed = {re.match(r"\[(\d+)\] (\S+)", b.markdown).groups()
              for b in refs.blocks if getattr(b, "markdown", None)}
    assert ("1", "Dezhu") in listed and ("2", "DNV-RP-B401") in listed
    text = render_html(spec)
    assert "[2] DNV-RP-B401" in text
    assert not re.search(r"\[1\] DNV-RP-B401", text)
