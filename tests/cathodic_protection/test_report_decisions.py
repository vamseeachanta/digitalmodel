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


def test_changed_count_keeps_published_output_only():
    """Xu (2023), p. 242 gives 569 anodes and a final output of 3.63 A each."""
    cfg = case()
    cfg["inputs"]["anode"]["count"] = 400
    spec = report(cfg)
    summary = spec.sections[0].blocks[0].markdown
    assert "checked 400-anode arrangement" in summary
    assert "published 400-anode arrangement" not in summary
    table = next(b for b in blocks(spec) if isinstance(b, TableBlock)
                 and b.title.startswith("Installed arrangement:"))
    final = next(row for row in table.rows if row[0] == "Final current")
    assert final[3] == "1452.000" and final[5] == "FAIL"


@pytest.mark.parametrize("edition", ["2021-05", 2021, np.int32(2021)])
def test_equivalent_b401_edition_keeps_installed_verdict(edition):
    """Xu (2023), p. 242 gives 569 units at 3.63 A each at end of life."""
    cfg = case()
    cfg["inputs"]["design_data"]["edition"] = edition
    spec = report(cfg)
    items = blocks(spec)
    assert next(b.status for b in items if isinstance(b, StatusBlock)) == "PASS"
    table = next(b for b in items if isinstance(b, TableBlock)
                 and b.title.startswith("Installed arrangement:"))
    final = next(row for row in table.rows if row[0] == "Final current")
    assert final[3] == "2065.470" and final[5] == "PASS"
    assert "increase to 595" not in spec.sections[0].blocks[0].markdown
    cfg["inputs"]["design_data"]["edition"] = "2017"
    assert not verification.published_basis_matches(cfg["inputs"])


@pytest.mark.parametrize("group,key,equivalent,changed", [
    ("environment", "seawater_temperature_C", None, 12),
    ("anode", "radius_m", None, 0.15),
    ("anode", "radius_m", math.sqrt(323.4 / (math.pi * 2.02 * 2750)), 0.15),
    ("anode", "density_kg_m3", np.int32(2750), 2800),
    ("anode", "material", "aluminum", "zinc"),
    ("anode", "utilization_factor", 0.9, 0.8),
])
def test_published_ratings_follow_resolved_inputs(group, key, equivalent, changed):
    cfg = case()
    values = cfg["inputs"][group]
    if key == "seawater_temperature_C":
        del values[key]
    else:
        values[key] = equivalent
    items = blocks(report(cfg))
    assert next(b.status for b in items if isinstance(b, StatusBlock)) == "PASS"
    values[key] = changed
    assert not verification.published_basis_matches(cfg["inputs"])


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, math.nan, None, np.timedelta64(10, "D"),
    np.datetime64("2021"), complex(10), "bad",
])
def test_published_basis_rejects_invalid_quantities(bad):
    inputs = case()["inputs"]
    basis = inputs["structure"]["verification_evidence"]["output_basis"]
    for group, key in (
        (inputs["design_data"], "edition"), (basis, "edition"),
        (inputs["environment"], "seawater_temperature_C"),
        (basis["environment"], "seawater_resistivity_ohm_m"),
        (inputs["anode"], "length_m"), (basis["anode"], "individual_anode_mass_kg"),
    ):
        original = group[key]
        group[key] = bad
        with pytest.raises((TypeError, ValueError)):
            verification.published_basis_matches(inputs)
        group[key] = original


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


ASSUMED = "assumed (repository edition record, not checked against the standard)"


def test_f103_table_locators_follow_records():
    spec = report(case("pipeline"))
    subtitle = next(s.subtitle for s in spec.sections if s.key == "current-demand")
    assert "Table 6-2 density, Table A-1 breakdown, Table A-2 field joints" in subtitle
    assert ASSUMED in subtitle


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


def test_retrofit_only_names_the_level_failing_the_declared_criterion():
    """Xu p. 244 gives about -0.700 and -0.650 V on day 518."""
    cfg = case()
    cfg["inputs"]["structure"]["report_geometry"]["criterion_V"] = -0.675
    items = blocks(report(cfg))
    retrofit = next(b.markdown for b in items if getattr(b, "markdown", "").startswith("### Retrofit"))
    assert "-84.1 m (day 518)" in retrofit
    assert "-0.675 V" in retrofit
    assert "-70.5 m" not in retrofit and "both" not in retrofit


def test_retrofit_uses_each_latest_day_and_includes_equality():
    cfg = case()
    survey = cfg["inputs"]["structure"]["report_geometry"]
    survey["monitoring"].extend([
        dict(survey["monitoring"][-2], elapsed_days=np.int32(550), potential_V=-0.8),
        dict(survey["monitoring"][-1], elapsed_days=np.int32(560), potential_V=-0.7),
    ])
    items = blocks(report(cfg))
    retrofit = next(b.markdown for b in items if getattr(b, "markdown", "").startswith("### Retrofit"))
    assert "-70.5 m (day 550)" in retrofit and "-84.1 m (day 560)" in retrofit
    assert "day 518" not in retrofit
    assert "at or more positive than -0.800 V" in retrofit


@pytest.mark.parametrize("field", [
    "initial_output", "final_output", "driving_voltage_V", "individual_mass_kg",
    "electrochemical_capacity_Ah_kg", "utilization_factor",
])
def test_retrofit_refuses_coerced_ratings_and_sizing_inputs(field):
    cfg = run_cathodic_protection(case())
    inputs, results = cfg["inputs"], cfg["results"]
    if field in ("initial_output", "final_output"):
        targets = inputs["structure"]["verification_evidence"]["targets"]
        record = next(t for t in targets if t["quantity"] == field)
        field = "printed"
    elif field == "driving_voltage_V":
        record = results["current_output_verification"]
    else:
        record = results["anode_requirements"]
    for bad in (str(record[field]), True, np.bool_(True), np.ma.masked, math.nan, None,
                np.timedelta64(1, "D"), np.datetime64("2021"), 1j, "bad"):
        record[field] = bad
        with pytest.raises((TypeError, ValueError)):
            verification.measured_options(inputs, results)


@pytest.mark.parametrize("demands,hours,rating", [
    ([1, True, 1], 24, 2),
    (np.ma.array([1, 1, 1], mask=[False, True, False]), 24, 2),
    ([1, 1], 24, 2),
    ([1, 1, 1], np.bool_(True), 2),
    ([1, 1, 1], 24, "2"),
])
def test_option_sizing_requires_three_real_phases_hours_and_ratings(demands, hours, rating):
    results = run_cathodic_protection(case())["results"]
    results.update(published_initial_output=rating, published_final_output=2,
                   model_initial_output=2, model_final_output=2)
    with pytest.raises((TypeError, ValueError)):
        verification._quantity_rows(demands, hours, results, retrofit=True)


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


def _design_sources(spec):
    table = next(b for b in blocks(spec) if getattr(b, "title", "") == "Design data")
    return {r[0]: r[-1] for r in table.rows}


@pytest.mark.parametrize("resistivity", [0.44, np.float32(0.22), 0.2200001])
def test_input_provenance_independent_of_basis(resistivity):
    """A change of output basis never changes the source of an unchanged input."""
    original = report(case())
    cfg = case()
    cfg["inputs"]["environment"]["seawater_resistivity_ohm_m"] = resistivity
    modified = report(cfg)
    for spec in (original, modified):
        assert "illustrative input" not in render_html(spec)
        monitoring = next(b.markdown for b in blocks(spec)
                          if getattr(b, "markdown", "").startswith("### Monitoring"))
        assert cfg["inputs"]["structure"]["report_geometry"]["criterion_source"] in monitoring
    published = _design_sources(original)
    changed = _design_sources(modified)
    assert published["Anode net mass"] == changed["Anode net mass"] == "[1], p. 242, Section 2"
    assert published["Anode length"] == changed["Anode length"] == "[1], p. 242, Section 2"
    assert published["Seawater resistivity"] == "[1], p. 242, Section 2"
    assert changed["Seawater resistivity"] == "declared input; differs from [1], p. 242, Section 2"
    assert changed["Anode equivalent radius (fresh)"] == "calculated from declared inputs"
    assert {k: v for k, v in changed.items() if k != "Seawater resistivity"} == {
        k: v for k, v in published.items() if k != "Seawater resistivity"}


@pytest.mark.parametrize("resistivity", [0.22, 0.44])
def test_monitoring_and_diagram_share_the_declared_criterion(resistivity):
    cfg = case()
    cfg["inputs"]["environment"]["seawater_resistivity_ohm_m"] = resistivity
    geometry = cfg["inputs"]["structure"]["report_geometry"]
    geometry.update(criterion_V=-0.85, criterion_source="project survey specification")
    spec = report(cfg)
    monitoring = next(b.markdown for b in blocks(spec)
                      if getattr(b, "markdown", "").startswith("### Monitoring"))
    caption = next(f.caption for f in spec.figure_blocks() if "depth_true" in (f.svg or ""))
    for text in (monitoring, caption):
        assert "-0.850 V" in text and "-0.800 V" not in text
        assert text.count(geometry["criterion_source"]) == 1
        assert "based on previous project experience" not in text


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, None, math.nan, math.inf, complex(-0.8),
    np.datetime64("2026-01-01"), np.timedelta64(-1, "D"), "-0.8", "bad", 0,
])
@pytest.mark.parametrize("options", [advice.arrangement_options, verification.measured_options])
def test_options_refuse_invalid_criterion(options, bad):
    cfg = run_cathodic_protection(case())
    cfg["inputs"]["structure"]["report_geometry"]["criterion_V"] = bad
    with pytest.raises((TypeError, ValueError)):
        options(cfg["inputs"], cfg["results"])


def test_missing_survey_column_and_numpy_days():
    cfg = case()
    geometry = cfg["inputs"]["structure"]["report_geometry"]
    for row in geometry["monitoring"]:
        row["elapsed_days"] = np.int32(row["elapsed_days"])
    assert "do not meet" in monitoring_conclusion(cfg["inputs"])
    for row in geometry["monitoring"]:
        del row["potential_V"]
    assert "not evaluated" in monitoring_conclusion(cfg["inputs"])


def test_report_refuses_a_missing_mean_density_column():
    cfg = run_cathodic_protection(case())
    for zone in cfg["results"]["current_densities_A_m2"].values():
        del zone["i_mean_A_m2"]
    with pytest.raises((TypeError, ValueError), match="i_mean_A_m2"):
        anode_design_report(cfg)


def test_measured_options_refuse_non_numeric_density():
    cfg = run_cathodic_protection(case())
    basis = cfg["inputs"]["structure"]["verification_evidence"]["higher_density_basis"]
    basis["zones"][basis["affected_zone"]]["initial"] = np.bool_(True)
    with pytest.raises((TypeError, ValueError), match="density"):
        verification.measured_options(cfg["inputs"], cfg["results"])


@pytest.mark.parametrize("field,bad", [
    ("count", True), ("count", np.timedelta64(1, "D")), ("count", 1.5),
    ("count", None), ("individual_anode_mass_kg", "323.4"), ("length_m", np.bool_(True)),
    ("utilization_factor", np.bool_(True)), ("density_kg_m3", np.complex128(2750)),
])
def test_anode_inputs_refuse_coercion(field, bad):
    cfg = case()
    cfg["inputs"]["anode"][field] = bad
    with pytest.raises((TypeError, ValueError)):
        run_cathodic_protection(cfg)


@pytest.mark.parametrize("field", ["seawater_temperature_C", "seawater_resistivity_ohm_m"])
def test_environment_accepts_real_scalars_only(field):
    cfg = case()
    cfg["inputs"]["environment"][field] = np.int32(1)
    assert run_cathodic_protection(cfg)["results"]["status"]
    cfg["inputs"]["environment"][field] = np.bool_(True)
    with pytest.raises((TypeError, ValueError)):
        run_cathodic_protection(cfg)


@pytest.mark.parametrize("field", ["area_m2", "depth_m", "mean"])
def test_published_zone_rejects_boolean_quantities(field):
    cfg = case()
    zone = cfg["inputs"]["structure"]["zones"][0]
    target = zone["effective_current_density_A_m2"] if field == "mean" else zone
    target[field] = np.bool_(True)
    with pytest.raises((TypeError, ValueError)):
        run_cathodic_protection(cfg)


def test_numpy_connected_count_preserves_well_load():
    cfg = case()
    allowance = cfg["inputs"]["structure"]["connected_current_allowances"][0]
    allowance["count"] = np.int32(9)
    assert run_cathodic_protection(cfg)["results"]["connected_current_allowance_A"] == 9 * 2


@pytest.mark.parametrize("name,group,field", [
    ("jacket", "current_output_verification", "count_by_initial_current"),
    ("pipeline", "anode_requirements", "anode_count_by_final_current"),
])
def test_report_counts_are_nonnegative_integers(name, group, field):
    cfg = run_cathodic_protection(case(name))
    for bad in (np.bool_(True), np.timedelta64(1, "D"), np.ma.masked, 1.5, -1, "1", math.nan):
        cfg["results"][group][field] = bad
        with pytest.raises((TypeError, ValueError)):
            anode_design_report(cfg)


def test_changed_mass_is_declared_input():
    """Only the changed paper value loses its locator."""
    cfg = case()
    cfg["inputs"]["anode"]["individual_anode_mass_kg"] = 330.0
    sources = _design_sources(report(cfg))
    assert sources["Anode net mass"] == "declared input; differs from [1], p. 242, Section 2"
    assert sources["Anode length"] == "[1], p. 242, Section 2"
    assert sources["Design life"] == "based on previous project experience"


@pytest.mark.parametrize("edition,demand,chapter", [
    ("2021", "DNV-RP-B401: I = A", "4"),
    ("2017", "DNV-RP-B401 Sec. 7.4: I = A", "7"),
    ("2010", "DNV-RP-B401 Sec. 7.4: I = A", "7"),
])
def test_b401_clause_locators_follow_records(edition, demand, chapter):
    """Mark the 2021 locators as assumptions wherever the report prints them."""
    cfg = case("jacket")
    cfg["inputs"].setdefault("design_data", {})["edition"] = edition
    routed = run_cathodic_protection(cfg)
    spec = anode_design_report(routed)
    subtitles = {s.key: s.subtitle for s in spec.sections}
    assert subtitles["current-demand"].startswith(demand)
    mass = next(b for b in blocks(spec) if getattr(b, "title", "") == "Anode mass and count")
    for text, clause in (
        (mass.rows[0][0], f"{chapter}.7"),
        (subtitles["anode-requirements"], f"{chapter}.7-{chapter}.8"),
        (subtitles["adequacy"], f"{chapter}.8"),
        (routed["results"]["status"]["reason"], f"{chapter}.8"),
    ):
        assert f"Sec. {clause}" in text
        assert (ASSUMED in text) == (edition == "2021")
    assert "Sec. 4.4" not in render_html(spec)


@pytest.mark.parametrize("bad", [float("nan"), None, True, np.bool_(True), np.timedelta64(1, "s"),
                                 complex(0.22, 0), "0.22", -0.22, math.inf])
def test_input_provenance_refuses_bad_resistivity(bad):
    """The report refuses a malformed stated resistivity rather than labelling it."""
    from digitalmodel.cathodic_protection.report_adapters import _design_input_provenance
    result = run_cathodic_protection(case())
    result["inputs"]["environment"]["seawater_resistivity_ohm_m"] = bad
    with pytest.raises((TypeError, ValueError)):
        _design_input_provenance(result["inputs"], result["results"])


def test_input_provenance_numpy_integer_length():
    """A NumPy integer length is a real input; 2 m differs from the paper's 2.02 m."""
    from digitalmodel.cathodic_protection.report_adapters import _design_input_provenance
    result = run_cathodic_protection(case())
    result["inputs"]["anode"]["length_m"] = np.int32(2)
    sources = _design_input_provenance(result["inputs"], result["results"])
    assert sources["Anode length"] == "declared input; differs from [1], p. 242, Section 2"
    assert sources["Anode net mass"] == "[1], p. 242, Section 2"


@pytest.mark.parametrize("dimensions", [
    {"thickness_m": 0.270},
    {"final_radius_m": math.sqrt(32.34 / (math.pi * 1.818 * 2750))},
])
def test_published_stand_off_equivalent_dimensions(dimensions):
    # Xu (2023), p. 242. The 569 installed units supply 3.63 A each at end of life.
    cfg = case()
    anode = cfg["inputs"]["anode"]
    anode.update(dimensions)
    spec = report(cfg)
    assert next(b.status for b in blocks(spec) if isinstance(b, StatusBlock)) == "PASS"
    assert "2065.470" in render_html(spec)
    assert "increase to 595" not in spec.sections[0].blocks[0].markdown
    anode["final_radius_m"] = 0.046
    assert not verification.published_basis_matches(cfg["inputs"])
