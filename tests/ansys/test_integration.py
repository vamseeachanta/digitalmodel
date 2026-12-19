"""Pressure vessel workflow with synthetic MAPDL listings keyed by applied loads."""

import csv
import io
import json
import math
from dataclasses import dataclass
from pathlib import Path

import pytest

from digitalmodel.ansys.apdl_deck import Deck, parse_deck
from digitalmodel.ansys.batch_runner import BatchLoadConfig, BatchRunner, RunStatus
from digitalmodel.ansys.pressure_vessel import (
    ASMEThicknessCalc,
    DesignConditions,
    NozzleConfig,
    PressureVesselGenerator,
    VesselGeometry,
)
from digitalmodel.ansys.results_extractor import ResultsExtractor

pytestmark = pytest.mark.integration


@dataclass
class SizedVessel:
    geometry: VesselGeometry
    conditions: DesignConditions
    shell: dict[str, float]
    mawp: float
    reinforcement: dict[str, float | bool]


@pytest.fixture
def vessel() -> SizedVessel:
    conditions = DesignConditions(
        design_pressure_mpa=5.0,
        operating_pressure_mpa=4.0,
        operating_temperature_c=125.0,
        ambient_temperature_c=25.0,
        allowable_stress_mpa=128.0,
        yield_strength_mpa=270.0,
    )
    nozzle = NozzleConfig(
        outer_diameter_mm=120.0, wall_thickness_mm=10.0, reinforcement_pad_mm=15.0
    )
    geom = VesselGeometry(
        inner_diameter_mm=1020.0, corrosion_allowance_mm=2.0, nozzle_locations=[nozzle]
    )
    calc = ASMEThicknessCalc()
    radius = geom.inner_diameter_mm / 2
    common = dict(
        allowable_stress_mpa=conditions.allowable_stress_mpa,
        joint_efficiency=conditions.joint_efficiency,
        corrosion_allowance_mm=geom.corrosion_allowance_mm,
    )
    shell = calc.ug27_cylindrical_shell(
        conditions.design_pressure_mpa, radius, **common
    )
    geom.wall_thickness_mm = math.ceil(shell["t_with_ca_mm"])
    mawp = calc.calculate_mawp(geom.wall_thickness_mm, radius, **common)
    reinforcement = calc.check_nozzle_reinforcement(
        shell_inner_radius_mm=radius,
        shell_thickness_mm=geom.wall_thickness_mm,
        nozzle_outer_diameter_mm=nozzle.outer_diameter_mm,
        nozzle_thickness_mm=nozzle.wall_thickness_mm,
        reinforcement_pad_thickness_mm=nozzle.reinforcement_pad_mm,
        design_pressure_mpa=conditions.design_pressure_mpa,
        **common,
    )
    return SizedVessel(geom, conditions, shell, mawp, reinforcement)


@pytest.fixture
def batch(vessel) -> BatchLoadConfig:
    conditions = vessel.conditions
    macro = PressureVesselGenerator().generate_pv_apdl(vessel.geometry, conditions)
    # The generator emits literals. Parameterize the load commands and their
    # labels without replacing identical numbers elsewhere in the wall model.
    pressure = conditions.design_pressure_mpa
    temperature = conditions.operating_temperature_c
    ambient = conditions.ambient_temperature_c
    allowable = conditions.allowable_stress_mpa
    template = (
        macro.replace(f"P={pressure}MPa", "P={pressure_mpa}MPa")
        .replace(f"= {pressure} MPa", "= {pressure_mpa} MPa")
        .replace(f"SFL,ALL,PRES,{pressure}", "SFL,ALL,PRES,{pressure_mpa}")
        .replace(f"BFUNIF,TEMP,{temperature}", "BFUNIF,TEMP,{temperature_c}")
        .replace(
            f"delta-T = {temperature - ambient} C above ambient",
            "T = {temperature_c} C",
        )
        .replace(f"allow = {allowable}", "allow = {allowable_mpa}")
    )
    hydrotest = ASMEThicknessCalc().calculate_hydrotest_pressure(pressure)
    cases = BatchRunner.parse_load_cases_yaml(f"""
    load_cases:
      - name: Operating
        loads:
          pressure_mpa: {conditions.operating_pressure_mpa}
          temperature_c: {temperature}
          allowable_mpa: {allowable}
      - name: Hydrotest
        loads:
          pressure_mpa: {hydrotest}
          temperature_c: {ambient}
          allowable_mpa: {conditions.yield_strength_mpa / 1.5}
      - name: Shutdown
        loads:
          pressure_mpa: 0.0
          temperature_c: {ambient}
          allowable_mpa: {allowable}
    """)
    return BatchLoadConfig(project_name="vessel", base_model=template, load_cases=cases)


@pytest.fixture
def scripts(batch) -> list[tuple[str, str]]:
    return BatchRunner().generate_batch_scripts_from_load_cases(batch)


@pytest.fixture
def decks(scripts) -> dict[str, Deck]:
    return {Path(path).parent.name: parse_deck(text) for path, text in scripts}


def _args(deck: Deck, command: str) -> list[str]:
    (args,) = [cmd.args for cmd in deck.commands if cmd.name == command]
    return args


def _mock_solve(deck: Deck) -> str:
    """Select a synthetic listing by the actual pressure and temperature in the deck."""
    pressure = float(_args(deck, "SFL")[-1])
    temperature = float(_args(deck, "BFUNIF")[-1])
    stress, displacement = {
        (4.0, 125.0): (94.5, 0.85),
        (6.5, 25.0): (153.6, 0.38),
        (0.0, 25.0): (0.0, 0.0),
    }[pressure, temperature]
    return f"""
    NUMBER OF NODES = 85
    NUMBER OF ELEMENTS = 64
    SUBSTEP= 1 CUM. ITER.= 3
    SOLUTION IS CONVERGED
    MAXIMUM SEQV = {stress:.4E} AT NODE= 11
    MAXIMUM USUM = {displacement:.4E} AT NODE= 72
    """


@pytest.fixture
def outputs(decks) -> dict[str, str]:
    return {name: _mock_solve(deck) for name, deck in decks.items()}


def test_sized_wall_used_for_mawp_nozzle_check_and_batch_geometry(vessel, decks):
    assert vessel.shell["t_required_mm"] == pytest.approx(20.4)
    assert vessel.shell["t_with_ca_mm"] == pytest.approx(22.4)
    assert vessel.geometry.wall_thickness_mm == 23
    assert vessel.mawp == pytest.approx(5.1435132)
    assert vessel.mawp > vessel.conditions.design_pressure_mpa
    reinforcement = vessel.reinforcement
    assert reinforcement["area_required_mm2"] == pytest.approx(2040)
    assert reinforcement["area_available_mm2"] == pytest.approx(2076)
    assert reinforcement["is_adequate"] is True
    # The screening model represents the wall only. The nozzle check is analytical.
    for deck in decks.values():
        assert list(map(float, _args(deck, "RECTNG"))) == [510, 533, 0, 92]


def test_each_case_retains_a_complete_screening_deck(scripts, decks):
    assert [path for path, _ in scripts] == [
        "batch_output/Operating/vessel.inp",
        "batch_output/Hydrotest/vessel.inp",
        "batch_output/Shutdown/vessel.inp",
    ]
    assert all("{" not in text for _, text in scripts)
    for deck in decks.values():
        assert deck.processors == ["/PREP7", "/SOLU", "/POST1"]
        assert deck.element_types == {"1": "PLANE182"}
        assert _args(deck, "AMESH") == ["ALL"]
        assert deck.solves == 1
        assert ("*CFOPEN", "pv_result.csv") in deck.writes


def test_applied_loads_and_allowables_match_each_case(decks):
    expected = {
        "Operating": (4.0, 125.0, 128.0),
        "Hydrotest": (6.5, 25.0, 180.0),
        "Shutdown": (0.0, 25.0, 128.0),
    }
    for name, (pressure, temperature, allowable) in expected.items():
        deck = decks[name]
        assert _args(deck, "SFL") == ["ALL", "PRES", str(pressure)]
        assert _args(deck, "BFUNIF") == ["TEMP", str(temperature)]
        assert float(deck.parameters["ALLOW"]) == allowable


def test_batch_collector_agrees_with_extracted_summaries(batch, outputs):
    results = BatchRunner().collect_results_from_outputs(batch, outputs)
    assert results.completed_runs == results.total_runs == 3
    for entry in results.entries:
        summary = ResultsExtractor().extract_summary(outputs[entry.load_case_name])
        assert entry.converged is summary.converged is True
        assert entry.max_stress_mpa == summary.max_von_mises_mpa
        assert entry.max_displacement_mm == summary.max_displacement_mm
        assert (summary.total_nodes, summary.total_elements) == (85, 64)


def test_different_cases_govern_stress_and_displacement(outputs):
    rows = ResultsExtractor().compare_load_cases(list(outputs.items()))
    stress = max(rows, key=lambda row: row.max_stress_mpa)
    displacement = max(rows, key=lambda row: row.max_displacement_mm)
    assert (stress.load_case_name, stress.max_stress_mpa) == ("Hydrotest", 153.6)
    assert displacement.load_case_name == "Operating"
    assert displacement.max_displacement_mm == 0.85


def test_summary_exports_preserve_peak_values_and_nodes(outputs):
    extractor = ResultsExtractor()
    summary = extractor.extract_summary(outputs["Operating"])
    data = json.loads(extractor.export_results(summary, format="json"))
    (row,) = csv.DictReader(
        io.StringIO(extractor.export_results(summary, format="csv"))
    )
    assert data["max_von_mises_mpa"] == float(row["max_von_mises_mpa"]) == 94.5
    assert data["max_von_mises_node"] == int(row["max_von_mises_node"]) == 11
    assert data["max_displacement_mm"] == float(row["max_displacement_mm"]) == 0.85
    assert data["max_displacement_node"] == int(row["max_displacement_node"]) == 72


def test_comparison_exports_preserve_case_order_and_zero_load_shutdown(outputs):
    extractor = ResultsExtractor()
    rows = extractor.compare_load_cases(list(outputs.items()))
    data = json.loads(extractor.export_comparison(rows, format="json"))
    csv_rows = csv.DictReader(
        io.StringIO(extractor.export_comparison(rows, format="csv"))
    )
    assert [item["load_case"] for item in data] == [
        "Operating",
        "Hydrotest",
        "Shutdown",
    ]
    assert [item["max_stress_mpa"] for item in data] == [94.5, 153.6, 0.0]
    assert [item["max_displacement_mm"] for item in data] == [0.85, 0.38, 0.0]
    for item, row in zip(data, csv_rows, strict=True):
        assert item["converged"] is True
        assert row == {key: str(value) for key, value in item.items()}


def test_unconverged_hydrotest_is_flagged_even_with_a_peak_stress(batch, outputs):
    outputs["Hydrotest"] = outputs["Hydrotest"].replace(
        "SOLUTION IS CONVERGED", "SOLUTION DID NOT CONVERGE"
    )
    results = BatchRunner().collect_results_from_outputs(batch, outputs)
    assert results.failed_runs == 1
    assert results.entries[1].status == RunStatus.FAILED
    rows = ResultsExtractor().compare_load_cases(list(outputs.items()))
    assert [row.load_case_name for row in rows if not row.converged] == ["Hydrotest"]
    assert rows[1].max_stress_mpa == 153.6


def test_missing_output_is_distinct_from_a_converged_zero_load(batch, outputs):
    del outputs["Hydrotest"]
    results = BatchRunner().collect_results_from_outputs(batch, outputs)
    assert results.completed_runs == 2
    assert results.failed_runs == 1
    _, missing, shutdown = results.entries
    assert missing.error_message == "No output found"
    assert missing.max_stress_mpa is None
    assert shutdown.converged and shutdown.max_stress_mpa == 0.0
