"""Synthetic API STD 2RD cases checked by direct pressure and section arithmetic."""
import csv
from datetime import date, datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.specialized.api_analysis.apistd2rd import APISTD2RDAnalyzer


def load(pipe, path, wall=0.5, external=0, fixed_id=False):
    config = {
        "geometry": {"NominalID" if fixed_id else "NominalOD": 9 if fixed_id else 10,
                     "DesignWT": wall, "NominalWT": [wall, 0.75]},
        "material": {"SMYS": 60000, "SMUS": 75000, "E": 30e6,
                     "Poissionsratio": 0.3, "alphafab": 1},
        "designFactors": {"internalPressure": {
            "design": 0.8, "incidentalPressure": 0.9, "hydroStaticTest": 0.95}},
        "nominalWTAPISTD2RDMethod1": {"data": [{"ExternalPressure": external}]},
    }
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    pipe.load_configuration(path)


@pytest.fixture
def pipe(tmp_path):
    analyzer = APISTD2RDAnalyzer()
    load(analyzer, tmp_path / "pipe.yml")
    return analyzer


def test_pressure_labels(pipe):
    # 0.45 * (60000 + 75000) * ln(10/9) psi, factors 0.80, 0.90, 0.95.
    row = pipe.run_variable_wt_burst_analysis()[0].iloc[0]
    assert row[["Pd", "Pa", "Pt", "Pb"]].tolist() == pytest.approx(
        [5120.52, 5760.59, 6080.62, 6400.65], abs=0.01)


def test_external_pressure_limit(pipe, tmp_path):
    load(pipe, tmp_path / "external.yml", external=3500)
    pipe.run_nominal_wt_method1_analysis()
    case = pipe.results["method1_cases"][0]
    # 6000 * 8241.76 / hypot(6000, 8241.76) psi.
    assert case["collapse_data"]["combined_collapse"] == pytest.approx(4850.74, abs=0.01)
    # 3982.73 kN * sqrt(0.8**2 - (3500/4850.74)**2).
    assert case["method1_results"]["limiting_tension"] == pytest.approx(1376.09, abs=0.02)


def test_replace_cases(pipe, tmp_path):
    pipe.run_nominal_wt_method1_analysis()
    load(pipe, tmp_path / "thin.yml", wall=0.25)
    assert not pipe.results
    for _ in range(2):
        pipe.run_nominal_wt_method1_analysis()
        assert len(pipe.results["method1_cases"]) == 1
    result = pipe.calculate_load_utilization([{"Tension": 2400}])[0]
    # 2400 / (0.8 * 60 * pi/4 * (100 - 9.5**2) * 4.44822).
    assert result["utilization_method1"] == pytest.approx(1.4679, abs=0.0001)


def test_reuse_condition(pipe, tmp_path):
    load(pipe, tmp_path / "thin.yml", wall=0.25)
    pipe.run_nominal_wt_method1_analysis()
    condition = pipe.calculate_load_utilization([{"Tension": 800}])[0]
    condition["Tension"] = 2400
    result = pipe.calculate_load_utilization([condition])[0]
    assert result["applied_tension"] == 2400
    assert result["utilization_method1"] == pytest.approx(1.4679, abs=0.0001)


def test_fixed_bore(pipe, tmp_path):
    load(pipe, tmp_path / "bore.yml", fixed_id=True)
    row = pipe.run_variable_wt_burst_analysis()[0].iloc[1]
    # OD = 9 + 2 * 0.75 inches, Pb = 60750 * ln(10.5/9).
    assert (row.OD, row.ID, row.Pb) == pytest.approx((10.5, 9, 9364.65), abs=0.01)


def test_export_and_failed_serialization(pipe, tmp_path):
    path = tmp_path / "analysis_summary.yaml"
    pipe.run_variable_wt_burst_analysis()
    pipe.export_results(tmp_path)
    prior = path.read_bytes()
    summary = yaml.safe_load(prior)["variable_wt_burst_summary"]
    assert summary["burst_pressure_range"][0] == pytest.approx(6400.65, abs=0.01)
    pipe.config["invalid"] = object()
    with pytest.raises(yaml.YAMLError):
        pipe.export_results(tmp_path)
    assert path.read_bytes() == prior


def test_overpressure_replaces_passing_case(pipe, tmp_path):
    load(pipe, tmp_path / "external.yml", external=3500)
    pipe.run_nominal_wt_method1_analysis()
    case = pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0]
    case["ExternalPressure"] = np.int32(4000)
    curves, = pipe.run_nominal_wt_method1_analysis()
    result = pipe.results["method1_cases"][0]["method1_results"]
    # 0.8 * 6000 * (7500 / 0.91) / hypot(6000, 7500 / 0.91).
    assert result["pressure_limit"] == pytest.approx(3880.590291)
    assert result["pressure_check_pass"] is False
    assert result["tension_check_pass"] is False
    assert result["limiting_tension"] is None and curves.empty
    assert pipe.get_analysis_summary()["method1_analysis_summary"]["pressure_check_pass"] is False
    with pytest.raises(ValueError, match="pressure"):
        pipe.calculate_load_utilization([{"Tension": 1}])


def test_dated_yaml_replaces_passing_curve(pipe, tmp_path):
    curve = tmp_path / "method1_case_1_interaction_curves.csv"
    pipe.run_nominal_wt_method1_analysis()
    pipe.export_results(tmp_path)
    assert curve.read_text().strip()

    update = tmp_path / "dated.yml"
    update.write_text(
        "created_date: 2026-12-27\n"
        "nominalWTAPISTD2RDMethod1:\n  data:\n    - ExternalPressure: 4000\n",
        encoding="utf-8",
    )
    pipe.load_configuration(tmp_path / "pipe.yml", update)
    assert pipe.config["created_date"] == date(2026, 12, 27)
    curve_data, = pipe.run_nominal_wt_method1_analysis()
    assert curve_data.empty
    pipe.export_results(tmp_path)
    summary = yaml.safe_load((tmp_path / "analysis_summary.yaml").read_text())
    assert summary["results_available"] == ["method1_cases"]
    assert summary["configuration"]["created_date"] == date(2026, 12, 27)
    assert summary["method1_analysis_summary"]["pressure_check_pass"] is False
    assert not curve.read_text().strip()


@pytest.mark.parametrize("metadata", [np.nan, object()])
def test_invalid_metadata_stops_analysis(pipe, metadata):
    pipe.run_nominal_wt_method1_analysis()
    pipe.config["metadata"] = metadata
    with pytest.raises((TypeError, ValueError), match="configuration"):
        pipe.run_nominal_wt_method1_analysis()
    assert not pipe.results


def test_design_temperature_limits_and_export(pipe, tmp_path):
    config = Path(__file__).resolve().parents[2] / (
        "src/digitalmodel/structural/pipe_capacity/custom/API_STD_2RD/"
        "BurstPressure/dataManager/APISTD2RD.yml"
    )
    pipe.load_configuration(config)
    pipe.config["geometry"]["NominalWT"] = [1.56]
    pipe.config["nominalWTAPISTD2RDMethod1"] = {"data": [{
        "InternalPressure": np.int32(5300), "ExternalPressure": 0, "CorrosionAllowance": 0.236,
    }]}
    row = pipe.run_variable_wt_burst_analysis()[0].iloc[0]
    curve, = pipe.run_nominal_wt_method1_analysis()
    case, = pipe.results["method1_cases"]
    # Provisional factor at 250 F = 0.9 - 0.002 * (1090 / 9 - 100) = 193 / 225.
    # Orcina API STD 2RD burst equation, 0.6 * 0.45 * (65300 + 77600)
    # * (193 / 225) * ln(19.12 / (16 + 2 * 0.236)) psi.
    assert row.Pd == pytest.approx(4933.664286)
    assert case["method1_results"]["pressure_limit"] == pytest.approx(row.Pd)
    assert case["method1_results"]["pressure_check_pass"] is False and curve.empty
    assert case["burst_pressure"] == pytest.approx(row.Pb)
    # Py = 2 * 65300 * (193 / 225) * (1.56 - 0.236) / 19.12 psi.
    assert case["collapse_data"]["yield_collapse"] == pytest.approx(7757.433566)
    assert pipe.run_collapse_analysis() == case["collapse_data"]
    pipe.export_results(tmp_path)
    summary = yaml.safe_load((tmp_path / "analysis_summary.yaml").read_text())
    assert summary["method1_analysis_summary"]["pressure_check_pass"] is False
    assert "provisional" in summary["temperature_derating"].lower()
    assert summary["configuration"]["material"]["SMYS"] == 65300

    pipe.config["design"]["temperature"] = np.int32(68)
    assert not pipe.results
    pipe.run_nominal_wt_method1_analysis()
    limits = pipe.results["method1_cases"][0]["method1_results"]
    assert limits["pressure_limit"] == pytest.approx(5751.681163)
    assert limits["pressure_check_pass"] is True


@pytest.mark.parametrize("analysis", [
    "run_nominal_wt_method1_analysis", "run_collapse_analysis", "run_variable_wt_burst_analysis",
])
def test_invalid_design_temperature(pipe, analysis):
    run = getattr(pipe, analysis)
    pipe.config["design"] = {"temperature": np.int32(250)}
    run()
    assert pipe.results
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, 1j, "bad",
                np.timedelta64(1, "D"), np.datetime64("2026"), timedelta(days=1),
                date(2026, 12, 27), datetime(2026, 12, 27)):
        pipe.config["design"]["temperature"] = bad
        with pytest.raises((TypeError, ValueError)):
            run()
        assert not pipe.results
    pipe.config["design"] = "250 F"
    with pytest.raises((TypeError, ValueError), match="design"):
        run()


@pytest.mark.parametrize("rounded", [False, True])
def test_pressure_boundary_and_overloaded_condition(pipe, rounded):
    pipe.run_nominal_wt_method1_analysis()
    limit = pipe.results["method1_cases"][0]["collapse_data"]["combined_collapse"] * 0.8
    with pytest.raises(ValueError, match="pressure"):
        pipe.calculate_load_utilization([{"ExternalPressure": 4000}])
    if rounded:
        limit = np.nextafter(limit, np.inf)
    pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0]["ExternalPressure"] = limit
    curves, = pipe.run_nominal_wt_method1_analysis()
    limits = pipe.results["method1_cases"][0]["method1_results"]
    assert limits["pressure_check_pass"] is True
    assert limits["limiting_tension"] == 0 and curves.empty


def test_invalid_rerun_discards_previous_results(pipe):
    pipe.run_nominal_wt_method1_analysis()
    for bad in (True, np.bool_(False), np.ma.masked, float("nan"), None,
                np.timedelta64(1, "D"), np.datetime64("2024"), 1j, "bad", -1):
        pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0]["ExternalPressure"] = bad
        with pytest.raises((ValueError, TypeError)):
            pipe.run_nominal_wt_method1_analysis()
        assert "method1_cases" not in pipe.results
        assert "method1_analysis_summary" not in pipe.get_analysis_summary()


@pytest.mark.parametrize("fixed_id,od,bore,limit", [
    (False, 10, 9.5, 2492.854107), (True, 9.5, 9, 2627.666954),
])
def test_method1_wall_rerun(pipe, tmp_path, fixed_id, od, bore, limit):
    load(pipe, tmp_path / "rerun.yml", fixed_id=fixed_id)
    pipe.run_nominal_wt_method1_analysis()
    geometry = pipe.config["geometry"]
    geometry["DesignWT"] = 0.25
    pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0]["InternalPressure"] = np.int32(3500)
    curve, = pipe.run_nominal_wt_method1_analysis()
    case = pipe.results["method1_cases"][0]
    # Synthetic design limit = 0.8 * 60750 * ln(OD / bore).
    assert (geometry["NominalOD"], geometry["NominalID"]) == (od, bore)
    assert (case["input_data"]["OD"], case["input_data"]["ID"]) == (od, bore)
    assert case["method1_results"]["pressure_limit"] == pytest.approx(limit)
    assert case["method1_results"]["pressure_check_pass"] is False and curve.empty


def test_variable_wall_rejects_incomplete_ranges(pipe):
    pipe.config["geometry"]["NominalWT"] = [0.5, np.int32(1)]
    assert pipe.run_variable_wt_burst_analysis()[0].t.tolist() == [0.5, 1]
    for bad in (np.nan, True, np.bool_(False), None, np.ma.masked, np.inf,
                np.timedelta64(1, "D"), np.datetime64("2024"), 1j, "bad", 0, -1, 5):
        pipe.config["geometry"]["NominalWT"] = [0.5, bad]
        with pytest.raises((ValueError, TypeError)):
            pipe.run_variable_wt_burst_analysis()
        assert "variable_wt_burst_summary" not in pipe.get_analysis_summary()


def test_corroded_collapse(pipe):
    pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0].update(
        CorrosionAllowance=0.1, ExternalPressure=np.int32(3000))
    curve, = pipe.run_nominal_wt_method1_analysis()
    case, = pipe.results["method1_cases"]
    # Orcina API STD 2RD, API RP 1111 option. t_min / OD = 0.4 / 10.
    collapse = case["collapse_data"]
    assert collapse["yield_collapse"] == pytest.approx(4800)
    assert collapse["elastic_collapse"] == pytest.approx(4219.780220)
    assert collapse["combined_collapse"] == pytest.approx(3169.227422)
    assert pipe.run_collapse_analysis() == collapse
    result = case["method1_results"]
    assert result["pressure_limit"] == pytest.approx(2535.381938)
    assert result["pressure_check_pass"] is False and curve.empty
    assert result["limiting_tension"] is None


def test_material_variability(pipe):
    pipe.config["material"]["k"] = 0.4
    pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0]["InternalPressure"] = 5000
    curve, = pipe.run_nominal_wt_method1_analysis()
    result = pipe.results["method1_cases"][0]["method1_results"]
    # 0.4 * 135000 * ln(10/9), multiplied by the respective design factors.
    assert result["pressure_limit"] == pytest.approx(4551.574276)
    assert result["pressure_check_pass"] is False and curve.empty
    row = pipe.run_variable_wt_burst_analysis()[0].iloc[0]
    assert (row.Pb, row.Pd, row.Pa, row.Pt) == pytest.approx(
        (5689.467846, 4551.574276, 5120.521061, 5404.994453))
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.inf,
                np.timedelta64(1, "D"), np.datetime64("2024"), 1j, "bad", 0, -1):
        pipe.config["material"]["k"] = bad
        for run in (pipe.run_nominal_wt_method1_analysis, pipe.run_variable_wt_burst_analysis):
            with pytest.raises((TypeError, ValueError)):
                run()


def test_material_edit_invalidates_pressure_summary(pipe, tmp_path):
    pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0]["InternalPressure"] = 4500
    pipe.run_nominal_wt_method1_analysis()
    pipe.run_variable_wt_burst_analysis()
    old = pipe.get_analysis_summary()
    assert old["method1_analysis_summary"]["pressure_check_pass"]
    pipe.config["material"].update(SMYS=42000, SMUS=52000)
    pipe.run_variable_wt_burst_analysis()
    pipe.export_results(tmp_path)
    summary = yaml.safe_load((tmp_path / "analysis_summary.yaml").read_text())
    assert summary["results_available"] == ["variable_wt_burst"]
    assert "method1_analysis_summary" not in summary
    assert old["configuration"]["material"]["SMYS"] == 60000
    pipe.run_nominal_wt_method1_analysis()
    result = pipe.results["method1_cases"][0]["method1_results"]
    assert result["pressure_limit"] == pytest.approx(3565.399850)
    assert result["pressure_check_pass"] is False
    pipe.config["material"]["SMYS"] = 60000
    assert not pipe.get_analysis_summary()["results_available"]


def test_numpy_pressure_export(pipe, tmp_path):
    pipe.config["material"]["SMYS"] = np.int32(60000)
    pipe.config["nominalWTAPISTD2RDMethod1"]["data"][0]["InternalPressure"] = np.int32(4500)
    pipe.run_nominal_wt_method1_analysis()
    pipe.export_results(tmp_path)
    summary = yaml.safe_load((tmp_path / "analysis_summary.yaml").read_text())
    assert summary["configuration"]["material"]["SMYS"] == 60000
    assert summary["method1_analysis_summary"]["pressure_check_pass"] is True


@pytest.mark.parametrize("burst_first", [False, True])
def test_export_keeps_both_analyses(pipe, tmp_path, burst_first):
    curve = tmp_path / "method1_case_1_interaction_curves.csv"
    pipe.run_nominal_wt_method1_analysis()
    pipe.run_variable_wt_burst_analysis()
    pipe.export_results(tmp_path)
    assert curve.read_text().strip()

    load(pipe, tmp_path / "rerun.yml", wall=1 if burst_first else 0.5, external=4000)
    geometry = pipe.config["geometry"]
    geometry["NominalWT"] = [1, 0.75]
    method = pipe.run_nominal_wt_method1_analysis
    burst = pipe.run_variable_wt_burst_analysis
    first, second = (burst, method) if burst_first else (method, burst)
    first()
    second()
    pipe.export_results(tmp_path)
    summary = yaml.safe_load((tmp_path / "analysis_summary.yaml").read_text())
    assert set(summary["results_available"]) == {"method1_cases", "variable_wt_burst"}
    assert summary["method1_analysis_summary"]["pressure_check_pass"] is burst_first
    assert bool(curve.read_text().strip()) is burst_first
    # 0.45 * (60000 + 75000) * ln(10 / (10 - 2 * 1)).
    with (tmp_path / "variable_wt_burst_results.csv").open() as stream:
        assert float(next(csv.DictReader(stream))["Pb"]) == pytest.approx(13555.970742)
    geometry["NominalWT"] = [np.int32(1), 0.75]
    geometry["DesignWT"] = float(geometry["DesignWT"])
    pipe.config["material"]["SMYS"] = np.int32(60000)
    assert set(pipe.results) == {"method1_cases", "variable_wt_burst"}
    geometry["NominalWT"][0] = True
    assert not pipe.results


def test_standalone_collapse_after_bore_edit(pipe, tmp_path):
    load(pipe, tmp_path / "fixed.yml", fixed_id=True)
    geometry = pipe.config["geometry"]
    geometry.update(DesignWT=0.75, CorrosionAllowance=0.1)
    collapse = pipe.run_collapse_analysis()
    # Orcina API STD 2RD, API RP 1111 option. r = (0.75 - 0.1) / (9 + 2 * 0.75).
    # Py = 120000 r, Pel = 60000000 r**3 / 0.91, Pc = Py Pel / hypot(Py, Pel).
    assert collapse["combined_collapse"] == pytest.approx(6710.261495)
    assert collapse["yield_collapse"] == pytest.approx(7428.571429)
    assert collapse["elastic_collapse"] == pytest.approx(15641.630802)
    assert geometry["NominalOD"] == 10.5
    pipe.run_nominal_wt_method1_analysis()
    assert pipe.results["method1_cases"][0]["collapse_data"] == collapse
    assert pipe.results["collapse_analysis"] == collapse
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.inf,
                np.timedelta64(1, "D"), np.datetime64("2024"), 1j, "bad", -1):
        geometry["DesignWT"] = bad
        with pytest.raises((ValueError, TypeError)):
            pipe.run_collapse_analysis()
        assert not pipe.results


def test_export_equivalent_numpy_wall_vector(pipe, tmp_path):
    pipe.config["geometry"]["NominalWT"] = [1, 2]
    pipe.run_variable_wt_burst_analysis()
    pipe.run_nominal_wt_method1_analysis()
    pipe.config["geometry"]["NominalWT"] = np.array([1, 2], dtype=np.int32)
    pipe.export_results(tmp_path)
    summary = yaml.safe_load((tmp_path / "analysis_summary.yaml").read_text())
    assert summary["configuration"]["geometry"]["NominalWT"] == [1, 2]
    assert len(summary["results_available"]) == 2
    pipe.config["geometry"]["NominalWT"][1] = 3
    assert not pipe.results
