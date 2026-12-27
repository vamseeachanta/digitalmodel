"""Synthetic API STD 2RD cases checked by direct pressure and section arithmetic."""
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
