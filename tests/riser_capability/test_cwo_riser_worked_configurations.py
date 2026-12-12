"""C/WO riser worked configurations, tension-only first slice (#3945): values, comparator, criteria, --check."""

import importlib.util
import json
import math
from pathlib import Path
import subprocess
import sys

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/riser_capability/build_cwo_riser_worked_configurations.py"
FIXTURE = ROOT / "tests/drilling_riser/global_model/test_open_water.py"
G = 9.80665
RHO_W, RHO_C = 1025.0, 1200.0


def _load(path, name):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def builder():
    assert SCRIPT.is_file(), "C/WO worked-configuration builder is missing"
    return _load(SCRIPT, "cwo_builder")


def case_document(rating_n=1.5e6, **spec_over):
    """The generic 300 m synthetic open-water riser of the open-water tests, with explicit criteria inputs."""
    spec = _load(FIXTURE, "open_water_fixture").open_water_dict(rotary_mass_kg=10.0, **spec_over)
    source = "generic assumed value for a public worked configuration"
    return {"case_id": "cwo-synthetic-300m", "data_basis": "generic assumed values; no project data", "spec": spec,
            "criteria": {"tensioner_rating_n": {"value": rating_n, "unit": "N", "status": "assumed", "source": source},
                         "minimum_effective_tension_n": {"value": 0.0, "unit": "N", "status": "assumed",
                                                         "source": "issue criterion: effective tension positive"}}}


def hand_edp_bottom(spec):
    """Test-local closed form: top tension less frame, rotary body and wet section weights down to the EDP."""
    w, z = spec["tension_frame"]["mass_kg"] * G + spec["rotary_mass_kg"] * G, spec["tension_frame"]["z_m"]
    for s in (*spec["upper"], *spec["riser"]):
        wet = max(0.0, min(0.0, z) - (z - s["length_m"]))
        w += ((s["mass_per_m_kg"] + RHO_C * math.pi / 4 * s["bore_id_m"] ** 2) * s["length_m"]
              - RHO_W * s["displaced_volume_per_m_m3"] * wet) * G
        z -= s["length_m"]
    return spec["tensioners"]["total_vertical_tension_n"] - w


def test_tension_values_comparator_and_criteria(builder):
    doc = case_document()
    result = builder.build_result(doc)
    ref = result["tension_reference"]
    assert ref["frame_weight_n"] == pytest.approx(30000.0 * G, rel=1e-12)
    assert ref["upper_top_n"] == pytest.approx(1.2e6 - 30000.0 * G, rel=1e-12)
    assert ref["edp_bottom_n"] == pytest.approx(hand_edp_bottom(doc["spec"]), rel=1e-12)
    assert set(result["comparators"]) == {"rotary_n", "stress_joint_base_n", "edp_bottom_n", "stack_bottom_n",
                                          "released_weight_n"}
    assert all(c["status"] == "pass" for c in result["comparators"].values())
    crit = result["criteria"]
    assert crit["top_tension_within_rating"]["margin_n"] == pytest.approx(0.3e6)
    assert crit["effective_tension_edp_connector"]["computed_n"] == pytest.approx(hand_edp_bottom(doc["spec"]))
    assert crit["effective_tension_stress_joint_base"]["computed_n"] > crit["effective_tension_edp_connector"]["computed_n"] > 0
    assert {c["status"] for c in crit.values()} == {"pass"}
    assert crit["top_tension_within_rating"]["criterion"]["basis"].startswith("assumed: ")


def test_rating_and_tension_violations_are_reported_not_raised(builder):
    crit = builder.build_result(case_document(rating_n=1.0e6))["criteria"]
    assert crit["top_tension_within_rating"]["status"] == "violation"
    assert crit["top_tension_within_rating"]["margin_n"] == pytest.approx(-0.2e6)
    low = builder.build_result(case_document(tensioners={"total_vertical_tension_n": 3.0e5}))["criteria"]
    assert low["effective_tension_edp_connector"]["status"] == "violation"
    assert low["effective_tension_edp_connector"]["margin_n"] < 0


def test_comparator_detects_a_disagreement(builder):
    doc = case_document()
    reference = builder.build_result(doc)["tension_reference"]
    other = builder.ledger({**doc["spec"], "rotary_mass_kg": 20.0})  # 10 kg x g = 98.0665 N less below the rotary
    rows = builder.compare(reference, other)
    assert rows["rotary_n"]["status"] == "pass"
    assert rows["edp_bottom_n"]["status"] == "violation"
    assert rows["edp_bottom_n"]["difference_n"] == pytest.approx(10.0 * G, rel=1e-9)


@pytest.mark.parametrize("path, value, match", [
    (("spec", "rotary_mass_kg"), None, "explicit"),
    (("criteria", "tensioner_rating_n", "status"), "estimated", "status"),
    (("criteria", "minimum_effective_tension_n", "source"), "", "source"),
    (("case_id",), "Case 1", "case_id"),
])
def test_inputs_must_be_explicit_with_status_and_source(builder, path, value, match):
    doc = case_document()
    target = doc
    for key in path[:-1]:
        target = target[key]
    if value is None:
        del target[path[-1]]
    else:
        target[path[-1]] = value
    with pytest.raises(ValueError, match=match):
        builder.build_result(doc)


def test_report_states_exclusions_and_withheld_results(builder):
    result = builder.build_result(case_document())
    text = builder.render_html(result, "case.yml")
    for phrase in ("Dynamic response", "Weak-link sizing", "landing string inside a drilling riser",
                   "stress_joint_offset_utilisation: not established", "lateral_periods: not established",
                   "edp_release: not established", "<h2>Reproduce</h2>", "<h2>Run-it-yourself prompt</h2>"):
        assert phrase in text
    assert text.index("</table>") < text.index("Table 1:")  # caption below the table


def _run(*args, cwd):
    env = {**__import__("os").environ, "PYTHONPATH": str(ROOT / "src")}
    return subprocess.run([sys.executable, "-B", str(SCRIPT), *args], cwd=cwd, env=env,
                          capture_output=True, text=True, check=False)


def test_cli_writes_deterministic_outputs_and_check_detects_drift(builder, tmp_path):
    case = tmp_path / "case.yml"
    case.write_text(yaml.safe_dump(case_document(), sort_keys=False), encoding="utf-8")
    out = tmp_path / "out"
    assert _run("--input", str(case), "--output-dir", str(out), cwd=tmp_path).returncode == 0
    data = json.loads((out / "cwo-synthetic-300m-tension-slice.json").read_text(encoding="utf-8"))
    assert data["criteria"]["top_tension_within_rating"]["margin_n"] == pytest.approx(3.0e5)
    assert _run("--input", str(case), "--output-dir", str(out), "--check", cwd=tmp_path).returncode == 0
    page = out / "cwo-synthetic-300m-tension-slice.html"
    page.write_text(page.read_text(encoding="utf-8") + " ", encoding="utf-8")
    drift = _run("--input", str(case), "--output-dir", str(out), "--check", cwd=tmp_path)
    assert drift.returncode == 1 and "tension-slice.html" in drift.stdout


def test_yaml_exponent_without_sign_is_read_as_the_validated_number(builder, tmp_path):
    """PyYAML (YAML 1.1) reads ``1.2e6`` as a string; the comparator and criteria use the validated float."""
    text = yaml.safe_dump(case_document(), sort_keys=False)
    text = text.replace("total_vertical_tension_n: 1200000.0", "total_vertical_tension_n: 1.2e6")
    assert "1.2e6" in text
    case = tmp_path / "case.yml"
    case.write_text(text, encoding="utf-8")
    data = json.loads(builder.build_outputs(case)[Path("cwo-synthetic-300m-tension-slice.json")])
    assert data["criteria"]["top_tension_within_rating"]["margin_n"] == pytest.approx(3.0e5)
    assert {c["status"] for c in data["comparators"].values()} == {"pass"}


def test_no_argument_run_is_refused_until_committed_cases_exist(tmp_path):
    run = _run(cwd=tmp_path)
    assert run.returncode == 2 and "not established" in run.stderr
