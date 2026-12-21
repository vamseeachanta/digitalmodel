"""C/WO riser worked configurations, tension-only first slice (#3945): values, comparator, criteria, --check."""

import importlib.util
import html
import json
import math
import os
from pathlib import Path
import shlex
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
    env = os.environ.copy()
    env["PYTHONPATH"] = os.pathsep.join([str(ROOT / "src"), *filter(None, [env.get("PYTHONPATH")])])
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


def test_no_input_checks_committed_cases(tmp_path):
    run = _run("--check", cwd=tmp_path)
    assert run.returncode == 0, run.stdout + run.stderr


def test_comparator_uses_rotary_datum_within_upper_closure_tolerance(builder):
    doc = case_document()
    doc["spec"]["upper"][0]["length_m"] = 4.0005
    result = builder.build_result(doc)
    assert {row["status"] for row in result["comparators"].values()} == {"pass"}


def test_saved_inputs_replay_the_unrounded_rating_violation(builder, tmp_path):
    doc = case_document(rating_n=1199999.6)
    case = tmp_path / "case.yml"
    case.write_text(yaml.safe_dump(doc), encoding="utf-8")
    saved = json.loads(builder.build_outputs(case)[Path("cwo-synthetic-300m-tension-slice.json")])
    assert saved["inputs"] == doc
    replay = builder.build_result(saved["inputs"])["criteria"]["top_tension_within_rating"]
    recorded = saved["criteria"]["top_tension_within_rating"]
    assert replay["status"] == recorded["status"] == "violation"
    assert replay["margin_n"] == pytest.approx(-0.4)
    assert replay["margin_n"] == pytest.approx(recorded["margin_n"])


@pytest.mark.parametrize("name", ["tensioner_rating_n", "minimum_effective_tension_n"])
@pytest.mark.parametrize("value", [True, False])
def test_yaml_boolean_criterion_is_rejected(builder, name, value):
    doc = case_document()
    doc["criteria"][name]["value"] = value
    doc = yaml.safe_load(yaml.safe_dump(doc))
    with pytest.raises(ValueError, match="needs a numeric value"):
        builder.build_result(doc)


@pytest.mark.parametrize("rating_n, status", [(1.0e6, "violation"), (1.5e6, "pass")])
def test_matching_spec_rating_reports_the_signed_margin(builder, rating_n, status):
    doc = case_document(rating_n=rating_n,
                        tensioners={"total_vertical_tension_n": 1.2e6, "rated_total_n": str(rating_n)})
    original = json.dumps(doc, sort_keys=True)
    result = builder.build_result(doc)
    row = result["criteria"]["top_tension_within_rating"]
    assert row["status"] == status
    assert row["margin_n"] == pytest.approx(rating_n - 1.2e6)
    assert json.dumps(doc, sort_keys=True) == original
    assert {row["status"] for row in result["comparators"].values()} == {"pass"}


@pytest.mark.parametrize("rating_n", [1.0e6, 2.0e6])
def test_conflicting_spec_and_criterion_ratings_are_rejected(builder, rating_n):
    doc = case_document(tensioners={"total_vertical_tension_n": 1.2e6, "rated_total_n": rating_n})
    with pytest.raises(ValueError, match="rated_total_n must match criteria.tensioner_rating_n"):
        builder.build_result(doc)


@pytest.mark.parametrize("length, match", [(4.002, "upper sections end"), (-1.0, "greater than 0")])
def test_rating_violation_does_not_mask_invalid_geometry(builder, length, match):
    doc = case_document(rating_n=1.0e6,
                        tensioners={"total_vertical_tension_n": 1.2e6, "rated_total_n": 1.0e6})
    doc["spec"]["upper"][0]["length_m"] = length
    with pytest.raises(ValueError, match=match):
        builder.build_result(doc)


@pytest.mark.parametrize("absolute", [False, True])
def test_reproduction_commands_preserve_and_quote_input_path(builder, tmp_path, monkeypatch, absolute):
    monkeypatch.chdir(tmp_path)
    case = Path("inputs") / "case A's & B.yml"
    case.parent.mkdir()
    case.write_text(yaml.safe_dump(case_document()), encoding="utf-8")
    if absolute:
        case = case.resolve()
    outputs = builder.build_outputs(case)
    text = outputs[Path("cwo-synthetic-300m-tension-slice.html")]
    commands = html.unescape(text.split("<pre>")[1].split("</pre>")[0]).splitlines()
    assert len(commands) == 2
    for command in commands:
        args = shlex.split(command)
        assert args[args.index("--input") + 1] == str(case)
        assert args[args.index("--input") + 2] == "--output-dir"


def test_numeric_case_id_is_rejected_before_rendering(builder):
    doc = case_document()
    doc["case_id"] = 123
    with pytest.raises(ValueError, match="case_id"):
        builder.build_result(doc)


@pytest.mark.parametrize("command_n, status", [(1.25e6, "pass"), (1.3e6, "violation")])
def test_anti_recoil_command_has_its_own_rating_margin(builder, command_n, status):
    doc = case_document(rating_n=1.25e6, edp_release={"anti_recoil_tension_n": command_n})
    result = builder.build_result(doc)
    assert result["criteria"]["top_tension_within_rating"]["status"] == "pass"
    row = result["criteria"]["anti_recoil_tension_within_rating"]
    assert row["status"] == status
    assert row["margin_n"] == pytest.approx(1.25e6 - command_n)
    assert row["computed_n"] == command_n
    assert "edp_release: not established" in builder.render_html(result, "case.yml")


def test_model_anti_recoil_rating_error_is_reported(builder):
    doc = case_document(rating_n=1.25e6, edp_release={"anti_recoil_tension_n": 1.3e6},
                        tensioners={"total_vertical_tension_n": 1.2e6, "rated_total_n": 1.25e6})
    row = builder.build_result(doc)["criteria"]["anti_recoil_tension_within_rating"]
    assert row["status"] == "violation"
    assert row["margin_n"] == pytest.approx(-50000.0)


def test_committed_depth_studies(builder):
    files = builder.depth_outputs()
    rows = json.loads(files[Path("cwo-results.json")])
    for depth, row in zip((500, 1000, 2000), rows, strict=True):
        assert row["depth_m"] == depth
        # Frame weight alone = 30000 kg x 9.80665 m/s2.
        assert row["tension"]["frame_weight_n"] == pytest.approx(294199.5)
        assert row["tension"]["stress_joint_base_n"] - row["tension"]["edp_bottom_n"] == pytest.approx(22000*G)
        assert len(row["beam_s"]) == len(row["string_s"]) == 5
        assert len(row["trials"]) == 3 and row["trials"][1]["change_pct"] == 0
        assert row["trials"][1]["ratio"] > 0
        assert row["release"]["energy_residual_J"] == pytest.approx(0, abs=0.001)
        assert all((t["ratio"] > 1) == (depth == 2000) for t in row["trials"])
    assert builder.main(["--check"]) == 0
