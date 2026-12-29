"""YAML route: pipelay.method S-Lay-ILS, screen and study modes."""

import copy
import json
from functools import partialmethod
from pathlib import Path

import pytest
import yaml

from digitalmodel.installation.pipelay.ils.model import SlayModel
from digitalmodel.installation.pipelay.ils.workflow import run_screen
from digitalmodel.pipelay.evidence import verify_evidence_manifest
from digitalmodel.pipelay.workflow import router

EXAMPLE = Path(__file__).parents[3] / "examples/workflows/slay-ils-screening"


@pytest.fixture
def config(tmp_path):
    cfg = yaml.safe_load((EXAMPLE / "input.yml").read_text(encoding="utf-8"))
    cfg["pipelay"]["outputs"]["directory"] = str(tmp_path)
    return cfg


def settings(config, **blocks):
    out = copy.deepcopy(config["pipelay"])
    for name, change in blocks.items():
        if isinstance(change, dict):
            out[name] = {**out.get(name, {}), **change}
        else:
            out[name] = change
    return out


def test_example_runs_and_both_models_agree(config, tmp_path):
    result = router(config)["pipelay"]
    assert result["screening_status"] == "pass"
    direct, fast = result["direct"], result["surrogate"]
    for key in ("structure_end_overbend_bending_strain", "structure_end_sagbend_bending_strain"):
        assert fast[key] == pytest.approx(direct[key], rel=0.05)
    assert direct["structure_end_overbend_bending_strain"] > direct["pipe_overbend_bending_strain"]
    assert len(direct["checks"]) == 4
    # mass 6 t less 1.5 m3 of sea water: 9.80665*(6000 - 1537.5) N
    assert result["structure_submerged_weight_kN"] == pytest.approx(43.762, abs=1e-3)
    summary = tmp_path / "slay_ils_summary.json"
    assert json.loads(summary.read_text())["screening_status"] == "pass"
    assert verify_evidence_manifest(tmp_path / "slay_ils_summary.json.manifest.json")["ok"]


def test_tight_stinger_fails_the_overbend_check(config):
    result = run_screen(settings(config, model="surrogate", lay={"stinger_radius_m": 130.0}))
    assert result["screening_status"] == "fail"
    assert result["surrogate"]["governing_check"].startswith("overbend")


def test_out_of_range_surrogate_is_refused_not_guessed(config):
    result = run_screen(settings(config, model="surrogate", lay={"roller_spacing_m": 9.0}))
    assert result["screening_status"] == "refused"
    assert "checks" not in result["surrogate"]


@pytest.mark.parametrize("blocks, message", [
    ({"pipe": {"grade": "X80"}}, "grade"),
    ({"pipe": {"wall_thicknes_m": 0.02}}, "Unknown pipe keys"),
    ({"lay": {"tension_kn": "high"}}, "lay.tension_kn"),
    ({"lay": {"tension_kn": 50.0}}, "lay tension"),
    ({"structure": {"added_buoyancy_kn": 500.0}}, "buoyant"),
    ({"criteria": {"dynamic_factor": 1.2}}, "dynamic only"),
    ({"criteria": {"analysis": "dynamic"}}, "dynamic_factor is required"),
    ({"model": "fast"}, "model must be"),
])
def test_bad_input_is_rejected(config, blocks, message):
    with pytest.raises(ValueError, match=message):
        run_screen(settings(config, **blocks))


def test_small_study_writes_tables_and_manifest(config, tmp_path, monkeypatch):
    # A coarse sweep: this test is about the files, not the strains.
    monkeypatch.setattr(SlayModel, "sweep", partialmethod(
        SlayModel.sweep, points_per_bending_length=0.5, sagbend_points=3, refinements=0))
    config["pipelay"] = {
        "method": "S-Lay-ILS", "mode": "study",
        "study": {"directory": str(tmp_path / "study"), "fit": False,
                  "train": {"count": 1, "seed": 1}, "held_out": {"count": 1, "seed": 2}},
        "outputs": {"directory": str(tmp_path)}}
    manifest = router(config)["pipelay"]["manifest"]
    stored = json.loads((tmp_path / "study/manifest.json").read_text())
    assert stored == json.loads(json.dumps(manifest))
    for name in ("train", "held_out"):
        assert manifest["sets"][name]["converged"] == 1
        assert (tmp_path / "study" / f"{name}.csv").is_file()


def test_review_surrogate_pipe(config):
    result = run_screen(settings(
        config, model="surrogate",
        pipe=dict(outer_diameter_m=.3239, wall_thickness_m=.016, submerged_weight_n_per_m=500),
        lay=dict(tension_kn=350, water_depth_m=150, firing_line_height_m=0, stinger_radius_m=68),
        structure=dict(length_m=2, mass_t=1, displaced_volume_m3=0,
                       end_rotational_stiffness_mnm_per_rad=25.5)))
    fast = result["surrogate"]
    assert fast["status"] == "fail"
    assert fast["governing_check"] == "overbend strain, pipe alone"
    assert fast["maximum_utilisation"] == pytest.approx(.002529771 / .0025, rel=1e-5)


def test_review_water_density(config):
    with pytest.raises(ValueError, match="water_density"):
        run_screen(settings(config, model="surrogate", structure={"water_density_kg_per_m3": 0}))


@pytest.mark.parametrize("directory", ["", "  "])
def test_review_study_directory(tmp_path, monkeypatch, directory):
    from digitalmodel.installation.pipelay.ils import workflow

    monkeypatch.setattr(workflow, "generate", lambda *args: pytest.fail("study would write"))
    study = dict(directory=directory, fit=False, train=dict(count=1, seed=1),
                 held_out=dict(count=1, seed=2))
    with pytest.raises(ValueError, match="directory"):
        workflow.run_study({"study": study}, tmp_path)
