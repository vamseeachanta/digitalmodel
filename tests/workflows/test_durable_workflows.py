# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

import json
import logging
import math
import os
import shutil
import subprocess
import sys
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.workflow_registry import load_registry
from digitalmodel.engine import engine
from digitalmodel.citations import CitationResolutionError
from digitalmodel.marine_ops.artificial_lift.field_health import STATUS_RANK
from tests.example_snapshot import (
    assert_snapshot_unchanged,
    case_output_path,
    example_snapshot,
)
from tests.workflows.field_dev_production_assertions import (
    FIELD_DEV_PRODUCTION_WORKFLOWS,
    assert_field_dev_production_workflow,
)

REPO_ROOT = Path(__file__).resolve().parents[2]

# Paths are relative to the registry input. Preserve their layout for the real loaders.
_INSPECTION_DATA = "../../../tests/asset_integrity/test_data/real_inspection"
_INPUT_COMPANIONS = {
    "aqwa-diffraction-deck-prep": ("spec.yml", "sample_box.gdf"),
    "compare-tool": ("data/run_a.csv", "data/run_b.csv"),
    "fatigue-analysis": ("fatigue_curves.csv",),
    "hull-wastage-screen": ("representative-elements.csv",),
    "hydro-coefficients": (
        "data/added_mass_omega_0.5000.csv",
        "data/added_mass_omega_1.5000.csv",
        "data/damping_omega_0.5000.csv",
        "data/damping_omega_1.5000.csv",
    ),
    "jumper-installation": (
        "../../demos/gtm/data/csv_hlv_vessels.json",
        "../../demos/gtm/data/rigid_jumpers.json",
    ),
    "ocimf-tanker-loads": ("data/ocimf_vlcc_coefficients.csv",),
    "orcawave-input-prep": ("spec.yml", "sample_box.gdf"),
    "rao-read-across": ("data/reference_barge.yml", "data/candidate_barge.yml"),
    "response-spectrum": ("data/elcentro_ns_1940.txt",),
    "ship-design-seasam": (
        "fatigue_data.csv",
        "seasam_test/MinDraft/SigXX-Lower_P1.txt",
        "seasam_test/MaxDraft-matched/SigXX-Lower_P1.txt",
    ),
    "riser-joint-ffs": (
        f"{_INSPECTION_DATA}/gml_results_register.csv",
        f"{_INSPECTION_DATA}/README.md",
        f"{_INSPECTION_DATA}/ut_grid_scan-a_ds8.csv",
        f"{_INSPECTION_DATA}/ut_grid_scan-a_window_fullres.csv",
        f"{_INSPECTION_DATA}/ut_grid_scan-b_ds8.csv",
        f"{_INSPECTION_DATA}/ut_grid_scan-c_ds8.csv",
    ),
    "riser-stackup-drawing": ("synthetic_spec.json",),
    "riser-stackup-parametric": (
        "../riser-stackup/input.yml",
        "design_matrix.csv",
    ),
    "stress-strain-parametric": ("../stress-strain/input.yml",),
    "viv-parametric": ("../viv-analysis/input.yml",),
    "wall-thickness-quickcheck": (
        "data/quickcheck_cache.json",
        "../../structural/wall_thickness_quickcheck/quick_check.py",
        "../../structural/wall_thickness_quickcheck/quick_report.py",
    ),
}


def _copy_workflow_input(registry_input, output_root, companions=()):
    source = REPO_ROOT / registry_input
    root = output_root.resolve()

    def stage(path):
        path = path.resolve()
        destination = (root / path.relative_to(REPO_ROOT)).resolve()
        assert destination.is_relative_to(root), f"{destination} escapes {root}"
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(path, destination)
        return destination

    staged_input = stage(source)
    for name in companions:
        stage(source.parent / name)
    return staged_input


def _load_registry():
    return load_registry()["workflows"]


def test_copy_absolute_workflow_input_returns_staged_file(tmp_path):
    relative = Path("examples/workflows/fatigue-analysis/input.yml")
    source = REPO_ROOT / relative
    staged = _copy_workflow_input(source, tmp_path, ("fatigue_curves.csv",))

    assert staged == tmp_path / relative
    assert staged.read_bytes() == source.read_bytes()
    assert staged.with_name("fatigue_curves.csv").is_file()


@pytest.mark.parametrize("layout", ["inside", "outside"])
@pytest.mark.parametrize("workflow_id, csv_key", [
    ("hydro-coefficients", "query_csv"),
    ("wave-spectra", "spectrum_csv"),
    ("passing-ship", "results_csv"),
])
def test_hydrodynamics_csv_layout(workflow_id, csv_key, layout, tmp_path, monkeypatch):
    from digitalmodel.hydrodynamics.passing_ship import workflow as passing_ship
    from digitalmodel.hydrodynamics.wave_spectrum import workflow as wave_spectra
    from digitalmodel.marine_ops.marine_engineering.hydrodynamic_coefficients import (
        workflow as hydro_coefficients,
    )
    from tests.workflows.hydrodynamics_assertions import assert_hydrodynamics_workflow

    writer = {
        "hydro-coefficients": hydro_coefficients,
        "wave-spectra": wave_spectra,
        "passing-ship": passing_ship,
    }[workflow_id]
    checkout = tmp_path / "checkout"
    checkout.mkdir()
    monkeypatch.setattr(writer, "REPO_ROOT", checkout)
    case_dir = (checkout if layout == "inside" else tmp_path) / "case"
    input_path = _copy_workflow_input(
        Path("examples/workflows") / workflow_id / "input.yml",
        case_dir,
        _INPUT_COMPANIONS.get(workflow_id, ()),
    )
    monkeypatch.chdir(case_dir)
    cfg = yaml.safe_load(input_path.read_text(encoding="utf-8"))
    cfg["_config_dir_path"] = str(input_path.parent)
    cfg = writer.router(cfg)
    summary = cfg[cfg["basename"]]
    assert Path(summary[csv_key]).is_absolute() == (layout == "outside")
    assert_hydrodynamics_workflow(workflow_id, cfg, case_dir)


@pytest.mark.parametrize("layout", ["inside", "outside"])
@pytest.mark.parametrize("workflow_id, csv_key", [
    ("jumper-installation", "cases_csv"),
    ("mooring-fatigue", "results_csv"),
    ("wellpath", "wellpath_csv"),
])
def test_registry_csv_layout(workflow_id, csv_key, layout, tmp_path, monkeypatch):
    from digitalmodel.installation.jumper_installation import workflow as jumper
    from digitalmodel.mooring_fatigue import workflow as fatigue
    from digitalmodel.well.wellpath import workflow as wellpath

    writer = {"jumper-installation": jumper, "mooring-fatigue": fatigue,
              "wellpath": wellpath}[workflow_id]
    checkout = tmp_path / "checkout"
    checkout.mkdir()
    monkeypatch.setattr(writer, "REPO_ROOT", checkout)
    case_dir = (checkout if layout == "inside" else tmp_path) / "case"
    input_path = _copy_workflow_input(
        Path("examples/workflows") / workflow_id / "input.yml", case_dir,
        _INPUT_COMPANIONS.get(workflow_id, ()),
    )
    monkeypatch.chdir(case_dir)
    cfg = yaml.safe_load(input_path.read_text(encoding="utf-8"))
    cfg["_config_dir_path"] = str(input_path.parent)
    cfg = writer.router(cfg)
    summary = cfg[cfg["basename"]]
    if workflow_id == "jumper-installation":
        summary = summary["summary"]
    reported = summary[csv_key]
    assert Path(reported).is_absolute() == (layout == "outside")
    output = case_output_path(reported, writer.REPO_ROOT, case_dir)
    assert not pd.read_csv(output).empty


def test_hydrodynamics_csv_outside_case(tmp_path, monkeypatch):
    from tests.workflows.hydrodynamics_assertions import assert_hydrodynamics_workflow

    case_dir = tmp_path / "case"
    case_dir.mkdir()
    monkeypatch.chdir(case_dir)
    cfg = {"passing_ship": {"results_csv": str(tmp_path / "other-case.csv")}}
    with pytest.raises(AssertionError, match="outside the case directory"):
        assert_hydrodynamics_workflow("passing-ship", cfg, case_dir)


# The two dynacard branches below were strict-xfailed while the shipped
# classifier was the 18-class model fitted to the pre-#1875 card shapes. The
# model has since been retrained on the corrected 20-mode generator set, and
# then retrained again on the 19-feature vector added by dm#1884 (16 Bezerra
# projections + stroke length, load range, card area; model_version 1.0,
# n_classes 20, CV accuracy 0.9942 synthetic-on-synthetic). The xfails are
# gone and every expected value below has been re-derived from the retrained
# pipeline rather than inherited.
#
# That 0.9942 is synthetic-train / synthetic-test and is partly definitional:
# the three added features separate modes whose generators draw stroke from
# non-overlapping ranges. It says nothing about real cards (#1864). The
# assertions below therefore pin only what the pipeline demonstrably computes.
#
# What the retrain did NOT fix, and what the assertions therefore still avoid
# pinning, is documented inline in each branch.


@pytest.mark.usefixtures("unchanged_examples")
def test_mudmat_installation_registered_offline():
    from digitalmodel.workflow_api.runner import run_workflow

    rows = [row for row in _load_registry() if row["id"] == "mudmat-installation"]
    assert len(rows) == 1
    assert rows[0]["runtime"] == "offline"
    assert rows[0]["test"].endswith("::test_workflow_registry[mudmat-installation]")
    run = run_workflow(rows[0]["id"], verify_reproducible=True)
    assert run.status == "ok"
    assert run.determinism["reproducible"]
    assert [f["basename"] for f in run.result["outputs"]] == ["mudmat_installation_summary.json"]


@pytest.mark.usefixtures("unchanged_examples")
def test_mudmat_installation_inline_api_without_defaults():
    from digitalmodel.workflow_api.runner import run_workflow

    cfg = {"basename": "mudmat_installation", "mudmat_installation": {"sweep": "baseline"}}
    run = run_workflow(cfg=cfg, verify_reproducible=True)
    assert run.status == "ok", run.warnings
    assert run.determinism["result_hash"]
    assert run.determinism["reproducible"]
    assert [f["basename"] for f in run.result["outputs"]] == ["mudmat_installation_summary.json"]


def test_mudmat_installation_embedded_without_defaults(tmp_path):
    label = "A-b_" * 16
    cfg = {"basename": "mudmat_installation", "mudmat_installation": {"sweep": "baseline"},
           "meta": {"label": label, "title": "Port / starboard"}}
    result = engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)
    assert "default" not in cfg
    assert result["default"]["log_level"] == "INFO"
    assert result["screening_status"] == "warning"
    assert result["Analysis"]["file_name_for_overwrite"] == f"mudmat_installation_{label}"
    assert (tmp_path / "results" / "mudmat_installation_summary.json").is_file()
    assert not (tmp_path / "logs").exists()


@pytest.mark.parametrize("embed, label", [(False, "A/B"), (True, "Port / starboard")])
def test_mudmat_installation_refuses_filename_before_writing(embed, label, tmp_path):
    cfg = {"basename": "mudmat_installation", "mudmat_installation": {"sweep": "baseline"},
           "default": {"log_level": "INFO"}, "meta": {"label": label}}
    with pytest.raises(ValueError, match=r"meta\.label"):
        engine(cfg=cfg, embed=embed, root_folder=str(tmp_path), log_to_file=not embed)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("key, value", [
    ("hs_m", 4.0), ("hs_m", None), ("hs_m", float("nan")),
    ("depth_m", 500), ("vessel", "Medium CSV"),
])
def test_mudmat_installation_refuses_api_overrides(key, value):
    from digitalmodel.workflow_api.runner import run_workflow

    run = run_workflow("mudmat-installation", params={key: value})
    assert run.status == "error"
    assert key in run.warnings[0]
    assert run.result == {}
    assert run.determinism["result_hash"] is None


@pytest.mark.parametrize("height", [4.0, None, float("nan")])
def test_mudmat_installation_refuses_yaml_overrides(height, tmp_path, monkeypatch):
    monkeypatch.setattr("sys.argv", ["digitalmodel"])
    path = _copy_workflow_input("examples/workflows/mudmat-installation/input.yml", tmp_path)
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    cfg["hs_m"] = height
    path.write_text(yaml.safe_dump(cfg), encoding="utf-8")
    with pytest.raises(ValueError, match="hs_m"):
        engine(inputfile=str(path))
    assert not (path.parent / "results" / "mudmat_installation_summary.json").exists()


@pytest.mark.parametrize("route", ["api", "yaml"])
@pytest.mark.parametrize("key, value", [
    ("default.Constants", {"daf_splash": 1.50}),
    ("default.settings", {"factor_of_safety": 3}),
    ("default.config.overwrite.hs_m", 4.0),
    ("default.config.overwrite.output", {"hs_m": 4.0}),
    ("default.log_level", "INVALID"),
    ("Analysis.hs_m", float("nan")),
    ("Analysis.result_folder", {"hs_m": 4.0}),
    ("meta.daf_splash", 1.50),
    ("meta.label", "A/B"),
    ("meta.label", r"Port\starboard"),
    ("meta.label", "A\x00B"),
    pytest.param("meta.label", "x" * 65, id="meta.label-too-long"),
    ("notes", [{"hs_m": 4.0}]),
    ("file_management", {"flag": False, "hs_m": 4.0}),
])
def test_mudmat_installation_refuses_nested_overrides(route, key, value, tmp_path, monkeypatch):
    from digitalmodel.workflow_api.runner import run_workflow

    monkeypatch.setattr("sys.argv", ["digitalmodel"])
    params = {"default": {"log_level": "INFO"}}
    block = params
    *parents, leaf = key.split(".")
    for parent in parents:
        block = block.setdefault(parent, {})
    block[leaf] = value

    if route == "api":
        monkeypatch.setattr("tempfile.tempdir", str(tmp_path))
        run = run_workflow("mudmat-installation", params=params)
        assert run.status == "error"
        assert key in run.warnings[0]
        assert run.result == {}
        assert run.determinism["result_hash"] is None
    else:
        path = _copy_workflow_input("examples/workflows/mudmat-installation/input.yml", tmp_path)
        cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
        path.write_text(yaml.safe_dump({**cfg, **params}), encoding="utf-8")
        with pytest.raises(ValueError) as exc:
            engine(inputfile=str(path))
        assert key in str(exc.value)
    assert not list(tmp_path.rglob("mudmat_installation_summary.json"))


def test_mudmat_installation_without_configuration(tmp_path):
    cfg = {"basename": "mudmat_installation", "mudmat_installation": {"sweep": "baseline"},
           "Analysis": {"result_folder": str(tmp_path)}}
    result = engine(cfg=cfg, config_flag=False)
    summary = tmp_path / "mudmat_installation_summary.json"
    assert list(tmp_path.iterdir()) == [summary]
    assert result["outputs"]["summary_json"] == str(summary)
    saved = json.loads(summary.read_text(encoding="utf-8"))
    assert saved["screening_status"] == result["screening_status"] == "warning"


@pytest.mark.parametrize("route", ["file", "dict", "adapter"])
def test_mudmat_installation_python_without_argv(route, tmp_path):
    """Run a standalone script with only the checkout's src on PYTHONPATH."""
    path = _copy_workflow_input("examples/workflows/mudmat-installation/input.yml", tmp_path)
    env = os.environ.copy()
    env.pop("PYTEST_CURRENT_TEST", None)
    env["PYTHONPATH"] = str(REPO_ROOT / "src")
    env["MUDMAT_ROUTE"] = route
    script = tmp_path / "check_mudmat.py"
    script.write_text("""
import os
import sys
from pathlib import Path

# An editable environment can add the checkout root through a .pth file.
root = Path(os.environ["PYTHONPATH"]).resolve().parent
sys.path[:] = [p for p in sys.path if Path(p).resolve() != root]
assert not Path.cwd().is_relative_to(root)

import yaml
from digitalmodel.engine import engine

assert len(sys.argv) == 1 and "pytest" not in sys.modules
before = sys.path.copy()
assert root not in map(Path, before)
bytecode = sys.dont_write_bytecode
path = Path("examples/workflows/mudmat-installation/input.yml")
if os.environ["MUDMAT_ROUTE"] == "file":
    result = engine(inputfile=str(path))
elif os.environ["MUDMAT_ROUTE"] == "dict":
    result = engine(cfg=yaml.safe_load(path.read_text()))
else:
    from digitalmodel.installation.mudmat_installation import run_mudmat_installation

    folder = Path("results")
    folder.mkdir()
    cfg = yaml.safe_load(path.read_text())
    cfg["Analysis"] = {"result_folder": folder}
    result = run_mudmat_installation(cfg)
assert result["mudmat_installation"] == {"sweep": "baseline"}
assert result["screening_status"] == "warning"
assert sys.path == before
assert sys.dont_write_bytecode == bytecode
""", encoding="utf-8")
    subprocess.run([sys.executable, script], env=env, cwd=tmp_path, check=True)
    results = (path.parent if route == "file" else tmp_path) / "results"
    summary = results / "mudmat_installation_summary.json"
    assert json.loads(summary.read_text(encoding="utf-8"))["screening_status"] == "warning"
    if route == "file":
        echo = yaml.safe_load((results / "input.yml").read_text(encoding="utf-8"))
        assert echo["mudmat_installation"] == {"sweep": "baseline"}


@pytest.mark.parametrize("key", ["Analysis", "default"])
def test_mudmat_installation_refuses_nested_overrides_without_configuration(key, tmp_path):
    cfg = {"basename": "mudmat_installation", "mudmat_installation": {"sweep": "baseline"},
           "Analysis": {"result_folder": tmp_path}}
    cfg.setdefault(key, {})["Constants"] = {"daf_splash": 1.50}
    with pytest.raises(ValueError, match=rf"{key}\.Constants"):
        engine(cfg=cfg, config_flag=False)
    assert not list(tmp_path.iterdir())


@pytest.mark.usefixtures("unchanged_examples")
def test_mudmat_installation_preserves_baseline_with_metadata():
    from digitalmodel.workflow_api.runner import run_workflow

    params = {
        "default": {"log_level": "WARNING", "config": {"overwrite": {"output": True}}},
        "meta": {"label": "screening", "tags": ["offline", "demo"]},
        "description": "Catalogue comparison",
    }
    baseline = run_workflow("mudmat-installation")
    labelled = run_workflow("mudmat-installation", params=params)
    assert baseline.status == labelled.status == "ok"
    assert baseline.determinism["result_hash"] == labelled.determinism["result_hash"]


@pytest.mark.parametrize("value", [
    True, np.bool_(False), np.int32(4), np.ma.masked, np.ma.masked_all(3),
    float("nan"), None, timedelta(days=1), np.timedelta64(4, "s"),
    datetime(2026, 1, 1), np.datetime64("2026-01-01"), 4j, " ", {"hs_m": 4.0},
])
def test_mudmat_installation_requires_descriptive_metadata(value, tmp_path):
    from digitalmodel.installation.mudmat_installation import run_mudmat_installation

    cfg = {"mudmat_installation": {"sweep": "baseline"},
           "Analysis": {"result_folder": tmp_path}, "meta": {"title": value}}
    with pytest.raises(ValueError, match="meta.title"):
        run_mudmat_installation(cfg)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("height", [
    True, np.bool_(False), np.int32(4), np.ma.masked, np.ma.masked_all(3),
    timedelta(days=1), np.timedelta64(4, "s"), datetime(2026, 1, 1),
    np.datetime64("2026-01-01"), 4j, "four",
])
def test_mudmat_installation_refuses_direct_overrides(height, tmp_path):
    from digitalmodel.installation.mudmat_installation import run_mudmat_installation

    cfg = {"basename": "mudmat_installation", "mudmat_installation": {"sweep": "baseline"},
           "Analysis": {"result_folder": tmp_path}, "hs_m": height}
    with pytest.raises(ValueError, match="hs_m"):
        run_mudmat_installation(cfg)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("options", [
    {}, {"sweep": "custom"}, {"sweep": "baseline", "hs": [2.0]},
    {"sweep": None}, {"sweep": True}, {"sweep": float("nan")},
])
def test_mudmat_installation_refuses_invalid_sweep(options, tmp_path):
    cfg = {"basename": "mudmat_installation", "mudmat_installation": options,
           "Analysis": {"result_folder": str(tmp_path)}}
    with pytest.raises(ValueError, match="sweep"):
        engine(cfg=cfg, config_flag=False)
    assert not list(tmp_path.iterdir())


@pytest.mark.usefixtures("unchanged_examples")
@pytest.mark.parametrize("damage", [
    "missing", "error", "absent status", "absent height", "boolean height",
])
def test_mudmat_installation_refuses_incomplete_results(damage, tmp_path, monkeypatch):
    from digitalmodel.installation.mudmat_installation import _load_demo

    demo, _ = _load_demo()
    sweep = demo.run_parametric_sweep

    def incomplete(*args, **kwargs):
        cases, table = sweep(*args, **kwargs)
        if damage == "missing":
            cases.pop()
        elif damage == "absent status":
            for case in cases:
                case.pop("overall_status")
        elif damage == "absent height":
            for case in cases:
                case.pop("hs_m")
        elif damage == "boolean height":
            cases[0]["hs_m"] = True  # compares equal to the first 1 m wave height
        else:
            cases[-1]["overall_status"] = "ERROR"
        return cases, table

    monkeypatch.setattr(demo, "run_parametric_sweep", incomplete)
    cfg = {"basename": "mudmat_installation", "mudmat_installation": {"sweep": "baseline"},
           "Analysis": {"result_folder": str(tmp_path)}}
    with pytest.raises(ValueError, match="incomplete"):
        engine(cfg=cfg, config_flag=False)
    assert not list(tmp_path.iterdir())


def _workflow_params():
    return [
        pytest.param(workflow, id=workflow["id"])
        for workflow in _load_registry()
    ]


def _without_wiki_settings(monkeypatch, tmp_path):
    """Remove every wiki setting the resolver reads before its checkout walk."""
    monkeypatch.delenv("LLM_WIKI_PATH", raising=False)
    monkeypatch.delenv("DIGITALMODEL_REPO_ROOT", raising=False)
    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "no-config"))


def test_flange_analysis_ignores_host_wiki_config(monkeypatch, tmp_path):
    """A host paths.json naming a wiki without the page must not decide the run.

    ace-linux-1 configures /mnt/ace/ws/llm-wiki, a valid clone that lacks
    asme-sec-viii-div1-app2.md, and the flange case failed there with page_missing.
    """
    host_wiki = tmp_path / "host-wiki"
    (host_wiki / "wikis" / "engineering-standards").mkdir(parents=True)
    host_config = tmp_path / "host-config"
    (host_config / "digitalmodel").mkdir(parents=True)
    (host_config / "digitalmodel" / "paths.json").write_text(
        json.dumps({"wiki_path": str(host_wiki)}), encoding="utf-8")
    monkeypatch.setenv("XDG_CONFIG_HOME", str(host_config))

    workflow = next(item for item in _load_registry() if item["id"] == "flange-analysis")
    run_dir = tmp_path / "run"
    run_dir.mkdir()
    test_workflow_registry(workflow, monkeypatch, run_dir)


@pytest.fixture(scope="module")
def unchanged_examples():
    examples = REPO_ROOT / "examples"
    before = example_snapshot(examples)
    yield
    assert_snapshot_unchanged(before, example_snapshot(examples))


@pytest.mark.usefixtures("unchanged_examples")
@pytest.mark.parametrize("workflow", _workflow_params())
def test_workflow_registry(workflow, monkeypatch, tmp_path):
    if workflow.get("runtime", "offline") != "offline":
        pytest.skip(f"{workflow['id']} requires runtime={workflow['runtime']}")

    if workflow["id"] == "flange-analysis":
        # Resolve from this checkout's committed pages with no wiki settings at all.
        # The host's paths.json is hidden as well: it outranks the checkout walk, and
        # on ace-linux-1 it names a wiki without the ASME VIII App 2 page.
        _without_wiki_settings(monkeypatch, tmp_path)
    elif workflow["id"] == "fpso-spread-mooring":
        # The ABS strength-factor citation resolves from the committed test pages.
        monkeypatch.setenv("LLM_WIKI_PATH", str(REPO_ROOT / "tests/citations/fixtures"))
    elif workflow["id"] in {"hull-wastage-screen", "mudmat-installation"}:
        # The registry supplies its own input, independent of the caller's CLI flags.
        monkeypatch.setattr("sys.argv", ["digitalmodel"])

    output_root = tmp_path
    writer_root = REPO_ROOT
    input_path = _copy_workflow_input(
        workflow["input"], output_root, _INPUT_COMPANIONS.get(workflow["id"], ())
    )
    monkeypatch.chdir(output_root)
    # These workflows resolve paths against the checkout independently of cwd.
    if workflow["basename"] == "parametric_run":
        from digitalmodel.workflows import parametric_run

        monkeypatch.setattr(parametric_run, "REPO_ROOT", output_root)
        writer_root = output_root
    elif workflow["id"] == "fpso-mooring-full":
        from digitalmodel.marine_ops.marine_engineering.mooring_analysis import (
            fpso_full_output,
        )

        monkeypatch.setattr(fpso_full_output, "REPO_ROOT", output_root)
        writer_root = output_root
    elif workflow["id"] == "wall-thickness-quickcheck":
        from digitalmodel.structural import wall_thickness_quickcheck

        # The adapter imports both example scripts. Keep their bytecode in the case.
        monkeypatch.setattr(wall_thickness_quickcheck, "_repo_root", lambda: output_root)
    if workflow["id"] == "fowt-mooring":
        (tmp_path / "wikis").mkdir()
        monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
        # Detach and close file streams before the engine replaces its handlers.
        for handler in list(logging.root.handlers):
            if isinstance(handler, logging.FileHandler):
                logging.root.removeHandler(handler)
                handler.close()
        with pytest.raises(CitationResolutionError) as exc_info:
            engine(inputfile=str(input_path))
        assert exc_info.value.code_id == "DNV-ST-0359"
        assert exc_info.value.reason == "page_missing"

        page = tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
        page.parent.mkdir(parents=True)
        page.write_text(
            "---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n",
            encoding="utf-8",
            newline="\n",
        )
        cfg = engine(inputfile=str(input_path))
        citations = cfg["fowt_mooring"]["result"]["citations"]
        assert len(citations) == 1
        assert citations[0]["code_id"] == "DNV-ST-0359"
    elif workflow["id"] == "pipeline-corroded-defect-screen":
        example = (REPO_ROOT / workflow["input"]).parent
        before = example_snapshot(example)
        cfg = engine(inputfile=str(input_path))
        assert example_snapshot(example) == before
    else:
        cfg = engine(inputfile=str(input_path))

    assert isinstance(cfg, dict)
    assert cfg["basename"] == workflow["basename"]

    for key in ("analysis_root_folder", "result_folder", "log_folder"):
        case_output_path(cfg["Analysis"][key], output_root, output_root)
    for output in workflow["outputs"]:
        assert case_output_path(output, output_root, output_root).exists()

    if workflow["id"] in {"riser-screening", "riser-screening-f201"}:
        result = cfg["riser_screening"]["result"]
        f201 = workflow["id"] == "riser-screening-f201"
        assert result["code"] == ("DNV-ST-F201" if f201 else "API-STD-2RD")
        assert len(result["cases"]) == 4
        assert result["governing_case"] == "survival_1000yr"
        # F201 survival containment, t1 = 0.022225 x 0.875 - 0.003 = 0.016447 m
        # (#4277 item 2); f_cb = min(0.96 x 552, 0.96 x 621 / 1.15) = 518.4 MPa;
        # p_b = 2 t1/(D - t1) x 2/sqrt(3) x f_cb = 38.0887 MPa;
        # u = 26 MPa / (38.0887 / (1.15 x 1.138)) = 0.89334, above combined 0.87458.
        # STD 2RD survival combined (Method 1), p_b on t_min = 0.022225 - 0.003
        # = 0.019225 m (#8922): p_b = 0.45 x 1173 MPa x ln(0.5334/0.49495)
        # = 39.4910 MPa; F_d_corr = sqrt(0.80^2 - (26/39.4910)^2) = 0.454466;
        # T_y = 19.7015 MN and M_y = 2.51773 MN m on the nominal wall;
        # u = (4.6/19.7015 + 1.25/2.51773) / 0.454466 = 1.60620
        # (1.29133 on the nominal wall before #8922).
        assert result["governing_check"] == ("pressure_containment" if f201 else "combined")
        assert result["max_utilisation"] == pytest.approx(
            0.8933401780337311 if f201 else 1.6061984560411309, rel=1e-12)
        assert result["screening_status"] == ("pass" if f201 else "fail")
        assert cfg["screening_status"] == result["overall_status"].lower() == result["screening_status"]
        assert [row["max_utilisation"] for row in result["cases"]] == sorted(
            (row["max_utilisation"] for row in result["cases"]), reverse=True)
        checks = {"pressure_containment", "combined"} if f201 else {"burst", "collapse", "combined"}
        assert all(set(row["checks"]) == checks for row in result["cases"])
        saved = next(path for path in workflow["outputs"] if path.endswith("_results.json"))
        assert json.loads((output_root / saved).read_text()) == result
        assert result["input_echo"]["code"] == result["code"]
        assert result["provenance"]["sources"][0]["identifier"] == "input.yml"
    elif workflow["id"] == "catenary":
        assert cfg["S"] == pytest.approx(173.2050808)
        assert cfg["X"] == pytest.approx(131.6957897)
        assert cfg["BendRadius"] == pytest.approx(100.0)
    elif workflow["id"] == "pipe-capacity":
        result = cfg["pipe_capacity"]["Outer_Pipe"]["internal_pressure"][
            "API STD 2RD-2013 Section 5"
        ]
        assert result["Design_WT_Max_Pressure"]["Zero Corrosion Allowance"] == (
            pytest.approx(3149.178164)
        )
        assert result["minimum_thickness"]["With Corrosion Allowance"] == (
            pytest.approx(0.358704)
        )
        assert result["thickness"]["With Corrosion Allowance"] == pytest.approx(0.375)
    elif workflow["id"] == "weld-fatigue-quickcheck":
        result = cfg["weld_fatigue"]["result"]
        # DNV-RP-C203 Table 2-2, class F with CP above 1e6 cycles: m = 5, log a = 15.091;
        # thickness factor (40/25)^0.25. D = 25 x (1e5/N(28 MPa) + 1e6/N(16 MPa)).
        factor = (40.0 / 25.0) ** 0.25
        allowable = [10**15.091 / (s * factor) ** 5 for s in (28.0, 16.0)]
        damage = 25.0 * (1.0e5 / allowable[0] + 1.0e6 / allowable[1])
        assert result["total_damage"] == pytest.approx(damage, rel=1e-9)
        assert result["pass_fail"] == "PASS"
        assert cfg["screening_status"] == "pass"
    elif workflow["id"] == "fatigue-analysis":
        damage = cfg["fatigue_analysis"]["damage"]
        # Miner sum: 500000/460740.162 + 2000000/2087133.789
        # + 5000000/37062751.274 = 2.178368642.
        assert damage == pytest.approx(2.178368642)
        assert damage > 1.0
    elif workflow["id"] == "jumper-installation":
        summary = cfg["jumper_installation"]["summary"]
        results_path = Path(summary["cases_csv"])
        summary_path = Path(summary["summary_json"])
        results_path = case_output_path(results_path, writer_root, output_root)
        summary_path = case_output_path(summary_path, writer_root, output_root)

        cases = pd.read_csv(results_path)
        summary_json = yaml.safe_load(summary_path.read_text(encoding="utf-8"))

        assert summary["screening_status"] in {"pass", "fail"}
        assert summary["screening_status"] == "pass"
        # The offshore lift factor (N001 Table 16-1) puts lift-off above the 1.30 splash zone.
        assert summary["governing_phase"] == "lift_off"
        assert summary["max_utilisation"] == pytest.approx(
            cases["max_utilisation"].max()
        )
        assert len(cases) == 3
        assert cases["hs_m"].tolist() == [1.0, 2.0, 3.0]
        assert cases["max_utilisation"].is_monotonic_increasing
        assert set(cases["governing_phase"]) == {"lift_off"}
        assert summary_json["summary"]["screening_status"] == "pass"
        assert summary_json["summary"]["governing_phase"] == "lift_off"
    elif workflow["id"] == "mooring-fatigue":
        summary = cfg["mooring_fatigue"]
        results_path = Path(summary["results_csv"])
        summary_path = Path(summary["summary_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        summary_path = case_output_path(summary_path, writer_root, output_root)

        results = pd.read_csv(results_path)
        line_summary = pd.read_csv(summary_path)

        assert summary["governing_line"] == "chain-01"
        # Hand check, sum of n S^3 / 6.0e10 or n R^3 / 316 over the chain bins.
        standard, damage = {
            1: ("DNVGL-OS-E301", 0.12258), 2: ("API RP 2SK", 0.17059),
        }[workflow["version"]]
        assert summary["sn_curve"]["standard"] == standard
        assert summary["governing_damage"] == pytest.approx(damage, rel=1e-3)
        assert summary["warnings"] == []
        assert summary["governing_fatigue_life_years"] == pytest.approx(
            summary["design_life_years"] / summary["governing_damage"]
        )
        assert summary["governing_dff_margin"] == pytest.approx(
            summary["governing_fatigue_life_years"]
            / (summary["design_life_years"] * summary["dff"])
        )
        assert len(results) == 6
        assert set(line_summary["line_id"]) == {"chain-01", "wire-01"}
        assert (results["damage"] > 0.0).all()
        for _, line in results.groupby("line_id"):
            load = line["stress_range_MPa"].fillna(line["tension_ratio"])
            assert (load > 0.0).all()
            assert line.loc[load.sort_values().index, "allowable_cycles"].is_monotonic_decreasing
    elif workflow["id"] == "riser-fatigue":
        summary = cfg["riser_fatigue"]
        results_path = Path(summary["results_csv"])
        summary_path = Path(summary["summary_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        summary_path = case_output_path(summary_path, writer_root, output_root)

        results = pd.read_csv(results_path)
        seg_summary = pd.read_csv(summary_path)

        assert summary["governing_segment"] == "TDZ-sandwave"
        assert 0.0 < summary["governing_damage"] < 1.0
        assert summary["governing_wave_damage"] > 0.0
        assert summary["governing_viv_damage"] > 0.0
        assert summary["governing_damage"] == pytest.approx(
            summary["governing_wave_damage"] + summary["governing_viv_damage"]
        )
        assert summary["governing_fatigue_life_years"] == pytest.approx(
            summary["design_life_years"] / summary["governing_damage"]
        )
        assert summary["screening_status"] == (
            "pass" if summary["governing_dff_margin"] >= 1.0 else "fail"
        )
        assert set(seg_summary["segment_id"]) == {"TDZ-sandwave", "hangoff"}
        assert set(results["contribution"]) == {"wave", "viv"}
        assert (results["stress_range_MPa"] > 0.0).all()
    elif workflow["id"] == "riser-viv-screening":
        summary = cfg["viv_screening"]
        results_path = Path(summary["results_csv"])
        summary_path = Path(summary["summary_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        summary_path = case_output_path(summary_path, writer_root, output_root)
        results = pd.read_csv(results_path)
        totals = pd.read_csv(summary_path)
        assert summary["screening_status"] == "fail"
        assert summary["lock_in_modes"] == [1, 2]
        assert summary["critical_mode"] == 1
        assert 4.0 <= summary["critical_vr"] <= 5.12
        rate = summary["screening_damage_rate_per_year"]
        assert rate > 0
        # Unrounded A/D in the damage path (#3283 V03).
        assert rate == pytest.approx(0.08348797780543514)
        assert summary["screening_life_years"] == pytest.approx(1 / rate)
        assert set(results.columns) == {
            "mode", "f_n_Hz", "Vr_lo", "Vr_hi", "governing_Vr", "reynolds",
            "strouhal", "Ks", "cf_lock_in", "il_lock_in", "A_over_D",
            "stress_range_MPa", "cycles_per_year", "damage_per_year",
        }
        assert {"screening_status", "cf_lock_in_count", "il_lock_in_count",
                "il_lock_in_unassessed",
                "screening_damage_rate_per_year", "screening_life_years",
                "dff_margin"} <= set(totals.columns)
        assert summary["il_lock_in_unassessed"] is True
        assert bool(totals.iloc[0]["il_lock_in_unassessed"]) is True
        inertia = math.pi * (0.2731**4 - 0.2287**4) / 64
        frequency = math.pi / (2 * 60**2) * math.sqrt(2.07e11 * inertia / 180)
        assert results.iloc[0]["f_n_Hz"] == pytest.approx(frequency)
        assert "DNV-RP-C205" in summary["standard"]
        assert summary["provenance"]["validated_path"] == "screening"
    elif workflow["id"] in {
        "mooring-fatigue-atlas-query",
        "synthetic-rope-atlas-query",
        "spectral-fatigue-atlas-query",
    }:
        result = cfg["parametric_query"]["result"]
        # in-range query returns an interpolated screening estimate, not a verdict
        assert result["in_range"] is True
        assert result["response"] == "fatigue_life_years"
        assert result["value"] > 0.0
        assert result["screening_status"] in {"pass", "fail"}
        lo, hi = result["confidence"]["band"]
        assert lo <= result["value"] <= hi
        assert "screening estimate" in result["disclaimer"].lower()
        assert result["provenance"]["atlas_id"]
        if workflow["id"] == "spectral-fatigue-atlas-query":
            # JONSWAP Hs 3.5 m, Tp 11 s, gamma 3.3, cut off at 2 rad/s, 20 MPa/m:
            # m0 = (20 x 3.5 / 4)^2 = 306.25 MPa^2. Dirlik with DNV-RP-C203
            # curve D in air (m = 3, log10 a = 12.164) gives 0.37491 per year.
            assert result["value"] == pytest.approx(1.0 / 0.37491, rel=1e-3)
    elif workflow["id"] == "code-check-atlas-query":
        result = cfg["parametric_query"]["result"]
        # boundary class: interpolated utilisation + derived verdict
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["value"] > 0.0
        assert result["screening_status"] in {"pass", "fail"}
        lo, hi = result["confidence"]["band"]
        # in-range answers must NOT straddle the code limit (else they escalate)
        assert not (lo < 1.0 < hi)
    elif workflow["id"] == "rao-atlas-query":
        result = cfg["parametric_query"]["result"]
        # linear class: direct interpolated response
        assert result["in_range"] is True
        assert result["response"] == "heave_m"
        assert result["value"] > 0.0
        lo, hi = result["confidence"]["band"]
        assert lo <= result["value"] <= hi
    elif workflow["id"] == "fpso-mooring-atlas-query":
        result = cfg["parametric_query"]["result"]
        # value class: interpolated max line tension
        assert result["in_range"] is True
        assert result["response"] == "max_line_tension_N"
        assert result["value"] > 0.0
        lo, hi = result["confidence"]["band"]
        assert lo <= result["value"] <= hi
    elif workflow["id"] == "viv-atlas-query":
        result = cfg["parametric_query"]["result"]
        # value class: interpolated in-line VIV safety factor
        assert result["in_range"] is True
        assert result["response"] == "safety_factor_inline"
        assert result["value"] > 0.0
        lo, hi = result["confidence"]["band"]
        assert lo <= result["value"] <= hi
    elif workflow["id"] == "diffraction-library-query":
        result = cfg["parametric_query"]["result"]
        # licensed-solver sparse library: covered case interpolates within
        assert result["in_range"] is True
        assert result["response"] == "heave_rao_m_per_m"
        assert result["value"] > 0.0
        # #2118: the library has no held-out validation, so no band is given.
        assert result["validation_available"] is False
        assert result["confidence"]["band"] is None
    elif workflow["id"] == "orcaflex-library-query":
        result = cfg["parametric_query"]["result"]
        # licensed-solver sparse library: covered load case interpolates heading
        assert result["in_range"] is True
        assert result["response"] == "max_effective_tension_N"
        assert result["value"] > 0.0
        # #2118: the library has no held-out validation, so no band is given.
        assert result["validation_available"] is False
        assert result["confidence"]["band"] is None
    elif workflow["id"] == "drilling-riser-envelope-library-query":
        result = cfg["parametric_query"]["result"]
        # licensed-solver sparse library: covered operating mode interpolates
        # offset x current x Hs x Tp; the DAF is a dimensionless multiplier >= 1.
        assert result["in_range"] is True
        assert result["response"] == "von_mises_daf"
        assert result["value"] >= 1.0
        # #2118: the library has no held-out validation, so no band is given.
        assert result["validation_available"] is False
        assert result["confidence"]["band"] is None
        # the STUB must self-identify at the query surface (#1346 governance fix)
        assert result["provenance"]["solver"]["licensed"] is False
        assert result["provenance"]["solver"]["version"] == "STUB"
    elif workflow["id"] == "drilling-riser-operability-query":
        result = cfg["parametric_query"]["result"]
        # exact operability node-cache (#1283): governing utilisation thresholded at
        # 1.0; the example point is operable (a clean pass, not a boundary escalation).
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["value"] > 0.0
        assert result["screening_status"] in {"pass", "fail"}
        lo, hi = result["confidence"]["band"]
        assert lo <= result["value"] <= hi
        assert result["provenance"]["atlas_id"]
    elif workflow["id"] == "free-span-atlas-query":
        result = cfg["parametric_query"]["result"]
        # boundary class: utilisation predicted directly
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["value"] > 0.0
        assert result["screening_status"] in {"pass", "fail"}
        lo, hi = result["confidence"]["band"]
        assert not (lo < 1.0 < hi)
    elif workflow["id"] in {"pile-capacity-atlas-query", "anchor-capacity-atlas-query"}:
        result = cfg["parametric_query"]["result"]
        # capacity-demand class: atlas predicts capacity, load case applied here
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["capacity_kN"] > 0.0
        assert result["screening_status"] in {"pass", "fail"}
        lo, hi = result["confidence"]["band"]
        assert not (lo < 1.0 < hi)
        if workflow["id"] == "pile-capacity-atlas-query":
            # API RP 2GEO Sec. 8.1.3: psi = 60/150 = 0.4, alpha = 0.5 psi^-0.5
            # = 0.7906, f = 47.43 kPa; Q = 47.43 x pi x 30 + 9 x 60 x pi/4
            # = 4470.6 + 424.1 = 4894.7 kN; 2000 / (4894.7 / 2) = 0.8172.
            assert result["capacity_kN"] == pytest.approx(4894.68, abs=0.01)
            assert result["value"] == pytest.approx(0.8172, abs=1e-4)
    elif workflow["id"] == "synthetic-rope-mooring-fatigue":
        summary = cfg["synthetic_rope_mooring_fatigue"]
        results_path = Path(summary["results_csv"])
        summary_path = Path(summary["summary_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        summary_path = case_output_path(summary_path, writer_root, output_root)
        results = pd.read_csv(results_path)
        line_summary = pd.read_csv(summary_path)

        assert cfg["screening_status"] in {"pass", "fail"}
        assert cfg["screening_status"] == summary["screening_status"]
        assert summary["screening_status"] == "fail"
        assert summary["governing_mechanism"] == "creep"
        assert summary["governing_line"] == "polyester-02"
        assert set(line_summary["line_id"]) == {"polyester-01", "polyester-02"}
        assert (results["damage"] > 0.0).all()
        assert (results["normalised_range"] > 0.0).all()
        assert (results["allowable_cycles"] > 0.0).all()
        by_line = {row["line_id"]: row for _, row in line_summary.iterrows()}
        assert bool(by_line["polyester-01"]["passes"]) is True
        assert bool(by_line["polyester-02"]["passes"]) is False
        assert by_line["polyester-02"]["governing_mechanism"] == "creep"
        # steeper range -> fewer allowable cycles (monotonic T-N). Checked
        # per-line: the mean-load knockdown makes a_eff line-specific, so the
        # T-N curve is only monotonic within a single line, not across lines.
        for _, group in results.groupby("line_id"):
            assert group.sort_values("normalised_range")[
                "allowable_cycles"
            ].is_monotonic_decreasing
    elif workflow["id"] == "spectral-fatigue":
        summary = cfg["spectral_fatigue"]
        results_path = Path(summary["results_csv"])
        summary_path = Path(summary["summary_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        summary_path = case_output_path(summary_path, writer_root, output_root)
        results = pd.read_csv(results_path)
        location_summary = pd.read_csv(summary_path)

        assert cfg["screening_status"] == summary["screening_status"]
        assert summary["screening_status"] == "fail"  # splash zone fails
        assert summary["method"] == "dirlik"
        assert summary["governing_location"] == "riser-splash-zone"
        assert set(location_summary["location_id"]) == {
            "riser-splash-zone",
            "riser-keel-joint",
        }
        by_loc = {row["location_id"]: row for _, row in location_summary.iterrows()}
        assert bool(by_loc["riser-splash-zone"]["passes"]) is False
        # #4275 item 1: the PSD helper now returns angular moments, so the
        # cycle rate is no longer 2*pi too low. With the unchanged example
        # input, keel-joint annual damage goes from 0.0022555 to 0.0142245
        # (ratio 6.306, about 2*pi times the item-2 Dirlik change), and life
        # from 443.4 to 70.3 years against the required 25 * DFF 3 = 75 years.
        # The earlier pass came from the understated rate.
        assert bool(by_loc["riser-keel-joint"]["passes"]) is False
        assert by_loc["riser-keel-joint"]["fatigue_life_years"] == pytest.approx(
            70.3, abs=0.05
        )
        # life = 1 / accumulated annual damage; governing = smallest margin
        for _, row in location_summary.iterrows():
            assert row["fatigue_life_years"] == pytest.approx(
                1.0 / row["annual_damage"]
            )
        assert summary["governing_margin"] == pytest.approx(
            location_summary["margin"].min()
        )
        # multi-sea-state weighting: splash zone has 2 states, keel 1; each
        # weighted contribution = full damage * occurrence fraction.
        assert (results["damage_per_year_full"] > 0.0).all()
        assert len(results[results["location_id"] == "riser-splash-zone"]) == 2
        for _, row in results.iterrows():
            assert row["damage_per_year_weighted"] == pytest.approx(
                row["damage_per_year_full"] * row["occurrence_fraction"]
            )
    elif workflow["id"] == "rao-spectral-fatigue":
        summary = cfg["rao_spectral_fatigue"]
        # the RAO -> stress-PSD transfer is recorded on the result
        assert (
            summary["wave_to_stress_transfer"] == "S_stress(f) = |H(f)|**2 * S_wave(f)"
        )
        summary_path = Path(summary["summary_csv"])
        summary_path = case_output_path(summary_path, writer_root, output_root)
        location_summary = pd.read_csv(summary_path)

        assert cfg["screening_status"] == summary["screening_status"]
        assert summary["screening_status"] == "fail"  # splash zone fails
        assert summary["method"] == "dirlik"
        assert summary["governing_location"] == "riser-splash-zone"
        assert set(location_summary["location_id"]) == {
            "riser-splash-zone",
            "riser-keel-joint",
        }
        by_loc = {row["location_id"]: row for _, row in location_summary.iterrows()}
        assert bool(by_loc["riser-splash-zone"]["passes"]) is False
        assert bool(by_loc["riser-keel-joint"]["passes"]) is True
        for _, row in location_summary.iterrows():
            assert row["fatigue_life_years"] == pytest.approx(
                1.0 / row["annual_damage"]
            )
        assert summary["governing_margin"] == pytest.approx(
            location_summary["margin"].min()
        )
    elif workflow["id"] == "vessel-seakeeping":
        summary = cfg["vessel_seakeeping"]
        assert summary["response_transfer"] == "S_response(w) = |RAO(w)|^2 * S_wave(w)"
        summary_path = Path(summary["summary_csv"])
        summary_path = case_output_path(summary_path, writer_root, output_root)
        dof_summary = pd.read_csv(summary_path)

        assert cfg["screening_status"] == summary["screening_status"]
        assert summary["screening_status"] == "fail"  # roll resonance fails operability
        assert summary["governing_dof"] == "roll"
        assert set(dof_summary["dof"]) == {"heave", "roll", "pitch"}
        by_dof = {row["dof"]: row for _, row in dof_summary.iterrows()}
        assert bool(by_dof["heave"]["passes"]) is True
        assert bool(by_dof["pitch"]["passes"]) is True
        assert bool(by_dof["roll"]["passes"]) is False
        # governing DOF carries the lowest operability percentage
        assert summary["governing_operability_pct"] == pytest.approx(
            dof_summary["operability_pct"].min()
        )
        # operability percentage is bounded [0, 100]
        for _, row in dof_summary.iterrows():
            assert 0.0 <= row["operability_pct"] <= 100.0
    elif workflow["id"] == "time-series":
        fft_path = Path(cfg["time_series"]["csv"]["signal_fft"])
        fft = pd.read_csv(fft_path)
        dominant = fft.sort_values("power", ascending=False).iloc[0]
        assert dominant["fft_freq"] == pytest.approx(0.20)
        assert dominant["power"] > 250000.0
    elif workflow["id"] == "viv-analysis":
        result_dir = Path(cfg["Analysis"]["result_folder"])
        natural = pd.read_csv(result_dir / "input_natural_frequencies.csv")
        shedding = pd.read_csv(result_dir / "input_vs_frequencies.csv")
        safety = pd.read_csv(result_dir / "input_safety_factors.csv")

        # Hand calculation: E=30e6 psi, I=361.5439319 in^4, L=720 in,
        # w=5.589872732 lb/in, w_a=.03721*pi*12.75^2/4=4.750834711 lb/in.
        # C205 (2010) effective mass / App. D; f=pi/(2 L^2)*sqrt(EIg/(w+w_a)).
        assert natural.loc[0, "mode 1"] == pytest.approx(1.9290322268, abs=1e-9)
        assert shedding.loc[0, "shredding_frequency_inline"] == pytest.approx(1.1294117647, abs=1e-9)
        assert shedding.loc[0, "shredding_frequency_crossflow"] == pytest.approx(.56470588235, abs=1e-9)
        assert pd.isna(shedding.loc[0, "KC"])
        assert safety.loc[0, "safety_factor_inline"] == pytest.approx(1.70799728415, abs=1e-9)
        assert safety.loc[0, "safety_factor_crossflow"] == pytest.approx(3.4159945683, abs=1e-9)
    elif workflow["id"] == "viv-parametric":
        cases = cfg["parametric_run"]["cases"]
        manifest = pd.read_csv(
            output_root / "examples/workflows/viv-parametric/results/cases.csv"
        )
        case_0 = yaml.safe_load(
            (
                output_root / "examples/workflows/viv-parametric/results/case_0.yml"
            ).read_text(encoding="utf-8")
        )

        assert len(cases) == 6
        assert manifest["status"].tolist() == ["completed"] * 6
        assert case_0["basename"] == "viv_analysis"
        assert case_0["pipeline"]["span_length"][0] == pytest.approx(40.0)
        assert case_0["pipeline"]["crossection"][0]["Design_WT"] == pytest.approx(0.5)
    elif workflow["id"] == "stress-strain":
        summary = cfg["stress_strain"]
        curve = pd.read_csv(case_output_path(summary["curve_csv"], writer_root, output_root))

        assert summary["points"] == 21
        assert summary["elastic_modulus"] == pytest.approx(207000.0)
        assert summary["yield_strength"] == pytest.approx(448.0)
        assert len(curve) == 21
        assert curve["stress"].iloc[0] == pytest.approx(0.0, abs=1.0e-6)
        assert curve["stress"].iloc[-1] > curve["stress"].iloc[1]
        assert curve["stress"].is_monotonic_increasing
    elif workflow["id"] == "compare-tool":
        summary = cfg["compare_tool"]
        comparison_path = Path(summary["comparison_csv"])
        comparison_path = case_output_path(comparison_path, writer_root, output_root)
        comparison = pd.read_csv(comparison_path)
        row_x2 = comparison.loc[comparison["x"] == 2].iloc[0]

        assert summary["n_sources"] == 2
        assert summary["n_rows"] == 6
        assert len(comparison) == 6
        assert row_x2["run_b_minus_run_a"] == pytest.approx(3.0)
        assert row_x2["run_b_ratio"] == pytest.approx(1.1)
    elif workflow["id"] in {
        "api-rp-2rd-riser",
        "dnv-os-f201-riser",
        "api-2sk-mooring",
    }:
        expected_codes = {
            "api-rp-2rd-riser": "API_RP_2RD",
            "dnv-os-f201-riser": "DNV_OS_F201",
            "api-2sk-mooring": "API_RP_2SK",
        }
        summary = cfg["code_check"]
        results_path = Path(summary["results_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        results = pd.read_csv(results_path)

        assert summary["code"] == expected_codes[workflow["id"]]
        assert summary["governing_utilisation"] > 0.0
        assert math.isfinite(summary["governing_utilisation"])
        assert summary["governing_utilisation"] == pytest.approx(
            results["utilisation"].max()
        )
        assert (results["code"] == expected_codes[workflow["id"]]).all()
        assert (results["utilisation"] > 0.0).all()
        assert results["utilisation"].map(math.isfinite).all()
    elif workflow["id"] == "pipe-ovality":
        summary = cfg["pipe_ovality"]
        results_path = Path(summary["results_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        results = pd.read_csv(results_path)
        expected_out_of_roundness = (325.0 - 322.7) / 323.85

        assert summary["out_of_roundness"] == pytest.approx(expected_out_of_roundness)
        assert summary["ovality_percent"] == pytest.approx(
            expected_out_of_roundness * 100.0
        )
        assert summary["passes"] is True
        assert results.loc[0, "out_of_roundness"] == pytest.approx(
            expected_out_of_roundness
        )
        assert bool(results.loc[0, "passes"]) is True
    elif workflow["id"] == "wave-spectrum":
        summary = cfg["wave_spectrum"]
        results_path = Path(summary["spectrum_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        spectrum = pd.read_csv(results_path)
        omega_p = 2.0 * math.pi / summary["Tp"]

        assert summary["spectrum"] == "jonswap"
        assert summary["Hs_input"] == pytest.approx(3.0)
        assert summary["Hs_check"] == pytest.approx(3.0, rel=0.05)
        assert summary["peak_frequency"] == pytest.approx(omega_p, abs=0.02)
        assert len(spectrum) == 181
        assert (spectrum["S"] >= 0.0).all()
    elif workflow["id"] == "response-spectrum":
        summary = cfg["response_spectrum"]["summary"]
        results_path = Path(cfg["response_spectrum"]["timeseries_csv"])
        report_path = Path(cfg["response_spectrum"]["report_html"])
        results_path = case_output_path(results_path, writer_root, output_root)
        report_path = case_output_path(report_path, writer_root, output_root)
        timeseries = pd.read_csv(results_path)

        assert cfg["screening_status"] == "not_evaluated"  # no acceptance criterion (PRO-122)
        assert cfg["response_spectrum"]["method"] == "kinematic_cumtrapz"
        assert summary["npts"] == 1560
        assert summary["dt_s"] == pytest.approx(0.02)
        assert summary["pga_g"] == pytest.approx(0.31882, rel=1.0e-4)
        assert len(timeseries) == 1560
        assert {"velocity_m_s", "displacement_m"}.issubset(timeseries.columns)
        html = report_path.read_text(encoding="utf-8")
        assert "Data provenance" in html
        assert "Kinematic acceleration integration" in html
        assert html.find("<script") >= 0
        assert html.find("cdn.plot") == -1
    elif workflow["id"] == "rao-tabulation":
        summary = cfg["rao_tabulation"]
        results_path = Path(summary["rao_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        results = pd.read_csv(results_path)

        assert summary["n_query_points"] == 3
        assert summary["dofs"] == ["surge", "sway", "heave", "roll", "pitch", "yaw"]
        assert summary["peak_heave_amplitude"] == pytest.approx(1.02)
        assert summary["peak_heave_period_s"] == pytest.approx(18.0)
        assert summary["peak_heave_heading_deg"] == pytest.approx(0.0)
        assert len(results) == 3
        assert (results["heave"] > 0.0).all()
        assert results["heave"].map(math.isfinite).all()

        interpolated_heave = results.loc[0, "heave"]
        assert interpolated_heave == pytest.approx(0.575)
        assert 0.30 < interpolated_heave < 0.75
    elif workflow["id"] == "von-mises":
        summary = cfg["von_mises"]
        results_path = Path(summary["results_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        element_results = pd.read_csv(results_path)

        assert summary["status"] == "completed"
        assert summary["max_stress"] > 0.0
        assert math.isfinite(summary["max_stress"])
        assert summary["min_safety_factor"] > 0.0
        assert summary["min_safety_factor"] == pytest.approx(
            summary["yield_strength"] / summary["max_stress"]
        )
        assert summary["n_critical"] == 0
        assert len(element_results) == summary["num_elements"]
        assert (element_results["von_mises_stress"] > 0.0).all()
        assert (element_results["safety_factor"] > 0.0).all()
    elif workflow["id"] == "elastic-buckling":
        summary = cfg["elastic_buckling"]
        results_path = Path(summary["results_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        mode_results = pd.read_csv(results_path)

        assert summary["status"] == "completed"
        assert summary["first_critical_load"] > 0.0
        assert math.isfinite(summary["first_critical_load"])
        assert summary["num_modes"] >= 2
        assert len(mode_results) == summary["num_modes"]
        assert mode_results["critical_load"].iloc[0] == pytest.approx(
            summary["first_critical_load"]
        )
        assert (
            mode_results["critical_load"].iloc[1]
            > mode_results["critical_load"].iloc[0]
        )
        assert not math.isclose(
            mode_results["critical_load"].iloc[0],
            mode_results["critical_load"].iloc[1],
        )
        assert summary["first_critical_load"] == pytest.approx(
            summary["euler_reference_load"],
            rel=0.05,
        )
    elif workflow["id"] == "stress-strain-parametric":
        cases = cfg["parametric_run"]["cases"]
        manifest = pd.read_csv(
            output_root / "examples/workflows/stress-strain-parametric/results/cases.csv"
        )
        case_0 = yaml.safe_load(
            (
                output_root
                / "examples/workflows/stress-strain-parametric/results/case_0.yml"
            ).read_text(encoding="utf-8")
        )
        case_2 = yaml.safe_load(
            (
                output_root
                / "examples/workflows/stress-strain-parametric/results/case_2.yml"
            ).read_text(encoding="utf-8")
        )
        low_yield = pd.read_csv(
            output_root / "examples/workflows/stress-strain-parametric/results/"
            "results/case_0_stress_strain.csv"
        )
        high_yield = pd.read_csv(
            output_root / "examples/workflows/stress-strain-parametric/results/"
            "results/case_2_stress_strain.csv"
        )

        assert len(cases) == 3
        assert manifest["status"].tolist() == ["completed"] * 3
        assert case_0["basename"] == "stress_strain"
        assert case_0["stress_strain"]["material"]["yield_strength"] == pytest.approx(
            359.0
        )
        assert case_2["stress_strain"]["material"]["yield_strength"] == pytest.approx(
            552.0
        )
        assert high_yield["stress"].iloc[-1] > low_yield["stress"].iloc[-1]
    elif workflow["id"] == "riser-stackup":
        summary = cfg["riser_stackup"]
        profile_path = Path(summary["profile_csv"])
        profile_path = case_output_path(profile_path, writer_root, output_root)
        profile = pd.read_csv(profile_path)

        assert summary["top_tension_required_kn"] > 0
        assert summary["top_tension_required_kn"] >= summary["submerged_weight_kn"]
        assert summary["wall_thickness_required_mm"] > 0
        assert summary["points"] == 5
        assert len(profile) == 5
        assert profile["effective_tension_kn"].iloc[0] > (
            profile["effective_tension_kn"].iloc[-1]
        )
    elif workflow["id"] == "tsj-sizing":
        summary = cfg["tsj_sizing"]
        results_path = Path(summary["results_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        results = pd.read_csv(results_path)

        assert summary["max_utilisation"] > 0.0
        assert math.isfinite(summary["max_utilisation"])
        assert summary["passes"] is True
        assert summary["governing_section"]["position_m"] == pytest.approx(30.0)
        assert len(results) == 4
        assert (results["utilisation"] > 0.0).all()
        assert results["utilisation"].map(math.isfinite).all()
        assert results["utilisation"].max() == pytest.approx(summary["max_utilisation"])
        assert results["vm_stress_Pa"].iloc[-1] > results["vm_stress_Pa"].iloc[0]
    elif workflow["id"] == "riser-stackup-drawing":
        summary = cfg["riser_stackup_drawing"]
        assert summary["result"] == "pass"
        assert set(summary["checks"].values()) == {"pass"}
        report = json.loads(Path(summary["reconcile_report"]).read_text(encoding="utf-8"))
        assert report["result"] == "pass"
        assert Path(summary["svg"]).read_text(encoding="utf-8").startswith("<svg ")
    elif workflow["id"] == "riser-stackup-parametric":
        cases = cfg["parametric_run"]["cases"]
        manifest = pd.read_csv(
            output_root / "examples/workflows/riser-stackup-parametric/results/cases.csv"
        )
        case_0 = yaml.safe_load(
            (
                output_root
                / "examples/workflows/riser-stackup-parametric/results/case_0.yml"
            ).read_text(encoding="utf-8")
        )

        assert len(cases) == 10
        assert manifest["status"].tolist() == ["completed"] * 10
        assert case_0["basename"] == "riser_stackup"
        assert case_0["riser_stackup"]["submerged_weight_kn"] == pytest.approx(
            4268.0377
        )
    elif workflow["id"] == "sn-curve":
        summary = cfg["sn_curve"]
        curve_path = Path(summary["curve_csv"])
        curve_path = case_output_path(curve_path, writer_root, output_root)
        curve = pd.read_csv(curve_path)
        cycles = curve["allowable_cycles_n"]

        assert summary["points"] == 6
        assert len(curve) == 6
        assert curve["stress_range_mpa"].is_monotonic_increasing
        assert (cycles > 0).all()
        assert cycles.map(math.isfinite).all()
        assert all(
            cycles.iloc[index] < cycles.iloc[index - 1]
            for index in range(1, len(cycles))
        )
    elif workflow["id"] == "sn-curve-comparison":
        summary = cfg["sn_curve"]
        curve_path = Path(summary["curve_csv"])
        curve_path = case_output_path(curve_path, writer_root, output_root)
        curve = pd.read_csv(curve_path)
        curve_ids = {
            "DNV-RP-C203:D:air",
            "DNV-RP-C203:E:air",
            "DNV-RP-C203:F:air",
            "DNV-RP-C203:F1:air",
        }

        assert summary["points"] == 24
        assert len(summary["curves"]) == 4
        assert len(curve) == 24
        assert set(curve["curve_id"]) == curve_ids
        for _, group in curve.groupby("curve_id"):
            assert group["stress_range_mpa"].is_monotonic_increasing
            cycles = group["allowable_cycles_n"]
            assert all(
                cycles.iloc[index] < cycles.iloc[index - 1]
                for index in range(1, len(cycles))
            )
    elif workflow["id"] == "plate-buckling":
        result = cfg["plate_buckling"][0]
        # By hand, DNV-RP-C201 form: lambda_p = 0.525 (s/t) sqrt(fy/E) = 1.4533,
        # Cx = (lambda_p - 0.22)/lambda_p^2 = 0.5839, 4000/(0.5839*50000/1.15) = 0.1576.
        # The former 0.1578 came from a rounded s/t (#5434).
        assert result["dnv_rp_usage_factor"]["usage_longtudinal"] == pytest.approx(
            0.1576
        )
        assert result["dnv_rp_usage_factor"]["usage_bi_axial_with_shear"] == (
            pytest.approx(0.236)
        )
        assert result["usage_factor_ultimate_check"]["usage_equivalent"] < 1
    elif workflow["id"] == "on-bottom-stability-f109":
        result = cfg["on_bottom_stability"]["result"]
        # Synthetic annuli: pi/4 * [(OD^2-ID^2)*7850 +
        # (D^2-OD^2)*3040 - D^2*1025] * 9.81, with
        # OD=0.3239, ID=OD-2*0.0127 and D=OD+2*0.08.
        assert result["submerged_weight_N_m"] == pytest.approx(2134.225619)
        assert result["horizontal_load_N_m"] == pytest.approx(715.325862)
        assert result["lift_load_N_m"] == pytest.approx(502.197469)
        # Both demands are factored: 1.41*(horizontal/0.5 + lift); F109 Table 3-6.
        assert result["required_submerged_weight_N_m"] == pytest.approx(2725.317362)
        assert result["lateral_utilization"] == pytest.approx(1.276958)
        assert result["is_laterally_stable"] is False
        assert result["is_vertically_stable"] is True
    elif workflow["id"] == "on-bottom-stability-e305":
        result = cfg["on_bottom_stability_e305_result"]
        # Independent annulus weights and phase-zero Morison demands from the
        # invented input; R acts on wave only and current is counted once.
        expected = {
            "synthetic_a": {
                "extreme_wave": (80.424772, 72.0, 0.895247, 6.666667, 0.5),
                "extreme_current": (80.424772, 112.5, 1.398823, 6.666667, 2.0),
            },
            "synthetic_b": {
                "extreme_wave": (158.022110, 84.0, 0.531571, 5.714286, 0.5),
                "extreme_current": (158.022110, 131.25, 0.830580, 5.714286, 2.0),
            },
        }
        assert len(result["segments"]) == len(expected)
        assert {segment["id"] for segment in result["segments"]} == set(expected)
        for segment in result["segments"]:
            assert len(segment["cases"]) == 2
            assert {case["role"] for case in segment["cases"]} == set(expected[segment["id"]])
            for case in segment["cases"]:
                weight, required, utilization, K, M = expected[segment["id"]][case["role"]]
                assert segment["weight"]["submerged_weight_n_m"] == pytest.approx(weight, rel=0, abs=5e-7)
                for key, value in zip(
                    ("available_weight_n_m", "required_weight_n_m", "utilization", "K", "M"),
                    (weight, required, utilization, K, M),
                ):
                    assert case[key] == pytest.approx(value, rel=0, abs=5e-7)
                assert case["qualified"] is False
                assert case["os_f101_status"] == "not_established"
                assert case["factor_source"] == "typed_parity"
    elif workflow["id"] == "free-span-f105":
        result = cfg["free_span"]["result"]
        assert result["fn_IL_hz"] == pytest.approx(0.427094447363)
        assert result["Ks"] == pytest.approx(0.396584516808)
        assert result["Ur_IL"] == pytest.approx(6.858740341547)
        assert result["il_viv_onset"] is True
        assert result["cf_viv_onset"] is True
        # DNV-RP-F105 (2006) Sec. 2.3.3 at equality: fn/1.4 = 2.68097 Hz
        # = 0.8 x 1.1 / 0.2731 x (1 - (11.46913/0.2731)/250).
        assert result["allowable_span_m"] == pytest.approx(11.469134, rel=1e-6)
        assert result["span_utilization"] == pytest.approx(34.0 / 11.469134, rel=1e-6)
        assert "Sec. 2.3.3" in result["allowable_span_criterion"]
        # gamma_on_CF = 1.2, DNV-RP-F105 (2006) Table 2-2 (#5193); it was 1.3.
        # #5794/#5795: V_R,1 = 5.43478 gives A/D 0.770405 (was 0.751106 at
        # peak 5.0); S = 2 x 4.93 x D (D - t) E / L**2 x A/D (Eq. 6.9), was
        # (pi/L)**2 E D**2 x A/D = 99.00500614 MPa.
        assert result["cf_stress_mpa"] == pytest.approx(96.73222092950223)
    elif workflow["id"] == "pipeline-lateral-buckling":
        result = cfg["pipeline"]["lateral_buckling"]
        assert result["lateral_buckling_check"] == "Pass"
        assert result["anchor_length"]["start"] == pytest.approx(1368.5)
        assert result["anchor_length"]["end"] == pytest.approx(1368.5)
        assert result["min_critical_buckling_load"] == pytest.approx(-64701.045412)
        assert result["effective_axial_load"]["anchor_start"] == pytest.approx(-33.26)
        assert result["fully_restrained_axial_force"]["L=0"] == pytest.approx(-253.575)
    elif workflow["id"] == "pipeline-upheaval-buckling":
        result = cfg["pipeline"]["upheaval_buckling"]
        assert result["cover_check"] == "Pass"
        # Cover H^2 term: 0.08 x 18^2 x sin(35 deg) = 14.867 (the friction angle is used once).
        assert result["available_download_N_m"] == pytest.approx(31.213720 * 175.126835)
        assert result["required_download_N_m"] == pytest.approx(30.0 * 175.126835)
        assert result["download_margin_N_m"] == pytest.approx(1.213720 * 175.126835, rel=1e-6)
        # Effective force S0 (DNV-RP-F110 Eq. 7); the true wall force was -123,249 lbf.
        assert result["force_in_pipeline_section"] == pytest.approx(-245263.3556)
        assert result["level_1_analysis"]["N"] == pytest.approx(184397.093676)
    elif workflow["id"] == "orcawave-input-prep":
        generated = Path(cfg["diffraction"]["outputs"]["orcawave"])
        data = yaml.safe_load(generated.read_text(encoding="utf-8"))
        body = data["Bodies"][0]

        assert generated.name == "RegistryShip.yml"
        assert data["WaterDepth"] == pytest.approx(120.0)
        assert data["WaterDensity"] == pytest.approx(1.025)
        assert data["PeriodOrFrequency"] == pytest.approx([5.236, 7.854, 15.708])
        assert data["WaveHeading"] == [0.0, 90.0, 180.0]
        assert body["BodyName"] == "RegistryShip"
        assert body["BodyMeshFileName"] == "sample_box.gdf"
    elif workflow["id"] == "aqwa-diffraction-deck-prep":
        generated = Path(cfg["diffraction"]["outputs"]["aqwa"])
        content = generated.read_text(encoding="utf-8")

        assert generated.name == "registry_ship_diffraction.dat"
        assert "JOB AQWA  LINE" in content
        assert "TITLE               registry_ship_diffraction" in content
        assert "      DPTH       120" in content
        assert content.count("HRTZ") == 3
        assert content.count("DIRN") == 5
        assert content.count("QPPL") == 5
        assert "SYMX" not in content
        assert [float(line.split()[-1]) for line in content.splitlines()
                if "DIRN" in line] == [-180, -90, 0, 90, 180]
        assert "could not be loaded" not in content
    elif workflow["id"] == "dynacard-diagnostics":
        results = cfg["results"]
        # The example must run on the real surface-to-downhole solver. The
        # 'gibbs' passthrough would make these numbers meaningless (#1857).
        assert results["solver_method"] == "everitt_jennings"
        # ``synthetic_card.mode`` in the input is the retired name PUMP_TAGGING.
        # ``resolve_mode`` maps it to PUMP_TAGGING_UP, one half of the split
        # that #1878 made (tagging up = plunger hits the top of the barrel,
        # space down; tagging down = plunger hits the standing valve, space
        # up -- opposite repairs, so they are separate classes). The retrained
        # classifier's 20 labels no longer contain the merged PUMP_TAGGING at
        # all, and it recovers PUMP_TAGGING_UP from the solved pump card at
        # 100.0% confidence.
        assert results["diagnostic_message"].startswith(
            "Classification: PUMP_TAGGING_UP."
        )
        # Fillage here is the P1 corner metric: net stroke / gross stroke,
        # where the net stroke ends at the card's bottom-right corner -- the
        # position at which the fluid load has finished transferring off the
        # plunger on the downstroke.
        #
        # The corrected PUMP_TAGGING_UP generator draws the tag holding the
        # fluid load *through* the top turnaround (the plunger is jammed
        # against the barrel top, so the load has nowhere to go) and releasing
        # it only once the plunger backs away. At seed 711 the generator's
        # release point is position fraction 0.715101. The phase-ordered corner
        # detector follows that drop until the load-transfer rate subsides and
        # reads the resulting bottom-right corner at 67.27% of gross stroke.
        # The remaining offset includes the smoothstep transition width and the
        # rod-string round trip.
        #
        # NOTE this is the metric's reading, not the barrel's true fill. A
        # tagging pump is mechanically full; 67.27% is the corner detector
        # being fooled by a *late load transfer*, which is exactly what it
        # does to a real tagging card too. The old 99.589501 came from the
        # pre-#1878 generator, which released the load at the turnaround.
        assert results["pump_fillage"] == pytest.approx(67.268253)
        # Displacement of a 1.75 in plunger over the recovered 117.34 in gross
        # downhole stroke at 6 SPM, times that fillage:
        #   pi/4 * 1.75^2 * 117.3411533513 * 6 * 1440 / 9702
        #       = 251.344162726472 bbl/d gross
        #   251.344162726472 * 0.6726825272107905
        #       = 169.074826582523 bbl/d net
        # The recovered gross stroke matches the generator's own drawn stroke
        # (117.34 in) to 7 significant figures, so the forward model and the
        # everitt_jennings inverse agree on the plunger travel.
        assert results["inferred_production"] == pytest.approx(169.074827)
        # PUMP_TAGGING_UP is in field_health.CRITICAL_CLASSIFICATIONS, and a
        # critical classification fails the screen.
        assert cfg["screening_status"] == "fail"
        assert cfg["artificial_lift"]["screening_status"] == "fail"
        assert cfg["artificial_lift"]["classification"] == "PUMP_TAGGING_UP"
        assert cfg["artificial_lift"]["severity"] == "critical"
        assert cfg["artificial_lift"]["setpoints"]["structure_rating_capped"] is False

        html_report = Path(cfg["outputs"]["html_report"])
        html_report = case_output_path(html_report, writer_root, output_root)
        html = html_report.read_text(encoding="utf-8")
        assert "screening_status" in html
        assert "POC setpoints" in html
        assert "Troubleshooting" in html
        assert "structure-rating cap not applied" in html
        assert "Synthetic seed</dt><dd>711" in html
        assert "PPRL" in html
        assert "MPRL" in html
        assert "Load span" in html
        assert "Fluid load" in html
        assert "Pump Tagging" in html
        assert "SIM-PUMP-TAGGING-711" in html
        assert "711" in html
    elif workflow["id"] == "artificial-lift-field-health":
        summary = cfg["artificial_lift_field_health"]
        statuses = {row["api14"]: row["health_status"] for row in summary["wells"]}

        assert cfg["screening_status"] == "fail"
        assert summary["screening_status"] == "fail"
        assert summary["n_wells"] == 3
        assert set(statuses) == {
            "SIM-FIELD-RESTRICTION-711",
            "SIM-FIELD-PUMP-TAGGING-711",
            "SIM-FIELD-ROD-PARTING-711",
        }
        assert sum(summary["field_status_counts"].values()) == 3

        # The PUMP_TAGGING well is pinned: its label survives the whole
        # pipeline. Its config asks for the retired PUMP_TAGGING name, which
        # resolves to PUMP_TAGGING_UP, and the retrained classifier recovers
        # PUMP_TAGGING_UP from the solved pump card. PUMP_TAGGING_UP is in
        # CRITICAL_CLASSIFICATIONS, hence "critical".
        assert statuses["SIM-FIELD-PUMP-TAGGING-711"] == "critical"

        # The ROD_PARTING well is still deliberately NOT pinned -- but the
        # reason has changed, and the old reason is no longer true.
        #
        # Under the 16-feature model this well round-tripped to BENT_BARREL,
        # which is not in FAILURE_CLASSIFICATIONS, so a parted rod string was
        # reported as "warning" instead of "failure" -- a safety-relevant
        # misdiagnosis this test refused to bless. With the 19-feature model
        # (dm#1884) the well now recovers ROD_PARTING at probability 1.000 and
        # reports "failure". Measured, not assumed.
        #
        # It stays unpinned because that correct answer is arrived at for a
        # suspect reason. What separates ROD_PARTING now is the added
        # ``load_range`` feature, and ROD_PARTING's generator draws load range
        # 181-772 lbf while 14 other modes never drop below 5,452 lbf -- the
        # ranges are disjoint by construction, so the classifier is keying on a
        # generator parameter, not on a card property a real parted rod string
        # would necessarily show. Pinning "failure" would encode that accident
        # as a guarantee, and it would break the moment the generator ranges
        # are corrected (see the physics note in training.py about
        # TUBING_MOVEMENT's stroke range being backwards for a downhole card).
        #
        # So the assertion stays a legality check. Whether a real parted rod
        # string is diagnosed correctly is still unknown -- the classifier has
        # never been scored against a labelled real card (#1864).
        assert statuses["SIM-FIELD-ROD-PARTING-711"] in STATUS_RANK

        # worst_wells is the export's own responsibility: worst first. Assert
        # the ordering property rather than which well happens to lead it,
        # since that follows from the labels.
        ranks = [STATUS_RANK[w["health_status"]] for w in summary["worst_wells"]]
        assert ranks == sorted(ranks, reverse=True)

        wells_csv = Path(cfg["outputs"]["well_status_csv"])
        wells_csv = case_output_path(wells_csv, writer_root, output_root)
        well_rows = pd.read_csv(wells_csv)
        assert len(well_rows) == 3
        # Status labels are not pinned here for the reason given above: the
        # ROD_PARTING well's label is a known misdiagnosis. Assert the CSV
        # agrees with the summary instead, which is the property this export
        # is responsible for.
        assert set(well_rows["health_status"]) <= set(STATUS_RANK)
        assert dict(zip(well_rows["api14"], well_rows["health_status"])) == statuses
    elif workflow["id"] == "orcaflex-6dbuoy-dnvrph103":
        props = cfg["code_dnvrph103"]["properties"]
        translational = props["translational"]
        assert translational["ca"]["x"] == pytest.approx(0.703132)
        assert translational["area_drag"]["x"] == pytest.approx(0.427716)
        # Uniform centred box: integral (y^2+z^2) dm = m*(w^2+h^2)/12.
        # The fixture gives 169*(0.654^2+0.654^2)/12 kg.m^2 through CoM.
        inputs = cfg["inputs"]
        expected_ix = inputs["m_air"] * (inputs["w"] ** 2 + inputs["h"] ** 2) / 12
        assert props["I"]["Ix"] == pytest.approx(expected_ix)

        model_path = (
            output_root / "examples/workflows/orcaflex-6dbuoy-dnvrph103/results/"
            "dnvrph103_demo_6dbuoy_deep.yml"
        )
        model = yaml.safe_load(model_path.read_text(encoding="utf-8"))
        buoy = model["6DBuoys"]["dnvrph103_demo_6dbuoy"]
        assert buoy["Mass"] == pytest.approx(0.169)
        assert buoy["Volume"] == pytest.approx(0.28)
        assert buoy["DragForceCoefficient"] == [
            pytest.approx(1.15),
            pytest.approx(1.15),
            pytest.approx(1.15),
        ]
    elif workflow["id"] == "fpso-spread-mooring":
        result = cfg["fpso_mooring"]
        summary = result["summary"]
        assert summary["overall_status"] == "PASS"
        assert summary["n_results"] == 8
        # Independent grounded-catenary solution: L=650 m, z=132 m, X=565 m,
        # w=2.0601 kN/m; T=343.153 kN, DAF=1. MBL for 102 mm R3 by the grade formula,
        # 0.0223*102^2*(44 - 0.08*102) = 8315.21 kN (was 12200, #5441): 8315.21/343.153 = 24.23.
        assert summary["min_safety_factor"] == pytest.approx(24.23)
        assert summary["max_utilization"] == pytest.approx(0.041)
        # Hand calculation, all loads at 0 deg (Hs=3 m, B=42 m, L=250 m, T=16 m):
        # drift 1.025*9.81*3^2*42/16 = 237.55528 kN (full-reflection bound, #5009),
        # current 0.5*1.025*250*16*0.3^2 = 184.5 kN,
        # wind 0.5*0.001225*5000*8^2 = 196.0 kN; total 618.05528 kN.
        assert result["environmental_loads"]["total_force"] == pytest.approx(618.05528125)

        summary_path = Path(cfg["outputs"]["summary_json"])
        # FPSOMooringWorkflow writes output.summary_json relative to the cwd.
        summary_path = case_output_path(summary_path, output_root, output_root)
        summary_json = yaml.safe_load(summary_path.read_text(encoding="utf-8"))
        assert summary_json["summary"]["critical_line"]["line_id"] == "ML1"
        assert all(line["max_tension"] == pytest.approx(343.152862857984)
                   for line in summary_json["line_results"])
    elif workflow["id"] == "fpso-mooring-full":
        result = cfg["fpso_mooring_full"]
        summary = result["summary"]
        lines = result["line_tensions"]

        assert summary["n_lines"] == 8
        assert result["environmental_forces"]["total_force_N"] > 0.0
        assert result["environmental_forces"]["wave_drift_force_N"] > 0.0
        assert result["static_equilibrium"]["offset_m"] > 0.0
        assert len(lines) == 8
        assert summary["max_line_tension_N"] == pytest.approx(
            max(line["top_tension_N"] for line in lines)
        )
        assert summary["max_line_tension_N"] > summary["pretension_N"]

        summary_path = Path(cfg["outputs"]["summary_json"])
        tensions_path = Path(cfg["outputs"]["line_tensions_csv"])
        summary_path = case_output_path(summary_path, writer_root, output_root)
        tensions_path = case_output_path(tensions_path, writer_root, output_root)
        summary_json = yaml.safe_load(summary_path.read_text(encoding="utf-8"))
        tensions = pd.read_csv(tensions_path)
        assert summary_json["summary"]["n_lines"] == 8
        assert len(tensions) == 8
    elif workflow["id"] == "wall-thickness-quickcheck":
        result = cfg["wall_thickness"]["quickcheck"]
        selection = result["selection"]["with_arrestors"]
        assert selection["selected_standard_label"] == "SCH 80"
        assert selection["selected_standard_wall_mm"] == pytest.approx(17.475)
        # DNV collapse on the minimum wall t1 = 0.875 t - 3 mm, with
        # f_y = 0.96 SMYS and gamma_SC 1.14 (Sec. 5 D401, Eqs. 5.10 to 5.13).
        # t = 17.102: t1 = 11.964, p_c = 19.776 MPa, / (1.15 x 1.14) = 15.084
        # MPa against p_e = 15.083 MPa.
        assert selection["nonstandard_minimum_wall_mm"] == pytest.approx(17.102)
        assert selection["governing_check"] == "DNV-ST-F101 collapse"
        assert selection["governing_utilisation"] == pytest.approx(0.933426)
        arrestor = result["buckle_arrestor_sizing"]
        assert arrestor["arrestor_wall_mm"] == pytest.approx(25.8)
    elif workflow["id"] == "api579-pipe-ffs-b314":
        gml = cfg["Result"]["Circumference"][0]
        gml_mawp = cfg["Result"]["GML_MAWP"][0][0]
        lml = cfg["Result"]["LML"][0][0]
        assert gml["Min WT (inch)"] == pytest.approx(0.312)
        assert gml["Avg. WT (inch)"] == pytest.approx(1.986 / 6)
        assert gml_mawp["MAWP"] == pytest.approx(934.588235)
        assert cfg["Result"]["GML_Acceptable_FCA"][0] == pytest.approx(0.06)
        assert lml["MAWP"] == pytest.approx(971.205882)
        assert lml["RSF, L2"] == pytest.approx(1.0)
        assert lml["RSF, L2"] >= cfg["API579Parameters"]["RSFa"]
        assert lml["MAWPr, L2"] == pytest.approx(971.205882)
        # The FFS verdict: measured-lattice MAWP must cover the design pressure
        design_pressure = cfg["Design"][0]["InternalPressure"]["Outer_Pipe"]
        assert gml_mawp["MAWP"] >= design_pressure
        assert lml["MAWPr, L2"] >= design_pressure
    elif workflow["id"] == "api579-pipe-ffs-b318":
        gml = cfg["Result"]["Circumference"][0]
        gml_mawp = cfg["Result"]["GML_MAWP"][0][0]
        lml = cfg["Result"]["LML"][0][0]
        assert gml["Min WT (inch)"] == pytest.approx(0.548)
        assert gml["Avg. WT (inch)"] == pytest.approx(3.523 / 6)
        assert gml_mawp["MAWP"] == pytest.approx(3565.781762)
        assert cfg["Result"]["GML_Acceptable_FCA"][0] == pytest.approx(0.16)
        assert lml["MAWP"] == pytest.approx(3730.297719)
        assert lml["RSF, L2"] == pytest.approx(1.0)
        assert lml["RSF, L2"] >= cfg["API579Parameters"]["RSFa"]
        assert lml["MAWPr, L2"] == pytest.approx(3730.297719)
        # The FFS verdict: measured-lattice MAWP must cover the design pressure
        design_pressure = cfg["Design"][0]["InternalPressure"]["Outer_Pipe"]
        assert gml_mawp["MAWP"] >= design_pressure
        assert lml["MAWPr, L2"] >= design_pressure
    elif workflow["id"] == "jacket-member-joint-checks":
        result = cfg["jacket_checks"]
        members = {item["member_id"]: item for item in result["members"]}
        joints = {item["joint_id"]: item for item in result["joints"]}

        assert result["overall_status"] == "PASS"
        assert members["JKT-LEG-01"]["governing_check"] == "combined"
        assert members["JKT-LEG-01"]["governing_uc"] == pytest.approx(0.416667)
        assert members["TSD-BRACE-01"]["governing_uc"] == pytest.approx(0.574074)
        assert joints["JNT-T-01"]["joint_type"] == "T/Y"
        # API RP 2A-WSD (2007) Sec. 4.3: Qu = 2.8 + 29.6 x 0.5^1.6 = 12.5644,
        # Pa = 12.5644 x 36 x 1^2 / 1.60 = 282.699 kips, IR = 20 / 282.699.
        assert joints["JNT-T-01"]["allowable_axial"] == pytest.approx(282.699, rel=1e-5)
        assert joints["JNT-T-01"]["unity_check"] == pytest.approx(0.0707467, rel=1e-5)
    elif workflow["id"] == "ocimf-tanker-loads":
        loads = cfg["ocimf"]["results"]["loads"]
        wind = loads["wind"]
        current = loads["current"]
        total = loads["total"]

        assert wind["fx_N"] == pytest.approx(73500.000472)
        assert wind["fy_N"] == pytest.approx(665172.461887)
        assert wind["mz_Nm"] == pytest.approx(57764978.137437)
        # Surge current force on L x T (#5973), not B x T: 5.5 x the old value.
        assert current["fx_N"] == pytest.approx(7668678.422545)
        assert current["fy_N"] == pytest.approx(4185843.706462)
        assert total["fx_N"] == pytest.approx(7742178.423017)
        assert total["fy_N"] == pytest.approx(4851016.168349)
        assert total["mz_Nm"] == pytest.approx(727673679.141325)
    elif workflow["id"] == "naval-arch-yaw-moment":
        rows = cfg["naval_arch"]["yaw_moment"]["result"]["rows"]
        row = rows[0]

        assert len(rows) == 1
        assert row["speed_m_s"] == pytest.approx(5.0)
        assert row["rudder_angle_deg"] == pytest.approx(10.0)
        assert row["scalar_normal_force_N"] == pytest.approx(97417.402886)
        transverse = 97417.402886 * math.cos(math.radians(10))
        assert row["transverse_force_N"] == pytest.approx(transverse)
        assert row["yaw_moment_Nm"] == pytest.approx(-45 * transverse)
        assert row["sign_convention"] == "port"
    elif workflow["id"] == "naval-arch-maneuvering-envelope":
        block = cfg["naval_arch"]["maneuvering_envelope"]
        assert cfg["naval_arch"]["calculation"] == "maneuvering_envelope"
        meta = block["result"]["metadata"]
        rows = block["result"]["rows"]

        # Full-form tanker is marginally course-unstable; IMO turning passes.
        assert meta["course_stability_discriminant"] < 0
        assert meta["rudder_lift_slope_per_rad"] == pytest.approx(3.77, abs=0.02)
        assert meta["tactical_diameter_over_L"] == pytest.approx(3.2, abs=0.1)
        assert meta["imo_turning"]["overall_pass"] is True

        assert len(rows) == 2  # 1 loading x 2 current speeds
        r3 = next(r for r in rows if r["current_speed_kn"] == pytest.approx(3.0))
        r5 = next(r for r in rows if r["current_speed_kn"] == pytest.approx(5.0))

        # 3 kn beam current holdable on the engine; 5 kn beyond authority -> tug.
        assert r3["can_hold_heading"] is True
        assert r5["can_hold_heading"] is False
        assert r5["required_rudder_angle_deg"] is None
        assert r3["utilisation"] < 1.0 < r5["utilisation"]
        # Current yaw moment is quadratic in current speed.
        assert r5["current_yaw_moment_MNm"] / r3["current_yaw_moment_MNm"] == pytest.approx(
            (5.0 / 3.0) ** 2, rel=1e-6
        )
        # Frozen deterministic values.
        assert r3["threshold_speed_engine_on_kn"] == pytest.approx(1.9054868442)
        assert r3["current_yaw_moment_MNm"] == pytest.approx(37.864787106557)
        assert r3["required_rudder_angle_deg"] == pytest.approx(33.407753387878)
    elif workflow["id"] == "rudder-stock-torque":
        row = cfg["naval_arch"]["rudder_stock_torque"]["result"]["rows"][0]
        assert cfg["naval_arch"]["calculation"] == "rudder_stock_torque"
        assert len(cfg["naval_arch"]["rudder_stock_torque"]["result"]["rows"]) == 1
        assert row["speed_kn"] == pytest.approx(12.0)
        assert row["rudder_angle_deg"] == pytest.approx(35.0)
        assert row["scalar_normal_force_N"] == pytest.approx(722870.905140)
        assert row["hydrodynamic_rudder_stock_torque_Nm"] == pytest.approx(
            542153.178855
        )
        assert row["required_steering_gear_holding_torque_Nm"] == pytest.approx(
            -542153.178855
        )
        assert row["rudder_stock_torque_abs_kNm"] == pytest.approx(542.153178855)
    elif workflow["id"] == "pile-axial-capacity":
        block = cfg["geotechnical"]["pile_axial_capacity"]
        result = block["result"]
        design = block["design"]
        assert block["standard"] == "API RP 2GEO"
        assert result["total_capacity_kn"] == pytest.approx(16137.983938)
        assert result["skin_friction_kn"] == pytest.approx(14305.807103)
        assert result["end_bearing_kn"] == pytest.approx(1832.176836)
        assert result["alpha"] == pytest.approx(0.790569415)
        assert design["allowable_capacity_kn"] == pytest.approx(8068.991969)
        assert design["utilization"] == pytest.approx(0.619656088)
        assert design["status"] == "PASS"
    elif workflow["id"] == "drag-anchor-holding":
        block = cfg["geotechnical"]["drag_anchor"]
        result = block["result"]
        design = block["design"]
        assert block["standard"] == "NAVFAC SP-2209-OCN"
        # Hand: 120 kN = 26.977 kips; 22.7 * 26.977**0.92 = 470.5 kips.
        assert result["holding_capacity_kn"] == pytest.approx(2092.8, rel=1e-3)
        assert result["efficiency"] == pytest.approx(17.44, rel=1e-3)
        assert design["allowable_holding_kn"] == pytest.approx(1395.2, rel=1e-3)
        # The 2000 kN demand passed only with the overstated ratio used before
        # December 2026.
        assert design["status"] == "FAIL"
    elif workflow["id"] == "nodal-analysis-ipr-vlp":
        block = cfg["production"]["nodal_analysis"]
        op = block["operating_point"]
        assert block["ipr_model"] == "vogel"
        assert op["q_bopd"] == pytest.approx(996.727220, rel=1e-4)
        assert op["pwf_psi"] == pytest.approx(2458.137610, rel=1e-4)
        assert op["confidence"] == "Green"
        assert op["q_uncertainty_fraction"] == pytest.approx(0.05)
        assert op["q_low_bopd"] < op["q_bopd"] < op["q_high_bopd"]
    elif workflow["id"] == "anchor-capacity":
        result = cfg["anchor_capacity"]["results"]
        assert result["drag_anchor"]["holding_capacity_kn"] == pytest.approx(
            2092.8, rel=1e-3
        )
        # Wall pull-out governs: pi*(5 + 4.92)*15*19.5 + 0.62329*270 = 9283.9 kN.
        assert result["suction_anchor"]["governing_mechanism"] == "wall_pullout"
        assert result["suction_anchor"]["total_capacity_kn"] == pytest.approx(
            9283.9, rel=1e-5
        )
        # Both demands passed only with the overstated capacities used before
        # December 2026: 2000 kN against 1395 kN, and 9000 kN against 6189 kN.
        assert cfg["anchor_capacity"]["design"]["status"] == "FAIL"
    elif workflow["id"] == "pile-capacity":
        result = cfg["pile_capacity"]["result"]
        assert result["total_capacity_kn"] == pytest.approx(4894.679728)
        assert result["alpha"] == pytest.approx(0.790569415)
        assert cfg["pile_capacity"]["design"]["status"] == "PASS"
    elif workflow["id"] == "scour-assessment":
        result = cfg["scour"]["results"]
        assert result["pipeline"]["scour_depth_m"] is None
        assert result["monopile"]["scour_depth_m"] is None
        # Independent hand basis: 31.08*sqrt(.04)*64**(1/6)*.001**(1/3).
        assert result["monopile"]["critical_velocity_ms"] == pytest.approx(1.2432)
        assert result["rock_armour"]["thickness_m"] == pytest.approx(1.2)
        assert result["rock_armour"]["stability_status"] == "FAIL"
    elif workflow["id"] == "mudmat-bearing-capacity":
        block = cfg["mudmat_bearing_capacity"]
        result = block["result"]
        design = block["design"]
        # undrained: Nc = 2 + pi (= 5.14), Nq = 1, Ngamma = 0
        assert result["Nc"] == pytest.approx(2.0 + math.pi)
        assert result["Nq"] == pytest.approx(1.0)
        assert result["Ngamma"] == pytest.approx(0.0)
        # q_ult = su*Nc*sc*dc*ic + gamma'*D  (Nq=1, Ngamma=0)
        sc, dc = result["shape_factors"]["sc"], result["depth_factors"]["dc"]
        # H = 200 kN against su*A = 15*48 = 720 kN
        ic = 0.5 + 0.5 * math.sqrt(1.0 - 200.0 / 720.0)
        expected_qult = 15.0 * (2.0 + math.pi) * sc * dc * ic + 6.0 * 0.5
        assert result["q_ult_kpa"] == pytest.approx(expected_qult, rel=1e-9)
        assert result["vertical_capacity_kn"] == pytest.approx(
            expected_qult * result["effective_area_m2"], rel=1e-9
        )
        # bearing governs and the screen fails (utilisation ~ 1.19)
        assert design["governing_check"] == "bearing"
        assert design["bearing_utilization"] == pytest.approx(1.1868446629, rel=1e-6)
        assert design["sliding_utilization"] < 1.0
        assert design["screening_status"] == "fail"
        assert cfg["screening_status"] == "fail"
    elif workflow["id"] == "liquefaction-triggering":
        result = cfg["liquefaction"]["result"]
        layers = {round(L["depth_m"]): L for L in result["layers"]}
        # shallow loose sand (N=8) liquefies; deep dense sand (N=28) does not
        assert layers[3]["liquefies"] is True
        assert layers[9]["liquefies"] is False
        assert layers[3]["factor_of_safety"] == pytest.approx(0.454, abs=0.01)
        assert layers[9]["factor_of_safety"] == pytest.approx(1.503, abs=0.01)
        # governing = the lowest-FS (shallow) layer; overall fails
        assert result["governing_depth_m"] == pytest.approx(3.0)
        assert result["governing_factor_of_safety"] == pytest.approx(
            min(L["factor_of_safety"] for L in result["layers"])
        )
        assert result["screening_status"] == "fail"
        assert cfg["screening_status"] == "fail"
    elif workflow["id"] == "casing-design":
        summary = cfg["casing_design"]["summary"]
        assert summary["product_count"] == 8
        assert summary["passing_products"] == [
            '5.5" 20# P110',
            '5.5" 23# P110',
            '5.5" 23# Q125',
        ]
        golden = next(p for p in summary["products"]
                      if p["label"] == '5.5" 23# P110')
        # Barlow worked example from the source deck: 14,520 psi API-rounded.
        assert golden["burst_rating_psi"] == pytest.approx(14520.0)
        assert golden["collapse_rating_psi"] == pytest.approx(14540.0)
        assert golden["body_yield_lbf"] == pytest.approx(729000.0)
        assert golden["max_frac_surface_pressure_psi"] == pytest.approx(
            11616.0)
        assert golden["passes_all"] is True
        sour = summary["sour_service"]
        # 100 ppm at 8,500 psia -> 0.85 psia partial pressure -> sour.
        assert sour["is_sour"] is True
        assert sour["h2s_partial_psia"] == pytest.approx(0.85)
        assert "P110" in sour["acceptable_grades"]  # 180 F >= 175 F window
        assert "Q125" not in sour["acceptable_grades"]  # needs >= 225 F
    elif workflow["id"] == "well-bore-design":
        block = cfg["well_bore_design"]
        summary = block["summary"]
        assert block["hole_type"] == "standard_hole"
        assert summary["casing_count"] == 5
        assert summary["total_cost_usd"] == pytest.approx(21500000.0)
        assert summary["production_potential_bopd"] == pytest.approx(15000.0)
        assert summary["risk"]["overall_score"] == pytest.approx(4.0)
        assert summary["recommended_hole_type"] == "standard_hole"
    elif workflow["id"] == "well-hydraulics":
        result = cfg["well_hydraulics"]["result"]
        assert result["annular_velocity_ft_min"] == pytest.approx(188.538461538)
        # By hand: 8000*(18*188.538/(59850*4^2) + 12/(200*4)) = 28.35 + 120 psi (#5441);
        # ECD = 10.5 + 148.35/(0.052*8000).
        assert result["pressure_drop_annulus_psi"] == pytest.approx(148.351648352)
        assert result["ecd_ppg"] == pytest.approx(10.856614539)
        assert result["cuttings_transport_ratio"] == pytest.approx(1.0)
    elif workflow["id"] == "swab-surge":
        summary_path = output_root / workflow["outputs"][0]
        saved = json.loads(summary_path.read_text(encoding="utf-8"))
        assert saved["screening_status"] == cfg["screening_status"] == "pass"
        assert saved["result"]["kick_at_trip_speed"] is False
        assert saved["result"]["loss_at_trip_speed"] is False
    elif workflow["id"] == "wellpath":
        summary = cfg["wellpath"]
        results_path = Path(summary["wellpath_csv"])
        results_path = case_output_path(results_path, writer_root, output_root)
        survey = pd.read_csv(results_path)

        assert summary["total_depth"] == pytest.approx(400.0)
        assert summary["total_tvd"] < summary["total_depth"]
        assert summary["max_dls"] > 0.0
        assert summary["max_dls_depth"] == pytest.approx(200.0)
        assert len(survey) == 5
        assert survey["tvd"].iloc[-1] < survey["md"].iloc[-1]
        assert survey["dls"].iloc[2] > 0.0
    elif workflow["id"] == "rop-analysis":
        result = cfg["rop_analysis"]["result"]
        by = result["bourgoyne_young"]
        warren = result["warren"]
        assert by["rop_ft_hr"] == pytest.approx(5.636893157)
        assert by["sensitivity_wob_ft_hr_per_klb"] == pytest.approx(0.140933341)
        assert by["sensitivity_rpm_ft_hr_per_rpm"] == pytest.approx(0.033829259)
        assert warren["rop_ft_hr"] == pytest.approx(167.096226327)
    elif workflow["id"] == "tubular-design-envelope":
        summary = cfg["tubular_design"]["summary"]
        assert summary["geometry"]["yield_force_lbf"] == pytest.approx(603928.713320)
        # Closed VME envelope (#6275): both hoop roots on a 40-point axial grid
        # r_i = -1 + 2 i / 39. The burst peak is at r = 23/39 = 0.589744:
        # q = (r + sqrt(4 - 3 r^2)) / 2 = 1.154611, dp = q x (80,000 / 1.2)
        # x (0.724 / 6.638) = 8,395.486 psi; the collapse peak mirrors it.
        assert summary["envelopes"]["vme_isotropic"]["max_pressure_psi"] == (
            pytest.approx(8395.485799)
        )
        assert summary["envelopes"]["vme_isotropic"]["min_pressure_psi"] == (
            pytest.approx(-8395.485799)
        )
        assert summary["envelopes"]["api_ellipse"]["max_pressure_psi"] == (
            pytest.approx(4984.071753)
        )
        assert summary["envelopes"]["api_ellipse"]["min_pressure_psi"] == (
            pytest.approx(-5340.076878)
        )
        envelope_csv = Path(cfg["outputs"]["envelope_csv"])
        envelope_csv = case_output_path(envelope_csv, writer_root, output_root)
        envelope = pd.read_csv(envelope_csv)
        assert len(envelope) == 160
        assert set(envelope["envelope"]) == {"vme_isotropic", "api_ellipse"}
    elif workflow["id"] == "damage-stability":
        result = cfg["naval_arch"]["damage_stability"]["result"]
        assert cfg["naval_arch"]["calculation"] == "damage_stability"
        assert result["imo_intact_stability"]["overall_pass"] is True
        assert result["area_to_30_m_rad"] == pytest.approx(0.236055781)
        assert result["area_to_40_m_rad"] == pytest.approx(0.434237918)
        assert result["gz_at_30_m"] == pytest.approx(0.945)
        assert result["angle_of_max_gz_deg"] == pytest.approx(50.0)
        assert result["sinkage_m"] == pytest.approx(0.2125)
        assert result["flooded_gm_m"] == pytest.approx(0.9875)  # 1.5 - 5000 * 1.025 / 10000
    elif workflow["id"] == "platform-stability":
        result = cfg["naval_arch"]["platform_stability"]["result"]
        assert cfg["naval_arch"]["calculation"] == "platform_stability"
        assert result["platform_type"] == "fpso"
        assert result["intact"] is True
        # GM = KB + I_wp rho / displacement - KG = 10 + 3125000 * 1.025 / 200000 - 8
        gm = 18.015625
        assert result["gm_m"] == pytest.approx(gm)
        assert result["gz_at_30deg"] == pytest.approx(gm * 0.5)
        # GZ = GM sin(heel): the trapezoidal areas per metre of GM at 5 deg steps
        assert result["area_0_to_30"] == pytest.approx(gm * 0.133889563, rel=1e-6)
        assert result["area_0_to_40"] == pytest.approx(gm * 0.233807065, rel=1e-6)
        # sin(heel) = 0.5 kPa * 5000 m2 * 25 m / (200000 t * 9.81 * GM)
        assert result["wind_heel_angle_deg"] == pytest.approx(
            math.degrees(math.asin(62500.0 / (200000.0 * 9.81 * gm)))
        )
        assert result["wind_criterion_ok"] is True
    elif workflow["id"] == "hull-resistance":
        result = cfg["naval_arch"]["hull_resistance"]["result"]
        coefficients = result["coefficients"]
        assert cfg["naval_arch"]["calculation"] == "hull_resistance"
        assert coefficients["cb"] == pytest.approx(0.60)
        assert coefficients["cm"] == pytest.approx(0.977)
        assert coefficients["cwp"] == pytest.approx(0.70)
        assert coefficients["cp_from_cb_cm"] == pytest.approx(0.614124872)
        assert result["froude_number"] == pytest.approx(0.223226279)
        assert result["wetted_surface_m2"] == pytest.approx(2429.246060393)
        # #2020: Holtrop and Mennen (1982) wave exponent m2, p. 167. The value is an
        # independent transcription of the paper; test_holtrop_published_example.py
        # holds the comparison with the published example.
        assert result["total_resistance_N"] == pytest.approx(195697.753222576)
        assert result["effective_power_W"] == pytest.approx(1510786.654878290)
        assert result["method_range_flags"] == []
    elif workflow["id"] == "hull-seakeeping":
        result = cfg["naval_arch"]["hull_seakeeping"]["result"]
        assert cfg["naval_arch"]["calculation"] == "hull_seakeeping"
        assert result["natural_roll_period_s"] == pytest.approx(24.072800169)
        assert result["natural_heave_period_s"] == pytest.approx(3.617618822)
        assert result["natural_pitch_period_s"] == pytest.approx(6.142299697)
        assert result["encounter_frequency_rad_s"] == pytest.approx(1.321916412)
        # Encounter frequency / heave natural frequency, damping ratio 0.05.
        r = 1.321916412 * 3.617618822 / (2 * math.pi)
        assert result["simple_heave_rao"] == pytest.approx(1 / math.hypot(1 - r**2, 0.1 * r))
        assert result["motion_sickness_incidence_pct"] == pytest.approx(8.485281374)
        assert result["significant_motion_m"] == pytest.approx(2.0)
    elif workflow["id"] == "propeller-rudder-interaction":
        block = cfg["propeller_rudder"]
        rows = block["result"]["rows"]
        assert block["result"]["metadata"]["method"] == "soding"
        assert len(rows) == 4

        zero = rows[0]
        assert zero["rudder_angle_deg"] == pytest.approx(0.0)
        assert zero["F_sway_N"] == pytest.approx(0.0, abs=1e-9)
        assert zero["F_yaw_Nm"] == pytest.approx(0.0, abs=1e-9)

        full = rows[-1]
        assert full["method"] == "soding"
        assert full["ship_speed_kn"] == pytest.approx(12.0)
        assert full["shaft_speed_rev_s"] == pytest.approx(2.0)
        assert full["rudder_angle_deg"] == pytest.approx(35.0)
        assert full["F_surge_N"] == pytest.approx(-23199.667135705)
        assert full["F_sway_N"] == pytest.approx(-73579.943704159)
        assert full["F_yaw_Nm"] == pytest.approx(3678997.185207926)
        # F_yaw == -x_R * F_sway for a rudder 50 m aft of the CG
        assert full["F_yaw_Nm"] == pytest.approx(full["F_sway_N"] * -50.0)

        # Force magnitude grows monotonically with rudder deflection.
        sway_mag = [abs(row["F_sway_N"]) for row in rows]
        assert sway_mag == sorted(sway_mag)

        sweep_csv = output_root / (
            "examples/workflows/propeller-rudder-interaction/results/"
            "propeller_rudder/propeller_rudder_sweep.csv"
        )
        table = pd.read_csv(sweep_csv)
        assert len(table) == 4
        assert table["F_sway_N"].iloc[-1] == pytest.approx(-73579.943704159)
    elif workflow["id"] in {
        "hydro-coefficients",
        "wave-spectra",
        "passing-ship",
    }:
        from tests.workflows.hydrodynamics_assertions import (
            assert_hydrodynamics_workflow,
        )

        assert_hydrodynamics_workflow(workflow["id"], cfg, output_root)
    elif workflow["id"] == "ct-hydraulics":
        results = cfg["ct_hydraulics"]["results"]
        summary = results["summary"]
        assert summary["hydrostatic_pressure_psi"] == pytest.approx(4376.0)
        assert summary["pump_pressure_psi"] == pytest.approx(2258.6)
        assert summary["downhole_pressure_psi"] == pytest.approx(6476.1)
        assert summary["equivalent_circulating_density_ppg"] == pytest.approx(8.567)
        ct = results["coiled_tubing"]
        assert ct["id_in"] == pytest.approx(1.482)
        assert ct["reynolds_number"] == pytest.approx(131177.7)
        assert ct["pressure_loss_psi"] == pytest.approx(1300.1)
    elif workflow["id"] == "rigging":
        groups = cfg["rigging"]["resolved_groups"]
        assert len(groups) == 1
        group = groups[0]
        assert group["label"] == "uta1_clump_weight"

        elements = {element["part_number"]: element for element in group["elements"]}
        assert set(elements) == {2038614, 1500, 1019533}

        # Shackle G2100 part 2038614 resolves to its crosby workbook row.
        g2100 = elements[2038614]
        assert g2100["category"] == "shackle"
        assert g2100["subcategory"] == "G2100"
        assert g2100["catalog_record"]["wll_te"] == pytest.approx(25.0)
        assert g2100["catalog_record"]["w_lb"] == pytest.approx(38.6)
        assert g2100["catalog_record"]["design_factor"] == 6

        # Sling 1500 (polyester endless round) resolves to its rated
        # capacities, width range, unit weight, and design factor.
        sling = elements[1500]
        assert sling["category"] == "sling"
        model = sling["model"]
        assert model["wll_vertical_lb"] == pytest.approx(15000.0)
        assert model["wll_choker_lb"] == pytest.approx(12000.0)
        assert model["wll_vertical_basket_90_deg_lb"] == pytest.approx(30000.0)
        assert model["min_width_in"] == pytest.approx(1.5)
        assert model["max_width_in"] == pytest.approx(3.0)
        assert model["weight_lb_per_ft"] == pytest.approx(0.45)
        assert model["design_factor"] == 5

        # Shackle G2130 part 1019533 resolves to its bolt-type anchor row.
        g2130 = elements[1019533]
        assert g2130["subcategory"] == "G2130"
        assert g2130["catalog_record"]["wll_te"] == pytest.approx(6.5)
        assert g2130["catalog_record"]["size_in"] == pytest.approx(0.875)

        summary_path = Path(cfg["rigging"]["summary_json"])
        summary_path = case_output_path(summary_path, writer_root, output_root)
        summary = yaml.safe_load(summary_path.read_text(encoding="utf-8"))
        assert summary["groups"][0]["label"] == "uta1_clump_weight"
    elif workflow["id"] == "flange-analysis":
        from digitalmodel.citations import resolve_wiki_path
        block = cfg["flange_analysis"]
        for key, value in {"Wm1": 32941, "Wm2": 164849, "Am": 8.242, "Ab": 9.056}.items():
            assert block["bolt_loads"][key] == pytest.approx(value, rel=0.001)
        for condition, values in {
            "operating": {"S_H": 5945, "S_R": 1759, "S_T": 1444},
            "seating": {"S_H": 28577, "S_R": 8454, "S_T": 6943},
        }.items():
            for name, value in values.items():
                assert block["conditions"][condition][name] == pytest.approx(value, rel=0.005)
        assert block["governing_utilization"] == pytest.approx(28577 / 30000, rel=0.005)
        assert block["screening_status"] == cfg["screening_status"] == "pass"
        for citation in block["citations"]:
            assert citation["code_id"] == "asme-viii-1-app2"
            assert citation["publisher"] == "ASME"
            assert citation["revision"] == "2019"
            assert citation["section"]
            assert resolve_wiki_path(citation["wiki_path"]) == REPO_ROOT / "knowledge" / citation["wiki_path"]
    elif workflow["id"] == "lifting-lug-design":
        block = cfg["lifting_lug"]
        # P = static * DAF * skew * consequence = 420 * 2.0 * 1.1 * 1.3
        assert block["design_load_kN"] == pytest.approx(1201.2)
        checks = {c["name"]: c for c in block["checks"]}
        assert set(checks) == {"pin_bearing", "net_tension", "shear_tearout"}
        # shear tear-out governs (0.40 Fy allowable) and fails
        assert block["governing_check"] == "shear_tearout"
        assert checks["shear_tearout"]["utilization"] == pytest.approx(
            1.51056338, rel=1e-6
        )
        # 400.4 / 319.5 and 234.609375 / 159.75 MPa
        assert checks["pin_bearing"]["utilization"] == pytest.approx(1.25320814)
        assert checks["net_tension"]["utilization"] == pytest.approx(234.609375 / 159.75)
        assert not any(check["passes"] for check in checks.values())
        # Full 70 mm shear ligaments, D3 effective net ligaments of 64 mm.
        assert checks["shear_tearout"]["demand_mpa"] == pytest.approx(214.5)
        assert checks["net_tension"]["demand_mpa"] == pytest.approx(234.609375)
        assert block["screening_status"] == "fail"
        assert cfg["screening_status"] == "fail"
    elif workflow["id"] == "inspection-planning":
        result = cfg["inspection_planning"]["result"]
        # CR = (11.0 - 8.5)/5 = 0.5 mm/yr; allowance = 8.5 - 6.0 = 2.5 mm
        assert result["corrosion_rate_mm_yr"] == pytest.approx(0.5)
        assert result["corrosion_allowance_remaining_mm"] == pytest.approx(2.5)
        # remaining life = 2.5 / 0.5 = 5.0 yr; half-life interval = 2.5 yr
        assert result["remaining_life_years"] == pytest.approx(5.0)
        assert result["half_life_interval_years"] == pytest.approx(2.5)
        # half-life (2.5) < code max (10) -> governs
        assert result["next_inspection_interval_years"] == pytest.approx(2.5)
        # 5.0 yr remaining < 10 yr required -> fail
        assert result["screening_status"] == "fail"
        assert cfg["screening_status"] == "fail"
    elif workflow["id"] == "span-rectification":
        result = cfg["span_rectification"]["result"]
        allowable = result["allowable_span_m"]
        # as-built 60 m span exceeds the 11.469 m allowable: five intermediate supports
        assert allowable == pytest.approx(11.469134, rel=1e-6)
        assert result["n_supports"] == 5
        assert result["actual_span_m"] == pytest.approx(60.0)
        assert result["rectification_required"] is True
        assert result["screening_status"] == "fail"
        assert cfg["screening_status"] == "fail"
        # n_supports = ceil(L_a / L_allow) - 1; equal sub-spans within allowable
        expected_subspans = math.ceil(60.0 / allowable)
        assert result["sub_span_count"] == expected_subspans
        assert result["n_supports"] == expected_subspans - 1
        assert result["resulting_sub_span_m"] == pytest.approx(60.0 / expected_subspans)
        assert result["resulting_sub_span_m"] <= allowable + 1e-9
    elif workflow["id"] == "weather-window":
        result = cfg["weather_window"]["result"]
        # 56 steps x 3 h = 168 h record; 41 steps below the 2.0 m limit
        assert result["record_hours"] == pytest.approx(168.0)
        # calm hours count every below-limit step; workability counts only
        # hours in windows of at least 48 h, and no window is that long
        assert result["calm_hours_pct"] == pytest.approx(100.0 * 41.0 / 56.0)
        assert result["workability_pct"] == pytest.approx(0.0)
        # four windows: 36, 30, 24, 33 h -> longest 36 h, mean 30.8 h
        assert result["longest_window_hours"] == pytest.approx(36.0)
        assert result["num_windows"] == 4
        # operation needs 48 h; longest window is 36 h -> no fit, fails
        assert result["operation_fits_window"] is False
        assert result["num_viable_windows"] == 0
        assert result["screening_status"] == "fail"
        assert cfg["screening_status"] == "fail"
        # calm hours (73%) clear the 50% requirement, but the target is judged
        # on usable-window workability (0%), which fails it as well
        assert result["calm_hours_pct"] >= result["required_workability_pct"]
        assert result["workability_pct"] < result["required_workability_pct"]
    elif workflow["id"] == "esp-pump-hydraulics":
        result = cfg["esp_pump_hydraulics"]["result"]
        # TDH = net lift + friction + discharge head
        assert result["net_lift_m"] == pytest.approx(1800.0)
        assert result["total_dynamic_head_m"] == pytest.approx(
            result["net_lift_m"]
            + result["friction_head_m"]
            + result["discharge_head_m"],
            rel=1e-12,
        )
        # stages = ceil(TDH / head_per_stage) = ceil(2425.4 / 6.0) = 405
        assert result["stages_required"] == math.ceil(
            result["total_dynamic_head_m"] / 6.0
        )
        assert result["stages_required"] == 405
        # brake power = stages * bhp_per_stage * SG
        assert result["brake_power_hp"] == pytest.approx(405 * 2.0 * 0.85)
        # stages exceed the 400 housing -> governing fail; motor + rate pass
        checks = {c["name"]: c for c in result["checks"]}
        assert checks["pump_stages"]["passes"] is False
        assert checks["motor_power"]["passes"] is True
        assert checks["rate_within_range"]["passes"] is True
        assert result["governing_check"] == "pump_stages"
        assert result["screening_status"] == "fail"
        assert cfg["screening_status"] == "fail"
    elif workflow["id"] == "fowt-mooring":
        result = cfg["fowt_mooring"]["result"]
        assert result["mbr_limit_m"] == pytest.approx(4.5)
        # the catenary radius at touchdown is below the MBR limit -> fails
        assert 0.0 < result["governing_bend_radius_m"] < result["mbr_limit_m"]
        assert result["passes"] is False
        assert result["margin_m"] == pytest.approx(
            result["governing_bend_radius_m"] - result["mbr_limit_m"]
        )
    elif workflow["id"] == "fowt-mooring-atlas-query":
        result = cfg["parametric_query"]["result"]
        # in-range point -> served interpolated utilisation, no escalation
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["screening_status"] == "fail"
        # 22 m offset, 4.5 m limit: catenary radius 2.377 m, utilisation 1.893;
        # the atlas tolerance is 10 %
        assert result["value"] == pytest.approx(4.5 / 2.3767, rel=0.10)
    elif workflow["id"] == "lifting-lug-atlas-query":
        result = cfg["parametric_query"]["result"]
        # in-range light-load / thick-plate point -> served utilisation, passes
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["screening_status"] == "pass"
        assert 0.0 < result["value"] < 1.0
    elif workflow["id"] == "esp-pump-atlas-query":
        result = cfg["parametric_query"]["result"]
        # in-range moderate-rate / shallow-lift point -> served utilisation, passes
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["screening_status"] == "pass"
        assert 0.0 < result["value"] < 1.0
    elif workflow["id"] == "weather-window-atlas-query":
        result = cfg["parametric_query"]["result"]
        # value class: interpolated planned-operability percentage, no verdict
        assert result["in_range"] is True
        assert result["response"] == "operability_pct"
        # operability is a percentage in (0, 100)
        assert 0.0 < result["value"] < 100.0
        lo, hi = result["confidence"]["band"]
        assert lo <= result["value"] <= hi
        assert "screening estimate" in result["disclaimer"].lower()
        assert result["provenance"]["atlas_id"]
    elif workflow["id"] == "span-rectification-atlas-query":
        result = cfg["parametric_query"]["result"]
        # in-range 11 m span / 0.7 m/s point. The in-line screen of DNV-RP-F105
        # (2006) Sec. 2.3.3 gives 12.358099 m at 0.7 m/s, so the utilisation is
        # 11 / 12.358099 = 0.8901; the atlas interpolates between 0.6 and 0.8 m/s.
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["screening_status"] == "pass"
        assert result["value"] == pytest.approx(11.0 / 12.358099, rel=0.01)
    elif workflow["id"] == "mudmat-bearing-atlas-query":
        result = cfg["parametric_query"]["result"]
        # in-range moderate-load / firm-clay point -> served utilisation, passes
        assert result["in_range"] is True
        assert result["response"] == "utilisation"
        assert result["screening_status"] == "pass"
        assert 0.0 < result["value"] < 1.0
    elif workflow["id"] == "inspection-planning-atlas-query":
        result = cfg["parametric_query"]["result"]
        # in-range point -> served interpolated remaining life (plain value).
        # _handle_value has no screening_status; assert what it actually returns.
        assert result["in_range"] is True
        assert result["response"] == "remaining_life_years"
        assert "screening_status" not in result
        assert math.isfinite(result["value"]) and result["value"] > 0.0
        band = result["confidence"]["band"]
        assert band[0] <= result["value"] <= band[1]
    elif workflow["id"] == "riser-fatigue-atlas-query":
        result = cfg["parametric_query"]["result"]
        # annual-damage class: interpolate annual damage -> life + DFF margin.
        assert result["in_range"] is True
        assert result["response"] == "fatigue_life_years"
        assert result["annual_damage"] > 0.0
        assert result["value"] > 0.0  # fatigue life (years)
        assert result["screening_status"] in {"pass", "fail"}
    elif workflow["id"] == "ffs-metal-loss":
        # workflow-API adoption row (workspace-hub#3285): the `ffs` route parks the
        # #1066 indexed 17-key FFSAssessmentResult.to_dict() on cfg["ffs"].
        result = cfg["ffs"]
        # #2180: the run also writes the dated HTML report into the case tree.
        report = output_root / "examples/workflows/ffs-metal-loss/results/ffs-metal-loss-report.html"
        assert Path(cfg["ffs_report_path"]) == report
        text = report.read_text(encoding="utf-8")
        for needle in ("LINE-001", "RE_RATE", "TAKE_MORE", "2026-09-25"):
            assert needle in text
        assert result["component_id"] == "LINE-001"
        assert result["assessment_type"] == "LML"  # 2-cell deep local thin spot
        # #5415 (PRO-121): t_c from the wall outside the spot gives RSF 0.803
        # (was 1.000 with t_c = t_min), below RSFa 0.9, so the line re-rates.
        assert result["verdict"] == "RE_RATE"
        assert result["rsf"] == pytest.approx(0.8032, abs=1e-4)
        # the measurement-sufficiency catch: an under-measured result is
        # provisional, so clearance is withheld (#3279 A11)
        assert result["sufficiency_status"] == "TAKE_MORE"
        assert result["passes"] is False
        assert result["t_nominal_in"] == pytest.approx(0.5)
        assert result["t_measured_min_in"] == pytest.approx(0.3)
        assert result["folias_factor"] >= 1.0
        assert set(result) == {
            "component_id", "assessment_type", "level_reached", "t_nominal_in",
            "t_min_in", "t_measured_min_in", "t_measured_avg_in", "fca_in", "rsf",
            "rsf_a", "folias_factor", "remaining_life_yr", "verdict",
            "rerated_pressure_psi", "sufficiency_status", "passes", "code_reference",
        }
    elif workflow["id"] == "buckling-parametric":
        # workflow-API adoption row (workspace-hub#3285-OWNED): the
        # buckling_parametric route writes a byte-stable results.json.
        result = cfg["buckling_parametric"]
        assert result["standard"] == "DNV-RP-C201"
        assert result["n_cases"] == 8  # 2 grades x 2 thk x 1 width x 1 length x 2 loads
        results_json = Path(result["outputs"]["results_json"])
        results_json = case_output_path(results_json, writer_root, output_root)
        payload = json.loads(results_json.read_text(encoding="utf-8"))
        assert payload["meta"]["n_cases"] == 8
        assert payload["meta"]["standard"] == "DNV-RP-C201"
        # timestamp=None => meta.generated_at omitted => byte-stable golden
        assert "generated_at" not in payload["meta"]
        assert len(payload["index"]) == 8
        assert set(payload["meta"]["grades"]) == {"Grade A", "AH36"}
    elif workflow["id"] == "mooring-design-mbl":
        # workflow-API adoption row (workspace-hub#3285): NEW `mooring_mbl` basename
        # (the reserved `mooring` arm is untouched). ABS dynamic SF + citation sidecar.
        result = cfg["mooring_mbl"]
        assert result["condition"] == "intact"
        assert result["safety_factor"] == pytest.approx(1.67)
        assert set(result["results"]) == {"R4_84mm_chain", "160mm_polyester"}
        for seg in result["results"].values():
            assert seg["utilisation_with_sf"] == pytest.approx(
                seg["utilisation_no_sf"] * result["safety_factor"], rel=1e-3
            )
        citations = result["citations"]
        assert len(citations) == 1
        assert citations[0]["code_id"] == "ABS-POSITION-MOORING"
        assert citations[0]["publisher"] == "ABS"
    elif workflow["id"] in FIELD_DEV_PRODUCTION_WORKFLOWS:
        assert_field_dev_production_workflow(workflow["id"], cfg)
    elif workflow["id"] == "viv-parametric-screening":
        # Synthetic DNV-RP-C205 VIV screening base case (#1505): D=0.2032 m, V=1.0 m/s,
        # span=60 m -> cross-flow lock-in at mode 2, A/D ~= 0.98.
        res = cfg["viv_parametric_screening"]
        assert res["standard"].startswith("DNV-RP-C205")
        assert res["lock_in"] is True and res["screening_pass"] is False
        assert res["critical_mode"] == 2
        assert res["a_d_ratio"] == pytest.approx(0.9617, abs=1e-3)
        assert res["fatigue_proxy"] > 0.0
    elif workflow["id"] == "ffs-campaign-demo":
        result = cfg["ffs_campaign"]
        # #5415 (PRO-121): PIPE-02 risk 6 -> 12; PIPE-03 re-rates instead of REPAIR.
        assert [r["risk_score"] for r in result["rbi_rank_register"]] == [25, 20, 15, 12, 1]
        assert len(result["sufficiency"]) == 5
        assert set(result["repair_recommendations"]) == {"PIPE-04"}
        report = (output_root / workflow["outputs"][0]).read_text(encoding="utf-8")
        assert report == result["report_html"]
        saved = yaml.safe_load((input_path.parent / "results/input.yml").read_text(encoding="utf-8"))
        assert saved["ffs_campaign"] == result
    elif workflow["id"] == "api579-part9-crack-fad":
        result = cfg["api579_part9_crack_fad"]
        assert result["measurement_sufficiency"]["status"] == "COMPLETE_FOR_REVIEW"
        assert result["measurement_sufficiency"]["issues"] == []
        assert len(result["checks"]) == 7
        assert all(check["status"] == "NOT_EVALUATED" for check in result["checks"])
        assert result["verdict"] == "NOT_EVALUATED"
        assert result["acceptable"] is None
        assert result["kr"] is result["lr"] is None
        assert "report_html" not in result and "written_path" not in result
        report = Path(cfg["part9_report"]["written_path"])
        assert report.read_text(encoding="utf-8") == cfg["part9_report"]["report_html"]
    elif workflow["id"] == "api579-pitting-screen":
        assert cfg["api579_pitting_screen"]["level2"]["rsf"] == pytest.approx(0.9569915955570703)
    elif workflow["id"] == "api579-coverage-screen":
        result = cfg["api579_coverage_screen"]
        assert result["verdict"] == "NOT_EVALUATED"
        assert [
            (row["part"], row["evidence_status"], row["missing_evidence"], row["verdict"])
            for row in result["assessments"]
        ] == [
            (8, "RECORDED", [], "NOT_EVALUATED"),
            (14, "INCOMPLETE", ["inspection_data"], "NOT_EVALUATED"),
            (
                13, "INCOMPLETE",
                ["design_data", "operating_history", "inspection_data"],
                "NOT_EVALUATED",
            ),
            (
                11, "INCOMPLETE",
                ["design_data", "operating_history", "inspection_data"],
                "NOT_EVALUATED",
            ),
        ]
    elif workflow["id"] == "api579-dent-screen":
        assert cfg["api579_dent_screen"]["assessment"]["strain"]["eps_max"] == pytest.approx(0.06783176356360013)
    elif workflow["id"] == "riser-joint-ffs":
        result = cfg["riser_joint_ffs"]
        assert len(result["scans"]) == len(result["placements"]) == 4
        assert result["rollup"]["n_joints"] == 26
        assert len(result["provenance"]["sources"]) == 6
    elif workflow["id"] == "hull-wastage-screen":
        result = cfg["hull_wastage_screen"]["result"]
        assert result["elements"][0]["renewal_mm"] == pytest.approx(10.6)
        assert result["elements"][0]["status"] == "MONITOR"
        assert result["verdict"] == "SUBSTANTIAL CORROSION MONITOR"
        assert result["ingestion"]["record_count"] == 5
        assert result["checks"]["global"]["status"] == "ACCEPT"
        assert result["checks"]["buckling"]["governing_mode"] == "column"  # DNV-RP-C201 Sec. 7.7.1 (#5173)
        assert result["checks"]["pitting"]["fields"]["bottom"]["intensity_percent"] == 10
        outputs = [output_root / output for output in workflow["outputs"]]
        numeric, report = outputs
        assert json.loads(numeric.read_text(encoding="utf-8")) == result
        html = report.read_text(encoding="utf-8")
        assert "Hull-structure wastage analysis" in html
        assert result["verdict"] in html and "SCATTERED" in html
        retained = {path: path.read_bytes() for path in outputs}
        with pytest.raises(FileExistsError, match="retain previous analysis"):
            engine(inputfile=str(input_path))
        assert {path: path.read_bytes() for path in outputs} == retained
    elif workflow["id"] == "platform-screen":
        payload = cfg["platform_screen"]
        result = payload["result"]
        summary = output_root / workflow["outputs"][0]
        assert json.loads(summary.read_text(encoding="utf-8"))["screening_status"] == "PASS"
        assert result["overall_verdict"] == "PASS" and not result["not_evaluated"]
        assert len(result["table"]) == 9
        stab = result["engines"]["stability"]
        # Ring hull at 20 m: (2 x 72 x 12 x 8 + 2 x 12 x 48 x 8 + 4 x 12 x 12 x 12) m3 x 1.025 t/m3.
        assert stab["displacement_t"] == pytest.approx(29952.0 * 1.025, rel=1e-12)
        # Seven of eight 16 x 11 x 7 m tanks, 98 % usable, 1.025 t/m3.
        assert stab["ballast_usable_with_one_unavailable_t"] == pytest.approx(7 * 16 * 11 * 7 * 0.98 * 1.025)
        assert stab["ballast_required_t"] == pytest.approx(stab["displacement_t"] - stab["loads"]["total_t"])
        assert result["governing_check"] == "ballast needed within the tanks, largest tank unavailable"
        assert result["sensitivity"]["moves_governing_margin_most"] == "draft_m"
    elif workflow["id"] == "code-sensitivity":
        result = cfg["code_sensitivity"]["result"]
        summary = json.loads((output_root / workflow["outputs"][0]).read_text(encoding="utf-8"))
        assert summary["result"] == json.loads(json.dumps(result))
        assert result["chosen_code"] == "API RP 1111"
        rows = {row["code"]: row for row in result["codes"]}
        # API RP 1111 line pipe at 10 MPa: 29.05 MPa allowed (code-variation study, pressure containment).
        assert 10.0 / rows["API RP 1111"]["value"] == pytest.approx(29.05, abs=0.005)
        assert result["highest"]["code"] == "ISO 13623" and not result["verdict_changes"]
        assert {c["code"] for c in result["not_comparable"]} >= {"DNV-ST-F201", "API RP 2RD", "API STD 2RD"}
    elif workflow["id"] == "pipeline-corroded-defect-screen":
        result = cfg["pipeline_defect_screen"]
        assert len(result["methods"]) == 6
        assert all("applicability" in row for row in result["methods"])
        rstreng = next(row for row in result["methods"] if row["method"] == "RSTRENG")
        assert rstreng["margin"] == pytest.approx(1.031735167224636, rel=1e-12)
        report = (Path(cfg["Analysis"]["result_folder"]) / result["report_file"]).read_text(encoding="utf-8")
        assert "Method comparison" in report
        assert all(path in report for path in result["validation_records"])
    elif workflow["id"] == "ship-design-seasam":
        rows = pd.read_csv(Path(cfg["Analysis"]["result_folder"]) / "input_combined_fatigue.csv")
        rows = rows.set_index("element")
        # Element 1300: 200 x 2.5 cycles of 31.0132 - 24.28715 = 6.72605 MPa on
        # N = 1.51949753540689e12 / dS^3 (#785).
        assert rows.loc[1300.0, "lcf_damage"] == pytest.approx(
            200 * 2.5 * 6.72605**3 / 1.51949753540689e12, rel=1e-9)
        assert rows.loc[1488.0, "status"].startswith("NOT_EVALUATED")
        assert pd.isna(rows.loc[1488.0, "lcf_damage"])
    elif workflow["id"] == "mudmat-installation":
        golden = REPO_ROOT / "examples/demos/gtm/tests/fixtures/golden/demo_03_baseline_results.json"
        expected = json.loads(golden.read_text(encoding="utf-8"))
        summary = output_root / workflow["outputs"][-1]
        saved = json.loads(summary.read_text(encoding="utf-8"))
        assert saved["cases"] == expected["cases"]
        assert saved["counts"] == {"GO": 174, "MARGINAL": 6}
        assert saved["screening_status"] == cfg["screening_status"] == "warning"
    elif workflow["id"] == "rao-read-across":
        # #711: the plots go inside results/, one amplitude and one phase per vessel.
        results = Path(cfg["Analysis"]["result_folder"])
        assert sorted(p.name for p in results.glob("*.html")) == sorted(
            Path(output).name for output in workflow["outputs"]
        )
        assert not list(results.parent.glob("results*.html"))
        for output in workflow["outputs"]:
            html = (output_root / output).read_text(encoding="utf-8")
            kind = "Amplitude" if output.endswith("_amp.html") else "Phase"
            assert f"{kind} RAOs, Draught: operating" in html
    else:
        raise AssertionError(f"Missing workflow assertion for {workflow['id']}")


def test_hull_wastage_registry_ignores_caller_argv(monkeypatch, tmp_path):
    """Caller flags must not override the example's analysis configuration."""
    workflow = next(row for row in _load_registry() if row["id"] == "hull-wastage-screen")
    monkeypatch.setattr("sys.argv", ["pytest", "-q", "--hull_wastage_screen", "invalid"])
    test_workflow_registry(workflow, monkeypatch, tmp_path)


def test_wellpath_minimum_curvature_textbook_case(tmp_path):
    input_path = tmp_path / "wellpath.yml"
    input_path.write_text(
        yaml.safe_dump(
            {
                "basename": "wellpath",
                "wellpath": {
                    "stations": [
                        {
                            "measured_depth_m": 0.0,
                            "inclination_deg": 0.0,
                            "azimuth_deg": 0.0,
                        },
                        {
                            "measured_depth_m": 100.0,
                            "inclination_deg": 30.0,
                            "azimuth_deg": 0.0,
                        },
                    ],
                    "output_dir": "results",
                },
                "default": {
                    "log_level": "INFO",
                    "config": {"overwrite": {"output": True}},
                },
            }
        ),
        encoding="utf-8",
        newline="\n",
    )

    cfg = engine(inputfile=str(input_path))
    survey = pd.read_csv(tmp_path / "results" / "wellpath_wellpath.csv")

    assert cfg["wellpath"]["total_depth"] == pytest.approx(100.0)
    assert survey.loc[1, "tvd"] == pytest.approx(95.4929658551)
    assert survey.loc[1, "north"] == pytest.approx(25.5872630837)
    assert survey.loc[1, "east"] == pytest.approx(0.0, abs=1.0e-12)
    assert survey.loc[1, "dls"] == pytest.approx(9.0)


def test_wave_spectrum_pierson_moskowitz_engine_textbook_check(tmp_path):
    input_path = tmp_path / "wave_spectrum.yml"
    input_path.write_text(
        yaml.safe_dump(
            {
                "basename": "wave_spectrum",
                "wave_spectrum": {
                    "spectrum": "pierson_moskowitz",
                    "Hs": 2.5,
                    "Tp": 8.0,
                    "frequency_grid": {
                        "units": "rad_s",
                        "start": 0.2,
                        "stop": 2.5,
                        "num": 231,
                    },
                    "output_dir": "results",
                },
                "default": {
                    "log_level": "INFO",
                    "config": {"overwrite": {"output": True}},
                },
            }
        ),
        encoding="utf-8",
        newline="\n",
    )

    cfg = engine(inputfile=str(input_path))
    spectrum = pd.read_csv(tmp_path / "results" / "wave_spectrum_spectrum.csv")
    omega_p = 2.0 * math.pi / 8.0

    assert cfg["wave_spectrum"]["spectrum"] == "pierson_moskowitz"
    assert cfg["wave_spectrum"]["Hs_check"] == pytest.approx(2.5, rel=0.05)
    assert cfg["wave_spectrum"]["peak_frequency"] == pytest.approx(omega_p, abs=0.02)
    assert spectrum.loc[spectrum["S"].idxmax(), "frequency"] == pytest.approx(
        cfg["wave_spectrum"]["peak_frequency"]
    )


def test_synthetic_rope_tn_curve_matches_dnv_os_e301_table_f3(tmp_path):
    """AC6 validation gate: the polyester tension-tension T-N leg reproduces the
    DNV-OS-E301 (Oct 2010) Table F3 design curve  N = aD * R^(-m), with
    aD = 0.259, m = 13.46 and R = tension range / characteristic strength (MBL).
    The curve is range-only (mean_load_knockdown = 0), so allowable_cycles must
    equal aD * R^(-m) exactly for each bin."""
    a_d, m = 0.259, 13.46
    mbl = 10000.0
    ranges = [500.0, 1000.0, 2000.0]  # R = 0.05, 0.10, 0.20
    input_path = tmp_path / "synthetic_rope.yml"
    input_path.write_text(
        yaml.safe_dump(
            {
                "basename": "synthetic_rope_mooring_fatigue",
                "synthetic_rope_mooring_fatigue": {
                    "design_life_years": 20.0,
                    "dff": 60.0,
                    "creep_safety_factor": 3.0,
                    "tn_curve": {
                        "intercept": a_d,
                        "slope": m,
                        "mean_load_knockdown": 0.0,
                    },
                    "creep": {
                        "reference_life_years": 100.0,
                        "load_ratio_ref": 0.30,
                        "decades_per_load_ratio": 6.0,
                    },
                    "min_tension": {"min_ratio_allow": 0.05},
                    "output_dir": "results",
                    "lines": [
                        {
                            "id": "polyester-val",
                            "material": "POLYESTER",
                            "MBL_kN": mbl,
                            "mean_tension_kN": 2000.0,
                            "min_tension_kN": 1000.0,
                            "tension_range_bins": [
                                {"tension_range_kN": r, "n_cycles": 1000.0}
                                for r in ranges
                            ],
                        }
                    ],
                },
                "default": {
                    "log_level": "INFO",
                    "config": {"overwrite": {"output": True}},
                },
            }
        ),
        encoding="utf-8",
        newline="\n",
    )

    engine(inputfile=str(input_path))
    results = pd.read_csv(
        tmp_path / "results" / "synthetic_rope_synthetic_rope_mooring_fatigue.csv"
    )

    for _, row in results.iterrows():
        expected_n = a_d * row["normalised_range"] ** (-m)
        assert row["allowable_cycles"] == pytest.approx(expected_n, rel=1e-9)
    # Published anchor: R = 0.10 -> N = 0.259 * 10^13.46
    anchor = results.loc[results["normalised_range"].round(6) == 0.10].iloc[0]
    assert anchor["allowable_cycles"] == pytest.approx(a_d * 10**13.46, rel=1e-9)


def test_spectral_fatigue_workflow_matches_narrow_band_closed_form(tmp_path):
    """AC6 validation gate: the spectral-fatigue workflow faithfully wires the
    validated digitalmodel.fatigue.spectral_fatigue library — the per-location
    annual damage equals a direct narrow-band (Rayleigh, Bendat 1964) library
    call on the same PSD and S-N curve."""
    from digitalmodel.fatigue.spectral_fatigue import (
        compute_spectral_moments,
        narrow_band_damage,
    )

    frequency = [0.04, 0.08, 0.10, 0.12, 0.20, 0.40]
    psd = [40.0, 900.0, 1800.0, 1100.0, 120.0, 8.0]
    sn_slope, sn_log_intercept = 3.0, 12.164

    input_path = tmp_path / "spectral.yml"
    input_path.write_text(
        yaml.safe_dump(
            {
                "basename": "spectral_fatigue",
                "spectral_fatigue": {
                    "design_life_years": 20.0,
                    "dff": 3.0,
                    "method": "narrow_band",
                    "sn_curve": {
                        "slope": sn_slope,
                        "log_intercept": sn_log_intercept,
                    },
                    "output_dir": "results",
                    "locations": [
                        {
                            "id": "detail-a",
                            "sea_states": [
                                {
                                    "occurrence_fraction": 1.0,
                                    "frequency_Hz": frequency,
                                    "stress_psd_MPa2_Hz": psd,
                                }
                            ],
                        }
                    ],
                },
                "default": {
                    "log_level": "INFO",
                    "config": {"overwrite": {"output": True}},
                },
            }
        ),
        encoding="utf-8",
        newline="\n",
    )

    cfg = engine(inputfile=str(input_path))

    moments = compute_spectral_moments(frequency, psd)
    expected = narrow_band_damage(moments, sn_slope, sn_log_intercept).damage_per_year

    location = cfg["spectral_fatigue"]["locations"][0]
    assert location["annual_damage"] == pytest.approx(expected, rel=1e-9)
    assert location["fatigue_life_years"] == pytest.approx(1.0 / expected, rel=1e-9)


def test_rao_spectral_fatigue_constant_rao_matches_fixed_gain_screening(tmp_path):
    """AC6 validation gate for rao-spectral-fatigue: a *constant* stress RAO
    H(f) = g must reduce the RAO transfer S_stress(f) = |H(f)|^2 * S_wave(f) to
    the validated fixed-gain atlas screening model
    parametric.generate._spectral_fatigue_annual_damage (constant
    stress_gain_MPa_per_m). The generalisation must agree exactly with the
    special case it generalises."""
    from digitalmodel.parametric.generate import _spectral_fatigue_annual_damage

    gain = 18.0  # MPa per m of wave amplitude (constant RAO)
    hs, tp, gamma = 3.5, 10.0, 3.3
    sn_slope, sn_log_intercept = 3.0, 12.164

    input_path = tmp_path / "rao_spectral.yml"
    input_path.write_text(
        yaml.safe_dump(
            {
                "basename": "rao_spectral_fatigue",
                "rao_spectral_fatigue": {
                    "design_life_years": 25.0,
                    "dff": 3.0,
                    "method": "dirlik",
                    "sn_curve": {"slope": sn_slope, "log_intercept": sn_log_intercept},
                    "output_dir": "results",
                    "locations": [
                        {
                            "id": "detail-a",
                            # constant RAO -> H(f) = gain everywhere
                            "rao_frequency_Hz": [0.0, 0.1, 0.2, 0.4],
                            "rao_stress_MPa_per_m": [gain, gain, gain, gain],
                            "sea_states": [
                                {
                                    "occurrence_fraction": 1.0,
                                    "wave_spectrum": {
                                        "type": "jonswap",
                                        "Hs": hs,
                                        "Tp": tp,
                                        "gamma": gamma,
                                    },
                                }
                            ],
                        }
                    ],
                },
                "default": {
                    "log_level": "INFO",
                    "config": {"overwrite": {"output": True}},
                },
            }
        ),
        encoding="utf-8",
        newline="\n",
    )

    cfg = engine(inputfile=str(input_path))

    # The RAO caller samples the qualified response grid (#4094, PRO-93); the
    # fixed-gain atlas caller keeps its stated 2.0 rad/s truncation. On the same
    # grid the constant RAO still reduces exactly to the fixed-gain model.
    from unittest import mock

    from digitalmodel.hydrodynamics import wave_spectra

    with mock.patch.object(wave_spectra, "LEGACY_FREQ_MAX", wave_spectra.RESPONSE_FREQ_MAX), \
            mock.patch.object(wave_spectra, "LEGACY_N_POINTS", wave_spectra.RESPONSE_N_POINTS):
        expected = _spectral_fatigue_annual_damage(
            {"Hs": hs, "Tp": tp},
            gamma=gamma,
            stress_gain_MPa_per_m=gain,
            sn_slope=sn_slope,
            sn_intercept=sn_log_intercept,
        )

    location = cfg["rao_spectral_fatigue"]["locations"][0]
    assert location["annual_damage"] == pytest.approx(expected, rel=1e-9)
    # A constant gain keeps the omega**-5 wave tail, so the damage still moves by
    # more than 1 % when the grid is doubled: reported as not qualified.
    assert location["grid_qualified"] is False
    assert location["grid_doubling_damage_changes"][0] > 0.01
    assert location["fatigue_life_years"] == pytest.approx(1.0 / expected, rel=1e-9)
    assert cfg["rao_spectral_fatigue"]["wave_to_stress_transfer"] == (
        "S_stress(f) = |H(f)|**2 * S_wave(f)"
    )


def test_vessel_seakeeping_significant_amplitude_matches_library(tmp_path):
    """AC6 validation gate for vessel-seakeeping: the workflow's per-sea-state
    significant motion amplitude must equal an independent computation through
    the validated digitalmodel.hydrodynamics.seakeeping primitives
    (compute_response_spectrum -> spectral_moments -> significant_amplitude) on
    the same RAO and JONSWAP spectrum -- i.e. the workflow faithfully wires the
    tested library, not a re-implementation."""
    import numpy as np

    from digitalmodel.hydrodynamics.seakeeping import (
        compute_response_spectrum,
        significant_amplitude,
        spectral_moments,
    )
    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    freqs = [0.3, 0.5, 0.7, 0.9, 1.1]
    rao = [1.0, 0.8, 0.5, 0.25, 0.1]
    hs, tp, gamma = 3.0, 11.0, 3.3

    input_path = tmp_path / "vessel_seakeeping.yml"
    input_path.write_text(
        yaml.safe_dump(
            {
                "basename": "vessel_seakeeping",
                "vessel_seakeeping": {
                    "vessel": "unit-test",
                    "spectrum_type": "jonswap",
                    "gamma": gamma,
                    "required_operability_pct": 95.0,
                    "output_dir": "results",
                    "rao_frequency_rad_s": freqs,
                    "sea_states": [{"hs": hs, "tp": tp, "probability": 1.0}],
                    "dofs": [
                        {
                            "name": "heave",
                            "unit": "m",
                            "rao_amplitude": rao,
                            "criterion": 2.0,
                        }
                    ],
                },
                "default": {
                    "log_level": "INFO",
                    "config": {"overwrite": {"output": True}},
                },
            }
        ),
        encoding="utf-8",
        newline="\n",
    )

    cfg = engine(inputfile=str(input_path))

    # Independent recomputation through the library primitives on a converged
    # grid, with the RAO linear between its samples.
    omega, s_wave = WaveSpectra().jonswap(
        hs=hs,
        tp=tp,
        gamma=gamma,
        freq_min=freqs[0],
        freq_max=freqs[-1],
        n_points=20001,
    )
    s_resp = compute_response_spectrum(np.interp(omega, freqs, rao), s_wave)
    m0 = spectral_moments(omega, s_resp, orders=[0])[0]
    expected_sig = significant_amplitude(m0)

    results_path = Path(cfg["vessel_seakeeping"]["results_csv"])
    if not results_path.is_absolute():
        results_path = REPO_ROOT / results_path
    results = pd.read_csv(results_path)
    heave_row = results[results["dof"] == "heave"].iloc[0]
    assert heave_row["significant_amplitude"] == pytest.approx(expected_sig, rel=1e-3)
    assert cfg["vessel_seakeeping"]["response_transfer"] == (
        "S_response(w) = |RAO(w)|^2 * S_wave(w)"
    )


def test_mudmat_bearing_capacity_factors_match_brinch_hansen():
    """AC6 validation gate for mudmat-bearing-capacity: the bearing-capacity
    factors reproduce the closed-form Brinch Hansen / DNV-RP-C212 expressions,
    and a drained strip-footing q_ult equals a direct hand computation through
    those factors and the general bearing-capacity equation."""
    from digitalmodel.geotechnical.mudmat import (
        bearing_capacity_factors,
        mudmat_bearing_capacity,
    )

    # undrained limit: Nc = 2 + pi, Nq = 1, Ngamma = 0
    nc0, nq0, ng0 = bearing_capacity_factors(0.0)
    assert nc0 == pytest.approx(2.0 + math.pi)
    assert nq0 == pytest.approx(1.0)
    assert ng0 == pytest.approx(0.0)

    # drained: closed-form factors at phi = 30 deg
    phi = 30.0
    nc, nq, ng = bearing_capacity_factors(phi)
    phir = math.radians(phi)
    exp_nq = math.exp(math.pi * math.tan(phir)) * math.tan(math.pi / 4 + phir / 2) ** 2
    assert nq == pytest.approx(exp_nq, rel=1e-12)
    assert nc == pytest.approx((exp_nq - 1.0) / math.tan(phir), rel=1e-12)
    assert ng == pytest.approx(1.5 * (exp_nq - 1.0) * math.tan(phir), rel=1e-12)

    # drained square footing, cohesionless: q_ult reproduced by hand from the
    # general equation with the workflow's own shape/depth factors.
    res = mudmat_bearing_capacity(
        width_b_m=5.0,
        length_l_m=5.0,
        embedment_depth_m=1.0,
        condition="drained",
        submerged_unit_weight_kn_m3=9.0,
        vertical_load_kn=1000.0,
        friction_angle_deg=phi,
        effective_cohesion_kpa=0.0,
    )
    sc, sq, sg = (res.shape_factors[k] for k in ("sc", "sq", "sgamma"))
    dc, dq, dg = (res.depth_factors[k] for k in ("dc", "dq", "dgamma"))
    p0 = 9.0 * 1.0
    expected = (
        0.0 * nc * sc * dc
        + p0 * nq * sq * dq
        + 0.5 * 9.0 * res.effective_width_m * ng * sg * dg
    )
    assert res.q_ult_kpa == pytest.approx(expected, rel=1e-12)


def test_lifting_lug_checks_match_closed_form():
    """AC6 validation gate for lifting-lug-design: the bearing, net-tension and
    shear tear-out demands equal the closed-form AISC padeye expressions, and
    the allowables are the AISC factors on yield (0.90 / 0.45 / 0.40 Fy)."""
    from digitalmodel.lifting_lug.workflow import design_load_kn, lug_checks

    fy = 355.0
    t = 40.0
    d_pin, d_hole, r_outer = 75.0, 80.0, 110.0
    p = design_load_kn(420.0, 2.0, 1.1, 1.0)
    assert p == pytest.approx(924.0)

    checks = {c.name: c for c in lug_checks(p, t, d_pin, d_hole, r_outer, fy)}
    p_n = p * 1.0e3
    ligament = r_outer - d_hole / 2.0

    assert checks["pin_bearing"].demand_mpa == pytest.approx(
        p_n / (d_pin * t), rel=1e-12
    )
    assert checks["pin_bearing"].allowable_mpa == pytest.approx(0.90 * fy, rel=1e-12)
    assert checks["net_tension"].demand_mpa == pytest.approx(
        p_n / (2.0 * t * min(ligament, 4 * t, .8 * d_hole)), rel=1e-12
    )
    assert checks["net_tension"].allowable_mpa == pytest.approx(0.45 * fy, rel=1e-12)
    assert checks["shear_tearout"].demand_mpa == pytest.approx(
        p_n / (2.0 * t * ligament), rel=1e-12
    )
    assert checks["shear_tearout"].allowable_mpa == pytest.approx(0.40 * fy, rel=1e-12)
    # utilisation = demand / allowable
    for c in checks.values():
        assert c.utilization == pytest.approx(c.demand_mpa / c.allowable_mpa, rel=1e-12)


def test_inspection_planning_half_life_rule_closed_form():
    """AC6 validation gate for inspection-planning: remaining life and the
    next-inspection interval reproduce the closed-form API 510/570/653 rules,
    including the half-life cap and the t<=t_min repair flag."""
    from digitalmodel.asset_integrity.inspection_planning import (
        corrosion_rate_mm_yr,
        plan_inspection,
    )

    # corrosion rate from two readings
    assert corrosion_rate_mm_yr(11.0, 8.5, 5.0) == pytest.approx(0.5)

    # half-life governs (remaining life / 2 < code max)
    p = plan_inspection(
        current_mm=8.5,
        required_mm=6.0,
        code_max_interval_years=10.0,
        previous_mm=11.0,
        years_between=5.0,
    )
    assert p.corrosion_rate_mm_yr == pytest.approx(0.5)
    assert p.remaining_life_years == pytest.approx((8.5 - 6.0) / 0.5)
    assert p.half_life_interval_years == pytest.approx(p.remaining_life_years / 2.0)
    assert p.next_inspection_interval_years == pytest.approx(
        min(p.remaining_life_years / 2.0, 10.0)
    )

    # code maximum governs when half the remaining life exceeds it
    p2 = plan_inspection(
        current_mm=20.0,
        required_mm=6.0,
        code_max_interval_years=10.0,
        corrosion_rate=0.1,
    )
    assert p2.remaining_life_years == pytest.approx(140.0)
    assert p2.next_inspection_interval_years == pytest.approx(10.0)  # capped
    assert p2.screening_status == "pass"

    # already below t_min -> immediate repair flag
    p3 = plan_inspection(
        current_mm=5.5,
        required_mm=6.0,
        code_max_interval_years=10.0,
        corrosion_rate=0.2,
    )
    assert p3.next_inspection_interval_years == 0.0
    assert p3.screening_status == "fail"


def test_span_rectification_support_count_closed_form():
    """AC6 validation gate for span-rectification: the equal-sub-span support
    count reproduces the closed-form rule n_supports = ceil(L_a/L_allow) - 1,
    every resulting sub-span is within the allowable, and L_a <= L_allow needs
    no rectification."""
    from digitalmodel.subsea.pipeline.span_rectification import design_rectification

    # over-long span: 60 m vs 12.378 m allowable -> 5 sub-spans, 4 supports
    allowable = 12.378282602855869
    r = design_rectification(60.0, allowable)
    assert r["rectification_required"] is True
    assert r["sub_span_count"] == math.ceil(60.0 / allowable)  # = 5
    assert r["n_supports"] == r["sub_span_count"] - 1  # = 4
    assert r["resulting_sub_span_m"] == pytest.approx(60.0 / r["sub_span_count"])
    assert r["resulting_sub_span_m"] <= allowable + 1e-9

    # exact multiple: 24 m vs 12 m -> 2 sub-spans, 1 support, sub-span == allowable
    r2 = design_rectification(24.0, 12.0)
    assert r2["sub_span_count"] == 2
    assert r2["n_supports"] == 1
    assert r2["resulting_sub_span_m"] == pytest.approx(12.0)

    # within allowable: no rectification
    r3 = design_rectification(10.0, 12.0)
    assert r3["rectification_required"] is False
    assert r3["n_supports"] == 0
    assert r3["resulting_sub_span_m"] == pytest.approx(10.0)


def test_liquefaction_seed_idriss_closed_form():
    """AC6 validation gate for liquefaction-triggering: rd, MSF, CSR, CRR7.5 and
    the factor of safety reproduce the closed-form Seed-Idriss / Youd 2001
    expressions, and (N1)60cs >= 30 is treated as non-liquefiable."""
    from digitalmodel.geotechnical.liquefaction import (
        assess_liquefaction,
        cyclic_resistance_ratio_75,
        cyclic_stress_ratio,
        magnitude_scaling_factor,
        stress_reduction_factor,
    )

    # rd piecewise (Liao & Whitman 1986)
    assert stress_reduction_factor(3.0) == pytest.approx(1.0 - 0.00765 * 3.0)
    assert stress_reduction_factor(15.0) == pytest.approx(1.174 - 0.0267 * 15.0)
    # MSF = 10^2.24 / Mw^2.56 (Youd et al. 2001 Eq. 24, #9689)
    assert magnitude_scaling_factor(7.0) == pytest.approx(10**2.24 / 7.0**2.56)
    # CSR closed form
    rd = stress_reduction_factor(3.0)
    assert cyclic_stress_ratio(0.25, 54.0, 34.0, rd) == pytest.approx(
        0.65 * 0.25 * (54.0 / 34.0) * rd
    )
    # CRR7.5 closed form for N=8
    n = 8.0
    expected_crr = (
        1.0 / (34.0 - n) + n / 135.0 + 50.0 / (10.0 * n + 45.0) ** 2 - 1.0 / 200.0
    )
    assert cyclic_resistance_ratio_75(n) == pytest.approx(expected_crr)
    # (N1)60cs >= 30 -> non-liquefiable cap
    assert cyclic_resistance_ratio_75(35.0) == pytest.approx(2.0)

    # full layer FS = (CRR/CSR) * MSF
    res = assess_liquefaction(
        pga_g=0.25,
        magnitude=7.0,
        layers=[
            {
                "depth_m": 3.0,
                "sigma_v_kpa": 54.0,
                "sigma_v_eff_kpa": 34.0,
                "N1_60cs": 8.0,
            }
        ],
        required_factor_of_safety=1.2,
    )
    layer = res.layers[0]
    expected_fs = (expected_crr / layer.csr) * magnitude_scaling_factor(7.0)
    assert layer.factor_of_safety == pytest.approx(expected_fs, rel=1e-12)
    assert layer.liquefies is True
    assert res.screening_status == "fail"


def test_weather_window_persistence_and_fit_closed_form():
    """AC6 validation gate for weather-window: window extraction, workability and
    the window-fit verdict match a direct hand computation, and the workflow
    reuses the tested analyse_persistence for the window statistics."""
    import numpy as np

    from digitalmodel.orcaflex.weather_window import analyse_persistence
    from digitalmodel.weather_window.workflow import (
        assess_weather_window,
        window_lengths_hours,
    )

    dt = 3.0
    limit = 2.0
    # below-limit runs of 3 and 2 steps separated by an above-limit step
    series = [1.0, 1.0, 1.0, 3.0, 1.5, 1.5, 3.0]
    windows = window_lengths_hours(series, limit, dt)
    assert windows == [9.0, 6.0]  # 3*3 h and 2*3 h

    res = assess_weather_window(
        series, hs_limit=limit, required_duration_hours=9.0, time_step_hours=dt
    )
    # calm hours = 5 below-limit steps / 7 total; workability counts only the
    # 9 h window that meets the 9 h requirement = 3 steps / 7 total
    assert res["calm_hours_pct"] == pytest.approx(100.0 * 5.0 / 7.0)
    assert res["workability_pct"] == pytest.approx(100.0 * 3.0 / 7.0)
    assert res["longest_window_hours"] == pytest.approx(9.0)
    assert res["num_viable_windows"] == 1  # only the 9 h window meets 9 h
    assert res["operation_fits_window"] is True
    assert res["screening_status"] == "pass"

    # reuses analyse_persistence: window stats agree with a direct library call
    persistence = analyse_persistence(np.asarray(series, dtype=float), limit, dt)
    assert res["longest_window_hours"] == pytest.approx(persistence.max_window_hours)
    assert res["num_windows"] == persistence.num_windows

    # a longer required duration than any window -> fail
    res2 = assess_weather_window(
        series, hs_limit=limit, required_duration_hours=12.0, time_step_hours=dt
    )
    assert res2["operation_fits_window"] is False
    assert res2["screening_status"] == "fail"


def test_weather_window_workability_target_excludes_short_runs():
    """MCP weather_window reference case, 6 h and 12 h runs in a 24 h record."""
    from digitalmodel.weather_window.workflow import assess_weather_window

    hs = [1, 1, 2.5, 1, 1.5, 1, 1, 3]
    result = assess_weather_window(hs, 1.5, 12, 3, required_workability_pct=60)
    assert result["workability_pct"] == 50
    assert result["screening_status"] == "fail"


def test_esp_pump_hydraulics_tdh_and_sizing_closed_form():
    """AC6 validation gate for esp-pump-hydraulics: the Hazen-Williams friction
    head, the total dynamic head decomposition, the stage count (ceil rule) and
    the brake power reproduce their closed-form expressions."""
    from digitalmodel.production_engineering.esp_pump_hydraulics import (
        hazen_williams_head_m,
        size_esp,
    )

    # Hazen-Williams closed form: hf = 10.67 L Q^1.852 / (C^1.852 d^4.87)
    q = 1200.0 / 86400.0
    expected_hf = 10.67 * 2500.0 * q**1.852 / (120.0**1.852 * 0.076**4.87)
    assert hazen_williams_head_m(1200.0, 2500.0, 0.076, 120.0) == pytest.approx(
        expected_hf, rel=1e-12
    )

    r = size_esp(
        flow_rate_m3_per_day=1200.0,
        dynamic_fluid_level_m=1800.0,
        pump_setting_depth_m=2500.0,
        wellhead_pressure_kpa=2000.0,
        specific_gravity=0.85,
        tubing_inner_diameter_m=0.076,
        head_per_stage_m=6.0,
        bhp_per_stage_hp=2.0,
        max_stages=400,
        motor_rating_hp=1000.0,
        min_rate_m3_per_day=600.0,
        max_rate_m3_per_day=2000.0,
        hazen_williams_c=120.0,
    )
    expected_discharge = 2000.0 * 1.0e3 / (0.85 * 1000.0 * 9.81)
    expected_tdh = 1800.0 + expected_hf + expected_discharge
    assert r.friction_head_m == pytest.approx(expected_hf, rel=1e-12)
    assert r.discharge_head_m == pytest.approx(expected_discharge, rel=1e-12)
    assert r.total_dynamic_head_m == pytest.approx(expected_tdh, rel=1e-12)
    assert r.stages_required == math.ceil(expected_tdh / 6.0)
    assert r.brake_power_hp == pytest.approx(r.stages_required * 2.0 * 0.85, rel=1e-12)
    assert r.screening_status == "fail"  # 405 stages > 400 housing


@pytest.mark.parametrize("workflow_id,basename,metric,expected", [
    ("api579-pitting-screen", "api579_pitting_screen", "rsf", 0.9569915955570703),
    ("api579-dent-screen", "api579_dent_screen", "eps_max", 0.06783176356360013),
])
def test_pitting_dent_screen_reports(workflow_id, basename, metric, expected, tmp_path):
    """Wave 1 formula anchors and persisted offline report readback (#2182)."""
    input_path = _copy_workflow_input(
        Path("examples/workflows") / workflow_id / "input.yml", tmp_path
    )
    cfg = engine(inputfile=str(input_path))
    result = cfg[basename]
    value = (result["level2"][metric] if metric == "rsf"
             else result["assessment"]["strain"][metric])
    assert value == pytest.approx(expected, abs=1e-9)
    report = Path(result["report_path"]).read_text(encoding="utf-8")
    assert report == result["report_html"]
    assert "not evaluated" in report.lower()


@pytest.fixture(scope="module")
def riser_joint_report_run(tmp_path_factory):
    from digitalmodel.asset_integrity.riser_joint_ffs import RiserJointFFSWorkflow

    workflow = next(w for w in _load_registry() if w["id"] == "riser-joint-ffs")
    input_path = REPO_ROOT / workflow["input"]
    cfg = yaml.safe_load(input_path.read_text(encoding="utf-8"))
    # Resolve committed fixture paths without requiring dependency embed support.
    cfg["Analysis"] = {
        "result_folder": str(tmp_path_factory.mktemp("riser-ffs")),
        "analysis_root_folder": str(input_path.parent),
    }
    return RiserJointFFSWorkflow().router(cfg)["riser_joint_ffs"]


@pytest.mark.parametrize("grid_name,min_mm,depth_ft,verdict", [
    ("ut_grid_scan-a_ds8.csv", 15.024, 2133.7, "REPAIR"),
    ("ut_grid_scan-a_window_fullres.csv", 15.024, 2133.7, "REPAIR"),
    ("ut_grid_scan-b_ds8.csv", 15.348, 2265.4, "REPAIR"),
    ("ut_grid_scan-c_ds8.csv", 16.549, 2791.3, "RESTRICTED"),
])
def test_riser_joint_ffs_grid(riser_joint_report_run, grid_name, min_mm, depth_ft, verdict):
    import hashlib

    result = riser_joint_report_run
    scan = next(s for s in result["scans"] if s["scan"] == grid_name)
    assert scan["measured_min_wt_in"] == pytest.approx(min_mm / 25.4, abs=1e-12)
    placement = next(p for p in result["placements"] if p["scan"] == grid_name)
    assert placement["acceptable_depth_ft"] == pytest.approx(depth_ft, abs=0.05)
    # Issue 3279 (A61): grids with unmeasured cells keep the measured-stations
    # verdict separately; an affirmative verdict is reported NOT_EVALUATED.
    assert placement.get("measured_stations_verdict", placement["verdict"]) == verdict
    if verdict != "REPAIR":
        assert placement["verdict"] == "NOT_EVALUATED"
    assert len(result["joint_governing"]) == 3
    assert set(scan["envelopes"]) == {"b31g", "modified_b31g", "dnv_f101", "bs7910_option1_fad"}
    for envelope in scan["envelopes"].values():
        assert len(envelope["start"]["depth_in"]) == 17
        assert all(e <= s for e, s in zip(envelope["campaign_end"]["max_acceptable_length_in"],
                                         envelope["start"]["max_acceptable_length_in"]))
    assert len(result["placements"]) == 4
    assert result["rollup"]["n_joints"] == 26
    assert all(c["fit_joints"] + c["repair_joints"] == 26 for c in result["rollup"]["campaigns"])
    source = next(s for s in result["provenance"]["sources"] if s["path"].endswith(grid_name))
    assert source["sha256"] == hashlib.sha256((REPO_ROOT / source["path"]).read_bytes()).hexdigest()
    assert source["sha256"] in Path(result["report_html"]).read_text(encoding="utf-8")
