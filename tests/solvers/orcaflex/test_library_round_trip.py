# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The library round-trip runner classifies each model with the existing tools (#2014)."""

import importlib.util
import math
import sys
from datetime import datetime
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[3]
SCRIPT = ROOT / "scripts/orcaflex/validate_library_round_trip.py"
LIB = "docs/domains/orcaflex"


@pytest.fixture(scope="module")
def runner():
    spec = importlib.util.spec_from_file_location("library_round_trip", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


MODEL = "General:\n  StageDuration: [10, 100]\nEnvironment:\n  WaterDepth: 100\n"


def write(root, relative, text):
    path = root / LIB / relative
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return f"{LIB}/{relative}"


def test_roles_by_path_and_folders_named_yml_skipped(runner, tmp_path):
    write(tmp_path, "mooring/m/master.yml", "- includefile: includes/01_general.yml\n")
    write(tmp_path, "mooring/m/includes/01_general.yml", "General: {}\n")
    write(tmp_path, "mooring/m/inputs/parameters.yml", "hs: 1\n")
    write(tmp_path, "jumper/j/spec.yml", "metadata: {}\n")
    write(tmp_path, "jumper/j/model.yml", MODEL)
    (tmp_path / LIB / "mooring/odd.yml").mkdir()
    write(tmp_path, "installation/other.yml", MODEL)  # outside jumper/ and mooring/
    assert runner.enumerate_files(tmp_path) == [
        (f"{LIB}/jumper/j/model.yml", "single-candidate"),
        (f"{LIB}/jumper/j/spec.yml", "spec"),
        (f"{LIB}/mooring/m/includes/01_general.yml", "include"),
        (f"{LIB}/mooring/m/inputs/parameters.yml", "parameters"),
        (f"{LIB}/mooring/m/master.yml", "modular-master"),
    ]


def test_committed_corpus_roles(runner):
    roles = [role for _, role in runner.enumerate_files(ROOT)]
    assert len(roles) == 83 + 1037
    assert {r: roles.count(r) for r in set(roles)} == {
        "single-candidate": 161, "modular-master": 96, "include": 762,
        "parameters": 96, "spec": 5,
    }


def test_two_section_model_round_trips_with_no_diffs(runner, tmp_path):
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/a.yml", MODEL))
    assert (row["route"], row["outcome"], row["diffs"], row["dependency"]) == (
        "single", "pass", [], []
    )


def test_modular_master_round_trips(runner, tmp_path):
    write(tmp_path, "mooring/m/includes/01_general.yml", "General:\n  StageDuration: [10]\n")
    write(tmp_path, "mooring/m/includes/03_environment.yml", "Environment:\n  WaterDepth: 50\n")
    master = write(tmp_path, "mooring/m/master.yml",
                   "- includefile: includes/01_general.yml\n"
                   "- includefile: includes/03_environment.yml\n")
    row = runner.round_trip(tmp_path, master)
    assert (row["route"], row["outcome"], row["diffs"]) == ("modular", "pass", [])


def test_wave_train_mapping_is_a_converter_error(runner, tmp_path):
    text = MODEL + "  WaveTrains:\n    New: W1\n"
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/overlay.yml", text))
    assert row["failure_class"] == "converter-error"
    assert row["error"] == ["KeyError", "single_to_modular._extract_input_parameters"]


def test_master_mixing_mapping_and_sequence_is_unparseable(runner, tmp_path):
    master = write(tmp_path, "mooring/m/master.yml",
                   "_inputs:\n  hs: 1\n- includefile: includes/01_general.yml\n")
    row = runner.round_trip(tmp_path, master)
    assert (row["outcome"], row["failure_class"]) == ("fail", "source-unparseable")


def test_missing_include_is_a_refusal(runner, tmp_path):
    master = write(tmp_path, "mooring/m/master.yml", "- includefile: includes/none.yml\n")
    assert runner.round_trip(tmp_path, master)["failure_class"] == "converter-refused"


def test_non_model_and_non_model_roles(runner, tmp_path):
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/notes.yml", "hs: 1\n"))
    assert (row["outcome"], row["failure_class"]) == ("not-applicable", "not-a-model")
    spec = runner.round_trip(tmp_path, write(tmp_path, "jumper/j/spec.yml", MODEL))
    assert (spec["outcome"], spec["route"]) == ("not-applicable", None)


def test_rows_carry_no_model_values(runner, tmp_path):
    text = "General:\n  Comments: secret-value-123\nEnvironment:\n  WaterDepth: 100\n"
    path = write(tmp_path, "jumper/v.yml", text)
    assert "secret-value-123" not in str(runner.round_trip(tmp_path, path))


@pytest.mark.parametrize("model", [
    "mooring/buoy/C05 Single Point Mooring/C05 Single Point Mooring.yml",
    "mooring/buoy/modular/C05 Single Point Mooring/C05 Single Point Mooring/master.yml",
])
def test_published_corpus_models_pass(runner, model):
    row = runner.round_trip(ROOT, f"{LIB}/{model}")
    assert (row["outcome"], row["diffs"]) == ("pass", [])


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), None, math.nan, np.int32(1), 1 + 2j,
    datetime(2026, 1, 1), b"jumper/a.yml", ["jumper/a.yml"],
])
def test_non_path_inputs_refused(runner, tmp_path, bad):
    with pytest.raises(TypeError):
        runner.round_trip(tmp_path, bad)
    with pytest.raises(TypeError):
        runner.round_trip(bad, "jumper/a.yml")
    with pytest.raises(TypeError):
        runner.enumerate_files(bad)


@pytest.mark.parametrize("text", ["", "../outside.yml", "jumper/a.txt", "/abs/a.yml"])
def test_malformed_relative_paths_refused(runner, tmp_path, text):
    with pytest.raises(ValueError):
        runner.round_trip(tmp_path, text)


def test_main_prints_rows_and_refuses_unknown_paths(runner, tmp_path, capsys):
    path = write(tmp_path, "jumper/a.yml", MODEL)
    assert runner.main(["--root", str(tmp_path), "--only", path]) == 0
    assert '"outcome": "pass"' in capsys.readouterr().out
    assert runner.main(["--root", str(tmp_path), "--only", f"{LIB}/jumper/none.yml"]) == 2
    assert runner.main(["--root", str(tmp_path), "--only", "README.md"]) == 2
