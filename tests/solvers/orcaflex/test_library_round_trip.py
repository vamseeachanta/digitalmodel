# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The library round-trip runner classifies each model with the existing tools (#2014)."""

import importlib.util
import math
import sys
from datetime import date, datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[3]
LIB = "docs/domains/orcaflex"
MODEL = "General:\n  StageDuration: [10, 100]\nEnvironment:\n  WaterDepth: 100\n"


@pytest.fixture(scope="module")
def runner():
    script = ROOT / "scripts/orcaflex/validate_library_round_trip.py"
    spec = importlib.util.spec_from_file_location("library_round_trip", script)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def write(root, relative, text="General: {}\n"):
    path = root / LIB / relative
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return f"{LIB}/{relative}"


def test_roles_by_path_and_folders_named_yml_skipped(runner, tmp_path):
    for name in ("mooring/m/master.yml", "mooring/m/includes/01_general.yml",
                 "mooring/m/inputs/parameters.yml", "jumper/j/spec.yml",
                 "jumper/j/model.yml", "installation/outside_subsets.yml"):
        write(tmp_path, name)
    (tmp_path / LIB / "mooring/odd.yml").mkdir()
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


def test_single_and_modular_models_pass(runner, tmp_path):
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/a.yml", MODEL))
    assert (row["route"], row["outcome"], row["diffs"], row["dependency"]) == (
        "single", "pass", [], [])
    write(tmp_path, "mooring/m/includes/01_general.yml", "General:\n  StageDuration: [10]\n")
    write(tmp_path, "mooring/m/includes/03_env.yml", "Environment:\n  WaterDepth: 50\n")
    master = write(tmp_path, "mooring/m/master.yml", "- includefile: includes/01_general.yml\n"
                   "- includefile: includes/03_env.yml\n")
    row = runner.round_trip(tmp_path, master)
    assert (row["route"], row["outcome"], row["diffs"]) == ("modular", "pass", [])


@pytest.mark.parametrize("relative, text, outcome, failure", [
    # #9068: a WaveTrains mapping round-trips; a string is refused.
    ("jumper/w.yml", MODEL + "  WaveTrains:\n    W1:\n      WaveHeight: 7.0\n", "pass",
     None),
    ("jumper/w.yml", MODEL + "  WaveTrains: W1\n", "fail", "converter-error"),
    ("mooring/m/master.yml", "_inputs:\n  hs: 1\n- includefile: x.yml\n", "fail",
     "source-unparseable"),
    ("mooring/m/master.yml", "- includefile: includes/none.yml\n", "fail", "converter-refused"),
    ("jumper/notes.yml", "hs: 1\n", "not-applicable", "not-a-model"),
    ("jumper/j/spec.yml", MODEL, "not-applicable", None),
])
def test_failure_classes(runner, tmp_path, relative, text, outcome, failure):
    row = runner.round_trip(tmp_path, write(tmp_path, relative, text))
    assert (row["outcome"], row["failure_class"]) == (outcome, failure)
    if failure == "converter-error":
        assert row["error"] == ["ValueError", "single_to_modular._first_wave_train"]


def test_changed_value_is_a_blocking_diff(runner, tmp_path, monkeypatch):
    changed = {"General": {"StageDuration": [10, 100]}, "Environment": {"WaterDepth": 99}}
    monkeypatch.setattr(runner, "_split_and_merge", lambda *_: (changed, 0))
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/a.yml", MODEL))
    assert (row["outcome"], row["failure_class"], row["diffs"]) == (
        "fail", "blocking-diff", [["Environment", "WaterDepth", "physics-significant"]])


def test_rows_carry_no_model_values(runner, tmp_path):
    text = "General:\n  Comments: secret-value-123\nEnvironment:\n  WaterDepth: 100\n"
    assert "secret-value-123" not in str(
        runner.round_trip(tmp_path, write(tmp_path, "jumper/v.yml", text)))


@pytest.mark.parametrize("model, failure, pairs", [
    ("mooring/buoy/mooring_with_buoys/10line-T25-3000sec.yml", None, []),
    ("mooring/buoy/modular/C06 CALM Buoy/C06 CALM Buoy/master.yml", None, []),
    ("mooring/buoy/C05 Single Point Mooring/C05 Single Point Mooring.yml", "reference-order",
     [["Lines", "3DBuoys"]]),
    ("mooring/buoy/modular/C05 Single Point Mooring/C05 Single Point Mooring/master.yml",
     "reference-order", [["Lines", "3DBuoys"]]),
])
def test_published_corpus_models(runner, model, failure, pairs):
    row = runner.round_trip(ROOT, f"{LIB}/{model}")
    assert (row["failure_class"], row["reference_order"], row["diffs"]) == (failure, pairs, [])


@pytest.mark.parametrize("bad", [True, np.bool_(False), None, math.nan, np.int32(1), 1 + 2j,
                                 datetime(2026, 1, 1), b"jumper/a.yml", ["jumper/a.yml"]])
def test_non_path_inputs_refused(runner, tmp_path, bad):
    for call in (lambda: runner.round_trip(tmp_path, bad),
                 lambda: runner.round_trip(bad, "jumper/a.yml"),
                 lambda: runner.enumerate_files(bad)):
        with pytest.raises(TypeError):
            call()


@pytest.mark.parametrize("text", ["", "../outside.yml", "jumper/a.txt", "/abs/a.yml"])
def test_malformed_relative_paths_refused(runner, tmp_path, text):
    with pytest.raises(ValueError):
        runner.round_trip(tmp_path, text)


def test_main_prints_rows_and_refuses_unknown_paths(runner, tmp_path, capsys):
    path = write(tmp_path, "jumper/a.yml", MODEL)
    assert runner.main(["--root", str(tmp_path), "--only", path]) == 0
    assert '"outcome": "pass"' in capsys.readouterr().out
    assert runner.main(["--root", str(tmp_path), "--only", f"{LIB}/jumper/none.yml"]) == 2


def test_basefile_moved_to_the_end_fails(runner, tmp_path):
    # The converter has no BaseFile section, so it lands in 99_unmapped.yml and
    # loads last; OrcaFlex would then clear the variation's own data.
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/v.yml", "BaseFile: SZ.dat\n" + MODEL))
    assert (row["outcome"], row["failure_class"], row["dependency"], row["dependency_moved"],
            row["section_order_changed"], row["diffs"]) == (
        "fail", "dependency-moved", ["BaseFile"], ["BaseFile"], True, [])


@pytest.mark.parametrize("after, failure, moved, reordered", [
    ({"BaseFile": "b.dat", "General": {}, "Environment": {}}, None, [], False),
    ({"BaseFile": "b.dat", "Environment": {}, "General": {}}, None, [], True),
    ({"General": {}, "BaseFile": "b.dat", "Environment": {}}, "dependency-moved", ["BaseFile"], True),
    ({"General": {}, "Environment": {}}, "blocking-diff", ["BaseFile"], True),
])
def test_compare_checks_dependency_position(runner, after, failure, moved, reordered):
    before = {"BaseFile": "b.dat", "General": {}, "Environment": {}}
    row = runner._compare(before, after)
    assert (row["failure_class"], row["dependency_moved"], row["section_order_changed"]) == (
        failure, moved, reordered)
    assert row["outcome"] == ("fail" if failure else "pass")


def test_compare_keeps_non_blocking_diffs_and_flags_incomparable(runner):
    row = runner._compare({"General": {"DefaultViewSize": 1}}, {"General": {}})
    assert (row["outcome"], row["diffs"]) == (
        "pass", [["General", "DefaultViewSize", "intentional-omission"]])
    assert runner._compare({"General": {1: 1}}, {"General": {"a": 1}})["failure_class"] == (
        "not-comparable")
    assert runner._compare({}, None)["failure_class"] == "not-a-mapping"


def test_modular_route_compares_second_leg_and_sums_warnings(runner, tmp_path, monkeypatch):
    write(tmp_path, "mooring/m/includes/03_env.yml", "Environment:\n  WaterDepth: 50\n")
    master = write(tmp_path, "mooring/m/master.yml", "- includefile: includes/03_env.yml\n")

    def first_merge(_converter, _source, target):
        target.write_text("Environment:\n  WaterDepth: 50\n", encoding="utf-8")
        return 2

    monkeypatch.setattr(runner, "_run", first_merge)
    changed = {"Environment": {"WaterDepth": 51}}
    monkeypatch.setattr(runner, "_split_and_merge", lambda *_: (changed, 3))
    row = runner.round_trip(tmp_path, master)
    assert (row["failure_class"], row["diffs"], row["warnings"]) == (
        "blocking-diff", [["Environment", "WaterDepth", "physics-significant"]], 5)


def test_main_refuses_empty_root_and_prints_repeated_path_once(runner, tmp_path, capsys):
    assert runner.main(["--root", str(tmp_path / "missing")]) == 2
    path = write(tmp_path, "jumper/a.yml", MODEL)
    write(tmp_path, "jumper/upper.YML", MODEL)
    assert runner.enumerate_files(tmp_path) == [(path, "single-candidate")]
    assert runner.main(["--root", str(tmp_path), "--only", path, "--only", path]) == 0
    assert len(capsys.readouterr().out.splitlines()) == 1


def test_line_connected_to_a_buoy_defined_later_fails(runner, tmp_path):
    # The converter numbers Lines (07) before buoys (08); Orcina requires buoys
    # before the lines that connect to them.
    text = ("General:\n  StageDuration: [10]\n6DBuoys:\n  - Name: B1\n    Mass: 1\n"
            "Lines:\n  - Name: L1\n    Connection: [B1, Fixed]\n")
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/b.yml", text))
    assert (row["outcome"], row["failure_class"], row["reference_order"], row["diffs"]) == (
        "fail", "reference-order", [["Lines", "6DBuoys"]], [])


@pytest.mark.parametrize("after, failure, pairs", [
    ({"6DBuoys": [{"Name": "B1"}], "Lines": [{"Name": "L1", "Connection": ["B1"]}]}, None, []),
    ({"Lines": [{"Name": "L1", "Connection": ["B1"]}], "6DBuoys": [{"Name": "B1"}]},
     "reference-order", [["Lines", "6DBuoys"]]),
    ({"Groups": {"Structure": {"W1": "Model"}}, "Winches": [{"Name": "W1"}]},
     "reference-order", [["Groups", "Winches"]]),
    ({"Winches": [{"Name": "W1"}], "Groups": {"Structure": {"W1": "Model"}}}, None, []),
])
def test_compare_checks_reference_order(runner, after, failure, pairs):
    before = dict(sorted(after.items(), key=lambda kv: kv[0] not in ("6DBuoys", "Winches")))
    row = runner._compare(before, after)
    assert (row["failure_class"], row["reference_order"]) == (failure, pairs)


def test_forward_reference_already_in_source_is_kept(runner):
    model = {"Lines": [{"Name": "L1", "Connection": ["B1"]}], "6DBuoys": [{"Name": "B1"}]}
    row = runner._compare(model, dict(model))
    assert (row["outcome"], row["reference_order"]) == ("pass", [])


@pytest.mark.parametrize("value", [math.nan, np.float32("nan"), None, 1 + 2j,
                                   np.timedelta64(1, "s"), timedelta(seconds=1),
                                   np.datetime64("2026-01-01")])
def test_non_name_values_are_not_references(runner, value):
    # NaN, None, complex, durations and np.datetime64 name no object.
    after = {"Lines": [{"Name": "L1", "Connection": [value]}], "6DBuoys": [{"Name": value}]}
    before = {"6DBuoys": after["6DBuoys"], "Lines": after["Lines"]}
    assert runner._forward_references(after) == set()
    assert runner._compare(before, after)["reference_order"] == []


@pytest.mark.parametrize("name, reference", [
    (7, 7), (np.int32(3), np.int32(3)), (np.int64(3), 3), ("7", 7), (7, "7"),
    (date(2026, 1, 1), date(2026, 1, 1)), (datetime(2026, 1, 1, 12), datetime(2026, 1, 1, 12)),
    (True, True), (np.bool_(True), True), (1.0, 1.0), (np.float64(1.5), 1.5),
    (np.float32(1.5), 1.5), (math.inf, math.inf),
])
def test_number_and_date_names_are_references(runner, name, reference):
    # YAML 1.1 reads an unquoted Name: 7, 1.5, On or 2026-01-01 as int, float,
    # bool or date; OrcaFlex names are text, so both sides match as text.
    after = {"Lines": [{"Name": "L1", "Connection": [reference]}], "6DBuoys": [{"Name": name}]}
    before = {"6DBuoys": after["6DBuoys"], "Lines": after["Lines"]}
    row = runner._compare(before, after)
    assert (row["failure_class"], row["reference_order"]) == (
        "reference-order", [["Lines", "6DBuoys"]])


@pytest.mark.parametrize("name", ["B1", "'7'", "7", "2026-01-01", "12:30:00", "1.5", "7.0",
                                  "1:30.5", "Yes", "On"])
def test_line_moved_before_a_buoy_of_any_name_fails(runner, tmp_path, name):
    # The converter puts Lines (07) before 6DBuoys (08) whatever the buoy name.
    text = (f"General:\n  StageDuration: [10]\n6DBuoys:\n  - Name: {name}\n    Mass: 1\n"
            f"Lines:\n  - Name: L1\n    Connection: [{name}, Fixed]\n")
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/x.yml", text))
    assert (row["outcome"], row["failure_class"], row["reference_order"], row["diffs"]) == (
        "fail", "reference-order", [["Lines", "6DBuoys"]], [])


def test_definer_two_sections_later_is_found(runner):
    after = {"Lines": [{"Name": "L1", "Connection": ["B1"]}], "Winches": [{"Name": "W1"}],
             "6DBuoys": [{"Name": "B1"}]}
    before = {"6DBuoys": after["6DBuoys"], "Lines": after["Lines"], "Winches": after["Winches"]}
    assert runner._compare(before, after)["reference_order"] == [["Lines", "6DBuoys"]]


def test_dependency_moved_takes_precedence_over_reference_order(runner):
    before = {"BaseFile": "b.dat", "6DBuoys": [{"Name": "B1"}],
              "Lines": [{"Name": "L1", "Connection": ["B1"]}]}
    after = {"Lines": before["Lines"], "6DBuoys": before["6DBuoys"], "BaseFile": "b.dat"}
    row = runner._compare(before, after)
    assert (row["failure_class"], row["dependency_moved"], row["reference_order"]) == (
        "dependency-moved", ["BaseFile"], [["Lines", "6DBuoys"]])


@pytest.mark.parametrize("name, reference", [(7, 7.0), (7.0, 7), (1, True), (True, 1.0)])
def test_int_float_and_bool_names_stay_apart(runner, name, reference):
    # As text, 7, 7.0 and True are three names, so they do not match.
    after = {"Lines": [{"Name": "L1", "Connection": [reference]}], "6DBuoys": [{"Name": name}]}
    before = {"6DBuoys": after["6DBuoys"], "Lines": after["Lines"]}
    assert runner._compare(before, after)["reference_order"] == []


def test_int_dict_key_is_a_reference(runner):
    after = {"Groups": {"Structure": {7: "Model"}}, "Winches": [{"Name": 7}]}
    before = {"Winches": after["Winches"], "Groups": after["Groups"]}
    assert runner._compare(before, after)["reference_order"] == [["Groups", "Winches"]]


@pytest.mark.parametrize("first, second", [("On", "Yes"), ("007", "7"), ("1.50", "1.5")])
def test_earlier_colliding_definition_does_not_hide_a_later_definer(runner, tmp_path,
                                                                   first, second):
    # YAML reads both names as one value; the LineType before the line must not
    # mask the buoy that the converter writes after it.
    text = (f"General:\n  StageDuration: [10]\nLineTypes:\n  - Name: {first}\n    OD: 0.1\n"
            f"6DBuoys:\n  - Name: {second}\n    Mass: 1\n"
            f"Lines:\n  - Name: L1\n    LineType: {first}\n    Connection: [{second}, Fixed]\n")
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/x.yml", text))
    assert (row["outcome"], row["failure_class"], row["reference_order"], row["diffs"]) == (
        "fail", "reference-order", [["Lines", "6DBuoys"]], [])


def test_compare_earlier_colliding_definition_does_not_hide_a_later_definer(runner):
    after = {"LineTypes": [{"Name": 7}], "Lines": [{"Name": "L1", "Connection": [7]}],
             "6DBuoys": [{"Name": 7}]}
    before = {"LineTypes": after["LineTypes"], "6DBuoys": after["6DBuoys"],
              "Lines": after["Lines"]}
    assert runner._compare(before, after)["reference_order"] == [["Lines", "6DBuoys"]]


@pytest.mark.parametrize("line, buoy", [("Yes", "On"), ("7", "007")])
def test_colliding_name_in_the_referencing_section_does_not_hide_a_later_definer(
        runner, tmp_path, line, buoy):
    # The line's own name reads as the buoy's name; it must not mask the buoy
    # that the converter writes after the line.
    text = (f"General:\n  StageDuration: [10]\nLineTypes:\n  - Name: LT1\n    OD: 0.1\n"
            f"6DBuoys:\n  - Name: {buoy}\n    Mass: 1\n"
            f"Lines:\n  - Name: {line}\n    LineType: LT1\n    Connection: [{buoy}, Fixed]\n")
    row = runner.round_trip(tmp_path, write(tmp_path, "jumper/x.yml", text))
    assert (row["outcome"], row["failure_class"], row["reference_order"], row["diffs"]) == (
        "fail", "reference-order", [["Lines", "6DBuoys"]], [])


def test_compare_colliding_name_in_the_referencing_section(runner):
    after = {"Lines": [{"Name": 7}, {"Name": "L2", "Connection": [7]}],
             "6DBuoys": [{"Name": 7}]}
    before = {"6DBuoys": after["6DBuoys"], "Lines": after["Lines"]}
    row = runner._compare(before, after)
    assert (row["failure_class"], row["reference_order"]) == (
        "reference-order", [["Lines", "6DBuoys"]])
