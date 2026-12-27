# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Command line for the checked E305 run and its saved ledger file (#689)."""

from __future__ import annotations

import datetime
import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability import cli
from digitalmodel.subsea.on_bottom_stability.checked_e305 import BASENAME, checked_e305_from_yaml

EXAMPLE_DIR = Path(__file__).resolve().parents[3] / "examples/workflows/on-bottom-stability-e305"
EXAMPLE = EXAMPLE_DIR / "input.yml"
LEDGER_ARTIFACT = EXAMPLE_DIR / "synthetic_ledger.json"


def _run(argv, tmp_path):
    target = tmp_path / "ledger.json"
    return cli.main([*argv, "--ledger-out", str(target)]), target


def test_checked_prints_result_ledger_and_checks(capsys):
    assert cli.main(["checked", "--config", str(EXAMPLE)]) == 0
    out = json.loads(capsys.readouterr().out)
    assert out == json.loads(json.dumps(checked_e305_from_yaml(EXAMPLE)))
    assert len(out["sanity_checks"]) == 96  # 2 + 2 x (7 + 2 x 20)
    assert all(c["passed"] for c in out["sanity_checks"])
    # Hand value: (7.2 + 0.5 x 4.8) / 0.5 x 3 = 57.6 N/m, x 1.25 = 72.0 N/m.
    assert out["segments"][0]["cases"][0]["required_weight_n_m"] == pytest.approx(72.0, rel=1e-12)


def test_ledger_out_writes_the_ledger_and_no_result_files(tmp_path, capsys):
    config = tmp_path / "input.yml"
    config.write_text(EXAMPLE.read_text(encoding="utf-8"), encoding="utf-8")
    code, target = _run(["checked", "--config", str(config)], tmp_path)
    assert code == 0
    written = json.loads(target.read_text(encoding="utf-8"))
    assert json.loads(capsys.readouterr().out)["assumption_ledger"] == written
    assert len(written["records"]) == 8
    assert sorted(p.name for p in tmp_path.iterdir()) == ["input.yml", "ledger.json"]


def test_committed_demo_ledger_matches_the_cli(tmp_path):
    code, target = _run(["checked", "--config", str(EXAMPLE)], tmp_path)
    assert code == 0
    assert target.read_text(encoding="utf-8") == LEDGER_ARTIFACT.read_text(encoding="utf-8")


def _bad_config(tmp_path, mutate):
    data = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    mutate(data[BASENAME])
    config = tmp_path / "bad.yml"
    config.write_text(yaml.safe_dump(data), encoding="utf-8")
    return config


def _set_case(key, value, segment=-1, case=-1):
    def mutate(params):
        params["segments"][segment]["cases"][case][key] = value
    return mutate


def _drop_pipe(key):
    def mutate(params):
        del params["segments"][0]["pipe"][key]
    return mutate


@pytest.mark.parametrize("mutate", [
    _set_case("current_m_s", float("nan")),
    _set_case("current_m_s", float("inf")),
    _set_case("current_m_s", None),
    _set_case("current_m_s", True),
    _set_case("current_m_s", "1.2e"),
    _set_case("cd", datetime.date(2026, 1, 1)),
    _set_case("target_safety_factor", -1.25, segment=0, case=0),
    _set_case("unknown_field", 1.0),
    _drop_pipe("water_density_kg_m3"),
    lambda params: params.pop("segments"),
], ids=["nan", "inf", "none", "bool", "text", "date", "negative_factor",
        "unknown_field", "missing_pipe_field", "missing_segments"])
def test_bad_input_prints_nothing_and_writes_no_ledger(tmp_path, capsys, mutate):
    code, target = _run(["checked", "--config", str(_bad_config(tmp_path, mutate))], tmp_path)
    assert code == 1
    captured = capsys.readouterr()
    assert captured.out == ""
    assert captured.err.startswith("E305 checked run failed:")
    assert not target.exists()


def test_unreadable_or_malformed_file_fails(tmp_path, capsys):
    assert cli.main(["checked", "--config", str(tmp_path / "missing.yml")]) == 1
    malformed = tmp_path / "bad.yml"
    malformed.write_text("on_bottom_stability_e305: [", encoding="utf-8")
    assert cli.main(["checked", "--config", str(malformed)]) == 1
    not_mapping = tmp_path / "list.yml"
    not_mapping.write_text("- 1\n", encoding="utf-8")
    assert cli.main(["checked", "--config", str(not_mapping)]) == 1
    assert capsys.readouterr().out == ""


def test_unwritable_ledger_path_fails_without_a_result(tmp_path, capsys):
    target = tmp_path / "no_such_dir" / "ledger.json"
    assert cli.main(["checked", "--config", str(EXAMPLE), "--ledger-out", str(target)]) == 1
    assert capsys.readouterr().out == ""
    assert not target.exists()


def test_hard_linked_ledger(tmp_path):
    config = tmp_path / "input.yml"
    config.write_bytes(EXAMPLE.read_bytes())
    (tmp_path / "ledger.json").hardlink_to(config)
    assert _run(["checked", "--config", str(config)], tmp_path)[0] == 1
    assert config.read_bytes() == EXAMPLE.read_bytes()
