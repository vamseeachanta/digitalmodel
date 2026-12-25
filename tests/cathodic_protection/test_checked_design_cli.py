# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""CLI wiring of the checked single- and multi-zone CP screening and its ledger file (#689)."""

from __future__ import annotations

import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.cathodic_protection import cli
from digitalmodel.cathodic_protection.checked_design import (
    checked_design_from_yaml,
    checked_design_zones_from_yaml,
    design_assumptions,
)

EXAMPLES = Path(__file__).resolve().parents[2] / "examples/cathodic_protection"
SINGLE = EXAMPLES / "synthetic_design.yml"
MULTI = EXAMPLES / "synthetic_multi_zone.yml"
LEDGER_ARTIFACT = EXAMPLES / "synthetic_design_ledger.json"


def test_checked_prints_ledger_and_checks(capsys):
    assert cli.main(["design", "--checked", "--config", str(SINGLE)]) == 0
    out = json.loads(capsys.readouterr().out)
    assert out == checked_design_from_yaml(SINGLE)
    assert out["required_anode_mass_kg"] == pytest.approx(87.6)
    assert [c["passed"] for c in out["sanity_checks"]] == [True, True, True]


def test_ledger_out_writes_the_reviewable_ledger(tmp_path, capsys):
    target = tmp_path / "ledger.json"
    argv = ["design", "--checked", "--config", str(SINGLE), "--ledger-out", str(target)]
    assert cli.main(argv) == 0
    written = json.loads(target.read_text(encoding="utf-8"))
    assert written == design_assumptions().to_dict()
    assert [r["field"] for r in written["records"]] == ["hours_per_year"]
    assert written["records"][0]["value"] == 8760.0
    assert json.loads(capsys.readouterr().out)["assumption_ledger"] == written


def test_committed_demo_ledger_matches_the_cli(tmp_path):
    target = tmp_path / "ledger.json"
    argv = ["design", "--checked", "--config", str(SINGLE), "--ledger-out", str(target)]
    assert cli.main(argv) == 0
    assert target.read_text(encoding="utf-8") == LEDGER_ARTIFACT.read_text(encoding="utf-8")


def test_checked_multi_zone_prints_checks_and_writes_ledger(tmp_path, capsys):
    target = tmp_path / "ledger.json"
    argv = ["design", "--checked", "--config", str(MULTI), "--ledger-out", str(target)]
    assert cli.main(argv) == 0
    out = json.loads(capsys.readouterr().out)
    assert out == checked_design_zones_from_yaml(MULTI)
    assert out["totals"]["required_anode_mass_kg"] == pytest.approx(262.8)
    assert len(out["sanity_checks"]) == 9
    assert all(c["passed"] for c in out["sanity_checks"])
    assert target.read_text(encoding="utf-8") == LEDGER_ARTIFACT.read_text(encoding="utf-8")


@pytest.mark.parametrize("bad", [float("nan"), True, None, "1.2e"])
def test_checked_multi_zone_bad_input_writes_no_ledger(tmp_path, capsys, bad):
    data = yaml.safe_load(MULTI.read_text(encoding="utf-8"))
    data["zones"][1]["design"]["area_m2"] = bad
    config = tmp_path / "spec.yml"
    config.write_text(yaml.safe_dump(data), encoding="utf-8")
    target = tmp_path / "ledger.json"
    argv = ["design", "--checked", "--config", str(config), "--ledger-out", str(target)]
    assert cli.main(argv) == 1
    captured = capsys.readouterr()
    assert captured.out == "" and captured.err.startswith("CP design failed:")
    assert not target.exists()


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, "1.2e", -120.0])
def test_checked_bad_input_writes_no_ledger(tmp_path, capsys, bad):
    data = yaml.safe_load(SINGLE.read_text(encoding="utf-8"))
    data["area_m2"] = bad
    config = tmp_path / "spec.yml"
    config.write_text(yaml.safe_dump(data), encoding="utf-8")
    target = tmp_path / "ledger.json"
    argv = ["design", "--checked", "--config", str(config), "--ledger-out", str(target)]
    assert cli.main(argv) == 1
    captured = capsys.readouterr()
    assert captured.out == "" and captured.err.startswith("CP design failed:")
    assert not target.exists()


def test_missing_column_writes_no_ledger(tmp_path, capsys):
    data = yaml.safe_load(SINGLE.read_text(encoding="utf-8"))
    del data["utilisation"]
    config = tmp_path / "spec.yml"
    config.write_text(yaml.safe_dump(data), encoding="utf-8")
    target = tmp_path / "ledger.json"
    argv = ["design", "--checked", "--config", str(config), "--ledger-out", str(target)]
    assert cli.main(argv) == 1
    assert capsys.readouterr().out == ""
    assert not target.exists()


def test_unwritable_ledger_path_fails_without_a_result(tmp_path, capsys):
    target = tmp_path / "no_such_dir" / "ledger.json"
    argv = ["design", "--checked", "--config", str(SINGLE), "--ledger-out", str(target)]
    assert cli.main(argv) == 1
    captured = capsys.readouterr()
    assert captured.out == "" and captured.err.startswith("CP design failed:")


def test_ledger_out_needs_checked(tmp_path, capsys):
    target = tmp_path / "ledger.json"
    with pytest.raises(SystemExit) as exc:
        cli.main(["design", "--config", str(SINGLE), "--ledger-out", str(target)])
    assert exc.value.code == 2
    assert "--ledger-out needs --checked" in capsys.readouterr().err
    assert not target.exists()


def test_unchecked_output_is_unchanged(capsys):
    assert cli.main(["design", "--config", str(SINGLE)]) == 0
    out = json.loads(capsys.readouterr().out)
    assert "assumption_ledger" not in out and "sanity_checks" not in out
