"""MEDIUM finding PS-07 of the audit #4979: CLI exit code."""

from __future__ import annotations

import pytest
import yaml

from digitalmodel.hydrodynamics.passing_ship import cli

HULL = {"length": 200.0, "beam": 30.0, "draft": 10.0, "block_coefficient": 0.8}


def _write(path, length):
    path.write_text(yaml.safe_dump({
        "moored_vessel": {**HULL, "length": length},
        "passing_vessel": HULL,
        "environment": {},
        "calculation": {
            "stagger_distance": 50.0, "lateral_separation": 60.0, "passing_velocity": 3.0,
        },
    }))


def _main(monkeypatch, *arguments):
    monkeypatch.setattr("sys.argv", ["cli", *map(str, arguments)])
    return cli.main()


def test_ps07_single_failure_is_not_success(monkeypatch, tmp_path):
    _write(tmp_path / "good.yaml", 200.0)
    _write(tmp_path / "bad.yaml", -1.0)
    assert _main(monkeypatch, "--config", tmp_path / "good.yaml") == 0
    assert _main(monkeypatch, "--config", tmp_path / "bad.yaml") == 1
    assert _main(monkeypatch, "--config", tmp_path / "bad.yaml", "--dry-run") == 0


@pytest.mark.parametrize("workers", [1, 2])
def test_ps07_one_failed_batch_file_is_not_success(monkeypatch, tmp_path, capsys, workers):
    _write(tmp_path / "good.yaml", 200.0)
    arguments = ("--batch", "-d", tmp_path, "--parallel", workers)
    assert _main(monkeypatch, *arguments) == 0
    _write(tmp_path / "bad.yaml", -1.0)
    assert _main(monkeypatch, *arguments) == 1
    assert f"No result for: {tmp_path / 'bad.yaml'}" in capsys.readouterr().err
    assert _main(monkeypatch, *arguments, "--pattern", "none*") == 1
