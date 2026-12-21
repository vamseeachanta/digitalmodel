# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The hanging-monopile example runs from its YAML file and writes its table and plots."""

import csv
import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.installation.hanging_monopile_report import main

ROOT = Path(__file__).resolve().parents[2]


def test_workflow_cli_and_registry(tmp_path, capsys):
    registry = yaml.safe_load((ROOT / "docs/registry/workflows.yaml").read_text(encoding="utf-8"))
    row = next(row for row in registry["workflows"] if row["id"] == "hanging-monopile")
    assert row["test"] == "tests/workflows/test_hanging_monopile_workflow.py::test_workflow_cli_and_registry"
    assert "digitalmodel.marine_ops.installation.hanging_monopile_report" in row["invocation"]
    shutil.copy(ROOT / row["input"], tmp_path / "input.yml")

    assert main([str(tmp_path / "input.yml")]) == 0
    assert "Checks passed" in capsys.readouterr().out
    results = tmp_path / "results"
    assert sorted(Path(name).name for name in row["outputs"]) == sorted(path.name for path in results.iterdir())
    for name in ("sweep.png", "rao.png", "lowering.png"):
        assert (results / name).read_bytes().startswith(b"\x89PNG")

    summary = json.loads((results / "summary.json").read_text(encoding="utf-8"))
    assert summary["checks_passed"] is True
    assert summary["jackup_alone_s"] == pytest.approx(5.773, abs=0.01)
    assert summary["pile_alone_s"] == pytest.approx({"first": 6.023, "at_seabed": 17.307, "last": 1.023}, rel=0.002)
    assert summary["strongest_coupling"]["tip_depth_m"] < 10.0

    with (results / "sweep.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert (float(rows[0]["tip_depth_m"]), float(rows[-1]["tip_depth_m"])) == (0.0, 75.0)
    assert float(rows[-1]["penetration_m"]) == 35.0
    assert all(float(value) >= 0.0 for value in rows[10].values())
