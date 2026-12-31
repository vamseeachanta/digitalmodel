"""A unified riser input with ``output_dir`` writes JSON, CSV and HTML (#809).

``python -m digitalmodel <riser input.yml>`` prints the JSON report and, when
the input names ``output_dir``, also writes ``riser_report.json``,
``riser_results.csv`` and ``riser_report.html`` there. A relative
``output_dir`` is taken from the input file's folder.
"""

from __future__ import annotations

import csv
import json
import sys
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.orcaflex.riser_input_schema import (
    run_riser_input,
    validate_riser_input,
    write_riser_outputs,
)

EXAMPLES = Path(__file__).resolve().parents[2] / "examples" / "riser_input"


def _run(path: Path, capsys) -> dict:
    import digitalmodel.__main__ as entry

    with patch.object(sys, "argv", ["digitalmodel", str(path)]):
        assert entry.main() == 0
    return json.loads(capsys.readouterr().out)


@pytest.mark.parametrize("stem", ["scr", "slwr", "ttr", "drilling", "flexible"])
def test_output_dir_writes_json_csv_html(stem, tmp_path, capsys):
    data = yaml.safe_load((EXAMPLES / f"riser_{stem}.yml").read_text())
    data["output_dir"] = "out"
    path = tmp_path / "case" / "input.yml"
    path.parent.mkdir()
    path.write_text(yaml.safe_dump(data))

    printed = _run(path, capsys)
    out = path.parent / "out"
    assert json.loads((out / "riser_report.json").read_text()) == printed

    with (out / "riser_results.csv").open(newline="") as stream:
        rows = list(csv.reader(stream))
    assert rows[0] == ["quantity", "value"]
    assert {k: float(v) for k, v in rows[1:]} == printed["results"]

    page = (out / "riser_report.html").read_text()
    for key, value in printed["results"].items():
        assert f"<td>{key}</td><td>{value!r}</td>" in page
    for key in printed["inputs_not_passed"]:
        assert f"<li>{key}</li>" in page


def test_no_output_dir_writes_no_files(tmp_path, capsys):
    path = tmp_path / "input.yml"
    path.write_text((EXAMPLES / "riser_scr.yml").read_text())
    _run(path, capsys)
    assert sorted(p.name for p in tmp_path.iterdir()) == ["input.yml"]


def test_html_escapes_name(tmp_path):
    report = run_riser_input(validate_riser_input({"riser_type": "SCR", "name": "<b>&x"}))
    paths = write_riser_outputs(report, tmp_path)
    page = paths["html"].read_text()
    assert "&lt;b&gt;&amp;x" in page
    assert "<b>&x" not in page


@pytest.mark.parametrize(
    "value", ["", True, np.bool_(True), 3, 1.5, None, ["out"], 1 + 0j]
)
def test_schema_refuses_bad_output_dir(value):
    with pytest.raises(ValidationError):
        validate_riser_input({"riser_type": "SCR", "output_dir": value})


@pytest.mark.parametrize(
    "value", [float("nan"), float("inf"), True, None, "1.0", 1 + 0j]
)
def test_writer_refuses_non_finite_result(value, tmp_path):
    report = run_riser_input(validate_riser_input({"riser_type": "TTR"}))
    report["results"]["total_stroke_m"] = value
    with pytest.raises((TypeError, ValueError)):
        write_riser_outputs(report, tmp_path)
    assert list(tmp_path.iterdir()) == []


def test_writer_accepts_numpy_result_types(tmp_path):
    report = run_riser_input(validate_riser_input({"riser_type": "TTR"}))
    report["results"]["total_stroke_m"] = np.int32(6)
    report["results"]["design_stroke_m"] = np.float64(7.5)
    paths = write_riser_outputs(report, tmp_path)
    rows = dict(list(csv.reader(paths["csv"].open(newline="")))[1:])
    assert rows["total_stroke_m"] == "6.0"
    assert rows["design_stroke_m"] == "7.5"


@pytest.mark.parametrize("output_dir", [None, "out"])
def test_dump_validates_again(output_dir):
    data = {"riser_type": "SLWR"}
    if output_dir is not None:
        data["output_dir"] = output_dir
    model = validate_riser_input(data)
    dumped = model.model_dump(mode="json")
    assert ("output_dir" in dumped) is (output_dir is not None)
    assert validate_riser_input(dumped) == model
