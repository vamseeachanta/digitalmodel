from pathlib import Path

import pandas as pd
import pytest
import yaml

from digitalmodel.compare_tool.workflow import router
from digitalmodel.engine import engine


def test_compare_tool_workflow_writes_outer_join_and_metrics(tmp_path):
    data_dir = tmp_path / "data"
    data_dir.mkdir()
    (data_dir / "run_a.csv").write_text("x,y\n0,10\n1,20\n2,30\n")
    (data_dir / "run_b.csv").write_text("x,y\n1,19\n2,33\n3,42\n")
    cfg = {
        "basename": "compare_tool",
        "compare_tool": {
            "key": "x",
            "value": "y",
            "sources": [
                {"label": "run_a", "file": "data/run_a.csv"},
                {"label": "run_b", "file": "data/run_b.csv"},
            ],
            "output_dir": "results",
        },
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }
    input_path = tmp_path / "case.yml"
    input_path.write_text(yaml.safe_dump(cfg, sort_keys=False))

    result = engine(inputfile=str(input_path))

    summary = result["compare_tool"]
    comparison_csv = Path(summary["comparison_csv"])
    table = pd.read_csv(comparison_csv)
    row_x2 = table.loc[table["x"] == 2].iloc[0]

    assert comparison_csv.resolve() == (
        tmp_path / "results" / "case_comparison.csv"
    ).resolve()
    assert summary["n_sources"] == 2
    assert summary["n_rows"] == 4
    assert summary["columns"] == [
        "x",
        "run_a_y",
        "run_b_y",
        "run_b_minus_run_a",
        "run_b_ratio",
    ]
    assert row_x2["run_b_minus_run_a"] == pytest.approx(3.0)
    assert row_x2["run_b_ratio"] == pytest.approx(1.1)
    assert summary["max_abs_delta"]["run_b"] == pytest.approx(3.0)


def _compare(tmp_path, a, b, *, value="load"):
    return router({
        "basename": "run",
        "_config_dir_path": tmp_path,
        "compare_tool": {
            "key": "id", "value": value, "output_dir": ".",
            "sources": [{"label": "A", "file": a}, {"label": "B", "file": b}],
        },
    })["compare_tool"]


def test_output_cannot_overwrite_source(tmp_path):
    a = tmp_path / "run_comparison.csv"
    original = "id,load,unit\n1,10,kN\n"
    a.write_text(original)
    (tmp_path / "b.csv").write_text("id,load\n1,12\n")
    with pytest.raises(ValueError, match="source"):
        _compare(tmp_path, a.name, "b.csv")
    assert a.read_text() == original


def test_ratio_measurement_preserved(tmp_path):
    (tmp_path / "a.csv").write_text("id,ratio\n1,0.5\n")
    (tmp_path / "b.csv").write_text("id,ratio\n1,0.8\n")
    result = _compare(tmp_path, "a.csv", "b.csv", value="ratio")
    row = pd.read_csv(result["comparison_csv"]).iloc[0]
    assert row["B_ratio"] == 0.8
    assert row["B_ratio_2"] == 1.6


@pytest.mark.parametrize("suffix,content", [
    ("yaml", "1: 160\n1: 100\n"), ("yaml", "- {id: 1, load: 160, load: 100}"),
    ("csv", "id,load\n1,2,120\n2,1,100\n"), ("csv", "id,load,load\n1,100,160\n"),
    ("csv", "id,load\n,90\n"), ("yaml", "null: 90\n"),
    ("csv", "id,load\n1,NaN\n"), ("csv", "id,load\n1,\n"), ("csv", "id,load\n1,fail\n"),
    ("yaml", "1: null\n"), ("yaml", "1: true\n"), ("yaml", "1: .inf\n"),
])
def test_invalid_comparison_source(tmp_path, suffix, content):
    (tmp_path / "a.csv").write_text("id,load\n1,100\n2,120\n")
    b = tmp_path / f"b.{suffix}"
    b.write_text(content)
    with pytest.raises(ValueError):
        _compare(tmp_path, "a.csv", b.name)
    assert not (tmp_path / "run_comparison.csv").exists()


def test_zero_baseline_keeps_difference_and_flags_ratio(tmp_path):
    (tmp_path / "a.csv").write_text("id,load\n1,0\n")
    (tmp_path / "b.csv").write_text("id,load\n1,12\n")
    result = _compare(tmp_path, "a.csv", "b.csv")
    row = pd.read_csv(result["comparison_csv"]).iloc[0]
    assert row["B_minus_A"] == 12
    assert pd.isna(row["B_ratio"])
    assert row["B_ratio_undefined"]
