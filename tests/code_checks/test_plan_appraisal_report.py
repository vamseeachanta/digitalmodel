"""Tests for the plan-appraisal Markdown report and packet loader (#5945).

Inputs are generic round numbers (mm / MPa); no project data. Pb is the
closed-form DNV-OS-F101 containment resistance for D=500, t=20, fy=450.
"""

import json
import math

import numpy as np
import pytest

from digitalmodel.code_checks.plan_appraisal import run_appraisal
from digitalmodel.code_checks.plan_appraisal_report import (
    appraisal_markdown,
    load_packet,
)

PB = (2.0 * 20.0 / 480.0) * 450.0 * (2.0 / math.sqrt(3.0))  # 43.30127019

PACKET = {
    "code": "DNV-ST-F101",
    "pipe": {"diameter": 500.0, "t": 20.0, "SMYS": 450.0, "Fu": 535.0,
             "E": 207000.0},  # fmt: skip
    "load_cases": [
        {"name": "operation", "internal_pressure": 30.0, "external_pressure": 5.0,
         "resistance_factors": {"pressure_containment": 1.3087,
                                "collapse": 1.311},
         "submitted": {"pressure_containment": 0.5}},
    ],
}  # fmt: skip


def _table_rows(text):
    return [line for line in text.splitlines() if line.startswith("| operation")]


def test_markdown_shows_recomputed_ratio_and_discrepancy():
    text = appraisal_markdown(run_appraisal(PACKET))
    # 1.3087 x 25 / 43.30127019 = 0.755578
    assert f"{1.3087 * 25.0 / PB:.4f}" == "0.7556"
    row = next(r for r in _table_rows(text) if "pressure_containment" in r)
    assert "| 0.7556 |" in row
    assert "| 0.5000 |" in row and "DISCREPANCY" in row
    assert "Governing: operation / pressure_containment, utilisation 0.7556" in text
    assert "Submission agrees: no (1 of 1 submitted ratios differ" in text
    assert "Code pass: yes" in text
    assert "not verified against the licensed text" in text


def test_screen_result_is_never_called_a_code_pass():
    packet = json.loads(json.dumps(PACKET))
    del packet["load_cases"][0]["resistance_factors"]
    text = appraisal_markdown(run_appraisal(packet))
    assert "Code pass: not assessed (unfactored screen)" in text
    assert "Code pass: yes" not in text


def test_missing_submission_renders_dash_not_none_or_nan():
    text = appraisal_markdown(run_appraisal(PACKET))
    row = next(r for r in _table_rows(text) if "collapse" in r)
    assert "None" not in row and "nan" not in row.lower()
    assert "| — | — |" in row


def test_nan_utilisation_is_not_computed_and_not_a_pass():
    result = run_appraisal(PACKET)
    result["checks"][0]["utilization"] = float("nan")
    result["checks"][0]["passes"] = True
    row = _table_rows(appraisal_markdown(result))[0]
    assert "not computed" in row
    assert "| pass |" not in row and "nan" not in row.lower()


def test_numpy_scalars_render_like_python_numbers():
    result = run_appraisal(PACKET)
    plain = appraisal_markdown(result)
    row = result["checks"][1]
    row["demand"] = np.int32(row["demand"])  # 0 for this case
    row["utilization"] = np.float32(row["utilization"])
    row["passes"] = np.bool_(row["passes"])
    result["submitted_checks"] = np.int64(1)
    assert appraisal_markdown(result) == plain


def test_fully_missing_column_is_rejected_by_name():
    result = run_appraisal(PACKET)
    for row in result["checks"]:
        del row["utilization"]
    with pytest.raises(ValueError, match=r"checks\[0\].*utilization"):
        appraisal_markdown(result)
    with pytest.raises(ValueError, match="checks"):
        appraisal_markdown({"code": "DNV-ST-F101"})


def test_pipe_in_case_name_does_not_break_the_table():
    packet = json.loads(json.dumps(PACKET))
    packet["load_cases"][0]["name"] = "a|b"
    text = appraisal_markdown(run_appraisal(packet))
    assert "| a\\|b | pressure_containment |" in text


def test_json_and_yaml_packets_load_identically(tmp_path):
    import yaml

    j = tmp_path / "packet.json"
    j.write_text(json.dumps(PACKET))
    y = tmp_path / "packet.YML"
    y.write_text(yaml.safe_dump(PACKET))
    assert load_packet(j) == load_packet(str(y)) == PACKET
    assert run_appraisal(load_packet(y))["discrepancies"] == 1


def test_loader_rejects_bad_files(tmp_path):
    txt = tmp_path / "packet.txt"
    txt.write_text("{}")
    with pytest.raises(ValueError, match="suffix"):
        load_packet(txt)
    lst = tmp_path / "packet.yaml"
    lst.write_text("- 1\n- 2\n")
    with pytest.raises(ValueError, match="mapping"):
        load_packet(lst)
    empty = tmp_path / "empty.yaml"
    empty.write_text("")
    with pytest.raises(ValueError, match="mapping"):
        load_packet(empty)


def test_yaml_nan_reaches_the_runner_and_is_rejected(tmp_path):
    y = tmp_path / "nan.yaml"
    y.write_text(
        "code: DNV-ST-F101\n"
        "pipe: {diameter: .nan, t: 20, SMYS: 450, Fu: 535, E: 207000}\n"
        "load_cases: [{name: op, internal_pressure: 30, external_pressure: 5}]\n"
    )
    with pytest.raises(ValueError, match="pipe.diameter must be finite"):
        run_appraisal(load_packet(y))
