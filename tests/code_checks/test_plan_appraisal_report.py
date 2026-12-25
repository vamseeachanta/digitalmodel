"""Tests for the plan-appraisal Markdown report and packet loader (#5945).

Inputs are generic round numbers (mm / MPa); no project data. Pb is the
closed-form DNV-OS-F101 containment resistance for D=500, t=20, fy=450.
"""

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.code_checks.plan_appraisal import run_appraisal
from digitalmodel.code_checks import plan_appraisal_report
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


@pytest.mark.parametrize("bad", [float("nan"), None, float("inf"), np.float32("nan")])
def test_unavailable_utilisation_withholds_every_affirmative_verdict(bad):
    result = run_appraisal(PACKET)
    result["checks"][0].update(utilization=bad, passes=True)
    text = appraisal_markdown(result)
    row = _table_rows(text)[0]
    assert (
        "| not computed | not computed | 0.5000 | not computed | not computed |" in row
    )
    assert "| pass |" not in row and "nan" not in row.lower() and "inf" not in row
    # The summary must not carry the stale governing value or a pass.
    assert "0.7556" not in text and "-0.2556" not in text
    assert ("- Governing: not determined (utilisation not computed for "
            "operation / pressure_containment)") in text  # fmt: skip
    assert "- Recomputed checks within unity: not determined" in text
    assert "- Code pass: not determined" in text
    assert "- Submission agrees: not determined" in text
    assert ": yes" not in text


def test_unavailable_utilisation_keeps_a_computed_failure():
    result = run_appraisal(PACKET)
    result["checks"][0].update(utilization=float("nan"), passes=True)
    result["checks"][1].update(utilization=1.2, passes=False)
    result.update(passes=False, code_pass=False)
    text = appraisal_markdown(result)
    assert "- Recomputed checks within unity: no" in text
    assert "- Code pass: no" in text
    assert "- Governing: not determined" in text


def test_unavailable_utilisation_on_a_screen_is_still_not_assessed():
    packet = json.loads(json.dumps(PACKET))
    del packet["load_cases"][0]["resistance_factors"]
    result = run_appraisal(packet)
    result["checks"][1]["utilization"] = float("nan")
    text = appraisal_markdown(result)
    assert "Code pass: not assessed (unfactored screen)" in text
    assert "- Recomputed checks within unity: not determined" in text
    # Containment is still computed and compared: 25 / 43.30127019 = 0.5774.
    assert "- Submission agrees: no (1 of 1" in text


def test_ratio_just_above_unity_shows_why_it_failed():
    packet = json.loads(json.dumps(PACKET))
    # 1.3087 x (38.08856287921564 - 5) / 43.30127019 = 1.00004
    packet["load_cases"][0]["internal_pressure"] = 38.08856287921564
    packet["load_cases"][0]["submitted"] = {}
    result = run_appraisal(packet)
    assert result["checks"][0]["utilization"] == pytest.approx(1.00004, abs=1e-9)
    text = appraisal_markdown(result)
    assert "utilisation 1.00004" in text
    assert "| 1.00004 | FAIL |" in _table_rows(text)[0]
    assert "1.0000 |" not in text and "Code pass: no" in text


def test_numpy_scalars_render_like_python_numbers():
    result = run_appraisal(PACKET)
    plain = appraisal_markdown(result)
    row = result["checks"][1]
    # Collapse demand is 5 - 0 = 5 MPa (default minimum internal pressure 0).
    assert row["demand"] == 5.0
    row["demand"] = np.int32(row["demand"])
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


@pytest.mark.parametrize("suffix", [".json", ".yaml"])
def test_duplicate_top_case_key_is_rejected_not_silently_dropped(tmp_path, suffix):
    # With the 50 MPa entry alone: 1.3087 x 45 / 43.30127019 = 1.360041 (fail).
    assert 1.3087 * 45.0 / PB == pytest.approx(1.360041, abs=1e-6)
    text = json.dumps(PACKET).replace(
        '"internal_pressure": 30.0',
        '"internal_pressure": 50.0, "internal_pressure": 30.0',
    )
    assert text.count("internal_pressure") == 2
    path = tmp_path / f"packet{suffix}"
    path.write_text(text)
    with pytest.raises(ValueError, match="duplicate key 'internal_pressure'"):
        load_packet(path)


@pytest.mark.parametrize("text", [
    "code: DNV-ST-F101\ncode: DNV-OS-F101\n",
    "pipe:\n  t: 20\n  t: 10\n",
    "load_cases:\n- name: a\n  submitted: {collapse: 0.1, collapse: 0.9}\n",
])  # fmt: skip
def test_duplicate_yaml_key_rejected_at_every_level(tmp_path, text):
    path = tmp_path / "dup.yml"
    path.write_text(text)
    with pytest.raises(ValueError, match="duplicate key"):
        load_packet(path)


def test_duplicate_json_key_rejected_at_nested_level(tmp_path):
    path = tmp_path / "dup.json"
    path.write_text('{"pipe": {"t": 20, "t": 10}}')
    with pytest.raises(ValueError, match="duplicate key 't'"):
        load_packet(path)


def test_yaml_merge_key_still_loads(tmp_path):
    path = tmp_path / "merge.yaml"
    path.write_text("base: &b {t: 20, E: 1}\npipe:\n  <<: *b\n  t: 25\n")
    assert load_packet(path)["pipe"] == {"t": 25, "E": 1}


def test_no_type_name_bool_check_6682():
    # Issue #6682: under NumPy 2 type(np.True_).__name__ is "bool", not
    # "bool_", so a type-name check lets np.True_ through as 1.0. Refuse
    # NumPy booleans with isinstance(value, (bool, np.bool_)).
    text = Path(plan_appraisal_report.__file__).read_text(encoding="utf-8")
    assert '"bool_"' not in text


def test_numpy_bool_flag_renders_like_python_bool_6682():
    flag = plan_appraisal_report._flag
    assert flag(np.True_, "pass", "FAIL") == "pass"
    assert flag(np.False_, "pass", "FAIL") == "FAIL"
    assert flag(True, "pass", "FAIL") == "pass"
    # Not a bool: a dash, never a pass.
    for value in (1, np.int32(1), 1.0, "yes", None, float("nan")):
        assert flag(value, "pass", "FAIL") == "\u2014"
