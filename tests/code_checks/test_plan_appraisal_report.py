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


# --- After-merge read of #6031 -------------------------------------------


def _yaml_packet(tmp_path, line, **options):
    """PACKET as YAML with its one internal_pressure line replaced."""
    import yaml

    src = yaml.safe_dump(PACKET, **options)
    assert src.count("internal_pressure: 30.0") == 1
    path = tmp_path / "case.yaml"
    path.write_text(src.replace("internal_pressure: 30.0", line))
    return path


def test_control_50_mpa_fails_containment(tmp_path):
    # 1.3087 x (50 - 5) / 43.30127019 = 1.36004094 > 1.
    assert 1.3087 * 45.0 / PB == pytest.approx(1.36004094, abs=1e-8)
    packet = load_packet(_yaml_packet(tmp_path, "internal_pressure: 50"))
    text = appraisal_markdown(run_appraisal(packet))
    assert "utilisation 1.3600" in text and "Code pass: no" in text


@pytest.mark.parametrize("line, match", [
    # A repeated key inside one inline merge source.
    ("<<: {internal_pressure: 50, internal_pressure: 30}",
     "duplicate key 'internal_pressure'"),
    # Two merge keys in one mapping; YAML 1.1 lists sources in one sequence.
    ("<<: {internal_pressure: 50}\n  <<: {internal_pressure: 30}",
     "duplicate key '<<'"),
    # A repeated key inside one source of a merge sequence.
    ("<<: [{external_pressure: 5.0}, {internal_pressure: 50, internal_pressure: 30}]",
     "duplicate key 'internal_pressure'"),
])  # fmt: skip
def test_yaml_merge_cannot_discard_a_value(tmp_path, line, match):
    with pytest.raises(ValueError, match=match):
        load_packet(_yaml_packet(tmp_path, line))


def test_yaml_merge_with_one_explicit_override_still_loads(tmp_path):
    path = _yaml_packet(
        tmp_path, "<<: {internal_pressure: 50}\n  internal_pressure: 30"
    )
    assert load_packet(path)["load_cases"][0]["internal_pressure"] == 30
    seq = _yaml_packet(tmp_path, "<<: [{internal_pressure: 50}, {t: 1}]")
    assert load_packet(seq)["load_cases"][0]["internal_pressure"] == 50


def test_overridden_anchor_reused_as_merge_source_still_loads(tmp_path):
    # PyYAML flattens &b in place to [t: 20, t: 25]; that is not a user repeat.
    path = tmp_path / "anchor.yaml"
    path.write_text(
        "base: {t: 20, E: 1}\n"
        "mid: &b\n  <<: {t: 20, E: 1}\n  t: 25\n"
        "pipe:\n  <<: *b\n  E: 2\n"
    )
    assert load_packet(path)["pipe"] == {"t": 25, "E": 2}


def test_yaml_merge_repeat_inside_an_anchor_is_rejected(tmp_path):
    path = tmp_path / "anchor.yaml"
    path.write_text("pipe:\n  <<: &b {t: 20, t: 10}\n")
    with pytest.raises(ValueError, match="duplicate key 't'"):
        load_packet(path)


@pytest.mark.parametrize("version", [None, (1, 2)])
def test_leading_zero_pressure_is_rejected_not_read_as_octal(tmp_path, version):
    # PyYAML reads 040 as octal 32: 1.3087 x 27 / Pb = 0.816025 (pass).
    # YAML 1.2 core reads it as decimal 40: 1.3087 x 35 / Pb = 1.057810 (fail).
    assert 1.3087 * 27.0 / PB == pytest.approx(0.816025, abs=1e-6)
    assert 1.3087 * 35.0 / PB == pytest.approx(1.057810, abs=1e-6)
    path = _yaml_packet(tmp_path, "internal_pressure: 040", version=version)
    with pytest.raises(ValueError, match=r"'040'.*PyYAML \(32\) and YAML 1.2 \(40\)"):
        load_packet(path)


def test_plain_decimal_pressure_under_yaml_1_2_reads_40(tmp_path):
    path = _yaml_packet(tmp_path, "internal_pressure: 40", version=(1, 2))
    packet = load_packet(path)
    assert packet["load_cases"][0]["internal_pressure"] == 40
    text = appraisal_markdown(run_appraisal(packet))
    assert "utilisation 1.0578" in text and "Code pass: no" in text


# PyYAML's reading (its YAML 1.1 resolver), then the YAML 1.2.2 section 10.3.2
# core reading. PyYAML misses the signed leading-dot float -.5, which the
# YAML 1.1 float type itself allows (-0.5 in both specifications).
VERSION_DEPENDENT = [
    ("-040", r"\(-32\) and YAML 1.2 \(-40\)"),            # -(4x8), -(4x10)
    ("0b101", r"\(5\) and YAML 1.2 \(the string '0b101'\)"),
    ("1_000", r"\(1000\) and YAML 1.2 \(the string '1_000'\)"),
    ("1:30", r"\(90\) and YAML 1.2 \(the string '1:30'\)"),   # 1x60+30
    ("1_0.5", r"\(10.5\) and YAML 1.2 \(the string '1_0.5'\)"),
    ("1:30.5", r"\(90.5\) and YAML 1.2 \(the string '1:30.5'\)"),
    ("0o50", r"\(the string '0o50'\) and YAML 1.2 \(40\)"),   # 5x8
    ("048", r"\(the string '048'\) and YAML 1.2 \(48\)"),     # decimal
    ("4e1", r"\(the string '4e1'\) and YAML 1.2 \(40.0\)"),   # 4x10
    ("08", r"\(the string '08'\) and YAML 1.2 \(8\)"),
    ("-0x28", r"\(-40\) and YAML 1.2 \(the string '-0x28'\)"),  # -(2x16+8)
    ("4.0e1", r"\(the string '4.0e1'\) and YAML 1.2 \(40.0\)"),  # 1.1 exponent needs a sign
    ("-.5", r"\(the string '-.5'\) and YAML 1.2 \(-0.5\)"),
]


@pytest.mark.parametrize("version", [None, (1, 2)])
@pytest.mark.parametrize("value, readings", VERSION_DEPENDENT)
def test_other_version_dependent_numbers_are_rejected(tmp_path, value, readings,
                                                      version):  # fmt: skip
    path = _yaml_packet(tmp_path, f"internal_pressure: {value}", version=version)
    with pytest.raises(ValueError, match="reads differently under PyYAML " + readings):
        load_packet(path)


@pytest.mark.parametrize("version", [None, (1, 2)])
@pytest.mark.parametrize("value, expected", [
    ("00", 0), ("01", 1), ("-00", 0), ("+01", 1), ("07", 7),
])  # fmt: skip
def test_leading_zero_with_equal_readings_loads(tmp_path, value, expected, version):
    # 00 and 01 through 07 are the same number in octal and in decimal.
    path = _yaml_packet(tmp_path, f"internal_pressure: {value}", version=version)
    got = load_packet(path)["load_cases"][0]["internal_pressure"]
    assert got == expected and type(got) is int


@pytest.mark.parametrize("version", [None, (1, 2)])
@pytest.mark.parametrize("line, expected", [
    ("'0o50'", "0o50"), ('"040"', "040"), ("'4e1'", "4e1"), ("!!str 048", "048"),
])  # fmt: skip
def test_quoted_or_tagged_strings_are_kept_as_strings(tmp_path, line, expected,
                                                      version):  # fmt: skip
    path = _yaml_packet(tmp_path, f"internal_pressure: {line}", version=version)
    assert load_packet(path)["load_cases"][0]["internal_pressure"] == expected


def test_version_dependent_number_as_a_key_is_rejected(tmp_path):
    path = tmp_path / "key.yaml"
    path.write_text("cases:\n  040: a\n")
    with pytest.raises(ValueError, match="'040' at line 2"):
        load_packet(path)


def test_plain_words_and_nulls_still_load(tmp_path):
    path = tmp_path / "words.yaml"
    path.write_text("a: steel\nb: ~\nc: 0x\nd: e1\ne: .Nan\n")
    assert load_packet(path) == {"a": "steel", "b": None, "c": "0x", "d": "e1",
                                 "e": ".Nan"}  # fmt: skip


@pytest.mark.parametrize("value, expected", [
    ("0", 0), ("-5", -5), ("+40", 40), ("0x28", 40), ("40.0", 40.0),
    ("040.5", 40.5), ("4.0e+1", 40.0), ("-.inf", -math.inf), (".5", 0.5),
    ("1.e+1", 10.0), ("+.inf", math.inf),
])  # fmt: skip
def test_portable_numbers_still_load(tmp_path, value, expected):
    path = _yaml_packet(tmp_path, f"internal_pressure: {value}")
    assert load_packet(path)["load_cases"][0]["internal_pressure"] == expected


def test_yaml_nan_pressure_still_loads_as_nan(tmp_path):
    path = _yaml_packet(tmp_path, "internal_pressure: .nan")
    assert math.isnan(load_packet(path)["load_cases"][0]["internal_pressure"])


@pytest.mark.parametrize("bad", [None, float("nan"), np.float64("-inf")])
def test_missing_summary_value_is_not_reported_as_a_missing_check(bad):
    result = run_appraisal(PACKET)
    result["governing"]["utilization"] = bad
    text = appraisal_markdown(result)
    assert "not computed for" not in text
    assert "- Governing: not stated (the result summary has no governing " in text
    # Both rows were computed, so their verdicts stand.
    assert "Code pass: yes" in text and "| 0.7556 | pass |" in text


def test_missing_summary_value_with_numpy_integer_counts(tmp_path):
    result = run_appraisal(PACKET)
    result["governing"]["utilization"] = None
    result["submitted_checks"] = np.int64(1)
    result["discrepancies"] = np.int32(1)
    text = appraisal_markdown(result)
    assert "Submission agrees: no (1 of 1 submitted ratios" in text
    assert "Governing: not stated" in text


# --- Second read, round 3: explicit and non-specific tags -----------------


@pytest.mark.parametrize("version", [None, (1, 2)])
@pytest.mark.parametrize("line, readings", [
    # PyYAML 4x8 = 32; YAML 1.2 core 4x10 = 40, quoted or not.
    ("!!int 040", r"'040' at line \d+ reads differently under PyYAML \(32\) and "
                  r"YAML 1.2 \(40\)"),
    ("!!int '040'", r"!!int '040'.*PyYAML \(32\) and YAML 1.2 \(40\)"),
    ('!!int "-040"', r"PyYAML \(-32\) and YAML 1.2 \(-40\)"),
    # Not core integers: PyYAML reads 1000, 5 and -(2x16+8) = -40.
    ("!!int 1_000", r"PyYAML \(1000\) and YAML 1.2 \(not a valid !!int\)"),
    ("!!int 0b101", r"PyYAML \(5\) and YAML 1.2 \(not a valid !!int\)"),
    ("!!int -0x28", r"PyYAML \(-40\) and YAML 1.2 \(not a valid !!int\)"),
    ("!!float 1_0.5", r"PyYAML \(10.5\) and YAML 1.2 \(not a valid !!float\)"),
    ("!<tag:yaml.org,2002:int> 040", r"PyYAML \(32\) and YAML 1.2 \(40\)"),
])  # fmt: skip
def test_explicitly_typed_ambiguous_number_is_rejected(tmp_path, line, readings,
                                                       version):  # fmt: skip
    path = _yaml_packet(tmp_path, f"internal_pressure: {line}", version=version)
    with pytest.raises(ValueError, match=readings):
        load_packet(path)


@pytest.mark.parametrize("version", [None, (1, 2)])
@pytest.mark.parametrize("line, expected", [
    ("!!int 40", 40), ("!!int '40'", 40), ("!!int 0x28", 40), ("!!int 0o50", 40),
    ("!!int +40", 40), ("!!int 07", 7), ("!!float 40", 40.0), ("!!float '040'", 40.0),
    ("!!float 4e1", 40.0), ("!!float -.inf", -math.inf),
])  # fmt: skip
def test_explicitly_typed_portable_number_loads(tmp_path, line, expected, version):
    # 0x28 = 2x16+8 = 40 and 0o50 = 5x8 = 40 in both readers.
    path = _yaml_packet(tmp_path, f"internal_pressure: {line}", version=version)
    got = load_packet(path)["load_cases"][0]["internal_pressure"]
    assert got == expected and type(got) is type(expected)


@pytest.mark.parametrize("version", [None, (1, 2)])
@pytest.mark.parametrize("line", ["! 040", "! '040'", "! 40", "! .nan", "! -.5"])
def test_non_specific_tag_on_a_number_is_rejected(tmp_path, line, version):
    # Three readings of "! 040": PyYAML 4x8 = 32, which passes (1.3087 x 27 / Pb
    # = 0.816025); ruamel.yaml 0.19.1 40, which fails; YAML 1.2 core the string
    # '040'. None can be trusted, so the loader refuses it.
    path = _yaml_packet(tmp_path, f"internal_pressure: {line}", version=version)
    with pytest.raises(ValueError, match="non-specific tag '!'"):
        load_packet(path)


@pytest.mark.parametrize("version", [None, (1, 2)])
def test_non_specific_tag_on_a_word_and_str_tag_still_load(tmp_path, version):
    path = _yaml_packet(tmp_path, "internal_pressure: ! steel", version=version)
    assert load_packet(path)["load_cases"][0]["internal_pressure"] == "steel"
    path = _yaml_packet(tmp_path, "internal_pressure: !!str '040'", version=version)
    assert load_packet(path)["load_cases"][0]["internal_pressure"] == "040"


def test_tagged_040_never_gives_the_octal_pass(tmp_path):
    # The second reader's reproduction: R2 gave 32, 0.81602456, True.
    path = _yaml_packet(tmp_path, "internal_pressure: !!int 040", version=(1, 2))
    with pytest.raises(ValueError, match="PyYAML"):
        load_packet(path)
    ruamel = pytest.importorskip("ruamel.yaml")
    packet = ruamel.YAML(typ="safe", pure=True).load(path.read_text())
    assert packet["load_cases"][0]["internal_pressure"] == 40
    result = run_appraisal(packet)
    assert result["governing"]["utilization"] == pytest.approx(1.05780962, abs=1e-8)
    assert result["code_pass"] is False


def test_signed_leading_dot_is_labelled_as_pyyaml(tmp_path):
    # YAML 1.1 and 1.2 both read -.5 as -5/10 = -0.5; only PyYAML gives a string.
    path = _yaml_packet(tmp_path, "internal_pressure: -.5")
    with pytest.raises(ValueError) as err:
        load_packet(path)
    assert "PyYAML (the string '-.5') and YAML 1.2 (-0.5)" in str(err.value)
    assert "YAML 1.1" not in str(err.value)


@pytest.mark.parametrize("value", [
    "!!int {=: '040'}",
    "!!float {=: '3_2'}",
    "!!int {=: '030', =: '050'}",
    "!!str {=: a, =: b}",
])  # fmt: skip
def test_scalar_tag_cannot_hide_a_mapping(tmp_path, value):
    # PyYAML can take the first '=' value as the entire scalar. Octal 040
    # would then give 32 MPa and a false pass at 0.816025.
    path = _yaml_packet(tmp_path, f"internal_pressure: {value}", version=(1, 2))
    with pytest.raises(ValueError, match=r"case.yaml: !!\w+ requires a scalar at line"):
        load_packet(path)


def test_non_specific_tag_does_not_misstate_pyyaml_reading(tmp_path):
    path = _yaml_packet(tmp_path, "internal_pressure: ! -.5")
    with pytest.raises(ValueError, match="non-specific tag") as err:
        load_packet(path)
    assert "PyYAML as a number" not in str(err.value)


def test_invalid_in_both_readers_is_not_a_disagreement(tmp_path):
    path = _yaml_packet(tmp_path, "internal_pressure: !!int ''")
    with pytest.raises(ValueError, match="invalid !!int") as err:
        load_packet(path)
    assert "reads differently" not in str(err.value)


def test_oversized_tagged_float_reaches_finite_pressure_check(tmp_path):
    path = _yaml_packet(tmp_path, "internal_pressure: !!float " + "9" * 400)
    packet = load_packet(path)
    with pytest.raises(ValueError, match="internal_pressure must be finite"):
        run_appraisal(packet)


def test_overflowing_sexagesimal_float_is_a_packet_error(tmp_path):
    path = _yaml_packet(tmp_path, "internal_pressure: 1" + ":00" * 180 + ".0")
    with pytest.raises(ValueError, match="case.yaml: .*at line"):
        load_packet(path)


@pytest.mark.parametrize("bad", [-1, 10**400, np.timedelta64(1, "ns")])
def test_unusable_ratio_cannot_show_a_pass(bad):
    result = run_appraisal(PACKET)
    result["checks"][0]["utilization"] = bad
    text = appraisal_markdown(result)
    assert "Code pass: yes" not in text
    assert "not computed" in _table_rows(text)[0]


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
