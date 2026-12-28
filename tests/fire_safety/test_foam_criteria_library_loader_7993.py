"""Loader findings F8 to F10 of the foam_system module report (#7993).

F8: a key written twice in the library YAML was read as its last entry with no
error, so an edit could replace a cited rate without a trace.
F9: a YAML boolean (true, yes, on) loaded as a rate or time of 1.0, and a
quoted string loaded as a number.
F10: a null citation note came out as the text "None".
"""

from pathlib import Path

import pytest

from digitalmodel.foam_system.criteria_library import VERIFY_MARKER, load_criteria_library

ENTRY = """\
  {key}:
    application: synthetic test row
    application_rate_lpm_per_m2: {rate}
    discharge_time_min: {time}
    verify_against_source: {verify}
    citation:
      standard: "SYNTHETIC"
      edition: "test"
      clause: "none"
      note: {note}
"""


def _write(tmp_path: Path, *entries: dict) -> Path:
    rows = [ENTRY.format(**{"key": "row", "rate": 6.5, "time": 10.0, "verify": "false",
                            "note": '"synthetic"', **e}) for e in entries]
    path = tmp_path / "library.yml"
    path.write_text("schema_version: 1\ncriteria:\n" + "".join(rows), encoding="utf-8")
    return path


def test_valid_rows_still_load(tmp_path):
    lib = load_criteria_library(_write(tmp_path, {"key": "a"}, {"key": "b", "rate": 4.1}))
    assert lib["a"].criterion.application_rate_lpm_per_m2 == 6.5
    assert lib["b"].criterion.application_rate_lpm_per_m2 == 4.1


def test_duplicate_key_is_refused(tmp_path):
    path = _write(tmp_path, {"key": "deck", "rate": 6.5}, {"key": "deck", "rate": 1.0})
    with pytest.raises(ValueError, match="duplicate key 'deck'"):
        load_criteria_library(path)


@pytest.mark.parametrize("field", ["rate", "time"])
@pytest.mark.parametrize("value", ["true", "yes", "on", '"6.5"'])
def test_non_numeric_rate_or_time_is_refused(tmp_path, field, value):
    with pytest.raises(ValueError, match="must be a number"):
        load_criteria_library(_write(tmp_path, {"key": "row", field: value}))


def test_null_note_is_empty_not_none(tmp_path):
    lib = load_criteria_library(_write(tmp_path, {"key": "a", "note": "null"},
                                       {"key": "b", "note": "null", "verify": "true"}))
    assert lib["a"].criterion.citation.note == ""
    assert lib["b"].criterion.citation.note == f"[{VERIFY_MARKER}]"


@pytest.mark.parametrize("field", ["standard", "edition", "clause"])
def test_null_mandatory_citation_is_refused(tmp_path, field):
    import yaml

    path = _write(tmp_path, {"key": "deck"})
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    data["criteria"]["deck"]["citation"][field] = None
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match=field):
        load_criteria_library(path)


@pytest.mark.parametrize("field", ["standard", "edition", "clause"])
@pytest.mark.parametrize("bad", [
    ".nan", ".inf", "-.inf", '"NaN"', "[]", "{}", "[1]", "{ref: 1}", "true", "2026-01-01",
])
def test_invalid_citation_cannot_select_a_rate(tmp_path, field, bad):
    from digitalmodel.foam_system.criteria_library import get_criterion

    path = _write(tmp_path, {"key": "deck"})
    lines = path.read_text(encoding="utf-8").splitlines(keepends=True)
    path.write_text("".join(
        f"      {field}: {bad}\n" if line.lstrip().startswith(f"{field}:") else line
        for line in lines
    ), encoding="utf-8")
    with pytest.raises(ValueError, match=field):
        get_criterion("deck", path)


def test_integer_identifiers_and_duration_remain_usable(tmp_path):
    import numpy as np
    import yaml

    from digitalmodel.foam_system.criteria_library import _entry

    path = _write(tmp_path, {"key": "deck"})
    row = yaml.safe_load(path.read_text(encoding="utf-8"))["criteria"]["deck"]
    row["citation"].update(edition=np.int32(2021), clause=4)
    row["discharge_time_min"] = np.int32(10)
    criterion = _entry("deck", row, path).criterion
    assert criterion.citation.edition == "2021"
    assert criterion.citation.clause == "4"
    assert criterion.discharge_time_min == 10
    for bad in (np.bool_(True), np.timedelta64(10), np.datetime64("2021-01-01"),
                np.ma.masked, 1 + 0j):
        row["citation"]["clause"] = bad
        with pytest.raises(ValueError, match="clause"):
            _entry("deck", row, path)


def test_integer_key_cannot_overwrite_text_rate(tmp_path):
    path = _write(tmp_path, {"key": '"1"', "rate": 6}, {"key": 1, "rate": 3})
    with pytest.raises(ValueError, match="key"):
        load_criteria_library(path)


def test_explicit_zero_minimum_matches_omitted_minimum(tmp_path):
    import yaml

    path = _write(tmp_path, {"key": "deck"})
    default = load_criteria_library(path)["deck"].criterion
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    data["criteria"]["deck"]["minimum_flow_lpm"] = 0
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    assert load_criteria_library(path)["deck"].criterion == default
