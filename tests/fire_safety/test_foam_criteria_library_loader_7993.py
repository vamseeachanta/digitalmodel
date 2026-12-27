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
