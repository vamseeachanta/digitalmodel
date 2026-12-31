"""Pre-12.0 turbine text files meeting OrcaFlex 12.0 (#4821). No licence used."""

from __future__ import annotations

import re
import subprocess
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.turbine_version_gate import (
    TurbineTextFileError,
    blade_data_format,
    check_before_load,
    parse_version,
    turbine_version_issue,
    written_by,
)
from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

REPO = Path(__file__).resolve().parents[3]
TABLE = REPO / "docs/domains/orcaflex/library/turbine-models-orcaflex-version.md"
K01 = REPO / "docs/domains/orcaflex/examples/yml/K01/K01 5MW spar FOWT.yml"
K01_FRAGMENT = (REPO / "docs/domains/orcaflex/examples/modular/K01/K01 5MW spar FOWT"
                "/includes/15_turbines.yml")
BEAM = (REPO / "tests/solvers/orcaflex/modular_generator/goldens/typed"
        "/iea15_beam_rotor/20_generic_objects.yml")

OLD_HEADER = "%YAML 1.1\n# Type: Model\n# Program: OrcaFlex 11.6b\n---\n"
NEW_HEADER = "%YAML 1.1\n# Type: Model\n# Program: OrcaFlex 12.0a\n---\n"
PLAIN_TURBINE = "Turbines:\n  - Name: T1\n    BladeCount: 3\n"
SECTIONS_TURBINE = PLAIN_TURBINE + "    BladeSections:\n      - BladeSectionLength: 5.0\n"
BEAM_TURBINE = PLAIN_TURBINE + "    BladeProfileSpecifiedBy: Span\n"


def test_versions_are_read_from_header_and_dll_strings():
    assert parse_version("11.6b") == (11, 6)
    assert parse_version("12.0.1") == (12, 0)
    assert parse_version((12, 1)) == (12, 1)
    assert parse_version("unknown") is None
    assert written_by(OLD_HEADER) == "11.6b"
    assert written_by(PLAIN_TURBINE) is None


def test_blade_data_names_tell_the_format():
    import yaml

    assert blade_data_format(yaml.safe_load(SECTIONS_TURBINE)) == "pre-12"
    assert blade_data_format(yaml.safe_load(BEAM_TURBINE)) == "12"
    assert blade_data_format(yaml.safe_load(PLAIN_TURBINE)) is None
    assert blade_data_format({"Lines": []}) is None


@pytest.mark.parametrize("text, severity", [
    (OLD_HEADER + PLAIN_TURBINE, "error"),       # header says 11.6b
    (SECTIONS_TURBINE, "error"),                 # fragment with 11.x blade data
    (NEW_HEADER + SECTIONS_TURBINE, "error"),    # 11.x blade data win over a header
    (PLAIN_TURBINE, "warning"),                  # nothing tells the writer
    (NEW_HEADER + PLAIN_TURBINE, None),
    (BEAM_TURBINE, None),                        # 12.0 beam blades
    (OLD_HEADER + "Lines:\n  - Name: L1\n", None),  # no turbine
])
def test_issue_for_target_12(text, severity):
    issue = turbine_version_issue(text, "12.0")
    assert (issue[0] if issue else None) == severity
    if severity == "error":
        assert "cannot open" in issue[1] and "binary data file" in issue[1]


def test_target_before_12_has_no_issue_and_bad_target_is_refused():
    assert turbine_version_issue(OLD_HEADER + SECTIONS_TURBINE, "11.6b") is None
    with pytest.raises(ValueError, match="not understood"):
        turbine_version_issue(OLD_HEADER + SECTIONS_TURBINE, "latest")


def test_validator_reports_held_example_only_when_target_is_12():
    assert not [i for i in OrcaFlexYAMLValidator().validate_file(K01).issues
                if i.property == "Turbines"]
    result = OrcaFlexYAMLValidator(target_orcaflex_version="12.0").validate_file(K01)
    turbine = [i for i in result.issues if i.property == "Turbines"]
    assert len(turbine) == 1 and turbine[0].severity.value == "error"
    assert "11.6b" in turbine[0].message
    assert not result.valid


def test_validator_flags_fragment_and_passes_beam_golden():
    v = OrcaFlexYAMLValidator(target_orcaflex_version="12.0")
    fragment = [i for i in v.validate_file(K01_FRAGMENT).issues if i.property == "Turbines"]
    assert [i.severity.value for i in fragment] == ["error"]
    beam = [i for i in v.validate_file(BEAM).issues if i.property == "Turbines"]
    assert beam == []


def test_check_before_load(tmp_path):
    check_before_load(K01, "11.6b")
    with pytest.raises(TurbineTextFileError, match="K01 5MW spar FOWT.yml"):
        check_before_load(K01, "12.0")
    check_before_load(BEAM, "12.0")
    dat = tmp_path / "model.dat"
    dat.write_bytes(b"\x00binary")
    check_before_load(dat, "12.0")  # binary files are what 12.0 converts


def _turbine_yamls() -> dict[str, Path]:
    # git grep keeps this to tracked files and about a second (a tree walk
    # of docs/ takes minutes).
    out = subprocess.run(
        ["git", "grep", "-l", "-E", "^Turbines:", "--", "docs/*.yml", "tests/*.yml", "src/*.yml"],
        cwd=REPO, capture_output=True, text=True, check=False,
    )
    if out.returncode not in (0, 1):
        pytest.skip(f"git grep unavailable: {out.stderr.strip()}")
    return {rel: REPO / rel for rel in out.stdout.splitlines() if rel}


def test_library_table_lists_every_turbine_yaml_with_its_version():
    rows = {}
    for line in TABLE.read_text(encoding="utf-8").splitlines():
        m = re.match(r"^\| `([^`]+)` \| ([^|]+) \| ([^|]+) \| ([^|]+) \|$", line)
        if m:
            rows[m.group(1)] = [c.strip() for c in m.groups()[1:]]
    found = _turbine_yamls()
    assert sorted(rows) == sorted(found)
    for rel, path in found.items():
        text = path.read_text(encoding="utf-8-sig")
        header, blades, opens = rows[rel]
        assert header == (written_by(text) or "none"), rel
        # Text scan, not a parse: the files run to several MB. The parse path
        # is pinned on K01, its fragment and the beam golden above.
        writer = parse_version(written_by(text))
        pre12 = bool(re.search(r"^\s+BladeSections:", text, re.MULTILINE)) or (
            writer is not None and writer < (12, 0))
        assert blades == ("BladeSections" if "BladeSections:" in text
                          else "BladeProfile (beam)"), rel
        assert opens == ("OrcaFlex 11.x only" if pre12 else "OrcaFlex 12.0 and later"), rel


def test_quoted_turbine_key_cannot_bypass_version_check(tmp_path):
    path = tmp_path / "old.yml"
    path.write_text(OLD_HEADER + SECTIONS_TURBINE.replace("Turbines:", "'Turbines':"))
    with pytest.raises(TurbineTextFileError):
        check_before_load(path, "12.0")


def test_turbine_free_multi_document_model_passes(tmp_path):
    """Review round 2, point 3: Orcina text data files may hold several documents."""
    path = tmp_path / "multi.yml"
    path.write_text("General: {UnitsSystem: SI}\n---\nEnvironment: {WaterDepth: 100}\n")
    assert check_before_load(path, "12.0") is None


def test_turbine_in_a_later_document_is_checked(tmp_path):
    path = tmp_path / "multi.yml"
    path.write_text(OLD_HEADER + "General: {UnitsSystem: SI}\n---\n" + SECTIONS_TURBINE)
    with pytest.raises(TurbineTextFileError):
        check_before_load(path, "12.0")


NAMED_SECTIONS = ("General: {UnitsSystem: SI}\n---\n'Turbines':\n  New: T1\n  T1:\n    BladeCount: 3\n"
                  "    BladeSections:\n      - BladeSectionLength: 5.0\n")


def test_named_turbine_with_blade_sections_is_refused(tmp_path):
    """Review round 3, point 2: Orcina named-object syntax hides BladeSections under T1."""
    path = tmp_path / "named.yml"
    path.write_text(NAMED_SECTIONS)
    assert turbine_version_issue(NAMED_SECTIONS, "12.0")[0] == "error"
    with pytest.raises(TurbineTextFileError):
        check_before_load(path, "12.0")


def test_named_turbine_formats_and_validator_data_route():
    named = {"Turbines": {"New": "T1", "T1": {"BladeCount": 3, "BladeSections": [{"BladeSectionLength": 5.0}]}}}
    assert blade_data_format(named) == "pre-12"
    beam = {"Turbines": {"New": "T1", "T1": {"BladeProfileSpecifiedBy": "Span"}}}
    assert blade_data_format(beam) == "12"
    plain = {"Turbines": {"New": "T1", "T1": {"BladeCount": 3}}}
    assert blade_data_format(plain) is None
    mixed = {"Turbines": [{"New": "T1", "T1": {"BladeProfileSpecifiedBy": "Span"}},
                          {"Name": "T2", "BladeCount": 3}]}
    assert blade_data_format(mixed) is None
    # the validator passes one parsed document as ``data``
    assert turbine_version_issue("", "12.0", named)[0] == "error"
    assert turbine_version_issue("", "12.0", beam) is None


# Review round 4, point 2: Orcina applies successive named-object edits in file order;
# PyYAML keeps only the last duplicate key, so the gate reads the raw mapping entries.
SEQUENTIAL_EDITS = [
    "Turbines:\n  New: T1\n  T1:\n    BladeSections:\n      - BladeSectionLength: 5.0\n"
    "  T1:\n    BladeCount: 3\n",
    "Turbines: {New: T1, T1: {BladeCount: 3}}\nT1:\n  BladeSections:\n    - BladeSectionLength: 5.0\n",
    "Turbines:\n  - Name: T1\n    BladeSections: [{BladeSectionLength: 5.0}]\n"
    "Turbines:\n  - Name: T1\n    BladeCount: 3\n",
    "General: {UnitsSystem: SI}\n---\nTurbines: {New: T1}\n---\nT1:\n  BladeSections: []\n",
    "Turbines:\n  New: T1\n  T1: &blade\n    BladeSections: [{BladeSectionLength: 5.0}]\n"
    "  T1: {BladeCount: 3}\n",
]


@pytest.mark.parametrize("text", SEQUENTIAL_EDITS)
def test_sequential_named_turbine_edits_are_refused(tmp_path, text):
    path = tmp_path / "edits.yml"
    path.write_text(text)
    assert turbine_version_issue(text, "12.0")[0] == "error"
    with pytest.raises(TurbineTextFileError):
        check_before_load(path, "12.0")


def test_raw_scan_also_applies_to_the_validator_data_route():
    text = SEQUENTIAL_EDITS[0]
    data = yaml.safe_load(text)  # the first T1 is already gone
    assert turbine_version_issue(text, "12.0", data)[0] == "error"


def test_blade_sections_without_turbines_and_beam_edits_pass():
    assert turbine_version_issue("T1:\n  BladeSections: []\nLines: []\n", "12.0") is None
    beam = ("Turbines:\n  New: T1\n  T1: {BladeProfileSpecifiedBy: Span}\n"
            "  T1: {BladeProfileSpecifiedBy: Span}\n")
    assert turbine_version_issue(beam, "12.0") is None
    assert turbine_version_issue("Turbines: []\nTurbines: ~\n", "12.0") is None


def test_recursive_alias_does_not_hang():
    text = "Turbines: &t\n  New: T1\n  T1: [*t]\n"
    assert turbine_version_issue(text, "12.0")[0] == "warning"


@pytest.mark.parametrize("target", [True, None, float("nan"), 12.0, (True, False), (12.5, 0),
                                    (float("nan"), 0), (12, -1), "12", "", 3 + 0j, b"12.0"])
def test_malformed_target_versions_are_refused(target):
    with pytest.raises((TypeError, ValueError)):
        turbine_version_issue(SECTIONS_TURBINE, target)


def test_numpy_integer_target_tuple_is_accepted():
    import numpy as np
    assert turbine_version_issue(SECTIONS_TURBINE, (np.int32(12), np.int64(0)))[0] == "error"
    assert turbine_version_issue(SECTIONS_TURBINE, (np.int32(11), np.int32(6))) is None
    with pytest.raises((TypeError, ValueError)):
        turbine_version_issue(SECTIONS_TURBINE, (np.timedelta64(12), 0))
    with pytest.raises((TypeError, ValueError)):
        turbine_version_issue(SECTIONS_TURBINE, (np.bool_(True), 0))


@pytest.mark.parametrize("parent", ["BaseFile", "BaseFileNoTracking"])
def test_inherited_segmented_turbine_is_refused(tmp_path, parent):
    # Orcina, Variation models and Migrating to version 12.0.
    (tmp_path / "base.yml").write_text(OLD_HEADER + SECTIONS_TURBINE)
    child = tmp_path / "child.yml"
    text = OLD_HEADER + f"{parent}: base.yml\nT1:\n  BladeSections: [{{BladeSectionLength: 6.0}}]\n"
    child.write_text(text)
    check_before_load(child, "11.6b")
    with pytest.raises(TurbineTextFileError, match="cannot open"):
        check_before_load(child, "12.0")
    assert turbine_version_issue(text, "12.1", yaml.safe_load(text))[0] == "error"
    result = OrcaFlexYAMLValidator(target_orcaflex_version="12.0").validate_file(child)
    assert [i.severity.value for i in result.issues if i.property == "Turbines"] == ["error"]
    assert turbine_version_issue(OLD_HEADER + f"{parent}: base.yml\nT1: {{BladeProfileSpecifiedBy: Span}}", "12.0") is None


def test_repeated_inherited_edit_survives_yaml_collapse():
    text = "BaseFile: base.yml\nT1: {BladeSections: []}\nT1: {BladeCount: 3}\n"
    assert turbine_version_issue(text, "12.0", yaml.safe_load(text))[0] == "error"


def test_inherited_sections_in_parsed_model_without_source():
    model = {"BaseFile": "base.yml", "T1": {"BladeSections": []}}
    assert turbine_version_issue("", "12.0", model)[0] == "error"


@pytest.mark.parametrize("target", ["12.0junk", "12.0.", "12.0-1", (12, 0, True)])
def test_invalid_version_suffix_on_variation(target):
    with pytest.raises((TypeError, ValueError)):
        turbine_version_issue("BaseFile: base.yml\n", target)


@pytest.mark.parametrize("bad", [True, None, float("nan"), 12 + 0j, b"text"])
def test_variation_gate_requires_yaml_text_even_for_earlier_versions(bad):
    with pytest.raises(TypeError):
        turbine_version_issue(bad, "11.6b")
