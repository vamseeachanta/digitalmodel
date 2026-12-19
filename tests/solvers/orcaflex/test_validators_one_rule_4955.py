"""#4955, second part: a validator that read no data does not pass, and one list
of section names serves the validator, the converter and the format detector."""

import re
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex import modular_input_validation, yaml_validator
from digitalmodel.solvers.orcaflex.format_converter.format_detector import (
    FormatType,
    detect_format,
)
from digitalmodel.solvers.orcaflex.format_converter.section_mapping import SECTION_MAPPING
from digitalmodel.solvers.orcaflex.format_converter.single_to_modular import (
    SingleToModularConverter,
)
from digitalmodel.solvers.orcaflex.section_names import (
    CONFIRMED_SECTIONS,
    SECTION_NAMES,
    UNCONFIRMED_SECTIONS,
)
from digitalmodel.solvers.orcaflex.yaml_validator import validate_orcaflex_yaml

REPO = Path(__file__).resolve().parents[3]
ORCAFLEX = REPO / "docs/domains/orcaflex"

# Files whose header says "Program: OrcaFlex"; together they hold every
# confirmed section name.
NATIVE_FILES = [
    "risers/drilling/bop-hose/proj2/critical_condition.yml",
    "jumper/sut_mm/monolithic/SZ.yml",
    "examples/raw/L02/L02 OC4 Semi-sub.yml",
    "risers/completion/completion_riser.yml",
    "risers/production/scr.yml",
    "examples/raw/L05/L05 Panel pressures.yml",
    "examples/raw/M01/M01 Pipeline walking.yml",
]


def _write(path, text):
    path.write_text(text, encoding="utf-8")
    return path


@pytest.mark.parametrize("text", ["# only a comment\n", "---\n", "null\n"])
def test_file_without_data_is_not_valid(tmp_path, text):
    result = validate_orcaflex_yaml(_write(tmp_path / "model.yml", text))
    assert not result.valid
    assert any("nothing was validated" in issue.message for issue in result.errors)


def test_folder_without_yaml_is_not_valid(tmp_path):
    _write(tmp_path / "readme.txt", "no model here")
    result = validate_orcaflex_yaml(tmp_path)
    assert not result.valid
    assert any("nothing was validated" in issue.message for issue in result.errors)


def test_folder_with_one_comment_only_file_is_not_valid(tmp_path):
    _write(tmp_path / "a.yml", "General:\n  UnitsSystem: SI\n")
    assert validate_orcaflex_yaml(tmp_path).valid
    _write(tmp_path / "b.yml", "# nothing\n")
    assert not validate_orcaflex_yaml(tmp_path).valid


def test_every_confirmed_name_is_in_a_file_written_by_orcaflex():
    found = set()
    for name in NATIVE_FILES:
        text = (ORCAFLEX / name).read_text(encoding="utf-8-sig")
        assert re.search(r"^# Program: OrcaFlex", text[:400], re.M), name
        found |= set(re.findall(r"^([A-Za-z0-9][\w-]*):", text, re.M))
    assert CONFIRMED_SECTIONS <= found
    assert not UNCONFIRMED_SECTIONS & found


def test_the_three_users_share_one_list():
    assert CONFIRMED_SECTIONS.isdisjoint(UNCONFIRMED_SECTIONS)
    assert yaml_validator.VALID_TOP_LEVEL_SECTIONS == SECTION_NAMES
    assert set(SECTION_MAPPING) == SECTION_NAMES


@pytest.mark.parametrize("section", sorted(SECTION_NAMES))
def test_detector_recognises_every_section(tmp_path, section):
    assert detect_format(_write(tmp_path / "m.yml", f"{section}: {{}}\n")) is FormatType.SINGLE


def test_unconfirmed_section_is_a_warning_and_unknown_still_is(tmp_path):
    text = "General:\n  UnitsSystem: SI\nFlexJoints: []\nNoSuchSection: []\nCodeChecks: {}\n"
    result = validate_orcaflex_yaml(_write(tmp_path / "m.yml", text))
    assert result.valid
    by_name = {issue.property: issue.message for issue in result.warnings}
    assert "not established" in by_name["FlexJoints"]
    assert "Unknown top-level section" in by_name["NoSuchSection"]
    assert "CodeChecks" not in by_name


def test_types_are_included_before_the_lines_that_use_them(tmp_path):
    source = _write(tmp_path / "m.yml", (
        "General: {UnitsSystem: SI}\nLines: [{Name: L1}]\nStiffenerTypes: [{Name: S1}]\n"
        "P-yModels: [{Name: P1}]\nMultibodyGroups: [{Name: M1}]\nVessels: [{Name: V1}]\n"))
    report = SingleToModularConverter(source, tmp_path / "out").convert()
    assert not [w for w in report.warnings if "Unknown sections" in w]
    order = re.findall(r"includes/(\S+)", (tmp_path / "out/master.yml").read_text())
    assert order.index("05e_stiffener_types.yml") < order.index("07_lines.yml")
    assert order.index("05f_py_models.yml") < order.index("07_lines.yml")
    assert order.index("06_vessels.yml") < order.index("15a_multibody_groups.yml")


def test_package_example_names_a_method_that_exists():
    methods = re.findall(r"validator\.(\w+)\(", modular_input_validation.__doc__)
    assert methods == ["validate_file"]
    assert all(hasattr(modular_input_validation.ModularInputValidator, m) for m in methods)
