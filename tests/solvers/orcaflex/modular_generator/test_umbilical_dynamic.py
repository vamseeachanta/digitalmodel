"""Typed dynamic umbilical, verified against the public equivalent section (#3979)."""

from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

DOCS = Path(__file__).resolve().parents[4] / "docs/domains/orcaflex"
EXAMPLE = DOCS / "examples/modular/typed/umbilical_dynamic/spec.yml"
LIBRARY = DOCS / "library/line_types/umb_flex_dynamic.yml"
GOLDEN = Path(__file__).parent / "goldens/typed/umbilical_dynamic"


def _read(path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))


@pytest.fixture
def includes(tmp_path):
    spec = ProjectInputSpec(**_read(EXAMPLE))
    assert spec.is_riser() and not spec.is_generic()
    ModularModelGenerator.from_spec(spec).generate(tmp_path / "model")
    return tmp_path / "model/includes"


def test_equivalent_section_matches_library(includes):
    section, = _read(includes / "05_riser_line_types.yml")["LineTypes"]
    reference = _read(LIBRARY)
    assert section["Name"] == LIBRARY.stem.upper()
    # The library uses YAML Yes, the generator quotes the OrcaFlex token.
    assert reference.pop("CompressionIsLimited") is True
    assert section["CompressionIsLimited"] == "Yes"
    assert {key: section[key] for key in reference} == reference
    assert section["Cd"] == [1.2, None, 0.008]


def test_umbilical_length_and_mass(includes):
    line, = _read(includes / "07_riser_lines.yml")["Lines"]
    section, = _read(includes / "05_riser_line_types.yml")["LineTypes"]
    assert _read(includes / "01_general.yml")["General"]["UnitsSystem"] == "SI"
    assert line["IncludeTorsion"] == "No"
    assert line["ContentsDensity"] == 0
    row, = line["LineType, Length, TargetSegmentLength"]
    assert row == [section["Name"], 180, 2]
    # UMB_FLEX_DYNAMIC in templates/components/lines/umbilicals.csv, 35.2 kg/m.
    assert row[1] * section["MassPerUnitLength"] == pytest.approx(6.336)  # te


def test_umbilical_includes_match_golden(includes):
    expected = sorted(path.name for path in GOLDEN.glob("*.yml"))
    assert expected == sorted(path.name for path in includes.glob("*.yml"))
    for name in expected:
        assert _read(includes / name) == _read(GOLDEN / name), name
