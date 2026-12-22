"""E03 hinged stinger: buoys on lines are emitted before their lines (#4255).

The checked-in E03 spec has ten 6D buoys whose ``Connection`` is a line
(for example ``6D BuoyS1`` on ``Line25``). ``_SECTION_ORDER`` emits
``6DBuoys`` before ``Lines``, so each such buoy names a line defined later
in the file. #4255 asked whether OrcaFlex loads that forward reference.

The raw E03 file in this repository was written by OrcaFlex 11.6b itself
(``# Program: OrcaFlex 11.6b``). It also puts ``6DBuoys`` before ``Lines``
with the same buoy-on-line connections, so the generator order is the
native order. These tests build the E03 spec and check that it keeps the
native section order. They do not load the generated file in OrcaFlex; that
the generated file loads is not established here (no OrcaFlex load test).
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator.builders.context import (
    BuilderContext,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import (
    GenericModelBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

REPO = Path(__file__).resolve().parents[4]
SPEC = REPO / "docs/domains/orcaflex/library/model_library/e03_detailed_hinged_stinger/spec.yml"
RAW = REPO / "docs/domains/orcaflex/examples/raw/E03/E03 Detailed hinged stinger.yml"


def _top_level_sections(path: Path) -> list[str]:
    """Top-level keys of an OrcaFlex text data file, in file order."""
    sections = []
    for line in path.read_text(encoding="utf-8-sig").splitlines():
        if line and not line[0].isspace() and not line.startswith(("#", "%", "---")):
            key = line.split(":", 1)[0]
            if key and ":" in line:
                sections.append(key)
    return sections


@pytest.fixture(scope="module")
def built() -> dict:
    data = yaml.safe_load(SPEC.read_text(encoding="utf-8"))
    spec = ProjectInputSpec(**data)
    return GenericModelBuilder(spec, BuilderContext()).build()


def test_raw_file_is_orcaflex_written_with_buoys_before_lines():
    head = RAW.read_text(encoding="utf-8-sig").splitlines()[:4]
    assert any("Program: OrcaFlex" in line for line in head)
    sections = _top_level_sections(RAW)
    assert sections.index("6DBuoys") < sections.index("Lines")
    raw = yaml.safe_load(RAW.read_text(encoding="utf-8-sig"))
    line_names = {line["Name"] for line in raw["Lines"]}
    on_lines = [b["Name"] for b in raw["6DBuoys"] if b.get("Connection") in line_names]
    assert len(on_lines) == 10


def test_e03_build_puts_buoys_on_lines_before_their_lines(built):
    keys = list(built)
    assert keys.index("6DBuoys") < keys.index("Lines")
    line_names = {line["Name"] for line in built["Lines"]}
    on_lines = {b["Name"]: b["Connection"] for b in built["6DBuoys"]
                if b.get("Connection") in line_names}
    assert len(on_lines) == 10
    assert on_lines["6D BuoyS1"] == "Line25"


def test_e03_build_host_objects_follow_native_order(built):
    """Vessels, 6D buoys and lines come in the order OrcaFlex 11.6b saved them."""
    hosts = ("Vessels", "6DBuoys", "Lines")
    native = [s for s in _top_level_sections(RAW) if s in hosts]
    generated = [s for s in built if s in hosts]
    assert native == list(hosts)
    assert generated == native
