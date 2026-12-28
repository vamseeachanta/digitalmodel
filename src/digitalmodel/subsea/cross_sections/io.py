"""YAML/JSON fixture loading and dumping for subsea cross-sections."""

from __future__ import annotations

import json
from pathlib import Path
from tempfile import NamedTemporaryFile
from typing import Any

from ruamel.yaml import YAML

from digitalmodel.subsea.cross_sections.schema import CrossSectionDefinition
from digitalmodel.subsea.cross_sections.validation import revalidated_definition


def _parse_text(text: str, as_json: bool, path: Path) -> dict[str, Any]:
    if as_json:
        return json.loads(text)
    data = YAML(typ="safe").load(text)
    if not isinstance(data, dict):
        raise ValueError(f"fixture {path} must contain a mapping")
    return data


def _read_data(path: Path) -> dict[str, Any]:
    return _parse_text(path.read_text(encoding="utf-8"), path.suffix.lower() == ".json", path)


def load_cross_section_fixture(path: str | Path) -> CrossSectionDefinition:
    """Load a YAML or JSON fixture into a validated cross-section definition."""

    fixture_path = Path(path)
    return CrossSectionDefinition.model_validate(_read_data(fixture_path))


def dump_cross_section_fixture(
    definition: CrossSectionDefinition | dict[str, Any], path: str | Path
) -> None:
    """Dump a validated definition to stable YAML or JSON.

    ``definition`` is a ``CrossSectionDefinition`` or a mapping, possibly
    holding nested models in lists, tuples, deques, dict views or iterators.
    Its fully materialized snapshot is validated, and the written text is
    loaded back and validated, before the file is replaced; a failure raises
    ``ValueError`` and leaves any existing file unchanged. Anything other than
    a model or mapping raises ``TypeError``.
    """

    # Revalidate a plain snapshot so nested models edited after construction,
    # including those inside a mapping or any collection the schema accepts,
    # cannot replace a valid fixture.
    data = revalidated_definition(definition).to_serializable_dict()
    output_path = Path(path)
    as_json = output_path.suffix.lower() == ".json"
    # A sibling temporary file keeps replacement on one filesystem. Close it
    # before replacement so Windows can rename it.
    stream = NamedTemporaryFile("w", encoding="utf-8", dir=output_path.parent, delete=False)
    temporary = Path(stream.name)
    try:
        with stream:
            if as_json:
                json.dump(data, stream, indent=2, sort_keys=True, ensure_ascii=False)
                stream.write("\n")
            else:
                yaml = YAML()
                yaml.default_flow_style = False
                yaml.indent(mapping=2, sequence=4, offset=2)
                yaml.dump(data, stream)
        # Load the written text back exactly as load_cross_section_fixture
        # would; a failure raises ValueError and leaves the original file.
        CrossSectionDefinition.model_validate(_parse_text(
            temporary.read_text(encoding="utf-8"), as_json, output_path))
        temporary.replace(output_path)
    finally:
        temporary.unlink(missing_ok=True)
