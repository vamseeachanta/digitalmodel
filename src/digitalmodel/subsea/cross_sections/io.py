"""YAML/JSON fixture loading and dumping for subsea cross-sections."""

from __future__ import annotations

import json
from pathlib import Path
from tempfile import NamedTemporaryFile
from typing import Any

from ruamel.yaml import YAML

from digitalmodel.subsea.cross_sections.schema import CrossSectionDefinition
from digitalmodel.subsea.cross_sections.validation import revalidated_definition


def _read_data(path: Path) -> dict[str, Any]:
    if path.suffix.lower() == ".json":
        return json.loads(path.read_text(encoding="utf-8"))
    yaml = YAML(typ="safe")
    data = yaml.load(path.read_text(encoding="utf-8"))
    if not isinstance(data, dict):
        raise ValueError(f"fixture {path} must contain a mapping")
    return data


def load_cross_section_fixture(path: str | Path) -> CrossSectionDefinition:
    """Load a YAML or JSON fixture into a validated cross-section definition."""

    fixture_path = Path(path)
    return CrossSectionDefinition.model_validate(_read_data(fixture_path))


def dump_cross_section_fixture(
    definition: CrossSectionDefinition | dict[str, Any], path: str | Path
) -> None:
    """Dump a validated definition to stable YAML or JSON.

    ``definition`` is a ``CrossSectionDefinition`` or a mapping, possibly
    holding nested models. Its fully materialized snapshot is validated before
    any file is written; anything else raises ``TypeError``.
    """

    # Revalidate a plain snapshot so nested models edited after construction,
    # including those inside a mapping, cannot replace a valid fixture.
    data = revalidated_definition(definition).to_serializable_dict()
    output_path = Path(path)
    # A sibling temporary file keeps replacement on one filesystem. Close it
    # before replacement so Windows can rename it.
    stream = NamedTemporaryFile("w", encoding="utf-8", dir=output_path.parent, delete=False)
    temporary = Path(stream.name)
    try:
        with stream:
            if output_path.suffix.lower() == ".json":
                json.dump(data, stream, indent=2, sort_keys=True, ensure_ascii=False)
                stream.write("\n")
            else:
                yaml = YAML()
                yaml.default_flow_style = False
                yaml.indent(mapping=2, sequence=4, offset=2)
                yaml.dump(data, stream)
        temporary.replace(output_path)
    finally:
        temporary.unlink(missing_ok=True)
