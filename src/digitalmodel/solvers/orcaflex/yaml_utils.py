"""Canonical OrcaFlex YAML utilities.

Provides the single authoritative OrcaFlexDumper and convenience functions
for loading/dumping OrcaFlex-format YAML files.

Replaces duplicate implementations in:
- scripts/conversion/yaml_to_include.py
- src/digitalmodel/modules/orcaflex/library_generator.py
"""

import logging
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import fast_yaml, validate
from digitalmodel.common.yaml_dump import NoAliasSafeDumper

logger = logging.getLogger(__name__)


def load_yaml_document(path: Path) -> Any:
    """Read UTF-8 YAML, warning when legacy cp1252 decoding is used."""
    try:
        with path.open(encoding="utf-8-sig") as stream:
            return fast_yaml.safe_load(stream)
    except UnicodeDecodeError:
        raw = path.read_bytes()
        text = raw.decode("cp1252")
        logger.warning(
            "Reading YAML file %s with cp1252 after UTF-8 decoding failed; "
            "check the source encoding for mixed or damaged text",
            path,
        )
        return fast_yaml.safe_load(text)


class OrcaFlexLoader(yaml.SafeLoader):
    """Retain native blank scalars as empty text, distinct from defaults.

    OrcaFlex exports empty script fields as blank scalars and numeric default
    fields as ``~``. Collapsing both to None can turn an empty script into the
    executable text ``~`` after dumping. Explicit YAML null tokens (``~``,
    ``null``, ``Null``, ``NULL``) still become None and dump canonically as ``~``.
    Quoted strings retain SafeLoader semantics. This is not lexical round-trip
    preservation, and the subclass does not modify global SafeLoader behavior.
    """


def _construct_native_null(loader: yaml.SafeLoader, node: yaml.ScalarNode) -> Any:
    value = loader.construct_scalar(node)
    return "" if value == "" else None


OrcaFlexLoader.add_constructor('tag:yaml.org,2002:null', _construct_native_null)


class _ConversionLoader(OrcaFlexLoader):
    """Load unique, nonblank text keys and finite numeric object names."""

    def flatten_mapping(self, node: yaml.MappingNode) -> None:
        """Check expanded mapping keys by spelling before building the dict."""
        super().flatten_mapping(node)
        seen = set()
        for index, (key_node, value_node) in enumerate(node.value):
            if not isinstance(key_node, yaml.ScalarNode) or not key_node.value.strip():
                raise ValueError("OrcaFlex mapping keys must be nonblank scalars")
            key = key_node.value
            if key_node.tag in ("tag:yaml.org,2002:int", "tag:yaml.org,2002:float"):
                # YAML 1.1 also resolves times such as 12:30 as numbers.
                if ":" in key:
                    raise ValueError("Time values cannot be OrcaFlex mapping keys")
                validate.finite("OrcaFlex mapping key", self.construct_object(key_node))
                # Replace only this key. An alias may use the same node as a value.
                node.value[index] = yaml.ScalarNode("tag:yaml.org,2002:str", key), value_node
            elif key_node.tag != "tag:yaml.org,2002:str":
                raise ValueError("OrcaFlex mapping keys must be text or finite numbers")
            if key == "includefile":
                key = "IncludeFile"
            if key in seen:
                raise ValueError(f"Repeated {key} in one mapping cannot be converted")
            seen.add(key)


class OrcaFlexDumper(NoAliasSafeDumper):
    """Custom YAML dumper for OrcaFlex format.

    Handles:
    - None -> ~ (OrcaFlex null representation)
    - bool -> Yes/No (OrcaFlex boolean format)
    - sort_keys=False (preserve insertion order)
    - width=1000 (avoid unwanted line wrapping)
    - no anchors or aliases (the OrcaFlex reader rejects them)
    """
    pass


def _represent_none(dumper: yaml.Dumper, data: Any) -> yaml.ScalarNode:
    """Represent None as ~ (OrcaFlex format)."""
    return dumper.represent_scalar('tag:yaml.org,2002:null', '~')


def _represent_bool(dumper: yaml.Dumper, data: Any) -> yaml.ScalarNode:
    """Represent bool as Yes/No (OrcaFlex format)."""
    return dumper.represent_scalar('tag:yaml.org,2002:bool', 'Yes' if data else 'No')


OrcaFlexDumper.add_representer(type(None), _represent_none)
OrcaFlexDumper.add_representer(bool, _represent_bool)


def orcaflex_dump(data: dict, path: Path, header: str | None = None) -> None:
    """Dump data to an OrcaFlex-format YAML file.

    Args:
        data: Dictionary to write.
        path: Output file path.
        header: Optional header text (lines starting with # or %YAML).
    """
    path.parent.mkdir(parents=True, exist_ok=True)
    content = yaml.dump(
        data,
        Dumper=OrcaFlexDumper,
        default_flow_style=False,
        allow_unicode=True,
        sort_keys=False,
        width=1000,
    )
    with open(path, 'w', encoding='utf-8') as f:
        if header:
            f.write(header.rstrip('\n') + '\n')
            if not header.endswith('---'):
                f.write('---\n')
        f.write(content)


def orcaflex_load(path: Path) -> tuple[dict, list[str]]:
    """Load an OrcaFlex-format YAML file, preserving header comments.

    Args:
        path: Path to YAML file.

    Returns:
        Tuple of (parsed data dict, list of header comment lines).
    """
    header_lines: list[str] = []
    yaml_lines: list[str] = []
    in_header = True

    with open(path, encoding='utf-8-sig') as f:
        for line in f:
            stripped = line.rstrip('\n')
            if in_header:
                if stripped.startswith(('%YAML', '#', '---')) or stripped == '':
                    header_lines.append(stripped)
                    if stripped == '---':
                        in_header = False
                    continue
                else:
                    in_header = False
            yaml_lines.append(line)

    # The lines keep their newlines; joining with another one would add blank
    # lines inside block scalars.
    data = yaml.load(''.join(yaml_lines), Loader=_ConversionLoader) or {}
    return data, header_lines


def read_compound_table(properties: dict, required: set[str]) -> tuple[str, list[str], list]:
    """Find one unambiguous compound table, accepting reordered columns."""
    matches = []
    for key, rows in properties.items():
        if not isinstance(key, str):
            continue
        columns = [column.strip() for column in key.split(",")]
        if required.issubset(columns):
            matches.append((key, columns, rows))
    if len(matches) != 1:
        raise ValueError(f"Expected one table containing {sorted(required)}")
    key, columns, rows = matches[0]
    if len(set(columns)) != len(columns) or not isinstance(rows, list) or not rows:
        raise ValueError(f"Invalid table: {key}")
    for row in rows:
        if not isinstance(row, list) or len(row) > len(columns):
            raise ValueError(f"Invalid row in table: {key}")
        if not required.issubset(columns[:len(row)]):
            raise ValueError(f"Missing required cell in table: {key}")
    return key, columns, rows


def model_direction(direction, north):
    """Convert between global azimuth and clockwise bearing from declared North.

    The same reflection converts in either direction. ``north`` is None when
    the model declares no North; directions are then global azimuths (the
    legacy input convention) and are returned unchanged. A declared North,
    zero included, reflects. Accepted domain: when North is declared, both
    angles are finite real scalars in degrees; booleans, None, NaN, text,
    complex and time values are refused.
    """
    if north is None:
        return direction
    north = validate.finite("NorthDirection", north)
    return (north - validate.finite("direction", direction)) % 360
