"""Canonical OrcaFlex YAML utilities.

Provides the single authoritative OrcaFlexDumper and convenience functions
for loading/dumping OrcaFlex-format YAML files.

Replaces duplicate implementations in:
- scripts/conversion/yaml_to_include.py
- src/digitalmodel/modules/orcaflex/library_generator.py
"""

import logging
import re
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import fast_yaml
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


class _Loader12(OrcaFlexLoader):
    """Use YAML 1.2 number syntax only for documents that declare it.

    YAML 1.2.2 section 10.3.2 (core schema) resolves integers as decimal,
    ``0o`` octal or ``0x`` hexadecimal, and floats without sexagesimal
    (``12:00:00.0``) or underscore forms; those tokens are text. Booleans keep
    the YAML 1.1 forms because OrcaFlex writes ``Yes`` and ``No``.
    """


_INT = "tag:yaml.org,2002:int"
_FLOAT = "tag:yaml.org,2002:float"
_RESOLVERS12 = {
    key: [(tag, pattern) for tag, pattern in entries if tag not in (_INT, _FLOAT)]
    for key, entries in OrcaFlexLoader.yaml_implicit_resolvers.items()
}
_PATTERNS12 = [
    (_INT, re.compile(r"^(?:[-+]?[0-9]+|0o[0-7]+|0x[0-9a-fA-F]+)$"), "+-0123456789"),
    (_FLOAT, re.compile(r"^(?:[-+]?(?:\.[0-9]+|[0-9]+(?:\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?"
                        r"|[-+]?\.(?:inf|Inf|INF)|\.(?:nan|NaN|NAN))$"), "+-.0123456789"),
]
for _tag, _pattern, _first in _PATTERNS12:
    for _char in _first:
        _RESOLVERS12.setdefault(_char, []).append((_tag, _pattern))
_Loader12.yaml_implicit_resolvers = _RESOLVERS12


def _integer12(loader, node):
    token = loader.construct_scalar(node)
    return int(token, 0 if token.startswith(("0o", "0x")) else 10)


_Loader12.add_constructor(_INT, _integer12)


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


class _Dumper12(OrcaFlexDumper):
    """Quote text that the YAML 1.2 loader would read as a number (``"008"``)."""


_Dumper12.yaml_implicit_resolvers = _RESOLVERS12


def _declares_yaml12(lines) -> bool:
    return any(line.split()[:2] == ["%YAML", "1.2"] for line in lines)


def orcaflex_dump(data: dict, path: Path, header: str | None = None) -> None:
    """Dump data to an OrcaFlex-format YAML file.

    Args:
        data: Dictionary to write.
        path: Output file path.
        header: Optional header text (lines starting with # or %YAML).
    """
    path.parent.mkdir(parents=True, exist_ok=True)
    # The dumper must resolve plain scalars as the reader of this header will.
    version12 = bool(header) and _declares_yaml12(header.splitlines())
    content = yaml.dump(
        data,
        Dumper=_Dumper12 if version12 else OrcaFlexDumper,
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
                if stripped.startswith('%YAML') or not stripped.partition('#')[0].strip():
                    header_lines.append(stripped)
                    continue
                if re.match(r'^---(?:\s|$)', stripped):
                    header_lines.append('---')
                in_header = False
            yaml_lines.append(line)

    # The lines keep their newlines; joining with another one would add blank
    # lines inside block scalars.
    version12 = _declares_yaml12(header_lines)
    data = yaml.load(''.join(yaml_lines), Loader=_Loader12 if version12 else OrcaFlexLoader) or {}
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
