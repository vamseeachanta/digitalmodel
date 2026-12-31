"""Turbine text data files and OrcaFlex 12.0 (#4821).

Orcina's OrcaFlex 12.0 release notes state that a text data file saved by an
earlier version cannot be opened if it contains a turbine, and nor can an
earlier simulation file. 12.0 converts turbine blades to the beam model only
when it opens a *binary* data file written by an earlier version.

This module reads the writer version from the header OrcaFlex puts on every
text data file (``# Program: OrcaFlex 11.6b``) and refuses, with a message that
names the fix, a turbine model that 12.0 or later cannot open. It needs no
licence: the version to check against is passed in, for example the value of
``OrcFxAPI.DLLVersion()``.
"""

from __future__ import annotations

import re
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import validate

# libyaml when present: the held turbine files run to several MB.
_SAFE_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)

#: First OrcaFlex version that cannot open a pre-12.0 turbine text file.
TURBINE_TEXT_BREAK: tuple[int, int] = (12, 0)

_PROGRAM_RE = re.compile(r"^#\s*Program:\s*OrcaFlex\s+(\S+)", re.MULTILINE)
_VERSION_RE = re.compile(r"\s*([0-9]+)\.([0-9]+)(?:\.[0-9]+)*[a-zA-Z]?\s*")
_PARENTS = ("BaseFile", "BaseFileNoTracking")

FIX = (
    "Open it in OrcaFlex 11.x and save it as a binary data file (.dat), or use "
    "Orcina's convert-text-data-files tool, then open the .dat in 12.0, which "
    "converts the blades to the beam model (#4821)."
)


class TurbineTextFileError(ValueError):
    """A pre-12.0 turbine text data file met OrcaFlex 12.0 or later."""


def parse_version(value: Any) -> tuple[int, int] | None:
    """``"11.6b"``, ``"12.0.1"`` or ``(12, 0)`` -> ``(major, minor)``; else None.

    Accept at least two dotted decimal components with an optional final
    letter, or a tuple of at least two nonnegative whole real scalars.
    Invalid tuple components raise TypeError or ValueError. Unrecognised
    text and other types give None, which the target version gate refuses.
    """
    if isinstance(value, tuple) and len(value) >= 2:
        parts = []
        for index, part in enumerate(value):
            name = f"component {index + 1}"
            number = validate.non_negative(f"OrcaFlex {name} version", part)
            if number != int(number):
                raise ValueError(f"OrcaFlex {name} version must be a whole number, got {part!r}")
            parts.append(int(number))
        return parts[0], parts[1]
    if not isinstance(value, str):
        return None
    match = _VERSION_RE.fullmatch(value)
    if match is None:
        return None
    return int(match.group(1)), int(match.group(2))


def written_by(text: str) -> str | None:
    """The OrcaFlex version named in the file header, as written (``"11.6b"``)."""
    match = _PROGRAM_RE.search(text[:2000])
    return match.group(1) if match else None


def contains_turbines(data: Any) -> bool:
    """True when a parsed flat file or fragment holds a non-empty Turbines section."""
    return isinstance(data, dict) and bool(data.get("Turbines"))


def _merged_turbines(documents: Any) -> dict:
    """One mapping holding the turbines of every YAML document in a text data file.

    OrcaFlex text data files may hold several documents (``---``); a turbine in any
    of them must be checked, and a file without one passes.
    """
    turbines: list = []
    for document in documents:
        if not contains_turbines(document):
            continue
        section = document["Turbines"]
        turbines.extend(section if isinstance(section, list) else [section])
    return {"Turbines": turbines} if turbines else {}


#: Keys of an Orcina named-object block that are commands, not object data.
_NAMED_COMMANDS = frozenset({"New", "Delete", "Select", "Edit", "Rename"})


def _turbine_objects(section: Any) -> list[dict]:
    """The individual turbine mappings of a ``Turbines`` section, in either Orcina syntax.

    List form: each list item is one turbine. Named-object form: a mapping such as
    ``{New: T1, T1: {...}}`` whose mapping values are the named turbines. An item whose
    only non-mapping keys are named-object commands (``New``, ``Delete`` ...) is such a
    block; any other mapping is itself a turbine.
    """
    items = section if isinstance(section, list) else [section]
    objects: list[dict] = []
    for item in items:
        if not isinstance(item, dict):
            continue
        named = [value for value in item.values() if isinstance(value, dict)]
        plain = {key for key, value in item.items() if not isinstance(value, dict)}
        if named and plain <= _NAMED_COMMANDS:
            objects.extend(named)
        else:
            objects.append(item)
    return objects


def _has_key(node: Any, key: str) -> bool:
    """True when *key* names a mapping entry anywhere below *node* (alias cycles safe)."""
    seen: set[int] = set()
    stack = [node]
    while stack:
        item = stack.pop()
        if not isinstance(item, (dict, list)) or id(item) in seen:
            continue
        seen.add(id(item))
        if isinstance(item, dict):
            if key in item:
                return True
            stack.extend(item.values())
        else:
            stack.extend(item)
    return False


def _raw_scan(text: str) -> tuple[bool, bool]:
    """``(has_turbines, has_blade_sections)`` from the raw YAML entries of *text*.

    Orcina applies repeated named-object edits (``T1:`` twice, or a top-level
    ``T1:`` after ``Turbines: {New: T1}``) in file order, while PyYAML keeps only
    the last duplicate key. The composed node graph keeps every entry, so this
    looks there: a non-empty top-level ``Turbines`` entry in any document, and a
    ``BladeSections`` key anywhere in the file. The whole file counts, with no
    tracking of which object an edit names: ``BladeSections`` is turbine blade
    data. A variation can inherit its turbine declaration, so a parent
    reference plus explicit sections is sufficient. Do not load the parent.
    """
    if not isinstance(text, str):
        raise TypeError("model text must be str")
    has_turbines = has_sections = has_parent = False
    seen: set[int] = set()
    stack: list[Any] = []
    for document in yaml.compose_all(text, Loader=_SAFE_LOADER):
        if isinstance(document, yaml.MappingNode):
            for key, value in document.value:
                if key.value in _PARENTS:
                    has_parent = True
                if key.value == "Turbines" and value.value not in ("", [], None) and not (
                        isinstance(value, yaml.ScalarNode) and value.tag.endswith(":null")):
                    has_turbines = True
        stack.append(document)
    while stack:
        node = stack.pop()
        if node is None or id(node) in seen:
            continue
        seen.add(id(node))
        if isinstance(node, yaml.MappingNode):
            for key, value in node.value:
                if isinstance(key, yaml.ScalarNode) and key.value == "BladeSections":
                    has_sections = True
                stack.extend((key, value))
        elif isinstance(node, yaml.SequenceNode):
            stack.extend(node.value)
    return has_turbines or (has_parent and has_sections), has_sections


def blade_data_format(data: Any) -> str | None:
    """``"pre-12"``, ``"12"`` or None, from the blade data names of the turbines.

    Before 12.0 a blade is a list of segmented ``BladeSections``. The 12.0 beam
    blade is given by profile stations (``BladeProfileSpecifiedBy``, read from
    the OrcFxAPI 12.0 turbine data list, #4820). ``BladeSections`` anywhere in
    the section, under a list item or a named object, makes the file pre-12;
    all turbines with ``BladeProfileSpecifiedBy`` and none with sections make it 12.
    """
    if not contains_turbines(data):
        return None
    section = data["Turbines"]
    if _has_key(section, "BladeSections"):
        return "pre-12"
    turbines = _turbine_objects(section)
    if turbines and all("BladeProfileSpecifiedBy" in t for t in turbines):
        return "12"
    return None


def turbine_version_issue(
    text: str, target_version: Any, data: Any = None,
) -> tuple[str, str] | None:
    """Return ``(severity, message)`` when *target_version* cannot open *text*.

    severity is ``"error"`` when the blade data are the pre-12.0 segmented
    sections or the header names a writer before 12.0, and ``"warning"`` when
    neither the blade data nor a header tell the writer version. None when the
    file has no turbine, the target is before 12.0, or the file is 12.0 data.

    Accept YAML text, a target supported by parse_version and optionally a
    parsed model mapping. Variations with explicit BladeSections are pre-12
    even if the turbine declaration occurs only in a parent file.
    """
    if not isinstance(text, str):
        raise TypeError(f"text must be str, got {type(text).__name__}")
    if data is not None and not isinstance(data, dict):
        raise TypeError("parsed model must be a mapping")
    target = parse_version(target_version)
    if target is None:
        raise ValueError(f"target OrcaFlex version not understood: {target_version!r}")
    if target < TURBINE_TEXT_BREAK:
        return None
    raw_turbines, raw_sections = _raw_scan(text)
    if data is None:
        data = _merged_turbines(yaml.load_all(text, Loader=_SAFE_LOADER))
    inherited = any(key in data for key in _PARENTS) and _has_key(data, "BladeSections")
    if not (raw_turbines or inherited or contains_turbines(data)):
        return None
    blades = "pre-12" if raw_sections or inherited else blade_data_format(data)
    if blades == "12":
        return None
    writer_text = written_by(text)
    writer = parse_version(writer_text)
    target_text = ".".join(str(v) for v in target)
    if blades == "pre-12" or (writer is not None and writer < TURBINE_TEXT_BREAK):
        basis = (f"written by OrcaFlex {writer_text}" if writer is not None
                 and writer < TURBINE_TEXT_BREAK else
                 "with pre-12.0 segmented BladeSections")
        return (
            "error",
            f"Turbine model in a text data file {basis}: OrcaFlex "
            f"{target_text} cannot open a turbine text file saved before 12.0 "
            f"(OrcaFlex 12.0 release notes). {FIX}",
        )
    if writer is None:
        return (
            "warning",
            f"Turbines section in a text file with no '# Program: OrcaFlex' "
            f"header and no blade data that tell the version: if it was "
            f"written before 12.0, OrcaFlex {target_text} cannot open it. {FIX}",
        )
    return None


def check_before_load(path: Path | str, target_version: Any) -> None:
    """Raise :class:`TurbineTextFileError` before ``Model.LoadData`` would fail.

    Only text data files (``.yml``/``.yaml``) are checked; a binary ``.dat``
    is what 12.0 converts. A turbine file whose writer cannot be told is not
    refused; :func:`turbine_version_issue` reports it as a warning.
    """
    path = Path(path)
    if path.suffix.lower() not in (".yml", ".yaml"):
        return
    issue = turbine_version_issue(path.read_text(encoding="utf-8-sig"), target_version)
    if issue is not None and issue[0] == "error":
        raise TurbineTextFileError(f"{path.name}: {issue[1]}")
