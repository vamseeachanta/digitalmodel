"""Set the duration of the main simulation stage of an OrcaFlex model (#4957).

Orcina, OrcaFlex help, "Dynamic analysis", Time and simulation stages (read
2026-12-19): the build-up stage "is usually numbered 0" and the remaining
stages "are intended as the main stages of analysis".
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Dynamicanalysis.htm

A single requested duration therefore has one clear meaning only for a model
with a build-up stage and one main stage. Anything else is refused.
"""

from __future__ import annotations

import math
from contextlib import contextmanager
from io import TextIOWrapper
from pathlib import Path
from typing import Any, Iterator, List
from zipfile import BadZipFile, ZipFile
from zlib import error as ZlibError

from ruamel.yaml import YAML
from ruamel.yaml.error import YAMLError
from ruamel.yaml.nodes import MappingNode, SequenceNode
from ruamel.yaml.parser import Parser

from digitalmodel.common import validate


# OrcaFlex data names are case insensitive. Keep user-defined names intact.
_DATA_NAMES = {
    name.casefold(): name
    for name in (
        "General", "RestartingFrom", "IncludeFile", "BaseFile", "BaseFileNoTracking",
        "Delete", "Deleted", "StartTime", "RampStartTime", "Line", "Vessel", "Buoy",
        "RampFinishTime", "StageDuration", "StageCount", "DynamicsEnabled",
        "DynamicsSolutionMethod", "Vessels", "Lines", "Buoys", "Environment",
    )
}


class _ModelParser(Parser):
    def process_directives(self):
        """Use the legacy default at each unversioned document boundary."""
        try:
            version, tags = super().process_directives()
        except AssertionError as exc:
            # ruamel reports an unsupported YAML minor version as an assertion.
            raise ValueError("Unsupported OrcaFlex YAML directive") from exc
        self.scanner.yaml_version = version or (1, 1)
        return version, tags


def model_yaml_reader() -> YAML:
    """Use the model's YAML directive, with the legacy 1.1 default if absent."""
    reader = YAML(typ="safe", pure=True)
    reader.Parser = _ModelParser
    reader.version = (1, 1)
    return reader


def stage_durations(general: Any) -> List[float]:
    """Read an indexed, one-dimensional sequence of positive finite seconds."""
    values = general.StageDuration
    try:
        # OrcFxAPI exposes an indexed property rather than a Python list.
        stages = validate.finite_values(
            "General.StageDuration", [values[i] for i in range(len(values))]
        )
    except (TypeError, KeyError) as exc:
        raise ValueError("General.StageDuration is not a list of stages") from exc
    if stages.ndim != 1 or (stages <= 0).any():
        raise ValueError("General.StageDuration requires positive seconds")
    return stages.tolist()


_OBJECT_SECTIONS = {"Vessels", "Lines", "Buoys"}
_YAML_SUFFIXES = (".yml", ".yaml")


@contextmanager
def _model_stream(source: Path):
    """Open a UTF-8 text path or stream the only YAML member of a ZIP in place."""
    if source.suffix.lower() != ".zip":
        with source.open(encoding="utf-8-sig") as stream:
            yield stream
        return
    try:
        with ZipFile(source) as archive:
            files = [entry for entry in archive.infolist() if not entry.is_dir()]
            if len(files) != 1 or not files[0].filename.lower().endswith(_YAML_SUFFIXES):
                raise ValueError("Expected a ZIP containing one YAML file")
            with archive.open(files[0]) as member, TextIOWrapper(member, "utf-8-sig") as stream:
                yield stream
    except (BadZipFile, RuntimeError, EOFError, ZlibError) as exc:
        raise ValueError("Unreadable OrcaFlex ZIP") from exc


def model_entries(path: Path, *, restart_only: bool = False) -> Iterator[tuple[str, Any]]:
    """Read a local YAML path in order, retaining repeated assignments.

    Includes accept YAML or a single YAML file in a ZIP. Paths resolve from
    the containing file. Both base directives reset the model. Example analysis
    also expands text restart parents. The runner reads only the restart
    directive and explicit settings, never the restart parent's timing.
    General, Environment and object actions retain order. A sequence of
    includes accepts one or more IncludeFile settings per mapping. Property
    includes expand in place before applying the final Name and Type.
    """
    if not isinstance(path, Path) or not isinstance(restart_only, bool):
        raise ValueError("Expected a model Path and a boolean restart_only flag")

    def documents(source: Path, parents: tuple[Path, ...], context: str):
        if source in parents:
            raise ValueError("Cyclic IncludeFile")
        reader = model_yaml_reader()

        def target_path(node) -> Path:
            target = reader.constructor.construct_object(node, deep=True)
            if not isinstance(target, str) or not target.strip():
                raise ValueError("Expected a non-empty model path")
            return (source.parent / Path(target.replace("\\", "/"))).resolve()

        def section(node, context: str):
            if isinstance(node, SequenceNode):
                if not node.value:
                    raise ValueError("Expected a non-empty include sequence")
                for item in node.value:
                    yield from entries(item, context, sequence=True)
            else:
                yield from entries(node, context)

        def properties(node):
            # Both collection rows and legacy edits can include property files.
            if isinstance(node, MappingNode):
                return dict(entries(node, "properties"))
            return reader.constructor.construct_object(node, deep=True)

        def entries(mapping: MappingNode, context: str, sequence: bool = False):
            if not isinstance(mapping, MappingNode):
                raise ValueError("Expected an OrcaFlex mapping")
            reader.constructor.flatten_mapping(mapping)
            if sequence and not mapping.value:
                raise ValueError("Expected a non-empty IncludeFile entry")
            for key, node in mapping.value:
                raw = key.value
                if not isinstance(raw, str) or not raw.strip():
                    raise ValueError("Expected an OrcaFlex property name")
                # Orcina marks settings changed by hand with a trailing '*'.
                base, bracket, index = raw.removesuffix("*").partition("[")
                base = base.removesuffix("*")
                name = _DATA_NAMES.get(base.casefold(), base) + bracket + index
                if name == "IncludeFile":
                    child = target_path(node)
                    if child.suffix.lower() not in (*_YAML_SUFFIXES, ".zip"):
                        raise ValueError("IncludeFile requires YAML or a ZIP")
                    yield from documents(child, (*parents, source), context)
                elif sequence:
                    raise ValueError("Expected an IncludeFile sequence")
                elif context == "top" and name in ("BaseFile", "BaseFileNoTracking", "RestartingFrom"):
                    child = target_path(node)
                    if restart_only and name == "RestartingFrom":
                        yield name, child
                        continue
                    yield "BaseFile", child
                    if child.suffix.lower() in (*_YAML_SUFFIXES, ".zip"):
                        yield from documents(child, (*parents, source), context)
                    elif not restart_only:
                        raise ValueError("Example analysis requires a text parent")
                elif context == "objects":
                    # Object names are user text: keep them as written.
                    yield reader.constructor.construct_object(key), properties(node)
                elif context == "properties":
                    prop = reader.constructor.construct_object(key)
                    if isinstance(prop, str):
                        prop = prop.removesuffix("*")
                        prop = {"name": "Name", "type": "Type"}.get(prop.casefold(), prop)
                    yield prop, reader.constructor.construct_object(node, deep=True)
                elif context != "top":
                    yield name, reader.constructor.construct_object(node, deep=True)
                elif name == "General" or (name == "Environment" and not restart_only):
                    yield name, list(section(node, name))
                elif not restart_only:
                    if name in _OBJECT_SECTIONS and isinstance(node, MappingNode):
                        yield name, tuple(entries(node, "objects"))
                    elif name in _OBJECT_SECTIONS and isinstance(node, SequenceNode):
                        yield name, [properties(row) for row in node.value]
                    else:
                        # A top-level mapping may edit a legacy object by name.
                        if base.casefold() not in _DATA_NAMES:
                            name = raw
                        yield name, properties(node)

        with _model_stream(source) as stream:
            found = False
            for document in reader.compose_all(stream):
                found = True
                yield from section(document, context)
            if not found:
                raise ValueError("Expected an OrcaFlex document")

    yield from documents(path.resolve(), (), "top")


def restart_settings(path: Path) -> dict | None:
    """Capture explicit restart times at load from a local model Path.

    Ordinary and binary models have no text restart settings. An unreadable
    text model yields an empty mapping so only duration overrides fail.
    """
    if not isinstance(path, Path):
        raise ValueError("Expected a model Path")
    if path.suffix.lower() not in (*_YAML_SUFFIXES, ".zip"):
        return None
    settings = None
    try:
        for section, value in model_entries(path, restart_only=True):
            if section == "BaseFile":
                settings = None
            elif section == "RestartingFrom":
                settings = {}
            elif section == "General" and settings is not None:
                for key, time in value:
                    if key in ("StartTime", "RampStartTime", "RampFinishTime"):
                        settings[key] = time
    except (OSError, YAMLError, ValueError, TypeError):
        return {}
    return settings


def set_main_stage_duration(
    general: Any, seconds: float, *, restart: dict | None = None,
) -> List[float]:
    """Write ``seconds`` to stage 1 and return the durations read back.

    Stage 0, the build-up stage, is left as it is in the model. Raises
    ValueError for a duration that is not positive and finite, for a model
    without exactly two stages, and when the value read back is not the one
    written. For a restart settings mapping, all three times must be finite
    real seconds. The ramp must finish by the end of the first stage and
    after both the restart and ramp start. None means no text restart.
    """
    try:
        seconds = validate.positive("duration", seconds)
    except (TypeError, ValueError) as exc:
        raise ValueError("the duration must be a positive number of seconds") from exc
    before = stage_durations(general)
    if len(before) != 2:
        raise ValueError(
            f"the model has {len(before)} stage(s); one duration can be applied only to a "
            "model with a build-up stage and one main stage. Set the stage durations in "
            "the model and run without a duration"
        )
    if restart is not None:
        if not isinstance(restart, dict):
            raise ValueError("Expected a restart settings mapping")
        try:
            start, ramp_start, ramp_end = (
                validate.finite(key, restart.get(key))
                for key in ("StartTime", "RampStartTime", "RampFinishTime")
            )
        except (ValueError, TypeError) as exc:
            raise ValueError("restart override requires explicit start and ramp times") from exc
        boundary = validate.finite("first stage end", start + before[0])
        if not max(start, ramp_start) < ramp_end <= boundary:
            raise ValueError("restart override requires a build-up within the first stage")
    general.StageDuration[1] = seconds
    after = stage_durations(general)
    if not math.isclose(after[1], seconds) or not math.isclose(after[0], before[0]):
        raise ValueError(f"the model holds stage durations {after} s after {seconds} s was written")
    return after
