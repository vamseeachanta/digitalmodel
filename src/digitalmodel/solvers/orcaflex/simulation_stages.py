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
from pathlib import Path
from typing import Any, Iterator, List

from ruamel.yaml import YAML
from ruamel.yaml.error import YAMLError
from ruamel.yaml.nodes import MappingNode, SequenceNode
from ruamel.yaml.parser import Parser

from digitalmodel.common import validate


# OrcaFlex data names are case insensitive. Keep user-defined names intact.
_DATA_NAMES = {
    name.casefold(): name
    for name in (
        "General", "RestartingFrom", "IncludeFile", "StartTime", "RampStartTime",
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


def model_entries(path: Path, *, restart_only: bool = False) -> Iterator[tuple[str, Any]]:
    """Read a local YAML path in order, retaining repeated General assignments.

    A trailing '*' (a setting marked as changed) is dropped from the name.
    Includes must resolve below the model directory. A General include supplies
    properties directly, whereas a top-level include supplies model sections.
    The restart guard need not construct unrelated object tables.
    """
    path = path.resolve()
    root = path.parent

    def documents(source: Path, parents: tuple[Path, ...], in_general: bool):
        if source in parents or not source.is_relative_to(root):
            raise ValueError("Cyclic or external IncludeFile")
        reader = model_yaml_reader()

        def entries(mapping: MappingNode, general: bool, sequence: bool = False):
            if not isinstance(mapping, MappingNode):
                raise ValueError("Expected an OrcaFlex mapping")
            reader.constructor.flatten_mapping(mapping)
            if sequence and len(mapping.value) != 1:
                raise ValueError("Expected one IncludeFile per sequence entry")
            for key, node in mapping.value:
                name = key.value
                if not isinstance(name, str):
                    raise ValueError("Expected an OrcaFlex property name")
                # Orcina marks settings changed by hand with a trailing '*'.
                base, bracket, index = name.removesuffix("*").partition("[")
                base = base.removesuffix("*")
                name = _DATA_NAMES.get(base.casefold(), base) + bracket + index
                if name == "IncludeFile":
                    target = reader.constructor.construct_object(node, deep=True)
                    if not isinstance(target, str) or not target.strip():
                        raise ValueError("IncludeFile requires a relative YAML path")
                    relative = Path(target.replace("\\", "/"))
                    if relative.is_absolute() or relative.suffix.lower() not in (".yml", ".yaml"):
                        raise ValueError("IncludeFile requires a relative YAML path")
                    child = (source.parent / relative).resolve()
                    yield from documents(child, (*parents, source), general)
                elif sequence:
                    raise ValueError("Expected an IncludeFile sequence")
                elif not general and name == "General":
                    yield name, list(entries(node, True))
                elif general or not restart_only or name == "RestartingFrom":
                    yield name, reader.constructor.construct_object(node, deep=True)

        with source.open(encoding="utf-8-sig") as stream:
            found = False
            for document in reader.compose_all(stream):
                found = True
                if isinstance(document, SequenceNode):
                    if not document.value:
                        raise ValueError("Expected a non-empty include sequence")
                    for item in document.value:
                        yield from entries(item, in_general, sequence=True)
                else:
                    yield from entries(document, in_general)
            if not found:
                raise ValueError("Expected an OrcaFlex document")

    yield from documents(path, (), False)


def _check_restart(path: Path | None, first_stage: float) -> None:
    """For a YAML path require finite restart times and positive first-stage seconds."""
    first_stage = validate.positive("first stage", first_stage)
    if path is None or path.suffix.lower() not in {".yml", ".yaml"}:
        return
    restart = False
    general = {}
    try:
        for section, value in model_entries(path, restart_only=True):
            if section == "RestartingFrom":
                restart = True
            elif section == "General":
                general.update(value)
        if not restart:
            return
        start, ramp_start, ramp_end = (
            validate.finite(key, general.get(key))
            for key in ("StartTime", "RampStartTime", "RampFinishTime")
        )
    except (OSError, YAMLError, ValueError, TypeError) as exc:
        raise ValueError("restart override requires explicit start and ramp times") from exc
    boundary = validate.finite("first stage end", start + first_stage)
    if not max(start, ramp_start) < ramp_end <= boundary:
        raise ValueError("restart override requires a build-up within the first stage")


def set_main_stage_duration(
    general: Any, seconds: float, *, model_path: Path | None = None,
) -> List[float]:
    """Write ``seconds`` to stage 1 and return the durations read back.

    Stage 0, the build-up stage, is left as it is in the model. Raises
    ValueError for a duration that is not positive and finite, for a model
    without exactly two stages, and when the value read back is not the one
    written. For YAML restarts, the explicit ramp must finish by the end
    of the first stage and after both the restart and the ramp start.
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
    _check_restart(model_path, before[0])
    general.StageDuration[1] = seconds
    after = stage_durations(general)
    if not math.isclose(after[1], seconds) or not math.isclose(after[0], before[0]):
        raise ValueError(f"the model holds stage durations {after} s after {seconds} s was written")
    return after
