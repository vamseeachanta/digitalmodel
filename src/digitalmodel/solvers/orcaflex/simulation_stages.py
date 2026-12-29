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
from typing import Any, List

from ruamel.yaml import YAML
from ruamel.yaml.nodes import MappingNode

from digitalmodel.common import validate


def model_yaml_reader() -> YAML:
    """Use the model's YAML directive, with the legacy 1.1 default if absent."""
    reader = YAML(typ="safe", pure=True)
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


def _check_restart(path: Path | None, first_stage: float) -> None:
    """For YAML restarts require finite times and a positive first stage in seconds."""
    first_stage = validate.positive("first stage", first_stage)
    if path is None or path.suffix.lower() not in {".yml", ".yaml"}:
        return
    reader = model_yaml_reader()
    with path.open(encoding="utf-8-sig") as stream:
        for document in reader.compose_all(stream):
            if not isinstance(document, MappingNode):
                continue
            # Read only the top level and General. Other sections can repeat keys.
            reader.constructor.flatten_mapping(document)
            if not any(key.value == "RestartingFrom" for key, _ in document.value):
                continue
            general = {}
            for key, section in document.value:
                if key.value == "General" and isinstance(section, MappingNode):
                    general.update(reader.constructor.construct_pairs(section, deep=True))
            try:
                start, ramp_start, ramp_end = (
                    validate.finite(key, general.get(key))
                    for key in ("StartTime", "RampStartTime", "RampFinishTime")
                )
            except (ValueError, TypeError) as exc:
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
