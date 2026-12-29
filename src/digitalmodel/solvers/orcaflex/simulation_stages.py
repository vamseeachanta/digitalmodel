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

import yaml


def stage_durations(general: Any) -> List[float]:
    """Every ``General.StageDuration`` value as a float; raises if unreadable."""
    values = general.StageDuration
    try:
        return [float(values[i]) for i in range(len(values))]
    except TypeError as exc:
        raise ValueError("General.StageDuration is not a list of stages") from exc


def _check_restart(path: Path | None, first_stage: float) -> None:
    """Restart defaults depend on the parent. Require an explicit build-up."""
    if path is None or path.suffix.lower() not in {".yml", ".yaml"}:
        return
    with path.open(encoding="utf-8-sig") as stream:
        for document in yaml.safe_load_all(stream):
            if not isinstance(document, dict) or "RestartingFrom" not in document:
                continue
            general = document.get("General") or {}
            times = [general.get(key) for key in ("StartTime", "RampStartTime", "RampFinishTime")]
            if not all(type(t) in (int, float) and math.isfinite(t) for t in times):
                raise ValueError("restart override requires explicit start and ramp times")
            start, ramp_start, ramp_end = times
            if max(start, ramp_start) >= min(start + first_stage, ramp_end):
                raise ValueError("restart override requires a build-up in the first stage")


def set_main_stage_duration(
    general: Any, seconds: float, *, model_path: Path | None = None,
) -> List[float]:
    """Write ``seconds`` to stage 1 and return the durations read back.

    Stage 0, the build-up stage, is left as it is in the model. Raises
    ValueError for a duration that is not positive and finite, for a model
    without exactly two stages, and when the value read back is not the one
    written.
    """
    if isinstance(seconds, bool) or not isinstance(seconds, (int, float)) \
            or not math.isfinite(seconds) or seconds <= 0:
        raise ValueError(f"the duration must be a positive number of seconds, got {seconds!r}")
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
