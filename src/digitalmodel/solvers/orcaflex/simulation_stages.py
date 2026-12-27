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
from typing import Any, List


def stage_durations(general: Any) -> List[float]:
    """Every ``General.StageDuration`` value as a float; raises if unreadable."""
    values = general.StageDuration
    try:
        return [float(values[i]) for i in range(len(values))]
    except TypeError as exc:
        raise ValueError("General.StageDuration is not a list of stages") from exc


def has_build_up(general: Any) -> bool:
    """An explicit main first stage or a completed ramp means no build-up."""
    first = getattr(general, "FirstStage", None)
    if first == 1:
        return False
    start = getattr(general, "StartTime", None)
    finish = getattr(general, "RampFinishTime", None)
    # Unset native time values can both be the Orcina default real sentinel.
    if start is None or finish is None or abs(start) > 1e300 or abs(finish) > 1e300:
        return True
    return finish > start


def set_main_stage_duration(general: Any, seconds: float) -> List[float]:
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
    if len(before) != 2 or not has_build_up(general):
        raise ValueError(
            f"the model has {len(before)} stage(s); one duration can be applied only to a "
            "model with a build-up stage and one main stage. Set the stage durations in "
            "the model and run without a duration"
        )
    general.StageDuration[1] = seconds
    after = stage_durations(general)
    if not math.isclose(after[1], seconds) or not math.isclose(after[0], before[0]):
        raise ValueError(f"the model holds stage durations {after} s after {seconds} s was written")
    return after
