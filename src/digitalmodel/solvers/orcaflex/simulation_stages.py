"""Set the duration of the main simulation stage of an OrcaFlex model (#4957).

Orcina, OrcaFlex help, "Dynamic analysis", Time and simulation stages (read
2026-12-19): the build-up stage "is usually numbered 0" and the remaining
stages "are intended as the main stages of analysis".
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Dynamicanalysis.htm

Orcina, OrcaFlex help, "General data: Analysis" (read 2026-12-27): the first
stage number is a label, and the ramp start and finish times set the ramp.
Their "~" defaults are the actual start time (minus the first-stage duration)
and the end of the first stage. A build-up is therefore read from the
effective ramp times, not from the stage number.
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Generaldata,Analysis.htm

A single requested duration therefore has one clear meaning only for a model
with a build-up stage and one main stage. Anything else is refused.
"""

from __future__ import annotations

import math
from typing import Any, List, Optional

from digitalmodel.common import validate


def stage_durations(general: Any) -> List[float]:
    """Every ``General.StageDuration`` value as a positive finite float.

    Raises for a value that is not a list of stages, and for a duration that is
    not a positive finite real (booleans, text, NaN and time objects included).
    """
    values = general.StageDuration
    try:
        count = len(values)
    except TypeError as exc:
        raise ValueError("General.StageDuration is not a list of stages") from exc
    return [validate.positive(f"General.StageDuration[{i}]", values[i]) for i in range(count)]


_UNSET = object()


def _time(general: Any, name: str) -> Optional[float]:
    """A simulation time in s, or None when absent or left at the native '~' default."""
    value = getattr(general, name, _UNSET)
    if value is _UNSET:
        return None
    number = validate.finite(f"General.{name}", value)
    # OrcFxAPI reports a '~' (default) time as a huge finite real sentinel.
    return None if abs(number) > 1e300 else number


def has_build_up(general: Any) -> bool:
    """True when the first stage carries a ramp of nonzero length.

    The stage number (``FirstStage``) is only a label, so it is not used. The
    effective times follow the Orcina General data defaults: start time
    "~" is minus the first-stage duration, ramp start "~" is the start time,
    and ramp finish "~" is the end of the first stage.
    """
    stages = stage_durations(general)
    first = stages[0] if stages else 0.0
    start = _time(general, "StartTime")
    start = -first if start is None else start
    ramp_start = _time(general, "RampStartTime")
    ramp_start = start if ramp_start is None else ramp_start
    ramp_finish = _time(general, "RampFinishTime")
    ramp_finish = start + first if ramp_finish is None else ramp_finish
    return ramp_finish > ramp_start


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
