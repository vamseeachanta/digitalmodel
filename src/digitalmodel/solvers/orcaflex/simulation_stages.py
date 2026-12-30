"""Set the duration of the main simulation stage of an OrcaFlex model (#4957).

Orcina, OrcaFlex help, "Dynamic analysis", Time and simulation stages (read
2026-12-19): the build-up stage "is usually numbered 0" and the remaining
stages "are intended as the main stages of analysis".
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Dynamicanalysis.htm

Orcina, OrcaFlex help, "General data: Analysis" (read 2026-12-27): the first
stage number is a label, and the ramp start and finish times set the ramp.
For a model that is not a restart analysis, their "~" defaults are the actual
start time (minus the first-stage duration) and the end of the first stage.
"The ramp can effectively be turned off altogether by simply defining a ramp
that is already fully built-up by the time the simulation starts." A build-up
is therefore read from the part of the ramp that falls inside the first stage
of the simulation, not from the stage number. For a restart analysis the "~"
defaults come from the parent model, which is not read here, so a restart
model with a "~" time is refused.
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Generaldata,Analysis.htm

A single requested duration therefore has one clear meaning only for a model
with a build-up stage and one main stage. Anything else is refused.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any, List, Optional, Union

from digitalmodel.common import validate
from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_load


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


def declares_restart(path: Union[str, Path, None]) -> bool:
    """True when ``path`` is OrcaFlex text data for a restart analysis.

    OrcaFlex text data names the parent model with a top-level
    ``RestartingFrom`` key. Binary .dat and .sim files are not inspected and
    return False.
    """
    if path is None:
        return False
    path = Path(path)
    if path.suffix.lower() not in {".yml", ".yaml"}:
        return False
    data, _ = orcaflex_load(path)
    if not isinstance(data, dict):
        raise ValueError("Expected a top-level OrcaFlex YAML mapping")
    return "RestartingFrom" in data


_UNSET = object()


def _time(general: Any, name: str) -> Optional[float]:
    """A simulation time in s, or None when absent or left at the native '~' default."""
    value = getattr(general, name, _UNSET)
    if value is _UNSET:
        return None
    number = validate.finite(f"General.{name}", value)
    # OrcFxAPI reports a '~' (default) time as OrcinaDefaultReal, a huge finite
    # real. ASSUMED cutoff: Orcina's OrcinaDefaultReal page does not give its
    # magnitude, so any |value| above 1e300 s is read as that sentinel.
    return None if abs(number) > 1e300 else number


def has_build_up(general: Any, restart: bool = False) -> bool:
    """True when the ramp builds up during the first stage of the simulation.

    The stage number (``FirstStage``) is only a label, so it is not used. The
    first stage runs from the actual start time to the start time plus the
    first-stage duration. The ramp counts only for the part of it that lies
    inside that interval: a ramp finished before the simulation starts, a
    ramp of zero length, a ramp-down (start after finish) and a ramp that
    begins after the first stage are not a build-up. The "~" defaults are the
    Orcina General data defaults of a model that is not a restart analysis:
    start time is minus the first-stage duration, ramp start is the start time
    and ramp finish is the end of the first stage.

    Accepted input: ``StageDuration`` entries pass ``validate.positive``; each
    of ``StartTime``, ``RampStartTime`` and ``RampFinishTime`` is absent, the
    native "~" sentinel, or passes ``validate.finite``. ``restart`` must be a
    real ``bool``. A restart model with a "~" time raises ValueError, because
    its default comes from the parent model.
    """
    if not isinstance(restart, bool):
        raise TypeError(f"restart must be True or False, got {restart!r}")
    stages = stage_durations(general)
    first = stages[0] if stages else 0.0
    times = {name: _time(general, name) for name in ("StartTime", "RampStartTime", "RampFinishTime")}
    if restart and None in times.values():
        defaults = [name for name, value in times.items() if value is None]
        raise ValueError(
            f"restart analysis with default (~) {', '.join(defaults)}: the default comes "
            "from the parent model, so the build-up stage cannot be identified")
    start = -first if times["StartTime"] is None else times["StartTime"]
    ramp_start = start if times["RampStartTime"] is None else times["RampStartTime"]
    ramp_finish = start + first if times["RampFinishTime"] is None else times["RampFinishTime"]
    return max(ramp_start, start) < min(ramp_finish, start + first)


def set_main_stage_duration(general: Any, seconds: float, restart: bool = False) -> List[float]:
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
    if len(before) != 2 or not has_build_up(general, restart):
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
