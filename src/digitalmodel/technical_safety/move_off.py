"""Emergency move-off screen for a unit moored above wells: kinematics only.

The check asks whether the unit can reach a required distance from the wells
within a required time. Required distance and time are cited, edition-keyed
criteria. The bundled historical values (150 m in 10 min, NORSOK S-DP-001
Rev. 2, 1996, 12.7 and 12.5 item 6, as supplied in issue #3821) are superseded
and tests-only.

Model: the unit is stationary for ``release_time_s`` (decision, mooring release
or winch pay-out, thrust build-up), then moves directly away at the constant
``transit_speed_m_s``:

    t_reach = t_release + d_required / v
    d(T)    = max(0, T - t_release) * v

An acceleration phase is not modelled; it is to be folded into the release time
as an equivalent delay. Mooring restoring force, environmental drift, heading
change, riser or umbilical disconnect sequencing and station-keeping capacity
are not calculated. The achievable speed requires its own citation (DP
capability study, tug or thruster assessment) and has no default.

Unit basis: NIST SP 811 (2008), appendix B.8 (foot, international knot,
minute); conversion uses digitalmodel.units' shared Pint registry.
"""

from __future__ import annotations

from dataclasses import dataclass
import math

from pydantic import field_validator

from digitalmodel.common.limits import within_limit
from digitalmodel.foam_system.sizing import Citation
from digitalmodel.units import ureg
from .criteria import (
    CitedValue,
    EditionCriteria,
    NonNegative,
    Positive,
    ScreeningModel,
    validate_citation,
)


class MoveOffInputs(ScreeningModel):
    """Release delay [s] and sustained transit speed away from the wells [m/s]."""

    release_time_s: NonNegative
    transit_speed_m_s: Positive
    speed_citation: Citation

    _citation_valid = field_validator("speed_citation")(validate_citation)

    @classmethod
    def from_units(
        cls,
        *,
        release_time: float,
        time_unit: str,
        transit_speed: float,
        speed_unit: str,
        speed_citation: Citation,
    ) -> MoveOffInputs:
        """Explicit time and speed units; conversions per NIST SP 811 (2008) B.8."""
        if time_unit not in ("s", "minute"):
            raise ValueError("time_unit must be s or minute")
        if speed_unit not in ("m/s", "ft/s", "knot"):
            raise ValueError("speed_unit must be m/s, ft/s or knot")
        # Validate raw numeric values before Pint can coerce strings or booleans.
        raw = cls(
            release_time_s=release_time,
            transit_speed_m_s=transit_speed,
            speed_citation=speed_citation,
        )
        return cls(
            release_time_s=ureg.Quantity(raw.release_time_s, time_unit)
            .to("s")
            .magnitude,
            transit_speed_m_s=ureg.Quantity(raw.transit_speed_m_s, speed_unit)
            .to("m/s")
            .magnitude,
            speed_citation=raw.speed_citation,
        )


@dataclass(frozen=True)
class MoveOffResult:
    inputs: MoveOffInputs
    criteria: EditionCriteria
    required_distance: CitedValue
    required_time: CitedValue
    time_to_reach_s: float
    distance_at_required_time_m: float

    @property
    def within_required_time(self) -> bool:
        """t_reach <= required time; no station-keeping acceptance is implied."""
        return within_limit(self.time_to_reach_s, self.required_time.value)

    @property
    def time_margin_s(self) -> float:
        return self.required_time.value - self.time_to_reach_s

    @property
    def required_average_speed_m_s(self) -> float:
        """Speed needed after release to just meet the requirement; inf if none."""
        remaining = self.required_time.value - self.inputs.release_time_s
        if remaining <= 0:
            return math.inf
        return self.required_distance.value / remaining


def screen_move_off(
    inputs: MoveOffInputs,
    criteria: EditionCriteria,
    *,
    allow_test_criteria: bool = False,
) -> MoveOffResult:
    """t_reach [s] = t_release + d_required / v; d(T) [m] = max(0, T - t_release) v.

    Both criteria and the speed retain their Citation sidecars in the result.
    """
    # model_copy(update=...) bypasses validation even on frozen models.
    inputs = MoveOffInputs.model_validate(inputs)
    criteria = EditionCriteria.model_validate(criteria)
    distance = criteria.require(
        "move_off_distance", allow_test_criteria=allow_test_criteria
    )
    duration = criteria.require(
        "move_off_time", allow_test_criteria=allow_test_criteria
    )
    validate_citation(inputs.speed_citation)
    t_reach = inputs.release_time_s + distance.value / inputs.transit_speed_m_s
    d_at_t = max(0.0, duration.value - inputs.release_time_s) * inputs.transit_speed_m_s
    if not (math.isfinite(t_reach) and math.isfinite(d_at_t)):
        raise ValueError("move-off time and distance must be finite")
    return MoveOffResult(inputs, criteria, distance, duration, t_reach, d_at_t)
