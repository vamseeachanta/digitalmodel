"""Screen the vertical alignment of two floating hull parts at a joint (#5868, step 3).

When a new block is floated against a ship's aft part for joining, the keels of
the two parts meet at the joint only if their draughts, trims and heels match
there. Each part is a rigid body in the same calm water. Its keel depth at the
joint follows from linear interpolation (or extrapolation) of the draught marks.
Heel moves the bilge corners up or down by (b / 2) * tan(heel).

Returned quantities (metres, radians):
- step at the centreline, starboard and port bilge: keel depth of part A less
  keel depth of part B at the joint, positive where part A sits lower;
- trim mismatch: difference of the two keel slopes, and the face opening it gives
  over the hull depth, depth * tan(|mismatch|). The opening is undefined at a
  mismatch of 90 degrees, so a mismatch of 90 degrees or more is rejected.
  Mismatches within 1e-9 rad of 90 degrees count as 90 degrees, so binary
  rounding of decimal draughts cannot hide a right angle; such an opening
  would exceed 1e9 times the depth and fail any tolerance anyway.

The tolerance is a caller input; no yard or class tolerance is established here.
Not covered: hull deflection, hog or sag of either part, wave or wind motion,
and transverse (sway) or longitudinal (surge) offset.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from numbers import Real

from digitalmodel.common.limits import within_limit

__all__ = ["FloatingPart", "JointAlignment", "screen_joint_alignment"]

_MAX_HEEL_DEG = 10.0  # small-angle screen; larger heels are outside its scope
# Rounding band at the 90 deg singularity. Slopes from decimal draughts carry
# errors near 1e-15 (e.g. 5.9/6.0 over 0.1 m gives 0.9999999999999964, not 1);
# 1e-9 rad covers them with a wide margin and tan(pi/2 - 1e-9) is about 1e9.
_RIGHT_ANGLE_BAND_RAD = 1e-9


def _real(name: str, value: object) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    out = float(value)
    if not math.isfinite(out):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return out


def _positive(name: str, value: object) -> float:
    out = _real(name, value)
    if out <= 0.0:
        raise ValueError(f"{name} must be > 0, got {value!r}")
    return out


@dataclass(frozen=True)
class FloatingPart:
    """One floating part: draughts at its two marks and the joint position.

    ``joint_from_aft_mark_m`` is measured forward from the aft mark; values
    outside 0..``mark_span_m`` extrapolate the draught line.
    ``heel_deg`` is positive with the starboard side down.
    """

    draft_aft_m: float
    draft_fwd_m: float
    mark_span_m: float
    joint_from_aft_mark_m: float
    heel_deg: float = 0.0

    def __post_init__(self) -> None:
        _real("draft_aft_m", self.draft_aft_m)
        _real("draft_fwd_m", self.draft_fwd_m)
        _positive("mark_span_m", self.mark_span_m)
        _real("joint_from_aft_mark_m", self.joint_from_aft_mark_m)
        heel = _real("heel_deg", self.heel_deg)
        if abs(heel) > _MAX_HEEL_DEG:
            raise ValueError(f"|heel_deg| must be <= {_MAX_HEEL_DEG}, got {heel}")

    @property
    def keel_slope(self) -> float:
        """Draught increase per metre forward (positive when trimmed by the head)."""
        return (float(self.draft_fwd_m) - float(self.draft_aft_m)) / float(self.mark_span_m)

    @property
    def draft_at_joint_m(self) -> float:
        return float(self.draft_aft_m) + self.keel_slope * float(self.joint_from_aft_mark_m)


@dataclass(frozen=True)
class JointAlignment:
    step_centreline_m: float
    step_starboard_m: float
    step_port_m: float
    max_step_m: float
    trim_mismatch_rad: float
    face_opening_m: float
    tolerance_m: float
    within_tolerance: bool


def screen_joint_alignment(
    part_a: FloatingPart,
    part_b: FloatingPart,
    *,
    half_breadth_m: float,
    depth_m: float,
    tolerance_m: float,
) -> JointAlignment:
    """Return the keel steps and face opening at the joint against ``tolerance_m``.

    ``within_tolerance`` is True when both the largest keel step and the face
    opening are no greater than ``tolerance_m``; equality is judged to 1e-9
    relative (floating-point rounding only, not an allowance).
    Raises ``ValueError`` when the trim mismatch is 90 degrees or more,
    counting mismatches within 1e-9 rad of 90 degrees as 90 degrees.
    """
    b2 = _positive("half_breadth_m", half_breadth_m)
    depth = _positive("depth_m", depth_m)
    tol = _positive("tolerance_m", tolerance_m)

    step_cl = part_a.draft_at_joint_m - part_b.draft_at_joint_m
    heel_term = b2 * (math.tan(math.radians(float(part_a.heel_deg)))
                      - math.tan(math.radians(float(part_b.heel_deg))))
    step_sb = step_cl + heel_term
    step_ps = step_cl - heel_term
    max_step = max(abs(step_cl), abs(step_sb), abs(step_ps))

    mismatch = math.atan(part_a.keel_slope) - math.atan(part_b.keel_slope)
    if abs(mismatch) >= math.pi / 2 - _RIGHT_ANGLE_BAND_RAD:
        raise ValueError(
            f"trim mismatch {math.degrees(mismatch):.4f} deg is 90 deg or more; "
            "the face opening is undefined there")
    opening = depth * math.tan(abs(mismatch))

    return JointAlignment(
        step_centreline_m=step_cl,
        step_starboard_m=step_sb,
        step_port_m=step_ps,
        max_step_m=max_step,
        trim_mismatch_rad=mismatch,
        face_opening_m=opening,
        tolerance_m=tol,
        within_tolerance=within_limit(max_step, tol) and within_limit(opening, tol),
    )
