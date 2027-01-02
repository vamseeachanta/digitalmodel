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

Slopes, the centreline step and the opening are computed in exact rational
arithmetic from the inputs as given, with
tan(mismatch) = (s_a - s_b) / (1 + s_a * s_b), so no tangent is taken of a
rounded angle. Each result is then rounded once to float (to +-inf when it
is beyond float range, which fails), and the tolerance check compares those
floats with common.limits.within_limit (1e-9 relative). At the edge of that
band the rounding can still decide the verdict. The rounding error is at most
half a unit in the last place, about 1.1e-16 of the value (below 1e-10 m for
any opening under 1,000 km), not a fixed length.
As a conservative exclusion, a mismatch whose tangent is 1e9 or more (within
about 1e-9 rad of 90 degrees) is also rejected, whatever the tolerance. It
catches some right angles hidden by binary rounding of decimal float64
draughts, such as 5.9 and 6.0 m over a 0.1 m span (slope error near 4e-15),
but not all: a short span amplifies the input error (5.9999998 and 6.0 m
over 0.0000002 m give a slope error of 1.6e-9 and a tangent of 6.1e8).
Inputs are taken at their exact value, so the caller sets the precision.
float32 holds a draught only to about 1e-7 relative (5.9 becomes
5.900000095). When exact decimal geometry matters, pass Fraction values
built from decimal strings, e.g. Fraction("5.9"), or int.

The tolerance is a caller input; no yard or class tolerance is established here.
Not covered: hull deflection, hog or sag of either part, wave or wind motion,
and transverse (sway) or longitudinal (surge) offset.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from fractions import Fraction
from numbers import Integral, Rational, Real

from digitalmodel.common.limits import within_limit

__all__ = ["FloatingPart", "JointAlignment", "screen_joint_alignment"]

_MAX_HEEL_DEG = 10.0  # small-angle screen; larger heels are outside its scope
# Conservative exclusion at the 90 deg singularity, as a bound on the tangent:
# reject when tan(mismatch) >= 1e9, i.e. within atan(1e-9), about 1e-9 rad, of
# 90 deg. It catches some, not all, right angles from decimal float64 draughts.
_MAX_TAN_MISMATCH = 10**9


def _real(name: str, value: object) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        out = float(value)
    except OverflowError:
        out = math.inf
    if not math.isfinite(out):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return out


def _exact(value: object) -> Fraction:
    """Exact rational value of a validated real input (no rounding)."""
    if isinstance(value, Integral):
        return Fraction(int(value))
    if isinstance(value, Rational):
        return Fraction(int(value.numerator), int(value.denominator))
    ratio = getattr(value, "as_integer_ratio", None)  # float, NumPy floats
    if ratio is not None:
        n, d = ratio()
        return Fraction(int(n), int(d))
    return Fraction(float(value))


def _to_float(value: Fraction) -> float:
    """Round an exact result to float; beyond float range give +-inf, as float math did."""
    try:
        return float(value)
    except OverflowError:
        return math.inf if value > 0 else -math.inf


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
        if max(self.draft_aft_m, self.draft_fwd_m) <= 0:
            raise ValueError("a floating part needs positive immersion at a mark")
        _positive("mark_span_m", self.mark_span_m)
        _real("joint_from_aft_mark_m", self.joint_from_aft_mark_m)
        heel = _real("heel_deg", self.heel_deg)
        if abs(heel) > _MAX_HEEL_DEG:
            raise ValueError(f"|heel_deg| must be <= {_MAX_HEEL_DEG}, got {heel}")

    def _slope_exact(self) -> Fraction:
        return (_exact(self.draft_fwd_m) - _exact(self.draft_aft_m)) / _exact(self.mark_span_m)

    def _draft_at_joint_exact(self) -> Fraction:
        return _exact(self.draft_aft_m) + self._slope_exact() * _exact(self.joint_from_aft_mark_m)

    @property
    def keel_slope(self) -> float:
        """Draught increase per metre forward (positive when trimmed by the head)."""
        return _to_float(self._slope_exact())

    @property
    def draft_at_joint_m(self) -> float:
        return _to_float(self._draft_at_joint_exact())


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
    Raises ``ValueError`` when the trim mismatch is 90 degrees or more, and,
    as a conservative exclusion, when its tangent is 1e9 or more (within
    about 1e-9 rad of 90 degrees), whatever the tolerance.
    """
    b2 = _positive("half_breadth_m", half_breadth_m)
    _positive("depth_m", depth_m)
    tol = _positive("tolerance_m", tolerance_m)

    step_cl = _to_float(part_a._draft_at_joint_exact() - part_b._draft_at_joint_exact())
    heel_term = b2 * (math.tan(math.radians(float(part_a.heel_deg)))
                      - math.tan(math.radians(float(part_b.heel_deg))))
    step_sb = step_cl + heel_term
    step_ps = step_cl - heel_term
    max_step = max(abs(step_cl), abs(step_sb), abs(step_ps))

    # tan(atan s_a - atan s_b) = (s_a - s_b) / (1 + s_a s_b), exact in rationals;
    # a denominator <= 0 means a mismatch of 90 deg or more.
    s_a, s_b = part_a._slope_exact(), part_b._slope_exact()
    num, den = s_a - s_b, 1 + s_a * s_b
    # Scale both atan2 arguments together so steep slopes cannot overflow float;
    # scale > 0, since num = 0 gives den = 1 + s_a**2.
    scale = max(abs(num), abs(den))
    mismatch = math.atan2(float(num / scale), float(den / scale))
    if den <= 0 or abs(num) >= _MAX_TAN_MISMATCH * den:
        mismatch_deg = math.degrees(mismatch)
        raise ValueError(
            f"trim mismatch {mismatch_deg:.4f} deg is 90 deg or more, or within "
            "about 1e-9 rad of 90 deg (tangent 1e9 or more); the face opening is "
            "undefined or outside this screen there")
    opening = _to_float(_exact(depth_m) * abs(num) / den)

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
