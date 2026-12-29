"""Closed-form references for two OpenFOAM free-surface verification cases (#5619).

1. Sharp-crested rectangular weir with a free (ventilated) nappe: discharge per
   unit width against the Rehbock discharge-coefficient form.
2. Hydraulic jump in a horizontal rectangular channel: depth after the jump
   against the Belanger sequent-depth equation.

This module holds the references, the pass limits and the comparison helpers
only. It has no OpenFOAM dependency and builds no case. The solved cases,
their three mesh levels and the verification page are not part of this
module; they remain open on #5619.

Sources and their status
------------------------
Belanger equation. For a horizontal, frictionless rectangular channel with
hydrostatic pressure at both sections, continuity (``q = V1*y1 = V2*y2``) and
the momentum balance between the sections give the momentum function per unit
width ``M(y) = q**2/(g*y) + y**2/2`` with ``M(y1) = M(y2)``. Its non-trivial
root is ``y2/y1 = (sqrt(1 + 8*Fr1**2) - 1)/2``. The equation follows from
those two conservation laws, so the tests check it against the momentum
function, an invariant that does not depend on this module's formula. The
historical attribution is J.B. Belanger (1828); the textbook page locator is
not established in this module.

Rehbock coefficient. ``Q/b = (2/3) * Cd * sqrt(2*g) * H**1.5`` with
``Cd = 0.611 + 0.08*H/P``, where ``H`` is the head above the crest measured
upstream of the drawdown and ``P`` the crest height above the approach-channel
bed. The form and both coefficients are as commonly quoted for T. Rehbock
(1929) in open-channel hydraulics texts. The edition, page and equation
locator were not verified for this change (the reference texts could not be
retrieved from this session), so ``REHBOCK_LOCATOR_VERIFIED`` is ``False`` and
every weir comparison reports it. Rehbock's range of validity (``H/P``,
minimum head, minimum crest height, approach-channel width) is not established
here either; the comparison records ``H/P`` for each point and leaves the
range check to the cited source once it is read. The coefficient assumes a
fully ventilated nappe and no side contraction (a suppressed weir spanning the
channel).

Pass limits (set before any run)
--------------------------------
The limits below are fixed now, before any solved case exists, as #5619 asks.
The practitioner figures quoted on the issue (0.1 to 1.6 % weir, within 0.4 %
jump) are that author's unchecked results and are not used as references.

- ``WEIR_DISCHARGE_TOLERANCE = 0.03``: every head's solved discharge within 3 %
  of the Rehbock value. This allows for the empirical scatter of a
  one-coefficient fit, whose own accuracy is not established here.
- ``JUMP_DEPTH_TOLERANCE = 0.02``: solved depth after the jump within 2 % of
  Belanger. The equation neglects bed friction over the jump length and
  assumes hydrostatic pressure at both sections; 2 % leaves room for both.
- ``MIN_WEIR_HEADS = 4``: the issue asks for four or more heads.

A change to a limit after a run is a change of acceptance criterion and must
be recorded as such, with the run that prompted it.

Verdict operator
----------------
Each verdict is the shared ``relative_error`` operator of
``digitalmodel.infrastructure.analysis_criteria`` (NIST DLMF eq. 3.1.9) with the
inclusive comparator ``<=``: ``|solved - reference| / |reference| <= tolerance``,
the rule this module applied locally before #8266. The comparison is made in
exact rational arithmetic on the shortest decimal text of each float, and its
record (operator, comparator, unit, limit, source) is returned with the result.
The signed float ``deviation`` is still reported beside it. No limit changes.
"""

from __future__ import annotations

import math
from dataclasses import asdict, dataclass
from decimal import Decimal
from typing import Optional, Sequence

from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity
from digitalmodel.verification import GridConvergenceError, grid_convergence

GRAVITY = 9.81  # m/s^2, the value the other OpenFOAM validation cases use

WEIR_DISCHARGE_TOLERANCE = 0.03
JUMP_DEPTH_TOLERANCE = 0.02
MIN_WEIR_HEADS = 4

REHBOCK_CD_INTERCEPT = 0.611
REHBOCK_CD_SLOPE = 0.08
REHBOCK_LOCATOR_VERIFIED = False
REHBOCK_SOURCE = (
    "T. Rehbock (1929), discharge-coefficient form Cd = 0.611 + 0.08 H/P as "
    "commonly quoted in open-channel hydraulics texts; edition, page and "
    "equation locator not established"
)
BELANGER_SOURCE = (
    "Belanger sequent-depth equation, derived from continuity and the momentum "
    "balance for a horizontal frictionless rectangular channel; checked "
    "against the momentum function M(y) = q^2/(g y) + y^2/2"
)

PASS = "pass"
FAIL = "fail"
NOT_EVALUATED = "NOT_EVALUATED"


JUMP_CRITERION_SOURCE = (
    "free_surface_closed_form jump verdict (#5619): solved depth after the jump "
    "within JUMP_DEPTH_TOLERANCE of Belanger, a pre-run limit of this module"
)
WEIR_CRITERION_SOURCE = (
    "free_surface_closed_form weir verdict (#5619): solved discharge per unit "
    "width within WEIR_DISCHARGE_TOLERANCE of Rehbock, a pre-run limit of this module"
)
_VERDICT = {"PASS": PASS, "FAIL": FAIL, "NOT_EVALUATED": NOT_EVALUATED}


def _exact(value: float) -> Decimal:
    """A float as its shortest decimal text (0.02, not 0.0200...04)."""
    return Decimal(repr(float(value)))


def _relative_check(solved: Optional[float], reference: float, tolerance: float,
                    unit: str, source: str) -> tuple:
    """Shared ``relative_error`` verdict and record of ``solved`` against ``reference``.

    The tolerance is the caller's (finite, >= 0); ``solved=None`` is missing
    evidence and gives ``NOT_EVALUATED``.
    """
    tol = float(tolerance)
    if not (math.isfinite(tol) and tol >= 0.0):
        raise ValueError(f"tolerance must be finite and >= 0, got {tolerance!r}")
    criterion = Criterion("relative_error", "<=", unit, Quantity(_exact(tol), "1"), source)
    value = None if solved is None else Quantity(_exact(solved), unit)
    result = criterion.evaluate(value, Quantity(_exact(reference), unit))
    return _VERDICT[result.status], result.to_record()


def _positive(name: str, value: float) -> float:
    v = float(value)
    if not (math.isfinite(v) and v > 0.0):
        raise ValueError(f"{name} must be finite and > 0, got {value!r}")
    return v


# ---------------------------------------------------------------------------
# Hydraulic jump (Belanger)
# ---------------------------------------------------------------------------


def froude_number(q: float, y: float, g: float = GRAVITY) -> float:
    """Froude number ``V/sqrt(g*y)`` of a rectangular-channel section.

    Args:
        q: Discharge per unit width (m^2/s, > 0).
        y: Flow depth (m, > 0).
    """
    q, y, g = _positive("q", q), _positive("y", y), _positive("g", g)
    return q / (y * math.sqrt(g * y))


def momentum_function(q: float, y: float, g: float = GRAVITY) -> float:
    """Momentum function per unit width ``q**2/(g*y) + y**2/2`` (m^2).

    Equal on both sides of a jump in a horizontal frictionless channel.
    """
    q, y, g = _positive("q", q), _positive("y", y), _positive("g", g)
    return q * q / (g * y) + 0.5 * y * y


def belanger_depth_ratio(froude_upstream: float) -> float:
    """Sequent depth ratio ``y2/y1 = (sqrt(1 + 8*Fr1**2) - 1)/2``.

    Raises:
        ValueError: If ``Fr1 <= 1``; a jump needs supercritical inflow.
    """
    fr = _positive("froude_upstream", froude_upstream)
    if fr <= 1.0:
        raise ValueError(f"a hydraulic jump needs Fr1 > 1, got {fr}")
    return 0.5 * (math.sqrt(1.0 + 8.0 * fr * fr) - 1.0)


def belanger_sequent_depth(q: float, y1: float, g: float = GRAVITY) -> float:
    """Depth after the jump (m) for inflow ``q`` (m^2/s) at depth ``y1`` (m)."""
    return float(y1) * belanger_depth_ratio(froude_number(q, y1, g))


def jump_head_loss(y1: float, y2: float) -> float:
    """Energy head lost in the jump, ``(y2 - y1)**3 / (4*y1*y2)`` (m).

    Follows from the specific energy at both sections once the Belanger
    relation holds; used as a reported quantity, not a pass criterion.
    """
    y1, y2 = _positive("y1", y1), _positive("y2", y2)
    return (y2 - y1) ** 3 / (4.0 * y1 * y2)


@dataclass(frozen=True)
class JumpComparison:
    q: float
    y1: float
    froude_upstream: float
    y2_reference: float
    y2_solved: Optional[float]
    deviation: Optional[float]  # (solved - reference) / reference
    tolerance: float
    verdict: str
    source: str = BELANGER_SOURCE
    criterion: Optional[dict] = None  # shared relative_error record (#8266)

    def to_dict(self) -> dict:
        return asdict(self)


def compare_jump(q: float, y1: float, y2_solved: Optional[float],
                 g: float = GRAVITY,
                 tolerance: float = JUMP_DEPTH_TOLERANCE) -> JumpComparison:
    """Compare a solved depth after the jump with Belanger.

    ``y2_solved=None`` (no solved case) gives ``NOT_EVALUATED``, never a pass.
    """
    fr1 = froude_number(q, y1, g)
    y2_ref = float(y1) * belanger_depth_ratio(fr1)
    y2 = None if y2_solved is None else _positive("y2_solved", y2_solved)
    verdict, record = _relative_check(y2, y2_ref, tolerance, "m", JUMP_CRITERION_SOURCE)
    dev = None if y2 is None else (y2 - y2_ref) / y2_ref
    return JumpComparison(q, y1, fr1, y2_ref, y2, dev, tolerance, verdict,
                          criterion=record)


# ---------------------------------------------------------------------------
# Sharp-crested weir (Rehbock)
# ---------------------------------------------------------------------------


def rehbock_discharge_coefficient(head: float, crest_height: float) -> float:
    """Rehbock ``Cd = 0.611 + 0.08*H/P`` (see module docstring for status)."""
    h, p = _positive("head", head), _positive("crest_height", crest_height)
    return REHBOCK_CD_INTERCEPT + REHBOCK_CD_SLOPE * h / p


def weir_discharge_per_width(head: float, crest_height: float,
                             g: float = GRAVITY) -> float:
    """Rehbock discharge per unit width ``(2/3)*Cd*sqrt(2*g)*H**1.5`` (m^2/s)."""
    h = _positive("head", head)
    cd = rehbock_discharge_coefficient(h, crest_height)
    return (2.0 / 3.0) * cd * math.sqrt(2.0 * _positive("g", g)) * h ** 1.5


@dataclass(frozen=True)
class WeirPoint:
    head: float
    h_over_p: float
    q_reference: float
    q_solved: float
    deviation: float
    verdict: str
    criterion: Optional[dict] = None  # shared relative_error record (#8266)


@dataclass(frozen=True)
class WeirComparison:
    crest_height: float
    points: tuple
    tolerance: float
    verdict: str
    reason: str
    locator_verified: bool = REHBOCK_LOCATOR_VERIFIED
    source: str = REHBOCK_SOURCE

    def to_dict(self) -> dict:
        d = asdict(self)
        d["points"] = [asdict(p) for p in self.points]
        return d


def compare_weir(heads: Sequence[float], q_solved: Sequence[float],
                 crest_height: float, g: float = GRAVITY,
                 tolerance: float = WEIR_DISCHARGE_TOLERANCE,
                 min_heads: int = MIN_WEIR_HEADS) -> WeirComparison:
    """Compare solved discharge per unit width with Rehbock at each head.

    Fewer than ``min_heads`` distinct heads gives ``NOT_EVALUATED``: the case
    is incomplete, and a short sweep must not read as a pass. The overall
    verdict is ``fail`` if any head misses the limit.
    """
    heads = [float(h) for h in heads]
    q_solved = [float(q) for q in q_solved]
    if len(heads) != len(q_solved):
        raise ValueError("heads and q_solved must have the same length")
    if len(set(heads)) != len(heads):
        raise ValueError("heads must be distinct")
    points = []
    for h, qs in zip(heads, q_solved):
        q_ref = weir_discharge_per_width(h, crest_height, g)
        qs = _positive("q_solved", qs)
        dev = (qs - q_ref) / q_ref
        verdict, record = _relative_check(qs, q_ref, tolerance, "m^2/s",
                                          WEIR_CRITERION_SOURCE)
        points.append(WeirPoint(h, h / float(crest_height), q_ref, qs, dev,
                                verdict, criterion=record))
    if len(points) < min_heads:
        return WeirComparison(float(crest_height), tuple(points), tolerance, NOT_EVALUATED,
                              f"{len(points)} heads supplied, {min_heads} required")
    misses = [p.head for p in points if p.verdict == FAIL]
    if misses:
        return WeirComparison(float(crest_height), tuple(points), tolerance, FAIL,
                              f"heads outside {tolerance:.1%}: {misses}")
    return WeirComparison(float(crest_height), tuple(points), tolerance, PASS,
                          f"all {len(points)} heads within {tolerance:.1%}")


# ---------------------------------------------------------------------------
# Mesh study
# ---------------------------------------------------------------------------


def mesh_study(cell_sizes: Sequence[float], values: Sequence[float],
               toe_positions: Optional[Sequence[float]] = None) -> dict:
    """Three-mesh GCI of a solved quantity, plus the jump-toe shift with mesh.

    ``cell_sizes`` and ``values`` are fine, medium, coarse. ``toe_positions``
    (m, same order) records how far the jump toe moves between meshes, the
    question #5619 says the practitioner post left open. A GCI that cannot be
    formed (diverging or identical values) is returned as ``NOT_EVALUATED``
    with the reason, never dropped.
    """
    out: dict = {"cell_sizes": [float(h) for h in cell_sizes],
                 "values": [float(v) for v in values]}
    try:
        out["gci"] = grid_convergence(cell_sizes, values).to_dict()
        out["gci_status"] = "evaluated"
    except GridConvergenceError as exc:
        out["gci"] = None
        out["gci_status"] = NOT_EVALUATED
        out["gci_reason"] = str(exc)
    if toe_positions is not None:
        toes = [float(x) for x in toe_positions]
        if len(toes) != 3 or not all(math.isfinite(x) for x in toes):
            raise ValueError("toe_positions needs three finite values: fine, medium, coarse")
        out["toe_positions"] = toes
        out["toe_shift_fine_medium"] = toes[1] - toes[0]
        out["toe_shift_medium_coarse"] = toes[2] - toes[1]
    return out
