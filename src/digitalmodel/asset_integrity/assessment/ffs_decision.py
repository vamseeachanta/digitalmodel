# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""FFS decision engine — translate assessment margins into action verdicts.

One shared verdict vocabulary for every asset class (issue #2205, owner
decision D1 = A) with a per-class *action map* that gives each class its
native report wording.  The decision tree follows API 579-1/ASME FFS-1 2021
Edition Figure 2.1 (Assessment Flowchart) and Section 2.4.2; other classes
reuse the same tree with their own margin (RSF, reserve factor, thickness
ratio, RSR, ...) and their own bands.

Verdict vocabulary (shared)
---------------------------
ACCEPT       Screening passes with margin clear of the monitor band.
MONITOR      Screening passes but margin is close to the allowable —
             increase inspection frequency.  (M_a <= M < M_a + monitor_band)
DERATE       Screening fails but a reduced rating (pressure, tension limit,
             load / exposure category) brings the component back to
             acceptance.  ``RE_RATE`` is an alias kept for existing callers.
             (derate_floor <= M < M_a)
REPAIR       Screening fails and de-rating is not viable; physical repair.
REPLACE      Margin is below the de-rating floor.
ESCALATE     Margin cannot be evaluated by screening (non-finite) — hand off
             to a higher assessment level.  Also issued when an applicability
             flag was raised by a strength method (the defect lies outside
             the method's calibrated range, #1094): no numeric verdict is
             issued, the margin is echoed for reference only and a Level 3 /
             engineering review is required.

Per-class action map (report wording)
-------------------------------------
pressure / pipeline / tank   ACCEPT / MONITOR / RE_RATE / REPAIR / REPLACE
mooring_chain                CONTINUE / SHORTEN INTERVAL / REDUCE TENSION
                             LIMIT / REPLACE SEGMENT / REPLACE LINE
hull_plating                 ACCEPT / SUBSTANTIAL CORROSION / RESTRICT
                             LOADING / RENEW / RENEW (EXTENSIVE)
jacket_member                ACCEPT / MONITOR / MITIGATE / REPAIR /
                             REPLACE MEMBER

Units
-----
Margins are dimensionless ratios (plain floats or dimensionless pint
quantities).  Remaining life is in years (plain float) or any pint time
quantity.  De-rating callables are built from unit-tagged limits
(:func:`reduced_mawp`, :func:`scaled_limit`) and reject bare floats or
mismatched dimensions with :class:`UnitTagError`.  The legacy
:meth:`FFSDecision.decide` signature keeps its inch / psi contract by tagging
its inputs internally.

References:
  API 579-1/ASME FFS-1 2021 §2.4.2, Figure 2.1
  ASME PCC-2-2026 (repair methods; edition updated from 2022 under #4924,
  public summaries only, standard text not held)
  API RP 2SK (mooring), IACS UR Z (hull renewal), API RP 2SIM (jackets)
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from enum import Enum
from typing import Any, Callable, Mapping, Optional, Union

import numpy as np

from digitalmodel.asset_integrity.applicability import Applicability, merge
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.units import Q_, ureg

Number = Union[int, float]
QuantityLike = Union[Number, "ureg.Quantity"]


class UnitTagError(TypeError):
    """An input is missing its unit tag or carries the wrong dimension."""


# ---------------------------------------------------------------------------
# Shared verdict vocabulary
# ---------------------------------------------------------------------------
class Verdict(str, Enum):
    """Shared FFS verdict set.  ``RE_RATE`` is an alias of ``DERATE``."""

    ACCEPT = "ACCEPT"
    MONITOR = "MONITOR"
    DERATE = "DERATE"
    RE_RATE = "DERATE"  # alias — legacy name
    REPAIR = "REPAIR"
    REPLACE = "REPLACE"
    ESCALATE = "ESCALATE"

    @classmethod
    def _missing_(cls, value: object):
        if value == "RE_RATE":
            return cls.DERATE
        return None


class AssetClass(str, Enum):
    PRESSURE = "pressure"
    PIPELINE = "pipeline"
    MOORING_CHAIN = "mooring_chain"
    HULL_PLATING = "hull_plating"
    JACKET_MEMBER = "jacket_member"
    TANK = "tank"


@dataclass(frozen=True)
class DecisionBands:
    """Per-class decision thresholds (defaults are today's pressure values)."""

    monitor_band: float = 0.05   # MONITOR when M_a <= M < M_a + monitor_band
    derate_floor: float = 0.50   # REPLACE when M < derate_floor
    repair_life_yr: float = 2.0  # REPAIR when screening fails and life is short


@dataclass(frozen=True)
class AssetClassPolicy:
    """Everything class-specific: bands, wording, margin label, fallback note."""

    name: str
    bands: DecisionBands
    actions: Mapping[Verdict, str]
    margin_label: str
    no_derate_note: str


_PRESSURE_ACTIONS = {
    Verdict.ACCEPT: "ACCEPT",
    Verdict.MONITOR: "MONITOR",
    Verdict.DERATE: "RE_RATE",
    Verdict.REPAIR: "REPAIR",
    Verdict.REPLACE: "REPLACE",
    Verdict.ESCALATE: "ESCALATE",
}
_MOORING_ACTIONS = {
    Verdict.ACCEPT: "CONTINUE",
    Verdict.MONITOR: "SHORTEN INTERVAL",
    Verdict.DERATE: "REDUCE TENSION LIMIT",
    Verdict.REPAIR: "REPLACE SEGMENT",
    Verdict.REPLACE: "REPLACE LINE",
    Verdict.ESCALATE: "ESCALATE",
}
_HULL_ACTIONS = {
    Verdict.ACCEPT: "ACCEPT",
    Verdict.MONITOR: "SUBSTANTIAL CORROSION",
    Verdict.DERATE: "RESTRICT LOADING",
    Verdict.REPAIR: "RENEW",
    Verdict.REPLACE: "RENEW (EXTENSIVE)",
    Verdict.ESCALATE: "ESCALATE",
}
_JACKET_ACTIONS = {
    Verdict.ACCEPT: "ACCEPT",
    Verdict.MONITOR: "MONITOR",
    Verdict.DERATE: "MITIGATE",
    Verdict.REPAIR: "REPAIR",
    Verdict.REPLACE: "REPLACE MEMBER",
    Verdict.ESCALATE: "ESCALATE",
}

_PRESSURE_NOTE = "Reduce MAWP or operating pressure."

ASSET_CLASSES: Mapping[str, AssetClassPolicy] = {
    "pressure": AssetClassPolicy(
        "pressure", DecisionBands(), _PRESSURE_ACTIONS, "RSF", _PRESSURE_NOTE
    ),
    "pipeline": AssetClassPolicy(
        "pipeline", DecisionBands(), _PRESSURE_ACTIONS, "RSF", _PRESSURE_NOTE
    ),
    "tank": AssetClassPolicy(
        "tank", DecisionBands(), _PRESSURE_ACTIONS, "RSF", _PRESSURE_NOTE
    ),
    "mooring_chain": AssetClassPolicy(
        "mooring_chain", DecisionBands(), _MOORING_ACTIONS, "RF",
        "Reduce the line tension limit or pretension.",
    ),
    "hull_plating": AssetClassPolicy(
        "hull_plating", DecisionBands(), _HULL_ACTIONS, "t_ratio",
        "Restrict loading until renewal.",
    ),
    "jacket_member": AssetClassPolicy(
        "jacket_member", DecisionBands(), _JACKET_ACTIONS, "RSR",
        "Mitigate: reduce loads or exposure category.",
    ),
}


def _policy(asset_class: Union[str, AssetClass]) -> AssetClassPolicy:
    key = asset_class.value if isinstance(asset_class, AssetClass) else str(asset_class)
    try:
        return ASSET_CLASSES[key]
    except KeyError:
        raise ValueError(
            f"Unknown asset_class {key!r}; expected one of {sorted(ASSET_CLASSES)}"
        ) from None


def action_for(verdict: Union[Verdict, str], asset_class: Union[str, AssetClass]) -> str:
    """Class-native report wording for a shared verdict."""
    return _policy(asset_class).actions[Verdict(verdict)]


# ---------------------------------------------------------------------------
# Unit tagging helpers
# ---------------------------------------------------------------------------
def _is_quantity(x: Any) -> bool:
    return isinstance(x, ureg.Quantity)


def _require(q: Any, dimension: str, what: str) -> "ureg.Quantity":
    if not _is_quantity(q):
        raise UnitTagError(f"{what} must be a unit-tagged Quantity with {dimension}, got {type(q).__name__}")
    if not q.check(dimension):
        raise UnitTagError(f"{what} must have dimension {dimension}, got {q.units}")
    return q


def _dimensionless(x: QuantityLike, what: str) -> float:
    if _is_quantity(x):
        if not x.dimensionless:
            raise UnitTagError(f"{what} is a ratio and must be dimensionless, got {x.units}")
        validate.real(what, x.magnitude)
        x = x.to("dimensionless").magnitude
    return validate.real(what, x)


def _years(x: QuantityLike, what: str = "remaining_life_yr") -> float:
    if _is_quantity(x):
        validate.real(what, x.magnitude)
        x = _require(x, "[time]", what).to("year").magnitude
    return validate.real(what, x)


def remaining_life(t_mm: "ureg.Quantity", t_min: "ureg.Quantity",
                   rate: "ureg.Quantity") -> float:
    """Linear remaining-life projection, unit-aware.  Returns years.

    ``float('inf')`` when the rate is an explicit zero (qualified unlimited
    life); ``0.0`` when t_mm <= t_min.  Non-finite or negative thicknesses and
    a non-finite or negative rate raise ``ValueError`` (#3279 A14).
    """
    t_mm = _require(t_mm, "[length]", "t_mm")
    t_min = _require(t_min, "[length]", "t_min")
    rate = _require(rate, "[length]/[time]", "corrosion rate")
    for name, value in (("t_mm", t_mm), ("t_min", t_min), ("corrosion rate", rate)):
        validate.non_negative(name, value.magnitude)
    # Conversion roundoff at equal walls must not create unlimited life.
    if within_limit(t_mm.magnitude, t_min.to(t_mm.units).magnitude):
        return 0.0
    if rate.magnitude == 0.0:
        return float("inf")
    return float(((t_mm - t_min) / rate).to("year").magnitude)


# ---------------------------------------------------------------------------
# De-rating callables
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class Derating:
    """A reduced rating and the sentence the report quotes for it.

    ``rating`` names what was reduced: ``"mawp"`` only for the
    :func:`reduced_mawp` pressure rating, otherwise ``"limit"`` (a tension,
    stress or load limit).  A stress limit shares the pressure dimension but
    is not an operating pressure (#2331).
    """

    value: "ureg.Quantity"
    note: str
    rating: str = "limit"


DerateFn = Callable[[float, float], Optional[Derating]]


def _allowable_text(value: float) -> str:
    """Preserve the supplied threshold when two decimals would change it."""
    return f"{value:.2f}" if round(value, 2) == value else str(value)


def scaled_limit(limit: "ureg.Quantity", dimension: str, *, label: str = "limit_r",
                 reference: str = "limit x M/M_a") -> DerateFn:
    """Build a de-rating callable: ``limit_r = limit * min(1, M / M_a)``.

    The limit must be a unit-tagged Quantity of ``dimension`` (e.g. ``[force]``
    for a mooring tension limit).  The callable returns ``None`` when the
    allowable is non-positive or either ratio input is non-finite.
    """
    limit = _require(limit, dimension, "limit")
    validate.positive("limit", limit.magnitude)

    def _derate(margin: float, allowable: float) -> Optional[Derating]:
        margin = validate.real("margin", margin)
        allowable = validate.real("allowable", allowable)
        if not math.isfinite(allowable) or allowable <= 0 or not math.isfinite(margin):
            return None
        value = limit * min(1.0, max(0.0, margin) / allowable)
        # Keep whole-unit wording only when it neither raises the limit
        # nor loses more than 0.1% of the calculated rating.
        magnitude = float(value.magnitude)
        whole = round(magnitude)
        shown = (str(whole) if within_limit(whole, magnitude)
                 and math.isclose(whole, magnitude, rel_tol=0.001) else f"{magnitude:.15g}")
        note = f"{label}={shown} {value.units:~} ({reference})."
        return Derating(value, note)

    return _derate


def reduced_mawp(design_pressure: "ureg.Quantity") -> DerateFn:
    """Pressure default: MAWP_r = MAWP * min(1, RSF/RSFa), API 579-1 §2.4.2.2."""
    fn = scaled_limit(
        design_pressure, "[pressure]", label="MAWP_r",
        reference="MAWP x RSF/RSFa, API 579-1 §2.4.2.2",
    )

    def _derate(margin: float, allowable: float) -> Optional[Derating]:
        d = fn(margin, allowable)
        return None if d is None else Derating(d.value, "Re-rate to " + d.note, "mawp")

    return _derate


# ---------------------------------------------------------------------------
# Decision
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class Decision:
    verdict: Verdict
    action: str
    asset_class: str
    margin: float
    margin_allowable: float
    remaining_life_yr: float
    governing_criterion: str
    derated: Optional["ureg.Quantity"] = None
    applicability: Applicability = field(default_factory=Applicability)
    margin_label: str = "RSF"
    derated_rating: Optional[str] = None

    def to_dict(self) -> dict:
        """Legacy-shaped, JSON-friendly payload (``verdict`` is the shared word).

        ``applicability`` echoes the ``{ok, flags, notes}`` validity record
        (all-clear when none was supplied, #1094).

        ``rsf``/``rsf_a`` are filled only when the class margin is an RSF and
        ``rerated_mawp_psi`` only for a :func:`reduced_mawp` rating; other
        margins and limits (stress, tension) read ``margin``/``derated`` with
        ``margin_label``/``derated_rating`` (#2331).
        """
        rerated_psi = None
        derated_mag = derated_units = None
        if self.derated is not None:
            derated_mag = float(self.derated.magnitude)
            derated_units = f"{self.derated.units:~}"
            if self.derated_rating == "mawp" and self.derated.check("[pressure]"):
                rerated_psi = float(self.derated.to("psi").magnitude)
        is_rsf = self.margin_label == "RSF"
        return {
            "verdict": self.verdict.value,
            "action": self.action,
            "asset_class": self.asset_class,
            "remaining_life_yr": self.remaining_life_yr,
            "governing_criterion": self.governing_criterion,
            "margin": self.margin,
            "margin_allowable": self.margin_allowable,
            "margin_label": self.margin_label,
            "rsf": self.margin if is_rsf else None,
            "rsf_a": self.margin_allowable if is_rsf else None,
            "rerated_mawp_psi": rerated_psi,
            "derated": derated_mag,
            "derated_units": derated_units,
            "derated_rating": None if derated_mag is None else self.derated_rating,
            "applicability": self.applicability.to_dict(),
        }


def decide(
    margin: QuantityLike,
    margin_allowable: QuantityLike,
    remaining_life_yr: Optional[QuantityLike],
    asset_class: Union[str, AssetClass],
    *,
    derate: Optional[DerateFn] = None,
    bands: Optional[DecisionBands] = None,
    screening_pass: Optional[bool] = None,
    applicability: Optional[Applicability] = None,
) -> Decision:
    """Shared FFS decision tree for any asset class.

    Args:
        margin: Dimensionless strength margin (RSF, reserve factor, thickness
            ratio, RSR ...).  Larger is safer; ``margin >= margin_allowable``
            passes.  Non-finite -> ESCALATE.
        margin_allowable: Allowable margin (e.g. RSFa = 0.90).
        remaining_life_yr: Years (float) or a pint time quantity. None/NaN
            means unknown; an explicit passing strength screen may omit life.
            Zero or -inf life withholds ACCEPT/MONITOR even when
            ``screening_pass`` is True (REPAIR for zero, ESCALATE for -inf).
        asset_class: One of :data:`ASSET_CLASSES`.
        derate: Injected de-rating callable ``(margin, allowable) -> Derating``
            built with :func:`reduced_mawp` / :func:`scaled_limit`.  Evaluated
            on every verdict (reported alongside), quoted on DERATE.
        bands: Override the class's :class:`DecisionBands`.
        screening_pass: Whether the primary screening passed.  ``None``
            derives it as ``margin >= allowable and remaining_life > 0``; the
            legacy wrapper passes the Level 1/Level 2 outcome explicitly.
        applicability: Validity record from the strength method(s) (#1094).
            When any flag is raised the verdict is ESCALATE and the numeric
            tree is bypassed; the margin is still echoed for reference.
            ``None`` means "no flags" so existing callers are unaffected.
    """
    policy = _policy(asset_class)
    app = merge(applicability)
    b = policy.bands if bands is None else bands
    if not isinstance(b, DecisionBands):
        raise TypeError("bands must be DecisionBands or None")
    if screening_pass is not None and not isinstance(screening_pass, (bool, np.bool_)):
        raise TypeError("screening_pass must be boolean or None")
    m = _dimensionless(margin, "margin")
    m_a = _dimensionless(margin_allowable, "margin_allowable")
    # Pressure Level 2 uses fractions. Capacity/demand adapters can exceed unity.
    if policy.name == "pressure":
        if math.isfinite(m) and not 0 <= m <= 1:
            raise ValueError("pressure margin (rsf) must be between 0 and 1")
        if math.isfinite(m_a) and m_a > 1:
            raise ValueError("pressure margin_allowable (rsf_a) cannot exceed 1")
    life = float("nan") if remaining_life_yr is None else _years(remaining_life_yr)
    lbl = policy.margin_label
    measured = math.isfinite(m) and m > 0.0 and math.isfinite(m_a) and m_a > 0.0
    if app.ok or measured:
        _validate_criteria(m_a, b, life)
    # Keep a rounded margin on the same side of each decision boundary.
    shown = f"{m:.3f}" if math.isfinite(m) else "Not evaluated"
    if measured and any(
        within_limit(limit, m) != within_limit(limit, round(m, 3))
        for limit in (b.derate_floor, m_a, m_a + b.monitor_band)
    ):
        shown = str(m)

    derating = derate(m, m_a) if derate is not None else None
    note = derating.note if derating is not None else policy.no_derate_note

    def _make(verdict: Verdict, criterion: str) -> Decision:
        return Decision(
            verdict=verdict,
            action=policy.actions[verdict],
            asset_class=policy.name,
            margin=m,
            margin_allowable=m_a,
            remaining_life_yr=life,
            governing_criterion=criterion,
            derated=(derating.value if derating is not None and app.ok
                     and verdict != Verdict.ESCALATE else None),
            applicability=app,
            margin_label=lbl,
            derated_rating=derating.rating if derating is not None else None,
        )

    # Outside a method's calibrated range: no numeric verdict (#1094).  A
    # measured margin already below the de-rating floor is a known rejection;
    # it is retained instead of being replaced by ESCALATE (#3279 A15).  A
    # zero or non-finite margin is the placeholder adapters pass on this
    # branch and is not treated as a measured rejection.
    if not app.ok:
        flags = ", ".join(app.flags)
        notes = "; ".join(app.notes)
        if measured and m < b.derate_floor:
            return _make(
                Verdict.REPLACE,
                f"{lbl}={shown} is below the de-rating floor "
                f"{lbl}_floor={_allowable_text(b.derate_floor)}; the rejection is retained. "
                f"Applicability flag(s) [{flags}] mark other checks as not "
                f"evaluated: {notes}.",
            )
        failing = (f" The strength screen fails ({lbl}={shown} < {lbl}a={_allowable_text(m_a)}); "
                   "no rating is established." if measured and not within_limit(m_a, m) else "")
        return _make(
            Verdict.ESCALATE,
            f"Applicability flag(s) raised [{flags}]: {notes}.  Margin "
            f"{lbl}={shown} is reported for reference only; a Level 3 / "
            "engineering review is required before a fitness verdict." + failing,
        )

    if not math.isfinite(m):
        return _make(
            Verdict.ESCALATE,
            f"{lbl} could not be evaluated (non-finite margin) — escalate to a "
            "higher assessment level.",
        )

    if screening_pass is None:
        screening_pass = within_limit(m_a, m) and life > 0.0
    else:
        # A caller's pass flag cannot override a numerically failed margin
        # (#3279 A13); the REPLACE / DERATE branches below then apply.
        # Nor can it override an exhausted (zero) or impossible (-inf) life
        # (#3279 A14); NaN (life not supplied) keeps the explicit pass.
        screening_pass = bool(screening_pass) and within_limit(m_a, m) and not life <= 0.0

    if screening_pass:
        if m < m_a + b.monitor_band:
            return _make(
                Verdict.MONITOR,
                f"Screening ACCEPT; {lbl}={shown} is within {_allowable_text(b.monitor_band)} of "
                f"{lbl}a={_allowable_text(m_a)} — increased inspection frequency recommended.",
            )
        return _make(
            Verdict.ACCEPT,
            f"Screening ACCEPT ({lbl}={shown} >= {lbl}a={_allowable_text(m_a)}).",
        )

    if m < b.derate_floor:
        return _make(
            Verdict.REPLACE,
            f"{lbl}={shown} is below the de-rating floor "
            f"{lbl}_floor={_allowable_text(b.derate_floor)}.  Component must be replaced.",
        )
    if not within_limit(m_a, m):
        return _make(
            Verdict.DERATE,
            f"Screening FAIL; {lbl}={shown} in de-rating band "
            f"[{_allowable_text(b.derate_floor)}, {_allowable_text(m_a)}).  {note}",
        )
    if math.isnan(life) or life == -math.inf:
        return _make(
            Verdict.ESCALATE,
            f"Screening FAIL; {lbl}={shown} >= allowable={_allowable_text(m_a)}, but "
            "remaining life is not evaluated. Repair or de-rating cannot be "
            "selected from missing life evidence; engineering review required.",
        )
    # Margin acceptable but screening failed (e.g. thickness already below
    # t_min): repair if remaining life is short, otherwise operate de-rated.
    if life < b.repair_life_yr:
        life_text = f"{life:.1f}" if round(life, 1) == life else f"{life:.12g}"
        return _make(
            Verdict.REPAIR,
            f"Screening FAIL; {lbl} acceptable but remaining life {life_text} yr "
            "is short.  Repair recommended.",
        )
    return _make(Verdict.DERATE, f"Screening FAIL; {lbl} acceptable.  {note}")


def _validate_criteria(m_a: float, b: DecisionBands, life: float) -> None:
    """Reject an allowable, band set or life that cannot support a comparison.

    The allowable must be finite and positive; bands must be finite with
    ``0 <= derate_floor <= margin_allowable`` and nonnegative monitor band and
    repair life.  Life may be NaN or -inf (both unknown) or +inf (qualified
    unlimited) but not a finite negative value (#3279 A14).
    """
    if not math.isfinite(m_a) or m_a <= 0.0:
        raise ValueError(f"margin_allowable must be finite and positive; got {m_a!r}")
    for name in ("monitor_band", "derate_floor", "repair_life_yr"):
        value = getattr(b, name)
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value < 0.0:
            raise ValueError(f"DecisionBands.{name} must be finite and nonnegative; got {value!r}")
    if b.derate_floor > m_a:
        raise ValueError(
            f"DecisionBands.derate_floor={b.derate_floor} exceeds margin_allowable={m_a}"
        )
    if math.isfinite(life) and life < 0.0:
        raise ValueError(f"remaining_life_yr must be nonnegative, unknown (NaN) or +inf; got {life!r}")


# ---------------------------------------------------------------------------
# Mooring traffic-light adapter (mooring_resilience.screening)
# ---------------------------------------------------------------------------
_TRAFFIC_LIGHT = {
    "GREEN": Verdict.ACCEPT,
    "AMBER": Verdict.MONITOR,
    "RED": Verdict.REPAIR,
    "ESCALATE": Verdict.ESCALATE,
}


def from_traffic_light(light: str) -> Verdict:
    """Map a mooring GREEN / AMBER / RED / ESCALATE light onto the shared set."""
    try:
        return _TRAFFIC_LIGHT[str(light).upper()]
    except KeyError:
        raise ValueError(
            f"Unknown traffic light {light!r}; expected one of {sorted(_TRAFFIC_LIGHT)}"
        ) from None


# ---------------------------------------------------------------------------
# Legacy pressure-class entry point (inch / psi contract preserved)
# ---------------------------------------------------------------------------
class FFSDecision:
    """Static decision engine for FFS assessment verdicts (pressure class)."""

    @staticmethod
    def decide(
        level1_verdict: str,
        level2_verdict: str,
        rsf: float,
        rsf_a: float,
        t_mm_in: float,
        t_min_in: float,
        corrosion_rate_in_per_yr: Optional[float],
        design_pressure_psi: float | None = None,
        applicability: Optional[Applicability] = None,
    ) -> dict:
        """Determine the final FFS action verdict (legacy inch / psi signature).

        Thin wrapper over :func:`decide` for ``asset_class="pressure"``; the
        inputs are unit-tagged internally.  Returns the legacy dict (``verdict``
        is the pressure wording, so ``RE_RATE`` not ``DERATE``) plus ``action``
        and ``asset_class``.

        Args:
            level1_verdict: ``ACCEPT`` or ``FAIL_LEVEL_1``. Either level can also
                report ``REJECT`` (legacy failure) or ``NOT_EVALUATED`` (no rating).
            level2_verdict: ``'ACCEPT'`` or ``'FAIL_LEVEL_2'``.
            rsf: Computed remaining strength factor from Level 2 engine.
            rsf_a: Allowable remaining strength factor threshold.
            t_mm_in: Minimum measured wall thickness (inches).
            t_min_in: Positive code-required minimum wall thickness (inches).
            corrosion_rate_in_per_yr: Future corrosion rate (inches/year).
                None means unknown. Use an explicit 0.0 assumption for no
                further degradation. Above t_min an unknown life cannot
                support an ACCEPT or MONITOR pressure disposition.
                Wall at/below t_min retains zero life.
                Non-finite walls or a supplied rate that is non-finite or
                negative raise an applicability flag and ESCALATE with
                unevaluated life; finite walls are compared independently.
                Invalid supplied rates escalate even at or below t_min.
            design_pressure_psi: Design pressure / MAWP.  When supplied, the
                RSF-based re-rated pressure MAWP_r = MAWP * min(1, RSF/RSFa)
                (API 579-1 §2.4.2.2) is computed and reported on every
                verdict; the RE_RATE criterion quotes it explicitly.
            applicability: validity record from the strength method(s).
                When any flag is raised the verdict is ``ESCALATE`` and the
                numeric tree is bypassed (#1094).  ``None`` means "no flags"
                so existing callers are unaffected.

        Returns:
            dict with keys:
                verdict (str): One of ACCEPT, MONITOR, RE_RATE, REPAIR,
                    REPLACE, ESCALATE (pressure wording).
                action (str): Same as ``verdict`` for the pressure class.
                asset_class (str): ``"pressure"``.
                remaining_life_yr (float): Estimated remaining service life.
                    ``float('inf')`` for valid walls with an explicit zero
                    rate above t_min; NaN for invalid inputs or an unknown
                    rate above t_min.
                governing_criterion (str): Human-readable description of the
                    governing assessment criterion.
                rsf / margin (float): Echoed input RSF.
                rsf_a / margin_allowable (float): Echoed input RSFa.
                rerated_mawp_psi (float | None): MAWP_r when
                    design_pressure_psi was supplied, else None; also None
                    whenever the decision is ESCALATE or the wall is breached.
                applicability (dict): ``{ok, flags, notes}`` echo of the
                    validity record (all-clear when none was supplied).
        """
        for level, verdict in ((1, level1_verdict), (2, level2_verdict)):
            if verdict not in ("ACCEPT", f"FAIL_LEVEL_{level}", "REJECT", "NOT_EVALUATED"):
                raise ValueError(f"Invalid level{level}_verdict: {verdict!r}")
        rsf = _dimensionless(rsf, "rsf")
        rsf_a = _dimensionless(rsf_a, "rsf_a")
        t_mm_in = validate.real("t_mm_in", t_mm_in)
        t_min_in = validate.real("t_min_in", t_min_in)
        if math.isfinite(t_mm_in) and t_mm_in < 0:
            raise ValueError("t_mm_in must be nonnegative")
        if math.isfinite(t_min_in) and t_min_in <= 0:
            raise ValueError("t_min_in must be positive")
        if corrosion_rate_in_per_yr is not None:
            corrosion_rate_in_per_yr = validate.real(
                "corrosion_rate_in_per_yr", corrosion_rate_in_per_yr,
            )
        if design_pressure_psi is not None:
            design_pressure_psi = validate.positive("design_pressure_psi", design_pressure_psi)
        finite_walls = math.isfinite(t_mm_in) and math.isfinite(t_min_in)
        wall_at_or_below_minimum = finite_walls and t_mm_in <= t_min_in
        invalid_inputs = []
        if not finite_walls:
            invalid_inputs.append(Applicability(
                ok=False, flags=["ffs.wall_not_evaluated"],
                notes=["Measured and required wall thickness must both be finite; "
                       "remaining life and pressure rating are not evaluated"],
            ))
        if corrosion_rate_in_per_yr is not None and (
            not math.isfinite(corrosion_rate_in_per_yr) or corrosion_rate_in_per_yr < 0
        ):
            invalid_inputs.append(Applicability(
                ok=False, flags=["ffs.corrosion_rate_not_evaluated"],
                notes=["Supplied corrosion rate must be finite and non-negative "
                       "(>= 0.000 in/year); remaining life and pressure rating "
                       "are not evaluated"],
            ))
        strength_pass = level1_verdict == "ACCEPT" and level2_verdict == "ACCEPT"
        if invalid_inputs:
            life = float("nan")
        elif corrosion_rate_in_per_yr is None:
            life = 0.0 if t_mm_in <= t_min_in else float("nan")
            if strength_pass and math.isnan(life):
                invalid_inputs.append(Applicability(
                    ok=False, flags=["ffs.corrosion_rate_not_evaluated"],
                    notes=["Corrosion rate is unknown; remaining life is not evaluated"],
                ))
        else:
            life = remaining_life(
                Q_(t_mm_in, "inch"), Q_(t_min_in, "inch"),
                Q_(corrosion_rate_in_per_yr, "inch/year"),
            )
            if corrosion_rate_in_per_yr > 0.0 and not math.isfinite(life):
                life = float("nan")
                invalid_inputs.append(Applicability(
                    ok=False, flags=["ffs.remaining_life_not_evaluated"],
                    notes=["Remaining life at a positive corrosion rate must be finite"],
                ))
        # Screen availability affects the rating, not the wall projection.
        if "NOT_EVALUATED" in (level1_verdict, level2_verdict):
            invalid_inputs.append(Applicability(
                ok=False, flags=["ffs.screen_not_evaluated"],
                notes=["A screening level was not evaluated"],
            ))
        if invalid_inputs:
            applicability = merge(applicability, *invalid_inputs)
        # A zero reading is through-wall (GridParser). An area-average RSF
        # cannot establish containment, even at a reduced pressure.
        breached = t_mm_in == 0.0
        derate = (
            reduced_mawp(Q_(design_pressure_psi, "psi"))
            if design_pressure_psi is not None and not breached else None
        )
        d = decide(
            rsf, rsf_a, life, "pressure", derate=derate,
            screening_pass=strength_pass and not wall_at_or_below_minimum,
            applicability=applicability,
        )
        out = d.to_dict()
        out["verdict"] = d.action
        if breached and d.verdict == Verdict.DERATE:
            out["verdict"] = out["action"] = "REPAIR"
            out["governing_criterion"] = "Through-wall defect. Repair required before pressure service."
        out["corrosion_rate_in_per_yr"] = corrosion_rate_in_per_yr
        out["level1_verdict"] = level1_verdict
        out["level2_verdict"] = level2_verdict
        if finite_walls:
            comparator = ">=" if t_mm_in >= t_min_in else "<"
            wall_comparison = (
                f"Measured wall t_mm={t_mm_in:.3f} in {comparator} "
                f"t_min={t_min_in:.3f} in"
            )
            if wall_at_or_below_minimum:
                wall_comparison += " (at or below the required minimum)"
        else:
            measured = f"{t_mm_in:.3f} in" if math.isfinite(t_mm_in) else "Not evaluated"
            required = f"{t_min_in:.3f} in" if math.isfinite(t_min_in) else "Not evaluated"
            wall_comparison = (
                "Measured wall comparison: Not evaluated (both operands must be finite); "
                f"t_mm={measured}; t_min={required}"
            )
        out["governing_criterion"] += (
            f" {wall_comparison}; Level 1={level1_verdict}, "
            f"Level 2={level2_verdict}."
        )
        return out

    # ------------------------------------------------------------------
    # Private helpers (kept for compatibility)
    # ------------------------------------------------------------------

    @staticmethod
    def _rerated_mawp(
        design_pressure_psi: float | None, rsf: float, rsf_a: float
    ) -> float | None:
        """RSF-based re-rated pressure, API 579-1 §2.4.2.2 (psi)."""
        if design_pressure_psi is None:
            return None
        d = reduced_mawp(Q_(design_pressure_psi, "psi"))(rsf, rsf_a)
        return None if d is None else float(d.value.to("psi").magnitude)

    @staticmethod
    def _remaining_life(
        t_mm: float, t_min: float, rate: float
    ) -> float:
        """Linear remaining-life projection in years (inch, inch/yr inputs)."""
        return remaining_life(Q_(t_mm, "inch"), Q_(t_min, "inch"), Q_(rate, "inch/year"))
