"""Per-line tension utilisation of a spread mooring at a prescribed offset.

Engine of the Deckhand tool for intact and one-line-damaged line strength
(aceengineer-website#545). Each line is solved as a uniform, inextensible
grounded catenary at the given vessel offset (``MooringDesigner._grounded_line``,
Cable Structures (1981): X = L - s + x) and screened with the existing code
functions in :mod:`.screening`:

* ``api-rp-2sk-2005``: API RP 2SK, third edition (2005), §7.2 Table 5
  (``api_2sk_strength``). Maximum tension = mean tension at the offset plus
  the supplied dynamic tension; capacity is the line MBS.
* ``dnv-os-e301-2010``: DNV-OS-E301 (October 2010), Ch.2 Sec.2 Tables D1/D2,
  D202, C203 (``dnv_e301_2010_strength``). Mean tension at the offset and the
  supplied dynamic tension carry separate factors; capacity Sc = 0.95 MBS.
* ``dnv-os-e301-2021``: DNV-OS-E301 (July 2021), Ch.2 Sec.2 Tables 1/2,
  time-domain rows only (``dnv_e301_strength``). Pretension is the line's
  tension at zero offset with all lines intact; environmental tension is the
  maximum tension minus that pretension, floored at zero for a line that
  slackens; the characteristic capacity is a required per-line input.

Intact maps to ULS and damaged to ALS for the DNV editions. In the damaged
condition the named line is removed and the remaining lines are solved at the
offset the caller supplies; the new equilibrium offset after the break is not
solved here. Pretension follows from the geometry (anchor position and line
length), not from an input. Units: m, kg/m (submerged), kN.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import isfinite
from typing import Literal, Optional, Sequence

from .designer import MooringDesigner
from .models import (
    AnchorProperties,
    ConditionType,
    LineType,
    MooringLine,
    MooringLineProperties,
    MooringSystem,
    MooringType,
)
from .screening import api_2sk_strength, dnv_e301_2010_strength, dnv_e301_strength

CODES = ("api-rp-2sk-2005", "dnv-os-e301-2010", "dnv-os-e301-2021")


@dataclass(frozen=True)
class LineInput:
    """One mooring line; fairlead in vessel axes, anchor in global axes (z up, surface 0)."""

    line_id: str
    fairlead_m: tuple[float, float, float]
    anchor_m: tuple[float, float, float]
    length_m: float
    submerged_weight_kg_per_m: float
    mbs_kn: float
    dynamic_tension_kn: float = 0.0
    capacity_kn: Optional[float] = None


@dataclass(frozen=True)
class LineUtilisation:
    """Tensions, factored demand and utilisation of one line."""

    line_id: str
    pretension_kn: float
    mean_tension_kn: float
    dynamic_tension_kn: float
    max_tension_kn: float
    required_capacity_kn: float
    capacity_kn: float
    utilisation: float
    margin_kn: float
    passes: bool
    basis: str


@dataclass(frozen=True)
class UtilisationResult:
    """All screened lines, the governing line and the overall outcome."""

    lines: tuple[LineUtilisation, ...]
    governing_line: str
    governing_utilisation: float
    passes: bool
    condition: str
    broken_line: Optional[str]
    code: str


def _designer(water_depth_m: float, lines: Sequence[LineInput]) -> tuple[MooringDesigner, dict]:
    models = {}
    for item in lines:
        segment = MooringLineProperties(
            line_type=LineType.COMBINATION,
            length=item.length_m,
            diameter=0.0,  # not used by the catenary solve
            mbl=item.mbs_kn,
            weight_water=item.submerged_weight_kg_per_m,
            ea=1.0,  # inextensible solve: EA is not used
        )
        anchor = AnchorProperties("unspecified", 0.0, tuple(item.anchor_m))
        models[item.line_id] = MooringLine(
            line_id=item.line_id, segments=[segment], anchor=anchor,
            fairlead_location=tuple(item.fairlead_m),
        )
    # The vessel is not used by the line solve.
    system = MooringSystem(MooringType.SPREAD, water_depth_m, list(models.values()), vessel=None)
    return MooringDesigner(system), models


def _check(lines, water_depth_m, condition, broken_line, code, analysis, consequence_class):
    if not lines:
        raise ValueError("at least one line is required")
    ids = [item.line_id for item in lines]
    if any(not isinstance(name, str) or not name.strip() for name in ids):
        raise ValueError("line_id must be nonblank text")
    if len(set(ids)) != len(ids):
        raise ValueError("line_id values must be unique")
    if not (isfinite(water_depth_m) and water_depth_m > 0):
        raise ValueError("water_depth_m must be finite and positive")
    if code not in CODES:
        raise ValueError(f"code must be one of {', '.join(CODES)}, got {code!r}")
    if analysis not in ("quasi-static", "dynamic"):
        raise ValueError("analysis must be 'quasi-static' or 'dynamic'")
    if condition == "intact":
        if broken_line is not None:
            raise ValueError("broken_line is given only for the damaged condition")
    elif condition == "damaged":
        if broken_line is None:
            raise ValueError("the damaged condition needs broken_line")
        if broken_line not in ids:
            raise ValueError(f"broken_line {broken_line!r} is not one of the lines")
        if len(ids) < 2:
            raise ValueError("the damaged condition needs at least two lines")
    else:
        raise ValueError("condition must be 'intact' or 'damaged'")
    if code.startswith("dnv"):
        if isinstance(consequence_class, bool) or consequence_class not in (1, 2):
            raise ValueError("consequence_class 1 or 2 is required for DNV-OS-E301")
    if code == "dnv-os-e301-2021":
        if analysis != "dynamic":
            raise ValueError(
                "DNV-OS-E301 (2021) rows held here are time-domain (dynamic) only; "
                "use dnv-os-e301-2010 for a quasi-static analysis"
            )
        if any(item.capacity_kn is None for item in lines):
            raise ValueError("DNV-OS-E301 (2021) needs capacity_kn (characteristic capacity) on every line")
    for item in lines:
        if not (isfinite(item.dynamic_tension_kn) and item.dynamic_tension_kn >= 0):
            raise ValueError(f"line {item.line_id} dynamic_tension_kn must be finite and nonnegative")


def mooring_line_utilisation(
    *,
    lines: Sequence[LineInput],
    water_depth_m: float,
    offset_m: tuple[float, float] = (0.0, 0.0),
    yaw_deg: float = 0.0,
    condition: Literal["intact", "damaged"],
    broken_line: Optional[str] = None,
    code: str,
    analysis: Literal["quasi-static", "dynamic"],
    consequence_class: Optional[int] = None,
) -> UtilisationResult:
    """Screen every line's maximum tension against its capacity and the code factor.

    Raises ``ValueError`` for inconsistent inputs and for a line whose geometry
    a grounded catenary cannot match (see ``MooringDesigner._grounded_line``).
    """
    _check(lines, water_depth_m, condition, broken_line, code, analysis, consequence_class)
    designer, models = _designer(water_depth_m, lines)
    surge, sway = offset_m
    results = []
    for item in lines:
        if condition == "damaged" and item.line_id == broken_line:
            continue
        model = models[item.line_id]
        pretension = designer.analyze_line_tension(model, (0.0, 0.0, 0.0))
        mean = designer.analyze_line_tension(model, (surge, sway, yaw_deg))
        dynamic = float(item.dynamic_tension_kn)
        maximum = mean + dynamic
        if code == "api-rp-2sk-2005":
            kind = ConditionType.INTACT if condition == "intact" else ConditionType.DAMAGED
            screen = api_2sk_strength(
                max_tension_kn=maximum, mbs_kn=item.mbs_kn, condition=kind, analysis=analysis,
            )
            capacity = item.mbs_kn
        elif code == "dnv-os-e301-2010":
            screen = dnv_e301_2010_strength(
                mean_tension_kn=mean, dynamic_tension_kn=dynamic,
                consequence_class=consequence_class,
                limit_state="ULS" if condition == "intact" else "ALS",
                analysis=analysis, mbs_kn=item.mbs_kn,
            )
            capacity = item.mbs_kn
        else:
            screen = dnv_e301_strength(
                pretension_kn=pretension,
                environmental_tension_kn=max(0.0, maximum - pretension),
                capacity_kn=item.capacity_kn, consequence_class=consequence_class,
                limit_state="ULS" if condition == "intact" else "ALS",
            )
            capacity = item.capacity_kn
        results.append(LineUtilisation(
            line_id=item.line_id,
            pretension_kn=pretension,
            mean_tension_kn=mean,
            dynamic_tension_kn=dynamic,
            max_tension_kn=maximum,
            required_capacity_kn=screen.required_capacity_kn,
            capacity_kn=float(capacity),
            utilisation=screen.utilization,
            margin_kn=float(capacity) - screen.required_capacity_kn,
            passes=screen.passes,
            basis=screen.basis,
        ))
    governing = max(results, key=lambda r: r.utilisation)
    return UtilisationResult(
        lines=tuple(results),
        governing_line=governing.line_id,
        governing_utilisation=governing.utilisation,
        passes=all(r.passes for r in results),
        condition=condition,
        broken_line=broken_line,
        code=code,
    )
