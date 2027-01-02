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
  D202, C202, C203 (``dnv_e301_2010_strength``). Mean tension at the offset and
  the supplied dynamic tension carry separate factors. Capacity is the line's
  ``capacity_kn`` as a characteristic capacity (C202) when given, otherwise
  Sc = 0.95 MBS (C203).
* ``dnv-os-e301-2021``: DNV-OS-E301 (July 2021) (``dnv_e301_strength``).
  Assumed (2021 text not checked): the factors 1.20/1.45/1.90 (ULS) and
  1.00/1.10/1.45 (ALS) as Ch.2 Sec.2 Tables 1/2, time-domain rows only, come
  unchanged from ``dnv_e301_strength``; the official 2021 PDF was not
  readable at rules.dnv.com (December 2026). Also assumed, and new in this
  module: pretension is the line's tension at zero offset with all lines
  intact, and environmental tension is the maximum tension minus that
  pretension, floored at zero for a line that slackens. The characteristic
  capacity is a required per-line input.

API RP 2SK checks against MBS (Table 5), so ``capacity_kn`` and
``consequence_class`` are refused for it. A dynamic analysis needs a positive
``dynamic_tension_kn`` on every line: with no dynamic part the maximum tension
is quasi-static and the looser dynamic row does not apply
(``MooringDesigner`` refuses the same input, issue #5153).

Accepted inputs. Every number is a real, finite scalar (Python or NumPy int or
float, or a 0-d numeric array); booleans, NumPy booleans, masked values, NaN,
infinity, None, complex, time and date values and text are refused through
:mod:`digitalmodel.common.validate`. ``length_m``,
``submerged_weight_kg_per_m``, ``mbs_kn`` and ``water_depth_m`` are positive;
``dynamic_tension_kn`` is None or nonnegative (positive for a dynamic
analysis; None is zero for a quasi-static one); ``capacity_kn`` is None or
positive; ``yaw_deg`` is finite. ``fairlead_m`` and ``anchor_m`` hold three
finite values, ``offset_m`` two. ``line_id`` is nonempty text without leading
or trailing spaces, unique across ``lines`` (a nonempty list or tuple of
``LineInput``). ``condition``, ``analysis`` and ``code`` are exact strings
from their lists; ``broken_line`` is None or a line id; ``consequence_class``
is 1 or 2 for DNV and None for API.

Intact maps to ULS and damaged to ALS for the DNV editions. In the damaged
condition the named line is removed and the remaining lines are solved at the
offset the caller supplies; the new equilibrium offset after the break is not
solved here. Pretension follows from the geometry (anchor position and line
length), not from an input. Units: m, kg/m (submerged), kN.
"""

from __future__ import annotations

from dataclasses import dataclass, replace
from typing import Literal, Optional, Sequence

from digitalmodel.common.validate import finite, finite_values, non_negative, positive, real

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
    dynamic_tension_kn: Optional[float] = None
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


def _text(name: str, value: object, allowed: Sequence[str]) -> str:
    if not isinstance(value, str) or value not in allowed:
        raise ValueError(f"{name} must be one of {', '.join(allowed)}, got {value!r}")
    return str(value)


def _vector(name: str, value: object, size: int) -> tuple[float, ...]:
    numbers = finite_values(name, value)
    if numbers.shape != (size,):
        raise ValueError(f"{name} must hold {size} values, got shape {numbers.shape}")
    return tuple(float(v) for v in numbers)


def _line(item: object, code: str, analysis: str) -> LineInput:
    if not isinstance(item, LineInput):
        raise TypeError(f"lines must hold LineInput items, got {type(item).__name__}")
    line_id = item.line_id
    if not isinstance(line_id, str) or not line_id or line_id.strip() != line_id:
        raise ValueError(f"line_id must be nonempty text without outer spaces, got {line_id!r}")
    tag = f"line {line_id}"
    dynamic = item.dynamic_tension_kn
    if analysis == "dynamic":
        # No dynamic part leaves the quasi-static tension; refuse it (issue #5153).
        if dynamic is None:
            raise ValueError(f"{tag} dynamic_tension_kn is required for a dynamic analysis")
        dynamic = positive(f"{tag} dynamic_tension_kn", dynamic)
    else:
        dynamic = 0.0 if dynamic is None else non_negative(f"{tag} dynamic_tension_kn", dynamic)
    capacity = item.capacity_kn
    if capacity is not None:
        if code == "api-rp-2sk-2005":
            raise ValueError(
                f"{tag} capacity_kn is not used by API RP 2SK (Table 5 is against MBS); "
                "leave it unset"
            )
        capacity = positive(f"{tag} capacity_kn", capacity)
    elif code == "dnv-os-e301-2021":
        raise ValueError("DNV-OS-E301 (2021) needs capacity_kn (characteristic capacity) on every line")
    return replace(
        item,
        fairlead_m=_vector(f"{tag} fairlead_m", item.fairlead_m, 3),
        anchor_m=_vector(f"{tag} anchor_m", item.anchor_m, 3),
        length_m=positive(f"{tag} length_m", item.length_m),
        submerged_weight_kg_per_m=positive(
            f"{tag} submerged_weight_kg_per_m", item.submerged_weight_kg_per_m
        ),
        mbs_kn=positive(f"{tag} mbs_kn", item.mbs_kn),
        dynamic_tension_kn=dynamic,
        capacity_kn=capacity,
    )


def _check(lines, water_depth_m, offset_m, yaw_deg, condition, broken_line, code, analysis,
           consequence_class):
    """Validate every input and return them as plain floats, ints and strings."""
    if not isinstance(lines, (list, tuple)) or not lines:
        raise ValueError("lines must be a nonempty list or tuple: at least one line is required")
    code = _text("code", code, CODES)
    analysis = _text("analysis", analysis, ("quasi-static", "dynamic"))
    condition = _text("condition", condition, ("intact", "damaged"))
    if code == "dnv-os-e301-2021" and analysis != "dynamic":
        raise ValueError(
            "DNV-OS-E301 (2021) rows held here are time-domain (dynamic) only; "
            "use dnv-os-e301-2010 for a quasi-static analysis"
        )
    checked = [_line(item, code, analysis) for item in lines]
    ids = [item.line_id for item in checked]
    if len(set(ids)) != len(ids):
        raise ValueError("line_id values must be unique")
    depth = positive("water_depth_m", water_depth_m)
    surge, sway = _vector("offset_m", offset_m, 2)
    yaw = finite("yaw_deg", yaw_deg)
    if condition == "intact":
        if broken_line is not None:
            raise ValueError("broken_line is given only for the damaged condition")
    else:
        if broken_line is None:
            raise ValueError("the damaged condition needs broken_line")
        if not isinstance(broken_line, str) or broken_line not in ids:
            raise ValueError(f"broken_line {broken_line!r} is not one of the lines")
        if len(ids) < 2:
            raise ValueError("the damaged condition needs at least two lines")
    if code.startswith("dnv"):
        if consequence_class is None:
            raise ValueError("consequence_class 1 or 2 is required for DNV-OS-E301")
        number = real("consequence_class", consequence_class)
        if number not in (1.0, 2.0):
            raise ValueError(f"consequence_class must be 1 or 2, got {consequence_class!r}")
        consequence_class = int(number)
    elif consequence_class is not None:
        raise ValueError("consequence_class applies to DNV-OS-E301 only; leave it unset for API")
    return checked, depth, (surge, sway), yaw, condition, broken_line, code, analysis, consequence_class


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
    (lines, water_depth_m, (surge, sway), yaw_deg, condition, broken_line, code, analysis,
     consequence_class) = _check(lines, water_depth_m, offset_m, yaw_deg, condition,
                                 broken_line, code, analysis, consequence_class)
    designer, models = _designer(water_depth_m, lines)
    results = []
    for item in lines:
        if item.line_id == broken_line:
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
            # C202 characteristic capacity when supplied, else Sc = 0.95 MBS (C203).
            supplied = {"mbs_kn": item.mbs_kn} if item.capacity_kn is None else {
                "characteristic_capacity_kn": item.capacity_kn}
            screen = dnv_e301_2010_strength(
                mean_tension_kn=mean, dynamic_tension_kn=dynamic,
                consequence_class=consequence_class,
                limit_state="ULS" if condition == "intact" else "ALS",
                analysis=analysis, **supplied,
            )
            capacity = item.mbs_kn if item.capacity_kn is None else item.capacity_kn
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
