"""Slack-tank free-surface screen for a ship or barge (digitalmodel #9269).

One call answers: how much GM is lost to these slack tanks, and what does
pressing a tank up, emptying it or adding one lengthwise bulkhead give back?

The free-surface moment and the GM loss come from
``tank_gauging.free_surface`` (USNA EN400, Summer 2020, §4.8.3-4.8.3.1);
no second formula is written here. A tank split into ``n`` equal
compartments by lengthwise bulkheads is ``n`` tanks of breadth ``B / n``,
so its moment is the undivided moment divided by ``n**2`` (EN400 §4.8.3.1,
same relation applied per compartment).

Basis and limits (stated in every answer):

- small heel angles, wall-sided rectangular tanks, static liquid;
- the whole free surface is exposed: a tank whose liquid touches the top or
  uncovers the bottom when heeled needs the heel-dependent moment
  (``tank_capacity.free_surface_moment_at_heel``), not this formula;
- 2008 IS Code (IMO Res. MSC.267(85)), Part B, 3.1 "Effect of free surfaces
  of liquids in tanks" (resolution annex pp. 38-39), opened in the IMO copy:
  3.1.1 corrects GM and the GZ curve; 3.1.2 takes a tank filled to 98 % or
  more as nominally full; 3.1.8 bases the GM correction on the inertia at
  0 deg heel, as here. Part A, 2.1.2 applies 3.1 to every loading condition.
  Tank selection (3.1.3 to 3.1.6) and the small-tank exemption (3.1.12) are
  not applied; the fill state of each tank is the caller's.

Densities are in t/m³; the hand check of the issue uses relative densities,
which have the same numbers.
"""

from __future__ import annotations

from fractions import Fraction
import math
from numbers import Integral
from typing import Any, Mapping, Optional, Sequence

from digitalmodel.common import validate
from digitalmodel.naval_architecture._checks import finite, positive
from digitalmodel.naval_architecture.compartment_flooding import box_body
from digitalmodel.naval_architecture.tank_capacity import free_surface_moment_at_heel
from digitalmodel.naval_architecture.tank_gauging.free_surface import (
    gm_loss_m,
    rectangular_free_surface_moment_kg_m,
)

MAX_TANKS = 20
_FILL_STATES = ("slack", "empty", "pressed_full")
_T_TO_KG = 1000.0

LIMITS = (
    "Small heel angles only; wall-sided rectangular tanks; static liquid "
    "(no sloshing).",
    "The whole free surface must be exposed. If the liquid touches the tank "
    "top or uncovers the bottom when heeled, the simple formula is not right: "
    "give heel_deg with each tank's height_m and fill_height_m for the "
    "heel-dependent moment with the actual filling.",
    "2008 IS Code (IMO Res. MSC.267(85)) Part B, 3.1 \"Effect of free "
    "surfaces of liquids in tanks\" (resolution annex pp. 38-39; Part A, "
    "2.1.2 applies it to every loading condition): 3.1.1 corrects GM and the "
    "GZ curve; 3.1.2 takes a tank filled to 98 % or more as nominally full "
    "(cargo tanks are still corrected at 98 %); 3.1.8 bases the GM correction "
    "on the transverse inertia at 0 deg heel, as this tool does. The tool does "
    "not choose the tanks to include (3.1.3 to 3.1.6) or apply the small-tank "
    "exemption of 3.1.12; the fill state is the caller's.",
    "The loss of GM is not a stability verdict; check the GZ curve against "
    "the applicable criteria.",
)


def _exactly_one(label: str, **options: Any) -> str:
    given = [name for name, value in options.items() if value is not None]
    if len(given) != 1:
        raise ValueError(f"give exactly one of {label}; got {given or 'none'}")
    return given[0]


def _displacement_t(displacement_t, displaced_volume_m3, water_density_t_m3) -> float:
    route = _exactly_one(
        "displacement_t or displaced_volume_m3 (with water_density_t_m3)",
        displacement_t=displacement_t, displaced_volume_m3=displaced_volume_m3)
    if route == "displacement_t":
        if water_density_t_m3 is not None:
            raise ValueError("water_density_t_m3 is used only with displaced_volume_m3")
        positive(displacement_t=displacement_t)
        return float(displacement_t)
    if water_density_t_m3 is None:
        raise ValueError("displaced_volume_m3 needs water_density_t_m3 (no default)")
    positive(displaced_volume_m3=displaced_volume_m3,
             water_density_t_m3=water_density_t_m3)
    return float(displaced_volume_m3) * float(water_density_t_m3)


def _solid_gm(solid_gm_m, km_m, kg_m) -> float:
    if solid_gm_m is not None:
        if km_m is not None or kg_m is not None:
            raise ValueError("give solid_gm_m or km_m with kg_m, not both")
        finite(solid_gm_m=solid_gm_m)
        return float(Fraction(str(solid_gm_m)))
    if km_m is None or kg_m is None:
        raise ValueError("give solid_gm_m, or both km_m and kg_m (no default)")
    finite(km_m=km_m, kg_m=kg_m)
    # Subtract the supplied decimal heights before rounding the difference.
    return float(Fraction(str(km_m)) - Fraction(str(kg_m)))


def _loss(length, breadth, density_t_m3, fill_state, compartments, displacement_kg) -> float:
    """GM loss in m of one tank split into ``compartments`` equal lengthwise parts."""
    moment = compartments * rectangular_free_surface_moment_kg_m(
        length, breadth / compartments, density_t_m3 * _T_TO_KG,
        fill_state=fill_state)
    return gm_loss_m(moment, displacement_kg)


def _loss_one_more_bulkhead(length, breadth, density_t_m3, fill_state, compartments,
                            displacement_kg) -> float:
    """GM loss in m after one more lengthwise bulkhead bisects ONE compartment.

    Length and breadth (m), density (t/m³) and displacement (kg) must be
    finite and positive. The compartment count is a positive integer.
    Fill state is slack, empty or pressed_full.

    The other ``compartments - 1`` parts keep breadth ``B / n``; the bisected
    one becomes two parts of ``B / (2 n)``. The loss is the undivided loss
    times ``(n - 3/4) / n**3`` (1/4 for n = 1, 5/32 for n = 2).
    """
    length = validate.positive("length", length)
    breadth = validate.positive("breadth", breadth)
    density_kg_m3 = validate.positive("density_t_m3", density_t_m3) * _T_TO_KG
    displacement_kg = validate.positive("displacement_kg", displacement_kg)
    validate.positive("compartments", compartments)
    if not isinstance(compartments, Integral):
        raise ValueError("compartments must be a positive integer")
    if not isinstance(fill_state, str) or fill_state not in _FILL_STATES:
        raise ValueError(f"fill_state must be one of {_FILL_STATES}")
    n = int(compartments)
    moment = (n - 1) * rectangular_free_surface_moment_kg_m(
        length, breadth / n, density_kg_m3, fill_state=fill_state)
    moment += 2 * rectangular_free_surface_moment_kg_m(
        length, breadth / (2 * n), density_kg_m3, fill_state=fill_state)
    return gm_loss_m(moment, displacement_kg)


def _check_heel(heel_deg) -> float:
    if isinstance(heel_deg, bool):
        raise ValueError("heel_deg must be a number")
    finite(heel_deg=heel_deg)
    if not 0.0 < float(heel_deg) < 90.0:
        raise ValueError("heel_deg must lie strictly between 0 and 90 degrees")
    return float(heel_deg)


def _surface_centre_height(breadth: float, height: float, fill: float,
                           tan_heel: float) -> float:
    """Mid-breadth height ``c`` of the heeled surface ``z = c + y tan(heel)``.

    The liquid section below the surface, clipped to the box ``[0, height]``,
    keeps the upright area ``breadth x fill``. With ``R(x) = max(x, 0)**2 / 2``
    the clipped area is ``(R(c + a t) - R(c - a t) - R(c + a t - H)
    + R(c - a t - H)) / t`` for ``a = breadth / 2``, ``t = tan(heel)``; it rises
    with ``c``, so ``c`` is found by bisection.
    """
    a, t = 0.5 * breadth, tan_heel
    target = breadth * fill

    def ramp(x: float) -> float:
        return 0.5 * max(x, 0.0) ** 2

    def area(c: float) -> float:
        return (ramp(c + a * t) - ramp(c - a * t)
                - ramp(c + a * t - height) + ramp(c - a * t - height)) / t

    lo, hi = -a * t, height + a * t
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if area(mid) < target:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def _at_heel(t: Mapping[str, Any], heel_deg: float, displacement_t: float) -> dict:
    """Heel-dependent moment of one slack tank from the integrated liquid shift.

    Each of the ``n`` equal compartments is a closed box of breadth ``B / n``
    holding liquid to ``fill_height_m``; ``tank_capacity.free_surface_moment_at_heel``
    finds the shifted centroid of that fixed volume, including a surface cut by
    the tank top or bottom. The top is touched when ``fill + (B / 2n) tan(heel)``
    exceeds the height; the bottom is uncovered when ``fill - (B / 2n) tan(heel)``
    is below zero.
    """
    name = t["name"]
    for key in ("height_m", "fill_height_m"):
        if t.get(key) is None:
            raise ValueError(f"{name}: {key} is required with heel_deg (no default)")
    height, fill = float(t["height_m"]), float(t["fill_height_m"])
    positive(height_m=height, fill_height_m=fill)
    if not fill < height:
        raise ValueError(f"{name}: fill_height_m must be below height_m for a slack tank")
    n = t["compartments"]
    length, part = t["length_m"], t["breadth_m"] / n
    tan_heel = math.tan(math.radians(heel_deg))
    rise = 0.5 * part * tan_heel
    centre = _surface_centre_height(part, height, fill, tan_heel)
    one = free_surface_moment_at_heel(
        box_body((0.0, length), (-0.5 * part, 0.5 * part), (0.0, height)),
        length * part * fill, heel_deg, density_t_m3=t["liquid_density_t_m3"])
    moment = n * one.moment_t_m
    return {"height_m": height, "fill_height_m": fill,
            "heeling_moment_t_m": moment, "gz_reduction_m": moment / displacement_t,
            "touches_top": centre + rise > height, "uncovers_bottom": centre - rise < 0.0}


def _tank(index: int, raw: Mapping[str, Any]) -> dict:
    name = str(raw.get("name") or f"tank {index + 1}")
    for key in ("length_m", "breadth_m", "liquid_density_t_m3", "fill_state"):
        if raw.get(key) is None:
            raise ValueError(f"{name}: {key} is required (no default)")
    length, breadth = float(raw["length_m"]), float(raw["breadth_m"])
    density = float(raw["liquid_density_t_m3"])
    positive(length_m=length, breadth_m=breadth, liquid_density_t_m3=density)
    state = raw["fill_state"]
    if state not in _FILL_STATES:
        raise ValueError(f"{name}: fill_state must be one of {_FILL_STATES}")
    n = raw.get("compartments", 1)
    if isinstance(n, bool) or not isinstance(n, int) or n < 1:
        raise ValueError(f"{name}: compartments must be a whole number >= 1")
    out = {"name": name, "length_m": length, "breadth_m": breadth,
           "liquid_density_t_m3": density, "fill_state": state, "compartments": n}
    for key in ("height_m", "fill_height_m"):
        if raw.get(key) is not None:
            out[key] = raw[key]
    return out


def slack_tank_free_surface_screen(
    *,
    tanks: Sequence[Mapping[str, Any]],
    displacement_t: Optional[float] = None,
    displaced_volume_m3: Optional[float] = None,
    water_density_t_m3: Optional[float] = None,
    solid_gm_m: Optional[float] = None,
    km_m: Optional[float] = None,
    kg_m: Optional[float] = None,
    heel_deg: Optional[float] = None,
) -> dict:
    """GM lost to slack tanks, effective GM and what each remedy gives back.

    Args:
        tanks: 1 to 20 mappings with ``length_m`` (along the ship),
            ``breadth_m`` (across), ``liquid_density_t_m3``, ``fill_state``
            (``slack``, ``empty`` or ``pressed_full``) and optionally
            ``name`` and ``compartments`` (equal lengthwise parts, default 1).
        displacement_t: displacement mass, or give ``displaced_volume_m3``
            with ``water_density_t_m3``.
        solid_gm_m: solid GM, or give ``km_m`` and ``kg_m``.
        heel_deg: optional heel in (0, 90) degrees for the large-angle mode.
            Each slack tank then needs ``height_m`` and ``fill_height_m``;
            its ``at_heel`` result gives the heeling moment and GZ reduction
            from the integrated liquid shift, and flags a surface that
            touches the top or uncovers the bottom.

    Returns:
        A dict with ``solid_gm_m``, ``total_gm_loss_m``, ``effective_gm_m``,
        ``gm_effective_positive``, per-tank results (loss and the pressed-full,
        emptied and one-more-bulkhead options with the GM each regains),
        ``ranking`` (tank names, largest loss first), ``warnings``,
        ``limits`` and ``units``; with ``heel_deg`` also ``heel_deg``,
        ``total_gz_reduction_m`` and per-tank ``at_heel`` (None for a tank
        that is empty or pressed full).
    """
    try:
        count = len(tanks)
    except TypeError as exc:
        raise ValueError("tanks must be a list of 1 to 20 tanks") from exc
    if isinstance(tanks, (str, bytes, Mapping)) or not 1 <= count <= MAX_TANKS:
        raise ValueError(f"tanks must be a list of 1 to {MAX_TANKS} tanks")
    delta_t = _displacement_t(displacement_t, displaced_volume_m3, water_density_t_m3)
    gm_solid = _solid_gm(solid_gm_m, km_m, kg_m)
    delta_kg = delta_t * _T_TO_KG
    heel = None if heel_deg is None else _check_heel(heel_deg)

    results = []
    for index, raw in enumerate(tanks):
        t = _tank(index, raw)
        geometry = (t["length_m"], t["breadth_m"], t["liquid_density_t_m3"])
        loss = _loss(*geometry, t["fill_state"], t["compartments"], delta_kg)
        split = _loss_one_more_bulkhead(
            *geometry, t["fill_state"], t["compartments"], delta_kg)
        options = {
            "pressed_full": {"gm_loss_m": 0.0, "gm_regained_m": loss},
            "emptied": {"gm_loss_m": 0.0, "gm_regained_m": loss},
            "one_more_lengthwise_bulkhead": {
                "compartments": t["compartments"] + 1,
                "arrangement": "the new bulkhead bisects one existing compartment",
                "gm_loss_m": split, "gm_regained_m": loss - split},
        }
        row = {**t, "gm_loss_m": loss, "options": options}
        if heel is not None:
            row["at_heel"] = (_at_heel(t, heel, delta_t)
                              if t["fill_state"] == "slack" else None)
        results.append(row)

    total = math.fsum(r["gm_loss_m"] for r in results)
    # Resolve a last-place tie using the decimal losses, without imposing
    # a minimum GM. Three losses of 0.3 m cancel 0.9 m exactly.
    if len(results) > 1 and abs(gm_solid - total) <= math.ulp(total):
        total = float(sum(Fraction(str(r["gm_loss_m"])) for r in results))
    effective = gm_solid - total
    ranked = sorted(results, key=lambda r: r["gm_loss_m"], reverse=True)
    warnings = []
    if effective <= 0.0:
        warnings.append(
            f"Effective GM is zero or negative ({effective:.3f} m): the ship is "
            "not stable upright with these slack tanks; it will loll or capsize.")
    if gm_solid <= 0.0:
        warnings.append("Solid GM is zero or negative before any free-surface loss.")
    extra = {}
    if heel is not None:
        for r in results:
            at = r["at_heel"]
            if at and (at["touches_top"] or at["uncovers_bottom"]):
                where = "touches the tank top" if at["touches_top"] else "uncovers the bottom"
                warnings.append(
                    f"{r['name']}: at {heel:g} deg heel the liquid {where}; the "
                    "small-angle loss of GM is not right there, use the heel-dependent "
                    "moment in at_heel.")
        extra = {"heel_deg": heel, "total_gz_reduction_m": math.fsum(
            r["at_heel"]["gz_reduction_m"] for r in results if r["at_heel"])}
    return {
        "displacement_t": delta_t,
        "solid_gm_m": gm_solid,
        "total_gm_loss_m": total,
        "effective_gm_m": effective,
        "gm_effective_positive": effective > 0.0,
        "tanks": results,
        "ranking": [r["name"] for r in ranked],
        "warnings": warnings,
        "limits": list(LIMITS),
        "method": "GM loss = sum(rho_liquid * l * b**3 / 12 / n**2) / displacement "
                  "(USNA EN400, Summer 2020, §4.8.3-4.8.3.1)",
        "units": {"length": "m", "density": "t/m3", "displacement": "t", "gm": "m",
                  "heel": "deg", "moment": "t m"},
        **extra,
    }
