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
- 2008 IS Code (IMO Res. MSC.267(85)), Part B, 3.3 "Free surface effects":
  paragraph assumed, not opened or checked here.

Densities are in t/m³; the hand check of the issue uses relative densities,
which have the same numbers.
"""

from __future__ import annotations

from fractions import Fraction
import math
from typing import Any, Mapping, Optional, Sequence

from digitalmodel.naval_architecture._checks import finite, positive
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
    "use the heel-dependent moment with the actual filling.",
    "2008 IS Code (IMO Res. MSC.267(85)) Part B, 3.3 free surface effects: "
    "paragraph assumed, not opened or checked.",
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

    The other ``compartments - 1`` parts keep breadth ``B / n``; the bisected
    one becomes two parts of ``B / (2 n)``. The loss is the undivided loss
    times ``(n - 3/4) / n**3`` (1/4 for n = 1, 5/32 for n = 2).
    """
    n = compartments
    rho_kg = density_t_m3 * _T_TO_KG
    moment = (n - 1) * rectangular_free_surface_moment_kg_m(
        length, breadth / n, rho_kg, fill_state=fill_state)
    moment += 2 * rectangular_free_surface_moment_kg_m(
        length, breadth / (2 * n), rho_kg, fill_state=fill_state)
    return gm_loss_m(moment, displacement_kg)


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
    return {"name": name, "length_m": length, "breadth_m": breadth,
            "liquid_density_t_m3": density, "fill_state": state, "compartments": n}


def slack_tank_free_surface_screen(
    *,
    tanks: Sequence[Mapping[str, Any]],
    displacement_t: Optional[float] = None,
    displaced_volume_m3: Optional[float] = None,
    water_density_t_m3: Optional[float] = None,
    solid_gm_m: Optional[float] = None,
    km_m: Optional[float] = None,
    kg_m: Optional[float] = None,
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

    Returns:
        A dict with ``solid_gm_m``, ``total_gm_loss_m``, ``effective_gm_m``,
        ``gm_effective_positive``, per-tank results (loss and the pressed-full,
        emptied and one-more-bulkhead options with the GM each regains),
        ``ranking`` (tank names, largest loss first), ``warnings``,
        ``limits`` and ``units``.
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
        results.append({**t, "gm_loss_m": loss, "options": options})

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
        "units": {"length": "m", "density": "t/m3", "displacement": "t", "gm": "m"},
    }
