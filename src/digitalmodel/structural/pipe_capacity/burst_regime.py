"""Burst pressure and required wall in the regime of the wall itself (#5376, #5381).

The thin- or thick-wall burst formula is chosen by the D/t of the wall being
assessed or solved for, never by the configured design wall. The required wall
put back into the burst pressure returns at least the design pressure, and
returns it exactly unless the answer sits on the capacity jump at the
transition ratio.

Used by ``asset_integrity/custom/PipeCapacity.py`` and by both
``structural/pipe_capacity`` copies, so that one calculation serves all three.
"""

from __future__ import annotations

import math
from typing import Callable

from digitalmodel.common import validate


def required_wall_in_its_regime(
    od: float,
    transition: float,
    thin_wall: float,
    thick_wall: float,
    is_thin: Callable[[float], bool],
) -> float:
    """Smallest wall whose own regime's formula meets the design pressure.

    ``thin_wall`` and ``thick_wall`` solve the thin- and thick-wall burst
    formulas for the design pressure. ``is_thin(t)`` is the regime test that
    the burst pressure applies to a wall ``t``. Capacity rises with the wall
    in each regime, and the thin regime holds the thinner walls, so a
    thin-wall answer inside the thin regime is the minimum. Otherwise the
    answer lies in the thick regime: the thick-wall solution, or the first
    wall of the thick regime (D/t at the transition ratio) when that solution
    falls inside the thin regime. The capacity there is above the design
    pressure. With no net internal pressure, burst needs no wall: 0.
    """
    if thin_wall <= 0 and thick_wall <= 0:
        return 0.0
    # Only the selected solution is checked: a thin-wall candidate at or
    # above OD/2 is simply outside the thin regime when the thick-wall
    # solution is valid.
    if _valid_wall(thin_wall, od) and is_thin(thin_wall):
        return thin_wall
    if not _valid_wall(thick_wall, od):
        raise ValueError(
            f"thick-wall required wall must be finite, positive and below OD/2 "
            f"({od / 2}), got {thick_wall!r}"
        )
    wall = max(thick_wall, od / transition)
    while is_thin(wall):  # floating-point steps over the boundary
        wall = math.nextafter(wall, math.inf)
    if not _valid_wall(wall, od):
        raise ValueError(
            f"required wall at the regime transition must be below OD/2 ({od / 2}), got {wall!r}"
        )
    return wall


def _valid_wall(wall: float, od: float) -> bool:
    return math.isfinite(wall) and 0 < wall < od / 2


def _check_wall(od: float, thickness: float) -> None:
    """Refuse a wall the burst formulas cannot assess (#3323 F1).

    A negative wall returned a negative burst pressure and a wall of OD/2
    divided by zero; neither is a pipe.
    """
    if not (math.isfinite(od) and od > 0 and _valid_wall(thickness, od)):
        raise ValueError(
            f"burst pressure needs a finite OD > 0 and 0 < wall < OD/2, got OD {od!r}, wall {thickness!r}"
        )


def rp1111_burst_pressure(
    od: float, strength: float, transition: float, thickness: float
) -> float:
    """f_d x P_b of wall ``thickness``; ``strength`` = f_d (SMYS + SMUS).

    P_b is the minimum burst pressure of API RP 1111 (2009) Sec. 4.3.1,
    Eqs. (4) and (5), which carry no design factor; folding f_d into
    ``strength`` makes the result the factored product f_d x P_b (#3323).

    Thick-wall form 0.45 f_d (SMYS + SMUS) ln(D / (D - 2t)) for D/t <= the
    transition ratio, thin-wall form 0.90 f_d (SMYS + SMUS) t / (D - t) above.
    """
    _check_wall(od, thickness)
    validate.non_negative("transition", transition)
    if od / thickness <= transition:
        return 0.45 * strength * math.log(od / (od - 2 * thickness))
    return 0.90 * strength * (thickness / (od - thickness))


def rp1111_required_wall(
    od: float, strength: float, transition: float, net_pressure: float
) -> float:
    """Smallest wall whose API RP 1111 burst pressure meets ``net_pressure``.

    Require finite real inputs, positive OD and strength, a nonnegative
    transition and signed net pressure. Nonpositive pressure needs no wall.
    """
    validate.positive("OD", od)
    validate.non_negative("transition", transition)
    validate.positive("strength", strength)
    if validate.finite("net_pressure", net_pressure) <= 0:
        return 0.0
    thick_wall = 0.5 * (od - od / math.exp(net_pressure / 0.45 / strength))
    ratio = net_pressure / 0.90 / strength
    thin_wall = ratio * od / (1 + ratio)
    return required_wall_in_its_regime(
        od, transition, thin_wall, thick_wall, lambda wall: od / wall > transition
    )


def barlow_burst_pressure(
    od: float,
    stress_hoop: float,
    transition: float,
    thickness: float,
    external_pressure: float,
) -> float:
    """Modified Barlow burst of wall ``thickness``, external pressure added back.

    Thin-wall form 2 t S / D for D/t >= the transition ratio, thick-wall form
    2 t S / (D - t) below it.
    """
    _check_wall(od, thickness)
    validate.non_negative("transition", transition)
    if od / thickness >= transition:
        return 2 * thickness * stress_hoop / od + external_pressure
    return 2 * thickness * stress_hoop / (od - thickness) + external_pressure


def barlow_required_wall(
    od: float, stress_hoop: float, transition: float, net_pressure: float
) -> float:
    """Smallest wall whose modified Barlow burst pressure meets the design pressure.

    Require finite real inputs, positive OD and stress_hoop, a nonnegative
    transition and signed net pressure. Nonpositive pressure needs no wall.
    """
    validate.positive("OD", od)
    validate.non_negative("transition", transition)
    validate.positive("stress_hoop", stress_hoop)
    if validate.finite("net_pressure", net_pressure) <= 0:
        return 0.0
    thin_wall = net_pressure * od / (2 * stress_hoop)
    thick_wall = net_pressure * od / (2 * stress_hoop + net_pressure)
    return required_wall_in_its_regime(
        od, transition, thin_wall, thick_wall, lambda wall: od / wall >= transition
    )
