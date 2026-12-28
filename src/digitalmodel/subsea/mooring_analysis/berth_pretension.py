"""Pretension of a ship held at its berth position.

Equal pretension in every line only holds a ship where the line directions happen to cancel. Anywhere
else the ship slides until they do. Here the ship stays at its design position and each line gets its own
pretension, inside a stated range of line strength, so that:

* the forces along the berth sum to zero;
* the moment about the middle of the fender group is zero, so the fenders share the load evenly.

The pull toward the berth is not zero. The fenders carry it and it is reported.

Axes: x along the berth, y toward the berth, z up. Lines are straight and weightless.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, replace
from typing import Sequence

import numpy as np
from scipy.optimize import brentq, linprog, minimize

Point = tuple[float, float, float]

#: What the guidelines say about pretension at a berth. Paraphrased; read the source before citing it.
GUIDANCE = (
    {
        "source": "PIANC MarCom WG 153B (2022)",
        "locator": "Chapter 7, pre-tensioning characteristics, p. 7-166, assumed",
        "range_percent_mbl": (5.0, 10.0),
        "says": "The assumed pretension range for ships at jetties is 5 to 10 % of line MBL.",
    },
    {
        "source": "OCIMF MEG4 (2018)",
        "locator": "1.4.3, 1.7.1 and 6.2.1.2",
        "range_percent_mbl": None,
        "says": "No percentage. Too much pretension in opposing springs reduces their hold on the ship, and "
        "springs at different vertical angles can make the ship surge along the jetty.",
    },
    {
        "source": "UFC 4-159-03 (2026)",
        "locator": "text search of the whole Digital UFC, version 12/04/2026 (and of the 2020 PDF)",
        "range_percent_mbl": None,
        "says": "No pretension percentage found for ships at piers.",
    },
)


@dataclass(frozen=True)
class BerthLine:
    """One mooring line, or ``count`` lines that share both ends."""

    name: str
    fairlead: Point
    receiver: Point
    mbl_kn: float
    count: int = 1

    def __post_init__(self) -> None:
        values = (*self.fairlead, *self.receiver, self.mbl_kn)
        if (
            len(self.fairlead) != 3
            or len(self.receiver) != 3
            or not all(map(math.isfinite, values))
        ):
            raise ValueError(
                f"{self.name}: ends need three finite coordinates and a finite MBL"
            )
        if self.mbl_kn <= 0:
            raise ValueError(f"{self.name}: MBL must be positive")
        if (
            isinstance(self.count, bool)
            or not isinstance(self.count, int)
            or self.count < 1
        ):
            raise ValueError(f"{self.name}: count must be a whole number of at least 1")
        if math.dist(self.fairlead, self.receiver) == 0:
            raise ValueError(f"{self.name}: fairlead and receiver are the same point")

    @property
    def direction(self) -> np.ndarray:
        """Unit vector from the fairlead to the receiver: the pull of the line on the ship."""
        v = np.subtract(self.receiver, self.fairlead)
        return v / np.linalg.norm(v)

    @property
    def vertical_angle_deg(self) -> float:
        """Angle below horizontal at the fairlead; negative when the line rises."""
        return -math.degrees(math.asin(self.direction[2]))


@dataclass(frozen=True)
class BerthLoad:
    """Net pull of the lines on the ship."""

    along_kn: float
    toward_berth_kn: float
    moment_knm: float


@dataclass(frozen=True)
class PretensionBalance:
    """Balanced pretension per line, and what equal pretension would leave."""

    percent_mbl: dict[str, float]
    tension_kn: dict[str, float]
    vertical_angle_deg: dict[str, float]
    load: BerthLoad
    equal_pretension_load: BerthLoad


def _checked(lines: Sequence[BerthLine]) -> list[BerthLine]:
    lines = list(lines)
    if len(lines) < 2:
        raise ValueError("at least two lines are needed")
    if len({line.name for line in lines}) != len(lines):
        raise ValueError("line names must be unique")
    return lines


def _unit_loads(
    lines: Sequence[BerthLine], fender_centre: tuple[float, float]
) -> np.ndarray:
    """Along-berth force, berth-ward force and moment for 1 % of MBL in each entry of ``lines``."""
    columns = []
    for line in lines:
        kn = line.count * line.mbl_kn / 100.0
        ux, uy, _ = line.direction
        arm_x = line.fairlead[0] - fender_centre[0]
        arm_y = line.fairlead[1] - fender_centre[1]
        columns.append((kn * ux, kn * uy, kn * (arm_x * uy - arm_y * ux)))
    return np.array(columns).T


def net_load(
    lines: Sequence[BerthLine],
    percent_mbl: Sequence[float],
    fender_centre: tuple[float, float] = (0.0, 0.0),
) -> BerthLoad:
    """Net pull on the ship for a pretension in percent of MBL per line."""
    lines = _checked(lines)
    percent = np.asarray(percent_mbl, dtype=float)
    if (
        percent.shape != (len(lines),)
        or not np.all(np.isfinite(percent))
        or np.any(percent < 0)
    ):
        raise ValueError("give one finite, non-negative pretension per line")
    return BerthLoad(*(float(v) for v in _unit_loads(lines, fender_centre) @ percent))


def balance_pretension(
    lines: Sequence[BerthLine],
    *,
    minimum_percent: float,
    maximum_percent: float,
    target_percent: float | None = None,
    fender_centre: tuple[float, float] = (0.0, 0.0),
) -> PretensionBalance:
    """Pretension per line that holds the ship where it is.

    The range is an input with no default. Of all the sets that balance inside it, this returns the one
    closest to ``target_percent`` (the middle of the range unless given) by least squares. If no set
    balances, it raises: widen the range or change the line plan; the ship will not stay at that position.
    """
    lines = _checked(lines)
    if (
        not all(map(math.isfinite, (minimum_percent, maximum_percent)))
        or not 0 < minimum_percent <= maximum_percent < 100
    ):
        raise ValueError(
            "the range must satisfy 0 < minimum <= maximum < 100 percent of MBL"
        )
    target = (
        (minimum_percent + maximum_percent) / 2
        if target_percent is None
        else target_percent
    )
    if not minimum_percent <= target <= maximum_percent:
        raise ValueError("the target must lie inside the range")

    unit = _unit_loads(lines, fender_centre)
    # Scale the moment to a force so that both conditions carry the same weight.
    lever = max(
        1.0,
        max(
            math.hypot(
                ln.fairlead[0] - fender_centre[0], ln.fairlead[1] - fender_centre[1]
            )
            for ln in lines
        ),
    )
    a = np.vstack((unit[0], unit[2] / lever))
    # Keep independent conditions only: lines with no moment, or none along the berth, leave a zero row.
    _, size, rows = np.linalg.svd(a, full_matrices=False)
    a = (
        rows[size > 1e-9 * max(size[0], 1e-300)]
        if size[0] > 0
        else np.zeros((0, len(lines)))
    )
    bounds = [(minimum_percent, maximum_percent)] * len(lines)
    start = linprog(
        np.zeros(len(lines)),
        A_eq=a,
        b_eq=np.zeros(len(a)),
        bounds=bounds,
        method="highs",
    )
    if not start.success:
        raise ValueError(
            f"no pretension between {minimum_percent:g} and {maximum_percent:g} % of MBL holds the ship at this position"
        )
    fit = minimize(
        lambda p: float(((p - target) ** 2).sum()),
        start.x,
        jac=lambda p: 2 * (p - target),
        constraints={"type": "eq", "fun": lambda p: a @ p, "jac": lambda p: a},
        bounds=bounds,
        method="SLSQP",
        options={"ftol": 1e-14, "maxiter": 500},
    )
    percent = np.clip(fit.x, minimum_percent, maximum_percent)
    if not fit.success or np.abs(a @ percent).max(initial=0.0) > 1e-6:
        raise RuntimeError(f"pretension balance did not converge: {fit.message}")
    return PretensionBalance(
        percent_mbl={ln.name: float(p) for ln, p in zip(lines, percent)},
        tension_kn={
            ln.name: float(p) * ln.mbl_kn / 100 for ln, p in zip(lines, percent)
        },
        vertical_angle_deg={ln.name: ln.vertical_angle_deg for ln in lines},
        load=net_load(lines, percent, fender_centre),
        equal_pretension_load=net_load(lines, [target] * len(lines), fender_centre),
    )


def equal_pretension_shift(
    lines: Sequence[BerthLine], *, search_m: float = 15.0
) -> float:
    """Distance along the berth the ship slides if every line keeps the same percentage of MBL.

    The ship moves in x only. A large value means equal pretension is the wrong basis for this berth.
    """
    lines = _checked(lines)
    if not math.isfinite(search_m) or search_m <= 0:
        raise ValueError("search_m must be positive")

    def along(dx: float) -> float:
        moved = [
            replace(ln, fairlead=(ln.fairlead[0] + dx, *ln.fairlead[1:]))
            for ln in lines
        ]
        return net_load(moved, [1.0] * len(moved)).along_kn

    if math.isclose(along(0.0), 0.0, abs_tol=1e-12):
        return 0.0
    low, high = along(-search_m), along(search_m)
    if low * high > 0:
        raise ValueError(
            f"no rest position within {search_m:g} m of the berth position"
        )
    return float(brentq(along, -search_m, search_m, xtol=1e-9))
