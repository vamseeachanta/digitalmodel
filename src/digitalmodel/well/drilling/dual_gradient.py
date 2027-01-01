# ABOUTME: DualGradient — deepwater single- vs dual-gradient drilling narrow-window screen.
# ABOUTME: Reference: Smith, Gault, Witt & Weddle (SPE/IADC 79880) DGD; Schubert et al.; API RP 92.

"""
DualGradient
============

Closed-form, license-free screen comparing **conventional single-gradient**
drilling against **dual-gradient drilling (DGD)** in deepwater, where the
pore-pressure / fracture-gradient window is narrow.

Why deepwater is different
--------------------------
Above the mud line the only overburden is a tall column of seawater, so the
formation fracture gradient at the seabed is barely above the seawater
hydrostatic, while pore pressure deep in the well climbs with geopressure.
The drillable mud-weight window between them is razor-thin, forcing many
casing strings.

Conventional single-gradient
----------------------------
A single mud column of weight ``MW`` runs from the rig floor to total depth, so
the equivalent mud weight (EMW) the formation sees is constant with depth::

    BHP_conv(D) = 0.052 * MW * D            [psi]
    EMW_conv(D) = MW                        [ppg]

Dual-gradient (the "u-tube" effect)
-----------------------------------
Returns are taken at the mud line, so the column above the mud line is
seawater and only the column below the mud line carries the heavy mud. The
seawater column starts at sea level: the air gap between the rig floor and
mean sea level holds air and adds no hydrostatic pressure::

    Dml        = AG + WD                                           [ft]
    BHP_dgd(D) = 0.052 * SW * WD + 0.052 * MW * (D - Dml)          [psi]
    EMW_dgd(D) = BHP_dgd(D) / (0.052 * D)
               = [ SW * WD + MW * (D - Dml) ] / D                  [ppg]

where ``SW`` is the seawater EMW, ``WD`` the water depth (sea level to mud
line), ``AG`` the air gap (rig floor to sea level), ``Dml`` the mud-line depth
below the rig floor and ``D`` the true vertical depth (both referenced to the
rig floor / RKB, as are the pore and fracture EMW profiles). This matches the
IADC WellSharp field-unit riser-margin formula, which applies the seawater
gradient over the water depth and divides by ``TVD - WD - AG`` (issue #6345).

The drillable window transform
------------------------------
Requiring ``pore + kick_margin <= EMW <= frac - frac_margin`` at every depth
maps to bounds on the deep mud weight ``MW``. For DGD the
unrestricted band is the conventional band scaled by ``D / (D - Dml) > 1``::

    window_dgd(D) = window_conv(D) * D / (D - Dml)

Only positive mud weights contribute to the available width. When seawater
alone exceeds the fracture ceiling at the mud line, no positive mud weight
can satisfy the shallow interval. Below the mud line a nonpositive upper
bound also rules out a section. The screen keeps the finite deficit but
reports no dual-gradient design or string savings in that case.

The screen checks interior turning points of each transformed linear
profile segment as well as the supplied depths and regular steps. If the
profile starts below the mud line, its first fracture EMW holds up to the
mud line, just as it does for individual pressure checks. At
equal seawater and fracture heads it also checks the limiting ceiling
just below the mud line. Seat placement remains a grid estimate: each
section below a shoe must also hold its weight at that shoe, and a
dual-gradient design with no such weight is rejected (a finer step may
place the shoe where one exists).

Riser margin
------------
If the riser is lost, the mud above the mud line is replaced by seawater and
the bottom-hole pressure drops to the dual-gradient value. The well stays dead
only if ``EMW_dgd(TD) >= pore(TD)``. In deepwater the conventional "riser
margin" needed to satisfy this is often impractically large (it would fracture
the shallow hole), whereas a DGD well already operates at that condition and is
inherently riser-margin safe.

Closed-form screening tier (concept level). A transient / managed-pressure
hydraulics model is a follow-up.

Units: depth in feet (TVD from rig floor), mud weight / gradients in ppg,
pressure in psi.
"""

from __future__ import annotations

import json
from math import sqrt
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, finite_values, non_negative, positive

__all__ = [
    "SEAWATER_EMW_PPG",
    "PressurePoint",
    "DrillingWindow",
    "CasingDesign",
    "RiserMargin",
    "DualGradientScreen",
    "router",
]

_PSI_PER_PPG_FT = 0.052
SEAWATER_EMW_PPG = 8.55  # typical drilling-fluid seawater EMW, ppg


def _interp(x: float, xs: list[float], ys: list[float]) -> float:
    """Linear interpolation of ``ys(xs)`` at ``x``, clamped at the ends."""
    if x <= xs[0]:
        return ys[0]
    if x >= xs[-1]:
        return ys[-1]
    lo = 0
    hi = len(xs) - 1
    while hi - lo > 1:
        mid = (lo + hi) // 2
        if xs[mid] <= x:
            lo = mid
        else:
            hi = mid
    span = xs[hi] - xs[lo]
    if span == 0.0:
        return ys[lo]
    frac = (x - xs[lo]) / span
    return ys[lo] + frac * (ys[hi] - ys[lo])


class PressurePoint:
    """Single-depth comparison of conventional vs dual-gradient EMW/BHP."""

    def __init__(
        self,
        *,
        depth_ft: float,
        pore_emw_ppg: float,
        fracture_emw_ppg: float,
        emw_conventional_ppg: float,
        emw_dual_gradient_ppg: float,
        bhp_conventional_psi: float,
        bhp_dual_gradient_psi: float,
    ) -> None:
        self.depth_ft = depth_ft
        self.pore_emw_ppg = pore_emw_ppg
        self.fracture_emw_ppg = fracture_emw_ppg
        self.emw_conventional_ppg = emw_conventional_ppg
        self.emw_dual_gradient_ppg = emw_dual_gradient_ppg
        self.bhp_conventional_psi = bhp_conventional_psi
        self.bhp_dual_gradient_psi = bhp_dual_gradient_psi

    def as_dict(self) -> dict[str, float]:
        return {
            "depth_ft": self.depth_ft,
            "pore_emw_ppg": self.pore_emw_ppg,
            "fracture_emw_ppg": self.fracture_emw_ppg,
            "emw_conventional_ppg": self.emw_conventional_ppg,
            "emw_dual_gradient_ppg": self.emw_dual_gradient_ppg,
            "bhp_conventional_psi": self.bhp_conventional_psi,
            "bhp_dual_gradient_psi": self.bhp_dual_gradient_psi,
        }


class DrillingWindow:
    """At least two increasing finite depths (ft, RKB) with equal-length
    positive finite EMW vectors (ppg), fracture at or above pore pressure.
    """

    def __init__(
        self,
        *,
        depths_ft: list[float],
        pore_emw_ppg: list[float],
        fracture_emw_ppg: list[float],
    ) -> None:
        depths_ft = finite_values("depths_ft", depths_ft)
        pore_emw_ppg = finite_values("pore_emw_ppg", pore_emw_ppg)
        fracture_emw_ppg = finite_values("fracture_emw_ppg", fracture_emw_ppg)
        if any(column.ndim != 1 for column in (depths_ft, pore_emw_ppg, fracture_emw_ppg)):
            raise ValueError("depths, pore and fracture arrays must be one-dimensional")
        if not (len(depths_ft) == len(pore_emw_ppg) == len(fracture_emw_ppg)):
            raise ValueError("depths, pore and fracture arrays must be equal length")
        if len(depths_ft) < 2:
            raise ValueError("need at least two depth points")
        if (pore_emw_ppg <= 0).any() or (fracture_emw_ppg <= 0).any():
            raise ValueError("pore_emw_ppg and fracture_emw_ppg must be positive")
        if (depths_ft[1:] <= depths_ft[:-1]).any():
            raise ValueError("depths_ft must be strictly increasing")
        if (fracture_emw_ppg < pore_emw_ppg).any():
            raise ValueError("fracture EMW must be >= pore EMW at every depth")
        self.depths_ft = depths_ft.tolist()
        self.pore_emw_ppg = pore_emw_ppg.tolist()
        self.fracture_emw_ppg = fracture_emw_ppg.tolist()

    @classmethod
    def from_gradients(
        cls,
        *,
        top_depth_ft: float,
        bottom_depth_ft: float,
        pore_top_ppg: float,
        pore_bottom_ppg: float,
        fracture_top_ppg: float,
        fracture_bottom_ppg: float,
    ) -> "DrillingWindow":
        """Build a two-point (linear) window from top/bottom EMW gradients."""
        return cls(
            depths_ft=[top_depth_ft, bottom_depth_ft],
            pore_emw_ppg=[pore_top_ppg, pore_bottom_ppg],
            fracture_emw_ppg=[fracture_top_ppg, fracture_bottom_ppg],
        )

    @property
    def td_ft(self) -> float:
        return self.depths_ft[-1]

    def pore_at(self, depth_ft: float) -> float:
        return _interp(depth_ft, self.depths_ft, self.pore_emw_ppg)

    def fracture_at(self, depth_ft: float) -> float:
        return _interp(depth_ft, self.depths_ft, self.fracture_emw_ppg)


class CasingDesign:
    """Casing-string estimate for one drilling mode (conventional or DGD)."""

    def __init__(
        self,
        *,
        mode: str,
        n_strings: int,
        seat_depths_ft: list[float],
        section_mud_weights_ppg: list[float],
        window_violated: bool,
    ) -> None:
        self.mode = mode
        self.n_strings = n_strings
        self.seat_depths_ft = seat_depths_ft
        self.section_mud_weights_ppg = section_mud_weights_ppg
        self.window_violated = window_violated  # window closed somewhere even for DGD

    def as_dict(self) -> dict[str, Any]:
        return {
            "mode": self.mode,
            "n_strings": self.n_strings,
            "seat_depths_ft": self.seat_depths_ft,
            "section_mud_weights_ppg": self.section_mud_weights_ppg,
            "window_violated": self.window_violated,
        }


class RiserMargin:
    """Riser-margin (keep-the-well-dead-on-riser-loss) check at a depth."""

    def __init__(
        self,
        *,
        depth_ft: float,
        mud_weight_ppg: float,
        pore_emw_ppg: float,
        emw_after_riser_loss_ppg: float,
        margin_ppg: float,
        well_dead_after_loss: bool,
    ) -> None:
        self.depth_ft = depth_ft
        self.mud_weight_ppg = mud_weight_ppg
        self.pore_emw_ppg = pore_emw_ppg
        self.emw_after_riser_loss_ppg = emw_after_riser_loss_ppg
        self.margin_ppg = margin_ppg
        self.well_dead_after_loss = well_dead_after_loss

    def as_dict(self) -> dict[str, Any]:
        return {
            "depth_ft": self.depth_ft,
            "mud_weight_ppg": self.mud_weight_ppg,
            "pore_emw_ppg": self.pore_emw_ppg,
            "emw_after_riser_loss_ppg": self.emw_after_riser_loss_ppg,
            "margin_ppg": self.margin_ppg,
            "well_dead_after_loss": self.well_dead_after_loss,
        }


class DualGradientScreen:
    """Single-gradient vs dual-gradient deepwater drilling-window screen."""

    def __init__(
        self,
        *,
        water_depth_ft: float,
        window: DrillingWindow,
        air_gap_ft: float = 75.0,
        seawater_emw_ppg: float = SEAWATER_EMW_PPG,
        kick_margin_ppg: float = 0.3,
        fracture_margin_ppg: float = 0.3,
    ) -> None:
        # finite-and-signed checks: a NaN passes a bare ``<= 0`` (issue #6346)
        self.water_depth_ft = positive("water_depth_ft", water_depth_ft)
        self.air_gap_ft = non_negative("air_gap_ft", air_gap_ft)
        self.seawater_emw_ppg = positive("seawater_emw_ppg", seawater_emw_ppg)
        self.window = window
        self.kick_margin_ppg = non_negative("kick_margin_ppg", kick_margin_ppg)
        self.fracture_margin_ppg = non_negative(
            "fracture_margin_ppg", fracture_margin_ppg
        )

        self.mud_line_depth_ft = self.air_gap_ft + self.water_depth_ft
        if window.td_ft <= self.mud_line_depth_ft:
            raise ValueError("window TD must be below the mud line")

    # -- pressure / EMW profiles ------------------------------------------

    def bhp_conventional(self, depth_ft: float, mud_weight_ppg: float) -> float:
        """Bottom-hole pressure for a single mud column from the rig floor, psi."""
        depth_ft = non_negative("depth_ft", depth_ft)
        mud_weight_ppg = positive("mud_weight_ppg", mud_weight_ppg)
        return _PSI_PER_PPG_FT * mud_weight_ppg * depth_ft

    def emw_conventional(self, depth_ft: float, mud_weight_ppg: float) -> float:
        """Equivalent mud weight seen by the formation (constant = MW), ppg."""
        non_negative("depth_ft", depth_ft)
        return positive("mud_weight_ppg", mud_weight_ppg)

    def bhp_dual_gradient(self, depth_ft: float, mud_weight_ppg: float) -> float:
        """Bottom-hole pressure with seawater above and mud below mud line, psi.

        Air over the air gap (zero hydrostatic), seawater from sea level to the
        mud line, mud below the mud line (issue #6345).
        """
        depth_ft = non_negative("depth_ft", depth_ft)
        mud_weight_ppg = positive("mud_weight_ppg", mud_weight_ppg)
        dml = self.mud_line_depth_ft
        if depth_ft <= dml:
            seawater_ft = max(depth_ft - self.air_gap_ft, 0.0)
            return _PSI_PER_PPG_FT * self.seawater_emw_ppg * seawater_ft
        return _PSI_PER_PPG_FT * (
            self.seawater_emw_ppg * self.water_depth_ft
            + mud_weight_ppg * (depth_ft - dml)
        )

    def emw_dual_gradient(self, depth_ft: float, mud_weight_ppg: float) -> float:
        """Equivalent mud weight of the dual-gradient column, ppg (RKB datum).

        Depth 0 (rig floor) is accepted: within the air gap the column is air,
        so the EMW is 0.0 (BHP 0); with no air gap the value at depth 0 is the
        limit as depth goes to 0, the seawater EMW.
        """
        depth_ft = non_negative("depth_ft", depth_ft)
        mud_weight_ppg = positive("mud_weight_ppg", mud_weight_ppg)
        if depth_ft <= self.air_gap_ft and self.air_gap_ft > 0.0:
            return 0.0
        if depth_ft == 0.0:
            return self.seawater_emw_ppg
        return self.bhp_dual_gradient(depth_ft, mud_weight_ppg) / (
            _PSI_PER_PPG_FT * depth_ft
        )

    def pressure_point(self, depth_ft: float, mud_weight_ppg: float) -> PressurePoint:
        """Side-by-side conventional vs DGD point at one depth."""
        return PressurePoint(
            depth_ft=depth_ft,
            pore_emw_ppg=self.window.pore_at(depth_ft),
            fracture_emw_ppg=self.window.fracture_at(depth_ft),
            emw_conventional_ppg=self.emw_conventional(depth_ft, mud_weight_ppg),
            emw_dual_gradient_ppg=self.emw_dual_gradient(depth_ft, mud_weight_ppg),
            bhp_conventional_psi=self.bhp_conventional(depth_ft, mud_weight_ppg),
            bhp_dual_gradient_psi=self.bhp_dual_gradient(depth_ft, mud_weight_ppg),
        )

    # -- mud-weight window per mode ---------------------------------------

    def mud_weight_bounds(
        self, mode: str, depth_ft: float
    ) -> tuple[float, float]:
        """Admissible deep mud-weight band ``(lo, hi)`` at a depth, ppg.

        ``lo`` keeps EMW above pore + kick margin; ``hi`` keeps EMW below
        fracture - fracture margin. For DGD the conventional band is scaled
        by ``D / (D - Dml)``; the seawater term acts over the water depth only.
        """
        depth_ft = finite("depth_ft", depth_ft)
        lo_emw = self.window.pore_at(depth_ft) + self.kick_margin_ppg
        hi_emw = self.window.fracture_at(depth_ft) - self.fracture_margin_ppg
        if mode == "conventional":
            return lo_emw, hi_emw
        if mode == "dual_gradient":
            dml = self.mud_line_depth_ft
            denom = depth_ft - dml
            if denom <= 0:
                # Deep mud cannot relieve excess seawater pressure at the mud line.
                if denom == 0 and self._seawater_exceeds_ceiling():
                    return float("inf"), float("-inf")
                return float("-inf"), float("inf")
            seawater = self.seawater_emw_ppg * self.water_depth_ft
            lo = (lo_emw * depth_ft - seawater) / denom
            hi = (hi_emw * depth_ft - seawater) / denom
            return lo, hi
        raise ValueError("mode must be 'conventional' or 'dual_gradient'")

    def available_window_ppg(self, mode: str, depth_ft: float) -> float:
        """Width of the admissible mud-weight band at a depth, ppg (can be < 0)."""
        lo, hi = self.mud_weight_bounds(mode, depth_ft)
        if mode == "dual_gradient":
            lo = max(0.0, lo)
        return hi - lo

    def _seawater_exceeds_ceiling(self) -> bool:
        """Compare water head with the validated profile's clamped mud-line limit."""
        top = self.mud_line_depth_ft
        ceiling = self.window.fracture_at(top) - self.fracture_margin_ppg
        return not within_limit(self.seawater_emw_ppg * self.water_depth_ft, ceiling * top)

    def _mud_line_ceiling_limit(self) -> float:
        """Limiting weight (ppg) below the mud line for the validated profile."""
        top = self.mud_line_depth_ft
        if self._seawater_exceeds_ceiling():
            return float("-inf")
        ceiling = self.window.fracture_at(top) - self.fracture_margin_ppg
        head = self.seawater_emw_ppg * self.water_depth_ft
        if not within_limit(ceiling * top, head):
            return float("inf")
        # Equal heads cancel the 1/x term, leaving a + b*Dml as x -> 0.
        end = next(d for d in self.window.depths_ft if d > top)
        slope = (self.window.fracture_at(end) - self.window.fracture_at(top)) / (end - top)
        return ceiling + slope * top

    def min_available_window_ppg(
        self, mode: str, step_ft: float = 250.0
    ) -> float:
        """Minimum band (ppg) for conventional or dual_gradient with a positive finite step (ft).

        Include interior extrema and return -inf for an unbounded mud-line deficit.
        """
        grid = self._open_hole_grid(step_ft, mode)
        worst = self._mud_line_ceiling_limit() if mode == "dual_gradient" else float("inf")
        for d in grid:
            worst = min(worst, self.available_window_ppg(mode, d))
        return worst

    # -- casing-string estimate -------------------------------------------

    def _dual_gradient_extrema(self) -> list[float]:
        """Interior critical depths (ft) on the validated linear EMW segments.

        Write x = D - Dml and the adjusted EMW as a + b*x. The transformed
        bound is a + b*Dml + b*x + c/x, where c = a*Dml - SW*WD.
        Its derivative vanishes at x² = c/b. The available width is the
        lesser of the ceiling and ceiling minus floor, so check both minima
        as well as the maximum floor needed for a constant section weight.
        """
        dml = self.mud_line_depth_ft
        water_head = self.seawater_emw_ppg * self.water_depth_ft
        depths = self.window.depths_ft
        critical = []
        for left, right in zip(depths, depths[1:]):
            if right <= dml:
                continue
            lo, hi = self.mud_weight_bounds("conventional", left)
            end_lo, end_hi = self.mud_weight_bounds("conventional", right)
            for start, end, head in (
                (lo, end_lo, water_head),
                (hi, end_hi, water_head),
                (hi - lo, end_hi - end_lo, 0.0),
            ):
                slope = (end - start) / (right - left)
                if slope == 0:
                    continue
                intercept = start - slope * (left - dml)
                x_squared = (intercept * dml - head) / slope
                if x_squared > 0:
                    depth = dml + sqrt(x_squared)
                    if max(left, dml) < depth < right:
                        critical.append(depth)
        return critical

    def _open_hole_grid(self, step_ft: float, mode: str = "conventional") -> list[float]:
        """Profile depths and positive finite steps (ft) below the mud line to TD.

        Conventional bounds are piecewise linear. For dual_gradient also
        include critical depths between the supplied profile points.
        """
        if not isinstance(mode, str) or mode not in ("conventional", "dual_gradient"):
            raise ValueError("mode must be 'conventional' or 'dual_gradient'")
        # A NaN step left ``d < td`` False, collapsing the grid to TD alone
        # and giving a clean one-string design (issue #6346).
        step_ft = positive("step_ft", step_ft)
        start = self.mud_line_depth_ft + step_ft
        td = self.window.td_ft
        grid: list[float] = []
        d = start
        while d < td:
            grid.append(d)
            if d + step_ft == d:
                raise ValueError("step_ft is too small to advance the depth")
            d += step_ft
        grid.append(td)
        # merge in the supplied profile depths that fall inside the open hole,
        # including those between the mud line and the first step (#7856 F3):
        # the window is often narrowest just below the mud line.
        for dp in self.window.depths_ft:
            if self.mud_line_depth_ft < dp <= td:
                grid.append(dp)
        if mode == "dual_gradient":
            grid.extend(self._dual_gradient_extrema())
        return sorted(set(grid))

    def _interval_feasible(
        self, mode: str, depths: list[float]
    ) -> tuple[bool, float]:
        """Check conventional or dual_gradient bounds at finite open-hole depths (ft).

        A leading mud-line depth constrains the first dual-gradient section
        by its right-hand limit. It cannot form a section by itself.
        Return feasibility and a section weight, usable only when feasible.
        """
        if not isinstance(mode, str) or mode not in ("conventional", "dual_gradient"):
            raise ValueError("mode must be 'conventional' or 'dual_gradient'")
        depths = finite_values("depths", depths)
        if depths.ndim != 1 or not depths.size:
            raise ValueError("depths must be a nonempty vector")
        max_lo = float("-inf")
        min_hi = float("inf")
        if mode == "dual_gradient" and depths[0] == self.mud_line_depth_ft:
            min_hi = self._mud_line_ceiling_limit()
            depths = depths[1:]
            if not depths.size:
                return False, min_hi
        if (depths <= self.mud_line_depth_ft).any():
            raise ValueError("section depths must be below the mud line")
        for d in depths:
            lo, hi = self.mud_weight_bounds(mode, d)
            max_lo = max(max_lo, lo)
            min_hi = min(min_hi, hi)
        # A band crossing zero has no least positive weight. Its upper
        # endpoint is admissible only if strictly positive.
        if max_lo <= 0:
            return min_hi > 0, min_hi
        return within_limit(max_lo, min_hi), max_lo

    def casing_design(self, mode: str, step_ft: float = 250.0) -> CasingDesign:
        """Greedy casing-seat count keeping EMW inside the window per section.

        Accepts 'conventional' or 'dual_gradient' and a positive finite step in ft.
        Walks top-down from the mud line, extending each open-hole section as
        deep as one mud weight allows, then sets a casing string. Fewer
        sections == fewer strings == cheaper well. Each later section is
        checked from the previous shoe, so both weights hold there. An
        infeasible dual-gradient section invalidates the whole design,
        including any earlier seats; an infeasible conventional section
        sets ``window_violated``.
        """
        grid = self._open_hole_grid(step_ft, mode)
        if mode == "dual_gradient":
            grid.insert(0, self.mud_line_depth_ft)
        n = len(grid)
        n_strings = 0
        seats: list[float] = []
        muds: list[float] = []
        window_violated = False
        start = 0
        while start < n:
            # Each later section is drilled from the previous shoe, so that
            # shared depth bounds both weights (the open hole between the
            # shoe and the next grid depth is otherwise unchecked).
            top = start - 1 if seats else start
            j = start
            # extend while [top..j] stays feasible
            while j + 1 <= n - 1 and self._interval_feasible(
                mode, grid[top : j + 2]
            )[0]:
                j += 1
            ok, mw = self._interval_feasible(mode, grid[top : j + 1])
            if not ok:
                # No admissible weight reaches the first depth in this section.
                if mode == "dual_gradient":
                    return CasingDesign(
                        mode=mode, n_strings=0, seat_depths_ft=[],
                        section_mud_weights_ppg=[], window_violated=True,
                    )
                window_violated = True
            n_strings += 1
            seats.append(grid[j])
            muds.append(mw)
            start = j + 1
        return CasingDesign(
            mode=mode,
            n_strings=n_strings,
            seat_depths_ft=seats,
            section_mud_weights_ppg=muds,
            window_violated=window_violated,
        )

    # -- riser margin ------------------------------------------------------

    def riser_margin(
        self, mud_weight_ppg: float, depth_ft: float | None = None
    ) -> RiserMargin:
        """Can the well stay dead if the riser is lost (mud -> seawater above ML)?

        On riser loss the column above the mud line becomes seawater from sea
        level (air over the air gap), so BHP falls to the dual-gradient value.
        The well stays dead if that EMW still exceeds the pore pressure.
        """
        mud_weight_ppg = positive("mud_weight_ppg", mud_weight_ppg)
        depth = self.window.td_ft if depth_ft is None else positive("depth_ft", depth_ft)
        emw_after = self.emw_dual_gradient(depth, mud_weight_ppg)
        pore = self.window.pore_at(depth)
        margin = emw_after - pore
        return RiserMargin(
            depth_ft=depth,
            mud_weight_ppg=mud_weight_ppg,
            pore_emw_ppg=pore,
            emw_after_riser_loss_ppg=emw_after,
            margin_ppg=margin,
            well_dead_after_loss=margin >= 0.0,
        )


# ---------------------------------------------------------------------------
# Router (engine entry point)
# ---------------------------------------------------------------------------


def _build_window(window_cfg: dict[str, Any]) -> DrillingWindow:
    """Accept profile vectors or two endpoint gradients under DrillingWindow's rules."""
    if "depths_ft" in window_cfg:
        return DrillingWindow(
            depths_ft=window_cfg["depths_ft"],
            pore_emw_ppg=window_cfg["pore_emw_ppg"],
            fracture_emw_ppg=window_cfg["fracture_emw_ppg"],
        )
    g = window_cfg["gradients"]
    return DrillingWindow.from_gradients(
        top_depth_ft=g["top_depth_ft"],
        bottom_depth_ft=g["bottom_depth_ft"],
        pore_top_ppg=g["pore_top_ppg"],
        pore_bottom_ppg=g["pore_bottom_ppg"],
        fracture_top_ppg=g["fracture_top_ppg"],
        fracture_bottom_ppg=g["fracture_bottom_ppg"],
    )


def _write_summary(cfg: dict, output_cfg: dict, payload: dict[str, Any]) -> Path:
    """Write validated results and settings to the configured directory and filename."""
    directory = Path(output_cfg.get("directory", "results/dual_gradient"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get(
        "summary_json", "dual_gradient_summary.json"
    )
    # The settings echoed in the summary may still contain NumPy inputs.
    summary_path.write_text(
        json.dumps(
            payload, indent=2, allow_nan=False,
            default=lambda value: value.tolist() if isinstance(value, np.ndarray)
            else finite("summary value", value),
        ),
        encoding="utf-8",
    )
    return summary_path


def router(cfg: dict) -> dict:
    """Screen a finite drilling profile from the dual_gradient config mapping.

    Water depth and step (ft), seawater and mud weights (ppg) must be positive.
    Air gap (ft) and both margins (ppg) must be nonnegative. Profile depths
    increase to a TD below the mud line, with positive pore and fracture EMWs.
    """
    settings = cfg.get("dual_gradient") or {}
    geom = settings["geometry"]
    window = _build_window(settings["window"])
    margins = settings.get("margins", {})

    screen = DualGradientScreen(
        water_depth_ft=geom["water_depth_ft"],
        window=window,
        air_gap_ft=geom.get("air_gap_ft", 75.0),
        seawater_emw_ppg=geom.get("seawater_emw_ppg", SEAWATER_EMW_PPG),
        kick_margin_ppg=margins.get("kick_margin_ppg", 0.3),
        fracture_margin_ppg=margins.get("fracture_margin_ppg", 0.3),
    )

    step_ft = positive("step_ft", settings.get("step_ft", 250.0))
    mud_weight = positive(
        "mud_weight_ppg", settings.get("mud_weight_ppg", window.pore_at(window.td_ft) + 0.5)
    )

    conv = screen.casing_design("conventional", step_ft=step_ft)
    dgd = screen.casing_design("dual_gradient", step_ft=step_ft)
    dgd_min = screen.min_available_window_ppg("dual_gradient", step_ft=step_ft)

    # depth profile for the JSON (mud line + each window depth + TD)
    profile_depths = sorted(
        {screen.mud_line_depth_ft, *window.depths_ft, window.td_ft}
    )
    profile = [
        screen.pressure_point(d, mud_weight).as_dict() for d in profile_depths
    ]

    result = {
        "mud_line_depth_ft": screen.mud_line_depth_ft,
        "td_ft": window.td_ft,
        "operating_mud_weight_ppg": mud_weight,
        "casing_design": {
            "conventional": conv.as_dict(),
            "dual_gradient": dgd.as_dict(),
            "strings_saved_by_dgd": (
                None if dgd.window_violated or conv.window_violated
                else conv.n_strings - dgd.n_strings
            ),
        },
        "min_window_ppg": {
            "conventional": screen.min_available_window_ppg(
                "conventional", step_ft=step_ft
            ),
            # JSON cannot represent an unbounded pressure deficit.
            "dual_gradient": None if dgd_min == float("-inf") else dgd_min,
        },
        "riser_margin": {
            "conventional": screen.riser_margin(mud_weight).as_dict(),
            # DGD already operates at the riser-lost hydrostatic, so it is
            # inherently riser-margin safe (same check, shown for contrast).
            "dual_gradient_inherently_safe": True,
        },
        "pressure_profile": profile,
    }

    payload = {"calculation": "dual_gradient", **settings, "result": result}
    payload["summary_json"] = str(
        _write_summary(cfg, settings.get("outputs", {}), payload)
    )
    cfg["dual_gradient"] = payload
    return cfg
