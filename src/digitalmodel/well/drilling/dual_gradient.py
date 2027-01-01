# ABOUTME: DualGradient — deepwater single- vs dual-gradient drilling narrow-window screen.
# ABOUTME: Reference: Smith, Gault, Witt & Weddle (SPE 71357), Schubert et al. (SPE/IADC 79880).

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
maps to bounds on the deep mud weight ``MW``. For DGD the admissible
pressure-derived band has width scaled by ``D / (D - Dml) > 1``::

    window_dgd(D) = window_conv(D) * D / (D - Dml)

Window widths describe pressure limits for positive mud weights. Casing
selection additionally assumes water-based mud from 8.33 to 18.99 ppg.
The upper end assumes at most 40% barite by volume and additive volumes:
8.33 * (0.60 + 0.40 * 4.20) = 18.9924 ppg, rounded down to hundredths.
Water density, barite specific gravity and the mixing rule follow the SLB
Energy Glossary entries "ppg", "high-specific-gravity solids" and "mass
balance". The solids cap is a screening assumption. Check the actual
formulation and rheology before using a design.

Riser margin
------------
If the riser is lost, the mud above the mud line is replaced by seawater and
the bottom-hole pressure drops to the dual-gradient value. The well stays dead
only if ``EMW_dgd(TD) >= pore(TD)``. In deepwater the conventional "riser
margin" needed to satisfy this is often impractically large (it would fracture
the shallow hole), whereas DGD already operates at the post-loss hydrostatic.
Either mode requires sufficient bottom-hole pressure at the operating weight.

Closed-form screening tier (concept level). A transient / managed-pressure
hydraulics model is a follow-up.

Units: depth in feet (TVD from rig floor), mud weight / gradients in ppg,
pressure in psi.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import (
    finite_values, non_negative, non_negative_values, positive,
)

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
_CASING_MUD_PPG = (8.33, 18.99)  # assumed water/barite range, inclusive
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
    """At least two increasing finite depths (ft RKB) and positive finite EMWs.

    Supply equal-length vectors with fracture EMW >= pore EMW (ppg).
    """

    def __init__(
        self,
        *,
        depths_ft: list[float],
        pore_emw_ppg: list[float],
        fracture_emw_ppg: list[float],
    ) -> None:
        depths = finite_values("depths_ft", depths_ft)
        pore = finite_values("pore_emw_ppg", pore_emw_ppg)
        fracture = finite_values("fracture_emw_ppg", fracture_emw_ppg)
        if depths.ndim != 1 or not (depths.shape == pore.shape == fracture.shape):
            raise ValueError("depths, pore and fracture must be equal length vectors")
        if len(depths) < 2:
            raise ValueError("need at least two depth points")
        if (depths[1:] <= depths[:-1]).any():
            raise ValueError("depths_ft must be strictly increasing")
        if (pore <= 0).any() or (fracture <= 0).any():
            raise ValueError("pore_emw_ppg and fracture_emw_ppg must be positive")
        if (fracture < pore).any():
            raise ValueError("fracture EMW must be >= pore EMW at every depth")
        self.depths_ft = depths.tolist()
        self.pore_emw_ppg = pore.tolist()
        self.fracture_emw_ppg = fracture.tolist()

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

        Use "conventional" or "dual_gradient" and finite nonnegative ft RKB.
        Below the mud line, intersect the pressure limits with MW > 0.
        A zero lower endpoint is open, so a nonpositive ceiling excludes
        every mud. At and above the mud line the fixed DGD head either
        satisfies both pressure limits or gives an empty band (lo > hi).
        """
        depth_ft = non_negative("depth_ft", depth_ft)
        if not isinstance(mode, str):
            raise ValueError("mode must be 'conventional' or 'dual_gradient'")
        lo_emw = self.window.pore_at(depth_ft) + self.kick_margin_ppg
        hi_emw = self.window.fracture_at(depth_ft) - self.fracture_margin_ppg
        if mode == "conventional":
            return lo_emw, hi_emw
        if mode == "dual_gradient":
            dml = self.mud_line_depth_ft
            denom = depth_ft - dml
            if denom <= 0:
                # Deep mud cannot change the fixed seawater head.
                fixed = self.emw_dual_gradient(depth_ft, self.seawater_emw_ppg)
                if not (within_limit(lo_emw, fixed) and within_limit(fixed, hi_emw)):
                    return float("inf"), float("-inf")
                return float("-inf"), float("inf")
            seawater = self.seawater_emw_ppg * self.water_depth_ft
            lo = (lo_emw * depth_ft - seawater) / denom
            hi = (hi_emw * depth_ft - seawater) / denom
            return max(0.0, lo), hi
        raise ValueError("mode must be 'conventional' or 'dual_gradient'")

    def available_window_ppg(self, mode: str, depth_ft: float) -> float:
        """Width of the admissible mud-weight band at a depth, ppg (can be < 0)."""
        lo, hi = self.mud_weight_bounds(mode, depth_ft)
        return hi - lo

    def _mud_line_limits(self) -> tuple[float, float]:
        """Right-hand DGD pressure bounds at a covered mud line, in ppg."""
        top = self.mud_line_depth_ft
        fixed = self.seawater_emw_ppg * self.water_depth_ft / top
        floor, ceiling = self.mud_weight_bounds("conventional", top)
        end = next(d for d in self.window.depths_ft if d > top)
        end_floor, end_ceiling = self.mud_weight_bounds("conventional", end)
        # When E equals the fixed head in EMW, the transformed limit is
        # ((E + slope*x)*(top + x) - E*top)/x -> E + slope*top.
        lower, upper = 0.0, math.inf
        if math.isclose(floor, fixed):
            lower = max(0.0, floor + top * (end_floor - floor) / (end - top))
        if math.isclose(ceiling, fixed):
            upper = ceiling + top * (end_ceiling - ceiling) / (end - top)
        return lower, upper

    def min_available_window_ppg(
        self, mode: str, step_ft: float = 250.0
    ) -> float:
        """Minimum pressure band for conventional or dual_gradient drilling.

        Use a positive finite step in ft that advances at TD. Include the
        one-sided DGD limit where the profile covers the mud line. If the
        fixed seawater head there already breaks a limit, the transformed
        band closes without bound just below the mud line, so return -inf.
        The assumed fluid range is a separate casing check.
        """
        minimum = math.inf
        for depth in self._open_hole_grid(step_ft, mode):
            lo, hi = self.mud_weight_bounds(mode, depth)
            if mode == "dual_gradient" and depth == self.mud_line_depth_ft:
                if lo > hi:
                    return -math.inf
                lo, hi = self._mud_line_limits()
            minimum = min(minimum, hi - lo)
        return minimum

    # -- casing-string estimate -------------------------------------------

    def _open_hole_grid(self, step_ft: float, mode: str = "conventional") -> list[float]:
        """Use a positive finite step (ft) and conventional or dual_gradient mode.

        Cover the supplied open hole from the mud line or first deeper
        profile depth through TD, including knots and DGD extrema.
        """
        if not isinstance(mode, str) or mode not in ("conventional", "dual_gradient"):
            raise ValueError("mode must be 'conventional' or 'dual_gradient'")
        step_ft = positive("step_ft", step_ft)
        ml = self.mud_line_depth_ft
        td = self.window.td_ft
        if step_ft < math.ulp(td):
            raise ValueError("step_ft is too small to advance to TD")
        start = max(ml, self.window.depths_ft[0])
        knots = [start] + [d for d in self.window.depths_ft if d > start]
        grid = knots.copy()
        d = start + step_ft
        while d < td:
            grid.append(d)
            d += step_ft
        if mode == "dual_gradient":
            # For x below mud line a linear EMW m*x+b transforms to
            # m*x + b + m*Dml + (b*Dml - SW*WD)/x. Include stationary
            # points of both limits and of their difference.
            head = self.seawater_emw_ppg * self.water_depth_ft
            for left, right in zip(knots, knots[1:]):
                lo, hi = self.mud_weight_bounds("conventional", left)
                end_lo, end_hi = self.mud_weight_bounds("conventional", right)
                for v, end, offset in ((lo, end_lo, head), (hi, end_hi, head),
                                       (hi - lo, end_hi - end_lo, 0.0)):
                    slope = (end - v) / (right - left)
                    if slope:
                        b = v - slope * (left - ml)
                        x2 = (b * ml - offset) / slope
                        if x2 > 0:
                            point = ml + math.sqrt(x2)
                            if left < point < right:
                                grid.append(point)
        return sorted(set(grid))

    def _casing_bounds(self, mode: str, depth_ft: float) -> tuple[float, float]:
        """Bound conventional or dual_gradient mud at finite nonnegative ft RKB."""
        lo, hi = self.mud_weight_bounds(mode, depth_ft)
        if mode == "dual_gradient" and depth_ft == self.mud_line_depth_ft and lo <= hi:
            lo, hi = self._mud_line_limits()
        light, heavy = _CASING_MUD_PPG
        return max(light, lo), min(heavy, hi)

    def _interval_feasible(
        self, mode: str, depths: list[float]
    ) -> tuple[bool, float]:
        """Check a nonempty vector of finite nonnegative depths in ft RKB.

        Use "conventional" or "dual_gradient". Only a feasible interval
        supplies a usable mud weight.
        """
        depths = non_negative_values("depths", depths)
        if depths.ndim != 1 or not depths.size:
            raise ValueError("depths must be a nonempty vector")
        lower, upper = _CASING_MUD_PPG
        for d in depths:
            lo, hi = self._casing_bounds(mode, d)
            lower, upper = max(lower, lo), min(upper, hi)
        if not within_limit(lower, upper):
            return False, 0.0
        return True, lower

    def casing_design(self, mode: str, step_ft: float = 250.0) -> CasingDesign:
        """Greedy casing seats for conventional or dual_gradient drilling.

        Use a finite positive step in ft that advances at TD. Conventional
        drilling starts at the first covered depth at or below the mud line.
        DGD requires coverage at the mud line to check the fixed head and
        the limits immediately below it. Both weights must fit each shared
        shoe. Missing coverage or a violated window yields no recommendations.
        """
        grid = self._open_hole_grid(step_ft, mode)
        failed = CasingDesign(
            mode=mode, n_strings=0, seat_depths_ft=[],
            section_mud_weights_ppg=[], window_violated=True,
        )
        seats: list[float] = []
        muds: list[float] = []
        top = last = grid[0]
        if mode == "dual_gradient" and top > self.mud_line_depth_ft:
            return failed
        lower, upper = _CASING_MUD_PPG
        for depth in grid:
            lo, hi = self._casing_bounds(mode, depth)
            if not within_limit(lo, hi):
                return failed
            while not within_limit(max(lower, lo), min(upper, hi)):
                # Both limits are monotone between successive grid points.
                # Keep the last feasible shoe in both adjacent sections.
                left, right = last, depth
                for _ in range(50):
                    mid = (left + right) / 2
                    a, b = self._casing_bounds(mode, mid)
                    if max(lower, a) <= min(upper, b):
                        left = mid
                    else:
                        right = mid
                if math.isclose(left, last, rel_tol=0, abs_tol=1e-8):
                    left = last
                if left - top < 1e-6:
                    return failed
                a, b = self._casing_bounds(mode, left)
                seats.append(left)
                # At the last feasible depth the two limits meet.
                muds.append(min(upper, b))
                top = last = left
                lower, upper = a, b
            lower, upper = max(lower, lo), min(upper, hi)
            last = depth
        seats.append(last)
        muds.append(lower)
        return CasingDesign(
            mode=mode,
            n_strings=len(seats),
            seat_depths_ft=seats,
            section_mud_weights_ppg=muds,
            window_violated=False,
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
    """Accept a DrillingWindow profile or its two finite gradient endpoints."""
    if "gradients" in window_cfg and "depths_ft" not in window_cfg:
        return DrillingWindow.from_gradients(**window_cfg["gradients"])
    return DrillingWindow(
        depths_ft=window_cfg.get("depths_ft"),
        pore_emw_ppg=window_cfg.get("pore_emw_ppg"),
        fracture_emw_ppg=window_cfg.get("fracture_emw_ppg"),
    )


def _write_summary(cfg: dict, output_cfg: dict, payload: dict[str, Any]) -> Path:
    """Write the validated workflow payload to a directory and JSON filename."""
    directory = Path(output_cfg.get("directory", "results/dual_gradient"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get(
        "summary_json", "dual_gradient_summary.json"
    )
    # The echoed inputs can include NumPy vectors and scalars.
    summary_path.write_text(
        json.dumps(payload, indent=2, default=lambda v: finite_values("summary", v).tolist()),
        encoding="utf-8",
    )
    return summary_path


def router(cfg: dict) -> dict:
    """Run a finite drilling profile with TD below the mud line.

    Water depth, seawater EMW, mud weight and step must be positive finite
    reals. Air gap and margins must be nonnegative finite reals. Supply
    the equal-length vectors or gradient endpoints of a DrillingWindow.
    String savings are undefined when either design violates the window.
    A minimum window is null when it is unbounded below.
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

    step_ft = settings.get("step_ft", 250.0)
    mud_weight = positive(
        "mud_weight_ppg", settings.get("mud_weight_ppg", window.pore_at(window.td_ft) + 0.5)
    )

    conv = screen.casing_design("conventional", step_ft=step_ft)
    dgd = screen.casing_design("dual_gradient", step_ft=step_ft)

    # depth profile for the JSON (mud line + each window depth + TD)
    profile_depths = sorted(
        {screen.mud_line_depth_ft, *window.depths_ft, window.td_ft}
    )
    profile = [
        screen.pressure_point(d, mud_weight).as_dict() for d in profile_depths
    ]

    riser = screen.riser_margin(mud_weight)
    result = {
        "mud_line_depth_ft": screen.mud_line_depth_ft,
        "td_ft": window.td_ft,
        "operating_mud_weight_ppg": mud_weight,
        "casing_design": {
            "conventional": conv.as_dict(),
            "dual_gradient": dgd.as_dict(),
            "strings_saved_by_dgd": (
                None if conv.window_violated or dgd.window_violated
                else conv.n_strings - dgd.n_strings
            ),
        },
        # null: the window is unbounded below (fixed DGD head out of limits).
        "min_window_ppg": {
            m: (w if math.isfinite(w) else None)
            for m in ("conventional", "dual_gradient")
            for w in [screen.min_available_window_ppg(m, step_ft=step_ft)]
        },
        "riser_margin": {
            "conventional": riser.as_dict(),
            "dual_gradient_inherently_safe": riser.well_dead_after_loss,
        },
        "pressure_profile": profile,
    }

    payload = {"calculation": "dual_gradient", **settings, "result": result}
    payload["summary_json"] = str(
        _write_summary(cfg, settings.get("outputs", {}), payload)
    )
    cfg["dual_gradient"] = payload
    return cfg
