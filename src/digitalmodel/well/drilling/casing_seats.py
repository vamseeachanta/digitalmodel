# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Bottom-up casing seats and a static, vertical-well kick-tolerance screen.

Screening basis (issue #3842, maintainer desk decision of 19 Dec 2026):
bottom-up seat selection and static kick tolerance for a vertical well with a
single influx bubble at the bit are accepted for screening only. Results are
not an operational casing programme or a well-control approval. No gas
expansion, temperature, circulation, riser margin or deviation is modelled.

Method (public issue #3842, Scope items 1–3, assumed screening basis).
No standard-based acceptance criterion is established here.

* mud weight at a section bottom, MW = pore(bottom) + trip margin;
* required fracture EMW at the shoe, FG_req = MW + kick margin;
* shoe = shallowest depth below which FG >= FG_req down to the bottom;
* repeat from each shoe until the whole profile above holds FG_req.

Kick tolerance of a selected section, with KI the excess of formation EMW
over MW:

* shoe margin, dP = 0.052 * D_shoe * (FG_shoe - MW) psi;
* KI at zero volume, KI_0 = D_shoe * (FG_shoe - MW) / D_bottom ppg;
* influx height, H = (D_shoe * (FG_shoe - MW) - D_bottom * KI)
  / (MW - rho_influx) ft, and "no tolerance" when H <= 0;
* volume = H * (D_hole^2 - D_pipe^2) / 1029.4 bbl.

H is valid only while the whole bubble stays below the shoe. Once the bubble
fills the open section the shoe sits inside the influx and the shut-in shoe
pressure is P_form - 0.052 * rho_influx * (D_bottom - D_shoe), which no longer
changes with volume. A formula height H >= D_bottom - D_shoe therefore does not
mark a shoe breakdown at any volume, whatever casing geometry is used above the
shoe, and :func:`kick_tolerance` refuses that case with
:class:`InfluxAboveShoeRefused` instead of reporting a volume.

Depths are TVD from one datum, gradients are EMW in ppg. The constants 0.052
psi/ft/ppg and 1029.4 in^2*ft/bbl are rounded oilfield unit conversions.
"""

from __future__ import annotations

from bisect import bisect_right
from dataclasses import dataclass
import math
from typing import TYPE_CHECKING, Literal

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, non_negative, positive

if TYPE_CHECKING:  # pragma: no cover - typing only
    from digitalmodel.well.drilling.dual_gradient import DualGradientScreen

__all__ = [
    "SCREENING_BASIS",
    "PPG_TO_PSI_PER_FT",
    "ANNULAR_CAPACITY_DIVISOR",
    "CasingPressureProfile",
    "CasingSection",
    "SeatSelection",
    "select_casing_seats",
    "InfluxAboveShoeRefused",
    "KickTolerance",
    "kick_tolerance",
    "BottomUpSeat",
    "TopDownSeat",
    "SeatComparison",
    "compare_seat_methods",
]

SCREENING_BASIS = (
    "Screening basis (issue #3842, maintainer desk 19 Dec 2026): bottom-up "
    "seat selection and static kick tolerance, vertical well, single influx "
    "bubble at the bit, no gas expansion or temperature effects. Not an "
    "operational casing programme or well-control approval."
)

# Unit basis: NIST SP 811 (2008), Appendix B.8, inch, foot and US gallon.
# Rounded oilfield unit conversions (12/231 psi/ft per lb/gal; 4*231*42/(12*pi)).
PPG_TO_PSI_PER_FT = 0.052
ANNULAR_CAPACITY_DIVISOR = 1029.4


def _basis(value: str, name: str) -> None:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must state a nonblank basis")


# --------------------------------------------------------------------------
# Item 1: profile input
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class CasingPressureProfile:
    """Piecewise-linear pore/fracture EMW on common, increasing TVD knots.

    At least two knots and an explicit basis are required. No extrapolation is
    allowed. Checking fracture >= pore at every common knot also checks every
    point between knots, since their difference is linear there.
    """

    depths_ft: tuple[float, ...]
    pore_ppg: tuple[float, ...]
    fracture_ppg: tuple[float, ...]
    basis: str

    def __post_init__(self) -> None:
        """Copy sequences and reject ambiguous or nonphysical profiles."""
        # Keep the validated floats. Subtracting decreasing unsigned knots wraps.
        for name, validate in (("depths_ft", non_negative), ("pore_ppg", positive),
                               ("fracture_ppg", positive)):
            values = tuple(validate(name, v) for v in getattr(self, name))
            object.__setattr__(self, name, values)
        _basis(self.basis, "profile basis")
        if len(self.depths_ft) < 2 or not (
            len(self.depths_ft) == len(self.pore_ppg) == len(self.fracture_ppg)
        ):
            raise ValueError("profile requires at least two matching knots")
        if any(b <= a for a, b in zip(self.depths_ft, self.depths_ft[1:])):
            raise ValueError("profile depths must be strictly increasing")
        for pore, fracture in zip(self.pore_ppg, self.fracture_ppg):
            if fracture < pore:
                raise ValueError("fracture EMW must not be below pore EMW")

    def _at(self, depth_ft: float, values: tuple[float, ...]) -> float:
        depth_ft = non_negative("interpolation depth", depth_ft)
        if not self.depths_ft[0] <= depth_ft <= self.depths_ft[-1]:
            raise ValueError("depth is outside the profile; extrapolation refused")
        i = min(bisect_right(self.depths_ft, depth_ft) - 1, len(values) - 2)
        fraction = (depth_ft - self.depths_ft[i]) / (
            self.depths_ft[i + 1] - self.depths_ft[i]
        )
        return values[i] + fraction * (values[i + 1] - values[i])

    def pore_at(self, depth_ft: float) -> float:
        """Interpolate pore EMW, ppg, at a TVD within the profile."""
        return self._at(depth_ft, self.pore_ppg)

    def fracture_at(self, depth_ft: float) -> float:
        """Interpolate fracture EMW, ppg, at a TVD within the profile."""
        return self._at(depth_ft, self.fracture_ppg)


# --------------------------------------------------------------------------
# Item 2: bottom-up selection
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class CasingSection:
    """One bottom-up interval, with its shoe criterion and bottom mud weight.

    ``criterion`` is ``"fracture_gradient"`` when the shoe is where the
    fracture EMW first holds ``required_fracture_ppg`` down to the bottom, and
    ``"profile_top"`` for the terminal interval: the whole profile above the
    bottom holds the requirement, so the upper boundary is not a selected seat
    and shallower strings are set by other criteria.
    """

    shoe_ft: float
    bottom_ft: float
    mud_weight_ppg: float
    required_fracture_ppg: float
    fracture_at_shoe_ppg: float
    criterion: Literal["fracture_gradient", "profile_top"]


@dataclass(frozen=True)
class SeatSelection:
    """Sections in deepest-first order and the retained design basis."""

    profile: CasingPressureProfile
    td_ft: float
    trip_margin_ppg: float
    kick_margin_ppg: float
    trip_margin_basis: str
    kick_margin_basis: str
    sections: tuple[CasingSection, ...]
    screening_basis: str = SCREENING_BASIS

    @property
    def seat_depths_ft(self) -> tuple[float, ...]:
        """Selected shoes only, deepest first, excluding the terminal top."""
        return tuple(s.shoe_ft for s in self.sections
                     if s.criterion == "fracture_gradient")


def _shallowest_shoe(
    profile: CasingPressureProfile, bottom: float, required: float,
) -> float:
    # Walk upward over the exact linear segments. The first knot below the
    # threshold bounds the deepest upward crossing, including fracture troughs.
    deeper = bottom
    deeper_fg = profile.fracture_at(bottom)
    if deeper_fg < required:
        raise ValueError("required fracture EMW exceeds fracture EMW at bottom")
    for depth in reversed(profile.depths_ft):
        if depth >= bottom:
            continue
        fracture = profile.fracture_at(depth)
        if fracture < required:
            return depth + (required - fracture) * (deeper - depth) / (
                deeper_fg - fracture
            )
        deeper, deeper_fg = depth, fracture
    return profile.depths_ft[0]


def select_casing_seats(
    profile: CasingPressureProfile,
    *,
    td_ft: float,
    trip_margin_ppg: float,
    kick_margin_ppg: float,
    trip_margin_basis: str,
    kick_margin_basis: str,
    max_sections: int = 100,
) -> SeatSelection:
    """Select the shallowest shoe holding MW + kick margin to each bottom.

    MW is pore(bottom) + trip margin. The full fracture suffix must satisfy the
    threshold, including internal troughs. Selection stops when that suffix
    reaches the profile top. A bottom window that cannot hold the required
    weight, a zero-length interval, or an interval losing any stated trip margin
    at a pore peak raises ValueError rather than returning a feasible programme.
    ``max_sections`` is a computational limit for profiles that approach a
    fixed depth without reaching the top; it is not an engineering criterion.
    """
    td_ft = positive("TD", td_ft)
    if not profile.depths_ft[0] < td_ft <= profile.depths_ft[-1]:
        raise ValueError("TD must be deeper than the profile top and within its range")
    trip_margin_ppg = non_negative("trip margin", trip_margin_ppg)
    kick_margin_ppg = non_negative("kick margin", kick_margin_ppg)
    _basis(trip_margin_basis, "trip margin basis")
    _basis(kick_margin_basis, "kick margin basis")
    if type(max_sections) is not int or max_sections <= 0:
        raise ValueError("max_sections must be a positive integer")
    bottom = td_ft
    sections: list[CasingSection] = []
    while True:
        if len(sections) >= max_sections:
            raise ValueError("selection exceeds max_sections; profile may not converge")
        mud = profile.pore_at(bottom) + trip_margin_ppg
        required = mud + kick_margin_ppg
        shoe = _shallowest_shoe(profile, bottom, required)
        if bottom - shoe <= 1e-8:
            raise ValueError("selection cannot make upward progress")
        if any(shoe <= d <= bottom and profile.pore_at(d) + trip_margin_ppg > mud
               for d in profile.depths_ft) or (
                   profile.pore_at(shoe) + trip_margin_ppg > mud
               ):
            raise ValueError(
                "bottom-based mud weight cannot retain trip margin at a pore peak"
            )
        criterion: Literal["fracture_gradient", "profile_top"] = (
            "profile_top" if shoe == profile.depths_ft[0] else "fracture_gradient"
        )
        sections.append(CasingSection(
            shoe, bottom, mud, required, profile.fracture_at(shoe), criterion,
        ))
        if criterion == "profile_top":
            break
        bottom = shoe
    return SeatSelection(
        profile, td_ft, trip_margin_ppg, kick_margin_ppg,
        trip_margin_basis, kick_margin_basis, tuple(sections),
    )


# --------------------------------------------------------------------------
# Item 3: kick tolerance per section
# --------------------------------------------------------------------------


class InfluxAboveShoeRefused(ValueError):
    """The influx height limit reaches the shoe; no volume limit is reported.

    Once the influx fills the open section the static shut-in shoe pressure is
    constant, so this model has no finite volume at which the shoe breaks
    down. Reporting the capped open-hole volume would understate tolerance;
    adding casing capacity above the shoe would report a limit that does not
    exist. Attributes give the evidence for the refusal.
    """

    def __init__(
        self,
        *,
        formula_height_ft: float,
        open_section_ft: float,
        shoe_pressure_filled_psi: float,
        shoe_fracture_pressure_psi: float,
    ) -> None:
        self.formula_height_ft = formula_height_ft
        self.open_section_ft = open_section_ft
        self.shoe_pressure_filled_psi = shoe_pressure_filled_psi
        self.shoe_fracture_pressure_psi = shoe_fracture_pressure_psi
        self.margin_filled_psi = shoe_fracture_pressure_psi - shoe_pressure_filled_psi
        super().__init__(
            f"influx height limit {formula_height_ft:.1f} ft reaches the shoe "
            f"(open section {open_section_ft:.1f} ft); with the open section "
            f"full of influx the shoe pressure is {shoe_pressure_filled_psi:.1f} "
            f"psi against {shoe_fracture_pressure_psi:.1f} psi fracture pressure "
            f"and stays constant with further volume, so the static shoe "
            f"criterion gives no volume limit; the case is refused (a limit "
            f"needs a surface or casing pressure criterion, not in this screen)"
        )


_KickStatus = Literal[
    "no tolerance", "below required fracture EMW", "below minimum volume", "meets minimum volume"
]


@dataclass(frozen=True)
class KickTolerance:
    """Static single-bubble capacity checked against shoe and volume limits."""

    section: CasingSection
    influx_density_ppg: float
    hole_diameter_in: float
    pipe_diameter_in: float
    design_kick_intensity_ppg: float
    minimum_volume_bbl: float
    influx_density_basis: str
    kick_intensity_basis: str
    minimum_volume_basis: str
    shoe_margin_psi: float
    zero_volume_kick_intensity_ppg: float
    annular_capacity_bbl_ft: float
    influx_height_ft: float
    volume_bbl: float
    status: _KickStatus
    passes: bool
    screening_basis: str = SCREENING_BASIS


def kick_tolerance(
    section: CasingSection,
    *,
    influx_density_ppg: float,
    hole_diameter_in: float,
    pipe_diameter_in: float,
    design_kick_intensity_ppg: float,
    minimum_volume_bbl: float,
    influx_density_basis: str,
    kick_intensity_basis: str,
    minimum_volume_basis: str,
) -> KickTolerance:
    """Check one selected section with a single influx bubble at the bit.

    KI is the excess formation EMW over the section MW, not over pore EMW.
    Each limit comparison uses :func:`within_limit` (1e-9 relative, #6387).
    Influx density at or within rounding of MW is refused. KI at or within
    rounding of KI_0, or above it, gives "no tolerance", even at zero minimum
    volume. A height at, or within rounding of, the open-section length raises
    :class:`InfluxAboveShoeRefused` (see the module docstring).
    The fracture requirement must be at least MW. A shoe below that
    requirement fails the screen even if the calculated volume meets the
    minimum. An overweight column retains its signed deficit and always
    gives "no tolerance".
    Use validated floats throughout to avoid integer wraparound. Refuse
    unrepresentable pressure, height, capacity or volume.
    """
    if section.criterion != "fracture_gradient":
        raise ValueError("kick tolerance requires a selected casing seat")
    shoe = non_negative("shoe depth", section.shoe_ft)
    bottom = positive("bottom depth", section.bottom_ft)
    if shoe >= bottom:
        raise ValueError("shoe must be shallower than section bottom")
    mud = positive("mud weight", section.mud_weight_ppg)
    fracture = positive("shoe fracture EMW", section.fracture_at_shoe_ppg)
    required = positive("required fracture EMW", section.required_fracture_ppg)
    if required < mud:
        raise ValueError("required fracture EMW must be at least mud weight")
    influx_density_ppg = non_negative("influx density", influx_density_ppg)
    if within_limit(mud, influx_density_ppg):
        raise ValueError("influx density must be below mud weight")
    hole_diameter_in = positive("hole diameter", hole_diameter_in)
    pipe_diameter_in = positive("pipe diameter", pipe_diameter_in)
    if pipe_diameter_in >= hole_diameter_in:
        raise ValueError("hole diameter must exceed pipe diameter")
    design_kick_intensity_ppg = non_negative("design kick intensity", design_kick_intensity_ppg)
    minimum_volume_bbl = non_negative("minimum acceptable volume", minimum_volume_bbl)
    _basis(influx_density_basis, "influx density basis")
    _basis(kick_intensity_basis, "kick intensity basis")
    _basis(minimum_volume_basis, "minimum volume basis")
    margin = finite("shoe margin", shoe * (fracture - mud))
    demand = finite("kick demand", bottom * design_kick_intensity_ppg)
    # KI at KI_0 to rounding (#6387): margin <= demand by within_limit, no height.
    if within_limit(margin, demand):
        height = 0.0
    else:
        height = positive("influx height", (margin - demand) / (mud - influx_density_ppg))
    length = bottom - shoe
    if within_limit(length, height):
        formation = PPG_TO_PSI_PER_FT * bottom * (mud + design_kick_intensity_ppg)
        filled = formation - PPG_TO_PSI_PER_FT * influx_density_ppg * length
        raise InfluxAboveShoeRefused(
            formula_height_ft=height,
            open_section_ft=length,
            shoe_pressure_filled_psi=finite("filled shoe pressure", filled),
            shoe_fracture_pressure_psi=finite(
                "shoe fracture pressure", PPG_TO_PSI_PER_FT * fracture * shoe
            ),
        )
    try:
        capacity = (hole_diameter_in ** 2 - pipe_diameter_in ** 2) / (
            ANNULAR_CAPACITY_DIVISOR
        )
        volume = height * capacity
    except OverflowError as exc:
        raise ValueError("annular capacity is not finite") from exc
    positive("annular capacity", capacity)
    if height > 0:
        positive("influx volume", volume)
    status: _KickStatus
    if height == 0.0:
        status = "no tolerance"
    elif not within_limit(required, fracture):
        status = "below required fracture EMW"
    elif not within_limit(minimum_volume_bbl, volume):
        status = "below minimum volume"
    else:
        status = "meets minimum volume"
    passes = status == "meets minimum volume"
    return KickTolerance(
        section, influx_density_ppg, hole_diameter_in, pipe_diameter_in,
        design_kick_intensity_ppg, minimum_volume_bbl, influx_density_basis,
        kick_intensity_basis, minimum_volume_basis,
        PPG_TO_PSI_PER_FT * margin, margin / bottom,
        capacity, height, volume, status, passes,
    )


# --------------------------------------------------------------------------
# Side-by-side report: top-down (DualGradientScreen) against bottom-up
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class BottomUpSeat:
    """One bottom-up seat (shallowest first) and the criterion that set it."""

    seat_ft: float
    section_bottom_ft: float
    mud_weight_ppg: float
    criterion: str
    reason: str


_TopDownCriterion = Literal[
    "td", "pore_side", "fracture_side", "window_closed", "interval_infeasible",
]


@dataclass(frozen=True)
class TopDownSeat:
    """One top-down seat (shallowest first) and the criterion that set it.

    ``criterion`` is ``"td"`` (section reaches TD), ``"pore_side"`` (pore EMW
    plus overbalance at the next grid depth exceeds the lowest fracture limit
    of the open section), ``"fracture_side"`` (the fracture limit at the next
    grid depth is below the section mud weight), ``"window_closed"`` (no
    weight fits at a particular depth), or ``"interval_infeasible"`` (open
    local windows have no common weight across the section).
    """

    seat_ft: float
    section_top_ft: float
    mud_weight_ppg: float
    criterion: _TopDownCriterion
    reason: str


@dataclass(frozen=True)
class SeatComparison:
    """Top-down and bottom-up seats for one profile, with difference reasons."""

    bottom_up: tuple[BottomUpSeat, ...]
    top_down: tuple[TopDownSeat, ...]
    step_ft: float
    differences: tuple[str, ...]
    screening_basis: str = SCREENING_BASIS


def _bottom_up_rows(selection: SeatSelection) -> tuple[BottomUpSeat, ...]:
    rows = []
    for s in reversed(selection.sections):
        if s.criterion == "profile_top":
            reason = (
                f"FG holds MW + kick margin = {s.required_fracture_ppg:.2f} ppg "
                f"from {s.bottom_ft:,.0f} ft up to the profile top; shallower "
                f"strings are set by other criteria"
            )
            rows.append(BottomUpSeat(
                s.shoe_ft, s.bottom_ft, s.mud_weight_ppg, "profile_top", reason,
            ))
            continue
        reason = (
            f"shallowest depth with FG >= MW {s.mud_weight_ppg:.2f} + kick margin "
            f"{selection.kick_margin_ppg:.2f} = {s.required_fracture_ppg:.2f} ppg "
            f"down to {s.bottom_ft:,.0f} ft"
        )
        rows.append(BottomUpSeat(
            s.shoe_ft, s.bottom_ft, s.mud_weight_ppg, "fracture_gradient", reason,
        ))
    return tuple(rows)


def _top_down_rows(
    screen: DualGradientScreen, step_ft: float,
) -> tuple[TopDownSeat, ...]:
    """Explain conventional seats for a validated screen and positive finite step (ft)."""
    step_ft = positive("grid step", step_ft)
    design = screen.casing_design("conventional", step_ft=step_ft)
    # Same grid as casing_design; the screen does not expose it publicly.
    grid = screen._open_hole_grid(step_ft)
    rows = []
    start = 0
    for seat, mud in zip(design.seat_depths_ft, design.section_mud_weights_ppg):
        j = grid.index(seat)
        # casing_design also holds each later weight at the shoe above it.
        section = grid[start - 1 if rows else start: j + 1]
        bounds = [screen.mud_weight_bounds("conventional", d) for d in section]
        max_lo, pore_depth = max((b[0], d) for b, d in zip(bounds, section))
        min_hi, weakest = min((b[1], d) for b, d in zip(bounds, section))
        criterion: _TopDownCriterion
        if not within_limit(max_lo, min_hi):
            closed = next((d for d, (lo, hi) in zip(section, bounds)
                           if not within_limit(lo, hi)), None)
            if closed is None:
                criterion = "interval_infeasible"
                failure = "no single mud weight spans the interval"
            else:
                criterion = "window_closed"
                failure = f"no mud weight fits at {closed:,.0f} ft"
            reason = (
                f"{failure} because pore + overbalance of {max_lo:.2f} ppg "
                f"at {pore_depth:,.0f} ft exceeds the fracture limit of "
                f"{min_hi:.2f} ppg at {weakest:,.0f} ft"
            )
        elif j == len(grid) - 1:
            criterion = "td"
            reason = f"open section from {grid[start]:,.0f} ft reaches TD"
        else:
            nxt = grid[j + 1]
            lo_n, hi_n = screen.mud_weight_bounds("conventional", nxt)
            if lo_n > min_hi:
                criterion = "pore_side"
                reason = (
                    f"pore + overbalance at next grid depth {nxt:,.0f} ft "
                    f"({lo_n:.2f} ppg) exceeds the lowest fracture limit "
                    f"(FG - margin) of the open section, {min_hi:.2f} ppg at "
                    f"{weakest:,.0f} ft"
                )
            else:
                criterion = "fracture_side"
                reason = (
                    f"fracture limit (FG - margin) at next grid depth "
                    f"{nxt:,.0f} ft ({hi_n:.2f} ppg) is below the section mud "
                    f"weight {max_lo:.2f} ppg"
                )
        rows.append(TopDownSeat(seat, grid[start], mud, criterion, reason))
        start = j + 1
    return tuple(rows)


def _differences(
    bottom_up: tuple[BottomUpSeat, ...],
    top_down: tuple[TopDownSeat, ...],
    td_ft: float,
    step_ft: float,
) -> tuple[str, ...]:
    """Compare generated seat rows at a positive finite TD and grid step (ft).

    A failed top-down interval is diagnostic only. Report its cause before
    comparing seat counts or locations, which require complete programmes.
    """
    td_ft = positive("TD", td_ft)
    step_ft = positive("grid step", step_ft)
    for rows, kind in ((bottom_up, BottomUpSeat), (top_down, TopDownSeat)):
        if not isinstance(rows, tuple) or not all(isinstance(r, kind) for r in rows):
            raise TypeError(f"expected a tuple of {kind.__name__} rows")
    for row in top_down:
        if row.criterion in ("interval_infeasible", "window_closed"):
            return (f"top-down design is infeasible ({row.reason})",)
    bu = [r.seat_ft for r in bottom_up if r.criterion == "fracture_gradient"]
    td_seats = [r for r in top_down if r.criterion in ("pore_side", "fracture_side")]
    notes: list[str] = []
    if len(bu) != len(td_seats):
        notes.append(
            f"seat count above TD differs: top-down {len(td_seats)}, bottom-up "
            f"{len(bu)}; top-down counts every section from the first grid depth "
            f"below the mud line, bottom-up stops where the profile above holds "
            f"the requirement and leaves shallower strings to other criteria"
        )
    for row in td_seats:
        near = [d for d in bu if abs(d - row.seat_ft) <= step_ft]
        if near:
            continue
        nearest = min(bu, key=lambda d: abs(d - row.seat_ft)) if bu else None
        bu_text = (
            f"the nearest bottom-up seat is {nearest:,.0f} ft" if nearest is not None
            else "bottom-up sets no seat"
        )
        notes.append(
            f"top-down seat {row.seat_ft:,.0f} ft has no bottom-up seat within one "
            f"grid step ({step_ft:,.0f} ft): top-down extends the section down "
            f"from {row.section_top_ft:,.0f} ft until {row.reason}; {bu_text}"
        )
    for row in bottom_up:
        if row.criterion != "fracture_gradient":
            continue
        if any(abs(r.seat_ft - row.seat_ft) <= step_ft for r in td_seats):
            continue
        notes.append(
            f"bottom-up seat {row.seat_ft:,.0f} ft has no top-down seat within one "
            f"grid step: bottom-up works up from {row.section_bottom_ft:,.0f} ft "
            f"and stops at the {row.reason}"
        )
    if not notes:
        notes.append(
            f"seats agree within one grid step ({step_ft:,.0f} ft) apart from the "
            f"top-down string at TD ({td_ft:,.0f} ft)"
        )
    return tuple(notes)


def compare_seat_methods(
    selection: SeatSelection,
    screen: DualGradientScreen,
    *,
    step_ft: float,
) -> SeatComparison:
    """Report top-down and bottom-up seats for the same profile and margins.

    The top-down seats come from ``screen.casing_design("conventional",
    step_ft)``. The comparison is refused (ValueError) unless both methods use
    the same profile knots, TD and margins: the screen's ``kick_margin_ppg``
    (overbalance above pore) shall equal the bottom-up trip margin, and its
    ``fracture_margin_ppg`` shall equal the bottom-up kick margin. The profile
    top shall be the screen's mud line, where the top-down grid begins.
    """
    step_ft = positive("grid step", step_ft)
    if step_ft < math.ulp(selection.td_ft):
        raise ValueError("grid step is too small to advance reliably to TD")
    window = screen.window
    profile = selection.profile
    same_profile = (
        tuple(window.depths_ft) == profile.depths_ft
        and tuple(window.pore_emw_ppg) == profile.pore_ppg
        and tuple(window.fracture_emw_ppg) == profile.fracture_ppg
    )
    if not same_profile:
        raise ValueError("top-down window and bottom-up profile differ; comparison refused")
    if profile.depths_ft[0] != screen.mud_line_depth_ft:
        raise ValueError("profile top must equal the screen mud line; comparison refused")
    if selection.td_ft != window.td_ft:
        raise ValueError("bottom-up TD must equal the window TD; comparison refused")
    if not (
        math.isclose(screen.kick_margin_ppg, selection.trip_margin_ppg)
        and math.isclose(screen.fracture_margin_ppg, selection.kick_margin_ppg)
    ):
        raise ValueError(
            "margins differ between methods (screen kick margin vs trip margin, "
            "screen fracture margin vs kick margin); comparison refused"
        )
    bottom_up = _bottom_up_rows(selection)
    top_down = _top_down_rows(screen, step_ft)
    return SeatComparison(
        bottom_up, top_down, step_ft,
        _differences(bottom_up, top_down, selection.td_ft, step_ft),
    )
