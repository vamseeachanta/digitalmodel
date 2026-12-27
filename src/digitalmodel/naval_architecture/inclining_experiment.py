"""Reduce a small-angle inclining experiment and lightweight survey.

USCG NVIC 17-91 §§4-5 identifies ASTM F1321 as the stability test guide.
Here the theory follows F1321-21 §§5.1-5.5, Eq. (1) and Fig. 3.
See also OpenNAOE, Hydrostatics and Stability, ch. 10, Eqs. (10.5)-(10.8)
https://opennaoe.org/books/hydrostatics-stability/ch10/

Use tonnes, metres, x forward from AP and z above moulded baseline. Positive
transverse movements and indicated heel are to starboard. Assumes constant
displacement, KM and free surfaces during transverse shifts. Review the raw
readings, plot and survey before using results. A fit check alone cannot
establish that the test meets the guide or an authority's requirements.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass
from statistics import linear_regression
from typing import TYPE_CHECKING

from digitalmodel.common.limits import within_limit

from .hydrostatics import gm_from_inclining_experiment
from .vessel_stability_screening import RHO_SEAWATER_T_M3, HydrostaticTable, WeightItem

if TYPE_CHECKING:
    from matplotlib.figure import Figure


def _positive(**values: float) -> None:
    for name, value in values.items():
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive")


@dataclass(frozen=True)
class Shift:
    """Increment since the last observation, measured centre to centre."""

    weight_t: float
    distance_m: float


@dataclass(frozen=True)
class Pendulum:
    """Signed excursion at the batten from a fixed zero, F1321-21 §5.4."""

    length_m: float
    deflection_m: float

    @property
    def tangent(self) -> float:
        _positive(length_m=self.length_m)
        return self.deflection_m / self.length_m


@dataclass(frozen=True)
class UTube:
    """Full signed level difference across the legs, IS Code 2008 Annex 1 §2.5.3.

    Use the change in starboard minus port levels from the same reference
    throughout. A single leg's excursion alone is insufficient.
    """

    spacing_m: float
    level_difference_m: float

    @property
    def tangent(self) -> float:
        _positive(spacing_m=self.spacing_m)
        return self.level_difference_m / self.spacing_m


@dataclass(frozen=True)
class Observation:
    """All moves since the last reading and settled readings from fixed zeros.

    Start with empty shifts for an observed initial zero. Include returns to
    zero by moving the weights back with opposite signed distances.
    """

    shifts: tuple[Shift, ...]
    readings: tuple[Pendulum | UTube, ...]


@dataclass(frozen=True)
class IncliningFit:
    """One point per instrument reading, in acquisition order."""

    moments_t_m: tuple[float, ...]
    tangents: tuple[float, ...]
    slope_per_t_m: float
    intercept: float
    slope_stderr_per_t_m: float
    residuals: tuple[float, ...]
    r_squared: float
    min_r_squared: float
    max_heel_deg: float

    @property
    def passed(self) -> bool:
        """Screen linearity, both directions and the caller's absolute heel limit."""
        tol = 1e-12 * max(map(abs, self.moments_t_m))
        return (
            within_limit(self.min_r_squared, self.r_squared)
            and not within_limit(-tol, min(self.moments_t_m))
            and not within_limit(max(self.moments_t_m), tol)
            and within_limit(max(map(abs, self.tangents)),
                             math.tan(math.radians(self.max_heel_deg)))
        )


def fit_inclining(
    observations: Sequence[Observation],
    *,
    max_heel_deg: float,
    min_r_squared: float = 0.99,
) -> IncliningFit:
    """Fit tan(heel) against cumulative moment with a free intercept.

    USCG MSC, SS El Faro Stability and Structures (2017), Appendix A,
    Eqs. (A-10)-(A-13), Tables A-1 and A-2. Ordinary least squares gives
    each reading equal weight. The default R² screen is an adjustable
    diagnostic chosen here, not a regulatory acceptance criterion.

    max_heel_deg is the caller-selected maximum absolute observed heel,
    including initial list, in degrees (strictly between 0 and 90). It has
    no default; select it for the test's small-angle assumptions and the
    applicable requirements. Passing these diagnostics does not establish
    compliance with the guide or an authority's requirements.
    """
    _positive(max_heel_deg=max_heel_deg)
    if max_heel_deg >= 90:
        raise ValueError("max_heel_deg must be less than 90 degrees")
    if not 0 <= min_r_squared <= 1:
        raise ValueError("min_r_squared must be between 0 and 1")
    if len(observations) < 3:
        raise ValueError("at least three observations required for a fit check")
    moments, tangents = [], []
    moment = 0.0
    for observation in observations:
        for shift in observation.shifts:
            _positive(weight_t=shift.weight_t)
            moment += shift.weight_t * shift.distance_m
        if not observation.readings or not math.isfinite(moment):
            raise ValueError("each observation needs readings and a finite moment")
        for reading in observation.readings:
            tangent = reading.tangent
            if not math.isfinite(tangent):
                raise ValueError("heel tangent must be finite")
            moments.append(moment)
            tangents.append(tangent)

    if min(moments) == max(moments):
        raise ValueError("inclining moments must vary")
    slope, intercept = linear_regression(moments, tangents)
    if not math.isfinite(slope) or slope <= 0:
        raise ValueError(
            "slope must be finite and positive; "
            "check that positive shifts and readings are both to starboard"
        )
    residuals = tuple(y - (intercept + slope * x) for x, y in zip(moments, tangents))
    n = len(moments)
    mean_x, mean_y = math.fsum(moments) / n, math.fsum(tangents) / n
    sxx = math.fsum((x - mean_x) ** 2 for x in moments)
    syy = math.fsum((y - mean_y) ** 2 for y in tangents)
    sse = math.fsum(e * e for e in residuals)
    return IncliningFit(
        tuple(moments),
        tuple(tangents),
        slope,
        intercept,
        math.sqrt(sse / ((n - 2) * sxx)),
        residuals,
        1 - sse / syy,
        min_r_squared,
        max_heel_deg,
    )


def plot_inclining(fit: IncliningFit) -> Figure:
    """Plot readings and best-fit line (F1321-21 Fig. 3). Save with fig.savefig()."""
    from matplotlib.figure import Figure

    fig = Figure(figsize=(7, 6), layout="constrained")
    ax, residual_ax = fig.subplots(2, height_ratios=(2.5, 1))
    ax.scatter(
        fit.moments_t_m,
        fit.tangents,
        facecolors="none",
        edgecolors="#006b75",
        label="Observed",
        zorder=3,
    )
    ends = (min(fit.moments_t_m), max(fit.moments_t_m))
    ax.plot(
        ends,
        [fit.intercept + fit.slope_per_t_m * x for x in ends],
        color="#ba4a17",
        label=f"Least squares (R² = {fit.r_squared:.5f})",
    )
    status = "passed" if fit.passed else "review required"
    ax.set(
        title=f"Inclining experiment — fit check {status}",
        xlabel="Cumulative transverse moment (t·m)",
        ylabel="tan(heel)",
    )
    ax.grid(alpha=0.25)
    ax.legend()

    # Repeated moments overlap on the main plot. Keep every instrument visible.
    residual_ax.axhline(0, color="#ba4a17", linewidth=1)
    residual_ax.scatter(
        range(1, len(fit.residuals) + 1), fit.residuals, color="#006b75", s=20, zorder=3
    )
    residual_ax.set(xlabel="Reading number (in test order)", ylabel="Tangent residual")
    residual_ax.locator_params(axis="x", integer=True, nbins=10)
    residual_ax.ticklabel_format(axis="y", style="sci", scilimits=(-3, 3))
    if max(map(abs, fit.residuals)) < 1e-12:
        residual_ax.set_ylim(-1e-5, 1e-5)
    residual_ax.grid(axis="y", alpha=0.25)
    return fig


@dataclass(frozen=True)
class DraftPair:
    """Port and starboard drafts corrected to the same station and baseline."""

    port_m: float
    starboard_m: float

    def __post_init__(self) -> None:
        _positive(port_m=self.port_m, starboard_m=self.starboard_m)

    @property
    def mean_m(self) -> float:
        return (self.port_m + self.starboard_m) / 2


@dataclass(frozen=True)
class DraftSurvey:
    """Moulded drafts at the perpendiculars, optional midship check and dock density."""

    lbp_m: float
    aft: DraftPair
    forward: DraftPair
    water_density_t_m3: float
    midship: DraftPair | None = None

    @property
    def trim_m(self) -> float:
        """Positive by the stern, as in vessel_stability_screening."""
        return self.aft.mean_m - self.forward.mean_m

    @property
    def mean_draft_m(self) -> float:
        return (self.aft.mean_m + self.forward.mean_m) / 2

    @property
    def midship_deviation_m(self) -> float | None:
        """Positive for sag. Check against reading precision before reduction."""
        if self.midship is None:
            return None
        return self.midship.mean_m - self.mean_draft_m


@dataclass(frozen=True)
class TrimmedHydrostatics:
    """Hull properties supplied at the surveyed waterline, including trim."""

    volume_m3: float
    km_m: float
    lcb_m: float
    kb_m: float


@dataclass(frozen=True)
class Relocation:
    """Item as found aboard and its final lightship coordinates."""

    item: WeightItem
    to_vcg_m: float
    to_lcg_m: float


@dataclass(frozen=True)
class ShipCondition:
    """Mass and actual (solid) centres of gravity."""

    displacement_t: float
    vcg_m: float
    lcg_m: float


@dataclass(frozen=True)
class IncliningResult:
    as_inclined: ShipCondition
    lightship: ShipCondition
    km_m: float
    gm_fluid_m: float
    fsc_m: float
    fit: IncliningFit

    @property
    def status(self) -> str:
        """"pass" when the fit screen passes and lightship KG > 0, else "not_evaluated"."""
        usable = self.fit.passed and self.lightship.vcg_m > 0.0
        return "pass" if usable else "not_evaluated"


def _table_condition(
    drafts: DraftSurvey, table: HydrostaticTable, table_density_t_m3: float
) -> tuple[float, float, float]:
    """First-order straight-keel reduction, OpenNAOE Example 10.3 (b)-(e)."""
    _positive(table_density_t_m3=table_density_t_m3)
    draft = drafts.mean_draft_m
    if drafts.trim_m:
        lcf = table.at_draft(draft).lcf_m
        if lcf is None or not 0 <= lcf <= drafts.lbp_m:
            raise ValueError("trim requires LCF measured forward from AP")
        draft = drafts.aft.mean_m - drafts.trim_m * lcf / drafts.lbp_m
    props = table.at_draft(draft)
    lcg = props.lcb_m
    if lcg is None or not math.isfinite(lcg):
        raise ValueError("finite LCB required")
    if drafts.trim_m:
        mct = props.mct_t_m_per_cm
        if mct is None:
            raise ValueError("trim requires MCT per cm")
        _positive(mct=mct)
        # MCT and displacement must refer to the same density here.
        lcg -= 100 * drafts.trim_m * mct / props.displacement_t
    displacement = props.displacement_t * drafts.water_density_t_m3 / table_density_t_m3
    return displacement, props.km_m, lcg


def _lightship(
    ship: ShipCondition,
    add: Sequence[WeightItem],
    deduct: Sequence[WeightItem],
    relocate: Sequence[Relocation],
) -> ShipCondition:
    """Apply signed first moments about AP and baseline, OpenNAOE Eq. (10.8)."""
    if not (add or deduct or relocate):
        return ship
    mass = ship.displacement_t
    vertical = mass * ship.vcg_m
    longitudinal = mass * ship.lcg_m
    for sign, items in ((-1, deduct), (1, add)):
        for item in items:
            mass += sign * item.weight_t
            vertical += sign * item.weight_t * item.vcg_m
            longitudinal += sign * item.weight_t * item.lcg_m
        _positive(remaining_mass_t=mass)
    for move in relocate:
        if not (math.isfinite(move.to_vcg_m) and math.isfinite(move.to_lcg_m)):
            raise ValueError("relocation coordinates must be finite")
        item = move.item
        vertical += item.weight_t * (move.to_vcg_m - item.vcg_m)
        longitudinal += item.weight_t * (move.to_lcg_m - item.lcg_m)
    return ShipCondition(mass, vertical / mass, longitudinal / mass)


def reduce_inclining(
    drafts: DraftSurvey,
    hydrostatics: HydrostaticTable | TrimmedHydrostatics,
    observations: Sequence[Observation],
    *,
    max_heel_deg: float,
    table_density_t_m3: float = RHO_SEAWATER_T_M3,
    retained_fsm_t_m: float = 0.0,
    add: Sequence[WeightItem] = (),
    deduct: Sequence[WeightItem] = (),
    relocate: Sequence[Relocation] = (),
    min_r_squared: float = 0.99,
) -> IncliningResult:
    """Reduce to lightship per ASTM F1321-21 §§5.2-5.5 and OpenNAOE §10.5.

    Prefer volume, KM, LCB and KB evaluated at the measured waterline.
    An even-keel HydrostaticTable instead uses the small-trim approximation
    at LCF, without a trim correction to KM. Check midship_deviation_m for
    hog/sag before using a straight-keel table (OpenNAOE §10.3.3).

    Include test weights and all other temporary loads in deduct. Supply
    slack tank moments on deducted or relocated WeightItems and include
    only other as-tested slack tanks in retained_fsm_t_m. Added items were
    absent during the test. Supply max_heel_deg explicitly as for
    fit_inclining, and use the lightship only when result.status is "pass".
    """
    _positive(lbp_m=drafts.lbp_m, water_density_t_m3=drafts.water_density_t_m3)
    if not math.isfinite(retained_fsm_t_m) or retained_fsm_t_m < 0:
        raise ValueError("retained_fsm_t_m must be finite and nonnegative")
    fit = fit_inclining(
        observations, max_heel_deg=max_heel_deg, min_r_squared=min_r_squared
    )
    if isinstance(hydrostatics, HydrostaticTable):
        displacement, km, lcg = _table_condition(
            drafts, hydrostatics, table_density_t_m3
        )
    else:
        _positive(volume_m3=hydrostatics.volume_m3, km_m=hydrostatics.km_m)
        if not (math.isfinite(hydrostatics.lcb_m) and math.isfinite(hydrostatics.kb_m)):
            raise ValueError("finite LCB and KB required")
        if hydrostatics.km_m <= hydrostatics.kb_m:
            raise ValueError("KM must exceed KB for positive waterplane inertia")
        displacement = hydrostatics.volume_m3 * drafts.water_density_t_m3
        km = hydrostatics.km_m
        lcg = hydrostatics.lcb_m

    # The fitted change in tangent per unit moment is independent of list.
    # The scalar GM relation is homogeneous in any consistent mass/length units.
    gm = gm_from_inclining_experiment(1.0, 1.0, displacement, fit.slope_per_t_m)
    deduct, relocate = tuple(deduct), tuple(relocate)
    fsm = retained_fsm_t_m + sum(w.fsm_t_m for w in deduct)
    fsm += sum(move.item.fsm_t_m for move in relocate)
    fsc = fsm / displacement
    kg = km - gm - fsc
    if isinstance(hydrostatics, TrimmedHydrostatics):
        # G and B share a vertical normal to the surveyed waterline.
        lcg += (kg - hydrostatics.kb_m) * drafts.trim_m / drafts.lbp_m

    ship = ShipCondition(displacement, kg, lcg)
    return IncliningResult(
        ship, _lightship(ship, add, deduct, relocate), km, gm, fsc, fit
    )
