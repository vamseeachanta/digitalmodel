"""Static excursion stress along the arc for one SLWR buoyancy layout (SCREEN).

Maps a :class:`BuoyancyLayout` onto the existing fixed-buoyancy excursion
kernel (``riser_configuration_screen.static.lazy_wave_offsets``) and returns a
:class:`CandidateResponse` for ``rank_buoyancy_candidates``.

Assumptions, all stated on the result source:
- the module uplift is smeared uniformly from the first module start to the
  last module end (gaps included), so the net weight there is
  w - total uplift / buoyed length;
- arc length is measured from the hang-off; the bare tail on the seabed is
  frictionless and straight;
- stress [MPa] at a station is effective tension / steel area plus
  E * curvature * OD / 2 on the fibre in tension at the sag bend, with the
  catenary curvature w * H / T**2 (negative over the buoyed section). Pressure
  end-cap terms, wall stress from pressure and any dynamic response are not
  included. The catenary has no bending stiffness, so curvature steps from
  w / H to zero at touchdown and touchdown-zone ranges include that step.
  This is the SCREEN proxy; it is not a fatigue stress.
"""

from __future__ import annotations

import math
from dataclasses import MISSING, dataclass, replace
from typing import Mapping

import numpy as np
import pandas as pd
from scipy.optimize import least_squares

from digitalmodel.common import validate
from digitalmodel.riser_configuration_screen.static import (
    CLOSURE_M,
    _buoyancy_lengths,
    _lazy,
    lazy_wave_offsets,
)
from digitalmodel.riser_fatigue.buoyancy_screening import (
    BuoyancyLayout,
    CandidateResponse,
    ConstraintLimits,
    ExcursionResponse,
    ScreeningResult,
    SpectralBasis,
    rank_buoyancy_candidates,
)
from digitalmodel.parametric.atlas import Atlas

_RISER_KEYS = ("water_depth_m", "submerged_weight_n_m", "grounded_length_m",
               "hangoff_angle_deg")
_ASSUMPTIONS = ("static lazy_wave_offsets kernel; smeared module uplift; "
                "effective tension / steel area + E*k*OD/2; SCREEN only")


def _check(check, name, value):
    try:
        return check(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(str(exc)) from exc


@dataclass(frozen=True)
class RiserSection:
    """Steel pipe section: OD [m], wall [m], Young's modulus [Pa].

    Accepted input: finite positive reals with wall < OD / 2.
    """

    outer_diameter_m: float
    wall_thickness_m: float
    youngs_modulus_Pa: float

    def __post_init__(self):
        for name in ("outer_diameter_m", "wall_thickness_m", "youngs_modulus_Pa"):
            object.__setattr__(self, name, _check(validate.positive, name, getattr(self, name)))
        if self.wall_thickness_m * 2 >= self.outer_diameter_m:
            raise ValueError("wall_thickness_m must be less than outer_diameter_m / 2")

    @property
    def area_m2(self) -> float:
        inner = self.outer_diameter_m - 2 * self.wall_thickness_m
        return math.pi / 4 * (self.outer_diameter_m**2 - inner**2)


def _clearances(values, offsets):
    if values is None:
        return dict.fromkeys(offsets)
    if not isinstance(values, Mapping) or set(values) != set(offsets):
        raise ValueError("interference clearance needs exactly the offset names")
    return {k: _check(validate.finite, f"interference clearance {k}", v)
            for k, v in values.items()}


def _offset(name, value):
    if isinstance(value, dict):
        if set(value) != {"x_m", "y_m"}:
            raise ValueError(f"offset {name} needs exactly x_m and y_m")
        return {k: _check(validate.finite, f"{name}.{k}", v) for k, v in value.items()}
    return _check(validate.finite, f"offset {name}", value)


def _fit(riser, factor, start, buoyed):
    """Sag and hog fractions whose static shape holds the layout's buoyed span."""
    depth = riser["water_depth_m"]
    data = {**riser, "buoyancy_factor": factor}
    angle = riser["hangoff_angle_deg"]

    def residual(values):
        actual = _buoyancy_lengths(_lazy(data, [angle, *values]))
        return [(actual[0] - start) / depth, (actual[1] - buoyed) / depth]

    try:
        fit = least_squares(residual, [0.1 * depth, 0.3 * depth],
                            bounds=([0.001, 0.001], [depth - 0.001, depth]),
                            xtol=1e-12, ftol=1e-12, gtol=1e-12)
        closed = fit.success and max(abs(v) * depth for v in residual(fit.x)) <= CLOSURE_M
    except ValueError as exc:
        raise ValueError(f"layout has no static lazy-wave shape: {exc}") from exc
    if not closed:
        raise ValueError("layout has no static lazy-wave shape at this hang-off angle")
    sag, rise = fit.x
    return {**data, "sag_fraction": sag / depth, "hog_fraction": (sag + rise) / depth}


def _stress(arc, row, weight, factor, section):
    """Station stress [MPa] from the row's H and the segment weights."""
    horizontal = row["horizontal_tension_n"]
    start, buoyed = row["buoyed_start_m"], row["buoyed_length_m"]
    suspended = row["suspended_length_m"]
    ends = np.array([start, start + buoyed, suspended])
    weights = np.array([weight, weight * (1 - factor), weight])
    lengths = np.diff(np.concatenate(([0.0], ends)))
    # V(s) = weight of the suspended riser below s, so V = 0 at touchdown.
    below = np.clip(ends[None, :] - np.maximum(arc[:, None], ends[None, :] - lengths), 0, None)
    vertical = (below * weights).sum(axis=1)
    # A station on a segment end belongs to the upper segment.
    segment = np.minimum(np.searchsorted(ends, arc, side="left"), 2)
    curvature = np.where(arc <= suspended, weights[segment] * horizontal
                         / (horizontal**2 + vertical**2), 0.0)
    tension = np.hypot(horizontal, vertical)
    bending = section.youngs_modulus_Pa * curvature * section.outer_diameter_m / 2
    return tuple(map(float, (tension / section.area_m2 + bending) / 1e6))


def _shared(riser, offsets, section, station_spacing_m, touchdown_margin_m, source):
    """Validated inputs that every layout of one screen shares."""
    if not isinstance(source, str) or not source.strip():
        raise ValueError("source must describe the input basis")
    if not isinstance(riser, Mapping) or set(_RISER_KEYS) - set(riser):
        raise ValueError(f"riser needs {', '.join(_RISER_KEYS)}")
    riser = {k: _check(validate.positive, k, riser[k]) for k in _RISER_KEYS}
    # The lazy-wave solver needs a hang-off angle strictly between 0 and 90 deg.
    riser["hangoff_angle_deg"] = _check(
        lambda name, value: validate.in_range(name, value, 0.0, 90.0, low_inclusive=False,
                                              high_inclusive=False),
        "hangoff_angle_deg", riser["hangoff_angle_deg"])
    if not isinstance(offsets, Mapping) or not {"near", "far", "cross"} <= set(offsets):
        raise ValueError("offsets need near, far and cross excursions")
    if any(not isinstance(k, str) or not k.strip() for k in offsets):
        raise ValueError("offset names must be nonempty strings")
    offsets = {k: _offset(k, v) for k, v in offsets.items()}
    if not isinstance(section, RiserSection):
        raise ValueError("section must be a RiserSection")
    step = _check(validate.positive, "station_spacing_m", station_spacing_m)
    margin = _check(validate.non_negative, "touchdown_margin_m", touchdown_margin_m)
    return riser, offsets, section, step, margin, source


def _solve(layout, riser, offsets, section, step, margin, source, clearance):
    """One layout's response from validated shared inputs; ValueError if none exists."""
    weight = riser["submerged_weight_n_m"]
    buoyed = layout.end_m - layout.buoyancy_start_m
    factor = layout.total_net_buoyancy_N / (weight * buoyed)
    if factor <= 1 or math.isclose(factor, 1.0, rel_tol=1e-9):
        raise ValueError("module uplift does not exceed the riser weight it carries")
    data = _fit(riser, factor, layout.buoyancy_start_m, buoyed)
    rows = lazy_wave_offsets(data, list(offsets.values()))
    total = rows[0]["suspended_length_m"] + rows[0]["grounded_length_m"]
    count = total / step
    count = round(count) if math.isclose(count, round(count), rel_tol=1e-9) else math.ceil(count)
    arc = np.linspace(0.0, total, max(count, 1) + 1)
    # Resolve the curvature jump on a common grid, even if every
    # excursion touches down inside one regular station interval.
    touchdowns = np.array([r["suspended_length_m"] for r in rows])
    arc = np.unique(np.concatenate((arc, touchdowns, np.nextafter(touchdowns, 0),
                                    np.nextafter(touchdowns, total))))
    excursions = tuple(
        ExcursionResponse(name, _stress(arc, row, weight, factor, section),
                          row["top_tension_n"], row["sag_radius_m"], row["hog_radius_m"],
                          row["hog_clearance_m"], clearance[name])
        for name, row in zip(offsets, rows)
    )
    return CandidateResponse(
        layout, tuple(map(float, arc)),
        (max(0.0, min(touchdowns) - margin), min(total, max(touchdowns) + margin)),
        excursions, f"{source}; {_ASSUMPTIONS}",
    )


def static_excursion_response(
    layout: BuoyancyLayout,
    riser: dict,
    offsets: dict,
    section: RiserSection,
    station_spacing_m: float,
    touchdown_margin_m: float,
    source: str,
    interference_clearance_m: Mapping[str, float] | None = None,
) -> CandidateResponse:
    """SCREEN-tier excursion stress and constraint metrics for one layout.

    Accepted input: ``layout`` a BuoyancyLayout and ``section`` a
    RiserSection. ``riser`` holds water_depth_m, submerged_weight_n_m and
    grounded_length_m, each finite and positive, and hangoff_angle_deg (mean
    position) finite and strictly between 0 and 90. ``offsets`` maps nonempty
    string excursion names, which shall include near, far and cross, to a
    finite radial span change [m] or an {x_m, y_m} pair of finite reals.
    ``source`` is a nonempty string. Every number is checked with
    digitalmodel.common.validate, so booleans, NaN, None, complex, time and
    masked values and text are refused.
    station_spacing_m is finite positive (the grid spacing is at most this,
    and equals it when it divides the length within rel 1e-9);
    touchdown_margin_m is finite nonnegative and widens the touchdown range
    over all excursions on both sides. Interference clearance is not computed
    here: interference_clearance_m, when given, maps every offset name (and no
    other) to the caller's minimum clearance [m] for that excursion, finite and
    signed (negative is overlap). Without it the clearance stays None and
    ranked rows report it NOT_EVALUATED.

    Raises:
        ValueError: malformed input, insufficient buoyancy, or no static shape.
    """
    if not isinstance(layout, BuoyancyLayout):
        raise ValueError("layout must be a BuoyancyLayout")
    shared = _shared(riser, offsets, section, station_spacing_m, touchdown_margin_m, source)
    return _solve(layout, *shared, _clearances(interference_clearance_m, shared[1]))


def screen_buoyancy_atlas(
    atlas: Atlas,
    riser: dict,
    offsets: dict,
    section: RiserSection,
    station_spacing_m: float,
    touchdown_margin_m: float,
    limits: ConstraintLimits,
    source: str,
    interference_clearance_m: Mapping[str, Mapping[str, float]],
    spectral_basis: SpectralBasis | None = None,
) -> ScreeningResult:
    """Build every atlas node's static response and rank them (SCREEN only).

    Accepted input: as for static_excursion_response, plus
    interference_clearance_m mapping atlas case_id to that node's
    per-excursion clearances; a node left out keeps clearance NOT_EVALUATED
    and stays unranked. ``atlas`` is an Atlas whose grid has unique nonempty
    string case_id values and every required BuoyancyLayout column;
    ``limits`` is ConstraintLimits and ``spectral_basis`` a SpectralBasis or
    None. The shared inputs (riser, offsets, section, spacing, margin, source),
    the grid, each node's layout and each clearance mapping are checked first;
    a malformed one raises ValueError for the whole atlas. With them valid,
    any ValueError from a node's own static solve (insufficient uplift, no
    static shape, an excursion that does not converge or close, an exhausted
    tail) keeps that node in the result, unranked, with the refusal as its
    only reason.
    """
    shared = _shared(riser, offsets, section, station_spacing_m, touchdown_margin_m, source)
    if not isinstance(atlas, Atlas):
        raise ValueError("atlas must be an Atlas")
    if not isinstance(limits, ConstraintLimits):
        raise ValueError("limits must be ConstraintLimits")
    if spectral_basis is not None and not isinstance(spectral_basis, SpectralBasis):
        raise ValueError("spectral_basis must be a SpectralBasis or None")
    if not isinstance(atlas.grid, pd.DataFrame):
        raise ValueError("atlas grid must be a DataFrame")
    if not atlas.grid.columns.is_unique:
        raise ValueError("atlas grid contains duplicate column labels")
    records = atlas.grid.to_dict("records")
    ids = [r.get("case_id") for r in records]
    if not records or any(not isinstance(i, str) or not i.strip() for i in ids):
        raise ValueError("atlas must contain nonempty string case_id values")
    if len(ids) != len(set(ids)):
        raise ValueError("atlas case_id values must be unique")
    fields = BuoyancyLayout.__dataclass_fields__.values()
    missing = [f.name for f in fields if f.default is MISSING and f.name not in atlas.grid]
    if missing:
        raise ValueError(f"atlas grid lacks layout columns {', '.join(missing)}")
    if not isinstance(interference_clearance_m, Mapping) or set(
        interference_clearance_m
    ) - set(ids):
        raise ValueError("interference clearance keys must be atlas case_id values")
    responses, refused = {}, {}
    for record in records:
        case_id = record["case_id"]
        # A malformed layout or clearance is a caller error, as in rank_buoyancy_candidates.
        layout = BuoyancyLayout(
            **{k: record[k] for k in BuoyancyLayout.__dataclass_fields__ if k in record}
        )
        clearance = _clearances(interference_clearance_m.get(case_id), shared[1])
        try:
            responses[case_id] = _solve(layout, *shared, clearance)
        except ValueError as exc:  # inputs are valid, so this node has no static response
            refused[case_id] = f"Static response not built: {exc}"
    result = rank_buoyancy_candidates(atlas, responses, limits, spectral_basis)
    rows = tuple(
        replace(c, reasons=(refused[c.case_id],)) if c.case_id in refused else c
        for c in result.candidates
    )
    return replace(result, candidates=rows)
