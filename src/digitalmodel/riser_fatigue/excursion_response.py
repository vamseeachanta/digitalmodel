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
from dataclasses import dataclass

import numpy as np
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
    ExcursionResponse,
)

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


def static_excursion_response(
    layout: BuoyancyLayout,
    riser: dict,
    offsets: dict,
    section: RiserSection,
    station_spacing_m: float,
    touchdown_margin_m: float,
    source: str,
) -> CandidateResponse:
    """SCREEN-tier excursion stress and constraint metrics for one layout.

    Accepted input: ``riser`` holds water_depth_m, submerged_weight_n_m,
    grounded_length_m and hangoff_angle_deg (mean position), each finite and
    positive. ``offsets`` maps excursion names, which shall include near, far
    and cross, to a finite radial span change [m] or an {x_m, y_m} pair.
    station_spacing_m is finite positive (the grid spacing is at most this,
    and equals it when it divides the length within rel 1e-9);
    touchdown_margin_m is finite nonnegative and widens the touchdown range
    over all excursions on both sides. Interference clearance is not computed
    and stays None, so ranked rows report it NOT_EVALUATED.

    Raises:
        ValueError: malformed input, insufficient buoyancy, or no static shape.
    """
    if not isinstance(source, str) or not source.strip():
        raise ValueError("source must describe the input basis")
    if not isinstance(riser, dict) or set(_RISER_KEYS) - set(riser):
        raise ValueError(f"riser needs {', '.join(_RISER_KEYS)}")
    riser = {k: _check(validate.positive, k, riser[k]) for k in _RISER_KEYS}
    if not isinstance(offsets, dict) or not {"near", "far", "cross"} <= set(offsets):
        raise ValueError("offsets need near, far and cross excursions")
    offsets = {str(k): _offset(k, v) for k, v in offsets.items()}
    step = _check(validate.positive, "station_spacing_m", station_spacing_m)
    margin = _check(validate.non_negative, "touchdown_margin_m", touchdown_margin_m)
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
    touchdowns = [r["suspended_length_m"] for r in rows]
    excursions = tuple(
        ExcursionResponse(name, _stress(arc, row, weight, factor, section),
                          row["top_tension_n"], row["sag_radius_m"], row["hog_radius_m"],
                          row["hog_clearance_m"], None)
        for name, row in zip(offsets, rows)
    )
    return CandidateResponse(
        layout, tuple(map(float, arc)),
        (max(0.0, min(touchdowns) - margin), min(total, max(touchdowns) + margin)),
        excursions, f"{source}; {_ASSUMPTIONS}",
    )
