"""Dense synthetic monohulls with analytic sections and volume-calibrated ends.

Coordinates are metres, x is forward from AP, and z is upward from the keel.
See docs/domains/hull_library/parametric-form.md for the SAC feasibility contract.
"""

from dataclasses import dataclass
from itertools import product

import numpy as np
from pydantic import BaseModel, ConfigDict, Field, model_validator
from scipy.integrate import simpson, trapezoid

from digitalmodel.common.validate import non_negative_values, positive

from .parametric_form_ends import end_curve, end_parameters, solve_sac
from .parametric_hull import ParametricRange
from .profile_schema import HullProfile, HullStation, HullType


class MonohullFormParameters(BaseModel):
    """Underwater form targets; box and Wigley are explicit analytic controls."""

    model_config = ConfigDict(frozen=True, extra="forbid", allow_inf_nan=False)
    length_bp: float = Field(gt=0)
    beam: float = Field(gt=0)
    draft: float = Field(gt=0)
    depth: float = Field(gt=0)
    cb: float = Field(default=0.7, ge=0.35, le=1)
    lcb_fraction: float = Field(default=0, gt=-0.5, lt=0.5)
    parallel_midbody_fraction: float = Field(default=0.4, ge=0, le=0.8)
    bilge_radius_fraction: float = Field(default=0.2, ge=0, le=1)
    deadrise_deg: float = Field(default=0, ge=0, le=30)
    flare_deg: float = Field(default=0, ge=-15, le=30)
    bow_fullness: float = Field(default=2, ge=1, le=4)
    stern_fullness: float = Field(default=2, ge=1, le=4)
    entrance_angle_deg: float | None = Field(default=None, ge=5, le=60)
    run_angle_deg: float | None = Field(default=None, ge=5, le=60)
    transom_fraction: float = Field(default=0, ge=0, le=0.95)
    n_stations: int = Field(default=41, ge=9)
    n_waterlines: int = Field(default=21, ge=5)
    box: bool = False
    wigley: bool = False

    @model_validator(mode="after")
    def _resolve_end_angles(self):
        for name, fullness in (
            ("entrance_angle_deg", self.bow_fullness),
            ("run_angle_deg", self.stern_fullness),
        ):
            slope = (
                2 * self.beam / self.length_bp
                if self.wigley
                else fullness
                * self.beam
                / ((1 - self.parallel_midbody_fraction) * self.length_bp)
            )
            default = float(np.rad2deg(np.arctan(slope)))
            supplied = getattr(self, name)
            if self.wigley:
                if not 5 <= default <= 60 or (
                    supplied is not None and not np.isclose(supplied, default)
                ):
                    raise ValueError(
                        "wigley end angle must equal atan(2*beam/length_bp) within 5..60 degrees"
                    )
            else:
                default = float(np.clip(default, 5, 60))
            if supplied is None:
                object.__setattr__(self, name, default)
                self.__pydantic_fields_set__.discard(name)
        return self

    @model_validator(mode="after")
    def _validate_geometry(self):
        if self.depth < self.draft:
            raise ValueError("depth must be at least draft")
        for name in ("n_stations", "n_waterlines"):
            if getattr(self, name) % 2 != 1:
                raise ValueError(f"{name} must be odd")
        if self.box or self.wigley:
            expected = 1 if self.box else 4 / 9
            if self.box and self.wigley or not np.isclose(self.cb, expected):
                raise ValueError("box/wigley requires its analytic cb target")
            if any(
                (
                    self.bilge_radius_fraction,
                    self.deadrise_deg,
                    self.flare_deg,
                    self.lcb_fraction,
                    self.transom_fraction,
                )
            ):
                raise ValueError(
                    "box/wigley requires zero section angles, bilge, LCB and transom"
                )
        elif self.cb > 0.95:
            raise ValueError("cb must not exceed 0.95 except for box=True")
        if self.cb > midship_area(self) / (self.beam * self.draft) + 1e-12:
            raise ValueError(
                "cb exceeds cm implied by bilge_radius_fraction/deadrise_deg/flare_deg"
            )
        return self


def _section_geometry(p):
    h, r = p.beam / 2, p.bilge_radius_fraction * p.beam / 2
    m, k = np.tan(np.deg2rad([p.deadrise_deg, p.flare_deg]))
    yc = (h - k * p.draft - r * np.hypot(1, k) + k * r * np.hypot(1, m)) / (1 - k * m)
    zc = m * yc + r * np.hypot(1, m)
    zb, zs = zc - r / np.hypot(1, m), zc - r * k / np.hypot(1, k)
    if zb < -1e-10 or zs > p.draft + 1e-10 or yc + r * m / np.hypot(1, m) < -1e-10:
        raise ValueError(
            "bilge_radius_fraction/deadrise_deg/flare_deg cannot fit beam and draft"
        )
    if max(h, yc + r) > 1.05 * h + 1e-10:
        raise ValueError(
            "flare_deg creates tumblehome wider than profile beam tolerance"
        )
    return r, m, k, yc, zc, max(zb, 0), min(zs, p.draft)


def midship_section(params, z):
    """Closed-form half-breadth: deadrise line, tangent circular bilge, side."""
    p, z = params, np.asarray(z, dtype=float)
    if not np.isfinite(z).all() or np.any((z < 0) | (z > p.draft)):
        raise ValueError("z must be finite and within [0, draft]")
    if p.box:
        return np.full_like(z, p.beam / 2)
    if p.wigley:
        return p.beam / 2 * (1 - (1 - z / p.draft) ** 2)
    r, m, k, yc, zc, zb, zs = _section_geometry(p)
    arc = yc + np.sqrt(np.maximum(0, r * r - (z - zc) ** 2))
    bottom = z / m if m > 0 else np.full_like(z, yc)
    side = p.beam / 2 + k * (z - p.draft)
    return np.where(z < zb, bottom, np.where(z < zs, arc, side))


def midship_area(params):
    """Analytic full section area; a semicircular bilge gives cm=pi/4."""
    p = params
    if p.box or p.wigley:
        return p.beam * p.draft * (1 if p.box else 2 / 3)
    r, m, k, yc, zc, zb, zs = _section_geometry(p)
    area = zb * zb / (2 * m) if m > 0 else 0
    if r:
        u = np.clip(np.array([zb - zc, zs - zc]) / r, -1, 1)
        primitive = r * r / 2 * (u * np.sqrt(np.maximum(0, 1 - u * u)) + np.arcsin(u))
        area += yc * (zs - zb) + primitive[1] - primitive[0]
    area += p.beam / 2 * (p.draft - zs) - k / 2 * (p.draft - zs) ** 2
    return 2 * area


def sectional_area_curve(params, x):
    """Three-segment SAC with finite end slopes and calibrated exact moments."""
    p, x = params, np.asarray(x, dtype=float)
    if not np.isfinite(x).all() or np.any((x < 0) | (x > p.length_bp)):
        raise ValueError("x must be finite and within [0, length_bp]")
    u, area = x / p.length_bp, midship_area(p)
    if p.box:
        return np.full_like(u, area)
    if p.wigley:
        return area * (1 - (2 * u - 1) ** 2)
    cp = p.cb * p.beam * p.draft / area
    run = solve_sac(p, cp)
    coefficients = end_parameters(p, run, cp)
    entrance = 1 - p.parallel_midbody_fraction - run
    aft = p.transom_fraction**2 + (1 - p.transom_fraction**2) * end_curve(
        u / run, coefficients, 0
    )
    fore = end_curve((1 - u) / entrance, coefficients, 1)
    return area * np.where(u < run, aft, np.where(u > 1 - entrance, fore, 1))


def _grid(count, scale, *, stations=False):
    t = np.linspace(0, 1, count)
    cosine = (1 - np.cos(np.pi * t)) / 2
    return scale * (0.25 * t + 0.75 * cosine if stations else cosine)


def station_offsets(params, x):
    """Area-preserving sections with exact pointed tips and finite waterline slopes."""
    p = params
    area = float(sectional_area_curve(p, x))
    z = _grid(p.n_waterlines, p.draft)
    base = midship_section(p, z)
    if p.box or p.wigley:
        y = base * area / midship_area(p)
    else:
        ratio = area / midship_area(p)
        run = solve_sac(p, p.cb * p.beam * p.draft / midship_area(p))
        if x / p.length_bp < run and p.transom_fraction:
            width = np.sqrt(ratio)
            if area < width * p.beam / 2 * (z[-1] - z[-2]):
                raise ValueError("transom_fraction unresolved: increase n_waterlines")
            power = 2 / max(width, 0.005)
            narrow = base * (z / p.draft) ** power
            base_area, narrow_area = simpson(base, x=z), simpson(narrow, x=z)
            blend = (1 - width) * base_area / (base_area - narrow_area)
            y = width * ((1 - blend) * base + blend * narrow)
        else:
            y = base * ratio
        if ratio > 1 - 1e-12:
            y = base
    if np.any(y < -1e-10) or np.max(y) > 1.05 * p.beam / 2 + 1e-10:
        raise ValueError("cb/section blend produces invalid half-breadths")
    return list(zip(z.tolist(), np.maximum(y, 0).tolist()))


@dataclass(frozen=True)
class FormReport:
    """Achieved coefficients from actual offsets; targets are absent for bare profiles."""

    cb: float
    cp: float
    cm: float
    cwp: float
    lcb_fraction: float
    displaced_volume: float
    hydrostatic_volume: float
    targets: dict | None


def _profile_integrals(profile):
    """Linear station integrals of the hull below the design waterline.

    Accepted domain: a validated HullProfile with a positive finite draft and
    at least two stations whose (z, y) offsets are finite and non-negative.
    Each section starts at its lowest offset (its keel): a rising keel adds
    no area below it, and a station whose keel is above the draft is dry
    (zero area and zero waterline breadth).
    """
    draft = positive("profile.draft", profile.draft)
    stations = sorted(profile.stations, key=lambda s: s.x_position)
    x, areas, waterline = [], [], []
    for station in stations:
        offsets = non_negative_values("waterline_offsets", station.waterline_offsets)
        offsets = offsets[np.lexsort((offsets[:, 1], offsets[:, 0]))]
        x.append(non_negative_values("x_position", [station.x_position])[0])
        keel = offsets[0, 0]
        if keel > draft:
            areas.append(0.0)
            waterline.append(0.0)
            continue
        inside = (offsets[:, 0] > keel) & (offsets[:, 0] < draft)
        z = np.unique(np.r_[keel, offsets[inside, 0], draft])
        y = np.interp(z, offsets[:, 0], offsets[:, 1])
        areas.append(2 * trapezoid(y, x=z))
        waterline.append(2 * y[-1])
    volume = float(trapezoid(areas, x=x))
    mid_area = float(np.interp(profile.length_bp / 2, x, areas))
    # Integrate x*A(x) exactly on each linear station interval.
    x, areas = np.asarray(x), np.asarray(areas)
    moment = float(np.sum(np.diff(x) / 6 * (
        (2*x[:-1] + x[1:]) * areas[:-1] + (x[:-1] + 2*x[1:]) * areas[1:]
    )))
    return volume, mid_area, float(trapezoid(waterline, x=x)), moment


def _check_resolution(p, profile):
    from digitalmodel.visualization.design_tools.hull_hydrostatics import (
        HullHydrostatics,
    )

    volume, _, _, moment = _profile_integrals(profile)
    cb = volume / (p.length_bp * p.beam * p.draft)
    lcb = moment / volume / p.length_bp - 0.5
    crosscheck = HullHydrostatics(profile).compute_displaced_volume()
    if (
        abs(cb / p.cb - 1) > 0.005
        or abs(lcb - p.lcb_fraction) > 0.002
        or abs(crosscheck / volume - 1) > 0.01
    ):
        raise ValueError(
            "cb/lcb_fraction or volume unresolved: increase n_stations/n_waterlines"
        )
    # Linear integration of a box can exceed 1 by float round-off only.
    if cb > 1 and np.isclose(cb, 1.0, rtol=1e-12, atol=0):
        cb = 1.0
    return cb


def generate_profile(params, name="parametric_monohull") -> HullProfile:
    """Generate wetted offsets only (0 <= z <= draft), with achieved Cb stored."""
    p = params
    profile = HullProfile(
        name=name,
        hull_type=HullType.SHIP,
        source="parametric_form",
        length_bp=p.length_bp,
        beam=p.beam,
        draft=p.draft,
        depth=p.depth,
        stations=[
            HullStation(
                x_position=float(x), waterline_offsets=station_offsets(p, float(x))
            )
            for x in _grid(p.n_stations, p.length_bp, stations=True)
        ],
    )
    profile.block_coefficient = _check_resolution(p, profile)
    return HullProfile.model_validate(profile.model_dump())


def form_report(profile_or_params) -> FormReport:
    """Integrate linear offsets and station areas and compare with the hydrostatics consumer."""
    from digitalmodel.visualization.design_tools.hull_hydrostatics import (
        HullHydrostatics,
    )

    p = profile_or_params
    targets = p.model_dump() if isinstance(p, MonohullFormParameters) else None
    profile = generate_profile(p) if targets is not None else p
    volume, middle, waterplane, moment = _profile_integrals(profile)
    cb = volume / (profile.length_bp * profile.beam * profile.draft)
    cm = middle / (profile.beam * profile.draft)
    return FormReport(
        cb,
        cb / cm,
        cm,
        waterplane / (profile.length_bp * profile.beam),
        moment / volume / profile.length_bp - 0.5,
        volume,
        HullHydrostatics(profile).compute_displaced_volume(),
        targets,
    )


def _form_combinations(base, ranges):
    unknown = set(ranges) - MonohullFormParameters.model_fields.keys()
    if unknown:
        raise ValueError(f"unknown form parameters: {sorted(unknown)}")
    keys = list(ranges)
    for values in product(*(ranges[key].values() for key in keys)):
        combo = dict(zip(keys, values))
        yield combo, MonohullFormParameters.model_validate(
            base.model_dump(exclude_unset=True) | combo
        )


def sweep_forms(
    base: MonohullFormParameters,
    ranges: dict[str, ParametricRange],
    *,
    screen=False,
    mesh_config=None,
) -> list[dict]:
    """Generate the Cartesian product; unavailable optional screening returns None."""
    from .curvature_screen import hullprod_available, screen_profile

    rows = []
    for combo, params in _form_combinations(base, ranges):
        profile = generate_profile(params)
        report = form_report(profile)
        report = FormReport(**{**report.__dict__, "targets": params.model_dump()})
        signature = (
            screen_profile(profile, mesh_config).signature
            if screen and hullprod_available()
            else None
        )
        rows.append({"parameters": combo, "report": report, "signature": signature})
    return rows
