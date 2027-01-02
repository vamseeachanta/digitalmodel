"""Straight, equal-depth skirts on a rectangular mudmat. Units are m, kN and kPa.

NAVFAC SP-2209-OCN (2012), printed pp. 4-16 to 4-24, 4-26 to 4-32 and
4-52. See docs/domains/geotechnical/mudmat-skirts.md for the assumptions
behind the layered extension, net pressure and sealed-cell moment screen.

All page, equation and worked-example citations in this module are assumed:
the publisher's copy (DTIC ADA556807) refused automated access, so they are
unconfirmed against it and need a check in a browser.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import NamedTuple

import numpy as np

from digitalmodel.common.validate import finite, in_range, non_negative, positive

REFERENCE = "NAVFAC SP-2209-OCN (2012), pp. 4-16–24, 4-26–32, 4-52"
NC = 2 + math.pi


@dataclass(frozen=True)
class Clay:
    """Undrained strength varies linearly from the top of this layer."""

    gamma_sub_kn_m3: float
    su_top_kpa: float
    gradient_kpa_m: float

    def __post_init__(self):
        for field in vars(self):
            object.__setattr__(self, field, non_negative(field, getattr(self, field)))

    def strength(self, depth_m):
        """Strength at a finite, nonnegative depth below the layer top."""
        return self.su_top_kpa + self.gradient_kpa_m * non_negative("depth_m", depth_m)


@dataclass(frozen=True)
class Sand:
    """Drained sand. Supply strength at critical confinement (p. 4-21)."""

    gamma_sub_kn_m3: float
    phi_deg: float
    bare_interface_deg: float
    su_critical_kpa: float

    def __post_init__(self):
        for field in ("gamma_sub_kn_m3", "su_critical_kpa"):
            object.__setattr__(self, field, positive(field, getattr(self, field)))
        phi = in_range("phi_deg", self.phi_deg, 0, 90, low_inclusive=False, high_inclusive=False)
        object.__setattr__(self, "phi_deg", phi)
        delta = in_range("bare_interface_deg", self.bare_interface_deg, 0, phi)
        object.__setattr__(self, "bare_interface_deg", delta)


@dataclass(frozen=True)
class Profile:
    """One or two layers. The bottom layer continues below the skirt tips.

    Optional gross compression limits for the respective bearing planes
    must account for the project load combination and underlying strata.
    """

    top: Clay | Sand
    interface_m: float | None = None
    lower: Clay | Sand | None = None
    bare_pressure_limit_kpa: float | None = None
    tip_pressure_limit_kpa: float | None = None

    def __post_init__(self):
        if (self.lower is None) != (self.interface_m is None):
            raise ValueError("supply interface_m and lower together")
        if not isinstance(self.top, (Sand, Clay)) or (
            self.lower is not None and not isinstance(self.lower, (Sand, Clay))
        ):
            raise TypeError("each layer must be Clay or Sand")
        for field in ("interface_m", "bare_pressure_limit_kpa", "tip_pressure_limit_kpa"):
            if getattr(self, field) is not None:
                object.__setattr__(self, field, positive(field, getattr(self, field)))


@dataclass(frozen=True)
class Layout:
    """Outer dimensions. Internal walls normal to each axis are equally spaced."""

    width_b_m: float
    length_l_m: float
    target_m: float
    thickness_m: float
    internal_normal_b: int
    internal_normal_l: int

    def __post_init__(self):
        for field in ("width_b_m", "length_l_m", "target_m", "thickness_m"):
            object.__setattr__(self, field, positive(field, getattr(self, field)))
        if not self.target_m < self.width_b_m <= self.length_l_m:
            raise ValueError("require target_m < width_b_m <= length_l_m")
        for field, span in (("internal_normal_b", self.width_b_m), ("internal_normal_l", self.length_l_m)):
            n = getattr(self, field)
            # non_negative refuses bool, NumPy bool, timedelta and non-numeric values.
            count = non_negative("internal wall counts", n)
            if not isinstance(n, (int, np.integer)) or not count.is_integer():
                raise ValueError("internal wall counts must be nonnegative integers")
            n = int(count)
            object.__setattr__(self, field, n)
            if (n + 2) * self.thickness_m >= span:
                raise ValueError("thickness_m leaves no clear cell width")

    @property
    def clear_area_m2(self):
        return (self.width_b_m - (self.internal_normal_b + 2) * self.thickness_m) * (
            self.length_l_m - (self.internal_normal_l + 2) * self.thickness_m
        )

    @property
    def tip_area_m2(self):
        # Add one set of crossing walls only over the remaining clear width.
        b, length, t = self.width_b_m, self.length_l_m, self.thickness_m
        nb, nl = self.internal_normal_b, self.internal_normal_l
        return t * (2 * (b + length - 2 * t) + nb * (length - 2 * t) + nl * (b - (nb + 2) * t))

    @property
    def wall_perimeter_m(self):
        # Exterior plus the perimeter of every clear opening.
        b, length, t = self.width_b_m, self.length_l_m, self.thickness_m
        nb, nl = self.internal_normal_b, self.internal_normal_l
        return 2 * (b + length + (nl + 1) * (b - (nb + 2) * t) + (nb + 1) * (length - (nl + 2) * t))


@dataclass(frozen=True)
class Load:
    """One in-plane load at mudline, excluding plug weight. Positive H adds H*d to M."""

    vertical_kn: float
    horizontal_kn: float
    moment_knm: float

    def __post_init__(self):
        object.__setattr__(self, "vertical_kn", positive("vertical_kn", self.vertical_kn))
        for field in ("horizontal_kn", "moment_knm"):
            object.__setattr__(self, field, finite(field, getattr(self, field)))


class _Actions(NamedTuple):
    layer: Clay | Sand
    local_depth_m: float
    surcharge_kpa: float
    wall_kn_m: float
    passive_kn_m: float
    net_kn_m: float


def _actions(profile: Profile, z: float, below=False) -> _Actions:
    """Integrate stresses exactly within each layer. 'below' selects the lower one-sided tip."""
    parts = [(profile.top, z)]
    cut = profile.interface_m
    if cut is not None and (z > cut or (below and z == cut)):
        parts = [(profile.top, cut), (profile.lower, z - cut)]
    stress = wall = passive = net = 0.0
    for soil, h in parts:
        end = stress + soil.gamma_sub_kn_m3 * h
        integral = h * (stress + end) / 2
        if isinstance(soil, Clay):
            shear = h * soil.strength(h / 2)
            wall += shear  # undisturbed, sensitivity unity for installation, p. 4-32
            passive += integral + 2 * shear
            net += 2 * shear  # one-sided cohesive increment, Eq. 4-32
        else:
            kp = math.tan(math.radians(45 + soil.phi_deg / 2)) ** 2
            wall += integral * math.tan(math.radians(soil.phi_deg))
            passive += kp * integral
            net += (kp - 1 / kp) * integral
        stress = end
    return _Actions(soil, h, stress, wall, passive, net)


def _tip_pressure(layout: Layout, z: float, actions: _Actions) -> float:
    """NAVFAC Eqs. 4-15 to 4-28, 4-30, long narrow footing as on p. 4-52."""
    t = layout.thickness_m
    ratio = t**2 / layout.tip_area_m2
    angle = math.atan(z / t)
    nc_kc = (NC + ratio) * (1 + 2 * angle / NC)
    soil = actions.layer
    stress = actions.surcharge_kpa
    if isinstance(soil, Clay):
        # Local-layer strip approximation. Average over 0.7 strip widths below toe.
        return stress + nc_kc * soil.strength(actions.local_depth_m + 0.35 * t)
    phi = math.radians(soil.phi_deg)
    tangent = math.tan(phi)
    try:
        nq = finite(
            "Nq for phi_deg", math.exp(math.pi * tangent) * math.tan(math.pi / 4 + phi / 2) ** 2
        )
    except OverflowError as exc:
        raise ValueError("phi_deg produces an unrepresentable bearing factor") from exc
    ng = 2 * (1 + nq) * tangent * math.tan(math.pi / 4 + phi / 5)
    kq = (1 + ratio * tangent) * (1 + 2 * (1 - math.sin(phi)) ** 2 * angle * tangent)
    kg = 1 - 0.4 * ratio
    friction = stress * (nq * kq - 1) + soil.gamma_sub_kn_m3 * t / 2 * ng * kg
    # Eliminate D_t from Eqs. 4-24 to 4-27, including the finite z -> 0 limit.
    scale = soil.su_critical_kpa * nc_kc / (math.pi / 2)
    return stress + scale * math.atan(friction / scale)


def installation(layout: Layout, profile: Profile, submerged_weight_kn: float, depths_m=()) -> dict:
    """First self-weight stop and peak extra force through target, independent of sample grid.

    Each continuous branch is non-decreasing. Include both limits at an
    interface, even when a stiff upper layer overlies a weaker material.
    Required pressure assumes a seal over all clear cells and unchanged resistance.
    """
    weight = non_negative("submerged_weight_kn", submerged_weight_kn)
    target = layout.target_m
    samples = {in_range("depths_m", z, 0, target) for z in depths_m}
    bounds = [0.0, target]
    if profile.interface_m is not None and profile.interface_m < target:
        bounds.insert(1, profile.interface_m)

    def point(z, below):
        actions = _actions(profile, z, below)
        wall = layout.wall_perimeter_m * actions.wall_kn_m
        tip = layout.tip_area_m2 * _tip_pressure(layout, z, actions)
        return dict(
            depth_m=z,
            layer="lower" if below else "top",
            wall_kn=wall,
            tip_kn=tip,
            resistance_kn=finite("resistance_kn", wall + tip),
        )

    curve = []
    stop = target
    for i, (start, end) in enumerate(zip(bounds, bounds[1:])):
        below = i > 0
        points = {start, end} | {z for z in samples if start < z < end}
        if stop == target and point(end, below)["resistance_kn"] > weight:
            lo, hi = start, end
            if point(start, below)["resistance_kn"] <= weight:
                for _ in range(60):
                    mid = (lo + hi) / 2
                    if point(mid, below)["resistance_kn"] > weight:
                        hi = mid
                    else:
                        lo = mid
            stop = lo
            points.add(stop)
        curve.extend(point(z, below) for z in sorted(points))
    peak = max(curve, key=lambda row: row["resistance_kn"])
    extra = max(0.0, peak["resistance_kn"] - weight)
    return dict(
        curve=curve,
        self_weight_m=stop,
        reaches_target=extra == 0,
        peak_depth_m=peak["depth_m"],
        peak_kn=peak["resistance_kn"],
        extra_weight_kn=extra,
        required_suction_kpa=extra / layout.clear_area_m2,
    )


def _ratio(demand, capacity):
    if capacity > 0:
        return abs(demand) / capacity
    return math.inf if demand else 0.0


def overturning(
    span_m: float,
    cross_m: float,
    normal_kn: float,
    moment_knm: float,
    pressure_limit_kpa: float | None = None,
) -> dict:
    """Linear first lift and reduced-area bearing after lift (pp. 4-15–16).

    Normal force includes any sustained clamping. A geometric pivot bound
    alone cannot establish the moment carried with partial contact.
    """
    span = positive("span_m", span_m)
    cross = positive("cross_m", cross_m)
    normal = positive("normal_kn", normal_kn)
    moment = abs(finite("moment_knm", moment_knm))
    lift = normal * span / 6
    pivot = normal * span / 2
    full = lift
    carried = None
    if pressure_limit_kpa is not None:
        pressure = positive("pressure_limit_kpa", pressure_limit_kpa)
        full = min(lift, max(0.0, (pressure * cross * span - normal) * span / 6))
        required = normal / (pressure * cross)
        carried = max(0.0, normal * (span - required) / 2)
    return dict(
        demand_knm=moment,
        first_lift_knm=lift,
        pivot_bound_knm=pivot,
        without_uplift_knm=full,
        allowing_uplift_knm=carried,
        edge_lifts=moment > lift,
        eccentricity_m=moment / normal,
        kern_m=span / 6,
    )


def _keys(span, cross, depth, internal, actions, horizontal):
    """NAVFAC pp. 4-30–32, Eqs. 4-40 to 4-43. H is the total design demand."""
    passive = cross * actions.passive_kn_m
    spacing = span / (internal + 1)
    minimum = depth * (1 if isinstance(actions.layer, Clay) else 2)
    required = _ratio(horizontal, passive)
    enough = required <= internal + 1
    return dict(
        spacing_m=spacing,
        minimum_spacing_m=minimum,
        passive_per_key_kn=passive,
        required_keys=1 + math.ceil(required) if math.isfinite(required) else None,
        provided_keys=internal + 2,
        close_enough=enough,
        # A relative tolerance keeps span / (n + 1) == depth on the floor.
        block_established=enough
        and (spacing >= minimum or math.isclose(spacing, minimum, rel_tol=1e-9)),
    )


def sliding(
    *,
    span_m: float,
    cross_m: float,
    depth_m: float,
    profile: Profile,
    internal_normal: int,
    normal_kn: float,
    horizontal_kn: float,
    plug_kn: float = 0.0,
) -> dict:
    """Pure translation on the full area.

    Domain: span_m, cross_m and normal_kn finite and positive; depth_m and
    plug_kn finite and nonnegative; horizontal_kn finite; internal_normal a
    nonnegative integer (Python or NumPy), zero when depth_m is zero; profile
    a Profile. normal_kn excludes the enclosed soil weight plug_kn. Sand friction
    counts plug_kn only when internal walls normal to the load act as shear
    keys; perimeter-only skirts get no plug credit.

    At depth zero this is the bare mudmat model at zero moment. At depth the
    block value is conditional on the key check at the supplied design demand.
    With an interface at or below the tips, a second plane on the top of the
    lower layer is also checked (block depth interface_m, same friction normal
    force, no credit for soil between tips and interface). The weaker plane
    governs. The key check, with its floor at the tip depth, must pass for
    each tip material; it is not applied below the tips or to a bare mat.
    """
    span = positive("span_m", span_m)
    cross = positive("cross_m", cross_m)
    depth = non_negative("depth_m", depth_m)
    normal = positive("normal_kn", normal_kn)
    plug = non_negative("plug_kn", plug_kn)
    horizontal = finite("horizontal_kn", horizontal_kn)
    count = non_negative("internal_normal", internal_normal)
    if not isinstance(internal_normal, (int, np.integer)) or not count.is_integer() or (
        not depth and count
    ):
        raise ValueError("internal_normal must be a nonnegative integer and zero for a bare mat")
    if not isinstance(profile, Profile):
        raise TypeError("profile must be a Profile")
    internal = int(count)
    friction_normal = normal + (plug if internal else 0.0)
    sides = [(depth, False)]
    cut = profile.interface_m
    if cut is not None and cut >= depth:
        sides.append((cut, True))
    planes = []
    for z, below in sides:
        a = _actions(profile, z, below)
        # Keys end at the tips: check them on the tip planes only, never bare.
        keys = _keys(span, cross, z, internal, a, horizontal) if depth and z == depth else None
        if isinstance(a.layer, Clay):
            base = span * cross * a.layer.strength(a.local_depth_m)
        else:
            angle = a.layer.phi_deg if z else a.layer.bare_interface_deg
            base = friction_normal * math.tan(math.radians(angle))
        planes.append((base + cross * a.net_kn_m, below, base, cross * a.net_kn_m, keys, z))
    total, below, base, side, keys, plane_depth = min(planes, key=lambda plane: plane[0])
    keys = keys or planes[0][4]
    failed = [plane[4] for plane in planes if plane[4] and not plane[4]["block_established"]]
    if failed:
        keys = failed[0]
    return dict(
        base_shear_kn=base,
        net_skirt_kn=side,
        block_sliding_kn=total,
        sliding_plane="lower" if below else "top",
        sliding_plane_depth_m=plane_depth,
        keys=keys,
        sliding_kn=total if not keys or keys["block_established"] else None,
    )


def _direction(span, cross, load, profile, layout, internal, suction, allow_uplift):
    depth = layout.target_m if layout else 0.0
    plug = _actions(profile, depth).surcharge_kpa * layout.clear_area_m2 if layout else 0.0
    normal = load.vertical_kn + plug
    slide = sliding(
        span_m=span,
        cross_m=cross,
        depth_m=depth,
        profile=profile,
        internal_normal=internal if layout else 0,
        normal_kn=load.vertical_kn,
        horizontal_kn=load.horizontal_kn,
        plug_kn=plug,
    )
    keys = slide["keys"]
    pressure = profile.tip_pressure_limit_kpa if layout else profile.bare_pressure_limit_kpa
    clamp = suction * layout.clear_area_m2 if layout else 0.0
    moment = overturning(
        span, cross, normal + clamp, load.moment_knm + load.horizontal_kn * depth, pressure
    )
    sliding_ratio = _ratio(load.horizontal_kn, slide["block_sliding_kn"])
    limit = moment["allowing_uplift_knm" if allow_uplift else "without_uplift_knm"]
    modes = {"sliding": sliding_ratio}
    if allow_uplift and limit is not None:
        modes["overturning"] = _ratio(moment["demand_knm"], limit)
    elif not allow_uplift:
        modes["edge uplift"] = _ratio(moment["demand_knm"], moment["first_lift_knm"])
    if pressure is not None:
        peak = normal + clamp
        if not allow_uplift:
            peak += 6 * moment["demand_knm"] / span
        modes["compression"] = peak / (span * cross * pressure)
    governing = max(modes, key=modes.get)
    usage = modes[governing]
    if keys and not keys["block_established"]:
        governing, usage = "soil plug not established", None
    elif limit is None:
        governing, usage = "bearing limit not established", None
    return dict(
        **slide,
        plug_weight_kn=plug,
        suction_force_kn=clamp,
        moment=moment,
        utilisations=modes,
        governing=governing,
        utilisation=usage,
    )


def _governing(directions):
    for name, row in directions.items():
        if row["utilisation"] is None:
            return dict(case=name, mode=row["governing"], utilisation=None)
    name = max(directions, key=lambda k: directions[k]["utilisation"])
    row = directions[name]
    return dict(case=name, mode=row["governing"], utilisation=row["utilisation"])


def _gains(bare, skirted):
    """Capacity changes at the respective bearing planes, conditional on seating."""

    def difference(before, after):
        return None if before is None or after is None else after - before

    gains = {"sliding_kn": difference(bare["sliding_kn"], skirted["sliding_kn"])}
    for key in ("without_uplift_knm", "allowing_uplift_knm"):
        gains[key] = difference(bare["moment"][key], skirted["moment"][key])
    return gains


def skirted_mudmat(
    *,
    layout: Layout,
    low: Profile,
    high: Profile,
    submerged_weight_kn: float,
    along_b: Load,
    along_l: Load,
    depths_m=(),
    short_term_suction_kpa: float = 0.0,
    allow_uplift: bool = False,
) -> dict:
    """Compare bare and fully embedded cases, for independent B and L load cases.

    Supply both soil estimates and any cyclic reductions in their properties.
    Installation weight excludes soil. Operating loads are separate, already
    factored as required. Suction means a sustained, uniform short-term pressure
    difference across sealed cells, never inferred from the installation demand.
    The governing holding mode uses the no-lift limit unless allow_uplift is
    True, which requires bearing pressure limits to establish a result.
    """
    if type(allow_uplift) is not bool:
        raise TypeError("allow_uplift must be boolean")
    suction = non_negative("short_term_suction_kpa", short_term_suction_kpa)
    samples = tuple(depths_m)
    cases = {}
    axes = (
        ("B", layout.width_b_m, layout.length_l_m, along_b, layout.internal_normal_b),
        ("L", layout.length_l_m, layout.width_b_m, along_l, layout.internal_normal_l),
    )
    for name, profile in (("low", low), ("high", high)):
        variants = {}
        for label, grid in (("bare", None), ("skirted", layout)):
            install = (
                installation(grid, profile, submerged_weight_kn, samples)
                if grid
                else dict(
                    curve=[],
                    self_weight_m=0.0,
                    reaches_target=True,
                    peak_depth_m=0.0,
                    peak_kn=0.0,
                    extra_weight_kn=0.0,
                    required_suction_kpa=0.0,
                )
            )
            directions = {
                axis: _direction(span, cross, load, profile, grid, count, suction, allow_uplift)
                for axis, span, cross, load, count in axes
            }
            governing = _governing(directions)
            if not install["reaches_target"]:
                governing = dict(
                    case=name,
                    mode="installation",
                    utilisation=_ratio(install["peak_kn"], submerged_weight_kn),
                )
            variants[label] = dict(installation=install, **directions, governing=governing)
        variants["gain"] = {
            axis: _gains(variants["bare"][axis], variants["skirted"][axis]) for axis in ("B", "L")
        }
        cases[name] = variants
    worst = max(("high", "low"), key=lambda k: cases[k]["skirted"]["installation"]["peak_kn"])
    holding = {
        variant: _governing(
            {f"{name} {axis}": cases[name][variant][axis] for name in cases for axis in ("B", "L")}
        )
        for variant in ("bare", "skirted")
    }
    return dict(
        cases=cases,
        governing_installation=worst,
        governing_holding=holding,
        reference=REFERENCE,
        notice="Screening result. Verify with a qualified engineer before use.",
    )
