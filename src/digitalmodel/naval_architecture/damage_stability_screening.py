# ABOUTME: Damage-stability screening core — flooded-compartment (added-weight)
# ABOUTME: equilibrium, damaged-GZ analysis, cited survival criteria (CFR/MODU).
"""Damage-stability screening — deterministic core (slice 2 of the
``vessel_stability_screening`` lane).

Pure functions and dataclasses for:

1. **Damage-case definition** — either a flooded compartment group
   (volume x permeability with floodwater centroid and free-surface
   moment) evaluated by the **added-weight method**, or a directly
   supplied **damaged-condition** input (displacement, damaged GM/KG,
   static heel, optionally a damaged GZ/KN table). The direct path is the
   practical screening route: a licensed tool (e.g. GHS) supplies the
   damaged hydrostatics per job; this module screens them against cited
   criteria. Geometric flooding by lost buoyancy (from hull and
   compartment meshes) lives in :mod:`compartment_flooding`, which feeds
   :func:`evaluate_damage_case` with method ``"lost_buoyancy"``.
2. **Post-damage equilibrium (added-weight)** — floodwater enters the
   loading condition as weight items (reusing the slice-1 loading-
   condition builder), so displacement, KG, LCG, trim and the fluid GM
   come from the *intact* hydrostatic table at the increased
   displacement. Static heel from the transverse flooding moment:
   ``tan(heel) = |sum(w_i * tcg_i)| / (W' * GM'_fluid)`` (small-angle
   screen; None when the post-damage fluid GM is not positive).

   *Free-communication note*: when a compartment is open to the sea the
   floodwater free surface must be included — supply the floodwater FSM
   (``fsm_t_m`` or tank dimensions at the workflow tier) and set
   ``free_communication=True``. For an off-centre opening also give the
   waterplane area. The added-weight-plus-FSM treatment is a
   screening approximation of free communication; the rigorous
   lost-buoyancy solution (and the governing submittal) comes from the
   licensed tool.
3. **Damaged-GZ analysis** — from a damaged GZ table or damaged KN
   cross-curve (``GZ = KN - KG_fluid * sin(phi)``): static equilibrium
   against the flooding transverse moment (cosine arm) and/or a constant
   wind heeling arm, range of positive stability beyond equilibrium
   (to the vanishing angle, the downflooding/margin-line limit or the
   tabulated range), residual righting area, and the residual-to-heeling
   area ratio when a heeling arm is present.
4. **Cited survival criteria** — max static heel, min damaged GM,
   min margin to the downflooding/margin-line angle, min range beyond
   equilibrium, min residual area, min area ratio. Thresholds are
   config inputs carried with a mandatory :class:`Citation`
   (standard/edition/clause — same discipline as slice 1); typical
   sources are 46 CFR Part 174 (per the applicable vessel class) and the
   IMO MODU Code 2009 (Res. A.1023(26)) damage criteria.

SCREENING POSTURE: deterministic screen only. The PE-stamped damage-
stability analysis / class or USCG submittal governs; GHS (or equivalent)
remains the licensed cross-check and the source of damaged hydrostatics.

Units: SI marine practice — metres, tonnes, degrees (m*rad for GZ areas).
Longitudinal positions from the aft perpendicular, positive forward; trim
positive by the stern; heel reported as a positive magnitude toward the
flooded side.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.naval_architecture.vessel_stability_screening import (
    RHO_SEAWATER_T_M3,
    Citation,
    CriterionResult,
    GZCurve,
    HydrostaticTable,
    LoadingCondition,
    WeightItem,
    _evaluate,
    _first_down_crossing,
    build_loading_condition,
    solve_equilibrium,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, in_range, positive

__all__ = [
    "FloodedCompartment",
    "DamagedEquilibrium",
    "DirectDamageCondition",
    "DamageCriteria",
    "DamageGZAnalysis",
    "DamageCaseResult",
    "added_weight_equilibrium",
    "damage_gz_analysis",
    "evaluate_damage_case",
]


# -- damage-case definition ----------------------------------------------------


@dataclass(frozen=True)
class FloodedCompartment:
    """One flooded compartment (or compartment-group member).

    ``volume_m3 * permeability * rho`` is the floodwater weight taken on
    by the added-weight method. ``tcg_m`` is the transverse offset of the
    floodwater centroid from centreline (magnitude drives the static
    heel). ``fsm_t_m`` is the floodwater free-surface moment (t*m) —
    mandatory (non-zero) when ``free_communication`` is set, because a
    compartment open to the sea always has a free surface. Specify zero
    TCG for centred flooding and False for trapped water. For an open
    surface give its gross area and, if different from TCG, its offset.
    ``surface_permeability`` (default 1.0) scales that area in the
    off-centre free-surface term; volume ``permeability`` does not.
    """

    name: str
    volume_m3: float
    permeability: float
    vcg_m: float
    lcg_m: float
    tcg_m: float
    fsm_t_m: float
    free_communication: bool
    waterplane_area_m2: float | None = None  # gross area at the flooded waterline
    surface_tcg_m: float | None = None  # defaults to TCG for vertical-sided spaces
    surface_permeability: float = 1.0  # Assumed open fraction of the gross surface area

    def __post_init__(self) -> None:
        checks = [(name, finite) for name in
                  ("volume_m3", "permeability", "vcg_m", "lcg_m", "tcg_m", "fsm_t_m")]
        checks.append(("surface_permeability", lambda n, v: in_range(
            n, v, 0.0, 1.0, low_inclusive=False)))
        if self.surface_tcg_m is not None:
            checks.append(("surface_tcg_m", finite))
        if self.waterplane_area_m2 is not None:
            checks.append(("waterplane_area_m2", positive))
        for name, check in checks:
            try:
                check(name, getattr(self, name))
            except (TypeError, ValueError) as exc:
                raise ValueError(
                    f"flooded compartment '{self.name}': {name} must be a finite "
                    f"real number in its domain ({exc})"
                ) from exc
        if type(self.free_communication) is not bool:
            raise ValueError(
                f"flooded compartment '{self.name}': free_communication must be "
                "true or false"
            )
        if self.volume_m3 <= 0.0:
            raise ValueError(
                f"flooded compartment '{self.name}': volume_m3 must be > 0"
            )
        if not 0.0 < self.permeability <= 1.0:
            raise ValueError(
                f"flooded compartment '{self.name}': permeability must be in "
                "(0, 1]"
            )
        if self.fsm_t_m < 0.0:
            raise ValueError(
                f"flooded compartment '{self.name}': fsm_t_m must be >= 0"
            )
        if self.free_communication and self.fsm_t_m == 0.0:
            raise ValueError(
                f"flooded compartment '{self.name}': free-communication "
                "flooding must supply the floodwater free-surface moment "
                "(fsm_t_m > 0)"
            )

    def corrected_fsm(self, rho: float) -> float:
        """Return centroidal FSM plus the free-communication term in t·m.

        NAVSEA S0300-A6-MAN-010, Rev. 2, p. 4-16, §4-4.4 gives a·y²/V
        for the virtual rise, with a the flooded surface area. Section
        4-4.3.1 defines surface permeability as an inertia ratio. This
        screen assumes an effective area of ``surface_permeability`` times
        gross area for the parallel-axis term only. Use the full area
        (default 1.0) unless a smaller open fraction has an independent
        basis. Volume permeability determines the water taken on.

        Density ``rho`` (t/m³) must be finite and positive. An open surface
        at a finite nonzero offset (m) needs a finite positive gross area
        (m²). The assumed area fraction lies in (0, 1].
        """
        try:
            rho = positive("rho", rho)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        raw = self.tcg_m if self.surface_tcg_m is None else self.surface_tcg_m
        offset = finite("free surface offset", raw)
        mu_s = in_range("surface_permeability", self.surface_permeability, 0.0, 1.0,
                        low_inclusive=False)
        if not self.free_communication or offset == 0:
            return self.fsm_t_m
        try:
            area = positive("waterplane_area_m2", self.waterplane_area_m2)
        except (TypeError, ValueError) as exc:
            raise ValueError(
                "off-centre free communication needs a positive waterplane_area_m2"
            ) from exc
        return self.fsm_t_m + rho * mu_s * area * offset**2

    def floodwater_t(self, water_density_t_m3: float = RHO_SEAWATER_T_M3) -> float:
        """Floodwater weight taken on: ``rho * permeability * volume``."""
        if water_density_t_m3 <= 0.0:
            raise ValueError("water_density_t_m3 must be > 0")
        return water_density_t_m3 * self.permeability * self.volume_m3


@dataclass(frozen=True)
class DirectDamageCondition:
    """Directly supplied damaged-condition hydrostatics (the practical
    screening path — a licensed tool supplies these per damage case).

    ``kg_fluid_m`` is only needed when a damaged KN cross-curve is to be
    converted to GZ; a pre-computed damaged GZ table needs none.
    """

    displacement_t: float
    gm_fluid_m: float
    heel_deg: float | None = None
    trim_m: float | None = None
    kg_fluid_m: float | None = None
    draft_m: float | None = None

    def __post_init__(self) -> None:
        for name in (
            "displacement_t", "gm_fluid_m", "heel_deg", "trim_m",
            "kg_fluid_m", "draft_m",
        ):
            value = getattr(self, name)
            if value is not None and not math.isfinite(value):
                raise ValueError(f"damaged condition: {name} must be finite")
        if self.displacement_t <= 0.0:
            raise ValueError("damaged condition: displacement_t must be > 0")
        if self.draft_m is not None and self.draft_m <= 0:
            raise ValueError("damaged condition: draft_m must be positive")
        if self.heel_deg is not None and self.heel_deg < 0.0:
            raise ValueError(
                "damaged condition: heel_deg must be >= 0 (heel magnitude "
                "toward the flooded side)"
            )
        if self.kg_fluid_m is not None and self.kg_fluid_m <= 0.0:
            raise ValueError("damaged condition: kg_fluid_m must be > 0")


# -- post-damage equilibrium (added-weight) --------------------------------------


@dataclass(frozen=True)
class DamagedEquilibrium:
    """Post-damage equilibrium from the added-weight method.

    ``heel_deg`` is the small-angle static heel from the transverse
    flooding moment (None when the post-damage fluid GM is not positive —
    the case fails the screen). Draft/trim come from the intact
    hydrostatic table at the flooded displacement.
    """

    displacement_t: float
    draft_m: float
    km_m: float
    kg_m: float
    fsc_m: float
    kg_fluid_m: float
    gm_fluid_m: float
    trim_m: float | None
    draft_aft_m: float | None
    draft_fwd_m: float | None
    floodwater_t: float
    transverse_moment_t_m: float
    heel_deg: float | None


def added_weight_equilibrium(
    condition: LoadingCondition,
    table: HydrostaticTable,
    compartments: list[FloodedCompartment],
    water_density_t_m3: float = RHO_SEAWATER_T_M3,
    lbp_m: float | None = None,
) -> DamagedEquilibrium:
    """Post-damage equilibrium by the added-weight method.

    Floodwater items (weight, VCG, LCG, FSM) are appended to the intact
    loading condition and the slice-1 equilibrium solver is re-run on the
    *intact* hydrostatic table at the flooded displacement (raises when
    it leaves the tabulated range — no extrapolation). Static heel from
    ``tan(heel) = |M_t| / (W' * GM'_fluid)`` with
    ``M_t = sum(w_i * tcg_i)``; see the module docstring for the
    free-communication note.
    """
    compartments = list(compartments)
    if not compartments:
        raise ValueError("added-weight damage case needs >= 1 flooded compartment")
    flood_items = [
        WeightItem(
            name=f"floodwater:{comp.name}",
            weight_t=comp.floodwater_t(water_density_t_m3),
            vcg_m=comp.vcg_m,
            lcg_m=comp.lcg_m,
            fsm_t_m=comp.corrected_fsm(water_density_t_m3),
        )
        for comp in compartments
    ]
    damaged = build_loading_condition(
        f"{condition.name} (damaged)", list(condition.items) + flood_items
    )
    eq = solve_equilibrium(damaged, table, lbp_m)

    floodwater = sum(item.weight_t for item in flood_items)
    moment = sum(
        comp.floodwater_t(water_density_t_m3) * comp.tcg_m for comp in compartments
    )
    heel: float | None = None
    if eq.gm_fluid_m > 0.0:
        heel = math.degrees(
            math.atan(abs(moment) / (damaged.displacement_t * eq.gm_fluid_m))
        )
    return DamagedEquilibrium(
        displacement_t=damaged.displacement_t,
        draft_m=eq.draft_m,
        km_m=eq.km_m,
        kg_m=damaged.kg_m,
        fsc_m=damaged.fsc_m,
        kg_fluid_m=damaged.kg_fluid_m,
        gm_fluid_m=eq.gm_fluid_m,
        trim_m=eq.trim_m,
        draft_aft_m=eq.draft_aft_m,
        draft_fwd_m=eq.draft_fwd_m,
        floodwater_t=floodwater,
        transverse_moment_t_m=abs(moment),
        heel_deg=heel,
    )


# -- damaged-GZ analysis -----------------------------------------------------------


@dataclass(frozen=True)
class DamageGZAnalysis:
    """Damaged-GZ curve analysis (equilibrium, range, residual areas).

    ``equilibrium_heel_deg`` is None when the heeling arm exceeds GZ over
    the whole tabulated range (no static equilibrium — hard fail), or when
    there is neither a heeling arm nor a supplied heel.
    ``range_end_deg`` is the least of the vanishing angle, the
    downflooding/margin-line limit and the tabulated range.
    """

    equilibrium_heel_deg: float | None
    range_end_deg: float | None
    range_beyond_equilibrium_deg: float | None
    residual_area_m_rad: float | None
    heeling_area_m_rad: float | None
    area_ratio: float | None
    has_heeling_arm: bool


def damage_gz_analysis(
    curve: GZCurve,
    displacement_t: float,
    transverse_moment_t_m: float = 0.0,
    wind_heeling_arm_m: float | None = None,
    limit_angle_deg: float | None = None,
    static_heel_deg: float | None = None,
    steps: int = 2000,
) -> DamageGZAnalysis:
    """Analyse a damaged GZ curve against the flooding/wind heeling arm.

    The heeling arm is ``HA(phi) = |M_t| * cos(phi) / W + l_wind`` (cosine
    flooding-moment arm, constant wind arm). With a heeling arm present,
    the static equilibrium is the first up-crossing of ``GZ - HA``
    (bisected to 1e-4 deg); without one, ``static_heel_deg`` (e.g. the
    licensed-tool equilibrium for a direct damaged condition) anchors the
    range/area analysis. With neither, the equilibrium is unknown and the
    analysis reports none; upright is not assumed. A supplied heel that the arm
    does not account for (no flooding moment) is kept when it exceeds the
    crossing, so adding wind cannot reduce the heel.

    Range of stability beyond equilibrium runs to the first down-crossing
    of the net arm (vanishing angle), capped at ``limit_angle_deg``
    (downflooding / margin-line immersion) and the tabulated range.
    Residual area is the integral of ``max(GZ - HA, 0)`` over that range;
    the area ratio divides it by the heeling energy up to equilibrium.
    """
    for name, value in (
        ("displacement_t", displacement_t),
        ("transverse_moment_t_m", transverse_moment_t_m),
        ("wind_heeling_arm_m", wind_heeling_arm_m),
        ("limit_angle_deg", limit_angle_deg),
        ("static_heel_deg", static_heel_deg),
    ):
        if value is not None and not math.isfinite(value):
            raise ValueError(f"damage GZ analysis: {name} must be finite")
    if displacement_t <= 0.0:
        raise ValueError("damage GZ analysis: displacement_t must be > 0")
    if isinstance(steps, bool) or not isinstance(steps, int) or steps < 1:
        raise ValueError(f"damage GZ analysis: steps must be an integer >= 1, got {steps}")
    if transverse_moment_t_m < 0.0:
        raise ValueError(
            "damage GZ analysis: transverse_moment_t_m must be >= 0 "
            "(heel magnitude convention)"
        )
    if wind_heeling_arm_m is not None and wind_heeling_arm_m < 0.0:
        raise ValueError("damage GZ analysis: wind_heeling_arm_m must be >= 0")
    if limit_angle_deg is not None and limit_angle_deg <= 0.0:
        raise ValueError("damage GZ analysis: limit_angle_deg must be > 0")

    wind = wind_heeling_arm_m or 0.0
    moment_arm_0 = transverse_moment_t_m / displacement_t
    has_arm = moment_arm_0 > 0.0 or wind > 0.0
    span = curve.heel_deg[-1]

    def arm(phi: float) -> float:
        return moment_arm_0 * math.cos(math.radians(phi)) + wind

    def net(phi: float) -> float:
        return curve.gz_at(phi) - arm(phi)

    if static_heel_deg is not None and not 0.0 <= static_heel_deg <= span:
        raise ValueError(
            f"damage GZ analysis: static heel {static_heel_deg:g} deg outside the "
            f"tabulated GZ range [0, {span:g}]"
        )
    if has_arm:
        eq = _first_up_crossing(net, span, steps, curve.heel_deg)
        if eq is not None and static_heel_deg is not None and moment_arm_0 == 0.0:
            eq = max(eq, float(static_heel_deg))
    else:
        eq = None if static_heel_deg is None else float(static_heel_deg)

    if eq is None:
        return DamageGZAnalysis(
            equilibrium_heel_deg=None,
            range_end_deg=None,
            range_beyond_equilibrium_deg=None,
            residual_area_m_rad=None,
            heeling_area_m_rad=None,
            area_ratio=None,
            has_heeling_arm=has_arm,
        )

    cap = span if limit_angle_deg is None else min(span, limit_angle_deg)
    if eq >= cap:
        range_end = eq
        range_deg = 0.0
        residual = 0.0
    else:
        vanish = _first_down_crossing(net, eq, cap, steps, curve.heel_deg)
        range_end = cap if vanish is None else vanish
        range_deg = range_end - eq
        residual = _positive_net_area_m_rad(net, eq, range_end)

    heeling_area = ratio = None
    if has_arm:
        # Exact: integral of M_t*cos/W is (M_t/W)*sin; wind arm is constant.
        heeling_area = moment_arm_0 * math.sin(math.radians(eq)) + wind * math.radians(
            eq
        )
        ratio = residual / heeling_area if heeling_area > 0.0 else None

    return DamageGZAnalysis(
        equilibrium_heel_deg=eq,
        range_end_deg=range_end,
        range_beyond_equilibrium_deg=range_deg,
        residual_area_m_rad=residual,
        heeling_area_m_rad=heeling_area,
        area_ratio=ratio,
        has_heeling_arm=has_arm,
    )


def _first_up_crossing(net, span: float, steps: int, knots) -> float | None:
    """Smallest heel where the net arm becomes >= 0 (bisected to 1e-4 deg)."""
    if net(0.0) >= 0.0:
        return 0.0
    prev = 0.0
    points = {span * i / steps for i in range(1, steps)}
    for phi in sorted(points.union(knots)):
        if net(phi) > 0.0:
            lo, hi = prev, phi
            for _ in range(60):
                if hi - lo < 1e-4:
                    break
                mid = 0.5 * (lo + hi)
                if net(mid) > 0.0:
                    hi = mid
                else:
                    lo = mid
            return 0.5 * (lo + hi)
        prev = phi
    return None


def _positive_net_area_m_rad(
    net, from_deg: float, to_deg: float, steps: int = 400
) -> float:
    """Trapezoidal area of max(net arm, 0) between two heel angles [m*rad]."""
    total = 0.0
    prev_phi = from_deg
    prev_v = max(net(from_deg), 0.0)
    for i in range(1, steps + 1):
        phi = to_deg if i == steps else from_deg + (to_deg - from_deg) * i / steps
        v = max(net(phi), 0.0)
        total += 0.5 * (prev_v + v) * math.radians(phi - prev_phi)
        prev_phi, prev_v = phi, v
    return total


# -- cited survival criteria ---------------------------------------------------------


@dataclass(frozen=True)
class DamageCriteria:
    """Post-damage survival criteria — every threshold is a cited config
    input (46 CFR Part 174 per the applicable vessel class, IMO MODU Code
    2009 (Res. A.1023(26)) damage criteria, or the governing flag/class
    set). No thresholds are baked in: rule values vary by vessel class
    and edition, so the config must supply value + citation.

    All thresholds are optional but at least one must be set. The
    GZ-based thresholds (range, residual area, area ratio) require
    damaged GZ data; the area ratio additionally requires a heeling arm
    (flooding transverse moment and/or wind).
    """

    citation: Citation
    max_equilibrium_heel_deg: float | None = None
    min_gm_m: float | None = None
    min_downflooding_margin_deg: float | None = None
    min_range_beyond_equilibrium_deg: float | None = None
    min_residual_area_m_rad: float | None = None
    min_area_ratio: float | None = None

    def __post_init__(self) -> None:
        thresholds = (
            self.max_equilibrium_heel_deg,
            self.min_gm_m,
            self.min_downflooding_margin_deg,
            self.min_range_beyond_equilibrium_deg,
            self.min_residual_area_m_rad,
            self.min_area_ratio,
        )
        if all(value is None for value in thresholds):
            raise ValueError("damage criteria: at least one threshold must be set")
        if any(v is not None and not math.isfinite(v) for v in thresholds):
            raise ValueError("damage criteria: thresholds must be finite")
        for name in (
            "max_equilibrium_heel_deg",
            "min_gm_m",
            "min_range_beyond_equilibrium_deg",
            "min_residual_area_m_rad",
            "min_area_ratio",
        ):
            value = getattr(self, name)
            if value is not None and value <= 0.0:
                raise ValueError(f"damage criteria: {name} must be > 0")
        if (
            self.min_downflooding_margin_deg is not None
            and self.min_downflooding_margin_deg < 0.0
        ):
            raise ValueError(
                "damage criteria: min_downflooding_margin_deg must be >= 0"
            )


@dataclass(frozen=True)
class DamageCaseResult:
    """One evaluated damage case (report_pack-ready)."""

    case_name: str
    method: str  # "added_weight", "direct" or "lost_buoyancy"
    displacement_t: float
    gm_fluid_m: float
    heel_deg: float | None
    limit_angle_deg: float | None
    downflooding_margin_deg: float | None
    range_beyond_equilibrium_deg: float | None
    residual_area_m_rad: float | None
    heeling_area_m_rad: float | None
    area_ratio: float | None
    criteria: tuple[CriterionResult, ...]
    #: Physical failures, whichever thresholds are configured.
    failures: tuple[str, ...] = ()
    #: Inputs missing for a conclusion.
    open_items: tuple[str, ...] = ()

    @property
    def passed(self) -> bool:
        return self.status == "pass"

    @property
    def status(self) -> str:
        """``fail``, then ``not_evaluated``, then ``pass``."""
        if self.failures or not all(c.passed for c in self.criteria):
            return "fail"
        return "not_evaluated" if self.open_items else "pass"


def evaluate_damage_case(
    name: str,
    method: str,
    displacement_t: float,
    gm_fluid_m: float,
    criteria: DamageCriteria,
    heel_deg: float | None,
    limit_angle_deg: float | None = None,
    analysis: DamageGZAnalysis | None = None,
) -> DamageCaseResult:
    """Evaluate one damage case against the cited survival criteria.

    ``heel_deg`` is the static post-damage heel (added-weight small-angle
    value or the supplied damaged-condition heel); when a GZ analysis
    with a heeling arm is present its curve equilibrium supersedes the
    added-weight value, and a supplied direct heel is kept if it is larger.
    Whatever thresholds are set, the case fails when the fluid GM is not
    positive, when there is no static equilibrium, or when the equilibrium is
    beyond ``limit_angle_deg``; an unknown heel leaves it ``not_evaluated``.
    ``limit_angle_deg`` is the least immersion angle input (downflooding
    opening / margin line). A criterion whose input is missing entirely
    (e.g. a range threshold without GZ data) raises — a screening run
    must not silently skip a configured criterion; a criterion whose
    *value* is indeterminate (no static equilibrium, non-positive GM)
    fails.
    """
    if method not in ("added_weight", "direct", "lost_buoyancy"):
        raise ValueError(
            "damage case method must be 'added_weight', 'direct' or 'lost_buoyancy'"
        )
    if not math.isfinite(displacement_t) or displacement_t <= 0.0:
        raise ValueError("damage case: displacement_t must be > 0 and finite")
    for label, value in (
        ("gm_fluid_m", math.nan if gm_fluid_m is None else gm_fluid_m),
        ("heel_deg", heel_deg),
        ("limit_angle_deg", limit_angle_deg),
    ):
        if value is not None and not math.isfinite(value):
            raise ValueError(f"damage case '{name}': {label} must be finite")
    # NA-13: heel is a magnitude; a negative value passes every heel criterion
    # and adds to the downflooding margin.
    if heel_deg is not None and heel_deg < 0.0:
        raise ValueError(
            f"damage case '{name}': heel_deg must be >= 0 (heel magnitude toward "
            f"the flooded side), got {heel_deg}"
        )

    heel = heel_deg
    if analysis is not None and analysis.has_heeling_arm:
        heel = analysis.equilibrium_heel_deg
        if method == "direct" and heel is not None and heel_deg is not None:
            heel = max(heel, heel_deg)

    uses_range = any(v is not None for v in (
        criteria.min_range_beyond_equilibrium_deg, criteria.min_residual_area_m_rad,
        criteria.min_area_ratio,
    ))
    if uses_range and analysis is not None and analysis.range_end_deg is not None and heel is not None:
        if analysis.equilibrium_heel_deg is None or not math.isclose(
            analysis.equilibrium_heel_deg, heel, abs_tol=1e-4
        ) or (
            limit_angle_deg is not None and analysis.range_end_deg > max(heel, limit_angle_deg)
        ):
            raise ValueError("damage GZ analysis must use the adopted heel and immersion limit")

    failures: list[str] = []
    open_items: list[str] = []
    if gm_fluid_m <= 0.0:
        failures.append(f"fluid GM after flooding is {gm_fluid_m:.3f} m, not positive")
    if heel_deg is None and gm_fluid_m > 0.0:
        # A wind arm alone gives a crossing, but not the heel from the damage.
        open_items.append("damaged heel is not supplied, so equilibrium is unknown")
    if heel is None:
        if analysis is not None and analysis.has_heeling_arm:
            failures.append("no static equilibrium under the heeling arm")
    elif limit_angle_deg is not None and not within_limit(heel, limit_angle_deg):
        failures.append(
            f"equilibrium heel {heel:.2f} deg is beyond the downflooding or "
            f"margin-line angle {limit_angle_deg:g} deg"
        )

    cite = criteria.citation
    results: list[CriterionResult] = []

    if criteria.max_equilibrium_heel_deg is not None:
        results.append(
            _evaluate(
                "damage_equilibrium_heel",
                f"Static heel after flooding '{name}'"
                + ("" if heel is not None else " (no static equilibrium)"),
                heel,
                criteria.max_equilibrium_heel_deg,
                "deg",
                "<=",
                cite,
            )
        )
    if criteria.min_gm_m is not None:
        results.append(
            _evaluate(
                "damage_gm",
                "Metacentric height after flooding (fluid)",
                gm_fluid_m,
                criteria.min_gm_m,
                "m",
                ">=",
                cite,
            )
        )
    if criteria.min_downflooding_margin_deg is not None:
        if limit_angle_deg is None:
            raise ValueError(
                f"damage case '{name}': min_downflooding_margin_deg is set "
                "but no downflooding_angle_deg / margin_line_immersion_deg "
                "input was supplied"
            )
        margin = None if heel is None else limit_angle_deg - heel
        results.append(
            _evaluate(
                "damage_downflooding_margin",
                f"Margin from equilibrium to downflooding/margin line "
                f"({limit_angle_deg:g} deg)",
                margin,
                criteria.min_downflooding_margin_deg,
                "deg",
                ">=",
                cite,
            )
        )
    else:
        margin = (
            None
            if heel is None or limit_angle_deg is None
            else limit_angle_deg - heel
        )

    gz_thresholds = (
        criteria.min_range_beyond_equilibrium_deg,
        criteria.min_residual_area_m_rad,
        criteria.min_area_ratio,
    )
    if analysis is None and any(value is not None for value in gz_thresholds):
        raise ValueError(
            f"damage case '{name}': GZ-based criteria (range/residual area/"
            "area ratio) require damaged GZ or KN data"
        )
    if criteria.min_range_beyond_equilibrium_deg is not None:
        results.append(
            _evaluate(
                "damage_range",
                "Range of positive stability beyond equilibrium",
                analysis.range_beyond_equilibrium_deg,
                criteria.min_range_beyond_equilibrium_deg,
                "deg",
                ">=",
                cite,
            )
        )
    if criteria.min_residual_area_m_rad is not None:
        results.append(
            _evaluate(
                "damage_residual_area",
                "Residual righting area beyond equilibrium",
                analysis.residual_area_m_rad,
                criteria.min_residual_area_m_rad,
                "m*rad",
                ">=",
                cite,
            )
        )
    if criteria.min_area_ratio is not None:
        if not analysis.has_heeling_arm:
            raise ValueError(
                f"damage case '{name}': min_area_ratio requires a heeling "
                "arm (flooding transverse moment and/or wind heeling moment)"
            )
        ratio = analysis.area_ratio
        results.append(
            _evaluate(
                "damage_area_ratio",
                "Residual righting energy / heeling energy ratio",
                ratio,
                criteria.min_area_ratio,
                "-",
                ">=",
                cite,
            )
        )

    return DamageCaseResult(
        case_name=name,
        method=method,
        displacement_t=displacement_t,
        gm_fluid_m=gm_fluid_m,
        heel_deg=heel,
        limit_angle_deg=limit_angle_deg,
        downflooding_margin_deg=margin,
        range_beyond_equilibrium_deg=(
            None if analysis is None else analysis.range_beyond_equilibrium_deg
        ),
        residual_area_m_rad=(
            None if analysis is None else analysis.residual_area_m_rad
        ),
        heeling_area_m_rad=(
            None if analysis is None else analysis.heeling_area_m_rad
        ),
        area_ratio=None if analysis is None else analysis.area_ratio,
        criteria=tuple(results),
        failures=tuple(failures),
        open_items=tuple(open_items),
    )
