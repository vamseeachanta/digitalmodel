"""Drilling riser operating-envelope engine — analytical screening tier (#1281a).

Sweeps vessel offset x surface current x seastate for an assembled, rig-specific
riser string and evaluates each response against its operating limit, producing
an allowable-region (envelope) surface. Child C of epic #1279.

Responses (all move with the sweep — the anti-degeneracy requirement):
  * flex-joint angle   — static beam-column angle (offset + current) plus an
    RAO motion contribution (seastate Hs);
  * von Mises utilisation — elastic outer-fibre stress from axial tension
    and bending at zero pressure, divided by the factored yield stress;
  * tensioner / TJ stroke — geometric setdown(offset) + RAO heave(Hs);
  * moonpool clearance — lateral riser displacement at the hull bottom vs the
    moonpool half-dimension. The riser top hangs from the upper flex joint and
    moves with the vessel, so the vessel offset from the well is not the
    riser's displacement inside the moonpool (#4862). The displacement is
    ``drop * tan(upper flex-joint angle)``, where ``drop`` is the vertical
    distance from the upper flex joint down to the hull bottom
    (:attr:`RigEnvelopeLimits.ufj_to_hull_bottom_m`). Without that drop the
    limit is inactive (NaN).

Criteria: flex-joint angle limits (API RP 16Q) and the von Mises design factor
(API STD 2RD) resolve fail-closed through cited getters
(:mod:`digitalmodel.riser_database.getters`). Stroke margin and moonpool
clearance are UNCITED project defaults (no corresponding public standards
provision identified — the Barlow / top-tension-SF precedent).

This is the ANALYTICAL tier: static tensioned beam-column response + a linear
RAO seastate contribution. Dynamic amplification, drift-off, recoil and VIV are
the solver tier (#1281c). Wellhead/conductor-moment limits need a net-new data
column and land in #1281b. SI internally.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from enum import Enum
from functools import lru_cache
from pathlib import Path
from typing import Optional, Sequence

import numpy as np
import yaml

from digitalmodel.common import validate as _v
from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment
from digitalmodel.drilling_riser.operability import watch_circle_radius_m
from digitalmodel.drilling_riser.riser_response import solve_static_response
from digitalmodel.orcaflex.code_check_engine import APIRP2RDInput

#: Externalized mode -> active-limit mapping (externalize-config rule).
_MODE_CONFIG_PATH = Path(__file__).with_name("envelope_modes.yml")


@lru_cache(maxsize=1)
def _mode_config() -> dict:
    cfg = yaml.safe_load(_MODE_CONFIG_PATH.read_text(encoding="utf-8"))
    return cfg


@lru_cache(maxsize=1)
def _mode_active_limits() -> dict:
    cfg = _mode_config()
    return {m: set(v["active_limits"]) for m, v in cfg["modes"].items()}


@lru_cache(maxsize=1)
def _criteria_set_ids() -> set:
    return set(_mode_config().get("criteria_sets", {"16q": {}, "16q-amjig": {}}))


#: Solver-tier dynamic-amplification library atlas basename (#1346, stub).
DYNAMIC_ATLAS_BASENAME: str = "drilling_riser_envelope"
#: Uncited project defaults (no public standards provision identified).
DEFAULT_MOONPOOL_CLEARANCE_MARGIN_M: float = 0.5
#: Public hydrodynamic-coefficient values (AMJIG sub-critical Cd; seawater rho).
_DRAG_COEFFICIENT: float = 1.2
_SEAWATER_DENSITY_KG_M3: float = 1025.0


class OperatingMode(str, Enum):
    """Riser operating mode; selects the active criteria set."""

    DRILLING = "drilling"
    CONNECTED = "connected"  # connected non-drilling / extreme
    HANG_OFF = "hang_off"


@dataclass(frozen=True)
class SeaState:
    hs_m: float
    tp_s: float


@dataclass(frozen=True)
class CurrentProfile:
    """Current input for the sweep.

    The sweep uses the surface speed only (uniform static drag). Depth-resolved
    fields (#1282) are carried but DORMANT: ``depths_m`` / ``speeds_mps`` /
    ``directions_deg`` and ``current_type`` ("normal" or "loop") describe the
    metocean profile so it round-trips through the schema, but the envelope's
    ``drag_load_n_per_m`` still integrates only the surface speed — a
    depth-integrated drag is a deferred engine edit. Kept as tuples so the
    frozen dataclass stays hashable.
    """

    surface_speed_mps: float
    profile: str = "uniform"
    depths_m: tuple = ()
    speeds_mps: tuple = ()
    directions_deg: tuple = ()
    current_type: str = "normal"

    def drag_load_n_per_m(self, diameter_m: float) -> float:
        """Uniform static drag per unit length: w = 1/2 rho Cd D U^2 (SI).

        Uses the surface speed; the dormant depth profile is not yet integrated.

        Basis (#5433): rho = 1025 kg/m^3 (sea water) and Cd = 1.2 (sub-critical
        Cd of a bare riser, as used by AMJIG) are fixed module constants, not
        inputs. A caller that needs another density, a Reynolds-number
        dependent Cd or the drag diameter of buoyancy modules must scale the
        result or use another drag member.
        """
        return (
            0.5
            * _SEAWATER_DENSITY_KG_M3
            * _DRAG_COEFFICIENT
            * diameter_m
            * self.surface_speed_mps**2
        )


@dataclass(frozen=True)
class RiserSection:
    """Steel riser section, with an optional separate diameter for current drag.

    ``outer_diameter_m`` and ``wall_thickness_m`` are the steel pipe; they set
    the bending stiffness and the API STD 2RD stress check. ``drag_diameter_m``
    is the diameter that the current acts on (#4873), for example the outer
    diameter of the buoyancy foam on a foamed joint. ``None`` (default) takes
    the steel outer diameter, which is the bare-pipe case and the behaviour
    before #4873.
    """

    outer_diameter_m: float
    wall_thickness_m: float
    youngs_modulus_pa: float = 2.07e11
    smys_pa: float = 4.48e8
    drag_diameter_m: Optional[float] = None

    def __post_init__(self) -> None:
        if self.drag_diameter_m is not None and (
            not math.isfinite(self.drag_diameter_m) or self.drag_diameter_m <= 0.0
        ):
            raise ValueError(
                f"drag_diameter_m must be finite and > 0, got {self.drag_diameter_m!r}"
            )

    @property
    def hydrodynamic_diameter_m(self) -> float:
        """Diameter for the current drag load [m]: ``drag_diameter_m`` or the steel OD."""
        if self.drag_diameter_m is None:
            return self.outer_diameter_m
        return self.drag_diameter_m

    @property
    def inner_diameter_m(self) -> float:
        return self.outer_diameter_m - 2.0 * self.wall_thickness_m

    @property
    def second_moment_m4(self) -> float:
        return math.pi / 64.0 * (self.outer_diameter_m**4 - self.inner_diameter_m**4)

    @property
    def ei_nm2(self) -> float:
        return self.youngs_modulus_pa * self.second_moment_m4


@dataclass(frozen=True)
class RigEnvelopeLimits:
    """Rig capability that bounds the envelope (from rig_riser_interface data)."""

    tj_stroke_m: Optional[float] = None
    tensioner_stroke_m: Optional[float] = None
    moonpool_half_min_m: Optional[float] = None
    #: Vertical drop from the upper flex joint down to the hull bottom (keel at
    #: the moonpool) [m] (#4862). Rig-specific geometry, a caller input with no
    #: default. ``None`` -> the moonpool clearance limit is inactive (NaN), even
    #: when ``moonpool_half_min_m`` is given.
    ufj_to_hull_bottom_m: Optional[float] = None
    #: Rated wellhead/conductor bending-moment capacity [kN.m] and flex-joint
    #: hardware angular rating [deg] (#1345). None -> that limit is inactive
    #: (the public data columns ship empty; the paired wed issue populates them).
    conductor_moment_capacity_kn_m: Optional[float] = None
    flexjoint_angle_rating_deg: Optional[float] = None


@dataclass(frozen=True)
class ConductorInput:
    """Below-mudline conductor properties for the wellhead-moment check (#1345)."""

    outer_diameter_m: float
    wall_thickness_m: float
    soil_modulus_n_per_m2: float
    stand_off_m: float
    youngs_modulus_pa: float = 2.07e11

    @property
    def ei_nm2(self) -> float:
        inner = self.outer_diameter_m - 2.0 * self.wall_thickness_m
        second_moment = math.pi / 64.0 * (self.outer_diameter_m**4 - inner**4)
        return self.youngs_modulus_pa * second_moment


@dataclass(frozen=True)
class EnvelopeCriteria:
    flexjoint_angle_mean_deg: float
    flexjoint_angle_max_deg: float
    von_mises_design_factor: float
    criteria_set: str = "16q"
    category: str = "drilling"


@dataclass(frozen=True)
class EnvelopeResult:
    """Envelope surface over (offset, current, seastate) for one mode.

    ``per_limit_utilisation`` maps a limit name to an array of shape
    ``(n_offset, n_current, n_seastate)``; NaN marks a limit with no data
    (excluded from governing/allowable). ``allowable_mask`` is True where every
    evaluated limit is within its allowable.
    """

    mode: OperatingMode
    offsets_pct: np.ndarray
    current_speeds_mps: np.ndarray
    seastates: tuple
    per_limit_utilisation: dict
    governing_limit: np.ndarray
    allowable_mask: np.ndarray
    #: Populated only when the solver-tier dynamic path runs (#1346): carries the
    #: solver provenance + disclaimer so a dynamically-amplified verdict can never
    #: leave without its STUB/licensed marker. ``None`` for the pure C1 static path.
    dynamic_provenance: Optional[dict] = None
    #: Criteria-set provenance for the allowable mask (for example ``16q`` or
    #: ``16q-amjig``). The physical response arrays are standard-independent;
    #: only the allowable mask changes with this tag.
    criteria_set: str = "16q"
    criteria_category: str = ""
    #: ``"varying"`` or ``"constant"``: tension model of the static response (#4860).
    tension_model: str = "varying"
    #: True where a flex-joint angle of the static response exceeds the
    #: small-angle limit (10 deg), shape ``(n_offset, n_current)``; such a point
    #: lies outside the linear model (#4860).
    small_angle_exceeded: Optional[np.ndarray] = None

    @property
    def notes(self) -> tuple:
        """Statements that qualify the surface: constant tension, small-angle limit (#4860)."""
        from digitalmodel.drilling_riser.riser_response import CONSTANT_TENSION_NOTE

        out = []
        if self.tension_model == "constant":
            out.append(CONSTANT_TENSION_NOTE)
        if self.small_angle_exceeded is not None and bool(np.any(self.small_angle_exceeded)):
            out.append(
                f"{int(np.sum(self.small_angle_exceeded))} offset-current points have a "
                "flex-joint angle above the 10 deg small-angle limit; the linear model "
                "is not valid there"
            )
        return tuple(out)

    @property
    def operable_fraction(self) -> float:
        return float(self.allowable_mask.mean())


def resolve_envelope_criteria(
    mode: OperatingMode = OperatingMode.DRILLING,
    *,
    criteria_set: str = "16q",
    repo_root=None,
) -> EnvelopeCriteria:
    """Resolve the cited criteria (fail-closed) for a mode.

    ``criteria_set="16q"`` keeps the plain API RP 16Q / API STD 2RD limits.
    ``criteria_set="16q-amjig"`` keeps the physical response unchanged but
    resolves AMJIG per-category allowable ceilings from the private wiki.
    """
    mode = OperatingMode(mode)
    if criteria_set not in _criteria_set_ids():
        allowed = ", ".join(sorted(_criteria_set_ids()))
        raise ValueError(f"criteria_set must be one of {allowed}, got {criteria_set!r}")
    from digitalmodel.riser_database.getters import (
        get_amjig_envelope_criteria,
        get_flexjoint_angle_limit,
        get_von_mises_design_factor,
    )

    if criteria_set == "16q-amjig":
        amjig = get_amjig_envelope_criteria(mode.value, repo_root=repo_root)
        return EnvelopeCriteria(
            flexjoint_angle_mean_deg=amjig.flexjoint_angle_mean_deg.value,
            flexjoint_angle_max_deg=amjig.flexjoint_angle_max_deg.value,
            von_mises_design_factor=amjig.von_mises_design_factor.value,
            criteria_set=amjig.criteria_set,
            category=amjig.category,
        )

    return EnvelopeCriteria(
        flexjoint_angle_mean_deg=get_flexjoint_angle_limit(
            "mean", repo_root=repo_root
        ).value,
        flexjoint_angle_max_deg=get_flexjoint_angle_limit(
            "max", repo_root=repo_root
        ).value,
        von_mises_design_factor=get_von_mises_design_factor(repo_root=repo_root).value,
        criteria_set=criteria_set,
        category=mode.value,
    )


def _von_mises_utilisation(
    section: RiserSection,
    response,
    tension_n: float,
    design_factor: float,
) -> float:
    pipe = APIRP2RDInput(
        outer_diameter=section.outer_diameter_m,
        wall_thickness=section.wall_thickness_m,
        smys=section.smys_pa,
        design_factor=design_factor,
    )
    # Zero pressure: von Mises reduces to |axial stress|. Check both fibres
    # at the same station, retaining full precision through the decision.
    tension = response.tension_n if response.tension_n is not None else tension_n
    modulus = section.second_moment_m4 / (pipe.outer_diameter / 2)
    stress = np.abs(tension) / pipe.steel_area + np.abs(response.bending_moment_nm) / modulus
    maximum = float(np.max(stress))
    if response.peak_location_m is not None and response.tension_n is not None:
        axial = np.interp(response.peak_location_m, response.z_m, tension) / pipe.steel_area
        maximum = max(maximum, abs(axial) + abs(response.peak_bending_moment_nm) / modulus)
    return _v.finite("von Mises utilisation", maximum / (pipe.smys * pipe.design_factor))


def _moonpool_displacement_m(drop_m: float, upper_angle_deg: float) -> float:
    """Lateral riser displacement at the hull bottom [m] (#4862).

    The riser below the upper flex joint is taken as straight over the short
    ``drop_m`` to the hull bottom, inclined at ``upper_angle_deg`` from the
    vertical: displacement = ``drop_m * tan(angle)``. The riser radius is not
    added; the uncited ``DEFAULT_MOONPOOL_CLEARANCE_MARGIN_M`` is the only
    allowance between the riser centreline and the moonpool wall.
    """
    if not math.isfinite(drop_m) or drop_m < 0.0:
        raise ValueError(f"ufj_to_hull_bottom_m must be finite and >= 0, got {drop_m!r}")
    if upper_angle_deg >= 90.0:
        return math.inf
    return drop_m * math.tan(math.radians(upper_angle_deg))


def compute_operating_envelope(
    *,
    section: RiserSection,
    water_depth_m: float,
    length_m: float,
    tension_n: float,
    criteria: EnvelopeCriteria,
    offsets_pct: Sequence[float],
    current_speeds_mps: Sequence[float],
    seastates: Sequence[SeaState],
    rig_limits: Optional[RigEnvelopeLimits] = None,
    rao_angle_deg_per_m: float = 0.0,
    rao_heave_m_per_m: float = 0.0,
    mode: OperatingMode = OperatingMode.DRILLING,
    dynamic: bool = False,
    atlas_root: Optional[Path] = None,
    conductor: Optional["ConductorInput"] = None,
    bottom_tension_n: Optional[float] = None,
    constant_tension: bool = False,
) -> EnvelopeResult:
    """Sweep offset x current x seastate → envelope surface. See module docstring.

    ``bottom_tension_n`` (#4860): effective tension at the lower flex joint [N],
    for example the top tension less the submerged weight of riser and
    contents. ``tension_n`` is then the tension at the upper flex joint and the
    static response uses tension varying linearly between the two.
    ``constant_tension=True`` is the explicit choice of one constant tension
    ``tension_n``, which understates the lower flex-joint angle of a riser
    whose tension falls towards the seabed. Exactly one of the two is required.

    ``dynamic=True`` engages the solver-tier (#1346): the von Mises utilisation
    is multiplied by the dynamic amplification factor from the
    ``drilling_riser_envelope`` library atlas (a STUB until a licensed OrcaFlex
    run populates it), and ``EnvelopeResult.dynamic_provenance`` is populated
    with the solver marker + disclaimer. A point outside the atlas coverage
    ESCALATES (its von Mises → NaN), never extrapolates. ``dynamic=False``
    (default) uses the static model.

    Numeric inputs must be finite reals. Depth, length, tensions, section
    dimensions, material properties, periods, criteria and supplied capacities
    are positive. Offset percentages and current speeds are nonnegative 1-D
    sequences, possibly empty. Wave heights, response amplitudes, stand-off
    and hull drop are nonnegative. The shorter specified stroke governs.
    """
    if not isinstance(dynamic, bool) or not isinstance(constant_tension, bool):
        raise ValueError("dynamic and constant_tension must be boolean")
    if atlas_root is not None and not isinstance(atlas_root, Path):
        raise TypeError("atlas_root must be a Path")
    if not isinstance(mode, OperatingMode):
        raise TypeError("mode must be an OperatingMode")
    water_depth_m = _v.positive("water_depth_m", water_depth_m)
    length_m = _v.positive("length_m", length_m)
    tension_n = _v.positive("tension_n", tension_n)
    if bottom_tension_n is not None:
        bottom_tension_n = _v.positive("bottom_tension_n", bottom_tension_n)
    rao_angle_deg_per_m = _v.non_negative("rao_angle_deg_per_m", rao_angle_deg_per_m)
    rao_heave_m_per_m = _v.non_negative("rao_heave_m_per_m", rao_heave_m_per_m)
    if not isinstance(section, RiserSection) or not isinstance(criteria, EnvelopeCriteria):
        raise TypeError("section and criteria must be RiserSection and EnvelopeCriteria")
    if conductor is not None and not isinstance(conductor, ConductorInput):
        raise TypeError("conductor must be a ConductorInput")
    for name in ("flexjoint_angle_mean_deg", "flexjoint_angle_max_deg", "von_mises_design_factor"):
        _v.positive(name, getattr(criteria, name))
    for pipe in (section, conductor):
        if pipe is not None:
            for name in ("outer_diameter_m", "wall_thickness_m", "youngs_modulus_pa"):
                _v.positive(name, getattr(pipe, name))
    _v.positive("smys_pa", section.smys_pa)
    if section.drag_diameter_m is not None:
        _v.positive("drag_diameter_m", section.drag_diameter_m)
    if conductor is not None:
        _v.positive("soil_modulus_n_per_m2", conductor.soil_modulus_n_per_m2)
        _v.non_negative("stand_off_m", conductor.stand_off_m)
    if rig_limits is None:
        rig_limits = RigEnvelopeLimits()
    elif not isinstance(rig_limits, RigEnvelopeLimits):
        raise TypeError("rig_limits must be RigEnvelopeLimits")
    for name in ("moonpool_half_min_m", "conductor_moment_capacity_kn_m", "flexjoint_angle_rating_deg"):
        if getattr(rig_limits, name) is not None:
            _v.positive(name, getattr(rig_limits, name))
    if rig_limits.ufj_to_hull_bottom_m is not None:
        _v.non_negative("ufj_to_hull_bottom_m", rig_limits.ufj_to_hull_bottom_m)
    strokes = [_v.positive(name, getattr(rig_limits, name))
               for name in ("tj_stroke_m", "tensioner_stroke_m")
               if getattr(rig_limits, name) is not None]
    stroke_avail = min(strokes, default=None)
    dyn_atlas = None
    dyn_escalated = 0
    if dynamic:
        from digitalmodel.parametric.atlas import Atlas
        from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT

        dyn_atlas = Atlas.load(atlas_root or DEFAULT_ATLAS_ROOT, DYNAMIC_ATLAS_BASENAME)
    offsets = _v.non_negative_values("offsets_pct", offsets_pct)
    currents = _v.non_negative_values("current_speeds_mps", current_speeds_mps)
    if offsets.ndim != 1 or currents.ndim != 1:
        raise ValueError("offsets_pct and current_speeds_mps must be one-dimensional")
    seas = tuple(seastates)
    if not all(isinstance(sea, SeaState) for sea in seas):
        raise TypeError("seastates must contain SeaState records")
    seas = tuple(
        SeaState(_v.non_negative("sea.hs_m", sea.hs_m), _v.positive("sea.tp_s", sea.tp_s))
        for sea in seas
    )
    shape = (offsets.size, currents.size, len(seas))

    util = {
        k: np.full(shape, np.nan)
        for k in ("flexjoint_angle", "von_mises", "stroke", "moonpool", "wh_moment")
    }
    # Current drag acts on the hydrodynamic diameter (foam OD on a foamed joint,
    # #4873); stiffness and stress use the steel section.
    diameter = section.hydrodynamic_diameter_m

    small_angle = np.zeros((offsets.size, currents.size), dtype=bool)
    tension_model = "constant" if constant_tension else "varying"
    for i, off_pct in enumerate(offsets):
        x_offset = watch_circle_radius_m(float(off_pct), water_depth_m)
        setdown = x_offset**2 / (2.0 * length_m)
        for j, u in enumerate(currents):
            w = CurrentProfile(float(u)).drag_load_n_per_m(diameter)
            resp = solve_static_response(
                length_m=length_m,
                top_offset_m=x_offset,
                tension_n=tension_n,
                ei_nm2=section.ei_nm2,
                current_load_n_per_m=w,
                bottom_tension_n=bottom_tension_n,
                constant_tension=constant_tension,
            )
            small_angle[i, j] = resp.small_angle_exceeded
            static_angle_deg = max(abs(resp.angle_lower_deg), abs(resp.angle_upper_deg))
            vm = _von_mises_utilisation(
                section, resp, tension_n, criteria.von_mises_design_factor
            )
            # Wellhead/conductor moment (#1345): the riser lower-flex-joint shear
            # over the BOP/LMRP stand-off arm loads the conductor below mudline.
            wh_moment_knm = None
            if conductor is not None:
                wh_moment_knm = (
                    solve_conductor_moment(
                        shear_n=resp.shear_lower_n,
                        stand_off_m=conductor.stand_off_m,
                        soil_modulus_n_per_m2=conductor.soil_modulus_n_per_m2,
                        ei_nm2=conductor.ei_nm2,
                    ).max_moment_nm
                    / 1000.0
                )
            # Flex-joint max limit = governing min(16Q operating limit, per-rig
            # hardware angular rating) when the rating is present (#1345).
            fj_max_limit = criteria.flexjoint_angle_max_deg
            if rig_limits.flexjoint_angle_rating_deg is not None:
                fj_max_limit = min(fj_max_limit, rig_limits.flexjoint_angle_rating_deg)
            for k, sea in enumerate(seas):
                dyn_angle = rao_angle_deg_per_m * sea.hs_m
                total_angle = static_angle_deg + dyn_angle
                # governing of the mean-limit (static) and max-limit (total) checks
                util["flexjoint_angle"][i, j, k] = max(
                    static_angle_deg / criteria.flexjoint_angle_mean_deg,
                    total_angle / fj_max_limit,
                )
                if (
                    wh_moment_knm is not None
                    and rig_limits.conductor_moment_capacity_kn_m
                ):
                    util["wh_moment"][i, j, k] = (
                        wh_moment_knm / rig_limits.conductor_moment_capacity_kn_m
                    )
                util["von_mises"][i, j, k] = vm
                if dyn_atlas is not None:
                    pred = dyn_atlas.predict(
                        {
                            "mode": mode.value,
                            "offset_pct": float(off_pct),
                            "current_speed_mps": float(u),
                            "hs_m": sea.hs_m,
                            "tp_s": sea.tp_s,
                        }
                    )
                    if pred.in_range:
                        util["von_mises"][i, j, k] = vm * pred.value
                    else:
                        util["von_mises"][
                            i, j, k
                        ] = np.nan  # escalate, never extrapolate
                        dyn_escalated += 1
                heave = rao_heave_m_per_m * sea.hs_m
                if stroke_avail is not None:
                    util["stroke"][i, j, k] = (setdown + heave) / stroke_avail
                if (
                    rig_limits.moonpool_half_min_m
                    and rig_limits.ufj_to_hull_bottom_m is not None
                ):
                    allow = (
                        rig_limits.moonpool_half_min_m
                        - DEFAULT_MOONPOOL_CLEARANCE_MARGIN_M
                    )
                    displacement = _moonpool_displacement_m(
                        rig_limits.ufj_to_hull_bottom_m,
                        abs(resp.angle_upper_deg) + dyn_angle,
                    )
                    util["moonpool"][i, j, k] = (
                        displacement / allow if allow > 0 else np.inf
                    )

    # Apply the mode's active-limit set: limits not gating this mode -> NaN
    # (excluded from governing/allowable), per envelope_modes.yml.
    active = _mode_active_limits().get(mode.value, set(util.keys()))
    for k in list(util):
        if k not in active:
            util[k][:] = np.nan

    stacked_names = list(util.keys())
    stacked = np.stack([util[k] for k in stacked_names], axis=-1)  # (..., n_limits)
    with np.errstate(invalid="ignore"):
        gov_idx = np.nanargmax(np.where(np.isnan(stacked), -np.inf, stacked), axis=-1)
        governing = np.array(stacked_names, dtype=object)[gov_idx]
        allowable = (
            np.nanmax(np.where(np.isnan(stacked), -np.inf, stacked), axis=-1) <= 1.0
        )

    # Stress is required in every mode. An uncovered prediction cannot pass.
    allowable &= np.isfinite(util["von_mises"])
    if stroke_avail is not None and "stroke" in active:
        allowable &= np.isfinite(util["stroke"])
    dynamic_provenance = None
    if dyn_atlas is not None:
        from digitalmodel.parametric.query import SCREENING_DISCLAIMER

        solver = dyn_atlas.provenance.get("solver", {}) or {}
        dynamic_provenance = {
            "applies_to": "von_mises",
            "atlas_id": dyn_atlas.atlas_id,
            "solver_licensed": solver.get("licensed"),
            "solver_version": solver.get("version"),
            "escalated_points": dyn_escalated,
            "disclaimer": SCREENING_DISCLAIMER,
        }

    return EnvelopeResult(
        mode=mode,
        offsets_pct=offsets,
        current_speeds_mps=currents,
        seastates=seas,
        per_limit_utilisation=util,
        governing_limit=governing,
        allowable_mask=allowable,
        dynamic_provenance=dynamic_provenance,
        criteria_set=criteria.criteria_set,
        criteria_category=criteria.category,
        tension_model=tension_model,
        small_angle_exceeded=small_angle,
    )
