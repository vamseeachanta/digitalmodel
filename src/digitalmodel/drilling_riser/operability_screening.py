"""Drilling-riser operability screening (#1283, epic #1279 child E).

Serves the pre-computed ``drilling_riser_operability`` atlas as a live go/no-go
screen, mirroring :mod:`digitalmodel.mooring_resilience.screening`. The atlas is
an EXACT node-cache; interpolation is used only for the in-range rail, and any
verdict that is *marginal* (the governing utilisation's confidence band straddles
1.0, from the per-interval local interpolation error) ESCALATES to the exact
analytical recompute rather than trusting an interpolated boundary call. An
out-of-range query escalates, never clamps.

Every verdict carries the atlas configuration it came from (water depth,
riser length, tension and section; #4870), including the steel strength and
stiffness the atlas was built with (#5351). The atlas holds a few generic
stack-ups at one fixed tension each. A caller that passes its own water depth,
tension or section receives ESCALATE when they differ from that configuration,
never a verdict for another riser. :func:`screen_operability_direct` runs the
exact envelope at the case's own depth, tension and section instead. Measured on 20 Dec 2026 (x86-64,
Python 3.12): median 2.8 ms and 95th percentile 6.8 ms per point over the
53,480 drilling cases of the fleet brute-force study, so the direct run is
preferred over adding depth and tension axes to the atlas. With the tension
varying along the riser (#4860) the unit-test point takes a median 3.8 ms.

> Screening tool only. The exact ``compute_operating_envelope`` run remains the
> document of record; the dynamic tier (drift-off / VIV) is separate.
"""
from __future__ import annotations

import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Optional

from digitalmodel.parametric.atlas import Atlas
from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT
from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit

BASENAME = "drilling_riser_operability"

OPERABLE = "OPERABLE"
INOPERABLE = "INOPERABLE"
ESCALATE = "ESCALATE"

_DISCLAIMER = (
    "Static analytical operability screen from a pre-computed atlas — not a "
    "certified deliverable. Marginal / out-of-range points escalate to the exact "
    "run. Dynamic amplification, drift-off and VIV are the solver tier."
)


@dataclass(frozen=True)
class OperabilityScreen:
    config: str
    offset_pct: float
    current_speed_mps: float
    governing_utilisation: Optional[float]  # None when out of range
    in_range: bool
    light: str          # OPERABLE | INOPERABLE | ESCALATE
    reason: str
    provenance: dict
    #: Configuration the verdict belongs to (#4870, #5351): water_depth_m,
    #: length_m, tension_n, outer_diameter_m, wall_thickness_m, drag_diameter_m,
    #: smys_pa, youngs_modulus_pa. Empty when the config token is not in the atlas.
    configuration: dict = field(default_factory=dict)


#: Relative tolerance for matching a caller's depth, tension or section to the
#: atlas configuration. The atlas values are exact band values, so only rounding
#: noise is accepted.
_MATCH_RTOL = 1e-6


def _atlas_material() -> dict:
    """Steel strength and stiffness the atlas is built with (#5351).

    ``operability_atlas.governing_utilisation`` builds each stack-up's
    :class:`~digitalmodel.drilling_riser.envelope.RiserSection` from its outer
    diameter and wall only, so the section takes the class defaults for
    ``smys_pa`` and ``youngs_modulus_pa``. They are read from the class here so
    that the two cannot drift apart silently.
    """
    from dataclasses import fields

    from digitalmodel.drilling_riser.envelope import RiserSection

    defaults = {f.name: f.default for f in fields(RiserSection)}
    return {"smys_pa": float(defaults["smys_pa"]),
            "youngs_modulus_pa": float(defaults["youngs_modulus_pa"])}


def atlas_configuration(config: str) -> dict:
    """Water depth, length, tension, section and steel of one atlas config token.

    Geometry, depth and tension are read from ``operability_configs.yml``, from
    which the atlas is built (the content fingerprint ties the committed atlas
    to that file); steel strength and stiffness are the section defaults the
    build uses (:func:`_atlas_material`). Only the stack-up prefix is used.
    An unknown stack-up returns an empty dict.
    """
    from digitalmodel.drilling_riser.operability_atlas import load_config

    stackup_name = str(config).split("__", 1)[0]
    stackup = load_config()["stackups"].get(stackup_name)
    if stackup is None:
        return {}
    from digitalmodel.drilling_riser.operability_atlas import stackup_bottom_tension_n

    od = float(stackup["outer_diameter_m"])
    return {
        "water_depth_m": float(stackup["water_depth_m"]),
        "length_m": float(stackup["length_m"]),
        "tension_n": float(stackup["tension_n"]),
        # Lower flex-joint tension from the stack-up weight (#4860).
        "bottom_tension_n": stackup_bottom_tension_n(stackup),
        "outer_diameter_m": od,
        "wall_thickness_m": float(stackup["wall_thickness_m"]),
        # The generic stack-ups are bare pipe: drag on the steel OD.
        "drag_diameter_m": float(stackup.get("drag_diameter_m", od)),
        **_atlas_material(),
    }


def _mismatches(configuration: dict, case: dict) -> list[str]:
    out = []
    for name, value in case.items():
        if value is None:
            continue
        held = configuration.get(name)
        if held is None or not math.isclose(float(value), held, rel_tol=_MATCH_RTOL):
            out.append(f"{name} {float(value):g} (atlas {held:g})" if held is not None
                       else f"{name} {float(value):g} (atlas has none)")
    return out


def _checked(rule, name: str, value) -> float:
    """Apply a ``common.validate`` rule; a non-real value raises ValueError (F32)."""
    try:
        return rule(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _real_not_nan(name: str, value) -> float:
    """A real number that is not NaN; +-inf stays, so it escalates as out of range."""
    number = _checked(_v.real, name, value)
    if math.isnan(number):
        raise ValueError(f"{name} must not be NaN")
    return number


def _atlas(atlas_root) -> Atlas:
    root = Path(atlas_root) if atlas_root is not None else DEFAULT_ATLAS_ROOT
    return Atlas.load(root, BASENAME)


def screen_operability(
    config: str,
    offset_pct: float,
    current_speed_mps: float,
    *,
    atlas_root=None,
    water_depth_m: Optional[float] = None,
    tension_n: Optional[float] = None,
    section=None,
    bottom_tension_n: Optional[float] = None,
) -> OperabilityScreen:
    """Screen one live ``(config, offset_pct, current_speed_mps)`` point.

    ``water_depth_m``, ``tension_n`` (top), ``bottom_tension_n`` and ``section`` (a
    :class:`~digitalmodel.drilling_riser.envelope.RiserSection`) describe the
    caller's own riser. Each one given is compared with the atlas
    configuration; any difference returns ESCALATE (``in_range=False``) with
    the differences in ``reason`` (#4870). The configuration is returned with
    every verdict.

    ``offset_pct`` and ``current_speed_mps`` must be real numbers and not NaN;
    a boolean or a string raises ValueError (F32). A negative or infinite value
    is outside the atlas axes and escalates.
    """
    offset_pct = _real_not_nan("offset_pct", offset_pct)
    current_speed_mps = _real_not_nan("current_speed_mps", current_speed_mps)
    atlas = _atlas(atlas_root)
    configuration = atlas_configuration(config)
    provenance = {
        "atlas_id": atlas.atlas_id,
        "standards": atlas.provenance.get("standards"),
        "tier": atlas.provenance.get("tier"),
        "disclaimer": _DISCLAIMER,
    }
    case = {"water_depth_m": water_depth_m, "tension_n": tension_n,
            "bottom_tension_n": bottom_tension_n}
    if section is not None:
        case.update(
            outer_diameter_m=section.outer_diameter_m,
            wall_thickness_m=section.wall_thickness_m,
            drag_diameter_m=section.hydrodynamic_diameter_m,
            smys_pa=section.smys_pa,
            youngs_modulus_pa=section.youngs_modulus_pa,
        )
    differences = _mismatches(configuration, case)
    if differences:
        return OperabilityScreen(
            config, offset_pct, current_speed_mps, None, False, ESCALATE,
            "case outside the atlas configuration: " + "; ".join(differences)
            + " — run screen_operability_direct",
            provenance, configuration,
        )
    point = {"config": config, "offset_pct": offset_pct, "current_speed_mps": current_speed_mps}
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return OperabilityScreen(
            config, offset_pct, current_speed_mps, None, False, ESCALATE,
            prediction.reason, provenance, configuration,
        )
    unavailable = atlas.validation_unavailable_reason
    if unavailable is not None:
        # #2118: an unknown interpolation error cannot support a verdict. The
        # point is inside the atlas coverage, so in_range stays True; the
        # missing evidence is named in reason and no utilisation is given.
        return OperabilityScreen(
            config, offset_pct, current_speed_mps, None, True, ESCALATE,
            f"held-out validation unavailable ({unavailable}) — run "
            "screen_operability_direct",
            provenance, configuration,
        )
    uc = prediction.value
    eps = atlas.local_error(point)
    lo, hi = uc * (1 - eps), uc * (1 + eps)
    if lo <= 1.0 <= hi:
        light, reason = ESCALATE, (
            f"governing utilisation {uc:.3f} band [{lo:.3f}, {hi:.3f}] straddles 1.0 "
            f"— recompute exact"
        )
    elif within_limit(uc, 1.0):
        light, reason = OPERABLE, f"governing utilisation {uc:.3f} <= 1.0"
    else:
        light, reason = INOPERABLE, f"governing utilisation {uc:.3f} > 1.0"
    return OperabilityScreen(
        config, offset_pct, current_speed_mps, uc, True, light, reason, provenance,
        configuration,
    )


def screen_operability_direct(
    *,
    section,
    water_depth_m: float,
    tension_n: float,
    offset_pct: float,
    current_speed_mps: float,
    mode: str = "drilling",
    length_m: Optional[float] = None,
    tj_stroke_m: Optional[float] = None,
    criteria=None,
    bottom_tension_n: Optional[float] = None,
    constant_tension: bool = False,
) -> OperabilityScreen:
    """Exact static envelope at the case's own depth, tension and section.

    ``tension_n`` is the upper flex-joint tension and ``bottom_tension_n`` the
    lower flex-joint tension (top tension less the submerged weight of riser
    and contents). ``constant_tension=True`` is the explicit choice of one
    constant tension, whose lower flex-joint angle is not conservative
    (#4860). Exactly one of the two is required.

    Runs :func:`~digitalmodel.drilling_riser.envelope.compute_operating_envelope`
    for one ``(offset_pct, current_speed_mps)`` point with the same static
    settings as the atlas build (no RAO terms, no moonpool limit) and returns
    the governing utilisation over the mode's active limits. ``length_m``
    defaults to the water depth. ``criteria`` defaults to the public factors
    the atlas uses (API RP 16Q 2/4 deg, API STD 2RD 0.67). No interpolation,
    so there is no confidence band; the configuration used is returned.

    Every number must be a real, finite value; a boolean or a string raises
    ValueError (F32). The offset and the current speed must be nonnegative
    (F33); depth, tensions, length and stroke must be positive. A case whose
    arithmetic leaves the float range raises ValueError (F34).
    """
    import numpy as np

    from digitalmodel.drilling_riser.envelope import (
        EnvelopeCriteria,
        OperatingMode,
        RigEnvelopeLimits,
        SeaState,
        compute_operating_envelope,
    )
    from digitalmodel.drilling_riser.operability_atlas import load_config

    offset_pct = _checked(_v.non_negative, "offset_pct", offset_pct)
    current_speed_mps = _checked(_v.non_negative, "current_speed_mps", current_speed_mps)
    water_depth_m = _checked(_v.positive, "water_depth_m", water_depth_m)
    tension_n = _checked(_v.positive, "tension_n", tension_n)
    if bottom_tension_n is not None:
        bottom_tension_n = _checked(_v.positive, "bottom_tension_n", bottom_tension_n)
    if length_m is not None:
        length_m = _checked(_v.positive, "length_m", length_m)
    if tj_stroke_m is not None:
        tj_stroke_m = _checked(_v.positive, "tj_stroke_m", tj_stroke_m)

    cfg_criteria = load_config()["criteria"]
    if criteria is None:
        criteria = EnvelopeCriteria(
            float(cfg_criteria["flexjoint_angle_mean_deg"]),
            float(cfg_criteria["flexjoint_angle_max_deg"]),
            float(cfg_criteria["von_mises_design_factor"]),
        )
    length = float(water_depth_m if length_m is None else length_m)
    try:
        result = compute_operating_envelope(
            section=section,
            water_depth_m=float(water_depth_m),
            length_m=length,
            tension_n=float(tension_n),
            criteria=criteria,
            offsets_pct=[float(offset_pct)],
            current_speeds_mps=[float(current_speed_mps)],
            seastates=[SeaState(hs_m=0.0, tp_s=1.0)],
            rig_limits=RigEnvelopeLimits(tj_stroke_m=tj_stroke_m),
            mode=OperatingMode(mode),
            bottom_tension_n=bottom_tension_n,
            constant_tension=constant_tension,
        )
    except (OverflowError, ZeroDivisionError) as exc:
        # F34: finite inputs whose arithmetic leaves the float range.
        raise ValueError(
            f"case outside the float range of the static envelope: {exc}"
        ) from exc
    cell = [v[0, 0, 0] for v in result.per_limit_utilisation.values()]
    configuration = {
        "water_depth_m": float(water_depth_m),
        "length_m": length,
        "tension_n": float(tension_n),
        "bottom_tension_n": None if bottom_tension_n is None else float(bottom_tension_n),
        "tension_model": result.tension_model,
        "outer_diameter_m": section.outer_diameter_m,
        "wall_thickness_m": section.wall_thickness_m,
        "drag_diameter_m": section.hydrodynamic_diameter_m,
        "smys_pa": float(section.smys_pa),
        "youngs_modulus_pa": float(section.youngs_modulus_pa),
    }
    provenance = {
        "atlas_id": None,
        "tier": "analytical-static (direct run)",
        "criteria": {
            "flexjoint_angle_mean_deg": criteria.flexjoint_angle_mean_deg,
            "flexjoint_angle_max_deg": criteria.flexjoint_angle_max_deg,
            "von_mises_design_factor": criteria.von_mises_design_factor,
        },
        "disclaimer": _DISCLAIMER,
    }
    token = f"direct__{OperatingMode(mode).value}"
    if all(math.isnan(v) for v in cell):
        return OperabilityScreen(
            token, offset_pct, current_speed_mps, None, False, ESCALATE,
            "no active limit computed at this point", provenance, configuration,
        )
    uc = float(np.nanmax(cell))
    if within_limit(uc, 1.0):
        light, reason = OPERABLE, f"governing utilisation {uc:.3f} <= 1.0 (direct run)"
    else:
        light, reason = INOPERABLE, f"governing utilisation {uc:.3f} > 1.0 (direct run)"
    return OperabilityScreen(
        token, offset_pct, current_speed_mps, uc, True, light, reason, provenance,
        configuration,
    )
