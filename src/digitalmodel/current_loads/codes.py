"""Code bases for current drag on a circular member, and the reference-case spread.

Each basis pairs a profile rule with a drag coefficient taken from the register
(``data/current_basis_register.yml``). Clause references there are marked
``to verify`` until read against the document; the register's ``source`` field
records where each ``confirmed`` entry was read.

Reference case (issue #5003): vertical cylinder, D = 1 m, surface current
1.0 m/s, water depth 100 m, member from surface to seabed.
"""

from __future__ import annotations

import math
import warnings
from dataclasses import dataclass
from typing import Callable

from digitalmodel.common import validate
from digitalmodel.current_loads.loads import MemberLoad, member_load, reynolds_number
from digitalmodel.current_loads.profiles import (
    CurrentProfile,
    PowerLawProfile,
    linear_shear_profile,
    slab_profile,
)
from digitalmodel.current_loads.sources import load_register

NOT_ESTABLISHED = "not established"
REFERENCE_CASE = {"diameter": 1.0, "surface_speed": 1.0, "water_depth": 100.0}


def dnv_cd_steady(roughness_ratio: float) -> float:
    """DNV-RP-C205 steady-flow drag coefficient of a circular cylinder, C_DS(Delta).

    Delta = k/D. Post-critical Reynolds number. Register keys ``dnv.cd.steady_*``.
    """
    reg = load_register()
    if roughness_ratio < 0 or not math.isfinite(roughness_ratio):
        raise ValueError("roughness_ratio must be finite and >= 0")
    smooth = float(reg["dnv.cd.steady_smooth"].require())
    rough = float(reg["dnv.cd.steady_rough"].require())
    if roughness_ratio < 1e-4:
        return smooth
    if roughness_ratio > 1e-2:
        return rough
    return (29.0 + 4.0 * math.log10(roughness_ratio)) / 20.0


class PostCriticalReynoldsWarning(UserWarning):
    """A DNV-RP-C205 Sec. 6.7.1.5 drag coefficient is used below its Reynolds range."""


def dnv_cd_reynolds_check(diameter: float, speed: float) -> dict[str, float | bool]:
    """Reynolds number against the Sec. 6.7.1.5 limit for C_DS(Delta).

    Returns ``reynolds``, ``reynolds_min`` (register key
    ``dnv.cd.steady_reynolds_min``) and ``below_range``. The kinematic viscosity
    is ``loads.NU_SEAWATER``.
    """
    re_min = float(load_register()["dnv.cd.steady_reynolds_min"].require())
    re = reynolds_number(speed, diameter)
    return {"reynolds": re, "reynolds_min": re_min, "below_range": not re > re_min}


ProfileRule = Callable[[float, float], CurrentProfile]


def _power_1_7(vs: float, d: float) -> CurrentProfile:
    alpha = float(load_register()["dnv.profile.tidal_exponent"].require())
    return PowerLawProfile(vs, d, alpha, label="power law 1/7")


def _dnv_wind(vs: float, d: float) -> CurrentProfile:
    d0 = float(load_register()["dnv.profile.wind_current_reference_depth"].require())
    p = linear_shear_profile(vs, d, 0.0, d0)
    return p


def _slab(vs: float, d: float) -> CurrentProfile:
    return slab_profile(vs, d)


PROFILE_RULES: dict[str, ProfileRule] = {
    "slab": _slab,
    "power_1_7": _power_1_7,
    "linear_shear": lambda vs, d: linear_shear_profile(vs, d, 0.0, None),
    "dnv_wind_linear_d0": _dnv_wind,
}


@dataclass(frozen=True)
class CodeBasis:
    code: str
    profile: str  # key of PROFILE_RULES
    profile_basis: str  # register key for the profile rule
    surface: str  # smooth / rough / input
    cd: float | None
    cd_basis: str  # register key or "input"
    note: str = ""
    component_only: bool = False  # one current component, not a total; left out of the spread

    def statuses(self) -> list[str]:
        reg = load_register()
        keys = [k for k in (self.profile_basis, self.cd_basis) if k in reg]
        return sorted({reg[k].clause_status for k in keys})


def reference_bases(cd_2sk: float | None = None) -> list[CodeBasis]:
    """Bases for the reference case.

    The register holds no circular-member Cd for API RP 2SK. Only an
    explicit caller input produces a numerical load for that row.
    """
    if cd_2sk is not None and (not math.isfinite(cd_2sk) or cd_2sk <= 0):
        raise ValueError(f"cd_2sk must be finite and > 0, got {cd_2sk}")
    reg = load_register()
    v = lambda k: float(reg[k].require())  # noqa: E731
    return [
        CodeBasis("DNV-RP-C205", "power_1_7", "dnv.profile.tidal_exponent", "smooth",
                  v("dnv.cd.steady_smooth"), "dnv.cd.steady_smooth", "tidal current"),
        CodeBasis("DNV-RP-C205", "power_1_7", "dnv.profile.tidal_exponent", "rough",
                  v("dnv.cd.steady_rough"), "dnv.cd.steady_rough", "tidal current"),
        CodeBasis("DNV-RP-C205", "dnv_wind_linear_d0", "dnv.profile.wind_current_reference_depth", "smooth",
                  v("dnv.cd.steady_smooth"), "dnv.cd.steady_smooth", "wind-generated component only, zero below d0 = 50 m",
                  component_only=True),
        CodeBasis("DNV-RP-C205", "dnv_wind_linear_d0", "dnv.profile.wind_current_reference_depth", "rough",
                  v("dnv.cd.steady_rough"), "dnv.cd.steady_rough", "wind-generated component only, zero below d0 = 50 m",
                  component_only=True),
        CodeBasis("API RP 2A-WSD", "slab", "api2a.profile.rule", "smooth",
                  v("api2a.cd.smooth"), "api2a.cd.smooth", "site-specific profile; slab chosen"),
        CodeBasis("API RP 2A-WSD", "slab", "api2a.profile.rule", "rough",
                  v("api2a.cd.rough"), "api2a.cd.rough", "site-specific profile; slab chosen"),
        CodeBasis("ISO 19902", "power_1_7", "iso19901.profile.rule", "smooth",
                  v("iso19902.cd.smooth"), "iso19902.cd.smooth", "site-specific profile; 1/7 power law chosen"),
        CodeBasis("ISO 19902", "power_1_7", "iso19901.profile.rule", "rough",
                  v("iso19902.cd.rough"), "iso19902.cd.rough", "site-specific profile; 1/7 power law chosen"),
        CodeBasis("API RP 2SK", "slab", "api2sk.profile.rule",
                  NOT_ESTABLISHED if cd_2sk is None else "input", cd_2sk,
                  "api2sk.cd.circular_member" if cd_2sk is None else "input",
                  "site-specific profile, slab chosen, Cd not held in register"),
    ]


@dataclass(frozen=True)
class SpreadRow:
    basis: CodeBasis
    load: MemberLoad | None
    f_surface: float | None  # N/m at s = 0


def evaluate(basis: CodeBasis, diameter: float, surface_speed: float, water_depth: float) -> SpreadRow:
    if basis.cd is None:
        return SpreadRow(basis, None, None)
    profile = PROFILE_RULES[basis.profile](surface_speed, water_depth)
    load = member_load(profile, diameter, basis.cd)
    f0 = 0.5 * load.rho * load.cd * load.diameter * profile.speed(0.0) ** 2
    return SpreadRow(basis, load, f0)


def reference_spread(cd_2sk: float | None = None, **case: float) -> list[SpreadRow]:
    """Evaluate every basis for the case.

    Finite real inputs require positive diameter and water depth [m],
    nonnegative surface speed [m/s] and a positive dimensionless cd_2sk
    when supplied. None leaves the API RP 2SK load unevaluated.

    Warns when a loaded part of either DNV profile falls outside the
    Sec. 6.7.1.5 Reynolds range, even if the surface is in range.
    """
    unknown = case.keys() - REFERENCE_CASE.keys()
    if unknown:
        raise ValueError(f"unknown reference case keys: {sorted(unknown)}")
    params = {**REFERENCE_CASE, **case}
    diameter = validate.positive("diameter", params["diameter"])
    speed = validate.non_negative("surface_speed", params["surface_speed"])
    depth = validate.positive("water_depth", params["water_depth"])
    if cd_2sk is not None:
        cd_2sk = validate.positive("cd_2sk", cd_2sk)
    check = dnv_cd_reynolds_check(diameter, speed)
    rows = [evaluate(b, diameter, speed, depth) for b in reference_bases(cd_2sk)]
    re, limit = check["reynolds"], check["reynolds_min"]
    if check["below_range"]:
        affected = "tidal and wind profiles from the surface"
    else:
        # Invert each monotone profile at V/V_surface = Re_min/Re_surface.
        # Tidal speed always reaches zero. Wind shear can extend past the bed.
        reg = load_register()
        alpha = float(reg["dnv.profile.tidal_exponent"].require())
        d0 = float(reg["dnv.profile.wind_current_reference_depth"].require())
        ratio = limit / re
        tidal = depth * (1 - ratio ** (1 / alpha))
        wind = d0 * (1 - ratio)
        affected = f"tidal from {tidal:.6g} m"
        if 1 - depth / d0 <= ratio:
            affected += f", wind from {wind:.6g} m"
    warnings.warn(
        f"Surface Reynolds number {re:.3g}. DNV-RP-C205 Sec. 6.7.1.5 drag "
        f"coefficients applied at Re <= {limit:.0e} on {affected}",
        PostCriticalReynoldsWarning,
        stacklevel=2,
    )
    return rows


def spread_summary(rows: list[SpreadRow]) -> dict[str, float]:
    """Max/min over total-current rows with a numerical load.

    Each counted force and moment must be a finite positive real (NumPy
    integers and floats included); NaN, infinity, None, booleans, time
    values, complex values, masked entries and text raise ValueError.
    """
    loads = [r.load for r in rows if not r.basis.component_only and r.load is not None]
    if not loads:
        raise ValueError("no total-current loads with a drag coefficient")
    # Loads are real and finite; booleans, time values and masked entries are refused.
    forces = validate.finite_values("total-current force", [load.force for load in loads]).tolist()
    moments = validate.finite_values("total-current moment", [load.moment_seabed for load in loads]).tolist()
    if min(forces) <= 0.0 or min(moments) <= 0.0:
        raise ValueError("a total-current load is zero, so the max/min ratio is undefined")
    return {
        "force_min": min(forces),
        "force_max": max(forces),
        "force_ratio": max(forces) / min(forces),
        "moment_min": min(moments),
        "moment_max": max(moments),
        "moment_ratio": max(moments) / min(moments),
    }


def spread_table_markdown(rows: list[SpreadRow]) -> str:
    lines = [
        "| Code | Profile | Surface | Cd | f at surface (N/m) | Total force (kN) | Moment about seabed (kN m) | Lever above seabed (m) | Clause status |",
        "|---|---|---|---|---|---|---|---|---|",
    ]
    for r in rows:
        b, ld = r.basis, r.load
        if ld is None:
            lines.append(f"| {b.code} | {b.profile} |" + f" {NOT_ESTABLISHED} |" * 7)
            continue
        lines.append(
            f"| {b.code} | {b.profile} | {b.surface} | {b.cd:.2f} | {r.f_surface:.1f} | "
            f"{ld.force / 1e3:.2f} | {ld.moment_seabed / 1e3:.1f} | {ld.lever_above_seabed:.2f} | "
            f"{', '.join(b.statuses()) or 'input'}{' (component only)' if b.component_only else ''} |"
        )
    return "\n".join(lines)


def spread_by_step(rows: list[SpreadRow]) -> dict[str, dict[str, float]]:
    """Ratio caused by each step with the other held fixed (total-current rows only).

    ``profile``: slab over 1/7 power law at the same Cd.
    ``cd``: rough over smooth Cd with the same profile.
    """
    def select(profile: str, surface: str, cd: float | None = None) -> MemberLoad:
        matches = [r.load for r in rows if not r.basis.component_only and r.load is not None
                   and r.basis.profile == profile and r.basis.surface == surface
                   and (cd is None or r.load.cd == cd)]
        if not matches or any(load != matches[0] for load in matches[1:]):
            raise ValueError(f"spread needs an unambiguous {profile} {surface} load")
        return matches[0]

    slab = smooth = select("slab", "smooth")
    rough = select("slab", "rough")
    power = select("power_1_7", "smooth", slab.cd)
    if any(load.force <= 0 or load.moment_seabed <= 0 for load in (power, smooth)):
        raise ValueError("spread ratios require positive denominator loads")
    return {
        "profile": {"force": slab.force / power.force, "moment": slab.moment_seabed / power.moment_seabed},
        "cd": {"force": rough.force / smooth.force, "moment": rough.moment_seabed / smooth.moment_seabed},
    }
