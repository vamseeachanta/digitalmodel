# ABOUTME: Production casing design checks — load cases (tubing leak, frac
# ABOUTME: screen-out, evacuation collapse), design factors, NACE sour screen.
"""Production casing design-check layer on top of the API 5C3 ratings.

:mod:`~digitalmodel.well.tubulars.casing` computes what a casing *product* can
take (burst / collapse / body-yield ratings).  This module computes what the
*well* asks of it and judges the margin:

* **Load cases** as piecewise-linear pressure profiles vs depth — tubing leak
  (shut-in tubing pressure on the packer fluid), injection down casing / frac
  screen-out (surface pressure on the injected-fluid gradient), the standard
  external profile for burst (mud to TOC, cement mix-water to the outer shoe,
  pore pressure below) and full-evacuation collapse.
* **Design factors** ``DF = rating / load >= DF_min`` per mode, evaluated over
  depth, reporting the minimum DF and its governing depth.  Default minimums
  follow the published operator practice in the source presentation (burst
  1.25, or 1.1 when SICP < 5,000 psi; collapse 1.1; tension 1.4 on yield;
  compression 1.2; Von Mises triaxial 1.25) and are fully configurable.
* **Stimulation checks** — maximum allowable frac surface pressure for a given
  burst design factor, plus the ballooning and cooling tension adders that a
  frac applies to the string.
* **Sour-service screen** per NACE MR0175 / ISO 15156 — H2S partial-pressure
  threshold (0.05 psia) with the 65 psia (gas) / 265 psia (oil) total-pressure
  qualifiers, and the per-grade minimum service temperatures.
* **Connection classes** — STC / LTC / BTC / MTC / IJ / FJ with tension
  efficiencies relative to the pipe body and the ultimate-vs-yield basis note.

Source: B. Hansen (Devon Energy), *Production Casing Design Considerations*,
EPA Hydraulic Fracturing Technical Workshop — Session 2: Well Design, 2011.
Rating formulas per API 5C3 / API TR 5C3; sour limits per NACE MR0175 Table A.3.

Worked example preserved as a golden test: 5-1/2" 23# P110 Barlow burst
``0.875 * 2 * 110,000 * 0.415 / 5.5 = 14,525 -> 14,520 psi`` (API rounding to
the nearest 10 psi).
"""
from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import dataclass, field
from typing import Optional, Sequence

import numpy as np

from digitalmodel.well.tubulars.casing import Casing, collapse_pressure
from digitalmodel.well.tubulars.design_envelope import (
    compute_hoop_stress,
    compute_vme_stress,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v
from digitalmodel.well.gas_column import shut_in_wellhead_pressure

SOURCE_REFERENCE = (
    "Hansen (Devon Energy), EPA Hydraulic Fracturing Technical Workshop, "
    "Session 2: Well Design, 2011; API 5C3 / NACE MR0175"
)

#: Pressure gradient of a fluid column, psi/ft per lb/gal (industry 0.052).
PPG_TO_PSI_PER_FT = 0.052

#: Density of steel expressed in ppg-equivalent for the buoyancy factor.
STEEL_DENSITY_PPG = 65.4

#: Default dry-gas static gradient used to translate reservoir pressure to a
#: shut-in surface pressure when no gas PVT is available, psi/ft.
DEFAULT_GAS_GRADIENT_PSI_FT = 0.1

# Steel elastic constants for the frac tension adders.
_STEEL_E_PSI = 30.0e6
_STEEL_POISSON = 0.30
_STEEL_ALPHA_PER_F = 6.9e-6


# ---------------------------------------------------------------------------
# API rounding conventions (API 5C3 published-rating presentation)
# ---------------------------------------------------------------------------
def api_round_pressure_psi(p_psi: float) -> float:
    """Round a pressure rating to the nearest 10 psi (API convention)."""
    return round(p_psi / 10.0) * 10.0


def api_round_force_lbf(f_lbf: float) -> float:
    """Round an axial rating to the nearest 1,000 lbf (API convention)."""
    return round(f_lbf / 1000.0) * 1000.0


# ---------------------------------------------------------------------------
# Pressure profiles (piecewise linear in depth)
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class PressureProfile:
    """Piecewise-linear pressure at strictly increasing true vertical depths."""

    depths_ft: tuple[float, ...]
    pressures_psi: tuple[float, ...]
    label: str = ""

    def __post_init__(self) -> None:
        if len(self.depths_ft) != len(self.pressures_psi):
            raise ValueError("depths and pressures must have equal length")
        if len(self.depths_ft) < 2:
            raise ValueError("a profile needs at least two anchor points")
        # Interpolation at a repeated depth can hide one side of a pressure step.
        depths = tuple(_v.finite("depths_ft", d) for d in self.depths_ft)
        if any(b <= a for a, b in zip(depths, depths[1:])):
            raise ValueError("depths_ft must be strictly increasing")

    def at(self, depth_ft: "float | np.ndarray") -> np.ndarray:
        """Interpolate the profile at one or more depths (ft)."""
        return np.interp(depth_ft, self.depths_ft, self.pressures_psi)


def fluid_column_profile(density_ppg: float, td_ft: float,
                         surface_pressure_psi: float = 0.0,
                         label: str = "") -> PressureProfile:
    """A single fluid gradient from surface, optionally pressurized on top."""
    _v.non_negative("density_ppg", density_ppg)
    _v.positive("td_ft", td_ft)
    _v.non_negative("surface_pressure_psi", surface_pressure_psi)
    grad = PPG_TO_PSI_PER_FT * density_ppg
    return PressureProfile(
        (0.0, td_ft),
        (surface_pressure_psi, surface_pressure_psi + grad * td_ft),
        label or f"{density_ppg:g} ppg column",
    )


def shut_in_tubing_pressure(reservoir_pressure_psi: float,
                            reservoir_depth_ft: float,
                            gas_gradient_psi_ft: float =
                            DEFAULT_GAS_GRADIENT_PSI_FT) -> float:
    """Shut-in tubing pressure: reservoir pressure minus the gas column."""
    _v.non_negative("reservoir_pressure_psi", reservoir_pressure_psi)
    _v.non_negative("reservoir_depth_ft", reservoir_depth_ft)
    _v.non_negative("gas_gradient_psi_ft", gas_gradient_psi_ft)
    return reservoir_pressure_psi - gas_gradient_psi_ft * reservoir_depth_ft


def gas_column_gradient_psi_ft(
    reservoir_pressure_psia: float,
    reservoir_depth_ft: float,
    bottom_temperature_f: float,
    surface_temperature_f: float,
    composition: Mapping[str, float],
    step_ft: float = 100.0,
) -> float:
    """Average gradient of a real-gas column, ``(p_bh - WHP) / TVD``, psi/ft.

    Replaces ``DEFAULT_GAS_GRADIENT_PSI_FT`` in ``shut_in_tubing_pressure``,
    ``tubing_leak_internal_profile`` and ``ProductionCasingWell``: with this
    gradient the shut-in tubing pressure equals the stepwise wellhead
    pressure of ``digitalmodel.well.gas_column`` (Kay, Wichert-Aziz,
    Hall-Yarborough, linear temperature; issue #7827). The pressure is
    absolute (psia), because Z depends on it. ``reservoir_depth_ft`` must be
    positive: a zero-height column has no gradient.
    """
    _v.positive("reservoir_depth_ft", reservoir_depth_ft)
    whp = shut_in_wellhead_pressure(
        reservoir_pressure_psia, bottom_temperature_f, surface_temperature_f,
        reservoir_depth_ft, composition, step_ft)
    return (reservoir_pressure_psia - whp) / reservoir_depth_ft


def tubing_leak_internal_profile(
    reservoir_pressure_psi: float,
    reservoir_depth_ft: float,
    packer_fluid_ppg: float,
    td_ft: float,
    gas_gradient_psi_ft: float = DEFAULT_GAS_GRADIENT_PSI_FT,
) -> PressureProfile:
    """Internal burst profile for the tubing-leak load case.

    A near-surface tubing leak puts the shut-in tubing pressure (gas gradient
    extended up from the reservoir) on top of the packer/completion fluid, so
    the casing sees SITP + the completion-fluid column.
    """
    sitp = shut_in_tubing_pressure(reservoir_pressure_psi, reservoir_depth_ft,
                                   gas_gradient_psi_ft)
    return fluid_column_profile(packer_fluid_ppg, td_ft,
                                surface_pressure_psi=sitp,
                                label="tubing leak (SITP on packer fluid)")


def injection_internal_profile(surface_pressure_psi: float,
                               fluid_ppg: float,
                               td_ft: float) -> PressureProfile:
    """Internal burst profile for injection down casing / frac screen-out.

    Applied surface pressure on a static column of the injected fluid —
    friction down the casing is conservatively not subtracted, which is
    analogous to a screen-out during a frac job.
    """
    p = fluid_column_profile(fluid_ppg, td_ft,
                             surface_pressure_psi=surface_pressure_psi)
    return PressureProfile(p.depths_ft, p.pressures_psi,
                           "injection down casing (screen-out)")


def burst_external_profile(
    mud_ppg: float,
    toc_ft: float,
    outer_shoe_ft: float,
    td_ft: float,
    mix_water_ppg: float = 8.4,
    pore_ppg: Optional[float] = None,
) -> PressureProfile:
    """Standard external (backup) pressure profile for the burst load cases.

    Mud (or deteriorated mud) from surface to the top of cement, cement
    mix-water gradient (typically 8.3–8.6 ppg) from TOC to the outer casing
    shoe, and the pore-pressure profile from the outer shoe to the base of the
    production casing.  ``pore_ppg`` defaults to the mix-water gradient
    continued to TD when not given.
    """
    if not 0.0 <= toc_ft <= outer_shoe_ft <= td_ft:
        raise ValueError("require 0 <= TOC <= outer shoe <= TD")
    _v.non_negative("mud_ppg", mud_ppg)
    _v.non_negative("mix_water_ppg", mix_water_ppg)
    if pore_ppg is not None:
        _v.non_negative("pore_ppg", pore_ppg)
    mud_grad = PPG_TO_PSI_PER_FT * mud_ppg
    mix_grad = PPG_TO_PSI_PER_FT * mix_water_ppg
    pore_grad = PPG_TO_PSI_PER_FT * (pore_ppg if pore_ppg is not None
                                     else mix_water_ppg)
    p_toc = mud_grad * toc_ft
    p_shoe = p_toc + mix_grad * (outer_shoe_ft - toc_ft)
    p_td = p_shoe + pore_grad * (td_ft - outer_shoe_ft)
    depths = (0.0, toc_ft, outer_shoe_ft, td_ft)
    pressures = (0.0, p_toc, p_shoe, p_td)
    # Collapse duplicate anchor depths (e.g. TOC at surface) to keep the
    # profile strictly usable by np.interp.
    dedup = [(d, p) for i, (d, p) in enumerate(zip(depths, pressures))
             if i == 0 or d > depths[i - 1]]
    if len(dedup) == 1:
        dedup.append((td_ft if td_ft > 0 else 1.0, pressures[-1]))
    ds, ps = zip(*dedup)
    return PressureProfile(ds, ps, "external: mud / mix-water / pore")


def full_evacuation_internal_profile(td_ft: float) -> PressureProfile:
    """Zero internal pressure — severely depleted / blown-down well."""
    return PressureProfile((0.0, td_ft), (0.0, 0.0), "full evacuation")


# ---------------------------------------------------------------------------
# Design factors
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class DesignFactors:
    """Minimum acceptable design factors, ``DF = rating / load``.

    Defaults are the published operator minimums from the source presentation;
    override any of them to match a different company standard.  ``burst`` may
    be relaxed to ``burst_low_sicp`` when the shut-in casing pressure is below
    ``sicp_threshold_psi``.
    """

    burst: float = 1.25
    burst_low_sicp: float = 1.1
    sicp_threshold_psi: float = 5000.0
    collapse: float = 1.1
    tension: float = 1.4
    compression: float = 1.2
    triaxial: float = 1.25
    reference: str = SOURCE_REFERENCE

    def burst_for_sicp(self, sicp_psi: float) -> float:
        """The burst minimum applicable at a given shut-in casing pressure."""
        return (self.burst_low_sicp if sicp_psi < self.sicp_threshold_psi
                else self.burst)


@dataclass(frozen=True)
class ModeCheckResult:
    """Outcome of one design-factor check over the string."""

    mode: str
    rating: float
    max_load: float
    min_design_factor: float
    governing_depth_ft: float
    required_design_factor: float
    passes: bool
    load_case: str = ""
    #: Load at ``governing_depth_ft`` on the derated path (weight given, or a
    #: positive Pi in the axial term, constant Pi included), where the minimum
    #: DF need not sit at ``max_load``; None on the rounded table-rating path.
    governing_load: Optional[float] = None

    def as_dict(self) -> dict:
        out = {
            "mode": self.mode,
            "load_case": self.load_case,
            "rating": self.rating,
            "max_load": self.max_load,
            "min_design_factor": self.min_design_factor,
            "governing_depth_ft": self.governing_depth_ft,
            "required_design_factor": self.required_design_factor,
            "passes": self.passes,
        }
        if self.governing_load is not None:
            out["governing_load"] = self.governing_load
        return out


def _depth_grid(td_ft: float, profiles: Sequence[PressureProfile],
                n: int = 201) -> np.ndarray:
    """A depth grid including every profile anchor (kinks are candidates)."""
    pts = set(np.linspace(0.0, td_ft, n).tolist())
    for prof in profiles:
        pts.update(d for d in prof.depths_ft if 0.0 <= d <= td_ft)
    return np.array(sorted(pts))


def check_burst(casing_product: Casing,
                internal: PressureProfile,
                external: PressureProfile,
                td_ft: float,
                factors: DesignFactors = DesignFactors(),
                sicp_psi: Optional[float] = None) -> ModeCheckResult:
    """Burst design-factor check: rating vs net internal pressure with depth."""
    rating = api_round_pressure_psi(casing_product.burst_psi)
    z = _depth_grid(td_ft, (internal, external))
    net = internal.at(z) - external.at(z)
    required = (factors.burst if sicp_psi is None
                else factors.burst_for_sicp(sicp_psi))
    return _pressure_mode_result("burst", rating, net, z, required,
                                 internal.label)


def reduced_yield_under_tension(min_yield_psi: float,
                                axial_stress_psi: float) -> float:
    """Axial-stress-equivalent yield for combined loading (API 5C3).

    ``Ypa = Yp * (sqrt(1 - 0.75*(sa/Yp)^2) - 0.5*sa/Yp)`` for a tensile axial
    stress ``sa``.  Compressive axial stress (``sa < 0``) is conservatively
    treated as zero derating here; axial stress at or beyond yield returns 0.
    """
    _v.positive("min_yield_psi", min_yield_psi)
    _v.finite("axial_stress_psi", axial_stress_psi)
    ratio = axial_stress_psi / min_yield_psi
    if ratio <= 0.0:
        return min_yield_psi
    if ratio >= 1.0:
        return 0.0
    return min_yield_psi * (math.sqrt(1.0 - 0.75 * ratio ** 2) - 0.5 * ratio)


def collapse_pressure_under_tension(od_in: float, wt_in: float,
                                    min_yield_psi: float,
                                    axial_stress_psi: float
                                    ) -> tuple[float, str]:
    """API 5C3 collapse pressure derated for axial tension.

    Re-evaluates the four-regime collapse formulas (constants and regime
    boundaries included) at the reduced yield ``Ypa`` — the standard API 5C3
    combined-loading treatment.  Zero or compressive axial stress reproduces
    the uniaxial rating exactly.
    """
    _v.positive("od_in", od_in)
    _v.positive("wt_in", wt_in)
    ypa = reduced_yield_under_tension(min_yield_psi, axial_stress_psi)
    if ypa <= 0.0:
        return 0.0, "yield-exhausted"
    return collapse_pressure(od_in, wt_in, ypa)


# API TR 5C3 Addendum (2015), §8.4.6, Eq. 42.
_MIN_COMBINED_YIELD_PSI = 24_000.0
COLLAPSE_EDITIONS = ("tr5c3_2015", "bulletin_1994")


def check_collapse(casing_product: Casing,
                   external: PressureProfile,
                   td_ft: float,
                   internal: Optional[PressureProfile] = None,
                   factors: DesignFactors = DesignFactors(),
                   weight_ppf: Optional[float] = None,
                   mud_ppg_for_buoyancy: Optional[float] = None,
                   edition: str = "tr5c3_2015",
                   axial_end_force_lbf: float = 0.0
                   ) -> ModeCheckResult:
    """Collapse design-factor check: rating vs net external pressure.

    Supply a Casing, PressureProfile inputs and DesignFactors. All numeric
    inputs and profile anchors must be finite real values. Depth and the
    collapse factor must be positive, and weight nonnegative if supplied.
    ``internal`` defaults to full evacuation (zero pressure inside).  When
    ``weight_ppf`` is given, the collapse rating is derated for the buoyed
    string tension at each depth per API 5C3 combined loading
    (:func:`collapse_pressure_under_tension`). If supplied, ``mud_ppg_for_buoyancy``
    must be nonnegative and below steel density (65.4 ppg). Omit it to use
    in-air weight. ``axial_end_force_lbf`` (finite real, lbf, positive =
    tension) is a constant force at the string bottom, such as a free-seal
    end force, added to the weight hanging below each depth; a nonzero value
    needs ``weight_ppf``. A net compressive axial stress gives the uniaxial
    rating (no compression credit).

    ``edition`` selects the internal-pressure treatment (issue #6015):

    * ``"tr5c3_2015"`` (default, API TR 5C3 2015 Addendum): load ``Po - Pi``;
      the rating is evaluated at the equivalent yield ``Ypa`` with
      ``(Sa + Pi)`` as the axial stress. ``Sa`` includes the signed end force
      and hanging weight when ``weight_ppf`` is given, else 0.
    * ``"bulletin_1994"`` (API Bulletin 5C3, 1994, Formula 9): load
      ``Pe = Po - (1 - 2/(D/t)) Pi``; ``Ypa`` uses ``Sa`` only.

    With zero internal pressure both editions give the same result.

    Without weight and without a positive ``Pi`` in the axial term (always
    the case for ``"bulletin_1994"``) the rating is the 10 psi rounded table
    value.  Otherwise (tension or ``Pi`` derating, even a constant ``Pi``) the
    rating is evaluated per depth at full precision for the governing-depth
    selection, the design factor and the verdict, and reported unrounded in
    ``rating``.  The minimum is sought on the depth grid, the profile
    anchors and the depths where the regime differs between neighbouring
    grid points (a regime window inside one interval only raises the
    rating, so it is not bisected). Both editions use the same collapse
    equations. Below 24,000 psi equivalent yield anywhere in the string,
    resistance is not established. The result fails with NaN rating and
    design factor at the depth of peak effective stress. ``max_load`` is the
    largest net load over the string and ``governing_load`` is the load at
    the governing depth.
    """
    if not isinstance(casing_product, Casing):
        raise TypeError("casing_product must be a Casing")
    if not isinstance(factors, DesignFactors):
        raise TypeError("factors must be DesignFactors")
    _v.positive("collapse", factors.collapse)
    if not isinstance(edition, str) or edition not in COLLAPSE_EDITIONS:
        raise ValueError(f"edition must be one of {COLLAPSE_EDITIONS}, "
                         f"got {edition!r}")
    td_ft = _v.positive("td_ft", td_ft)
    if weight_ppf is not None:
        weight_ppf = _v.non_negative("weight_ppf", weight_ppf)
    axial_end_force_lbf = _v.finite("axial_end_force_lbf", axial_end_force_lbf)
    if axial_end_force_lbf != 0.0 and weight_ppf is None:
        raise ValueError("axial_end_force_lbf needs weight_ppf")
    bf = (buoyancy_factor(mud_ppg_for_buoyancy)
          if mud_ppg_for_buoyancy is not None else 1.0)
    if internal is None:
        internal = full_evacuation_internal_profile(td_ft)
    for profile in (internal, external):
        if not isinstance(profile, PressureProfile):
            raise TypeError("internal and external must be PressureProfile instances")
        _v.finite_values("pressures_psi", profile.pressures_psi)
    z = _depth_grid(td_ft, (internal, external))
    pi_factor = 0.0 if edition == "bulletin_1994" else 1.0

    def net_load(depths: np.ndarray) -> np.ndarray:
        po = np.asarray(external.at(depths), dtype=float)
        pi = np.asarray(internal.at(depths), dtype=float)
        if not (np.all(np.isfinite(po)) and np.all(np.isfinite(pi))):
            raise ValueError("pressure profiles must be finite")
        if edition == "bulletin_1994":
            dt = casing_product.od_in / casing_product.wt_in
            return po - (1.0 - 2.0 / dt) * pi
        return po - pi

    net = net_load(z)
    if weight_ppf is None and not (
            pi_factor > 0.0 and np.any(internal.at(z) > 0.0)):
        rating = api_round_pressure_psi(casing_product.collapse_psi)
        return _pressure_mode_result("collapse", rating, net, z,
                                     factors.collapse, external.label)

    tag = "internal-pressure-derated" if weight_ppf is None else "tension-derated"
    weight_per_ft = (weight_ppf or 0.0) * bf
    area = casing_product.metal_area_in2
    yp = casing_product.grade.min_yield_psi

    def effective_stress(depth):
        force = weight_per_ft * (td_ft - depth) + axial_end_force_lbf
        return force / area + pi_factor * internal.at(depth)

    # Stress is linear between profile anchors, all of which are in z.
    # Check its maximum before evaluating any derated regime equations.
    stresses = effective_stress(z)
    peak = int(np.argmax(stresses))
    stress = float(stresses[peak])
    equivalent = reduced_yield_under_tension(yp, stress)
    if equivalent < _MIN_COMBINED_YIELD_PSI:
        reason = ("tensile yield exhausted" if stress >= yp else
                  f"equivalent yield {equivalent:,.2f} psi below API TR 5C3 "
                  f"§8.4.6 minimum {_MIN_COMBINED_YIELD_PSI:,.0f} psi")
        return ModeCheckResult(
            mode="collapse", rating=math.nan, max_load=float(np.max(net)),
            min_design_factor=math.nan, governing_depth_ft=float(z[peak]),
            governing_load=float(net[peak]), required_design_factor=factors.collapse,
            passes=False, load_case=f"{external.label} ({tag}); "
            f"collapse resistance not established: {reason}")

    def rate(depth: float) -> tuple[float, str]:
        # Full precision: a rating rounded to 10 psi is a step function of
        # depth, so a grid can miss a step and a redundant profile anchor can
        # flip the verdict (PR #6075 review).  Round for display only.
        s = float(effective_stress(depth))
        return collapse_pressure_under_tension(
            casing_product.od_in, casing_product.wt_in, yp, s)

    rated = [rate(float(d)) for d in z]
    # The axial stress is linear between grid points (every profile anchor is
    # one), but the rating has a kink where the regime changes, and the
    # minimum design factor can sit on it (PR #6075 review, round 5).  Bisect
    # each interval whose end regimes differ and add the boundary depths.
    extra = []
    for k in range(len(z) - 1):
        if rated[k][1] == rated[k + 1][1]:
            continue
        lo, hi, regime_lo = float(z[k]), float(z[k + 1]), rated[k][1]
        for _ in range(60):
            mid = 0.5 * (lo + hi)
            if mid in (lo, hi):
                break
            if rate(mid)[1] == regime_lo:
                lo = mid
            else:
                hi = mid
        extra.extend((lo, hi))
    if extra:
        z = np.array(sorted(set(z.tolist()) | set(extra)))
        rated = [rate(float(d)) for d in z]
        net = net_load(z)
    ratings = np.array([r for r, _ in rated])
    df = np.where(net > 0.0, ratings / np.maximum(net, 1e-12), math.inf)
    i = int(np.argmin(df))
    min_df = float(df[i])
    return ModeCheckResult(mode="collapse", rating=float(ratings[i]),
                           max_load=float(np.max(net)),
                           min_design_factor=min_df,
                           governing_depth_ft=float(z[i]),
                           required_design_factor=factors.collapse,
                           passes=within_limit(factors.collapse, min_df),
                           load_case=f"{external.label} ({tag})",
                           governing_load=float(net[i]))


def _pressure_mode_result(mode: str, rating: float, net: np.ndarray,
                          z: np.ndarray, required: float,
                          load_case: str) -> ModeCheckResult:
    net = np.asarray(net, dtype=float)
    i = int(np.argmax(net))
    max_load = float(net[i])
    if max_load <= 0.0:
        df = math.inf
    else:
        df = rating / max_load
    return ModeCheckResult(mode=mode, rating=rating, max_load=max_load,
                           min_design_factor=df,
                           governing_depth_ft=float(z[i]),
                           required_design_factor=required,
                           passes=within_limit(required, df), load_case=load_case)


# ---------------------------------------------------------------------------
# Axial loads
# ---------------------------------------------------------------------------
def buoyancy_factor(mud_ppg: float) -> float:
    """Buoyancy factor for hanging steel, valid for 0 <= mud_ppg < 65.4."""
    mud_ppg = _v.in_range("mud_ppg", mud_ppg, 0.0, STEEL_DENSITY_PPG,
                          high_inclusive=False)
    return 1.0 - mud_ppg / STEEL_DENSITY_PPG


def axial_load_profile(weight_ppf: float, td_ft: float, mud_ppg: float,
                       extra_tension_lbf: float = 0.0,
                       n: int = 201) -> tuple[np.ndarray, np.ndarray]:
    """Buoyed-weight axial tension vs depth (positive = tension, lbf).

    Uses the buoyancy-factor method — tension at depth ``z`` is the buoyed
    weight of the string hanging below, plus any surface-applied overpull or
    frac-induced adders passed via ``extra_tension_lbf``.
    """
    _v.non_negative("weight_ppf", weight_ppf)
    _v.positive("td_ft", td_ft)
    _v.finite("extra_tension_lbf", extra_tension_lbf)
    z = np.linspace(0.0, td_ft, n)
    tension = weight_ppf * (td_ft - z) * buoyancy_factor(mud_ppg)
    return z, tension + extra_tension_lbf


def ballooning_tension_delta_lbf(delta_internal_psi: float,
                                 casing_product: Casing) -> float:
    """Tension increase from ballooning under raised internal pressure.

    Poisson (ballooning) effect for a string fixed at both ends:
    ``dF = 2 * nu * dP_i * A_i``.  During a frac the internal pressure rise
    balloons the casing and adds tension.
    """
    a_i = math.pi / 4.0 * casing_product.id_in ** 2
    return 2.0 * _STEEL_POISSON * delta_internal_psi * a_i


def cooling_tension_delta_lbf(delta_temp_f: float,
                              casing_product: Casing) -> float:
    """Tension increase from cooling (frac fluid is colder than the well).

    Thermal contraction restrained by the cemented string:
    ``dF = E * alpha * dT * A_steel`` for a temperature *drop* ``delta_temp_f``
    (pass the positive number of degrees cooled).
    """
    return (_STEEL_E_PSI * _STEEL_ALPHA_PER_F * delta_temp_f
            * casing_product.metal_area_in2)


def check_tension(casing_product: Casing, weight_ppf: float, td_ft: float,
                  mud_ppg: float, extra_tension_lbf: float = 0.0,
                  factors: DesignFactors = DesignFactors()) -> ModeCheckResult:
    """Tension design-factor check on pipe-body yield (surface governs)."""
    rating = api_round_force_lbf(casing_product.body_yield_lbf)
    z, tension = axial_load_profile(weight_ppf, td_ft, mud_ppg,
                                    extra_tension_lbf)
    i = int(np.argmax(tension))
    max_load = float(tension[i])
    df = math.inf if max_load <= 0.0 else rating / max_load
    return ModeCheckResult(mode="tension", rating=rating, max_load=max_load,
                           min_design_factor=df,
                           governing_depth_ft=float(z[i]),
                           required_design_factor=factors.tension,
                           passes=within_limit(factors.tension, df),
                           load_case="buoyed weight + adders")


def check_triaxial(casing_product: Casing,
                   internal: PressureProfile,
                   external: PressureProfile,
                   weight_ppf: float, td_ft: float, mud_ppg: float,
                   extra_tension_lbf: float = 0.0,
                   factors: DesignFactors = DesignFactors()) -> ModeCheckResult:
    """Von Mises triaxial design-factor check over the string.

    Thin-wall hoop stress from the net pressure plus the buoyed-weight axial
    stress, combined as a VME stress and compared with the minimum yield.
    """
    yp = casing_product.grade.min_yield_psi
    z = _depth_grid(td_ft, (internal, external))
    net = internal.at(z) - external.at(z)
    _, tension = axial_load_profile(weight_ppf, td_ft, mud_ppg,
                                    extra_tension_lbf, n=len(z))
    # axial_load_profile returns its own grid; recompute on z for alignment.
    tension = (weight_ppf * (td_ft - z) * buoyancy_factor(mud_ppg)
               + extra_tension_lbf)
    area = casing_product.metal_area_in2
    vme = np.array([
        compute_vme_stress(t / area,
                           compute_hoop_stress(p, casing_product.od_in,
                                               casing_product.id_in))
        for t, p in zip(tension, net)
    ])
    i = int(np.argmax(vme))
    max_vme = float(vme[i])
    df = math.inf if max_vme <= 0.0 else yp / max_vme
    return ModeCheckResult(mode="triaxial", rating=yp, max_load=max_vme,
                           min_design_factor=df,
                           governing_depth_ft=float(z[i]),
                           required_design_factor=factors.triaxial,
                           passes=within_limit(factors.triaxial, df),
                           load_case=internal.label)


# ---------------------------------------------------------------------------
# Stimulation (frac) checks
# ---------------------------------------------------------------------------
def max_frac_surface_pressure(
    casing_product: Casing,
    frac_fluid_ppg: float,
    external: PressureProfile,
    td_ft: float,
    factors: DesignFactors = DesignFactors(),
    design_factor: Optional[float] = None,
) -> float:
    """Maximum allowable frac surface pressure for the burst design factor.

    Solves ``DF = rating / (P_s + G_f z - p_ext(z)) >= DF_min`` for the
    surface pressure ``P_s`` — the tightest depth governs:
    ``P_s = min_z [ rating / DF_min - G_f z + p_ext(z) ]``.
    """
    td_ft = _v.positive("td_ft", td_ft)
    frac_fluid_ppg = _v.positive("frac_fluid_ppg", frac_fluid_ppg)
    df_min = _v.positive("design_factor", factors.burst if design_factor is None else design_factor)
    rating = api_round_pressure_psi(casing_product.burst_psi)
    grad = PPG_TO_PSI_PER_FT * frac_fluid_ppg
    z = _depth_grid(td_ft, (external,))
    allowable = rating / df_min - grad * z + external.at(z)
    return float(np.min(allowable))


# ---------------------------------------------------------------------------
# Sour service (NACE MR0175 / ISO 15156)
# ---------------------------------------------------------------------------
#: Minimum service temperature (deg F) for SSC resistance per NACE MR0175
#: Table A.3.  ``0`` = acceptable at all temperatures.  N80 quenched &
#: tempered (type Q) differs from N80 type 1 — both entries are provided.
NACE_MIN_SERVICE_TEMP_F: dict[str, float] = {
    "H40": 0.0, "J55": 0.0, "K55": 0.0, "M65": 0.0,
    "L80": 0.0,     # type 1
    "C90": 0.0,     # type 1
    "T95": 0.0,     # type 1
    "N80Q": 150.0, "C95": 150.0,
    "N80": 175.0, "P110": 175.0,
    "Q125": 225.0,
}

#: NACE MR0175 sour-service definition thresholds.
H2S_PARTIAL_PRESSURE_THRESHOLD_PSIA = 0.05
SOUR_TOTAL_PRESSURE_GAS_PSIA = 65.0
SOUR_TOTAL_PRESSURE_OIL_PSIA = 265.0


def h2s_partial_pressure_psia(h2s_ppm: float,
                              total_pressure_psia: float) -> float:
    """H2S partial pressure: ``ppm * total pressure / 1,000,000`` (psia)."""
    _v.non_negative("h2s_ppm", h2s_ppm)
    _v.non_negative("total_pressure_psia", total_pressure_psia)
    return h2s_ppm * total_pressure_psia / 1.0e6


@dataclass(frozen=True)
class SourServiceAssessment:
    """Outcome of the NACE MR0175 sour-service screen."""

    is_sour: bool
    h2s_partial_psia: float
    total_pressure_psia: float
    well_type: str
    acceptable_grades: tuple[str, ...] = ()
    reference: str = "NACE MR0175 / ISO 15156"


def sour_service_screen(h2s_ppm: float, total_pressure_psia: float,
                        well_type: str = "gas",
                        service_temp_f: Optional[float] = None
                        ) -> SourServiceAssessment:
    """Screen an environment for sour service and list acceptable grades.

    Sour service requires the H2S partial pressure to exceed 0.05 psia *and*
    the total pressure to exceed 65 psia for a gas well or 265 psia for an
    oil well.  When ``service_temp_f`` is given, the acceptable-grade list is
    filtered by the NACE minimum service temperatures.
    """
    wt = well_type.strip().lower()
    if wt not in ("gas", "oil"):
        raise ValueError("well_type must be 'gas' or 'oil'")
    pp = h2s_partial_pressure_psia(h2s_ppm, total_pressure_psia)
    p_min = (SOUR_TOTAL_PRESSURE_GAS_PSIA if wt == "gas"
             else SOUR_TOTAL_PRESSURE_OIL_PSIA)
    is_sour = (pp > H2S_PARTIAL_PRESSURE_THRESHOLD_PSIA
               and total_pressure_psia > p_min)
    if not is_sour:
        grades = tuple(sorted(NACE_MIN_SERVICE_TEMP_F))
    elif service_temp_f is None:
        grades = tuple(g for g, t in sorted(NACE_MIN_SERVICE_TEMP_F.items())
                       if t == 0.0)
    else:
        grades = tuple(g for g, t in sorted(NACE_MIN_SERVICE_TEMP_F.items())
                       if service_temp_f >= t)
    return SourServiceAssessment(is_sour=is_sour, h2s_partial_psia=pp,
                                 total_pressure_psia=total_pressure_psia,
                                 well_type=wt, acceptable_grades=grades)


def grade_sour_ok(grade_name: str, service_temp_f: float) -> bool:
    """Is a grade SSC-acceptable at the given service temperature (deg F)?"""
    key = grade_name.strip().upper()
    if key not in NACE_MIN_SERVICE_TEMP_F:
        raise KeyError(f"No NACE MR0175 entry for grade {grade_name!r}")
    return within_limit(NACE_MIN_SERVICE_TEMP_F[key], service_temp_f)


# ---------------------------------------------------------------------------
# Connections
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class ConnectionClass:
    """A casing connection family with tension efficiency vs the pipe body."""

    name: str
    full_name: str
    threads_per_inch: Optional[int]
    tension_efficiency: tuple[float, float]
    strength_basis: str
    notes: str = ""

    def joint_strength_lbf(self, casing_product: Casing,
                           conservative: bool = True) -> float:
        """Screening joint strength: efficiency x pipe-body yield.

        A screening number only — published API joint strengths come from the
        API 5C3 thread-geometry formulas (and are ultimate-strength based for
        API connections); use those for final selection.
        """
        eff = (self.tension_efficiency[0] if conservative
               else self.tension_efficiency[1])
        return eff * casing_product.body_yield_lbf


#: Connection families: less than 3% of the string length, more than 90% of
#: pipe failures, 10–50% of the tubular cost.
CONNECTION_CLASSES: dict[str, ConnectionClass] = {
    "STC": ConnectionClass(
        "STC", "API short thread & coupled", 8, (0.60, 0.80), "ultimate",
        "8 round threads/in, rounded crests and roots."),
    "LTC": ConnectionClass(
        "LTC", "API long thread & coupled", 8, (0.70, 0.90), "ultimate",
        "Longer thread section than STC — better sealability and tensile "
        "strength."),
    "BTC": ConnectionClass(
        "BTC", "API buttress thread & coupled", 5, (0.85, 1.00), "ultimate",
        "5 threads/in; asymmetric load and stab flanks."),
    "MTC": ConnectionClass(
        "MTC", "Metal-to-metal seal thread & coupled (premium)", None,
        (1.00, 1.00), "yield",
        "Burst, collapse and tension ratings generally equal the pipe body."),
    "IJ": ConnectionClass(
        "IJ", "Integral joint (premium)", None, (0.70, 0.80), "yield",
        "Half the leak paths of T&C; smaller connection OD; metal seal."),
    "FJ": ConnectionClass(
        "FJ", "Flush joint (premium)", None, (0.45, 0.60), "yield",
        "Connection OD within ~2% of the pipe body; lowest joint strength."),
}


def connection_class(name: str) -> ConnectionClass:
    """Look up a connection family by short name (case-insensitive)."""
    key = name.strip().upper()
    if key not in CONNECTION_CLASSES:
        raise KeyError(f"Unknown connection class: {name!r}")
    return CONNECTION_CLASSES[key]


# ---------------------------------------------------------------------------
# Orchestrated design check
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class ProductionCasingWell:
    """The well-side inputs for a production casing design check."""

    td_ft: float
    mud_ppg: float
    toc_ft: float
    outer_shoe_ft: float
    reservoir_pressure_psi: float
    packer_fluid_ppg: float
    frac_surface_pressure_psi: float = 0.0
    frac_fluid_ppg: float = 8.6
    mix_water_ppg: float = 8.4
    pore_ppg: Optional[float] = None
    gas_gradient_psi_ft: float = DEFAULT_GAS_GRADIENT_PSI_FT


def check_production_casing(
    casing_product: Casing,
    weight_ppf: float,
    well: ProductionCasingWell,
    factors: DesignFactors = DesignFactors(),
) -> dict[str, ModeCheckResult]:
    """Run the standard production-casing design checks for one product.

    Burst and triaxial checks independently govern at the lowest ratio
    of actual to required DF across tubing leak and frac screen-out.
    Collapse uses full evacuation and tension uses buoyed weight.
    """
    external = burst_external_profile(
        well.mud_ppg, well.toc_ft, well.outer_shoe_ft, well.td_ft,
        mix_water_ppg=well.mix_water_ppg, pore_ppg=well.pore_ppg)

    leak = tubing_leak_internal_profile(
        well.reservoir_pressure_psi, well.td_ft, well.packer_fluid_ppg,
        well.td_ft, gas_gradient_psi_ft=well.gas_gradient_psi_ft)
    sicp = shut_in_tubing_pressure(well.reservoir_pressure_psi, well.td_ft,
                                   well.gas_gradient_psi_ft)
    profiles = [leak]
    burst_cases = [
        check_burst(casing_product, leak, external, well.td_ft, factors,
                    sicp_psi=sicp),
    ]
    if well.frac_surface_pressure_psi > 0.0:
        frac = injection_internal_profile(well.frac_surface_pressure_psi,
                                          well.frac_fluid_ppg, well.td_ft)
        profiles.append(frac)
        burst_cases.append(
            check_burst(casing_product, frac, external, well.td_ft, factors))
    governing_burst = min(
        burst_cases,
        key=lambda r: r.min_design_factor / _v.positive("burst minimum", r.required_design_factor),
    )
    triaxial_cases = [
        check_triaxial(casing_product, profile, external, weight_ppf, well.td_ft,
                       well.mud_ppg, factors=factors)
        for profile in profiles
    ]

    collapse_external = fluid_column_profile(well.mud_ppg, well.td_ft,
                                             label="mud to surface")
    results = {
        "burst": governing_burst,
        "collapse": check_collapse(casing_product, collapse_external,
                                   well.td_ft, factors=factors),
        "tension": check_tension(casing_product, weight_ppf, well.td_ft,
                                 well.mud_ppg, factors=factors),
        "triaxial": min(triaxial_cases, key=lambda r: r.min_design_factor),
    }
    return results
