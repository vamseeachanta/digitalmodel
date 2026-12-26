"""Subsea installation utilities for OrcaFlex pre-processing.

Provides crane tip motion estimation from vessel RAO, dynamic amplification
factor (DAF) calculation, sling tension analysis, lowering through splash
zone analysis, and weight management spreadsheet generation.

Does NOT require OrcFxAPI — all calculations are analytical.

References:
    - DNV-RP-H103 (now DNV-RP-N103): Modelling and Analysis of Marine Operations
    - DNV-OS-H101 / DNV-ST-N001: Marine Operations, General
    - API RP 2A-WSD: Planning, Designing and Constructing Fixed Offshore Platforms
    - Noble Denton 0027/ND: Guidelines for Marine Lifting & Lowering Operations
"""

import math
from enum import Enum
from typing import Dict, List, Optional, Tuple

import numpy as np
from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

from digitalmodel.common._screening import require_non_negative, require_positive
from digitalmodel.common.limits import display_round, within_limit


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------

class VesselType(str, Enum):
    """Installation vessel types."""
    CONSTRUCTION_VESSEL = "construction_vessel"
    SEMI_SUB_CRANE = "semi_sub_crane"
    MONOHULL_CRANE = "monohull_crane"
    BARGE = "barge"
    AHTS = "AHTS"


class LiftPhase(str, Enum):
    """Lift phase for installation analysis."""
    ON_DECK = "on_deck"
    OVERBOARDING = "overboarding"
    SPLASH_ZONE = "splash_zone"
    LOWERING = "lowering"
    LANDING = "landing"


# ---------------------------------------------------------------------------
# Vessel RAO & crane tip motion
# ---------------------------------------------------------------------------

class VesselRAO(BaseModel):
    """Simplified vessel Response Amplitude Operator.

    Provides characteristic single-amplitude motions at crane tip
    for preliminary engineering.

    Reference: DNV-RP-H103 Section 4.
    """
    vessel_type: VesselType = VesselType.SEMI_SUB_CRANE
    heave_rao: float = Field(0.8, ge=0.0, description="Heave RAO at crane tip (m/m)")
    pitch_rao: float = Field(1.5, ge=0.0, description="Pitch RAO (deg/m)")
    roll_rao: float = Field(2.0, ge=0.0, description="Roll RAO (deg/m)")
    crane_radius: float = Field(30.0, ge=0.0, description="Crane radius from vessel CG (m)")
    crane_height: float = Field(40.0, ge=0.0, description="Crane tip height above WL (m)")
    natural_period_heave: float = Field(20.0, gt=0.0, description="Vessel heave natural period (s)")
    natural_period_roll: float = Field(18.0, gt=0.0, description="Vessel roll natural period (s)")

    def crane_tip_heave(self, hs: float) -> float:
        """Estimate crane tip heave single amplitude (m).

        Crane tip heave = vessel heave + pitch contribution + roll contribution.
        Simplified: uses RAO * Hs/2 for each component combined via SRSS.

        Args:
            hs: Significant wave height (m).

        Returns:
            Crane tip heave single amplitude (m).

        Raises:
            ValueError: if ``hs`` is missing, not finite or negative (#6305).
        """
        hs = require_non_negative("hs", hs)
        sa = hs / 2.0  # wave amplitude

        heave_amp = self.heave_rao * sa
        pitch_amp_rad = math.radians(self.pitch_rao * sa)
        roll_amp_rad = math.radians(self.roll_rao * sa)

        # Vertical contribution from pitch and roll at crane tip
        pitch_vert = self.crane_radius * math.sin(pitch_amp_rad)
        roll_vert = self.crane_radius * math.sin(roll_amp_rad)

        # SRSS combination
        return math.sqrt(heave_amp**2 + pitch_vert**2 + roll_vert**2)

    def crane_tip_velocity(self, hs: float, tp: float) -> float:
        """Estimate crane tip velocity (m/s).

        v_ct = 2*pi * z_ct / T  (sinusoidal assumption).

        Args:
            hs: Significant wave height (m).
            tp: Peak spectral period (s).

        Returns:
            Crane tip velocity single amplitude (m/s).

        Raises:
            ValueError: if ``hs`` is not a finite number of zero or more, or
                ``tp`` is not a finite number above zero (#6305).
        """
        tp = require_positive("tp", tp)
        z_ct = self.crane_tip_heave(hs)
        return 2.0 * math.pi * z_ct / tp


# ---------------------------------------------------------------------------
# Dynamic Amplification Factor (DAF)
# ---------------------------------------------------------------------------

class DAFInput(BaseModel):
    """Input for the crane-tip-driven dynamic amplification factor (DAF).

    Model: the lifted load, mass ``M' = lifted_mass_kg * (1 + added_mass_factor)``,
    hangs on a linear sling of stiffness ``K``; the crane tip moves harmonically
    with amplitude ``z`` at frequency ``omega``. The load follows the tip
    (DNV-RP-H103, April 2011, Sec. 5.3, dynamic forces on cable and lifted
    object; issue #5144 cites Sec. 5.3.7.1 for the statement that the object's
    motion is governed by the motion of the cable top). The force expression in
    :meth:`calculate_daf` is derived from the undamped single-degree-of-freedom
    equation of motion; it is not quoted from the standard.

    ``static_weight_kN`` and ``lifted_mass_kg`` are independent inputs: the
    static hook load may be a submerged weight while the mass is the in-air
    mass. The caller is responsible for their consistency.

    ``crane_tip_velocity_mps`` is not used by :meth:`calculate_daf`; the tip
    velocity follows from ``crane_tip_heave_m`` and the wave period. The field
    is kept so existing callers do not break.

    All fields must be finite: NaN and infinity are rejected (issue #6303).
    """
    model_config = ConfigDict(allow_inf_nan=False)

    static_weight_kN: float = Field(100.0, gt=0.0, description="Static hook load (kN)")
    crane_tip_heave_m: float = Field(1.0, ge=0.0, description="Crane tip heave SA (m)")
    crane_tip_velocity_mps: float = Field(
        0.5, ge=0.0, description="Crane tip velocity SA (m/s); not used by calculate_daf"
    )
    sling_stiffness_kN_per_m: float = Field(5000.0, gt=0.0, description="Total sling stiffness (kN/m)")
    lifted_mass_kg: float = Field(50000.0, gt=0.0, description="Lifted mass in air (kg)")
    added_mass_factor: float = Field(1.0, ge=0.0, description="Added mass as fraction of dry mass (for subsea)")

    @property
    def natural_period(self) -> float:
        """Natural period of crane-sling-load system (s)."""
        total_mass = self.lifted_mass_kg * (1.0 + self.added_mass_factor)
        k = self.sling_stiffness_kN_per_m * 1000.0  # N/m
        omega = math.sqrt(k / total_mass)
        return 2.0 * math.pi / omega if omega > 0 else float("inf")

    def calculate_daf(
        self,
        wave_period: float = 10.0,
        amplification_flag_limit: float = 2.0,
    ) -> Dict[str, object]:
        """Calculate the DAF from harmonic crane tip motion.

        With ``beta = omega / omega_n`` the load moves ``z / |1 - beta^2|`` and
        the sling force amplitude is

            F = M' omega^2 z / |1 - beta^2| = K z beta^2 / |1 - beta^2|

        and ``DAF = 1 + F / W`` with ``W = static_weight_kN``. For
        ``beta << 1`` this reduces to the quasi-static ``F = M' a_ct``
        (``DAF = 1 + a_ct / g`` when ``W = M' g``).

        The result is not capped. The model has no damping, so near resonance
        the force grows without bound; ``near_resonance`` is set when the
        undamped amplification ``1 / |1 - beta^2|`` exceeds
        ``amplification_flag_limit``. The default of 2.0 is a screening choice
        made in this module, not a code value: above it the answer depends
        mainly on damping that the model omits, and a damped analysis is
        needed. At ``beta = 1`` the undamped force is unbounded and a
        ``ValueError`` is raised.

        ``slack_sling`` is set when ``F`` exceeds ``W``: the sling would go
        slack and the linear model no longer applies (snap loads are not
        covered).

        Args:
            wave_period: Period of the crane tip motion (s).
            amplification_flag_limit: Undamped amplification above which
                ``near_resonance`` is set.

        Returns:
            Dict with the natural period, frequency ratio, undamped
            amplification, dynamic force, DAF, dynamic hook load and flags.

        Raises:
            ValueError: for a non-finite or non-positive wave period or flag
                limit, or at resonance (``beta = 1``).
        """
        # ``not (x > 0)`` also rejects NaN; isfinite rejects infinity (#6303).
        if not (wave_period > 0.0 and math.isfinite(wave_period)):
            raise ValueError(f"wave_period must be finite and > 0 s, got {wave_period}")
        if not (amplification_flag_limit > 0.0 and math.isfinite(amplification_flag_limit)):
            raise ValueError(
                "amplification_flag_limit must be finite and > 0, "
                f"got {amplification_flag_limit}"
            )

        T_n = self.natural_period
        omega_wave = 2.0 * math.pi / wave_period
        omega_n = 2.0 * math.pi / T_n
        beta = omega_wave / omega_n

        denom = abs(1.0 - beta**2)
        if denom < 1e-9:
            raise ValueError(
                f"wave period {wave_period} s equals the natural period "
                f"{T_n:.3f} s: the undamped response is unbounded; a damped "
                "analysis is required"
            )
        amplification = 1.0 / denom

        # Sling force amplitude: K * (relative stretch) = K * z * beta^2 / |1 - beta^2|
        dyn_force = self.sling_stiffness_kN_per_m * self.crane_tip_heave_m * beta**2 * amplification
        daf = 1.0 + dyn_force / self.static_weight_kN

        near_resonance = amplification > amplification_flag_limit
        slack_sling = dyn_force > self.static_weight_kN
        warnings: List[str] = []
        if near_resonance:
            warnings.append(
                f"near resonance: undamped amplification {amplification:.2f} exceeds "
                f"{amplification_flag_limit:.2f} (beta = {beta:.3f}); the result depends "
                "on damping the model omits"
            )
        if slack_sling:
            warnings.append(
                "dynamic force exceeds the static hook load: the sling goes slack and "
                "the linear model does not apply (snap loads not covered)"
            )

        return {
            "natural_period_s": round(T_n, 3),
            "frequency_ratio": round(beta, 4),
            "amplification": round(amplification, 4),
            "dynamic_force_kN": round(dyn_force, 1),
            "daf": round(daf, 3),
            "dynamic_hook_load_kN": round(self.static_weight_kN * daf, 1),
            "near_resonance": near_resonance,
            "slack_sling": slack_sling,
            "warnings": warnings,
        }


# ---------------------------------------------------------------------------
# Sling tension calculation
# ---------------------------------------------------------------------------

# DNVGL-ST-E273, 2.7-3 Portable offshore units, Edition April 2016,
# §3.5.5 (Lift points – in-plane loads), pp. 34–35; §3.5.4 covers skew effects.
# Minimum SKL for 2/3 legs and for 4 MATCHED legs, without spreader bars.
_SKL_BY_LEG_COUNT = {2: 1.1, 3: 1.1, 4: 1.33}
_SKL_REFERENCE = (
    "DNVGL-ST-E273, 2.7-3 Portable offshore units, Edition April 2016, "
    "§3.5.5, pp. 34–35 (skew effects: §3.5.4; scope: §1.4.3). "
    "POU standard; for marine-operation lifts supply SKL explicitly from DNV-ST-N001 Sec.16"
)
_SKL_DOCUMENT_URL = "https://www.dnv.com/rules-standards/"

# API RP 2A-WSD, 21st edition (text with the 2005 supplement), Sec. 2.4.2.f:
# factor of 4 on the rated minimum breaking strength against the static sling
# load in normal offshore conditions; not less than 3 in carefully controlled
# conditions.
_API_SLING_FACTOR = 4.0
_API_SLING_FACTOR_FLOOR = 3.0
_API_SLING_REFERENCE = "API RP 2A-WSD, 21st edition, Sec. 2.4.2.f"
_TILT_FACTOR_BASIS = "project assumption; no standard clause cited"


class SlingConfig(BaseModel):
    """Common-angle sling tension screening with separate CoG and skew effects.

    SKL defaults follow DNVGL-ST-E273, 2.7-3 Portable offshore units,
    Edition April 2016, §3.5.5. Four-leg defaults assume matched slings.
    Supply the most-loaded quasi-static share at the extreme CoG, or supply
    lift-point coordinates and the extreme CoG offset for 2/3-leg statics.
    Four-leg reactions are indeterminate: supply an independently assessed PL.
    Missing PL/geometry returns an estimate with load_share_assumed=True and
    pass=False unless allow_equal_load_share=True explicitly accepts that basis.

    This is a hook-load tension screen, not the standard's full RSF padeye
    design check (which includes 1.2 and a separate design-load basis).
    The cited simplified RSF equation also requires no spreader bars and
    angle from vertical >=30 degrees. POU MGW is normally <=100 t (§1.4.3).
    Outside clause scope, supply an explicit SKL and its assessment basis.
    MGW cannot be inferred from a dynamic hook load; an omitted MGW leaves
    the <=100 t scope assumption unverified and is reported in the output.

    ``safety_factor`` is the API RP 2A-WSD (21st edition) Sec. 2.4.2.f factor of
    sling breaking strength on static sling load: 4 in normal offshore
    conditions. A value from 3 to 4 needs ``safety_factor_justification`` (the
    clause allows it for carefully controlled conditions); below 3 is refused.
    It is not a DNV design factor and must not be used with a DNV design load.
    The tension it is checked against also holds SKL and ``tilt_factor``, so the
    check is stricter than the clause by those factors. Enter the static hook
    load; a hook load that includes dynamics makes the check stricter again.
    ``tilt_factor`` is a project assumption, not a code value.
    """
    model_config = ConfigDict(allow_inf_nan=False, revalidate_instances="always")

    num_slings: int = Field(4, ge=1, description="Number of slings")
    sling_angle_deg: float = Field(60.0, gt=0.0, lt=90.0, description="Sling angle from horizontal (deg)")
    sling_mbl_kN: float = Field(2000.0, gt=0.0, description="Sling MBL per leg (kN)")
    safety_factor: float = Field(
        _API_SLING_FACTOR, ge=_API_SLING_FACTOR_FLOOR, allow_inf_nan=False,
        description="Required factor of sling MBL on static sling load, API RP 2A-WSD Sec. 2.4.2.f; below 4 needs safety_factor_justification",
    )
    safety_factor_justification: Optional[str] = Field(
        None, description="Reason conditions are carefully controlled; required for a safety factor below 4",
    )
    skew_load_factor: Optional[float] = Field(
        None, ge=1.0, allow_inf_nan=False,
        description="Sling-length/fabrication tolerance factor in indeterminate rigging; excludes CoG offset. None selects leg-count default",
    )
    allow_equal_load_share: bool = Field(
        False, strict=True,
        description="Explicitly accept equal-share PL; otherwise an assumed load share cannot pass (§3.5.5)",
    )
    most_loaded_share: Optional[float] = Field(
        None, gt=0.0, le=1.0, allow_inf_nan=False,
        description="Quasi-static fraction of hook load at most-loaded padeye at extreme CoG (PL); excludes SKL",
    )
    lift_points_m: Optional[List[Tuple[float, float]]] = Field(
        None, description="Plan coordinates (x,y) of 2 or 3 lift points, metres, common datum",
    )
    cog_offset_m: Optional[Tuple[float, float]] = Field(
        None, description="Extreme CoG (x,y) offset from lift-point centroid, metres",
    )
    tilt_factor: float = Field(1.05, ge=1.0, allow_inf_nan=False,
                               description="Tilt/consequence factor; project assumption, no clause cited")
    matched_slings: bool = Field(True, description="Matched slings within EN 13414-1 tolerances")
    has_spreader_bars: bool = Field(False, description="Spreader bars invalidate the clause default")
    portable_unit_mgw_t: Optional[float] = Field(
        None, gt=0.0, allow_inf_nan=False,
        description="Portable unit maximum gross mass (t), not dynamic hook load; None leaves <=100 t as an unverified scope assumption",
    )
    skew_load_factor_justification: Optional[str] = Field(
        None, description="Independent SKL assessment basis; required outside clause scope",
    )

    @field_validator(
        "num_slings", "sling_angle_deg", "sling_mbl_kN", "safety_factor", "skew_load_factor",
        "most_loaded_share", "tilt_factor", "portable_unit_mgw_t", mode="before",
    )
    @classmethod
    def _refuse_boolean(cls, value: object) -> object:
        # Lax pydantic unwraps a 0-d or 1-element array, so np.array(True) and
        # np.array([np.timedelta64(4)]) would pass the scalar checks below.
        # Accept only a 0-d int, unsigned or float array (common/validate.py rule).
        if isinstance(value, np.ndarray):
            kind = value.dtype.kind
            if kind == "b":
                raise ValueError(f"a boolean is not a number, got {value!r}")
            if kind == "m":
                raise ValueError(f"a timedelta is not a number, got {value!r}")
            if kind not in "iuf" or value.ndim != 0:
                raise ValueError(f"expected a single number, got array {value!r}")
        # Lax pydantic reads True and numpy.bool_ as 1; refuse them (#6350).
        if isinstance(value, (bool, np.bool_)):
            raise ValueError(f"a boolean is not a number, got {value!r}")
        # Lax pydantic reads np.timedelta64(4) as 4: refuse durations too.
        if isinstance(value, np.timedelta64):
            raise ValueError(f"a timedelta is not a number, got {value!r}")
        return value

    @property
    def effective_skew_load_factor(self) -> float:
        """Governing factor; preserve None in serialized input for provenance."""
        minimum = _SKL_BY_LEG_COUNT.get(self.num_slings, 1.0)
        return max(self.skew_load_factor or minimum, minimum)

    @model_validator(mode="after")
    def _select_skew_default(self) -> "SlingConfig":
        issues = self._clause_scope_issues()
        if issues:
            justification = self.skew_load_factor_justification
            if self.skew_load_factor is None or not justification or not justification.strip():
                raise ValueError(
                    "outside clause scope: " + "; ".join(issues)
                    + "; supply an explicit skew_load_factor and nonblank skew_load_factor_justification"
                )
        return self

    @model_validator(mode="after")
    def _check_safety_factor(self) -> "SlingConfig":
        # Assignment is not validated, so calculate_sling_tension repeats this.
        if not self.safety_factor >= _API_SLING_FACTOR_FLOOR:
            raise ValueError(f"safety_factor below 3 is not allowed by {_API_SLING_REFERENCE}")
        reason = self.safety_factor_justification
        if self.safety_factor < _API_SLING_FACTOR and not (reason and reason.strip()):
            raise ValueError(
                f"safety_factor below 4 needs a nonblank safety_factor_justification: "
                f"{_API_SLING_REFERENCE} allows 3 to 4 only for carefully controlled conditions"
            )
        return self

    def _clause_scope_issues(self) -> List[str]:
        """Scope of the tabulated default, including matched-sling tolerances."""
        issues = []
        if self.sling_angle_deg > 60:
            issues.append("angle from vertical <30 degrees")
        if self.has_spreader_bars:
            issues.append("spreader bars present")
        if self.portable_unit_mgw_t is not None and self.portable_unit_mgw_t > 100:
            issues.append("POU MGW exceeds normal 100 t scope (§1.4.3)")
        if not self.matched_slings:
            issues.append("slings are not matched")
        if self.num_slings > 4:
            issues.append("more than four legs")
        return issues

    def _skew_provenance(self) -> Dict[str, object]:
        """Record scope limitations, selected basis and declared assumptions."""
        issues = self._clause_scope_issues()
        scope = "outside clause scope: " + "; ".join(issues) if issues else "within clause scope"
        if not issues and self.num_slings == 1:
            scope = "single-leg modelling convention; no tabulated clause default"
        if self.portable_unit_mgw_t is None:
            scope += "; POU MGW <=100 t assumed; not verified"
        if self.skew_load_factor is not None:
            source = "explicit override; default reference: " + _SKL_REFERENCE
        elif self.num_slings == 1:
            source = "single leg: no inter-leg skew (modelling convention)"
        else:
            source = _SKL_REFERENCE
        if self.num_slings == 4 and self.matched_slings:
            source += "; matched slings, EN 13414-1 tolerances"
        if issues:
            source += "; " + scope
        return {
            "skew_load_factor_source": source,
            "clause_scope": scope,
            "matched_slings": self.matched_slings,
            "skew_load_factor_justification": self.skew_load_factor_justification,
        }

    def _load_share(self) -> Tuple[float, str]:
        has_geometry = self.lift_points_m is not None or self.cog_offset_m is not None
        if self.most_loaded_share is not None:
            if has_geometry:
                raise ValueError("Supply most_loaded_share or CoG geometry, not both")
            if self.most_loaded_share < 1.0 / self.num_slings:
                raise ValueError("most_loaded_share cannot be below the equal share")
            return self.most_loaded_share, "supplied quasi-static PL at extreme CoG (§3.5.5)"
        if not has_geometry:
            return 1.0 / self.num_slings, "equal split assumed; no CoG/share input supplied"
        if self.lift_points_m is None or self.cog_offset_m is None:
            raise ValueError("CoG statics requires both lift_points_m and cog_offset_m")
        if self.num_slings not in (2, 3):
            raise ValueError("CoG statics supports 2/3 legs; supply most_loaded_share for other sets")
        if len(self.lift_points_m) != self.num_slings:
            raise ValueError("lift_points_m count must match num_slings")
        points = np.asarray(self.lift_points_m, dtype=float)
        offset = np.asarray(self.cog_offset_m, dtype=float)
        if not np.isfinite(points).all() or not np.isfinite(offset).all():
            raise ValueError("Lift-point coordinates and CoG offset must be finite")

        # Vertical force and both plan moments: sum(r)=1, sum(r*x)=CoG_x,
        # sum(r*y)=CoG_y. Coordinates are relative to the lift-point centroid.
        centred = points - points.mean(axis=0)
        span = np.max(np.abs(centred))
        if span == 0:
            raise ValueError("Lift points must be distinct")
        # Scale moments to avoid mixing metre magnitudes with the unit sum.
        equilibrium = np.vstack((np.ones(self.num_slings), (centred / span).T))
        target = np.r_[1.0, offset / span]
        shares, _, rank, _ = np.linalg.lstsq(equilibrium, target, rcond=None)
        if rank != self.num_slings:
            raise ValueError("Lift-point geometry is degenerate")
        if not np.allclose(equilibrium @ shares, target, rtol=0, atol=1e-9):
            raise ValueError("CoG is outside the two-point support line")
        if np.any(shares < -1e-9):
            raise ValueError("CoG requires a negative sling reaction; outside support polygon")
        return float(np.clip(shares, 0, 1).max()), "2/3-leg statics at extreme CoG"

    def calculate_sling_tension(self, hook_load_kN: float) -> Dict[str, object]:
        """Return the most-loaded tension with scope and SKL provenance.

        T_max = W_hook * PL * SKL * tilt / sin(theta); PL is a fraction.
        The sling factor is an API RP 2A-WSD Sec. 2.4.2.f factor on static load,
        so hook_load_kN is the static hook load; a load that includes dynamics
        gives a stricter check. static_sling_load_kN = W_hook * PL / sin(theta)
        leaves out SKL and tilt. Below-minimum inputs cannot pass. Loads are unrounded
        floats. hook_load_kN is a finite real number of zero or more; booleans, None
        and text are refused, NumPy numbers are accepted.
        """
        hook_load_kN = require_non_negative("hook_load_kN", hook_load_kN)
        self = self.model_validate(self)  # recheck all fields after assignment
        share, share_basis = self._load_share()
        # §3.5.5 requires PL at the extreme CoG; SKL covers length tolerances.
        # Retain the estimate for diagnostics but block unstated equal-share PL.
        share_assumed = (self.most_loaded_share is None
                         and self.lift_points_m is None and self.cog_offset_m is None)
        theta_rad = math.radians(self.sling_angle_deg)
        sin_theta = math.sin(theta_rad)
        minimum = _SKL_BY_LEG_COUNT.get(self.num_slings, 1.0)
        below_minimum = self.skew_load_factor is not None and self.skew_load_factor < minimum
        skl = self.effective_skew_load_factor

        static_load = hook_load_kN * share / sin_theta
        sling_tension = static_load * skl * self.tilt_factor

        utilisation = sling_tension / self.sling_mbl_kN
        achieved_sf = self.sling_mbl_kN / sling_tension if sling_tension > 0 else float("inf")
        static_sf = self.sling_mbl_kN / static_load if static_load > 0 else float("inf")

        return {
            "sling_tension_per_leg_kN": sling_tension,
            "sling_utilisation": round(utilisation, 4),
            "achieved_safety_factor": display_round(achieved_sf, 2, self.safety_factor),
            "pass": (within_limit(self.safety_factor, achieved_sf) and not below_minimum
                     and (not share_assumed or self.allow_equal_load_share)),
            "required_safety_factor": self.safety_factor,
            "safety_factor_basis": (
                f"{_API_SLING_REFERENCE}: sling MBL on static sling load; checked against "
                "the tension that also holds skew_load_factor and tilt_factor; "
                "not a DNV design-load check"
            ),
            "safety_factor_justification": self.safety_factor_justification,
            "static_sling_load_kN": static_load,
            "safety_factor_on_static_load": round(static_sf, 2),
            "tilt_factor": self.tilt_factor,
            "tilt_factor_basis": _TILT_FACTOR_BASIS,
            "load_share_assumed": share_assumed,
            "allow_equal_load_share": self.allow_equal_load_share,
            "most_loaded_share": share,
            "load_share_basis": share_basis,
            "skew_load_factor_input": self.skew_load_factor,
            "skew_load_factor": skl,
            **self._skew_provenance(),
            "skew_load_factor_below_minimum": below_minimum,
            # Publisher-portal sidecar: this screen does not depend on a wiki.
            "citations": [{
                "code_id": "DNVGL-ST-E273",
                "title": "2.7-3 Portable offshore units",
                "publisher": "DNV GL AS",
                "revision": "2016-04",
                "section": "3.5.5",
                "url": _SKL_DOCUMENT_URL,
                "note": "SKL minima and extreme-CoG PL; skew effects in §3.5.4; "
                        "scope in §1.4.3 (normally MGW <=100 t), no spreader bars, "
                        "angle from vertical >=30 degrees; four-leg 1.33 assumes "
                        "matched slings, EN 13414-1 tolerances. POU standard; "
                        "for marine-operation lifts supply SKL explicitly from DNV-ST-N001 Sec.16",
            }, {
                "code_id": "API RP 2A-WSD",
                "title": "Planning, Designing and Constructing Fixed Offshore Platforms - Working Stress Design",
                "publisher": "API",
                "revision": "21st edition",
                "section": "2.4.2.f",
                "url": "https://www.api.org/products-and-services/standards",
                "note": "Sling factor of safety 4 on static sling load in normal offshore "
                        "conditions; minimum 3 in carefully controlled conditions",
            }],
        }


# ---------------------------------------------------------------------------
# Splash zone analysis
# ---------------------------------------------------------------------------

class SplashZoneInput(BaseModel):
    """Splash zone lowering analysis input.

    Reference: DNV-RP-H103 Section 6, Noble Denton 0027/ND Section 7.
    """
    dry_weight_kN: float = Field(500.0, gt=0.0, description="Dry weight (kN)")
    submerged_weight_kN: float = Field(350.0, gt=0.0, description="Fully submerged weight (kN)")
    projected_area_m2: float = Field(25.0, gt=0.0, description="Vertical projected area (m^2)")
    height_m: float = Field(5.0, gt=0.0, description="Object height (m)")
    slam_coefficient: float = Field(5.0, ge=0.0, description="Slamming coefficient Cs")
    drag_coefficient: float = Field(2.0, gt=0.0, description="Drag coefficient Cd")
    added_mass_coefficient: float = Field(1.0, ge=0.0, description="Added mass coefficient Ca")
    crane_tip_heave_m: float = Field(1.5, ge=0.0, description="Crane tip heave SA (m)")
    wave_period_s: float = Field(8.0, gt=0.0, description="Wave period (s)")
    seawater_density: float = Field(1025.0, gt=0.0, description="Seawater density (kg/m^3)")

    def calculate_splash_zone_loads(self) -> Dict[str, float]:
        """Calculate hydrodynamic loads during splash zone transit.

        Key loads:
        - Slamming: F_slam = 0.5 * rho * Cs * A_proj * v^2
        - Drag: F_drag = 0.5 * rho * Cd * A_proj * v_rel^2
        - Added mass (varying buoyancy): delta_F = Ca * rho * V_sub * a

        Reference: DNV-RP-H103 Section 6.

        Returns:
            Dict with splash zone force components.
        """
        g = 9.80665
        rho = self.seawater_density

        # Crane tip velocity at splash zone
        omega = 2.0 * math.pi / self.wave_period_s
        v_ct = omega * self.crane_tip_heave_m
        a_ct = omega**2 * self.crane_tip_heave_m

        # Downward entry into still water includes the steady lowering speed.
        v_rel = v_ct + 0.25
        F_slam = 0.5 * rho * self.slam_coefficient * self.projected_area_m2 * v_rel**2
        F_drag = 0.5 * rho * self.drag_coefficient * self.projected_area_m2 * v_rel**2

        # Varying buoyancy force (simplified: half-immersed)
        half_submerged_buoyancy = (self.dry_weight_kN - self.submerged_weight_kN) * 0.5

        # Added mass force
        est_volume = self.projected_area_m2 * self.height_m * 0.5  # estimated submerged volume
        F_added_mass = self.added_mass_coefficient * rho * est_volume * a_ct

        # Absolute component envelope, not a simultaneous time history.
        # Dry mass follows the tip even before entry. Submerged weight already
        # includes the full buoyancy reduction.
        inertia_kN = self.dry_weight_kN * a_ct / g
        excursion_kN = inertia_kN + (F_slam + F_drag + F_added_mass) / 1000.0
        min_hook_load = self.submerged_weight_kN - excursion_kN
        max_hook_load = self.dry_weight_kN + excursion_kN

        return {
            "crane_tip_velocity_mps": round(v_ct, 3),
            "crane_tip_acceleration_mps2": round(a_ct, 3),
            "object_inertia_kN": round(inertia_kN, 1),
            "slamming_force_kN": round(F_slam / 1000.0, 1),
            "drag_force_kN": round(F_drag / 1000.0, 1),
            "added_mass_force_kN": round(F_added_mass / 1000.0, 1),
            "half_buoyancy_variation_kN": round(half_submerged_buoyancy, 1),
            "max_dynamic_hook_load_kN": round(max_hook_load, 1),
            "min_dynamic_hook_load_kN": round(min_hook_load, 1),
        }


# ---------------------------------------------------------------------------
# Weight management
# ---------------------------------------------------------------------------

class WeightItem(BaseModel):
    """Single item in weight management spreadsheet."""
    description: str = Field(..., description="Item description")
    dry_weight_kN: float = Field(0.0, description="Dry weight (kN)")
    submerged_weight_kN: float = Field(0.0, description="Submerged weight (kN)")
    cog_x: float = Field(0.0, description="COG x from reference (m)")
    cog_y: float = Field(0.0, description="COG y from reference (m)")
    cog_z: float = Field(0.0, description="COG z from reference (m)")


class WeightManagement(BaseModel):
    """Weight management / load summary for installation.

    Reference: Noble Denton 0027/ND Section 3.
    """
    items: List[WeightItem] = Field(default_factory=list)
    contingency_pct: float = Field(10.0, ge=0.0, description="Weight contingency (%)")

    @property
    def total_dry_weight(self) -> float:
        """Total dry weight (kN)."""
        return sum(item.dry_weight_kN for item in self.items)

    @property
    def total_submerged_weight(self) -> float:
        """Total submerged weight (kN)."""
        return sum(item.submerged_weight_kN for item in self.items)

    @property
    def total_with_contingency(self) -> float:
        """Total dry weight with contingency (kN)."""
        return self.total_dry_weight * (1.0 + self.contingency_pct / 100.0)

    def calculate_cog(self) -> Dict[str, float]:
        """Calculate combined centre of gravity.

        Returns:
            Dict with combined COG coordinates.
        """
        total_w = self.total_dry_weight
        if total_w == 0:
            return {"cog_x": 0.0, "cog_y": 0.0, "cog_z": 0.0}

        cog_x = sum(item.dry_weight_kN * item.cog_x for item in self.items) / total_w
        cog_y = sum(item.dry_weight_kN * item.cog_y for item in self.items) / total_w
        cog_z = sum(item.dry_weight_kN * item.cog_z for item in self.items) / total_w

        return {
            "cog_x": round(cog_x, 3),
            "cog_y": round(cog_y, 3),
            "cog_z": round(cog_z, 3),
            "total_dry_weight_kN": round(total_w, 1),
            "total_with_contingency_kN": round(self.total_with_contingency, 1),
        }

    def generate_summary(self) -> List[Dict]:
        """Generate weight management summary table.

        Returns:
            List of item dicts with weight information.
        """
        rows = []
        for item in self.items:
            rows.append({
                "description": item.description,
                "dry_weight_kN": item.dry_weight_kN,
                "submerged_weight_kN": item.submerged_weight_kN,
                "cog_x": item.cog_x,
                "cog_y": item.cog_y,
                "cog_z": item.cog_z,
            })
        # Add totals row
        cog = self.calculate_cog()
        rows.append({
            "description": "TOTAL",
            "dry_weight_kN": round(self.total_dry_weight, 1),
            "submerged_weight_kN": round(self.total_submerged_weight, 1),
            "cog_x": cog["cog_x"],
            "cog_y": cog["cog_y"],
            "cog_z": cog["cog_z"],
        })
        rows.append({
            "description": f"TOTAL + {self.contingency_pct}% CONTINGENCY",
            "dry_weight_kN": round(self.total_with_contingency, 1),
            "submerged_weight_kN": round(self.total_submerged_weight * (1.0 + self.contingency_pct / 100.0), 1),
            "cog_x": cog["cog_x"],
            "cog_y": cog["cog_y"],
            "cog_z": cog["cog_z"],
        })
        return rows
