# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""VIV screening per DNV-RP-C205 for risers and pipelines.

Calculates reduced velocity, checks lock-in conditions, estimates
natural frequencies for risers/pipelines, and provides screening
pass/fail assessment.

Does NOT require OrcFxAPI — all calculations are analytical.

References:
    - DNV-RP-C205 (2019): Environmental Conditions and Environmental Loads, Section 9.
      The lock-in band and the stability parameter follow the October 2010 edition,
      Sec. 9.1.7 and 9.1.8; the 2019 edition is not held.
    - DNV-RP-F105 (2017): Free Spanning Pipelines (VIV of pipeline spans)
    - Blevins (1990): Flow-Induced Vibrations
"""

import math
from decimal import Decimal
from enum import Enum
from numbers import Integral, Real
from typing import Dict, List, Optional, Tuple

import numpy as np
from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

from digitalmodel.common import validate
from digitalmodel.viv_lock_in_bands import (  # noqa: F401  (re-exported names)
    CF_LOCK_IN_VR_HIGH_MASS_RATIO,
    CF_LOCK_IN_VR_LOW_MASS_RATIO,
    IL_LOCK_IN_KS_MAX,
    IL_LOCK_IN_VR,
)


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------

class VIVDirection(str, Enum):
    """VIV oscillation direction."""
    CROSS_FLOW = "cross_flow"
    IN_LINE = "in_line"


class BoundaryCondition(str, Enum):
    """End boundary conditions for natural frequency calculation."""
    PINNED_PINNED = "pinned_pinned"
    FIXED_FIXED = "fixed_fixed"
    FIXED_FREE = "fixed_free"
    FIXED_PINNED = "fixed_pinned"


def _positive_integer(name: str, value: int) -> int:
    """Return a positive whole count as ``int``; NumPy integers pass, booleans do not."""
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Integral) or value < 1:
        raise ValueError(f"{name} must be a positive integer")
    return int(value)


def _validate_n_modes(n_modes: int) -> int:
    """Require a positive integer count, excluding booleans and coercion."""
    return _positive_integer("n_modes", n_modes)


def _finite_argument(name: str, value: float, *, positive: bool = False) -> float:
    """Return a finite real argument as ``float``; reject other types and domains.

    ``numbers.Real`` admits NumPy integer and float scalars (#6234).
    """
    domain = "positive" if positive else "nonnegative"
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, Real):
        raise ValueError(f"{name} must be finite and {domain}")
    value = float(value)
    if not math.isfinite(value) or value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be finite and {domain}")
    return value


# ---------------------------------------------------------------------------
# Strouhal number
# ---------------------------------------------------------------------------

def strouhal_number(reynolds: float) -> float:
    """Strouhal number as function of Reynolds number.

    Reference: DNV-RP-C205 Table 9-1, Blevins (1990).

    Args:
        reynolds: Reynolds number.

    Returns:
        Strouhal number.
    """
    reynolds = _finite_argument("reynolds", reynolds)
    if reynolds < 300:
        raise ValueError("reynolds below 300 is outside this Strouhal approximation")
    if reynolds < 3e5:
        return 0.20
    elif reynolds < 3.5e6:
        return 0.20  # Subcritical to critical — broadband
    else:
        return 0.25  # Supercritical


# ---------------------------------------------------------------------------
# VIV screening input/output
# ---------------------------------------------------------------------------

# Existing response-model interval, inherited from revision 4b107b60's
# estimate_response_amplitude; these endpoints are not a verified standard limit.
CF_RESPONSE_VR_RANGE = (4.0, 8.0)

# Cross-flow lock-in bands of DNV-RP-C205 (October 2010) Sec. 9.1.7, defined once in
# ``digitalmodel.viv_lock_in_bands`` (#5287). This module screens risers and pipelines in
# water, which the clause names as low mass ratio.


class _PhysicalInputs(BaseModel):
    model_config = ConfigDict(allow_inf_nan=False, validate_assignment=True)

    @field_validator("*", mode="before")
    @classmethod
    def _numeric_fields(cls, value, info):
        if cls.model_fields[info.field_name].annotation is float:
            try:
                return validate.finite(info.field_name, value)
            except TypeError as exc:
                raise ValueError(str(exc)) from exc
        return value


class VIVScreeningInput(_PhysicalInputs):
    """Input for VIV screening assessment.

    Reference: DNV-RP-C205 Section 9.1.
    """
    outer_diameter: float = Field(0.273, gt=0.0, description="Hydrodynamic diameter (m)")
    current_speed: float = Field(0.8, ge=0.0, description="Current speed (m/s)")
    kinematic_viscosity: float = Field(1.19e-6, gt=0.0,
                                        description="Seawater kinematic viscosity (m^2/s)")
    mass_ratio: float = Field(1.5, gt=0.0,
                               description="Mass ratio m* = (m + m_a) / (rho * pi/4 * D^2)")
    damping_ratio: float = Field(0.01, ge=0.0, description="Structural damping ratio zeta")
    lock_in_vr_range: Tuple[float, float] = Field(
        CF_LOCK_IN_VR_LOW_MASS_RATIO,
        description="Reduced velocity range for cross-flow lock-in, DNV-RP-C205 (2010) 9.1.7",
    )

    @field_validator("lock_in_vr_range", mode="before")
    @classmethod
    def _validate_lock_in_vr_range(
        cls, value: Tuple[float, float]
    ) -> Tuple[float, float]:
        """Require finite interval bounds with zero <= lower < upper."""
        message = "lock_in_vr_range must have finite nonnegative strictly increasing bounds"
        if not isinstance(value, (tuple, list)) or len(value) != 2:
            raise ValueError(message)
        try:
            lower, upper = (validate.finite("lock_in_vr_range", bound) for bound in value)
        except (TypeError, ValueError) as exc:
            raise ValueError(message) from exc
        if not (math.isfinite(lower) and math.isfinite(upper) and 0 <= lower < upper):
            raise ValueError(
                message
            )
        return lower, upper

    @property
    def reynolds_number(self) -> float:
        """Reynolds number Re = V*D/nu."""
        return self.current_speed * self.outer_diameter / self.kinematic_viscosity

    @property
    def st(self) -> Optional[float]:
        """Automatic coefficient, or None outside its applicability."""
        if self.reynolds_number < 300:
            return None
        return strouhal_number(self.reynolds_number)

    @property
    def vortex_shedding_frequency(self) -> Optional[float]:
        """Frequency in Hz, or None outside automatic Strouhal applicability."""
        if self.current_speed == 0:
            return 0.0
        if self.reynolds_number < 300:
            return None
        return self.st * self.current_speed / self.outer_diameter

    @property
    def shedding_details(self) -> Dict:
        """Report unavailable coefficients without obstructing Vr screening."""
        frequency = self.vortex_shedding_frequency
        if self.current_speed == 0 or frequency is None:
            return {
                "strouhal_number": None,
                "vortex_shedding_freq_Hz": frequency,
                "strouhal_qualified": False,
                "strouhal_reason": (
                    "zero current: no vortex shedding; Strouhal lookup not required"
                    if self.current_speed == 0 else
                    "reynolds below 300 is outside this Strouhal approximation"
                ),
            }
        return {
            "strouhal_number": round(self.st, 3),
            "vortex_shedding_freq_Hz": frequency,
        }

    @property
    def stability_parameter(self) -> float:
        """Stability parameter Ks = 2 m_e delta / (rho D^2), with delta = 2 pi zeta.

        With m* = m_e / (rho pi D^2 / 4), added mass included, this is pi^2 m* zeta.
        Reference: DNV-RP-C205 (October 2010) Sec. 9.1.8; the same equation as
        DNV-RP-F105 (February 2006) Sec. 4.1.8.
        """
        return math.pi**2 * self.mass_ratio * self.damping_ratio

    def check_reduced_velocity(self, natural_freq: float) -> Dict:
        """Check if reduced velocity falls in lock-in range.

        Vr = V / (fn * D)
        Cross-flow lock-in: 3 <= Vr <= 16 for risers and pipelines (``lock_in_vr_range``).
        In-line lock-in, steady current: 1.0 <= Vr <= 4.5 with Ks <= 1.8
        (DNV-RP-C205, October 2010, Sec. 9.6.3.2, p. 94; ``IL_LOCK_IN_VR``).

        Args:
            natural_freq: Natural frequency of the structure (Hz).

        Returns:
            Dict with reduced velocity and lock-in assessment.
        """
        natural_freq = _finite_argument("natural_freq", natural_freq, positive=True)
        # Preserve decimal boundary inputs such as 0.3 / (1.5 * 0.2)
        # without widening the band to adjacent out-of-range speeds.
        vr = float(Decimal(str(self.current_speed)) /
                   (Decimal(str(natural_freq)) * Decimal(str(self.outer_diameter))))
        _finite_argument("reduced_velocity", vr)

        cf_lock_in = self.current_speed > 0 and self.lock_in_vr_range[0] <= vr <= self.lock_in_vr_range[1]
        il_lock_in = (
            IL_LOCK_IN_VR[0] <= vr <= IL_LOCK_IN_VR[1]
            and self.stability_parameter <= IL_LOCK_IN_KS_MAX
        )

        shedding = self.shedding_details
        result = {
            "reduced_velocity": round(vr, 3),
            "vortex_shedding_freq_Hz": shedding["vortex_shedding_freq_Hz"],
            "natural_freq_Hz": round(natural_freq, 4),
            "reynolds_number": round(self.reynolds_number, 0),
            "strouhal_number": shedding["strouhal_number"],
            "cross_flow_lock_in": cf_lock_in,
            "in_line_lock_in": il_lock_in,
            "stability_parameter_Ks": round(self.stability_parameter, 3),
        }
        if "strouhal_qualified" in shedding:
            result.update({key: shedding[key] for key in ("strouhal_qualified", "strouhal_reason")})
        return result


# ---------------------------------------------------------------------------
# Natural frequency estimation
# ---------------------------------------------------------------------------

class BeamProperties(_PhysicalInputs):
    """Beam properties for natural frequency estimation.

    Reference: DNV-RP-F105 Section 4.
    """
    length: float = Field(100.0, gt=0.0, description="Span/riser length (m)")
    outer_diameter: float = Field(0.273, gt=0.0, description="Outer diameter (m)")
    inner_diameter: float = Field(0.203, ge=0.0, description="Inner diameter (m)")
    youngs_modulus: float = Field(207e9, gt=0.0, description="Young's modulus (Pa)")
    mass_per_length: float = Field(120.0, gt=0.0, description="Mass per unit length incl. added mass (kg/m)")
    effective_tension: float = Field(0.0, description="Effective tension (N). Positive = tensile.")
    boundary: BoundaryCondition = BoundaryCondition.PINNED_PINNED

    @model_validator(mode="after")
    def _validate_section(self):
        if self.inner_diameter >= self.outer_diameter:
            raise ValueError("inner_diameter must be less than outer_diameter")
        return self

    @property
    def is_unstable(self) -> bool:
        """Pinned Euler boundary, Pcr=pi^2*EI/L^2, including equality.

        Compression within 1e-9 of Pcr counts as equality: the rounded critical
        load can land on either side, and the frequency there is roundoff.
        """
        critical = math.pi**2 * self.bending_stiffness / self.length**2
        return (self.boundary == BoundaryCondition.PINNED_PINNED
                and self.effective_tension <= -critical * (1 - 1e-9))

    def _modal_root(self, mode: int) -> float:
        """Solve uniform Euler-Bernoulli boundary determinants, without tables.

        f=beta^2*sqrt(EI/m)/(2*pi*L^2). Clamped/free determinants are
        cos(beta)*cosh(beta)=+1 (fixed-fixed) or -1 (fixed-free).
        Fixed-pinned gives sin(beta)-cos(beta)*tanh(beta)=0.
        Divide by cosh(beta) and evaluate sech via exp to avoid overflow.
        """
        if self.boundary == BoundaryCondition.PINNED_PINNED:
            return mode * math.pi
        if self.boundary == BoundaryCondition.FIXED_FREE:
            lower, upper = (mode - 1) * math.pi, mode * math.pi
        elif self.boundary == BoundaryCondition.FIXED_FIXED:
            lower, upper = mode * math.pi, (mode + 1) * math.pi
        else:
            lower, upper = mode * math.pi, (mode + .5) * math.pi

        def determinant(beta):
            if self.boundary == BoundaryCondition.FIXED_PINNED:
                return math.sin(beta) - math.cos(beta) * math.tanh(beta)
            decay = math.exp(-beta)
            sech = 2 * decay / (1 + decay * decay)
            return math.cos(beta) + (sech if self.boundary == BoundaryCondition.FIXED_FREE else -sech)

        sign = determinant(lower)
        for _ in range(60):
            mid = (lower + upper) / 2
            if determinant(mid) * sign > 0:
                lower = mid
            else:
                upper = mid
        return (lower + upper) / 2

    @property
    def moment_of_inertia(self) -> float:
        """Second moment of area I (m^4)."""
        return math.pi / 64.0 * (self.outer_diameter**4 - self.inner_diameter**4)

    @property
    def bending_stiffness(self) -> float:
        """EI (N.m^2)."""
        return self.youngs_modulus * self.moment_of_inertia

    def boundary_constants(self) -> Tuple[float, float]:
        """Return legacy first-mode constants for compatibility.

        Natural frequencies use characteristic roots instead of this table.
        Reference: Blevins (1990) Table 7-2.
        """
        constants = {
            BoundaryCondition.PINNED_PINNED: (math.pi**2, 1.0),
            BoundaryCondition.FIXED_FIXED: (22.373, 0.9),  # 4.73^2
            BoundaryCondition.FIXED_FREE: (3.516, 1.0),    # 1.875^2
            BoundaryCondition.FIXED_PINNED: (15.418, 0.95),  # 3.927^2
        }
        return constants.get(self.boundary, (math.pi**2, 1.0))

    def natural_frequency(self, mode: int = 1) -> float:
        """Estimate natural frequency for mode n (Hz).

        Zero load: f_n=beta_n^2*sqrt(EI/m)/(2*pi*L^2).
        Pinned axial load: omega_n^2=(EI*k_n^4+T*k_n^2)/m,
        k_n=n*pi/L. Non-pinned axial corrections are not established.
        At or beyond pinned Euler compression the straight beam is unstable.

        Args:
            mode: Mode number (1, 2, 3, ...).

        Returns:
            Natural frequency (Hz).

        Reference: DNV-RP-F105 Section 4.3.
        """
        mode = _positive_integer("mode", mode)
        if self.boundary != BoundaryCondition.PINNED_PINNED and self.effective_tension != 0:
            raise ValueError("effective_tension must be zero for non-pinned boundary conditions")
        if self.is_unstable:
            raise ValueError("effective_tension reaches or exceeds Euler compression")
        EI = self.bending_stiffness
        m = self.mass_per_length
        L = self.length
        T = self.effective_tension

        beta = self._modal_root(mode)
        f_beam = beta**2 / (2.0 * math.pi * L**2) * math.sqrt(EI / m)

        # Tension correction
        S_eff = T * L**2 / (mode**2 * math.pi**2 * EI)
        tension_factor = math.sqrt(1.0 + S_eff)

        frequency = f_beam * tension_factor
        _finite_argument("natural_frequency", frequency, positive=True)
        return frequency

    def natural_frequencies(self, n_modes: int = 5) -> List[Dict[str, float]]:
        """Calculate natural frequencies for the first n modes.

        Args:
            n_modes: Number of modes to compute.

        Returns:
            List of dicts with mode number and frequency.

        Raises:
            ValueError: If n_modes is not a positive integer.
        """
        n_modes = _validate_n_modes(n_modes)
        return [
            {"mode": n, "frequency_Hz": round(self.natural_frequency(n), 4)}
            for n in range(1, n_modes + 1)
        ]


# ---------------------------------------------------------------------------
# VIV screening assessment
# ---------------------------------------------------------------------------

class VIVScreeningResult(BaseModel):
    """Overall VIV screening result."""
    screening_pass: bool = Field(..., description="True if VIV screening passes (no lock-in)")
    modes_checked: int = Field(..., description="Number of modes checked")
    critical_mode: Optional[int] = Field(None, description="Mode number at risk of lock-in")
    critical_vr: Optional[float] = Field(None, description="Reduced velocity of critical mode")
    details: List[Dict] = Field(default_factory=list, description="Per-mode check details")
    disposition: str = Field(
        "screened",
        description="screened, unstable, or undeclared_inputs (no pass on model defaults)",
    )
    undeclared_inputs: List[str] = Field(
        default_factory=list,
        description="Physical inputs taken from illustrative model defaults, not case data",
    )


# Physical inputs that a case shall declare; model defaults are illustrative only.
DECLARED_SCREENING_INPUTS = (
    "outer_diameter", "current_speed", "kinematic_viscosity", "mass_ratio", "damping_ratio",
)
DECLARED_BEAM_INPUTS = (
    "length", "outer_diameter", "inner_diameter", "youngs_modulus",
    "mass_per_length", "effective_tension", "boundary",
)


def _undeclared_inputs(viv_input: "VIVScreeningInput", beam: "BeamProperties") -> List[str]:
    """Physical fields left at illustrative model defaults (#3283 V09)."""
    return [
        f"input.{name}" for name in DECLARED_SCREENING_INPUTS
        if name not in viv_input.model_fields_set
    ] + [
        f"beam.{name}" for name in DECLARED_BEAM_INPUTS
        if name not in beam.model_fields_set
    ]


def viv_screening(
    viv_input: VIVScreeningInput,
    beam: BeamProperties,
    n_modes: int = 10,
) -> VIVScreeningResult:
    """Perform VIV screening assessment for a riser or pipeline span.

    Checks reduced velocity for each mode against lock-in criteria.

    Args:
        viv_input: VIV screening parameters.
        beam: Beam properties for natural frequency calculation.
        n_modes: Number of modes to check.

    Returns:
        VIVScreeningResult with pass/fail and details.

    Raises:
        ValueError: If n_modes is not a positive integer.

    Reference: DNV-RP-C205 Section 9, DNV-RP-F105 Section 5.
    """
    n_modes = _validate_n_modes(n_modes)
    undeclared = _undeclared_inputs(viv_input, beam)
    if beam.is_unstable:
        return VIVScreeningResult(screening_pass=False, modes_checked=0, disposition="unstable",
                                  undeclared_inputs=undeclared)
    details = []
    critical_mode = None
    critical_vr = None
    overall_pass = True
    largest_response = -1.0

    for mode_n in range(1, n_modes + 1):
        fn = beam.natural_frequency(mode_n)
        check = viv_input.check_reduced_velocity(fn)
        check["mode"] = mode_n
        # Between the two bands DNV-RP-F105 (2006) still gives an in-line response
        # (4.3.5, to V_R = 4.5) and a cross-flow one (Figure 4-5, from V_R = 2).
        vr = viv_input.current_speed / (fn * viv_input.outer_diameter)
        # The response curve covers 4 to 8 only. In the rest of the lock-in band the
        # response is not established, which is not the same as zero.
        modelled = CF_RESPONSE_VR_RANGE[0] <= vr <= CF_RESPONSE_VR_RANGE[1]
        amplitude = None if check["cross_flow_lock_in"] and not modelled else (
            estimate_response_amplitude(
                vr, viv_input.outer_diameter, viv_input.stability_parameter, decimals=None))
        if check["cross_flow_lock_in"] and amplitude is not None and not amplitude > 0:
            # Inclusive band edge or suppressed response: a locked mode with zero
            # modelled A/D is indeterminate, not zero response (#3283 V02).
            amplitude = None
        check["a_d_ratio"] = amplitude
        between_bands = 3.5 < vr < min(viv_input.lock_in_vr_range[0], 4.5)
        if check["cross_flow_lock_in"] or check["in_line_lock_in"] or between_bands:
            overall_pass = False
            # A flagged mode without an established response ranks above a zero one.
            response = 1e-9 if check["a_d_ratio"] is None else check["a_d_ratio"]
            if response > largest_response:
                critical_mode = mode_n
                critical_vr = check["reduced_velocity"]
                largest_response = response

        details.append(check)

    # A verdict on illustrative defaults is not a screening of the case (#3283 V09).
    disposition = "undeclared_inputs" if undeclared else "screened"
    return VIVScreeningResult(
        screening_pass=overall_pass and not undeclared,
        modes_checked=n_modes,
        critical_mode=critical_mode,
        critical_vr=critical_vr,
        details=details,
        disposition=disposition,
        undeclared_inputs=undeclared,
    )


def round_positive(value: float, decimals: int) -> float:
    """Round for presentation without turning a positive value into zero.

    A value that would round to zero keeps four significant figures instead
    (#3283 V03: rounding zeroed a positive near-boundary response).
    """
    rounded = round(value, decimals)
    if rounded == 0 and value > 0:
        return float(f"{value:.4g}")
    return rounded


def estimate_response_amplitude(
    reduced_velocity: float,
    outer_diameter: float,
    stability_parameter: float,
    decimals: Optional[int] = 4,
) -> float:
    """Estimate cross-flow VIV response amplitude A/D.

    The default rounds to four decimals for presentation. Damage and verdict
    calculations shall pass ``decimals=None``: rounding converts a positive
    near-boundary response to zero (issue #3283, V03).

    Simplified empirical relation from DNV-RP-C205 Figure 9-3:
    A/D ≈ f(Vr, Ks)

    For Ks < 1:  A/D ≈ 1.0 in lock-in range
    For Ks > 16: A/D ≈ 0 (VIV suppressed)

    Args:
        reduced_velocity: Reduced velocity Vr.
        outer_diameter: Hydrodynamic diameter (m).
        stability_parameter: Stability parameter Ks.

    Returns:
        Estimated A/D ratio (amplitude / diameter).

    ``outer_diameter`` is validated but does not enter the dimensionless
    ratio; dimensional amplitude is A = (A/D) * D at the caller.

    Reference: DNV-RP-C205 Figure 9-3.
    """
    reduced_velocity = _finite_argument("reduced_velocity", reduced_velocity)
    outer_diameter = _finite_argument("outer_diameter", outer_diameter, positive=True)
    stability_parameter = _finite_argument("stability_parameter", stability_parameter)
    if decimals is not None and (
        isinstance(decimals, bool) or not isinstance(decimals, Integral) or decimals < 0
    ):
        raise ValueError(f"decimals must be None or an integer >= 0, got {decimals!r}")
    # Check if in lock-in range (cross-flow: 4-8)
    lower, upper = CF_RESPONSE_VR_RANGE
    if reduced_velocity < lower or reduced_velocity > upper:
        return 0.0

    # Peak A/D vs Ks (simplified exponential decay)
    if stability_parameter <= 0:
        a_d_peak = 1.0
    else:
        a_d_peak = 1.0 * math.exp(-0.15 * stability_parameter)

    # Parabolic shape within lock-in range
    vr_center = (lower + upper) / 2.0
    vr_width = (upper - lower) / 2.0
    shape = max(0, 1.0 - ((reduced_velocity - vr_center) / vr_width) ** 2)

    amplitude = a_d_peak * shape
    return amplitude if decimals is None else round(amplitude, decimals)
