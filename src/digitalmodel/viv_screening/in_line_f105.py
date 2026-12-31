"""In-line VIV response and stress range by DNV-RP-F105, February 2006, Sec. 4.3.

The clauses, equations and tables below were read in that edition. The symbols
follow the document: V_Rd = V_R * gamma_f and K_sd = K_s / gamma_k (4.3.5
guidance note). The flow is a steady current, so psi_alpha,IL = 1 (4.3.7).
"""

import math
from dataclasses import dataclass

EDITION = "DNV-RP-F105, February 2006"

# Table 2-2, general safety factors for fatigue: eta and gamma_k by safety class.
_SAFETY_CLASS = {"low": (1.0, 1.0), "normal": (0.5, 1.15), "high": (0.25, 1.30)}
GAMMA_S = 1.3
GAMMA_ON_IL = 1.1

# Table 2-3, safety factor for natural frequencies, by free span type (2.6.3).
_GAMMA_F = {
    "very_well_defined": {"low": 1.0, "normal": 1.0, "high": 1.0},
    "well_defined": {"low": 1.05, "normal": 1.1, "high": 1.15},
    "not_well_defined": {"low": 1.1, "normal": 1.2, "high": 1.3},
}

# Figure 4-5: the cross-flow response is zero at and below V_Rd = 2 and at and
# above V_Rd = 16. Between them cross-flow VIV, and the in-line motion it
# induces (4.1.2, 4.2.2), can occur.
CF_RESPONSE_VRD = (2.0, 16.0)


def _check_range(v_r_low: float, v_r_high: float) -> None:
    if not (math.isfinite(v_r_low) and math.isfinite(v_r_high)):
        raise ValueError(f"V_R range must be finite, got {v_r_low}, {v_r_high}")
    if v_r_low > v_r_high:
        raise ValueError(f"v_r_low {v_r_low} must not exceed v_r_high {v_r_high}")


@dataclass(frozen=True)
class InLineResponse:
    """Design in-line response model for one stability parameter."""

    safety_class: str
    span_type: str
    k_s: float
    eta: float
    gamma_k: float
    gamma_f: float
    r_1: float = 1.0
    r_2: float = 1.0

    @property
    def k_sd(self) -> float:
        return self.k_s / self.gamma_k

    @property
    def a_2(self) -> float:
        """(A_Y,2 / D), 4.3.5; zero once K_sd reaches 1.8."""
        return max(0.13 * (1 - self.k_sd / 1.8) * self.r_2, 0.0)

    @property
    def a_1(self) -> float:
        """(A_Y,1 / D), 4.3.5."""
        return max(0.18 * (1 - self.k_sd / 1.2) * self.r_1, self.a_2)

    @property
    def v_onset(self) -> float:
        if self.k_sd < 0.4:
            onset = 1.0
        elif self.k_sd <= 1.6:
            onset = 0.6 + self.k_sd
        else:
            onset = 2.2
        return onset / GAMMA_ON_IL

    @property
    def v_end(self) -> float:
        return 4.5 - 0.8 * self.k_sd if self.k_sd < 1.0 else 3.7

    @property
    def band(self) -> tuple[float, float]:
        """Response range as V_R = U / (f_n D), without the factor on f_n."""
        return self.v_onset / self.gamma_f, self.v_end / self.gamma_f

    def amplitude(self, v_rd: float) -> float:
        """(A_Y / D) at a design reduced velocity, Figure 4-2."""
        if not math.isfinite(v_rd):
            raise ValueError("v_rd must be finite")
        v_1 = self.v_onset + 10 * self.a_1
        v_2 = self.v_end - 2 * self.a_2
        if self.a_1 == 0 or not self.v_onset < v_rd < self.v_end:
            return 0.0
        if v_rd <= v_1:
            return (v_rd - self.v_onset) / 10
        if v_rd <= v_2:
            return self.a_1 + (self.a_2 - self.a_1) * (v_rd - v_1) / (v_2 - v_1)
        return (self.v_end - v_rd) / 2

    def maximum_amplitude(self, v_r_low: float, v_r_high: float) -> float:
        """Largest (A_Y / D) over a range of V_R.

        The curve rises to V_R,1 and does not rise after it, so the maximum is
        at the point of the range nearest to V_R,1. Reversed or non-finite
        bounds are refused: they gave the amplitude at the wrong end (#7121).
        """
        _check_range(v_r_low, v_r_high)
        low, high = v_r_low * self.gamma_f, v_r_high * self.gamma_f
        peak = self.v_onset + 10 * self.a_1
        return self.amplitude(min(high, max(low, peak)))

    def stress_range(self, unit_stress: float, amplitude: float) -> float:
        """S_IL = 2 A_IL (A_Y / D) psi_alpha,IL gamma_s, 4.3.3."""
        return 2 * unit_stress * amplitude * GAMMA_S

    def cross_flow_possible(self, v_r_low: float, v_r_high: float) -> bool:
        _check_range(v_r_low, v_r_high)
        low, high = CF_RESPONSE_VRD
        return v_r_high * self.gamma_f > low and v_r_low * self.gamma_f < high

    def echo(self) -> dict:
        """Declared selection, resolved factors and model coordinates."""
        return {
            "safety_class": self.safety_class,
            "span_type": self.span_type,
            "eta": self.eta,
            "gamma_k": self.gamma_k,
            "gamma_f": self.gamma_f,
            "gamma_s": GAMMA_S,
            "gamma_on_IL": GAMMA_ON_IL,
            "R_I_theta_1": self.r_1,
            "R_I_theta_2": self.r_2,
            "K_s": self.k_s,
            "K_sd": self.k_sd,
            "V_Rd_onset": self.v_onset,
            "V_Rd_end": self.v_end,
            "A_Y1_over_D": self.a_1,
            "A_Y2_over_D": self.a_2,
            "standard": f"{EDITION}, Sec. 4.3; Tables 2-2 and 2-3",
        }


def stability_parameter(mass_ratio: float, damping_ratio: float) -> float:
    """K_s = 4 pi m_e zeta_T / (rho D^2), 4.1.8.

    With m* = m_e / (rho pi D^2 / 4), added mass included, this is
    pi^2 m* zeta_T. The hydrodynamic part of zeta_T is zero in lock-in (4.1.9).
    """
    if not math.isfinite(mass_ratio) or mass_ratio <= 0:
        raise ValueError(f"mass_ratio must be finite and > 0, got {mass_ratio}")
    if not math.isfinite(damping_ratio) or damping_ratio < 0:
        raise ValueError(f"damping_ratio must be finite and >= 0, got {damping_ratio}")
    return math.pi**2 * mass_ratio * damping_ratio


def reduction_factors(turbulence: float, flow_angle_deg: float) -> tuple[float, float]:
    """R_I,theta,1 and R_I,theta,2 of 4.3.6, each held within 0 and 1.

    Figure 4-3 draws both as 1 for a turbulence intensity up to 0.03.
    ``flow_angle_deg`` is the angle between flow and pipe, 0 to 90 degrees.
    """
    if not math.isfinite(turbulence) or turbulence < 0:
        raise ValueError(f"turbulence must be finite and >= 0, got {turbulence}")
    if not math.isfinite(flow_angle_deg) or not 0 <= flow_angle_deg <= 90:
        raise ValueError(f"flow_angle_deg must be finite and in [0, 90], got {flow_angle_deg}")
    excess = max(turbulence - 0.03, 0.0)
    angle = math.radians(flow_angle_deg)
    r_1 = 1 - math.pi**2 * (math.pi / 2 - math.sqrt(2) * angle) * excess
    r_2 = 1 - excess / 0.17
    return min(max(r_1, 0.0), 1.0), min(max(r_2, 0.0), 1.0)


def build(
    safety_class: str,
    span_type: str,
    mass_ratio: float,
    damping_ratio: float,
    turbulence: float | None = None,
    flow_angle_deg: float | None = None,
) -> InLineResponse:
    """Resolve the Table 2-2 and 2-3 factors and the response model."""
    if safety_class not in _SAFETY_CLASS:
        raise ValueError(f"safety_class must be one of {sorted(_SAFETY_CLASS)}")
    if span_type not in _GAMMA_F:
        raise ValueError(f"span_type must be one of {sorted(_GAMMA_F)}")
    if (turbulence is None) != (flow_angle_deg is None):
        raise ValueError("turbulence_intensity and flow_angle_deg are required together")
    r_1 = r_2 = 1.0  # upper bound of 4.3.6 when the flow is not described
    if turbulence is not None:
        r_1, r_2 = reduction_factors(turbulence, flow_angle_deg)
    eta, gamma_k = _SAFETY_CLASS[safety_class]
    return InLineResponse(
        safety_class=safety_class,
        span_type=span_type,
        k_s=stability_parameter(mass_ratio, damping_ratio),
        eta=eta,
        gamma_k=gamma_k,
        gamma_f=_GAMMA_F[span_type][safety_class],
        r_1=r_1,
        r_2=r_2,
    )
