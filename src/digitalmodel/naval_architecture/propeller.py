"""4-quadrant propeller performance model.

Implements the Wageningen B-series propeller using:
- 1st-quadrant: Oosterveld & van Oossanen (1975) polynomial regression
  (39 KT + 47 KQ coefficients from Bernitsas et al. 1981)
- All quadrants: β-angle parameterisation with CT*(β), CQ*(β)
  (Fourier series from van Lammeren et al. 1969 / MARIN Report 60482-1)

References:
- Roddy, Hess & Faller (2007), Ship Technology Research 54:3, doi:10.1179/str.2007.54.3.002
- Carlton (2007), Marine Propellers and Propulsion, Ch. 4
- McTaggart (2005), DRDC Atlantic TM 2005-071

WRK-1280 | Parent: WRK-1147
"""

import math
from typing import Optional

from digitalmodel.naval_architecture._checks import finite, finite_real, positive

# ---------------------------------------------------------------------------
# 1st-quadrant polynomial coefficients
# Source: Oosterveld & van Oossanen (1975) via Bernitsas et al. (1981)
# Code ref: github.com/nickholt15/wageningen/bseries.py
# ---------------------------------------------------------------------------

_KT_COEFFS = [
    8.80496e-03, -2.04554e-01, 1.66351e-01, 1.58114e-01, -1.47581e-01,
    -4.81497e-01, 4.15437e-01, 1.44043e-02, -5.30054e-02, 1.43481e-02,
    6.06826e-02, -1.25894e-02, 1.09689e-02, -1.33698e-01, 6.38407e-03,
    -1.32718e-03, 1.68496e-01, -5.07214e-02, 8.54559e-02, -5.04475e-02,
    1.04650e-02, -6.48272e-03, -8.41728e-03, 1.68424e-02, -1.02296e-03,
    -3.17791e-02, 1.86040e-02, -4.10798e-03, -6.06848e-04, -4.98190e-03,
    2.59830e-03, -5.60528e-04, -1.63652e-03, -3.28787e-04, 1.16502e-04,
    6.90904e-04, 4.21749e-03, 5.65229e-05, -1.46564e-03,
]

_KT_S = [
    0, 1, 0, 0, 2, 1, 0, 0, 2, 0, 1, 0, 1, 0, 0,
    2, 3, 0, 2, 3, 1, 2, 0, 1, 3, 0, 1, 0, 0, 1,
    2, 3, 1, 1, 2, 0, 0, 3, 0,
]

_KT_T = [
    0, 0, 1, 2, 0, 1, 2, 0, 0, 1, 1, 0, 0, 3, 6,
    6, 0, 0, 0, 0, 6, 6, 3, 3, 3, 3, 0, 2, 0, 0,
    0, 0, 2, 6, 6, 0, 3, 6, 3,
]

_KT_U = [
    0, 0, 0, 0, 1, 1, 1, 0, 0, 0, 0, 1, 1, 0, 0,
    0, 1, 2, 2, 2, 2, 2, 0, 0, 0, 1, 2, 2, 0, 0,
    0, 0, 0, 0, 0, 1, 1, 1, 2,
]

_KT_V = [
    0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 0, 0,
    0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 2, 2,
    2, 2, 2, 2, 2, 2, 2, 2, 2,
]

_KQ_COEFFS = [
    3.79368e-03, 8.86523e-03, -3.22410e-02, 3.44778e-03, -4.08811e-02,
    -1.08009e-01, -8.85381e-02, 1.88561e-01, -3.70871e-03, 5.13696e-03,
    2.09449e-02, 4.74319e-03, -7.23408e-03, 4.38388e-03, -2.69403e-02,
    5.58082e-02, 1.61886e-02, 3.18086e-03, 1.58960e-02, 4.71729e-02,
    1.96283e-02, -5.02782e-02, -3.00550e-02, 4.17122e-02, -3.97722e-02,
    -3.50024e-03, -1.06854e-02, 1.10903e-03, -3.13912e-04, 3.59850e-03,
    -1.42121e-03, -3.83637e-03, 1.26803e-02, -3.18278e-03, 3.34268e-03,
    -1.83491e-03, 1.12451e-04, -2.97228e-05, 2.69551e-04, 8.32650e-04,
    1.55334e-03, 3.02683e-04, -1.84300e-04, -4.25399e-04, 8.69243e-05,
    -4.65900e-04, 5.54194e-05,
]

_KQ_S = [
    0, 2, 1, 0, 0, 1, 2, 0, 1, 0, 1, 2, 2, 1, 0,
    3, 0, 1, 0, 1, 3, 0, 3, 2, 0, 0, 3, 3, 0, 3,
    0, 1, 0, 2, 0, 1, 3, 3, 1, 2, 0, 0, 0, 0, 3,
    0, 1,
]

_KQ_T = [
    0, 0, 1, 2, 1, 1, 1, 2, 0, 1, 1, 1, 0, 1, 2,
    0, 3, 3, 0, 0, 0, 1, 1, 2, 3, 6, 0, 3, 6, 0,
    6, 0, 2, 3, 6, 1, 2, 6, 0, 0, 2, 6, 0, 3, 3,
    6, 6,
]

_KQ_U = [
    0, 0, 0, 0, 1, 1, 1, 1, 0, 0, 0, 0, 1, 1, 1,
    1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 0, 0, 0, 1,
    1, 2, 2, 2, 2, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2,
    2, 2,
]

_KQ_V = [
    0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1,
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1,
    1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2,
    2, 2,
]


# Wageningen B-series regression range (Oosterveld & van Oossanen 1975).
_Z_RANGE = (2, 7)
_AE_A0_RANGE = (0.30, 1.05)
_PD_RANGE = (0.50, 1.40)
# Upper bound of the J scan used to locate the KT = 0 advance ratio.
_J_SCAN_MAX = 3.0


def _validate_bseries_geometry(PD: float, AE_A0: float, Z: int) -> None:
    """NB-08: raise ValueError outside the B-series regression range."""
    if isinstance(Z, bool) or int(Z) != Z or not (_Z_RANGE[0] <= Z <= _Z_RANGE[1]):
        raise ValueError(
            f"Z={Z!r} is outside the B-series regression range "
            f"{_Z_RANGE[0]}-{_Z_RANGE[1]} blades"
        )
    if not (finite_real(AE_A0) and _AE_A0_RANGE[0] <= AE_A0 <= _AE_A0_RANGE[1]):
        raise ValueError(
            f"AE_A0={AE_A0!r} is outside the B-series regression range "
            f"{_AE_A0_RANGE[0]}-{_AE_A0_RANGE[1]}"
        )
    if not (finite_real(PD) and _PD_RANGE[0] <= PD <= _PD_RANGE[1]):
        raise ValueError(
            f"PD={PD!r} is outside the B-series regression range "
            f"{_PD_RANGE[0]}-{_PD_RANGE[1]}"
        )


def _poly(coeffs, s_exp, t_exp, u_exp, v_exp, J, PD, AE_A0, Z) -> float:
    result = 0.0
    for i in range(len(coeffs)):
        result += (
            coeffs[i]
            * J ** s_exp[i]
            * PD ** t_exp[i]
            * AE_A0 ** u_exp[i]
            * Z ** v_exp[i]
        )
    return result


def _kt_poly(J: float, PD: float, AE_A0: float, Z: int) -> float:
    return _poly(_KT_COEFFS, _KT_S, _KT_T, _KT_U, _KT_V, J, PD, AE_A0, Z)


def _kq_poly(J: float, PD: float, AE_A0: float, Z: int) -> float:
    return _poly(_KQ_COEFFS, _KQ_S, _KQ_T, _KQ_U, _KQ_V, J, PD, AE_A0, Z)


def kt_zero_advance_ratio(PD: float, AE_A0: float, Z: int) -> float:
    """Advance ratio at which the B-series KT polynomial first reaches zero.

    The open-water regression covers J from 0 up to this value; beyond it the
    polynomial is an extrapolation.
    """
    _validate_bseries_geometry(PD, AE_A0, Z)
    step = 0.01
    j_lo = 0.0
    kt_lo = _kt_poly(j_lo, PD, AE_A0, Z)
    while j_lo < _J_SCAN_MAX:
        j_hi = j_lo + step
        kt_hi = _kt_poly(j_hi, PD, AE_A0, Z)
        if kt_hi <= 0.0 < kt_lo:
            for _ in range(60):
                j_mid = 0.5 * (j_lo + j_hi)
                if _kt_poly(j_mid, PD, AE_A0, Z) > 0.0:
                    j_lo = j_mid
                else:
                    j_hi = j_mid
            return j_hi
        j_lo, kt_lo = j_hi, kt_hi
    raise ValueError(
        f"KT polynomial has no zero for J in [0, {_J_SCAN_MAX}] "
        f"(PD={PD}, AE_A0={AE_A0}, Z={Z})"
    )


def _validate_advance_ratio(J: float, PD: float, AE_A0: float, Z: int) -> None:
    """NB-08: J must lie in [0, J(KT=0)] for the 1st-quadrant regression."""
    _validate_bseries_geometry(PD, AE_A0, Z)
    if not (finite_real(J) and J >= 0.0):
        raise ValueError(f"J={J!r} must be finite and >= 0")
    j_max = kt_zero_advance_ratio(PD, AE_A0, Z)
    if J > j_max + 1e-9:
        raise ValueError(
            f"J={J} exceeds the B-series regression range (KT = 0 at "
            f"J={j_max:.4f}); the polynomial is not evaluated beyond it"
        )


def wageningen_kt(J: float, PD: float, AE_A0: float, Z: int) -> float:
    """Wageningen B-series thrust coefficient KT (1st quadrant).

    Args:
        J: Advance ratio V_A/(n·D), must be ≥ 0
        PD: Pitch-diameter ratio P/D
        AE_A0: Expanded area ratio A_E/A_0
        Z: Number of blades

    Returns:
        KT: Thrust coefficient (non-dimensional)

    Raises:
        ValueError: if Z, P/D, AE/A0 or J lie outside the regression range
            (J beyond the KT = 0 advance ratio included).
    """
    _validate_advance_ratio(J, PD, AE_A0, Z)
    return _kt_poly(J, PD, AE_A0, Z)


def wageningen_kq(J: float, PD: float, AE_A0: float, Z: int) -> float:
    """Wageningen B-series torque coefficient KQ (1st quadrant).

    Args:
        J: Advance ratio V_A/(n·D), must be ≥ 0
        PD: Pitch-diameter ratio P/D
        AE_A0: Expanded area ratio A_E/A_0
        Z: Number of blades

    Returns:
        KQ: Torque coefficient (non-dimensional)

    Raises:
        ValueError: if Z, P/D, AE/A0 or J lie outside the regression range
            (J beyond the KT = 0 advance ratio included).
    """
    _validate_advance_ratio(J, PD, AE_A0, Z)
    return _kq_poly(J, PD, AE_A0, Z)


# ---------------------------------------------------------------------------
# 4-quadrant parameterisation — Roddy et al. (2007) Eqs. 1-6
# ---------------------------------------------------------------------------

def advance_angle(V_A: float, n: float, D: float) -> float:
    """Hydrodynamic pitch angle β (degrees).

    β = atan2(V_A, 0.7π·n·D), mapped to [0°, 360°).

    Args:
        V_A: Advance velocity at propeller plane (m/s), signed
        n: Rotational speed (rev/s), signed
        D: Propeller diameter (m)
    """
    finite(V_A=V_A, n=n)
    positive(D=D)
    circumferential = 0.7 * math.pi * n * D
    beta_rad = math.atan2(V_A, circumferential)
    beta_deg = math.degrees(beta_rad)
    if beta_deg < 0:
        beta_deg += 360.0
    return beta_deg


def reference_velocity(V_A: float, n: float, D: float) -> float:
    """Reference velocity V_R = sqrt(V_A² + (0.7π·n·D)²)."""
    finite(V_A=V_A, n=n)
    positive(D=D)
    circumferential = 0.7 * math.pi * n * D
    return math.sqrt(V_A**2 + circumferential**2)


def ct_star_from_kt(KT: float, J: float) -> float:
    """Convert KT to CT* — Roddy et al. Eq. 5.

    CT* = 8·KT / (π·(J² + (0.7π)²))
    """
    finite(KT=KT, J=J)
    denom = math.pi * (J**2 + (0.7 * math.pi) ** 2)
    return 8.0 * KT / denom


def cq_star_from_kq(KQ: float, J: float) -> float:
    """Convert KQ to CQ* — Roddy et al. Eq. 6.

    CQ* = 8·KQ / (π·(J² + (0.7π)²))
    """
    finite(KQ=KQ, J=J)
    denom = math.pi * (J**2 + (0.7 * math.pi) ** 2)
    return 8.0 * KQ / denom


def kt_from_ct_star(ct_star: float, J: float) -> float:
    """Convert CT* back to KT — inverse of Roddy et al. Eq. 5.

    KT = CT* · π · (J² + (0.7π)²) / 8
    """
    finite(ct_star=ct_star, J=J)
    return ct_star * math.pi * (J**2 + (0.7 * math.pi) ** 2) / 8.0


def kq_from_cq_star(cq_star: float, J: float) -> float:
    """Convert CQ* back to KQ — inverse of Roddy et al. Eq. 6.

    KQ = CQ* · π · (J² + (0.7π)²) / 8
    """
    finite(cq_star=cq_star, J=J)
    return cq_star * math.pi * (J**2 + (0.7 * math.pi) ** 2) / 8.0


# ---------------------------------------------------------------------------
# 4-quadrant model — hybrid polynomial + physics-based approach
# ---------------------------------------------------------------------------

# Upper β (degrees) of the 1st quadrant. The polynomial itself is evaluated
# only up to the β at which KT = 0 (see FourQuadrantPropeller._q1_beta_max).
_Q1_BETA_MAX = 90.0


def _q1_from_polynomial(beta_deg: float, PD: float, AE_A0: float, Z: int,
                         coeff: str) -> float:
    """Evaluate CT* or CQ* in Q1 using Wageningen polynomial."""
    J = 0.7 * math.pi * math.tan(math.radians(beta_deg))
    if coeff == "ct":
        K = _kt_poly(J, PD, AE_A0, Z)
        return ct_star_from_kt(K, J)
    K = _kq_poly(J, PD, AE_A0, Z)
    return cq_star_from_kq(K, J)


def _q234_physics_estimate(beta_deg: float, ct0: float, cq0: float,
                            coeff: str) -> float:
    """Physics-based estimate for Q2-Q4 CT*/CQ*.

    Uses the physical behaviour documented in Carlton (2007) Ch. 4:
    - Q2 (90-180): crash-stop, CT*<0 (braking), CQ*<0 (windmilling)
    - Q3 (180-270): astern driving needs signed torque data
    - Q4 (270-360): backing with ahead rotation, CT*>0, CQ*>0

    Approximated as sinusoidal variation with amplitude scaled to Q1 bollard.
    The coefficients of the sinusoids have no source, the sign of the result
    does not follow the list above over the whole of each quadrant (CT* is
    negative at 270 deg, for example), and the curve is not continuous with Q1.
    """
    beta_rad = math.radians(beta_deg)
    amp = abs(ct0) if coeff == "ct" else abs(cq0)

    if coeff == "ct":
        # CT* ≈ positive in Q1/Q4, negative in Q2/Q3
        # Dominant shape: ~cos(β) with higher harmonics
        return amp * (0.6 * math.cos(beta_rad) + 0.4 * math.cos(2 * beta_rad))
    if 90 < beta_deg < 270:
        raise NotImplementedError("reverse rotation requires signed torque data via load_fourier()")
    return amp * (0.5 + 0.3 * math.cos(beta_rad) + 0.2 * math.cos(2 * beta_rad))


class FourQuadrantPropeller:
    """4-quadrant propeller performance model.

    Q1 (0° to β at KT = 0): Wageningen polynomial converted to CT*/CQ*.
    Q1 beyond KT = 0 (over-advanced, below 90°): no model without Fourier
    coefficients; ``ct_star``/``cq_star`` raise ValueError (NB-08).
    Q2–Q4 (90°–360°): NotImplementedError without Fourier coefficients, unless
    ``allow_unsourced_estimate`` is True. The estimate is a sinusoid scaled to
    Q1 bollard whose coefficients have no source (NB-08). Reverse rotation
    always requires Fourier data for torque.

    For exact Q2-Q4 data, load MARIN Fourier coefficients via load_fourier().

    Args:
        Z: Number of blades
        AE_A0: Expanded area ratio
        PD: Pitch-diameter ratio
        allow_unsourced_estimate: True accepts the sinusoidal Q2-Q4 estimate
    """

    def __init__(self, Z: int, AE_A0: float, PD: float, *,
                 allow_unsourced_estimate: bool = False):
        self.allow_unsourced_estimate = allow_unsourced_estimate
        _validate_bseries_geometry(PD, AE_A0, Z)
        self.Z = Z
        self.AE_A0 = AE_A0
        self.PD = PD
        self._fourier_ct: Optional[dict] = None
        self._fourier_cq: Optional[dict] = None
        # Cache bollard values for scaling Q2-Q4 estimates
        self._ct0 = _q1_from_polynomial(0.0, PD, AE_A0, Z, "ct")
        self._cq0 = _q1_from_polynomial(0.0, PD, AE_A0, Z, "cq")
        # β at which the polynomial KT reaches zero (end of regression range).
        self._q1_beta_max = math.degrees(
            math.atan(kt_zero_advance_ratio(PD, AE_A0, Z) / (0.7 * math.pi))
        )

    def _check_beta(self, beta_deg: float) -> float:
        if not finite_real(beta_deg):
            raise ValueError(f"beta_deg={beta_deg!r} must be finite")
        beta_deg = beta_deg % 360.0
        if self._q1_beta_max < beta_deg < _Q1_BETA_MAX:
            raise ValueError(
                f"beta={beta_deg:.2f} deg is beyond the B-series polynomial "
                f"range (KT = 0 at beta={self._q1_beta_max:.2f} deg); load "
                "Fourier coefficients for over-advanced 1st-quadrant operation"
            )
        if beta_deg >= _Q1_BETA_MAX and self.allow_unsourced_estimate is not True:
            raise NotImplementedError(
                f"beta={beta_deg:.2f} deg is in quadrants 2-4, which are not "
                "evaluated without four-quadrant data: call load_fourier(), or "
                "set allow_unsourced_estimate=True to accept a sinusoidal "
                "estimate whose coefficients have no source"
            )
        return beta_deg

    def load_fourier(self, ct_A: list[float], ct_B: list[float],
                     cq_C: list[float], cq_D: list[float]) -> None:
        """Load validated Fourier coefficients for full 4-quadrant coverage.

        Source: MARIN Report 60482-1 (1984) or Carlton (2007) Table 4.3.
        When loaded, these override the physics-based Q2-Q4 estimates.
        """
        arrays = [list(values) for values in (ct_A, ct_B, cq_C, cq_D)]
        if not arrays[0] or len({len(values) for values in arrays}) != 1:
            raise ValueError("Fourier arrays must be nonempty and have matching lengths")
        if not all(finite_real(v) for values in arrays for v in values):
            raise ValueError("Fourier coefficients must be finite real numbers")
        self._fourier_ct = {"A": arrays[0], "B": arrays[1]}
        self._fourier_cq = {"C": arrays[2], "D": arrays[3]}

    def ct_star(self, beta_deg: float) -> float:
        """CT*(β) at any advance angle."""
        if self._fourier_ct is None:
            beta_deg = self._check_beta(beta_deg)
        elif not finite_real(beta_deg):
            raise ValueError(f"beta_deg={beta_deg!r} must be finite")
        beta_deg = beta_deg % 360.0

        # If Fourier coefficients loaded, use them everywhere
        if self._fourier_ct is not None:
            return _fourier_eval(
                self._fourier_ct["A"], self._fourier_ct["B"], beta_deg
            )

        # Q1: polynomial within its regression range
        if 0.0 <= beta_deg <= self._q1_beta_max:
            return _q1_from_polynomial(
                beta_deg, self.PD, self.AE_A0, self.Z, "ct"
            )

        # Q2-Q4: physics-based estimate
        return _q234_physics_estimate(beta_deg, self._ct0, self._cq0, "ct")

    def cq_star(self, beta_deg: float) -> float:
        """CQ*(β) at any advance angle."""
        if self._fourier_cq is None:
            beta_deg = self._check_beta(beta_deg)
        elif not finite_real(beta_deg):
            raise ValueError(f"beta_deg={beta_deg!r} must be finite")
        beta_deg = beta_deg % 360.0

        if self._fourier_cq is not None:
            return _fourier_eval(
                self._fourier_cq["C"], self._fourier_cq["D"], beta_deg
            )

        if 0.0 <= beta_deg <= self._q1_beta_max:
            return _q1_from_polynomial(
                beta_deg, self.PD, self.AE_A0, self.Z, "cq"
            )

        return _q234_physics_estimate(beta_deg, self._ct0, self._cq0, "cq")

    def thrust(self, V_A: float, n: float, D: float, rho: float = 1025.0) -> float:
        """Dimensional thrust T (N) at any operating point."""
        positive(rho=rho)
        beta = advance_angle(V_A, n, D)
        V_R = reference_velocity(V_A, n, D)
        ct = self.ct_star(beta)
        return ct * 0.5 * rho * V_R**2 * math.pi / 4.0 * D**2

    def torque(self, V_A: float, n: float, D: float, rho: float = 1025.0) -> float:
        """Dimensional torque Q (N·m) at any operating point."""
        positive(rho=rho)
        beta = advance_angle(V_A, n, D)
        if n < 0 and self._fourier_cq is None:
            raise NotImplementedError("reverse rotation requires signed torque data via load_fourier()")
        V_R = reference_velocity(V_A, n, D)
        cq = self.cq_star(beta)
        return cq * 0.5 * rho * V_R**2 * math.pi / 4.0 * D**3


def _fourier_eval(A: list[float], B: list[float], beta_deg: float) -> float:
    """Evaluate Fourier series: A_0/2 + Σ[A_k·cos(k·β) + B_k·sin(k·β)]."""
    beta_rad = math.radians(beta_deg)
    result = A[0] / 2.0
    for k in range(1, len(A)):
        result += A[k] * math.cos(k * beta_rad) + B[k] * math.sin(k * beta_rad)
    return result


# ---------------------------------------------------------------------------
# Convenience functions for dimensional output
# ---------------------------------------------------------------------------

def four_quadrant_thrust(
    V_A: float, n: float, D: float, rho: float,
    Z: int, AE_A0: float, PD: float,
    *, allow_unsourced_estimate: bool = False,
) -> float:
    """Compute propeller thrust (N); see FourQuadrantPropeller for its limits."""
    prop = FourQuadrantPropeller(
        Z=Z, AE_A0=AE_A0, PD=PD, allow_unsourced_estimate=allow_unsourced_estimate
    )
    return prop.thrust(V_A, n, D, rho)


def four_quadrant_torque(
    V_A: float, n: float, D: float, rho: float,
    Z: int, AE_A0: float, PD: float,
    *, allow_unsourced_estimate: bool = False,
) -> float:
    """Compute propeller torque (N·m); see FourQuadrantPropeller for its limits."""
    prop = FourQuadrantPropeller(
        Z=Z, AE_A0=AE_A0, PD=PD, allow_unsourced_estimate=allow_unsourced_estimate
    )
    return prop.torque(V_A, n, D, rho)
