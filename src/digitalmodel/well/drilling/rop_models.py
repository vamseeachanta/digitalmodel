"""Bourgoyne–Young and fitted power-law penetration rates.

The eight-factor model uses field units. Bourgoyne and Young (1974),
SPE 4238, wrote the hydraulic factor f8 with Eckel's hydraulic Reynolds
number. This module uses the later jet-impact-force power law of
Bourgoyne, Millheim, Chenevert and Young, Applied Drilling Engineering,
SPE Textbook Series vol. 2 (1986). The reference values below (4 klbf/in,
100 rpm, 1000 lbf, 9 ppg) are assumed from that textbook form; they were
not checked against the licensed text.
The separate empirical power law retains the legacy WarrenROP API name.
Warren (1987), SPE 13259, treats cutting generation and removal separately.

Both return RopPrediction dataclasses for consistent downstream handling.
Both predict methods refuse NaN, infinite, boolean and text inputs and a
non-finite rate (a Warren NaN once returned 0 ft/hr, #7856 F11). The WOB and
RPM sensitivities divide by the actual finite-difference step when the lower
point is clamped at zero (#7856 F12).
"""

import math
from dataclasses import dataclass
from typing import Sequence

from digitalmodel.common.validate import finite, non_negative, positive


@dataclass
class RopPrediction:
    """Result from any ROP model."""
    rop_ft_hr: float
    model: str


class BourgoineYoungROP:
    """
    Bourgoyne-Young eight-factor ROP model.

    Field-unit coefficients multiply depth in ft, gradients in ppg and
    overbalance expressed as depth times equivalent gradient. The normal
    pore gradient is 9 ppg. Reference weight, rotary speed and jet force
    are 4 klbf/in, 100 rpm and 1000 lbf.

    Parameters
    ----------
    a1 : formation strength coefficient (intercept in log space)
    a2 : normal compaction coefficient (depth effect)
    a3 : under-compaction coefficient (transition zone)
    a4 : overbalance / chip hold-down coefficient
    a5 : WOB per unit bit diameter exponent
    a6 : RPM exponent
    a7 : bit tooth wear coefficient
    a8 : hydraulic jet impact exponent
    pore_gradient_ppg : formation gradient, required for nonzero a3
    threshold_klb_in : minimum drilling weight per inch, default zero
    jet_force_lbf : impact force, required for nonzero a8

    a1-a8 must be finite int, float or NumPy real scalars; NaN, inf, None,
    booleans, complex values, timedelta and text are refused.
    """

    def __init__(
        self,
        a1: float,
        a2: float,
        a3: float,
        a4: float,
        a5: float,
        a6: float,
        a7: float,
        a8: float,
        *,
        pore_gradient_ppg: float | None = None,
        threshold_klb_in: float = 0.0,
        jet_force_lbf: float | None = None,
    ) -> None:
        # Every coefficient is a finite real scalar; 1.0 ** nan is 1.0, so a
        # missing exponent would otherwise vanish at a reference condition.
        self.a1, self.a2, self.a3, self.a4, self.a5, self.a6, self.a7, self.a8 = (
            finite(f"a{i}", value)
            for i, value in enumerate((a1, a2, a3, a4, a5, a6, a7, a8), start=1)
        )
        self.threshold = non_negative("threshold_klb_in", threshold_klb_in)
        if self.threshold >= 4:
            raise ValueError("threshold_klb_in must be below 4")
        if a3 and pore_gradient_ppg is None:
            raise ValueError("pore_gradient_ppg required for nonzero a3")
        if a8 and jet_force_lbf is None:
            raise ValueError("jet_force_lbf required for nonzero a8")
        self.pore = 9 if pore_gradient_ppg is None else positive("pore_gradient_ppg", pore_gradient_ppg)
        self.jet = 1000 if jet_force_lbf is None else positive("jet_force_lbf", jet_force_lbf)

    def predict(
        self,
        depth_ft: float,
        wob_klb: float,
        rpm: float,
        bit_dia_in: float,
        overbalance_kpsi: float,
        bit_wear: float,
    ) -> RopPrediction:
        """
        Predict ROP using the Bourgoyne-Young model.

        Parameters
        ----------
        depth_ft        : vertical depth, ft
        wob_klb         : weight on bit, kilo-lbf
        rpm             : rotary speed, RPM
        bit_dia_in      : bit diameter, inches
        overbalance_kpsi: overbalance pressure (mud weight - pore pressure), kpsi
        bit_wear        : fractional bit wear 0 (new) to 1 (fully worn)

        Each input must be a finite int, float or NumPy real scalar, with
        depth_ft >= 0; NaN, inf, None, booleans and text are refused.

        Returns
        -------
        RopPrediction with rop_ft_hr (a float) and model="bourgoyne_young";
        a non-finite product (e.g. a NaN coefficient) raises ValueError.
        """
        depth_ft, wob_klb, rpm, bit_dia_in, overbalance_kpsi, bit_wear = _by_inputs(
            depth_ft, wob_klb, rpm, bit_dia_in, overbalance_kpsi, bit_wear
        )

        # zero WOB or zero RPM: the bit is not drilling
        if wob_klb / bit_dia_in <= self.threshold or rpm == 0.0:
            return RopPrediction(rop_ft_hr=0.0, model="bourgoyne_young")

        # f1: formation strength (base intercept)
        f1 = math.exp(2.303 * self.a1)

        f2 = math.exp(2.303 * self.a2 * (10000 - depth_ft))
        f3 = math.exp(2.303 * self.a3 * depth_ft**.69 * (self.pore - 9))
        # D * (pore gradient - circulating EMW) = -overbalance_psi / .052.
        f4 = math.exp(-2.303 * self.a4 * overbalance_kpsi * 1000 / .052)
        f5 = ((wob_klb / bit_dia_in - self.threshold) / (4 - self.threshold)) ** self.a5
        f6 = (rpm / 100.0) ** self.a6
        f7 = math.exp(-self.a7 * bit_wear)
        f8 = (self.jet / 1000) ** self.a8

        rop = f1 * f2 * f3 * f4 * f5 * f6 * f7 * f8
        return RopPrediction(rop_ft_hr=max(0.0, _finite(rop)), model="bourgoyne_young")

    def sensitivity_wob(
        self,
        depth_ft: float,
        wob_klb: float,
        rpm: float,
        bit_dia_in: float,
        overbalance_kpsi: float,
        bit_wear: float,
        delta: float = 0.5,
    ) -> float:
        """Return dROP/dWOB (ft/hr per klb) via finite difference.

        Central difference over WOB +/- delta; when WOB < delta the lower
        point is 0 klb and the step is WOB + delta. delta must be > 0.
        """
        delta = _positive_delta(delta)
        wob_klb = non_negative("wob_klb", wob_klb)
        hi, lo = wob_klb + delta, max(0.0, wob_klb - delta)
        r_hi = self.predict(depth_ft, hi, rpm, bit_dia_in, overbalance_kpsi, bit_wear)
        r_lo = self.predict(depth_ft, lo, rpm, bit_dia_in, overbalance_kpsi, bit_wear)
        # divide by the actual step: below delta the lower point is clamped at 0
        return (r_hi.rop_ft_hr - r_lo.rop_ft_hr) / (hi - lo)

    def sensitivity_rpm(
        self,
        depth_ft: float,
        wob_klb: float,
        rpm: float,
        bit_dia_in: float,
        overbalance_kpsi: float,
        bit_wear: float,
        delta: float = 5.0,
    ) -> float:
        """Return dROP/dRPM (ft/hr per RPM) via finite difference.

        Central difference over RPM +/- delta; when RPM < delta the lower
        point is 0 RPM and the step is RPM + delta. delta must be > 0.
        """
        delta = _positive_delta(delta)
        rpm = non_negative("rpm", rpm)
        hi, lo = rpm + delta, max(0.0, rpm - delta)
        r_hi = self.predict(depth_ft, wob_klb, hi, bit_dia_in, overbalance_kpsi, bit_wear)
        r_lo = self.predict(depth_ft, wob_klb, lo, bit_dia_in, overbalance_kpsi, bit_wear)
        # divide by the actual step: below delta the lower point is clamped at 0
        return (r_hi.rop_ft_hr - r_lo.rop_ft_hr) / (hi - lo)


class WarrenROP:
    """
    Fitted power law for penetration rate. The model identifier is retained for compatibility.

        ROP = K * (WOB / d_b)^a * RPM^b

    where WOB is in klb, d_b is bit diameter in inches, RPM is rotary speed.
    K, a, b are empirical constants fitted from offset-well data.

    Parameters
    ----------
    K : pre-exponential coefficient (formation + bit type)
    a : WOB/diameter exponent (typically 0.4–0.8)
    b : RPM exponent (typically 0.3–0.6)
    """

    def __init__(self, K: float, a: float, b: float) -> None:
        self.K = finite("K", K)
        self.a = finite("a", a)
        self.b = finite("b", b)

    def predict(
        self,
        wob_klb: float,
        rpm: float,
        bit_dia_in: float,
    ) -> RopPrediction:
        """
        Predict ROP using a fitted power law.

        Parameters
        ----------
        wob_klb    : weight on bit, kilo-lbf
        rpm        : rotary speed, RPM
        bit_dia_in : bit diameter, inches (must be > 0)

        Returns
        -------
        RopPrediction with rop_ft_hr and model="warren". Each input must be
        a finite int, float or NumPy real scalar; NaN, inf, None, booleans and
        text are refused, and a non-finite product (e.g. a NaN K) raises.
        """
        wob_klb, rpm, bit_dia_in = _real_numbers(
            ("wob_klb", "rpm", "bit_dia_in"), (wob_klb, rpm, bit_dia_in)
        )
        if wob_klb < 0.0:
            raise ValueError("wob_klb must be >= 0")
        if rpm < 0.0:
            raise ValueError("rpm must be >= 0")
        if bit_dia_in <= 0.0:
            raise ValueError("bit_dia_in must be > 0")

        if wob_klb == 0.0 or rpm == 0.0:
            return RopPrediction(rop_ft_hr=0.0, model="warren")

        rop = self.K * (wob_klb / bit_dia_in) ** self.a * rpm ** self.b
        return RopPrediction(rop_ft_hr=max(0.0, _finite(rop, "Warren", "K, a, b")), model="warren")

    @classmethod
    def fit_from_data(
        cls,
        wob_klb: Sequence[float],
        rpm: Sequence[float],
        bit_dia_in: Sequence[float],
        rop_ft_hr: Sequence[float],
    ) -> "WarrenROP":
        """
        Fit K, a, b via log-linear least squares.

        Linearises:   ln(ROP) = ln(K) + a*ln(WOB/d_b) + b*ln(RPM)
        Then solves the 3×3 normal equations directly (no scipy dependency).

        Parameters
        ----------
        wob_klb, rpm, bit_dia_in, rop_ft_hr : equal-length sequences of floats

        Returns
        -------
        WarrenROP instance with fitted K, a, b
        """
        # Validate inputs
        n = len(wob_klb)
        if not (len(rpm) == len(bit_dia_in) == len(rop_ft_hr) == n):
            raise ValueError("wob_klb, rpm, bit_dia_in, rop_ft_hr must be same length")
        if n < 3:
            raise ValueError("fit_from_data requires at least 3 data points (3 unknowns)")

        # Build design matrix X (n × 3) and response y (n,)
        # row i: [1, ln(WOB_i/d_i), ln(RPM_i)]
        # y_i = ln(ROP_i)
        x0 = [1.0] * n
        x1 = [math.log(positive("wob_klb", w) / positive("bit_dia_in", d)) for w, d in zip(wob_klb, bit_dia_in)]
        x2 = [math.log(positive("rpm", r)) for r in rpm]
        y = [math.log(positive("rop_ft_hr", rop)) for rop in rop_ft_hr]

        # Normal equations: (X^T X) beta = X^T y
        # X^T X is 3×3; solve analytically via Cramer's rule
        def dot(u: list[float], v: list[float]) -> float:
            return sum(ui * vi for ui, vi in zip(u, v))

        # Assemble 3×3 matrix A and rhs b
        cols = [x0, x1, x2]
        A = [[dot(cols[i], cols[j]) for j in range(3)] for i in range(3)]
        rhs = [dot(cols[i], y) for i in range(3)]

        # Gaussian elimination with partial pivoting
        aug = [A[i][:] + [rhs[i]] for i in range(3)]
        for col in range(3):
            # Find pivot
            pivot_row = max(range(col, 3), key=lambda r: abs(aug[r][col]))
            aug[col], aug[pivot_row] = aug[pivot_row], aug[col]
            pivot = aug[col][col]
            if abs(pivot) < 1e-12:
                raise ValueError("Singular system — data may be collinear")
            for row in range(col + 1, 3):
                factor = aug[row][col] / pivot
                aug[row] = [aug[row][k] - factor * aug[col][k] for k in range(4)]

        # Back substitution
        beta = [0.0] * 3
        for row in range(2, -1, -1):
            beta[row] = aug[row][3]
            for k in range(row + 1, 3):
                beta[row] -= aug[row][k] * beta[k]
            beta[row] /= aug[row][row]

        ln_K, a, b = beta
        return cls(K=math.exp(ln_K), a=a, b=b)


_BY_INPUT_NAMES = (
    "depth_ft", "wob_klb", "rpm", "bit_dia_in", "overbalance_kpsi", "bit_wear",
)


def _by_inputs(*values: object) -> tuple[float, ...]:
    """Check the six BourgoineYoungROP.predict inputs and return them as floats.

    Accepted: int, float or NumPy real scalar (numbers.Real), finite, not
    bool. Ranges: depth_ft >= 0, wob_klb >= 0, rpm >= 0, bit_dia_in > 0,
    bit_wear in [0, 1]; overbalance_kpsi may be negative (underbalance).
    """
    checked = _real_numbers(_BY_INPUT_NAMES, values)
    depth_ft, wob_klb, rpm, bit_dia_in, _, bit_wear = checked
    if depth_ft < 0.0:
        raise ValueError("depth_ft must be >= 0")
    if wob_klb < 0.0:
        raise ValueError("wob_klb must be >= 0")
    if rpm < 0.0:
        raise ValueError("rpm must be >= 0")
    if bit_dia_in <= 0.0:
        raise ValueError("bit_dia_in must be > 0")
    if not 0.0 <= bit_wear <= 1.0:
        raise ValueError("bit_wear must be in [0, 1]")
    return tuple(checked)


def _real_numbers(names: Sequence[str], values: Sequence[object]) -> list[float]:
    """Return values as floats; each must be a finite real number, not a bool.

    Accepted: int, float or NumPy real scalar (numbers.Real). NumPy Booleans
    are not numbers.Real and are refused with the Python bool.
    """
    import numbers

    checked = []
    for name, value in zip(names, values):
        if isinstance(value, bool) or not isinstance(value, numbers.Real):
            kind = type(value).__name__
            raise TypeError(f"{name} must be a real number, not {kind}")
        number = float(value)
        if not math.isfinite(number):
            raise ValueError(f"{name} must be finite, got {number!r}")
        checked.append(number)
    return checked


def _positive_delta(delta: float) -> float:
    """Return a finite, positive finite-difference step."""
    (delta,) = _real_numbers(("delta",), (delta,))
    if delta <= 0.0:
        raise ValueError(f"delta must be > 0, got {delta!r}")
    return delta


def _finite(rop: float, model: str = "Bourgoyne-Young", coefficients: str = "a1-a8") -> float:
    """Return rop as a float; a NaN or inf product (bad coefficients) raises."""
    rop = float(rop)
    if not math.isfinite(rop):
        raise ValueError(f"{model} ROP is not finite ({rop!r}); check {coefficients}")
    return rop
