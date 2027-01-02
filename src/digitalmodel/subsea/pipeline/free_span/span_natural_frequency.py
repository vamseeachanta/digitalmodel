"""
Free-span fundamental frequency approximation. All F105 clause, table and
page locations in this module are assumed pending verification against the
cited editions.

DNV-RP-F105 (February 2006) Sec. 6.7.2 provides background on the fundamental
mode. DNV PET v4.1, Eq. 4.18 (PDF page 36), adds the axial and sag terms
under one root, using angular eigenvalues here:
    f_n = C1 / (2π L²) × √((1 + CSF) EI / m_e) × √(1 + Se/Pcr + Ce × (δ/D)²)

Sec. 6.8 covers higher order modes of isolated single spans. Sec. 6.9.1
addresses added mass Ca. The assumed range for the approximate formulae is
L/Ds below 140 (Sec. 6.7.1). This module does not enforce that limit.

C1 boundary-condition factors (angular eigenvalue squared):
    pinned-pinned  C1 = π²   ≈ 9.87
    fixed-fixed    C1 = 22.4
    fixed-pinned   C1 = 15.42

PET gives the additive terms and pinned C3 = 0.8. This model assumes
vertical sag acts only in cross-flow (zero in-line coefficient for all
supports). The fixed and mixed cross-flow coefficients are also assumed.
"""
from __future__ import annotations

import math

from digitalmodel.common import validate

from .models import (
    BoundaryConditionF105,
    NaturalFrequencyResult,
    PipeSpanInput,
    hydrodynamic_diameter,
)

# C1 factors: ω₁ = C1 × √(EI / m_e L⁴)  →  f₁ = C1 / (2π) × √(EI / m_e L⁴)
_C1 = {
    BoundaryConditionF105.PINNED_PINNED: 9.87,   # = π²
    BoundaryConditionF105.FIXED_FIXED: 22.4,
    BoundaryConditionF105.FIXED_PINNED: 15.42,
}

_CE_IL = {bc: 0.0 for bc in BoundaryConditionF105}
_CE_CF = {
    BoundaryConditionF105.PINNED_PINNED: 0.8,
    BoundaryConditionF105.FIXED_FIXED: 0.1,
    BoundaryConditionF105.FIXED_PINNED: 0.15,
}

# Still-water added mass coefficient: DNV-RP-F105 (February 2006) Sec. 6.9.1, page 34.
# The March 2002 edition gives the same expression in Sec. 6.7.1, page 31. Sec. 4.5
# gives a different coefficient, for the cross-flow response frequency.
_CA_GAP_LIMIT = 0.8  # e/D at and above which the seabed has no effect


def _added_mass_coefficient(e_over_D: float) -> float:
    """Added mass coefficient Ca at gap ratio e/D, DNV-RP-F105 (2006) Sec. 6.9.1 (assumed).

    Ca = 0.68 + 1.6 / (1 + 5 e/D) for e/D < 0.8
    Ca = 1 for e/D >= 0.8
    Both hold for smooth and rough pipe. The effect of a trench is not included.
    A negative gap is physically impossible and is taken as zero.
    """
    if e_over_D >= _CA_GAP_LIMIT:
        return 1.0
    return 0.68 + 1.6 / (1.0 + 5.0 * max(0.0, e_over_D))


_TWO_PI = 2.0 * math.pi


def _validate_finite(name: str, value: float, *, minimum: float | None = None,
                     strictly_positive: bool = False) -> float:
    """Require a finite real scalar, positive or at least the supplied minimum."""
    try:
        if strictly_positive:
            return validate.positive(name, value)
        number = validate.finite(name, value)
        if minimum is not None and number < validate.finite("minimum", minimum):
            raise ValueError(f"{name} must be >= {minimum}")
        return number
    except (TypeError, ValueError) as exc:
        # Preserve the full domain in the error even when finiteness fails first.
        bound = " and strictly positive" if strictly_positive else (
            f" and >= {minimum}" if minimum is not None else ""
        )
        raise ValueError(f"{name} must be finite{bound}") from exc


def _validate_span_input(inp: PipeSpanInput) -> None:
    """Check the finite real scalars used by the span calculations.

    Dimensions, modulus, steel and water densities and factors are positive.
    Contents density, coating mass, concrete stiffening, speeds, gap, sag and
    damping are non-negative. Axial force is signed. The coated diameter and
    wave speed may be omitted. Supports must be a BoundaryConditionF105.
    """
    if not isinstance(inp, PipeSpanInput):
        raise ValueError("inp must be a PipeSpanInput")
    try:
        for name in ("od_m", "wt_m", "span_length_m", "e_modulus_pa",
                     "steel_density_kgm3", "water_density_kgm3", "gamma_k",
                     "gamma_on_IL", "gamma_on_CF", "gamma_IL", "gamma_CF",
                     "stress_concentration_factor", "gamma_s"):
            validate.positive(name, getattr(inp, name))
        for name in ("content_density_kgm3", "current_velocity_ms", "seabed_gap_m",
                     "sag_m", "structural_damping", "hydrodynamic_damping",
                     "coating_mass_kgm", "concrete_stiffness_factor"):
            validate.non_negative(name, getattr(inp, name))
        if inp.wave_velocity_ms is not None:
            validate.non_negative("wave_velocity_ms", inp.wave_velocity_ms)
        if inp.hydrodynamic_od_m is not None:
            validate.positive("hydrodynamic_od_m", inp.hydrodynamic_od_m)
        validate.finite("effective_axial_force_N", inp.effective_axial_force_N)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if 2.0 * inp.wt_m >= inp.od_m:
        raise ValueError("wt_m must be less than od_m / 2")
    if hydrodynamic_diameter(inp) < inp.od_m:
        raise ValueError("hydrodynamic_od_m must not be less than od_m")
    if not isinstance(inp.bc, BoundaryConditionF105):
        raise ValueError("bc must be a BoundaryConditionF105")


def _fixed_pinned_buckling_root() -> float:
    """First nonzero root of sin(q)-q*cos(q)=0 from Euler end conditions.

    EI*y''''+P*y''=0 with y(0)=y'(0)=y(L)=y''(L)=0 gives tan(q)=q.
    The first nonzero root lies between pi and 3*pi/2. No tabulated
    effective-length coefficient is used.
    """
    lo, hi = math.pi, 1.5 * math.pi
    for _ in range(60):
        mid = (lo + hi) / 2.0
        if math.sin(mid) - mid * math.cos(mid) > 0.0:
            lo = mid
        else:
            hi = mid
    return (lo + hi) / 2.0


_EULER_FACTORS = {
    BoundaryConditionF105.PINNED_PINNED: math.pi**2,
    BoundaryConditionF105.FIXED_FIXED: 4.0 * math.pi**2,
    BoundaryConditionF105.FIXED_PINNED: _fixed_pinned_buckling_root()**2,
}


class SpanNaturalFrequency:
    """Fundamental frequency approximation for in-line and cross-flow motion.

    See F105 (2006) Sec. 6.7.2 for background (clause assumed).

    Supply a PipeSpanInput with finite real scalars and a BoundaryConditionF105.
    Diameters, wall thickness, span, modulus, steel and water densities and
    safety and stress factors must be positive. The wall must be thinner than
    half the steel OD. The optional coated OD must be at least the steel OD.
    Coating mass, CSF, contents density, speeds, gap, sag and damping must be
    non-negative. Omit the coated OD or wave speed with None. Either sign of
    axial force is allowed, but frequency requires Se > -Pcr.

    Usage::

        calc = SpanNaturalFrequency(inp)
        result = calc.compute()   # NaturalFrequencyResult
    """

    def __init__(self, inp: PipeSpanInput) -> None:
        _validate_span_input(inp)
        self._inp = inp

    @property
    def _id_m(self) -> float:
        return self._inp.od_m - 2.0 * self._inp.wt_m

    # ------------------------------------------------------------------
    # Private geometry helpers
    # ------------------------------------------------------------------

    def _bending_stiffness(self) -> float:
        """EI [N·m²] for a valid span with positive modulus and hollow section."""
        _validate_span_input(self._inp)
        # Promote before taking powers so fixed-width integers cannot wrap.
        I = math.pi / 64.0 * (float(self._inp.od_m)**4 - float(self._id_m)**4)
        return float(self._inp.e_modulus_pa) * I

    def _effective_mass(self) -> float:
        """m_e = m_pipe + m_content + m_coating + m_added  [kg/m].

        m_added = Ca(e/D) × ρ_w × (π/4) × D², with D the hydrodynamic (coated)
        diameter. Ca includes the seabed proximity effect, DNV-RP-F105 (2006)
        Sec. 6.9.1.
        """
        inp = self._inp
        A_steel = math.pi / 4.0 * (inp.od_m**2 - self._id_m**2)
        A_bore = math.pi / 4.0 * self._id_m**2
        m_pipe = inp.steel_density_kgm3 * A_steel
        m_content = inp.content_density_kgm3 * A_bore
        d_h = hydrodynamic_diameter(inp)
        e_over_D = inp.seabed_gap_m / d_h
        Ca = _added_mass_coefficient(e_over_D)
        m_added = Ca * inp.water_density_kgm3 * math.pi / 4.0 * d_h**2
        return m_pipe + m_content + inp.coating_mass_kgm + m_added

    # ------------------------------------------------------------------
    # Core formula
    # ------------------------------------------------------------------

    @property
    def critical_compressive_load_N(self) -> float:
        """Finite positive Euler load [N] for the current validated span.

        The pipe must still satisfy _validate_span_input. Length and modulus
        are positive, the wall is thinner than the radius and CSF is non-negative.
        The multiplier (1 + CSF) assumes F105 (February 2006) Sec. 6.7.2.
        """
        inp = self._inp
        try:
            ei = self._bending_stiffness()  # Recheck the pipe before reading the supports.
            load = (_EULER_FACTORS[inp.bc] * ei
                    * (1.0 + float(inp.concrete_stiffness_factor)) / float(inp.span_length_m)**2)
        except (OverflowError, ZeroDivisionError) as exc:
            raise ValueError("critical_compressive_load_N is out of range") from exc
        return validate.positive("critical_compressive_load_N", load)

    @property
    def is_axially_stable(self) -> bool:
        """Whether the checked span's finite signed axial force exceeds −Pcr."""
        limit = self.critical_compressive_load_N
        return float(self._inp.effective_axial_force_N) > -limit

    def require_axial_stability(self) -> None:
        """Reject instability before a caller uses frequency as a divisor."""
        if not self.is_axially_stable:
            raise ValueError(
                f"effective_axial_force_N={self._inp.effective_axial_force_N} N "
                f"reaches or exceeds the axial stability limit for {self._inp.bc.value}; "
                f"critical_compressive_load_N={self.critical_compressive_load_N} N"
            )

    def _fn(self, ce: float) -> float:
        """Fundamental frequency approximation [Hz] for finite real Ce >= 0.

        F105 (2006) Sec. 6.7.2 is background (clause assumed). Axial load and
        vertical sag add in the squared frequency (PET Eq. 4.18).
        Se = effective axial force (positive = tension, raises fn)
        Pcr = (1 + CSF) × k_bc × EI / L², with k_bc from Euler end conditions.
        With concrete stiffening (opt-in, F105 2006 Sec. 6.7.2) f_n is also
        multiplied by √(1 + CSF).
        The axial correction remains an approximation for
        fixed and mixed supports. At and beyond Pcr the straight span has
        buckled and has no natural frequency: ValueError, not 0 Hz.
        """
        ce = _validate_finite("ce", ce, minimum=0.0)
        self.require_axial_stability()
        inp = self._inp
        C1 = _C1[inp.bc]
        # D in the sag ratio includes the coating (F105 2006, assumed
        # Sec. 6.7.2 and Sec. 1.14 symbol list).
        sag_ratio = inp.sag_m / hydrodynamic_diameter(inp)
        stiffness_ratio = 1.0 + inp.effective_axial_force_N / self.critical_compressive_load_N
        # Concrete stiffening, F105 (2006) Sec. 6.7.2: sqrt(1 + CSF); 1 when CSF = 0.
        base_freq = (C1 / (_TWO_PI * inp.span_length_m**2)) * math.sqrt(
            (1.0 + inp.concrete_stiffness_factor) * self._bending_stiffness() / self._effective_mass()
        )
        return base_freq * math.sqrt(stiffness_ratio + ce * sag_ratio**2)

    # ------------------------------------------------------------------
    # Public interface
    # ------------------------------------------------------------------

    def fn_IL(self) -> float:
        """In-line frequency approximation [Hz].

        See F105 (2006) Sec. 6.7.2 for background (clause assumed).
        The in-line sag coefficient is zero, so sag does not change it.
        """
        _validate_span_input(self._inp)
        return self._fn(_CE_IL[self._inp.bc])

    def fn_CF(self) -> float:
        """Cross-flow frequency approximation [Hz].

        See F105 (2006) Sec. 6.7.2 for background (clause assumed).
        At zero sag the cross-flow and in-line frequencies agree.
        """
        _validate_span_input(self._inp)
        return self._fn(_CE_CF[self._inp.bc])

    def compute(self) -> NaturalFrequencyResult:
        """Return NaturalFrequencyResult with fn_IL, fn_CF, m_e, EI."""
        return NaturalFrequencyResult(
            fn_IL_hz=self.fn_IL(),
            fn_CF_hz=self.fn_CF(),
            m_effective_kgm=self._effective_mass(),
            EI_Nm2=self._bending_stiffness(),
        )
