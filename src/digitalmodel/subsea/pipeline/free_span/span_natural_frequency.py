"""
Free-span fundamental frequency approximation.

DNV-RP-F105 (February 2006) Sec. 6.7.2 provides background on the fundamental
mode. DNV's PET manual (Eq. 4.18) adds the axial and sag terms under one root.
This module uses the product of separate axial and sag factors for all supports.
    f_n = C1 / (2π L²) × √((1 + CSF) EI / m_e) × √(1 + Se/Pcr) × √(1 + Ce(δ/D)²)

Clause numbers are assumed pending verification against the 2006 edition.
Sec. 6.8 covers higher order modes of isolated single spans. Sec. 6.9.1
addresses added mass Ca. The assumed range for the approximate formulae is
L/Ds below 140 (Sec. 6.7.1). This module does not enforce that limit.

C1 boundary-condition factors (angular eigenvalue squared):
    pinned-pinned  C1 = π²   ≈ 9.87
    fixed-fixed    C1 = 22.4
    fixed-pinned   C1 = 15.42

Directional sag coefficients Ce are approximations used by this module:
    pinned-pinned  Ce_IL = 0.4,  Ce_CF = 0.2
    fixed-fixed    Ce_IL = 0.2,  Ce_CF = 0.1
    fixed-pinned   Ce_IL = 0.3,  Ce_CF = 0.15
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

# Ce IL/CF correction factors (sag effect on effective span stiffness)
_CE_IL = {
    BoundaryConditionF105.PINNED_PINNED: 0.4,
    BoundaryConditionF105.FIXED_FIXED: 0.2,
    BoundaryConditionF105.FIXED_PINNED: 0.3,
}
_CE_CF = {
    BoundaryConditionF105.PINNED_PINNED: 0.2,
    BoundaryConditionF105.FIXED_FIXED: 0.1,
    BoundaryConditionF105.FIXED_PINNED: 0.15,
}

# Still-water added mass coefficient: DNV-RP-F105 (February 2006) Sec. 6.9.1, page 34.
# The March 2002 edition gives the same expression in Sec. 6.7.1, page 31. Sec. 4.5
# gives a different coefficient, for the cross-flow response frequency.
_CA_GAP_LIMIT = 0.8  # e/D at and above which the seabed has no effect


def _added_mass_coefficient(e_over_D: float) -> float:
    """Added mass coefficient Ca at gap ratio e/D, DNV-RP-F105 (2006) Sec. 6.9.1.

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
    """Validate quantities consumed by frequency, onset and Level-1 checks."""
    if not isinstance(inp, PipeSpanInput):
        raise ValueError("inp must be a PipeSpanInput")
    for name in ("od_m", "wt_m", "span_length_m", "e_modulus_pa",
                 "steel_density_kgm3", "water_density_kgm3", "gamma_k",
                 "gamma_on_IL", "gamma_on_CF", "gamma_IL", "gamma_CF",
                 "stress_concentration_factor", "gamma_s"):
        _validate_finite(name, getattr(inp, name), strictly_positive=True)
    if 2.0 * inp.wt_m >= inp.od_m:
        raise ValueError("wt_m must be less than od_m / 2")
    _validate_finite("coating_mass_kgm", inp.coating_mass_kgm, minimum=0.0)
    _validate_finite("concrete_stiffness_factor", inp.concrete_stiffness_factor, minimum=0.0)
    if inp.hydrodynamic_od_m is not None:
        _validate_finite("hydrodynamic_od_m", inp.hydrodynamic_od_m, strictly_positive=True)
        if inp.hydrodynamic_od_m < inp.od_m:
            raise ValueError("hydrodynamic_od_m must not be less than od_m")
    for name in ("content_density_kgm3", "current_velocity_ms", "seabed_gap_m",
                 "sag_m", "structural_damping", "hydrodynamic_damping"):
        _validate_finite(name, getattr(inp, name), minimum=0.0)
    if inp.wave_velocity_ms is not None:
        _validate_finite("wave_velocity_ms", inp.wave_velocity_ms, minimum=0.0)
    _validate_finite("effective_axial_force_N", inp.effective_axial_force_N)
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
        self._id_m = inp.od_m - 2.0 * inp.wt_m
        self._EI = self._bending_stiffness()
        self._m_e = self._effective_mass()

    # ------------------------------------------------------------------
    # Private geometry helpers
    # ------------------------------------------------------------------

    def _bending_stiffness(self) -> float:
        """EI [N·m²] for hollow circular section."""
        I = math.pi / 64.0 * (self._inp.od_m**4 - self._id_m**4)
        return self._inp.e_modulus_pa * I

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
        """Positive Euler compressive load [N] for the selected supports.

        Times (1 + CSF), DNV-RP-F105 (February 2006) Sec. 6.7.2; CSF = 0 by default.
        """
        return (_EULER_FACTORS[self._inp.bc] * self._EI
                * (1.0 + self._inp.concrete_stiffness_factor) / self._inp.span_length_m**2)

    @property
    def is_axially_stable(self) -> bool:
        """Whether axial force remains above the compressive Euler limit."""
        return self._inp.effective_axial_force_N > -self.critical_compressive_load_N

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

        F105 (2006) Sec. 6.7.2 is background (clause assumed). The product of
        axial and sag factors adds a cross-term (Se/Pcr) × Ce(δ/D)² under the root.
        DNV's PET manual, Eq. 4.18, combines the two contributions additively.

        Se is the effective axial force (tension positive).
        Pcr = (1 + CSF) × k_bc × EI / L², with k_bc from Euler end conditions.
        Concrete stiffening also scales the base frequency by √(1 + CSF).
        Compression at or beyond Pcr raises ValueError.
        """
        ce = _validate_finite("ce", ce, minimum=0.0)
        self.require_axial_stability()
        inp = self._inp
        C1 = _C1[inp.bc]
        # D in the sag ratio includes the coating (F105 2006, assumed
        # Sec. 6.7.2 and Sec. 1.14 symbol list).
        sag_ratio = inp.sag_m / hydrodynamic_diameter(inp)
        sag_factor = math.sqrt(max(0.0, 1.0 + ce * sag_ratio**2))
        # Apply axial load independently of the directional sag correction.
        Pcr = self.critical_compressive_load_N
        axial_factor = math.sqrt(1.0 + inp.effective_axial_force_N / Pcr)
        # Concrete stiffening scales the base frequency by unity when CSF = 0.
        base_freq = (C1 / (_TWO_PI * inp.span_length_m**2)) * math.sqrt(
            (1.0 + inp.concrete_stiffness_factor) * self._EI / self._m_e
        )
        return base_freq * sag_factor * axial_factor

    # ------------------------------------------------------------------
    # Public interface
    # ------------------------------------------------------------------

    def fn_IL(self) -> float:
        """In-line frequency approximation [Hz].

        See F105 (2006) Sec. 6.7.2 for background (clause assumed).
        """
        return self._fn(_CE_IL[self._inp.bc])

    def fn_CF(self) -> float:
        """Cross-flow frequency approximation [Hz].

        See F105 (2006) Sec. 6.7.2 for background (clause assumed).
        CF uses a smaller Ce than IL. At zero sag the two frequencies agree.
        """
        return self._fn(_CE_CF[self._inp.bc])

    def compute(self) -> NaturalFrequencyResult:
        """Return NaturalFrequencyResult with fn_IL, fn_CF, m_e, EI."""
        return NaturalFrequencyResult(
            fn_IL_hz=self.fn_IL(),
            fn_CF_hz=self.fn_CF(),
            m_effective_kgm=self._m_e,
            EI_Nm2=self._EI,
        )
