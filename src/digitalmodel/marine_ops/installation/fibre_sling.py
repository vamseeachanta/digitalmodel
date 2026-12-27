"""Fibre-rope and wire-rope sling properties: stiffness, elongation and creep.

General relations for slings and lifting ropes used in rigging design and in
the reduction of load-elongation test records:

* line stiffness ``k = EA / L``, elastic elongation ``dL = T L / EA`` and
  strain ``T / EA`` (Hooke's law for a linear-elastic rope);
* axial stiffness from a measured strain at a load, ``EA = T / eps``, and from
  a catalogue elongation at a fraction of the break load,
  ``EA = p * MBL / eps``;
* the secant stiffness between two test points, ``(T2 - T1) / (eps2 - eps1)``;
* nominal rope area ``pi D**2 / 4`` and effective (load-bearing) area
  ``f * n * pi D**2 / 4`` for ``n`` parts and fill factor ``f``; apparent
  modulus ``EA / A``;
* rope stiffness ``EA = delta F / delta eps`` (a finite secant, as above) and non-dimensional stiffness
  ``Kr = EA / MBS`` (ABS Guidance Notes on the Application of Fiber Rope for
  Offshore Mooring, August 2011, updated February 2014, Section 3, 3/3.1.2,
  Eqs. 3.1 and 3.2);
* a linear mean-load model of the dynamic stiffness
  ``Krd = Krd0 + (Krd_ref - Krd0) * Lm / Lm_ref``. This is an assumption of
  this module, not the ABS model: ABS Section 3, 3/4.1, Eq. 3.3 recommends
  ``Krd = alpha + beta Lm + gamma T + delta log(P)``, with load amplitude ``T``
  and loading period ``P``, and keeps all three terms unless test data justify
  a simpler formulation. The interpolation and its 50 % MBS reference need
  such data for the rope in question;
* fibre break stress from tenacity, ``sigma [MPa] = 1000 * tenacity [N/tex]
  * specific gravity`` (1 N/tex = 1 kN m/g; stress = tenacity * density);
* secondary (steady) creep as a power law of load or stress,
  ``eps_dot = A * x**n`` (Norton form). ``A`` and ``n`` are material fits
  supplied by the caller in the units of the fit, e.g. per day with ``x`` in
  percent of break load, or per second with ``x`` in MPa. No material
  coefficients are built in; take them from the rope maker or the
  classification guidance for the fibre, grade and temperature;
* creep strain at constant rate ``eps = eps_dot * t``;
* two springs in series ``k = k1 k2 / (k1 + k2)``.

Units: any consistent set unless a function says otherwise.
"""

from __future__ import annotations

import math

__all__ = [
    "line_stiffness",
    "elastic_elongation",
    "axial_strain",
    "axial_stiffness_from_strain",
    "axial_stiffness_from_break_fraction",
    "secant_axial_stiffness",
    "load_fraction",
    "rope_nominal_area",
    "rope_effective_area",
    "apparent_modulus",
    "linear_density_to_density",
    "non_dimensional_stiffness",
    "dynamic_stiffness_linear_mean_load",
    "tenacity_to_break_stress_mpa",
    "power_law_creep_rate",
    "creep_strain_constant_rate",
    "springs_in_series",
]


def _finite(name: str, value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return value


def _positive(name: str, value: float) -> float:
    value = _finite(name, value)
    if value <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return value


def _nonzero(name: str, value: float) -> float:
    value = _finite(name, value)
    if value == 0.0:
        raise ValueError(f"{name} must be non-zero")
    return value


def line_stiffness(axial_stiffness: float, length: float) -> float:
    """Axial line stiffness ``k = EA / L`` (e.g. kN/m from kN and m)."""
    return _positive("axial_stiffness", axial_stiffness) / _positive("length", length)


def elastic_elongation(tension: float, length: float, axial_stiffness: float) -> float:
    """Elastic elongation ``dL = T L / EA``."""
    return _finite("tension", tension) * _positive("length", length) / _positive("axial_stiffness", axial_stiffness)


def axial_strain(tension: float, axial_stiffness: float) -> float:
    """Elastic strain ``T / EA`` (fraction, not percent)."""
    return _finite("tension", tension) / _positive("axial_stiffness", axial_stiffness)


def axial_stiffness_from_strain(tension: float, strain: float) -> float:
    """Axial stiffness from a load and its strain, ``EA = T / eps``."""
    return _finite("tension", tension) / _nonzero("strain", strain)


def _fraction(name: str, value: float) -> float:
    if isinstance(value, bool):
        raise ValueError(f"{name} must be numeric")
    value = _positive(name, value)
    if value > 1:
        raise ValueError(f"{name} must not exceed 1")
    return value


def axial_stiffness_from_break_fraction(break_load: float, load_fraction_of_break: float, strain: float) -> float:
    """Axial stiffness from a catalogue strain at a fraction of the break load.

    ``EA = p * MBL / eps``; ``p`` and ``eps`` are fractions (0.2 and 0.0115 for
    "1.15 % elongation at 20 % of break").
    """
    return (
        _positive("break_load", break_load)
        * _fraction("load_fraction_of_break", load_fraction_of_break)
        / _positive("strain", strain)
    )


def secant_axial_stiffness(load_1: float, load_2: float, strain_1: float, strain_2: float) -> float:
    """Secant stiffness between two load-strain points, ``(T2 - T1) / (eps2 - eps1)``."""
    return (_finite("load_2", load_2) - _finite("load_1", load_1)) / _nonzero(
        "strain difference", _finite("strain_2", strain_2) - _finite("strain_1", strain_1)
    )


def load_fraction(load: float, reference_load: float) -> float:
    """Load as a fraction of a reference (e.g. of the break load)."""
    return _finite("load", load) / _positive("reference_load", reference_load)


def rope_nominal_area(diameter: float) -> float:
    """Nominal circle area of a rope, ``pi D**2 / 4``."""
    diameter = _positive("diameter", diameter)
    return math.pi / 4.0 * diameter**2


def rope_effective_area(diameter: float, parts: float = 1.0, fill_factor: float = 1.0) -> float:
    """Load-bearing area ``f * n * pi D**2 / 4`` of ``n`` rope parts.

    The fill factor ``f`` (net fibre or metallic area over circle area) is a
    property of the rope construction and is supplied by the caller.
    """
    parts = _positive("parts", parts)
    fill_factor = _fraction("fill_factor", fill_factor)
    return fill_factor * parts * rope_nominal_area(diameter)


def apparent_modulus(axial_stiffness: float, area: float) -> float:
    """Apparent elastic modulus ``E = EA / A``."""
    return _finite("axial_stiffness", axial_stiffness) / _positive("area", area)


def linear_density_to_density(mass_per_length: float, area: float) -> float:
    """Bulk density from mass per unit length and area, ``m / A``."""
    return _finite("mass_per_length", mass_per_length) / _positive("area", area)


def non_dimensional_stiffness(axial_stiffness: float, break_strength: float) -> float:
    """Non-dimensional rope stiffness ``Kr = EA / MBS`` (ABS fibre rope Guidance Notes, 2011
    updated 2014, Section 3, Eq. 3.2)."""
    return _finite("axial_stiffness", axial_stiffness) / _positive("break_strength", break_strength)


def dynamic_stiffness_linear_mean_load(
    stiffness_at_zero: float,
    stiffness_at_reference: float,
    mean_load: float,
    reference_mean_load: float = 50.0,
) -> float:
    """Dynamic stiffness varying linearly with mean load.

    ``Krd = Krd0 + (Krd_ref - Krd0) * Lm / Lm_ref`` - the linear form
    ``Krd = alpha + beta * Lm`` with the two constants given as stiffnesses at
    zero and at a reference mean load (both in percent of MBS by default).

    Assumption, not the ABS model: the result depends on mean load only, so
    ``(20, 30, 25)`` gives 20 + (30 - 20) x 25/50 = 25 whatever the load
    amplitude or period. ABS (2011, updated 2014) Section 3, 3/4.1, Eq. 3.3
    also has amplitude and period terms and accepts a simpler form only when
    test data justify it. The 50 % MBS reference is also an assumption; use
    this form only with data for the rope that support it.
    """
    k0 = _finite("stiffness_at_zero", stiffness_at_zero)
    k_ref = _finite("stiffness_at_reference", stiffness_at_reference)
    return _finite("mean_load", mean_load) / _positive("reference_mean_load", reference_mean_load) * (k_ref - k0) + k0


def tenacity_to_break_stress_mpa(tenacity_n_per_tex: float, specific_gravity: float) -> float:
    """Fibre break stress in MPa from tenacity in N/tex and fibre specific gravity.

    Stress = tenacity * density. 1 N/tex = 1 N / (1e-6 kg/m) = 1e6 N m/kg and
    a specific gravity ``s`` is a density of ``1000 s`` kg/m3, so the stress is
    ``1e9 s`` Pa = ``1000 s`` MPa per N/tex (equivalently 1 cN/tex = 10 s MPa).
    """
    return 1000.0 * _finite("tenacity_n_per_tex", tenacity_n_per_tex) * _positive(
        "specific_gravity", specific_gravity
    )


def power_law_creep_rate(load_measure: float, coefficient: float, exponent: float) -> float:
    """Steady creep rate ``A * x**n`` (Norton power law).

    ``x`` is the load measure of the fit (percent of break load, or stress) and
    the rate is in the time unit of ``A``. Coefficients are material fits
    supplied by the caller.
    """
    x = _finite("load_measure", load_measure)
    if x < 0.0:
        raise ValueError("load_measure must be non-negative")
    return _finite("coefficient", coefficient) * x ** _finite("exponent", exponent)


def creep_strain_constant_rate(rate: float, duration: float) -> float:
    """Creep strain accumulated at a constant rate, ``eps = eps_dot * t``."""
    duration = _finite("duration", duration)
    if duration < 0.0:
        raise ValueError("duration must be non-negative")
    return _finite("rate", rate) * duration


def springs_in_series(stiffness_1: float, stiffness_2: float) -> float:
    """Stiffness of two springs in series, ``k1 k2 / (k1 + k2)``."""
    k1 = _positive("stiffness_1", stiffness_1)
    k2 = _positive("stiffness_2", stiffness_2)
    return k1 * k2 / (k1 + k2)
