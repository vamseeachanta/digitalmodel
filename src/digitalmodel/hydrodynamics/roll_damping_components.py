"""Component (Ikeda-type) estimate of viscous roll damping for ships and barges.

Potential-flow diffraction gives the wave (radiation) part of roll damping
only. For ships, barges and other long hulls that part is small, and the
response near the roll natural period is governed by viscous contributions
that a diffraction solver does not compute. This module estimates them with
the empirical component method collected by

    S. Chakrabarti, "Empirical calculation of roll damping for ships and
    barges", Ocean Engineering 28 (2001) 915-932,

which restates Ikeda, Himeno and Tanaka (1978), citing Himeno (1981), and
adds a sharp-cornered barge eddy formula (Ikeda 1984 in the paper; Ikeda,
Fujiwara and Katayama 1993 in ITTC 7.5-02-07-04.5). Equation numbers in docstrings are those of that paper. Where
the paper's print departs from its sources, the form in ITTC Recommended
Procedure 7.5-02-07-04.5 (2011 and 2024 revisions) is implemented and the
difference is stated at the function.

The total equivalent linear damping is the sum (eq. 5)

    B_eq = B_F + B_E + B_L + B_W + B_BK

of skin friction, eddy making, lift, wave and bilge keel parts. The split
ignores interaction between the parts, and the coefficients come from model
tests, mostly two-dimensional, at small roll amplitude (about 5 deg, p. 924).

Units: every formula is dimensionally homogeneous, so any consistent set may
be used (SI: kg/m3, m, s, rad, giving N m s/rad). Angles are radians, roll
amplitude included. ``og`` is the vertical distance from the still-water level
down to the roll axis (positive downward), ``og = draft - KG`` for a roll axis
through the centre of gravity.

Damping coefficients returned per unit length carry ``_section`` in the
function name; the rest are whole-hull values.

Edition selection. ``variant`` on the sectional eddy functions changes the
C_R bracket only (``chakrabarti2001``, ``ittc2011``, ``ittc2021`` which prints
the 2011 bracket, ``ittc2024``). For sharp barges, ``og_factor`` selects the
multiplier in the eddy term (1 in the paper, 1.5 in ITTC 2024). Two
further prints differ and are not selectable: ITTC 2011 eq. 2.20, 2021 eq. 44
and 2024 eq. 44 print ``gamma`` with ``(r_max + 2M/H) sqrt(A**2 + B**2)``,
whereas the paper's eq. 20 is ``r_max + (2M/H) sqrt(A**2 + B**2)``. The paper's
reading is kept: it reproduces the midbody C_R of the paper's Fig. 5 (123.5
against about 120), while the ITTC print gives 76 there and a negative C_R for
a B/d 2.5, sigma 0.95 ship section. ITTC 2011 eq. 2.25 prints the bilge-keel
normal force with ``f`` where the paper and ITTC 2024 have ``f**2``; ``f**2``
is used.

Domain. Inputs outside the formulas' physical domain raise
:class:`RollDampingComponentError`: coefficients above one, explicit bilge
radii larger than the section allows, roll amplitudes of 45 deg or more, and
any input combination that drives a dissipation coefficient to zero or below.
Inputs inside the domain but beyond the paper's evidence are returned with
explicit flags on :class:`RollDampingComponents` (``FLAG_*`` constants). No
universal B/T or amplitude cut-off is established by the sources; the paper
states about 5 deg (p. 924) and its examples use 10 deg.

Provenance. Whole-hull results carry a structured citation sidecar
(:class:`digitalmodel.citations.schema.Citation`, one record per equation
group) in ``RollDampingComponents.citations``. Both hull calculators resolve
these before returning. :func:`hull_roll_damping` defaults to the packaged
public source record. :func:`barge_roll_damping` retains the wiki resolver
and its legacy correction for zero-speed radiation inputs.

Conversion to a percentage of critical uses
:func:`digitalmodel.hydrodynamics.diffraction.roll_damping.damping_to_percent_critical`,
so that the critical-damping basis (structural plus added inertia, stated at a
frequency) is the one the AQWA and OrcaWave conversion already uses.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, replace
from pathlib import Path
from typing import Literal, Optional, Sequence

from digitalmodel.citations.schema import Citation, validate_citation

from digitalmodel.hydrodynamics.diffraction.roll_damping import (
    damping_to_percent_critical,
)

__all__ = [
    "BASIS_ROOT",
    "FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES",
    "FLAG_EQ35_WITH_ROUNDED_BILGE",
    "FLAG_STRIP_STATIONS_EXCLUDED",
    "FLAG_STATION_VOLUME_MISMATCH",
    "MAX_AMPLITUDE",
    "PAPER_EXAMPLE_AMPLITUDE",
    "SOURCE_CITATION",
    "ExcludedStation",
    "HullSection",
    "OutsideEmpiricalDomainError",
    "RollDampingComponentError",
    "RollDampingComponents",
    "barge_eddy_damping",
    "barge_roll_damping",
    "bilge_keel_damping_section",
    "bilge_keel_hull_pressure_section",
    "bilge_keel_lever",
    "bilge_keel_normal_section",
    "bilge_radius_from_area_coefficient",
    "drag_route_eddy_damping",
    "eddy_damping_section",
    "eddy_damping_sections",
    "eddy_damping_strip",
    "StripEddyDamping",
    "eddy_forward_speed_factor",
    "eddy_pressure_ratio",
    "equivalent_linear_damping",
    "friction_damping_laminar",
    "friction_damping_turbulent",
    "friction_forward_speed_factor",
    "friction_radius",
    "hull_roll_damping",
    "lewis_coefficients",
    "lift_damping",
    "ship_wetted_area",
    "triangular_section_drag_coefficient",
    "validate_citations",
    "wave_damping_forward_speed",
]

STANDARD_GRAVITY = 9.80665
BASIS_ROOT = Path(__file__).with_name("basis")

EddyVariant = Literal[
    "chakrabarti2001", "ittc2011", "ittc2021", "ittc2024", "as_printed"
]

#: Roll amplitude at and above which no formula here is evaluated (rad).
MAX_AMPLITUDE = math.pi / 4.0
#: Largest amplitude the paper's worked examples use (10 deg, pp. 928-929).
PAPER_EXAMPLE_AMPLITUDE = math.radians(10.0)

FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES = "amplitude_above_paper_examples"
FLAG_EQ35_WITH_ROUNDED_BILGE = "eq35_with_rounded_bilge"
FLAG_STRIP_STATIONS_EXCLUDED = "strip_stations_excluded"
FLAG_STATION_VOLUME_MISMATCH = "station_volume_mismatch"

#: The primary source for the component method. The wiki page is the
#: naval-architecture source page for the paper; resolution needs its
#: frontmatter to carry these code_id, publisher and revision values.
SOURCE_CITATION = Citation(
    code_id="chakrabarti-2001-empirical-roll-damping-ships-barges",
    publisher="Elsevier Science Ltd",
    revision="2001",
    section="Ocean Engineering 28 (2001) 915-932",
    wiki_path=(
        "wikis/naval-architecture/wiki/sources/"
        "chakrabarti-2001-empirical-roll-damping-ships-barges.md"
    ),
    note="Equations restated after Ikeda, Himeno and Tanaka (1978); see module docstring",
    source_sibling="generic",
)


_ITTC_BARGE_EDDY = Citation(
    code_id="ittc-2024-roll-damping",
    publisher="ITTC",
    revision="2024",
    section="7.5-02-07-04.5 rev. 02, eq. 46, p. 22 (sharp-cornered barge eddy making)",
    wiki_path="wikis/naval-architecture/wiki/sources/ittc-2024-roll-damping.md",
    source_sibling="generic",
)


class RollDampingComponentError(ValueError):
    """An input outside the range the empirical formulas accept."""


class OutsideEmpiricalDomainError(RollDampingComponentError):
    """Valid inputs for which a fitted formula gives a finite, non-positive
    dissipation coefficient. ``quantity`` names it and ``value`` holds it."""

    def __init__(self, message: str, quantity: str = "", value: float = math.nan):
        super().__init__(message)
        self.quantity = quantity
        self.value = value


# --- validation helpers -------------------------------------------------------


def _positive(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value <= 0.0:
        raise RollDampingComponentError(
            f"{name} must be finite and positive, got {value!r}"
        )
    return float(value)


def _non_negative(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value < 0.0:
        raise RollDampingComponentError(
            f"{name} must be finite and non-negative, got {value!r}"
        )
    return float(value)


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise RollDampingComponentError(f"{name} must be finite, got {value!r}")
    return float(value)


def _area_coefficient(sigma: float) -> float:
    if (
        isinstance(sigma, bool)
        or not isinstance(sigma, (int, float))
        or not math.isfinite(sigma)
        or not 0.0 < sigma <= 1.0
    ):
        raise RollDampingComponentError(
            f"section area coefficient must lie in (0, 1], got {sigma!r}"
        )
    return float(sigma)


def _fraction(name: str, value: float) -> float:
    """A hull form coefficient: finite, positive and not above one."""
    value = _positive(name, value)
    if value > 1.0:
        raise RollDampingComponentError(f"{name} must not exceed 1, got {value!r}")
    return value


def _amplitude(value: float, *, positive: bool = False) -> float:
    value = (
        _positive("amplitude", value) if positive else _non_negative("amplitude", value)
    )
    if value >= MAX_AMPLITUDE:
        raise RollDampingComponentError(
            f"roll amplitude {value!r} rad is at or above {MAX_AMPLITUDE!r} rad (45 deg); "
            "no formula here has a basis there"
        )
    return value


def _section_radius(radius: float, beam: float, draft: float) -> float:
    """An explicit bilge radius: non-negative and within min(d, B/2) (eqs. 29, 59)."""
    radius = _non_negative("bilge_radius", radius)
    limit = min(draft, beam / 2.0)
    if radius > limit * (1.0 + 1e-12):
        raise RollDampingComponentError(
            f"bilge radius {radius!r} exceeds the section limit min(d, B/2) = {limit!r}"
        )
    return radius


def _dissipative(name: str, value: float) -> float:
    if not math.isfinite(value):
        raise RollDampingComponentError(
            f"{name} evaluates to {value!r}; a numerical failure, not a domain result"
        )
    if value <= 0.0:
        raise OutsideEmpiricalDomainError(
            f"{name} evaluates to {value!r}; the inputs are outside the empirical "
            "domain of the formula (a dissipation coefficient must be positive)",
            quantity=name,
            value=value,
        )
    return value


def _og_ratio(og: float, draft: float) -> float:
    ratio = _finite("og", og) / draft
    if ratio >= 1.0:
        raise RollDampingComponentError(
            f"the roll axis must lie above the keel (og/draft < 1), got {ratio!r}"
        )
    return ratio


# --- eq. (4): equivalent linearisation ---------------------------------------


def equivalent_linear_damping(
    b1: float, b2: float, b3: float, omega: float, amplitude: float
) -> float:
    """Equivalent linear coefficient of ``B1 v + B2 |v| v + B3 v**3``.

    Chakrabarti (2001), eq. 4, p. 918. With ``b3=0`` the linear plus quadratic
    result is ``B1 + (8 / (3 pi)) B2 omega amplitude``.

    Equal energy dissipated per cycle of harmonic roll of ``amplitude`` (rad)
    at ``omega`` (rad/s). Journee and Massie (2001) eq. 6.36 is the same rule.
    """
    _finite("b1", b1)
    _finite("b2", b2)
    _finite("b3", b3)
    omega = _positive("omega", omega)
    amplitude = _amplitude(amplitude)
    velocity = omega * amplitude
    return b1 + 8.0 / (3.0 * math.pi) * b2 * velocity + 0.75 * b3 * velocity**2


# --- section 3.1: skin friction -----------------------------------------------


def ship_wetted_area(
    length: float, draft: float, beam: float, block_coefficient: float
) -> float:
    """Approximate wetted area of a ship hull, ``L (1.7 D + C_B B)`` (eq. 9, p. 919)."""
    return _positive("length", length) * (
        1.7 * _positive("draft", draft)
        + _fraction("block_coefficient", block_coefficient) * _positive("beam", beam)
    )


def friction_radius(
    block_coefficient: float, wetted_area: float, length: float, og: float
) -> float:
    """Effective radius of the wetted surface from the roll axis (eq. 8, p. 919).

    ``r_f = ((0.887 + 0.145 C_B) S / L - 2 OG) / pi``. The regression is for
    ship forms; ITTC 7.5-02-07-04.5 (2024) eq. 39.1 writes the same expression
    with ``S / L`` expanded as eq. 9.
    """
    cb = _fraction("block_coefficient", block_coefficient)
    s_per_l = _positive("wetted_area", wetted_area) / _positive("length", length)
    radius = ((0.887 + 0.145 * cb) * s_per_l - 2.0 * _finite("og", og)) / math.pi
    if radius <= 0.0:
        raise RollDampingComponentError(
            f"friction radius is not positive ({radius!r}); og is too large for the hull"
        )
    return radius


def friction_damping_laminar(
    rho: float,
    nu: float,
    wetted_area: float,
    radius: float,
    amplitude: float,
    omega: float,
) -> float:
    """Kato laminar friction at rest (Chakrabarti 2001, eqs. 6–7, p. 919).

    ``C_f = 1.328 (3.22 r**2 R0**2 omega / (2 pi nu)) ** -0.5``, the form also
    given by ITTC 7.5-02-07-04.5 with the roll period ``T = 2 pi / omega``.
    """
    rho = _positive("rho", rho)
    nu = _positive("nu", nu)
    area = _positive("wetted_area", wetted_area)
    radius = _positive("radius", radius)
    amplitude = _amplitude(amplitude, positive=True)
    omega = _positive("omega", omega)
    cf = (
        1.328 * (3.22 * radius**2 * amplitude**2 * omega / (2.0 * math.pi * nu)) ** -0.5
    )
    return 4.0 / (3.0 * math.pi) * rho * area * radius**3 * amplitude * omega * cf


def friction_damping_turbulent(
    rho: float,
    nu: float,
    wetted_area: float,
    radius: float,
    amplitude: float,
    omega: float,
) -> float:
    """Kato friction with turbulent correction (Chakrabarti 2001, eq. 10, p. 920).

    ``0.787 rho S r**2 sqrt(omega nu) (1 + 0.00814 (r**2 R0**2 omega / nu)**0.386)``.
    The leading term equals :func:`friction_damping_laminar`.
    """
    rho = _positive("rho", rho)
    nu = _positive("nu", nu)
    area = _positive("wetted_area", wetted_area)
    radius = _positive("radius", radius)
    amplitude = _amplitude(amplitude)
    omega = _positive("omega", omega)
    reynolds = radius**2 * amplitude**2 * omega / nu
    return (
        0.787
        * rho
        * area
        * radius**2
        * math.sqrt(omega * nu)
        * (1.0 + 0.00814 * reynolds**0.386)
    )


def friction_forward_speed_factor(speed: float, omega: float, length: float) -> float:
    """Schmitke's speed factor ``1 + 4.1 U / (omega L)`` on friction (eq. 12, p. 920)."""
    speed = _non_negative("speed", speed)
    return 1.0 + 4.1 * speed / (_positive("omega", omega) * _positive("length", length))


# --- section 3.2: eddy making -------------------------------------------------


def lewis_coefficients(
    half_beam_draft_ratio: float, sigma: float
) -> tuple[float, float]:
    """Lewis-form mapping coefficients ``(a1, a3)`` of a section.

    The paper's nomenclature calls ``a1, a2, a3`` "extinction coefficients"
    (p. 923); in Ikeda's method and in ITTC 7.5-02-07-04.5 they are the
    Lewis-form parameters of the section, computed here from the half
    beam-draught ratio ``H0 = B / 2d`` and the area coefficient ``sigma``.

    Raises when no Lewis form has that ``H0`` and ``sigma``.
    """
    h0 = _positive("half_beam_draft_ratio", half_beam_draft_ratio)
    sigma = _area_coefficient(sigma)
    ratio = (h0 - 1.0) / (h0 + 1.0)
    c1 = 3.0 + 4.0 * sigma / math.pi + (1.0 - 4.0 * sigma / math.pi) * ratio**2
    discriminant = 9.0 - 2.0 * c1
    if discriminant < 0.0:
        raise RollDampingComponentError(
            f"no Lewis form has H0={h0!r} and sigma={sigma!r} (discriminant {discriminant!r})"
        )
    a3 = (-c1 + 3.0 + math.sqrt(discriminant)) / c1
    a1 = (1.0 + a3) * ratio
    if 1.0 + a1 + a3 <= 0.0 or 1.0 - a1 + a3 <= 0.0:
        raise RollDampingComponentError(
            f"Lewis mapping degenerate for H0={h0!r}, sigma={sigma!r}"
        )
    # The map z = M (zeta + a1/zeta + a3/zeta**3) gives a non-intersecting
    # contour only if dz/dzeta has no zero outside the unit circle, i.e. both
    # roots t = zeta**2 of t**2 - a1 t - 3 a3 = 0 satisfy |t| <= 1.
    root = complex(a1**2 + 12.0 * a3) ** 0.5
    if max(abs((a1 + root) / 2.0), abs((a1 - root) / 2.0)) > 1.0 + 1e-12:
        raise RollDampingComponentError(
            f"the Lewis form for H0={h0!r}, sigma={sigma!r} intersects itself"
        )
    return a1, a3


def bilge_radius_from_area_coefficient(
    beam: float, draft: float, sigma: float
) -> float:
    """Bilge radius of a wall-sided, flat-bottomed section (eqs. 29 and 59, pp. 923, 927).

    ``R = 2 d sqrt(H0 (sigma - 1) / (pi - 4))`` is the radius whose two
    quarter-circle bilges remove the area ``(1 - sigma) B d``. It is capped at
    the draught when ``H0 >= 1`` and at the half beam when ``H0 < 1``.
    """
    beam = _positive("beam", beam)
    draft = _positive("draft", draft)
    sigma = _area_coefficient(sigma)
    h0 = beam / (2.0 * draft)
    radius = 2.0 * draft * math.sqrt(h0 * (sigma - 1.0) / (math.pi - 4.0))
    cap = draft if h0 >= 1.0 else beam / 2.0
    return min(radius, cap)


def _lewis_radius(a1: float, a3: float, scale: float, psi: float) -> float:
    return scale * math.sqrt(
        ((1.0 + a1) * math.sin(psi) - a3 * math.sin(3.0 * psi)) ** 2
        + ((1.0 - a1) * math.cos(psi) + a3 * math.cos(3.0 * psi)) ** 2
    )


def eddy_pressure_ratio(
    beam: float,
    draft: float,
    sigma: float,
    og: float,
    bilge_radius: Optional[float] = None,
    variant: EddyVariant = "chakrabarti2001",
) -> float:
    """Sectional eddy coefficient ``C_R`` of eq. 25, with ``C_p`` (eqs. 19-34, pp. 922-923).

    ``C_R = C_p (r_max/d)**2 {(1 - f1 R/d)(1 - k OG/d - f1 R/d) + f2 (H0 - f1 R/d)**2}``

    ``variant`` selects the printed forms that differ:

    * ``"chakrabarti2001"`` (default): ``k = 1``; the paper's eq. 25 with the
      whole-bracket reading of ITTC 7.5-02-07-04.5 (2011 and 2024).
    * ``"ittc2024"``: ``k = 3/2``, as printed in ITTC 7.5-02-07-04.5 rev. 02
      (2024), citing Katayama et al. (2022).
    * ``"ittc2011"``: second factor ``(1 - OG/d)`` without ``f1 R/d``, as
      printed in the 2011 revision; ``"ittc2021"`` is the same bracket, as
      printed in the 2021 revision (eq. 43).
    * ``"as_printed"``: Chakrabarti eq. 25 bracketed as typeset, with
      ``(r_max/d)**2`` on the first product only and ``C_p`` (eq. 18) on the
      whole. It is kept to show that the print does not reproduce the paper's
      own Fig. 5; it is not a method.

    ``gamma`` follows the paper's eq. 20; see the module docstring for the
    ITTC print. A result at or below zero raises
    :class:`RollDampingComponentError` (outside the empirical domain).

    The paper prints the third term of ``A1`` and ``B1`` (eqs. 22-23) with a
    minus sign and ``a2`` for ``a3`` in ``B1``; the signs and indices here are
    those of ITTC 7.5-02-07-04.5. ``psi`` is chosen as the larger of
    ``r_max(0)`` and ``r_max(psi2)`` as in ITTC; the paper gives only
    ``psi2``.
    """
    beam = _positive("beam", beam)
    draft = _positive("draft", draft)
    sigma = _area_coefficient(sigma)
    og_d = _og_ratio(og, draft)
    if bilge_radius is None:
        bilge_radius = bilge_radius_from_area_coefficient(beam, draft, sigma)
    radius_d = _section_radius(bilge_radius, beam, draft) / draft
    h0 = beam / (2.0 * draft)

    a1, a3 = lewis_coefficients(h0, sigma)
    scale = beam / (2.0 * (1.0 + a1 + a3))
    psi1 = 0.0
    if a3 != 0.0 and abs(a1 * (1.0 + a3) / (4.0 * a3)) <= 1.0:
        psi2 = 0.5 * math.acos(a1 * (1.0 + a3) / (4.0 * a3))
    else:
        psi2 = math.atan(h0)
    r1 = _lewis_radius(a1, a3, scale, psi1)
    r2 = _lewis_radius(a1, a3, scale, psi2)
    psi, r_max = (psi1, r1) if r1 >= r2 else (psi2, r2)

    h = (
        1.0
        + a1**2
        + 9.0 * a3**2
        + 2.0 * a1 * (1.0 - 3.0 * a3) * math.cos(2.0 * psi)
        - 6.0 * a3 * math.cos(4.0 * psi)
    )
    a_term = (
        -2.0 * a3 * math.cos(5.0 * psi)
        + a1 * (1.0 - a3) * math.cos(3.0 * psi)
        + ((6.0 - 3.0 * a1) * a3**2 + (a1**2 - 3.0 * a1) * a3 + a1**2) * math.cos(psi)
    )
    b_term = (
        -2.0 * a3 * math.sin(5.0 * psi)
        + a1 * (1.0 - a3) * math.sin(3.0 * psi)
        + ((6.0 + 3.0 * a1) * a3**2 + (3.0 * a1 + a1**2) * a3 + a1**2) * math.sin(psi)
    )

    h0_prime = h0 / (1.0 - og_d)
    sigma_prime = (sigma - og_d) / (1.0 - og_d)
    if sigma_prime <= 0.0:
        raise RollDampingComponentError(
            f"sigma' = (sigma - OG/d)/(1 - OG/d) must be positive, got {sigma_prime!r}"
        )
    f1 = 0.5 * (1.0 + math.tanh(20.0 * (sigma - 0.7)))
    f2 = (
        0.5 * (1.0 - math.cos(math.pi * sigma))
        - 1.5 * (1.0 - math.exp(-5.0 * (1.0 - sigma))) * math.sin(math.pi * sigma) ** 2
    )
    f3 = 1.0 + 4.0 * math.exp(-1.65e5 * (1.0 - sigma) ** 2)
    gamma = (
        math.sqrt(math.pi)
        * f3
        * (r_max + 2.0 * scale / h * math.sqrt(a_term**2 + b_term**2))
        / (2.0 * draft * (1.0 - og_d) * math.sqrt(h0_prime * sigma_prime))
    )
    cp = 0.5 * (0.87 * math.exp(-gamma) - 4.0 * math.exp(-0.187 * gamma) + 3.0)

    rmax_d2 = (r_max / draft) ** 2
    bilge = f1 * radius_d
    second = f2 * (h0 - bilge) ** 2
    if variant == "chakrabarti2001":
        first = (1.0 - bilge) * (1.0 - og_d - bilge)
    elif variant == "ittc2024":
        first = (1.0 - bilge) * (1.0 - 1.5 * og_d - bilge)
    elif variant in ("ittc2011", "ittc2021"):
        first = (1.0 - bilge) * (1.0 - og_d)
    elif variant == "as_printed":
        printed = cp * (rmax_d2 * (1.0 - bilge) * (1.0 - og_d - bilge) + second)
        return _dissipative("C_R (as printed)", printed)
    else:
        raise RollDampingComponentError(f"unknown eddy variant {variant!r}")
    return _dissipative("C_R", cp * rmax_d2 * (first + second))


def eddy_damping_section(
    rho: float,
    beam: float,
    draft: float,
    sigma: float,
    og: float,
    bilge_radius: Optional[float],
    amplitude: float,
    omega: float,
    variant: EddyVariant = "chakrabarti2001",
) -> float:
    """Ikeda sectional eddy damping at rest (Chakrabarti 2001, eq. 18, p. 922).

    ``B'_E0 = (4 / 3 pi) rho d**4 R0 omega C_R``; see :func:`eddy_pressure_ratio`.
    """
    rho = _positive("rho", rho)
    draft = _positive("draft", draft)
    amplitude = _amplitude(amplitude)
    omega = _positive("omega", omega)
    cr = eddy_pressure_ratio(beam, draft, sigma, og, bilge_radius, variant)
    return 4.0 / (3.0 * math.pi) * rho * draft**4 * amplitude * omega * cr


@dataclass(frozen=True)
class HullSection:
    """One station of a hull for strip integration.

    ``x`` is the longitudinal position; ``bilge_radius`` of ``None`` is
    estimated from ``sigma`` with :func:`bilge_radius_from_area_coefficient`.
    """

    x: float
    beam: float
    draft: float
    sigma: float
    bilge_radius: Optional[float] = None


@dataclass(frozen=True)
class ExcludedStation:
    """A strip station left out of the eddy integral (its C_R was not positive).

    ``integration_weight`` is the station's trapezoidal weight (half the sum of
    the adjacent intervals) and ``length_share`` that weight over the strip
    length. Setting the ordinate to zero affects both adjacent trapezoids.
    """

    index: int
    x: float
    c_r: float
    integration_weight: float
    length_share: float


@dataclass(frozen=True)
class StripEddyDamping:
    """Eddy damping from strip integration, with any excluded stations.

    ``flags`` holds ``FLAG_STRIP_STATIONS_EXCLUDED`` whenever ``excluded`` is
    not empty; the damping is then incomplete and must be reported with them.
    """

    damping: float
    excluded: tuple[ExcludedStation, ...] = ()
    flags: tuple[str, ...] = ()

    @property
    def excluded_length_share(self) -> float:
        return sum(station.length_share for station in self.excluded)


def eddy_damping_strip(
    sections: Sequence[HullSection],
    rho: float,
    og: float,
    amplitude: float,
    omega: float,
    end_station_factor: float = 1.0,
    h0_cap: Optional[float] = None,
    variant: EddyVariant = "chakrabarti2001",
    exclude_non_positive: bool = False,
) -> StripEddyDamping:
    """Integrate sectional eddy damping (Chakrabarti 2001, eq. 18, p. 922).

    ``og`` is measured from the waterline and applies to every station.
    ``end_station_factor`` multiplies the first and last stations; Chakrabarti
    (2001, p. 930) used 0.7 to suppress the blow-up at raked barge ends and
    calls the factor strictly empirical. ``h0_cap`` limits ``B / 2d`` at each
    station by reducing the beam used there (the paper's optional ULHO, 4 or
    5); how the paper applies the cap is not printed, so this reading is an
    assumption.

    A station whose C_R is zero or negative raises
    :class:`OutsideEmpiricalDomainError` by default. The C_R fit passes through
    zero for some full, rounded sections (H0 near 1, sigma near 0.76). With
    ``exclude_non_positive=True`` such a station's ordinate is set to zero, and
    the result lists it (index, x, fitted C_R, integration weight and share of
    length) and carries ``FLAG_STRIP_STATIONS_EXCLUDED``. This is the caller's
    choice, not a method from the paper; it neither estimates the true damping
    nor bounds it. Non-finite values always raise, and a strip in which every
    station is excluded raises.
    """
    if not isinstance(exclude_non_positive, bool):
        raise RollDampingComponentError("exclude_non_positive must be a boolean")
    if len(sections) < 2:
        raise RollDampingComponentError("at least two stations are needed to integrate")
    end_station_factor = _non_negative("end_station_factor", end_station_factor)
    xs = [_finite("x", s.x) for s in sections]
    if any(b <= a for a, b in zip(xs, xs[1:])):
        raise RollDampingComponentError(
            "stations must be sorted by strictly increasing x"
        )
    span = xs[-1] - xs[0]
    last = len(sections) - 1
    values = []
    excluded = []
    for i, s in enumerate(sections):
        beam = _positive("beam", s.beam)
        draft = _positive("draft", s.draft)
        if h0_cap is not None:
            beam = min(beam, 2.0 * _positive("h0_cap", h0_cap) * draft)
        try:
            value = eddy_damping_section(
                rho,
                beam,
                draft,
                s.sigma,
                og,
                s.bilge_radius,
                amplitude,
                omega,
                variant,
            )
        except OutsideEmpiricalDomainError as exc:
            if not exclude_non_positive:
                raise
            left = xs[i] - xs[i - 1] if i > 0 else 0.0
            right = xs[i + 1] - xs[i] if i < last else 0.0
            weight = 0.5 * (left + right)
            excluded.append(ExcludedStation(i, xs[i], exc.value, weight, weight / span))
            value = 0.0
        if not math.isfinite(value):
            raise RollDampingComponentError(
                f"station {i} (x = {xs[i]!r}) gives a non-finite eddy damping {value!r}"
            )
        if i in (0, last):
            value *= end_station_factor
        values.append(value)
    if len(excluded) == len(sections):
        raise OutsideEmpiricalDomainError(
            "every station is outside the empirical domain of the C_R fit; "
            "the strip has no supported eddy damping",
            quantity="eddy damping (strip)",
            value=0.0,
        )
    damping = sum(
        0.5 * (values[i] + values[i + 1]) * (xs[i + 1] - xs[i]) for i in range(last)
    )
    flags = (FLAG_STRIP_STATIONS_EXCLUDED,) if excluded else ()
    return StripEddyDamping(damping, tuple(excluded), flags)


def eddy_damping_sections(
    sections: Sequence[HullSection],
    rho: float,
    og: float,
    amplitude: float,
    omega: float,
    end_station_factor: float = 1.0,
    h0_cap: Optional[float] = None,
    variant: EddyVariant = "chakrabarti2001",
) -> float:
    """Integrate eq. 18, p. 922 of Chakrabarti (2001) with all stations in domain.

    See :func:`eddy_damping_strip` for explicit station exclusions.
    """
    return eddy_damping_strip(
        sections, rho, og, amplitude, omega, end_station_factor, h0_cap, variant
    ).damping


def barge_eddy_damping(
    rho: float,
    length: float,
    beam: float,
    draft: float,
    og: float,
    amplitude: float,
    omega: float,
    og_factor: float = 1.0,
) -> float:
    """Sharp-bilge barge eddy damping at rest (Chakrabarti 2001, eq. 35, p. 924).

    ``B_E0 = (2/pi) rho L d**4 (H0**2 + 1 - k OG/d)(H0**2 + (1 - OG/d)**2) R0 omega``

    attributed by the paper (p. 923) to Ikeda (1984) and by ITTC 7.5-02-07-04.5
    to Ikeda, Fujiwara and Katayama (1993), recommended by the paper for a
    rectangular barge (p. 931). ``k = og_factor`` is 1 in the paper and in ITTC
    7.5-02-07-04.5 (2011); the 2024 revision prints 3/2. The two agree for a
    roll axis at the waterline. The formula has no bilge-radius term: the
    corner is taken as sharp. Inputs that make the first bracket zero or
    negative (small B/T with a deep roll axis and the 3/2 factor) raise.
    """
    rho = _positive("rho", rho)
    length = _positive("length", length)
    beam = _positive("beam", beam)
    draft = _positive("draft", draft)
    og_d = _og_ratio(og, draft)
    amplitude = _amplitude(amplitude)
    omega = _positive("omega", omega)
    og_factor = _positive("og_factor", og_factor)
    h0 = beam / (2.0 * draft)
    first = _dissipative("eq. 35 first bracket", h0**2 + 1.0 - og_factor * og_d)
    return (
        2.0
        / math.pi
        * rho
        * length
        * draft**4
        * first
        * (h0**2 + (1.0 - og_d) ** 2)
        * amplitude
        * omega
    )


def eddy_forward_speed_factor(omega: float, length: float, speed: float) -> float:
    """Reduction of eddy damping with forward speed or current (eq. 36, p. 924).

    ``K**2 / (1 + K**2)`` with ``K = 0.04 omega L / U``; 1 at zero speed.
    """
    omega = _positive("omega", omega)
    length = _positive("length", length)
    speed = _non_negative("speed", speed)
    if speed == 0.0:
        return 1.0
    k = 0.04 * omega * length / speed
    return k**2 / (1.0 + k**2)


def triangular_section_drag_coefficient(beam_over_kg: float) -> float:
    """Drag coefficient of a triangular section, Tanaka route (eq. 17)."""
    x = _positive("beam_over_kg", beam_over_kg)
    return 0.438 - 0.449 * x + 0.236 * x**2


def drag_route_eddy_damping(
    drag_coefficient: float,
    rho: float,
    area: float,
    radius: float,
    amplitude: float,
    omega: float,
) -> float:
    """Equivalent linear damping from the drag-coefficient route (eq. 13).

    The paper gives the force ``F = 1/2 C_e rho S (r omega R0)**2`` but not
    its conversion to a damping coefficient. Taken here as the moment
    ``F r`` of a quadratic damper, linearised by eq. 4:
    ``B = (8 / 3 pi) (1/2 C_e rho S r**3) omega R0``. The drag coefficient
    ``C_e`` (eq. 14) needs the C1 and C2 tables of the paper and is an input.
    """
    cd = _non_negative("drag_coefficient", drag_coefficient)
    rho = _positive("rho", rho)
    area = _positive("area", area)
    radius = _positive("radius", radius)
    amplitude = _amplitude(amplitude)
    quadratic = 0.5 * cd * rho * area * radius**3
    return equivalent_linear_damping(0.0, quadratic, 0.0, omega, amplitude)


# --- section 4: lift ----------------------------------------------------------


def lift_damping(
    rho: float,
    speed: float,
    length: float,
    draft: float,
    beam: float,
    og: float,
    midship_coefficient: float,
) -> float:
    """Hull lift at forward speed or in current (Chakrabarti 2001, eqs. 37–38, p. 924).

    ``B_L = (0.15/2) rho U L d**3 k_N (1 - 2.8 OG/d + 4.667 (OG/d)**2)``,
    ``k_N = 2 pi d / L + kappa (4.1 B / L - 0.045)``, ``kappa`` 0, 0.1 or 0.3
    for ``C_M <= 0.92``, ``<= 0.97`` and above. Identical to ITTC
    7.5-02-07-04.5 eq. 33 with ``l0 = 0.3 d`` and ``l_R = 0.5 d``.
    """
    rho = _positive("rho", rho)
    speed = _non_negative("speed", speed)
    length = _positive("length", length)
    draft = _positive("draft", draft)
    beam = _positive("beam", beam)
    og_d = _finite("og", og) / draft
    cm = _fraction("midship_coefficient", midship_coefficient)
    if cm <= 0.92:
        kappa = 0.0
    elif cm <= 0.97:
        kappa = 0.1
    else:
        kappa = 0.3
    k_n = 2.0 * math.pi * draft / length + kappa * (4.1 * beam / length - 0.045)
    return (
        0.15
        / 2.0
        * rho
        * speed
        * length
        * draft**3
        * k_n
        * (1.0 - 2.8 * og_d + 4.667 * og_d**2)
    )


# --- section 5: wave ----------------------------------------------------------


def wave_damping_forward_speed(
    zero_speed_damping: float,
    omega: float,
    draft: float,
    speed: float,
    gravity: float = STANDARD_GRAVITY,
) -> float:
    """Wave (radiation) roll damping corrected for speed (eqs. 39-43, p. 925).

    ``zero_speed_damping`` is the potential-flow roll damping from a
    diffraction solver at ``omega``. The correction is Ikeda's doublet model;
    ITTC 7.5-02-07-04.5 (2011 eq. 2.8, 2024 eq. 31) prints the tanh argument
    as ``20 Omega - 0.3``, which does not return the zero-speed value at
    ``U = 0``; the paper's ``20 (Omega - 0.3)`` does, and is used here.
    """
    b_w0 = _non_negative("zero_speed_damping", zero_speed_damping)
    omega = _positive("omega", omega)
    draft = _positive("draft", draft)
    speed = _non_negative("speed", speed)
    gravity = _positive("gravity", gravity)
    if speed == 0.0:
        # At zero speed the fitted factor evaluates to 1 + O(1e-4) rather than
        # exactly 1 (tanh(-6) and exp(-9.4) are not exact limits); the input
        # is by definition the zero-speed value, so it is returned unchanged.
        return b_w0
    xi = omega**2 * draft / gravity
    tau = speed * omega / gravity
    a1 = 1.0 + xi**-1.2 * math.exp(-2.0 * xi)
    a2 = 0.5 + xi**-1.0 * math.exp(-2.0 * xi)
    factor = 0.5 * (
        (a2 + 1.0)
        + (a2 - 1.0) * math.tanh(20.0 * (tau - 0.3))
        + (2.0 * a1 - a2 - 1.0) * math.exp(-150.0 * (tau - 0.25) ** 2)
    )
    return b_w0 * factor


# --- section 6: bilge keel ----------------------------------------------------


def bilge_keel_lever(
    beam: float, draft: float, og: float, bilge_radius: float
) -> float:
    """Distance from the roll axis to the bilge-circle midpoint (eq. 60, p. 927)."""
    beam = _positive("beam", beam)
    draft = _positive("draft", draft)
    og_d = _og_ratio(og, draft)
    r_d = _section_radius(bilge_radius, beam, draft) / draft
    h0 = beam / (2.0 * draft)
    return draft * math.sqrt((h0 - 0.293 * r_d) ** 2 + (1.0 - og_d - 0.293 * r_d) ** 2)


def _flow_factor(sigma: float) -> float:
    """Velocity increase at the bilge, ``1 + 0.3 exp(-160 (1 - sigma))`` (eq. 49, p. 926)."""
    return 1.0 + 0.3 * math.exp(-160.0 * (1.0 - sigma))


def bilge_keel_normal_section(
    rho: float,
    beam: float,
    draft: float,
    sigma: float,
    og: float,
    bilge_keel_breadth: float,
    amplitude: float,
    omega: float,
    bilge_radius: Optional[float] = None,
) -> float:
    """Normal-force damping per unit keel length (Chakrabarti 2001, eqs. 47–49, p. 926).

    Uses ``f**2`` as the paper and ITTC 2024 print; ITTC 2011 eq. 2.25 prints
    ``f``.
    """
    rho = _positive("rho", rho)
    sigma = _area_coefficient(sigma)
    b_bk = _positive("bilge_keel_breadth", bilge_keel_breadth)
    amplitude = _amplitude(amplitude, positive=True)
    omega = _positive("omega", omega)
    if bilge_radius is None:
        bilge_radius = bilge_radius_from_area_coefficient(beam, draft, sigma)
    lever = bilge_keel_lever(beam, draft, og, bilge_radius)
    f = _flow_factor(sigma)
    cd = 22.5 * b_bk / (math.pi * lever * amplitude * f) + 2.4
    return 8.0 / (3.0 * math.pi) * rho * lever**3 * b_bk * omega * amplitude * f**2 * cd


def bilge_keel_hull_pressure_section(
    rho: float,
    beam: float,
    draft: float,
    sigma: float,
    og: float,
    bilge_keel_breadth: float,
    amplitude: float,
    omega: float,
    bilge_radius: Optional[float] = None,
) -> float:
    """Bilge-keel hull pressure damping per unit length.

    Chakrabarti (2001), eqs. 50–58, pp. 926–927.

    Uses ``B0 = m4**3 / (3 (H0 - 0.215 m1)) + ...`` as printed in the paper and
    in ITTC 7.5-02-07-04.5 (2024); the 2011 revision prints ``m2**2`` for
    ``m4**3``. This part alone may be negative (the hull pressure can oppose
    the keel force); :func:`bilge_keel_damping_section` checks the sum.
    """
    rho = _positive("rho", rho)
    beam = _positive("beam", beam)
    draft = _positive("draft", draft)
    sigma = _area_coefficient(sigma)
    b_bk = _positive("bilge_keel_breadth", bilge_keel_breadth)
    amplitude = _amplitude(amplitude, positive=True)
    omega = _positive("omega", omega)
    if bilge_radius is None:
        bilge_radius = bilge_radius_from_area_coefficient(beam, draft, sigma)
    radius = _section_radius(bilge_radius, beam, draft)
    lever = bilge_keel_lever(beam, draft, og, radius)
    f = _flow_factor(sigma)
    h0 = beam / (2.0 * draft)

    m1 = radius / draft
    m2 = og / draft
    m3 = 1.0 - m1 - m2
    m4 = h0 - m1
    denominator = (h0 - 0.215 * m1) * (1.0 - 0.215 * m1)
    m5 = (0.414 * h0 + 0.0651 * m1**2 - (0.382 * h0 + 0.0106) * m1) / denominator
    m6 = (0.414 * h0 + 0.0651 * m1**2 - (0.382 + 0.0106 * h0) * m1) / denominator
    s0 = 0.3 * math.pi * f * lever * amplitude + 1.95 * b_bk
    quarter = 0.25 * math.pi * radius
    if s0 > quarter:
        m7 = s0 / draft - 0.25 * math.pi * m1
        m8 = m7 + 0.414 * m1
    else:
        m7 = 0.0
        m8 = m7 + math.sqrt(2.0) * (1.0 - math.cos(s0 / radius)) * m1
    a2 = (m3 + m4) * m8 - m7**2
    b2 = (
        m4**3 / (3.0 * (h0 - 0.215 * m1))
        + (1.0 - m1) ** 2 * (2.0 * m3 - m2) / (6.0 * (1.0 - 0.215 * m1))
        + m1 * (m3 * m5 + m4 * m6)
    )
    cp_minus = -22.5 * b_bk / (math.pi * lever * f * amplitude) - 1.2
    cp_plus = 1.2
    return (
        4.0
        / (3.0 * math.pi)
        * rho
        * lever**2
        * draft**2
        * omega
        * amplitude
        * f**2
        * (-cp_minus * a2 + cp_plus * b2)
    )


def bilge_keel_damping_section(
    rho: float,
    beam: float,
    draft: float,
    sigma: float,
    og: float,
    bilge_keel_breadth: float,
    amplitude: float,
    omega: float,
    bilge_radius: Optional[float] = None,
) -> float:
    """Bilge-keel damping per unit length (Chakrabarti 2001, eq. 46, p. 926).

    Normal-force plus hull-pressure parts; the keel's own wave making and the
    speed effect are neglected, as in the paper. A sum at or below zero raises
    (outside the empirical domain, for example at very large amplitude).
    """
    args = (
        rho,
        beam,
        draft,
        sigma,
        og,
        bilge_keel_breadth,
        amplitude,
        omega,
        bilge_radius,
    )
    return _dissipative(
        "bilge-keel damping",
        bilge_keel_normal_section(*args) + bilge_keel_hull_pressure_section(*args),
    )


# --- totals -------------------------------------------------------------------


@dataclass(frozen=True)
class RollDampingComponents:
    """Equivalent linear roll damping by component, in consistent units.

    ``flags`` lists domain conditions that the caller must see (``FLAG_*``
    constants); an empty tuple means none was raised. ``citations`` is the
    structured provenance of the components, one :class:`Citation` per
    equation group; :func:`validate_citations` resolves it.
    """

    friction: float
    eddy: float
    lift: float
    wave: float
    bilge_keel: float
    flags: tuple[str, ...] = ()
    citations: tuple[Citation, ...] = field(default=(), repr=False)
    # Older callers can supply just the combined keel damping.
    bilge_keel_normal: float | None = None
    bilge_keel_hull_pressure: float | None = None
    eddy_strip_zero_speed: StripEddyDamping | None = None

    def __post_init__(self) -> None:
        for name in ("friction", "eddy", "lift", "wave", "bilge_keel"):
            _non_negative(name, getattr(self, name))
        normal, pressure = self.bilge_keel_normal, self.bilge_keel_hull_pressure
        if normal is not None or pressure is not None:
            if normal is None or pressure is None:
                raise RollDampingComponentError("both bilge keel terms are required")
            _non_negative("bilge_keel_normal", normal)
            _finite("bilge_keel_hull_pressure", pressure)
            if not math.isclose(normal + pressure, self.bilge_keel):
                raise RollDampingComponentError(
                    "bilge keel terms must sum to bilge_keel"
                )

    @property
    def total(self) -> float:
        """``B_eq`` of eq. 5, p. 918."""
        return self.friction + self.eddy + self.lift + self.wave + self.bilge_keel

    def percent_critical(
        self, stiffness: float, inertia: float, added_inertia: float
    ) -> float:
        """Total as a percentage of ``2 sqrt(C (I + A))`` (Kim et al. 2015, eq. 9, p. 462)."""
        return damping_to_percent_critical(
            self.total, stiffness, inertia, added_inertia
        )

    def as_dict(self, *, split_bilge_keel: bool = False) -> dict[str, float]:
        """Report eq. 5 (p. 918), optionally expanding the keel by eq. 46 (p. 926)."""
        parts = dict(
            friction=self.friction, eddy=self.eddy, lift=self.lift, wave=self.wave
        )
        if split_bilge_keel:
            if self.bilge_keel_normal is None or self.bilge_keel_hull_pressure is None:
                raise RollDampingComponentError("bilge keel breakdown unavailable")
            parts["bilge_keel_normal"] = self.bilge_keel_normal
            parts["bilge_keel_hull_pressure"] = self.bilge_keel_hull_pressure
        else:
            parts["bilge_keel"] = self.bilge_keel
        parts["total"] = self.total
        return parts


def _cite(*sections: str) -> tuple[Citation, ...]:
    return tuple(replace(SOURCE_CITATION, section=s) for s in sections)


def validate_citations(
    result: RollDampingComponents, wiki_root: Optional[Path] = None
) -> None:
    """Resolve every citation of ``result`` fail-closed against the wiki.

    Raises :class:`digitalmodel.citations.schema.CitationResolutionError` when
    the page is missing or its code_id, publisher or revision differ. With
    ``wiki_root`` of ``None`` the citation resolver's search order is used.
    """
    if not result.citations:
        raise RollDampingComponentError("the result carries no citations to resolve")
    for citation in result.citations:
        validate_citation(citation, repo_root=wiki_root)


def barge_roll_damping(
    rho: float,
    nu: float,
    length: float,
    beam: float,
    draft: float,
    kg: float,
    amplitude: float,
    omega: float,
    wave_damping_zero_speed: float = 0.0,
    speed: float = 0.0,
    block_coefficient: float = 1.0,
    midship_coefficient: float = 0.999,
    bilge_keel_breadth: float = 0.0,
    bilge_keel_length: float = 0.0,
    bilge_radius: float = 0.0,
    og_factor: float = 1.0,
    gravity: float = STANDARD_GRAVITY,
    *,
    citation_root: Optional[Path] = None,
) -> RollDampingComponents:
    """Component roll damping of a rectangular barge (Chakrabarti 2001, eq. 5, p. 918).

    This interface accepts zero-speed radiation. For solver radiation at
    the operating speed use :func:`hull_roll_damping` directly.

    * friction: eqs. 8-10 with the ship wetted-area regression, times eq. 12;
    * eddy: the sharp-cornered barge formula, eq. 35, times eq. 36;
    * lift: eqs. 37-38 (zero at zero speed);
    * wave: ``wave_damping_zero_speed`` from a diffraction solver at
      ``omega``, corrected by eq. 39;
    * bilge keel: eqs. 46-60 per unit length times ``bilge_keel_length``,
      evaluated with ``bilge_radius`` (a sharp corner when zero) and the
      section area coefficient implied by that radius.

    ``omega`` should be the roll natural frequency when the result is turned
    into a percentage of critical.

    The keel inputs are validated whether or not a keel is fitted; a keel needs
    both a breadth and a length. The result is flagged
    ``FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES`` above 10 deg and
    ``FLAG_EQ35_WITH_ROUNDED_BILGE`` when a non-zero bilge radius is given,
    because eq. 35 assumes a sharp corner.

    Citations are resolved before the result is returned (fail-closed, per
    the calculation-output citation contract): a missing source page, or a
    code_id, publisher or revision that differs from the page frontmatter,
    raises :class:`digitalmodel.citations.schema.CitationResolutionError` and
    no result is returned. ``citation_root`` is a wiki clone root (or a local
    fixture); ``None`` uses the citation resolver's search order
    (``LLM_WIKI_PATH`` first).
    """
    wave = wave_damping_forward_speed(
        wave_damping_zero_speed, omega, draft, speed, gravity
    )
    result = hull_roll_damping(
        rho=rho,
        nu=nu,
        length=length,
        beam=beam,
        draft=draft,
        kg=kg,
        amplitude=amplitude,
        omega=omega,
        wave_damping=wave,
        speed=speed,
        block_coefficient=block_coefficient,
        midship_coefficient=midship_coefficient,
        bilge_keel_breadth=bilge_keel_breadth,
        bilge_keel_length=bilge_keel_length,
        bilge_radius=bilge_radius,
        og_factor=og_factor,
        citation_root=citation_root,
    )
    if speed and wave_damping_zero_speed:
        (correction,) = _cite("eqs. 39-43, p. 925 (wave damping at speed)")
        validate_citation(correction, repo_root=citation_root)
        return replace(result, citations=(*result.citations, correction))
    return result


def hull_roll_damping(
    *,
    rho: float,
    nu: float,
    length: float,
    beam: float,
    draft: float,
    kg: float,
    block_coefficient: float,
    midship_coefficient: float,
    amplitude: float,
    omega: float,
    wave_damping: float,
    speed: float = 0.0,
    sections: Sequence[HullSection] | None = None,
    bilge_keel_breadth: float = 0.0,
    bilge_keel_length: float = 0.0,
    bilge_radius: float | None = None,
    og_factor: float = 1.0,
    exclude_non_positive: bool = False,
    citation_root: Path | None = BASIS_ROOT,
) -> RollDampingComponents:
    """Ikeda/Himeno components at the specified amplitude (rad) and omega (rad/s).

    Chakrabarti (2001), eq. 5, p. 918 and §5, p. 925. Supply solver radiation
    B44 at this frequency and speed. It enters the sum unchanged. Friction
    uses Kato with turbulent and speed corrections (eqs. 6–12, pp. 919–920).
    Lift uses eqs. 37–38, p. 924.

    Omit sections for a sharp barge (eq. 35, p. 924). For a ship supply
    stations spanning the hull for strip integration (eqs. 18–34, pp. 922–923).
    Flag trapezoidal station volume differing from C_B L B d by more than
    10% of C_B L B d; this input-consistency tolerance allows coarse strips.
    Both routes apply eq. 36, p. 924. See eddy_damping_strip for exclusions.
    The keel pair uses one representative midship section over the stated
    length per side (eqs. 46–60, pp. 926–927). The default keel root radius
    is zero for barges and estimated from C_M for ships. Section radii
    affect only the eddy integral.

    The public bibliography ships with the package. Pass a citation root
    to check a different source record, or None to use the wiki resolver.
    """
    draft = _positive("draft", draft)
    beam = _positive("beam", beam)
    length = _positive("length", length)
    og = draft - _positive("kg", kg)
    amplitude = _amplitude(amplitude, positive=True)
    wave = _non_negative("wave_damping", wave_damping)
    cm = _fraction("midship_coefficient", midship_coefficient)
    b_bk = _non_negative("bilge_keel_breadth", bilge_keel_breadth)
    l_bk = _non_negative("bilge_keel_length", bilge_keel_length)
    if (b_bk > 0.0) != (l_bk > 0.0):
        raise RollDampingComponentError(
            "a bilge keel needs both a breadth and a length"
        )
    if l_bk > length:
        raise RollDampingComponentError("bilge_keel_length exceeds hull length")
    if bilge_radius is None:
        bilge_radius = (
            0.0
            if sections is None
            else bilge_radius_from_area_coefficient(beam, draft, cm)
        )
    radius = _section_radius(bilge_radius, beam, draft)
    area = ship_wetted_area(length, draft, beam, block_coefficient)
    radius_f = friction_radius(block_coefficient, area, length, og)
    friction = friction_damping_turbulent(rho, nu, area, radius_f, amplitude, omega)
    friction *= friction_forward_speed_factor(speed, omega, length)
    lift = lift_damping(rho, speed, length, draft, beam, og, cm)

    flags = []
    strip = None
    if sections is None:
        eddy = barge_eddy_damping(
            rho, length, beam, draft, og, amplitude, omega, og_factor
        )
        if og_factor == 1.5:
            eddy_citations = (_ITTC_BARGE_EDDY, *_cite("eq. 36, p. 924 (eddy speed factor)"))
        elif og_factor == 1.0:
            eddy_citations = _cite("eqs. 35-36, p. 924 (sharp-cornered barge eddy making)")
        else:
            eddy_citations = _cite(
                f"modified eq. 35 (assumed og_factor={og_factor}) and eq. 36, p. 924"
            )
        sigma = 1.0 - (4.0 - math.pi) * radius**2 / (2.0 * beam * draft)
        if radius > 0.0:
            flags.append(FLAG_EQ35_WITH_ROUNDED_BILGE)
    else:
        strip = eddy_damping_strip(
            sections,
            rho,
            og,
            amplitude,
            omega,
            exclude_non_positive=exclude_non_positive,
        )
        if not math.isclose(sections[-1].x - sections[0].x, length):
            raise RollDampingComponentError("ship stations must span the hull length")
        volume = sum(
            (a.beam * a.draft * a.sigma + b.beam * b.draft * b.sigma)
            * (b.x - a.x) / 2
            for a, b in zip(sections, sections[1:])
        )
        displacement_volume = block_coefficient * length * beam * draft
        if abs(volume / displacement_volume - 1) > 0.10:
            flags.append(FLAG_STATION_VOLUME_MISMATCH)
        eddy = strip.damping
        flags.extend(strip.flags)
        eddy_citations = _cite("eqs. 18-34, 36, pp. 922-924 (sectional eddy making)")
        sigma = cm
    eddy *= eddy_forward_speed_factor(omega, length, speed)

    normal = pressure = 0.0
    if b_bk > 0.0:
        args = (rho, beam, draft, sigma, og, b_bk, amplitude, omega, radius)
        normal = l_bk * bilge_keel_normal_section(*args)
        pressure = l_bk * bilge_keel_hull_pressure_section(*args)
        _dissipative("bilge-keel damping", normal + pressure)
    if amplitude > PAPER_EXAMPLE_AMPLITUDE:
        flags.append(FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES)
    citations = _cite(
        "eqs. 4-5, p. 918 (equivalent linearisation and component sum)",
        "eqs. 8-10, 12, pp. 919-920 (skin friction)",
    ) + eddy_citations
    if sections is None or speed:
        citations += _cite("eqs. 37-38, p. 924 (lift)")
    if sections is None or wave:
        citations += _cite("eq. 5, p. 918 and section 5, p. 925 (radiation input)")
    if b_bk > 0.0:
        citations += _cite("eqs. 46-60, pp. 926-927 (bilge keel)")
    result = RollDampingComponents(
        friction,
        eddy,
        lift,
        wave,
        normal + pressure,
        tuple(flags),
        citations,
        bilge_keel_normal=normal,
        bilge_keel_hull_pressure=pressure,
        eddy_strip_zero_speed=strip,
    )
    validate_citations(result, citation_root)
    return result
