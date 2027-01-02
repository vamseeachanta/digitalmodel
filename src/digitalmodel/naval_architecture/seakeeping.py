# ABOUTME: Seakeeping module — 6-DOF frequency-domain ship motion analysis
# ABOUTME: Strip theory, RAO estimation, natural periods, motion criteria
"""
Seakeeping calculations for frequency-domain ship motion analysis.

Covers natural periods (heave, pitch, roll), simplified RAO estimation,
an unqualified motion sickness index, and operability criteria.

References:
- PNA Vol III — Motions in Waves
- USNA EN400 Chapter 8 — Seakeeping
- Journée & Massie — Offshore Hydromechanics
"""

import cmath
import math
from numbers import Complex
import warnings
from dataclasses import dataclass
from pathlib import Path
from typing import Literal, Optional

from digitalmodel.citations.registry import get_en400_reference
from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.common import validate

from ._checks import finite, finite_real, non_negative, positive
from .effective_rotational_inertia import EffectiveRotationalInertiaResult
from .gyradius import SHIP_RATIOS, CentroidalGyradiusResult

RotationalInertia = CentroidalGyradiusResult | EffectiveRotationalInertiaResult

# One-shot guard so standalone mode warns once, not per call (mirrors the
# DNV-OS-E301 mooring pilot's degradation behavior).
_EN400_STANDALONE_WARNED = False

# Standard gravity and seawater density
G = 9.81  # m/s²
RHO_SW = 1025.0  # kg/m³


def _rotational_period(
    mode: Literal["roll", "pitch"],
    gm_m: float,
    span_m: float,
    radius_m: float | None,
    inertia: RotationalInertia | None,
) -> float:
    """Use one source of centroidal inertia for the requested uncoupled mode."""
    roll = mode == "roll"
    name = "kxx_m" if roll else "kyy_m"
    if not finite_real(gm_m) or gm_m <= 0:
        raise ValueError(f"{mode} GM must be finite and positive")
    if inertia is not None:
        if radius_m is not None:
            raise ValueError(f"supply either {name} or inertia")
        if isinstance(inertia, EffectiveRotationalInertiaResult):
            radius_m = inertia.effective_roll_m if roll else inertia.effective_pitch_m
        elif isinstance(inertia, CentroidalGyradiusResult):
            radius_m = inertia.roll if roll else inertia.pitch
        else:
            raise TypeError("inertia must be a centroidal or effective inertia result")
    elif radius_m is None:
        # Legacy pitch calls supply waterline length in place of Lpp.
        ratio = SHIP_RATIOS.kxx_over_beam if roll else SHIP_RATIOS.kyy_over_lpp
        positive(span_m=span_m)
        radius_m = ratio * span_m
    if not finite_real(radius_m) or radius_m <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return 2 * math.pi * radius_m / math.sqrt(G * gm_m)


def natural_roll_period(
    beam_m: float,
    gm_m: float,
    c_roll: float = 0.80,
    *,
    kxx_m: Optional[float] = None,
    inertia: RotationalInertia | None = None,
) -> float:
    """Natural roll period (seconds).

    T_roll = 2 * pi * k_xx / sqrt(g * GM)
    With neither inertia nor kxx_m, retain the 0.40 * beam estimate.
    Basis: g = 9.81 m/s2 (module constant G), not 9.80665; T is 0.0171 % shorter.

    Args:
        beam_m: ship beam in meters
        gm_m: metacentric height GM in meters
        c_roll: retained for compatibility and ignored.
        kxx_m: finite positive rigid-body radius in meters about the
            centroidal longitudinal axis. Exclusive with inertia.
        inertia: rigid centroidal result, or an explicit effective result
            to include A44 at the supplied frequency (DNV-RP-C205, 2010,
            7.1.3.6). This holds the added moment fixed.

    The period has the "dry" basis of `resonance_margin` with a rigid
    radius or centroidal result, and the "added_inertia" basis with an
    `EffectiveRotationalInertiaResult`.
    """
    finite(c_roll=c_roll)
    return _rotational_period("roll", gm_m, beam_m, kxx_m, inertia)


def natural_heave_period(
    displacement_tonnes: float,
    waterplane_area_m2: float,
) -> float:
    """Natural heave period (seconds).

    T_heave = 2 * pi * sqrt(m / (rho * g * Awp))
    Basis: rho = 1025 kg/m3 and g = 9.81 m/s2 (module constants); no added mass.
    The period has the "dry" basis of `resonance_margin`.
    """
    positive(
        displacement_tonnes=displacement_tonnes, waterplane_area_m2=waterplane_area_m2
    )
    mass_kg = displacement_tonnes * 1000.0
    stiffness = RHO_SW * G * waterplane_area_m2
    return 2 * math.pi * math.sqrt(mass_kg / stiffness)


def natural_heave_period_cited(
    displacement_tonnes: float,
    waterplane_area_m2: float,
    *,
    repo_root: Optional[Path] = None,
) -> dict:
    """`natural_heave_period` with an EN400 provenance sidecar.

    Mirrors the DNV-OS-E301 mooring pilot's opt-in-by-name design: the legacy
    `natural_heave_period` stays unchanged; callers opt into citation emission
    by name. Returns ``{"value", "units", "citations"}``.

    Fail-closed: a configured-but-missing/stale wiki page raises
    CitationResolutionError. Standalone mode (resolver unconfigured) degrades
    gracefully with a one-shot RuntimeWarning and an empty ``citations`` list.
    """
    global _EN400_STANDALONE_WARNED
    period_s = natural_heave_period(displacement_tonnes, waterplane_area_m2)
    citations: list = []
    try:
        cited = get_en400_reference(
            "Chapter 8 — Seakeeping (natural heave period)",
            note="natural heave period from waterplane stiffness",
            repo_root=repo_root,
        )
        citations = [cited.citation]
    except CitationResolutionError as exc:
        if exc.reason.startswith("resolver_unconfigured"):
            if not _EN400_STANDALONE_WARNED:
                warnings.warn(
                    "digitalmodel standalone mode: EN400 citation unavailable; "
                    "proceeding without a provenance sidecar.",
                    RuntimeWarning,
                    stacklevel=2,
                )
                _EN400_STANDALONE_WARNED = True
            citations = []
        else:
            raise
    return {"value": period_s, "units": "s", "citations": citations}


def natural_pitch_period(
    lwl_m: float,
    gml_m: float,
    displacement_tonnes: float,
    *,
    kyy_m: Optional[float] = None,
    inertia: RotationalInertia | None = None,
) -> float:
    """Natural pitch period (seconds).

    T_pitch = 2 * pi * k_yy / sqrt(g * GML)
    With neither inertia nor kyy_m, retain the 0.25 * LWL estimate.
    Basis: g = 9.81 m/s2 (module constant G), not 9.80665; T is 0.0171 % shorter.

    Args:
        lwl_m: waterline length in meters, used for the legacy radius estimate.
        gml_m: longitudinal metacentric height in meters.
        displacement_tonnes: retained for compatibility; unused by this equation.
        kyy_m: finite positive rigid-body radius in meters about the
            centroidal transverse axis. Exclusive with inertia.
        inertia: rigid centroidal result, or an explicit effective result
            to include A55 at the supplied frequency (DNV-RP-C205, 2010,
            7.1.3.6). This holds the added moment fixed.

    The period has the "dry" basis of `resonance_margin` with a rigid
    radius or centroidal result, and the "added_inertia" basis with an
    `EffectiveRotationalInertiaResult`.
    """
    finite(displacement_tonnes=displacement_tonnes)
    return _rotational_period("pitch", gml_m, lwl_m, kyy_m, inertia)


def encounter_frequency(
    wave_freq_rad: float,
    speed_ms: float,
    heading_deg: float,
) -> float:
    """Encounter frequency for ship in waves.

    omega_e = omega - (omega² / g) * V * cos(mu)

    Args:
        wave_freq_rad: wave circular frequency (rad/s)
        speed_ms: ship speed (m/s)
        heading_deg: heading angle (0=following, 180=head seas)
    """
    non_negative(wave_freq_rad=wave_freq_rad)
    finite(speed_ms=speed_ms, heading_deg=heading_deg)
    mu_rad = math.radians(heading_deg)
    return wave_freq_rad - (wave_freq_rad**2 / G) * speed_ms * math.cos(
        mu_rad
    )


PeriodBasis = Literal["dry", "added_inertia", "solver"]
PERIOD_BASES: tuple[str, ...] = ("dry", "added_inertia", "solver")


@dataclass(frozen=True)
class ResonanceMarginResult:
    """Natural period against one encounter-shifted wave peak period."""

    natural_period_s: float
    basis: str
    wave_peak_period_s: float
    encounter_peak_period_s: float
    separation: float
    required_margin: float
    clear: bool


def resonance_margin(
    natural_period_s: float,
    basis: PeriodBasis,
    wave_peak_period_s: float,
    speed_ms: float,
    heading_deg: float,
    margin: float,
) -> ResonanceMarginResult:
    """Compare a natural period with an encounter-shifted wave peak period.

    The wave peak frequency omega_p = 2 pi / Tp is shifted to the encounter
    frequency omega_e = omega_p - omega_p**2 V cos(mu) / g (the relation of
    `encounter_frequency`, g = 9.81 m/s2) and Te = 2 pi / |omega_e|. When
    the ship moves at the wave phase speed (omega_p V cos(mu) / g within
    rel_tol 1e-9 of 1), Te is infinite. The separation is |Te - Tn| / Tn,
    the same fractional band as `capytaine.screening.drag_band_flags`.
    The period is clear only when the separation exceeds the margin; a
    separation within rel_tol 1e-9 of the margin is on the edge and is not
    clear. The margin is the caller's operating margin: no default is
    given, because the DNV-RP-F205 and DNV-ST-N001 criteria are not yet
    confirmed from those editions (assumed, #9109).

    Period bases (the caller states which one the natural period has):
        "dry": no added inertia, as `natural_heave_period`, or
            `natural_roll_period`/`natural_pitch_period` with a rigid
            radius of gyration.
        "added_inertia": added mass or moment included, as
            `capytaine.screening.natural_period`, or the roll/pitch periods
            with an `EffectiveRotationalInertiaResult`.
        "solver": a period taken from solver output, as
            `diffraction.report_computations.compute_natural_periods`.

    Accepted inputs: natural_period_s and wave_peak_period_s finite and
    positive (s); speed_ms finite and non-negative (m/s); heading_deg in
    [0, 360] (0 following, 180 head seas); margin finite and positive (a
    fraction of the natural period); basis one of PERIOD_BASES. Python or
    NumPy real scalars only: booleans, None, NaN, complex, datetime,
    timedelta, masked values and text are refused.
    """
    if not isinstance(basis, str) or basis not in PERIOD_BASES:
        raise ValueError(f"basis must be one of {PERIOD_BASES}, got {basis!r}")
    tn = validate.positive("natural_period_s", natural_period_s)
    tp = validate.positive("wave_peak_period_s", wave_peak_period_s)
    speed = validate.non_negative("speed_ms", speed_ms)
    heading = validate.in_range("heading_deg", heading_deg, 0.0, 360.0)
    required = validate.positive("margin", margin)

    omega = 2 * math.pi / tp
    ratio = omega * speed * math.cos(math.radians(heading)) / G
    if math.isclose(ratio, 1.0, rel_tol=1e-9):
        te = math.inf
    else:
        te = 2 * math.pi / abs(omega * (1.0 - ratio))
    separation = abs(te - tn) / tn
    on_edge = math.isclose(separation, required, rel_tol=1e-9)
    return ResonanceMarginResult(
        natural_period_s=tn,
        basis=basis,
        wave_peak_period_s=tp,
        encounter_peak_period_s=te,
        separation=separation,
        required_margin=required,
        clear=(not on_edge) and separation > required,
    )


def simple_heave_rao(
    wave_freq_rad: float,
    natural_freq_rad: float,
    damping_ratio: float = 0.05,
) -> float:
    """Simplified heave RAO (transfer function magnitude).

    H(omega) = 1 / sqrt((1 - r²)² + (2*zeta*r)²)
    where r = omega / omega_n

    Raises:
        ValueError: The response is unbounded at undamped resonance, or a
            frequency or the damping ratio is nonfinite or out of range.

    The default damping ratio is a legacy assumption, not a qualified hull
    property. Supply the damping ratio for the system being evaluated.
    """
    positive(natural_freq_rad=natural_freq_rad)
    non_negative(wave_freq_rad=wave_freq_rad, damping_ratio=damping_ratio)
    r = wave_freq_rad / natural_freq_rad
    # Mechanics Map, 2021 online edition, section 15.5, magnification-factor
    # equation and Figure 2 (Viscous Damped Harmonic Forced Vibrations):
    # https://eng.libretexts.org/Bookshelves/Mechanical_Engineering/Mechanics_Map_(Moore_et_al.)/15:_Vibrations_with_One_Degree_of_Freedom/15.5:_Viscous_Damped_Harmonic_Forced_Vibrations
    # The coefficients below follow that equation. hypot avoids underflow
    # when squaring a small, nonzero damping term at resonance.
    denom = math.hypot(1 - r**2, 2 * damping_ratio * r)
    if denom == 0.0:
        raise ValueError("Heave RAO is unbounded at undamped resonance")
    return 1.0 / denom


def motion_sickness_incidence(
    vertical_accel_rms_g: float,
    exposure_hours: float = 2.0,
) -> float:
    """Legacy acceleration and exposure index, capped at 100.

    The coefficient 120 is unverified. This index omits frequency dependence
    and cannot establish the percentage of people affected.
    """
    non_negative(vertical_accel_rms_g=vertical_accel_rms_g)
    positive(exposure_hours=exposure_hours)
    warnings.warn(
        "Unqualified motion sickness index omits frequency dependence. "
        "Incidence is not established.", UserWarning, stacklevel=2,
    )
    k = 120.0
    msi = k * vertical_accel_rms_g * math.sqrt(exposure_hours)
    return min(100.0, msi)


def significant_motion(
    rao_values: list[complex],
    wave_spectrum_values: list[float],
    freq_step_rad: float,
) -> float:
    """Significant motion amplitude from spectral analysis.

    s_1/3 = 2 * sqrt(m0)
    where m0 = integral(|RAO|² * S(omega) * d_omega)
    """
    if len(rao_values) != len(wave_spectrum_values):
        raise ValueError("RAO and spectrum arrays must have same length")
    # NB-14: empty data or a zero step would report zero motion demand.
    if len(rao_values) == 0:
        raise ValueError("RAO and spectrum arrays must not be empty")
    if not (finite_real(freq_step_rad) and freq_step_rad > 0):
        raise ValueError("freq_step_rad must be finite and > 0")
    if not all(isinstance(r, Complex) and not isinstance(r, bool) and cmath.isfinite(r)
               for r in rao_values):
        raise ValueError("rao_values must be finite")
    if not all(finite_real(v) and v >= 0 for v in wave_spectrum_values):
        raise ValueError("wave_spectrum_values must be finite and >= 0")

    m0 = sum(
        abs(rao)**2 * s_w * freq_step_rad
        for rao, s_w in zip(rao_values, wave_spectrum_values)
    )
    return 2.0 * math.sqrt(m0)
