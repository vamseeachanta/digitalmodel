"""
Data models for DNV RP F105 free-spanning pipeline VIV assessment.

All physical quantities in SI units unless noted in field names.
"""
from __future__ import annotations

from dataclasses import dataclass, field
from enum import Enum

from digitalmodel.common import validate


class BoundaryConditionF105(Enum):
    """Span end conditions (F105 Table 6-1)."""
    PINNED_PINNED = "pinned-pinned"
    FIXED_FIXED = "fixed-fixed"
    FIXED_PINNED = "fixed-pinned"


class EnvironmentType(Enum):
    """Corrosion environment for S-N fatigue (DNV-RP-C203)."""
    IN_AIR = "in_air"
    SEAWATER_CP = "seawater_cp"   # seawater with cathodic protection


@dataclass
class PipeSpanInput:
    """All inputs for an F105 free-span VIV assessment.

    Geometry
    --------
    od_m, wt_m         pipe outer diameter and wall thickness [m]
    span_length_m       free span length L [m]
    sag_m               static mid-span sag δ [m] (0 = horizontal)

    Material
    --------
    e_modulus_pa        Young's modulus [Pa]  (steel default: 207 GPa)
    steel_density_kgm3  pipe wall steel density [kg/m³]

    Contents
    --------
    content_density_kgm3  internal fluid density [kg/m³]

    Marine environment
    ------------------
    water_density_kgm3   seawater density [kg/m³]
    current_velocity_ms  current speed Uc [m/s]
    wave_velocity_ms     wave-induced velocity Uw [m/s]; None = resolve in facade
    seabed_gap_m         gap e between pipe bottom and seabed [m]
    Hs_m, Tp_s          optional significant wave height [m], peak period [s]
    water_depth_m       optional total water depth [m]

    Supply all three sea-state fields together, finite and strictly positive.
    The facade computes Uw only when wave_velocity_ms is None; an explicit
    zero overrides the sea state. With no sea state, None means no waves.

    Damping
    -------
    structural_damping    ζ_s  (—) typically 0.005
    hydrodynamic_damping  ζ_h  (—) typically 0.01

    Fatigue / S-N
    -------------
    sn_curve_class   DNV-RP-C203 class, e.g. "F" for girth welds
    environment      in_air or seawater_cp
    sn_detail_thickness_mm  governing detail thickness t for the DNV-RP-C203
                     (2011) Eq. (2.4.3) thickness effect, S*(t/25 mm)**k [mm];
                     None = thickness effect not applied (reported by
                     SpanFatigueDamage.thickness_correction_applied)
    sn_thickness_exponent   k for that detail; None = the class value of the
                     repository C203 transcription. The exponent depends on
                     the detail, so set it for details whose k differs.

    Partial safety factors (F105, February 2006, Table 2-2)
    -------------------------------------------------------
    gamma_on_IL   IL onset safety factor (default 1.1)
    gamma_on_CF   CF onset safety factor (default 1.2)
    gamma_k       stability parameter safety factor (default 1.15, safety class normal)

    Screening factors (F105, February 2006, Table 2-1)
    --------------------------------------------------
    gamma_IL      in-line screening factor on fn (default 1.4)
    gamma_CF      cross-flow screening factor on fn (default 1.4)

    Stress range (F105, February 2006, Sec. 4; #1732)
    -------------------------------------------------
    stress_concentration_factor  SCF on the VIV stress range at the detail (default 1.0)
    gamma_s       stress-range safety factor. Default 1.0 is a neutral software default
                  (factor not applied), not a code value; F105 (2006) Table 2-2 gives one
                  value, 1.3, for all safety classes, so supply it for a design check
    Both multiply the stress range before the S-N lookup: S_eff = S x SCF x gamma_s.
    """
    # --- geometry ---
    od_m: float
    wt_m: float
    span_length_m: float

    # --- material ---
    e_modulus_pa: float = 207e9
    steel_density_kgm3: float = 7850.0

    # --- contents ---
    content_density_kgm3: float = 900.0

    # --- marine environment ---
    water_density_kgm3: float = 1025.0
    current_velocity_ms: float = 0.8
    wave_velocity_ms: float | None = None
    seabed_gap_m: float = 0.5

    # --- boundary condition ---
    bc: BoundaryConditionF105 = BoundaryConditionF105.PINNED_PINNED
    sag_m: float = 0.0

    # --- damping ---
    structural_damping: float = 0.005
    hydrodynamic_damping: float = 0.010

    # --- S-N fatigue ---
    sn_curve_class: str = "F"
    environment: EnvironmentType = EnvironmentType.SEAWATER_CP

    # --- axial force for the frequency approximation ---
    # Se/Pcr and the sag term add under one root (PET Eq. 4.18). For fundamental
    # frequency background see F105 (2006) Sec. 6.7.2 (clause assumed).
    # Se > 0 = tensile (increases fn); Se < 0 = compressive (reduces fn)
    # Includes thermal contraction, internal pressure end-cap, residual tension.
    # At the default of zero the axial term Se/Pcr is zero.
    effective_axial_force_N: float = 0.0

    # --- partial safety factors ---
    gamma_on_IL: float = 1.1
    gamma_on_CF: float = 1.2
    gamma_k: float = 1.15

    # Optional sea state, appended to preserve existing positional arguments.
    Hs_m: float | None = None
    Tp_s: float | None = None
    water_depth_m: float | None = None

    # Optional S-N thickness effect (#4274 item 30), appended likewise.
    sn_detail_thickness_mm: float | None = None
    sn_thickness_exponent: float | None = None

    # Screening factors of the allowable span length (#5167), appended likewise.
    gamma_IL: float = 1.4
    gamma_CF: float = 1.4

    # Stress-range multipliers (#1732), appended likewise. Both default to 1.0 so existing
    # results are unchanged (1.0 is a neutral software default, not a code value); F105
    # (2006) Sec. 4 gives S = 2 A (A/D) ... gamma_s and Table 2-2 gives gamma_s = 1.3.
    stress_concentration_factor: float = 1.0
    gamma_s: float = 1.0

    # Coating (#7298), appended likewise. Defaults give the bare steel pipe.
    # coating_mass_kgm   mass of all coating layers per metre [kg/m], added to the
    #                    effective mass
    # hydrodynamic_od_m  outer (coated) diameter [m] for the added mass, the gap
    #                    ratio e/D, the reduced velocity, Ks, the wave
    #                    kinematics, the sag ratio delta/D (F105 2006 Sec. 6.7.2)
    #                    and the in-line L/D factor (Sec. 2.3.3); None = od_m.
    #                    Bending stiffness and the stress range keep the steel od_m.
    coating_mass_kgm: float = 0.0
    hydrodynamic_od_m: float | None = None

    # Concrete stiffness factor CSF (#7298), appended likewise. Opt-in: the default
    # 0.0 keeps the bare steel stiffness, as F105 (2006) Sec. 6.2.3 normally
    # disregards the coating's stiffening. When given (for example from
    # concrete_stiffening.concrete_stiffness_factor), it enters as assumed for F105 (2006)
    # Sec. 6.7.2, f1 ~ C1 sqrt(1 + CSF) ..., Pcr = (1 + CSF) C2 pi^2 EI / Leff^2,
    # and Sec. 6.7.5, A = C4 (1 + CSF) D (Ds - t) E / Leff^2. EI stays the steel
    # value. Check field-joint bending separately (Sec. 6.2.5 assumed).
    concrete_stiffness_factor: float = 0.0


def combined_velocity(inp: PipeSpanInput) -> float:
    """Add finite, non-negative real current and wave speeds at the pipe [m/s].

    A sea state requires three positive finite real scalars and an explicit
    wave speed, which may be zero. Only a missing sea state permits omitted Uw.
    """
    if not isinstance(inp, PipeSpanInput):
        raise TypeError("inp must be a PipeSpanInput")
    current = validate.non_negative("current_velocity_ms", inp.current_velocity_ms)
    if any(value is not None for value in (inp.Hs_m, inp.Tp_s, inp.water_depth_m)):
        if inp.wave_velocity_ms is None:
            raise ValueError("Resolve wave_velocity_ms before screening a sea state")
        for name in ("Hs_m", "Tp_s", "water_depth_m"):
            validate.positive(name, getattr(inp, name))
    if inp.wave_velocity_ms is None:
        return current
    wave = validate.non_negative("wave_velocity_ms", inp.wave_velocity_ms)
    return validate.finite("combined_velocity", current + wave)


def validated_csf(value: float, name: str = "concrete_stiffness_factor") -> float:
    """Check the opt-in factor before crediting stiffness or computing stress.

    Accepted domain: a finite real scalar >= 0 (Python or NumPy integer or
    float), through ``digitalmodel.common.validate.non_negative``. Booleans,
    None, NaN, infinities, text, complex, datetime and timedelta values are
    refused with ValueError.
    """
    try:
        return validate.non_negative(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def hydrodynamic_diameter(inp: PipeSpanInput) -> float:
    """Outer diameter seen by the flow [m]: the coated diameter, or od_m when bare."""
    return inp.od_m if inp.hydrodynamic_od_m is None else inp.hydrodynamic_od_m


@dataclass
class NaturalFrequencyResult:
    """Output of SpanNaturalFrequency.compute()."""
    fn_IL_hz: float          # in-line natural frequency [Hz]
    fn_CF_hz: float          # cross-flow natural frequency [Hz]
    m_effective_kgm: float   # effective mass per unit length [kg/m]
    EI_Nm2: float            # bending stiffness [N·m²]


@dataclass
class OnsetScreeningResult:
    """Output of SpanOnsetScreening.screening_flags()."""
    Ks: float            # stability parameter (with γ_k applied)
    Ur_IL: float         # in-line reduced velocity
    Ur_CF: float         # cross-flow reduced velocity
    Ur_onset_IL: float   # IL onset threshold (with γ_on applied)
    Ur_onset_CF: float   # CF onset threshold (with γ_on applied)
    il_viv_onset: bool   # True if Ur_IL ≥ Ur_onset_IL
    cf_viv_onset: bool   # True if Ur_CF ≥ Ur_onset_CF


@dataclass
class SpanVIVResult:
    """Consolidated output of FreespanVIVFatigue.assess()."""
    # Natural frequencies
    fn_IL_hz: float
    fn_CF_hz: float
    # Onset screening
    Ks: float
    Ur_IL: float
    Ur_CF: float
    Ur_onset_IL: float
    Ur_onset_CF: float
    il_viv_onset: bool
    cf_viv_onset: bool
    # Amplitude / stress
    il_A_over_D: float
    cf_A_over_D: float
    il_stress_mpa: float
    cf_stress_mpa: float
    # Fatigue
    damage_per_year: float
    fatigue_life_years: float
    # Allowable span
    allowable_span_m: float
    span_length_m: float
    span_utilization: float   # span_length_m / allowable_span_m
    # Criterion that gives allowable_span_m. The ULS check (F105 Sec. 2.5) is not included.
    allowable_span_criterion: str = ""
    # F105 (2006) Sec. 2.3.6 (location assumed pending edition verification).
    wave_fatigue_check_required: bool = False

    # Origin of fn_IL / fn_CF. A plain class attribute, not a dataclass field,
    # so asdict() of the default result is unchanged (serialised by workflows).
    frequency_source = "straight_beam"


@dataclass
class ExternalFrequencySpanVIVResult(SpanVIVResult):
    """SpanVIVResult when fn_IL / fn_CF came from an external modal analysis."""
    frequency_source: str = "external"
