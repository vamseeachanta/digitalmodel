# ABOUTME: Rod-string elastic properties, loads, and the RP 11L dimensionless groups.
# ABOUTME: Plunger stroke is derived from rod stretch -- never assumed equal to surface stroke.
"""Rod-string mechanics for API RP 11L analysis.

The RP 11L correlations are driven by three dimensionless groups — ``Fo/Skr``,
``N/No'`` and ``Wrf/Skr`` — and everything in this module exists to compute
them from field-measurable inputs.

The one trap worth naming: **pump displacement uses plunger stroke, not
surface stroke.** Rod stretch under fluid load shortens the plunger's travel,
by 7.7 in on a 4,200 ft 3/4 in string carrying 2,100 lb of fluid load. Using
the surface stroke overstates displacement and therefore understates
volumetric efficiency.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import NamedTuple, Optional, Sequence

from .constants import (
    API_ROD_SIZES,
    BUOYANCY_COEFFICIENT,
    PUMP_DISPLACEMENT_CONSTANT,
    WATER_GRADIENT_PSI_PER_FT,
    YOUNGS_MODULUS_PSI,
)


def rod_area(diameter_in: float) -> float:
    """Cross-sectional area of a rod, square inches."""
    if diameter_in <= 0:
        raise ValueError(f"rod diameter must be positive; got {diameter_in}")
    return math.pi / 4.0 * diameter_in ** 2


def rod_elastic_constant(
    diameter_in: float, modulus_psi: float = YOUNGS_MODULUS_PSI
) -> float:
    """Elastic constant ``Er = 12 / (Ar * E)``, in inches per pound per foot.

    The factor 12 converts the per-foot length basis to inches.
    """
    return 12.0 / (rod_area(diameter_in) * modulus_psi)


def spring_rate(
    diameter_in: float,
    length_ft: float,
    modulus_psi: float = YOUNGS_MODULUS_PSI,
) -> float:
    """Rod-string spring rate ``Kr = 1 / (Er * L)``, pounds per inch."""
    if length_ft <= 0:
        raise ValueError(f"rod length must be positive; got {length_ft}")
    return 1.0 / (rod_elastic_constant(diameter_in, modulus_psi) * length_ft)


def fluid_load(
    plunger_diameter_in: float,
    fluid_level_ft: float,
    specific_gravity: float,
    tubing_pressure_psi: float = 0.0,
    casing_pressure_psi: float = 0.0,
) -> float:
    """Fluid load on the plunger, pounds.

    ``Fo = 0.433 * SG * D * Ap + (Ptbg - Pcsg) * Ap``

    The hydrostatic term dominates; the wellhead differential is usually a
    small fraction of it, so a modest surface pressure swing is not evidence
    of weak pump action.

    Args:
        plunger_diameter_in: Plunger bore, inches.
        fluid_level_ft: Height of the fluid column above the pump, feet.
        specific_gravity: Produced-fluid specific gravity.
        tubing_pressure_psi: Wellhead tubing pressure.
        casing_pressure_psi: Casing pressure.
    """
    area = rod_area(plunger_diameter_in)
    hydrostatic = (
        WATER_GRADIENT_PSI_PER_FT * specific_gravity * fluid_level_ft * area
    )
    differential = (tubing_pressure_psi - casing_pressure_psi) * area
    return hydrostatic + differential


def buoyant_rod_weight(weight_in_air_lb: float, specific_gravity: float) -> float:
    """Buoyed rod weight ``Wrf = Wr * (1 - 0.128 * SG)``, pounds."""
    return weight_in_air_lb * (1.0 - BUOYANCY_COEFFICIENT * specific_gravity)


def plunger_stroke(
    surface_stroke_in: float,
    fluid_load_lb: float,
    spring_rate_lb_per_in: float,
    overtravel_in: float = 0.0,
) -> float:
    """Plunger stroke ``Sp = S - Fo/Kr + overtravel``, inches.

    ``Fo/Kr`` is the rod stretch under fluid load. Overtravel is a dynamic
    effect that partly offsets it and depends on pumping speed; it defaults to
    zero, which yields the conservative (shortest) plunger stroke.

    Raises:
        ValueError: If stretch exceeds the surface stroke, which means the
            plunger never moves and the inputs are inconsistent.
    """
    stretch = fluid_load_lb / spring_rate_lb_per_in
    stroke = surface_stroke_in - stretch + overtravel_in
    if stroke <= 0:
        raise ValueError(
            f"computed plunger stroke {stroke:.2f} in is not positive: rod "
            f"stretch ({stretch:.2f} in) exceeds the surface stroke "
            f"({surface_stroke_in:.2f} in). Check fluid load and rod string."
        )
    return stroke


def pump_displacement(
    plunger_diameter_in: float,
    plunger_stroke_in: float,
    strokes_per_minute: float,
) -> float:
    """Theoretical pump displacement, barrels of fluid per day.

    ``PD = 0.1484 * Ap * Sp * N``. Note the stroke argument is the **plunger**
    stroke; passing the surface stroke overstates displacement.
    """
    return (
        PUMP_DISPLACEMENT_CONSTANT
        * rod_area(plunger_diameter_in)
        * plunger_stroke_in
        * strokes_per_minute
    )


def volumetric_efficiency(
    measured_rate_bpd: float,
    pump_displacement_bpd: float,
    runtime_hours_per_day: Optional[float] = None,
    formation_volume_factor: Optional[float] = None,
) -> Optional[float]:
    """Volumetric efficiency as a fraction, or ``None`` when undetermined.

    Efficiency cannot be stated without knowing how long the unit actually ran
    and what the produced volume was at reservoir conditions. A unit cycling
    on a pump-off controller has a duty cycle that masquerades as low fillage,
    and surface barrels are not reservoir barrels. Rather than silently assume
    24 h and ``Bo = 1.0``, this returns ``None`` when either is unknown, so the
    caller must either supply them or report the gap.

    Args:
        measured_rate_bpd: Measured surface production over the test period.
        pump_displacement_bpd: Theoretical displacement at 100% fillage.
        runtime_hours_per_day: Hours the unit actually pumped.
        formation_volume_factor: ``Bo``, reservoir bbl per surface bbl.

    Returns:
        Efficiency as a fraction, or ``None`` if runtime or ``Bo`` is unknown.
    """
    if runtime_hours_per_day is None or formation_volume_factor is None:
        return None
    if pump_displacement_bpd <= 0 or runtime_hours_per_day <= 0:
        return None
    effective_displacement = pump_displacement_bpd * (runtime_hours_per_day / 24.0)
    return (measured_rate_bpd * formation_volume_factor) / effective_displacement


class RodSectionAnalysis(NamedTuple):
    """One section and its extension under the plunger fluid load."""

    diameter_in: float
    length_ft: float
    stretch_in: float


@dataclass
class RodStringAnalysis:
    """Whole-string elastic and load properties, with sections in input order."""

    diameter_in: float
    length_ft: float
    weight_in_air_lb: float
    elastic_constant: float          # in/lb/ft
    spring_rate_lb_per_in: float     # Kr
    stroke_spring_product_lb: float  # Skr = S * Kr
    buoyant_weight_lb: float         # Wrf
    fluid_load_lb: float             # Fo
    fo_over_skr: float
    wrf_over_skr: float
    rod_sections: Optional[tuple[RodSectionAnalysis, ...]] = None


def _api_weight_lb_per_ft(diameter_in: float) -> float:
    for props in API_ROD_SIZES.values():
        if math.isclose(props.diameter_in, diameter_in, rel_tol=1e-6):
            return props.weight_lb_per_ft
    raise ValueError(
        f"rod diameter {diameter_in} in is not a standard API size "
        f"({sorted(p.diameter_in for p in API_ROD_SIZES.values())}); "
        "supply weight_lb_per_ft explicitly"
    )


def analyse_rod_string(
    diameter_in: float,
    length_ft: float,
    surface_stroke_in: float,
    plunger_diameter_in: float,
    fluid_level_ft: float,
    specific_gravity: float,
    tubing_pressure_psi: float = 0.0,
    casing_pressure_psi: float = 0.0,
    weight_lb_per_ft: Optional[float] = None,
    modulus_psi: float = YOUNGS_MODULUS_PSI,
    *,
    rod_sections: Optional[Sequence[tuple[float, float]]] = None,
    rod_elastic_constant_in_per_lb_ft: Optional[float] = None,
) -> RodStringAnalysis:
    """Compute the elastic properties and RP 11L load groups for a string.

    Args:
        weight_lb_per_ft: Rod weight including couplings. Looked up from the
            API table for each diameter when omitted. An explicit value is
            the average per foot for the whole string.
        rod_sections: Top-to-bottom (diameter in inches, length in feet)
            pairs. Their lengths must total length_ft within 0.1 ft.
        rod_elastic_constant_in_per_lb_ft: Whole-string Er tabulated for the
            API rod number in RP 11L Table 4.1. Supply this value when section
            lengths are unavailable. It is used directly without computing Er
            and requires weight_lb_per_ft from the same table row.

    Raises:
        ValueError: For conflicting stiffness inputs, invalid sections or Er,
            or a missing weight for a non-standard diameter.
    """
    if rod_sections is not None and rod_elastic_constant_in_per_lb_ft is not None:
        raise ValueError("rod_sections and rod_elastic_constant_in_per_lb_ft are mutually exclusive")
    if length_ft <= 0:
        raise ValueError(f"rod length must be positive; got {length_ft}")
    f_o = fluid_load(
        plunger_diameter_in,
        fluid_level_ft,
        specific_gravity,
        tubing_pressure_psi,
        casing_pressure_psi,
    )
    sections = None
    if rod_sections is not None:
        if len(rod_sections) == 0:
            raise ValueError("rod_sections must contain at least one section")
        for diameter, length in rod_sections:
            if not (0 < diameter < math.inf and 0 < length < math.inf):
                raise ValueError("section diameter and length must be finite and positive")
        if not math.isclose(rod_sections[0][0], diameter_in, rel_tol=1e-6):
            raise ValueError(
                f"top diameter_in {diameter_in} differs from the first section "
                f"diameter {rod_sections[0][0]}"
            )
        section_length = math.fsum(length for _, length in rod_sections)
        if not length_ft - 0.1 <= section_length <= length_ft + 0.1:
            raise ValueError("section lengths must sum to the total rod length within 0.1 ft")
        compliances = [
            rod_elastic_constant(diameter, modulus_psi) * length
            for diameter, length in rod_sections
        ]
        compliance = math.fsum(compliances)
        elastic = compliance / length_ft
        if len(rod_sections) == 1 and section_length == length_ft:
            # Preserve the single-diameter Er exactly across the multiply/divide.
            elastic = rod_elastic_constant(rod_sections[0][0], modulus_psi)
        sections = tuple(
            RodSectionAnalysis(diameter, length, f_o * section_compliance)
            for (diameter, length), section_compliance in zip(rod_sections, compliances)
        )
        if weight_lb_per_ft is None:
            weight_air = math.fsum(
                _api_weight_lb_per_ft(diameter) * length for diameter, length in rod_sections
            )
        else:
            weight_air = weight_lb_per_ft * length_ft
    else:
        if weight_lb_per_ft is None:
            if rod_elastic_constant_in_per_lb_ft is not None:
                # A tabulated Er describes a whole (usually tapered) string;
                # the top-rod weight would misstate the string weight.
                raise ValueError(
                    "rod_elastic_constant_in_per_lb_ft requires weight_lb_per_ft, "
                    "the tabulated average weight for the same rod number"
                )
            weight_lb_per_ft = _api_weight_lb_per_ft(diameter_in)
        weight_air = weight_lb_per_ft * length_ft
        if rod_elastic_constant_in_per_lb_ft is None:
            elastic = rod_elastic_constant(diameter_in, modulus_psi)
        else:
            elastic = rod_elastic_constant_in_per_lb_ft
            if not math.isfinite(elastic) or elastic <= 0:
                raise ValueError("rod_elastic_constant_in_per_lb_ft must be finite and positive")
        compliance = elastic * length_ft

    k_r = 1.0 / compliance
    s_kr = surface_stroke_in * k_r
    w_rf = buoyant_rod_weight(weight_air, specific_gravity)
    return RodStringAnalysis(
        diameter_in=diameter_in,
        length_ft=length_ft,
        weight_in_air_lb=weight_air,
        elastic_constant=elastic,
        spring_rate_lb_per_in=k_r,
        stroke_spring_product_lb=s_kr,
        buoyant_weight_lb=w_rf,
        fluid_load_lb=f_o,
        fo_over_skr=f_o / s_kr,
        wrf_over_skr=w_rf / s_kr,
        rod_sections=sections,
    )
