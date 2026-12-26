"""Pipeline cathodic protection design per NACE SP0169 and ISO 15589-1.

Covers current density selection for buried and submerged pipelines, anode
spacing calculations, interference effect assessment, and holiday detection
criteria.

References
----------
- NACE SP0169 (2013) "Control of External Corrosion on Underground or
  Submerged Metallic Piping Systems"
- ISO 15589-1 (2015) "Petroleum, Petrochemical and Natural Gas Industries —
  Cathodic Protection of Pipeline Systems — Part 1: On-land Pipelines"
- NACE SP0502 "Pipeline External Corrosion Direct Assessment Methodology"
"""

from __future__ import annotations

import math
import warnings
from enum import Enum
from fractions import Fraction
from typing import Optional

from pydantic import BaseModel, Field

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection import dnv_rp_f106
from digitalmodel.cathodic_protection.reference_electrodes import (
    ReferenceElectrode, convert_potential,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v

_MA_PER_A: float = 1000.0


class PipelineEnvironment(str, Enum):
    """Pipeline installation environment."""

    BURIED_SOIL = "buried_soil"
    BURIED_SAND = "buried_sand"
    BURIED_CLAY = "buried_clay"
    BURIED_ROCK = "buried_rock"
    SUBMERGED_FRESHWATER = "submerged_freshwater"
    SUBMERGED_BRACKISH = "submerged_brackish"
    SUBMERGED_SEAWATER = "submerged_seawater"
    HDD_CROSSING = "hdd_crossing"


# Current density recommendations [mA/m²] per NACE SP0169 / ISO 15589-1
# Format: (bare_steel, coated_pipeline_initial)
CURRENT_DENSITY_TABLE: dict[PipelineEnvironment, tuple[float, float]] = {
    PipelineEnvironment.BURIED_SOIL: (10.0, 0.5),
    PipelineEnvironment.BURIED_SAND: (15.0, 0.8),
    PipelineEnvironment.BURIED_CLAY: (5.0, 0.3),
    PipelineEnvironment.BURIED_ROCK: (20.0, 1.0),
    PipelineEnvironment.SUBMERGED_FRESHWATER: (25.0, 1.5),
    PipelineEnvironment.SUBMERGED_BRACKISH: (40.0, 2.5),
    PipelineEnvironment.SUBMERGED_SEAWATER: (100.0, 5.0),
    PipelineEnvironment.HDD_CROSSING: (15.0, 1.0),
}

# Protection criteria per NACE SP0169 §6.2
PROTECTION_POTENTIAL_CSE: float = -0.850  # V vs Cu/CuSO4
PROTECTION_POTENTIAL_CSE_ANAEROBIC: float = -0.950  # V vs CSE for SRB environments
POLARIZATION_SHIFT_MIN: float = 0.100  # V minimum polarization shift


class PipelineCPInput(BaseModel):
    """Input parameters for pipeline CP design."""

    outer_diameter_m: float = Field(..., gt=0, description="Pipe outer diameter [m]")
    wall_thickness_m: float = Field(..., gt=0, description="Pipe wall thickness [m]")
    length_m: float = Field(..., gt=0, description="Pipeline length [m]")
    environment: PipelineEnvironment = Field(
        default=PipelineEnvironment.BURIED_SOIL,
        description="Installation environment",
    )
    coating_breakdown_factor: float = Field(
        default=0.03,
        ge=0.0,
        le=1.0,
        description="Coating breakdown factor (0-1)",
    )
    soil_resistivity_ohm_m: float = Field(
        default=50.0, gt=0, description="Soil/electrolyte resistivity [ohm-m]"
    )
    design_life_years: float = Field(default=25.0, gt=0, description="Design life [years]")


class PipelineCPResult(BaseModel):
    """Output of pipeline CP design calculation."""

    current_density_mA_m2: float = Field(
        ..., description="Design current density [mA/m²]"
    )
    total_surface_area_m2: float = Field(
        ..., description="Total pipeline external surface area [m²]"
    )
    effective_bare_area_m2: float = Field(
        ..., description="Effective bare area [m²]"
    )
    current_demand_A: float = Field(
        ..., description="Total current demand [A]"
    )
    recommended_anode_spacing_m: Optional[float] = Field(
        default=None, description="Recommended anode spacing [m]"
    )


class AnodeSpacingResult(BaseModel):
    """Result of anode spacing calculation."""

    anode_spacing_m: float = Field(..., description="Anode center-to-center spacing [m]")
    number_of_anodes: int = Field(..., description="Total number of anodes required")
    current_per_anode_A: float = Field(
        ..., description="Required current per anode [A]"
    )


def pipeline_current_demand(
    input_params: PipelineCPInput,
) -> PipelineCPResult:
    """Calculate pipeline CP current demand per ISO 15589-1 / NACE SP0169.

    Current demand = pi * D * L * f_c * i_c

    where f_c is the coating breakdown factor and i_c is the bare-steel
    current density for the given environment.

    Parameters
    ----------
    input_params : PipelineCPInput
        Pipeline design parameters.

    Returns
    -------
    PipelineCPResult
        Current demand and related parameters.
    """
    bare_density, _ = CURRENT_DENSITY_TABLE[input_params.environment]

    total_area = math.pi * input_params.outer_diameter_m * input_params.length_m
    effective_bare = total_area * input_params.coating_breakdown_factor
    current_demand = kernel.current_demand(
        total_area, bare_density / _MA_PER_A, input_params.coating_breakdown_factor
    )

    return PipelineCPResult(
        current_density_mA_m2=bare_density,
        total_surface_area_m2=total_area,
        effective_bare_area_m2=effective_bare,
        current_demand_A=current_demand,
        recommended_anode_spacing_m=None,
    )


def anode_spacing(
    pipeline_length_m: float,
    current_demand_A: float,
    anode_current_output_A: float,
    min_spacing_m: float = 100.0,
    max_spacing_m: float = 2000.0,
) -> AnodeSpacingResult:
    """Calculate anode spacing for a galvanic anode pipeline CP system.

    Anode spacing is determined by the current demand per unit length
    and the current output of each anode.

    Both counts, by current and by pitch, use the kernel's ceiling, so an
    exact multiple adds no anode: 2.1 A at 0.7 A per anode is 3 anodes,
    not ``ceil(3.0000000000000004) = 4`` (#7229 after-merge read).

    Parameters
    ----------
    pipeline_length_m : float
        Total pipeline length [m], finite and > 0.
    current_demand_A : float
        Total current demand [A], finite and >= 0.
    anode_current_output_A : float
        Current output per anode [A], finite and > 0.
    min_spacing_m : float
        Minimum allowable spacing [m], finite and > 0 (default 100 m).
    max_spacing_m : float
        Maximum allowable spacing [m], finite, > 0 and >= ``min_spacing_m``
        (default 2000 m).

    Every input is a Python or NumPy real scalar (``common.validate``):
    booleans, NaN, infinity, None, masked, complex, text, timedelta and
    datetime values are refused.

    Returns
    -------
    AnodeSpacingResult
        Spacing, count, and current per anode. Zero demand gives one anode
        at the maximum spacing carrying 0 A.

    Raises
    ------
    TypeError
        If an input is not a real scalar.
    ValueError
        If an input is outside the domain above, or if the minimum pitch
        limits the count below the current count: a spacing constraint
        cannot make ``N * output < demand`` adequate (#4276 item 32).
    """
    length = _v.positive("pipeline_length_m", pipeline_length_m)
    demand = _v.non_negative("current_demand_A", current_demand_A)
    output = _v.positive("anode_current_output_A", anode_current_output_A)
    min_spacing = _v.positive("min_spacing_m", min_spacing_m)
    max_spacing = _v.positive("max_spacing_m", max_spacing_m)
    if max_spacing < min_spacing:
        raise ValueError(
            f"max_spacing_m ({max_spacing:g} m) must be >= min_spacing_m ({min_spacing:g} m)"
        )
    if demand == 0.0:
        return AnodeSpacingResult(
            anode_spacing_m=max_spacing,
            number_of_anodes=1,
            current_per_anode_A=0.0,
        )

    n_needed = max(1, kernel.anodes_for_current(demand, output))
    spacing = length / n_needed

    # Clamp to min/max; the pitch count shares the kernel's ceiling, since
    # 7000 / (7000 / 27) = 27.000000000000004 in floats.
    spacing = max(min_spacing, min(spacing, max_spacing))
    n_anodes = max(1, kernel._ceil_count(length / spacing))
    if not within_limit(demand, n_anodes * output):
        raise ValueError(
            f"infeasible: {n_anodes} anodes at the {min_spacing:g} m minimum pitch supply "
            f"{n_anodes * output:g} A, below the {demand:g} A demand "
            f"({n_needed} anodes needed)"
        )
    current_per_anode = demand / n_anodes

    return AnodeSpacingResult(
        anode_spacing_m=spacing,
        number_of_anodes=n_anodes,
        current_per_anode_A=current_per_anode,
    )


# NACE SP0490 section 5: FBE holiday-detection voltage V = 525 * sqrt(t [mil]),
# equivalently V = 3294 * sqrt(t [mm]) (525 / sqrt(0.0254) = 3294.2).
_SP0490_FBE_VOLTAGE_PER_SQRT_MM: float = 525.0 / math.sqrt(0.0254)
_FBE_ALIASES = frozenset({"FBE", "EPOXY", "FUSION_BONDED_EPOXY"})


def holiday_detection_voltage(
    coating_thickness_mm: Optional[float] = None,
    coating_type: str = "FBE",
    *,
    wall_thickness_mm: Optional[float] = None,
) -> float:
    """Holiday (jeep) detection test voltage [V] for a factory-applied coating.

    Delegates to :func:`digitalmodel.cathodic_protection.dnv_rp_f106.holiday_detection_voltage`
    for every coating family DNV-RP-F106 Annex 1 gives a rule for (3LPE/3LPP:
    10 kV/mm capped at 25 kV; asphalt/coal-tar enamel: 15 kV). F106 leaves FBE
    to the project ITP, so FBE uses the NACE SP0490 section 5 rule
    ``V = 525 * sqrt(t_mil)`` (= 3294 * sqrt(t_mm)); 0.4 mm FBE gives ~2.08 kV.
    The old ``5 * sqrt(t_um)`` body gave 100 V for 0.4 mm FBE (issue #2209).

    Parameters
    ----------
    coating_thickness_mm : float
        Coating dry film thickness [mm]; finite real scalar > 0 (NumPy scalars OK).
    coating_type : str
        Coating family: "FBE"/"EPOXY", or any alias accepted by F106
        ("PE", "3LPE", "PP", "3LPP", "ASPHALT", "COAL_TAR", ...).
    wall_thickness_mm : float, optional
        Deprecated alias for ``coating_thickness_mm`` (emits ``DeprecationWarning``).

    Returns
    -------
    float
        Holiday detection test voltage [V].

    Raises
    ------
    TypeError
        If the thickness is bool, text or another non-real; or coating_type isn't str.
    ValueError
        If the thickness is missing, NaN, infinite or <= 0, or the coating family
        has no tabulated rule in F106 (e.g. polychloroprene is project-specific).
    """
    if wall_thickness_mm is not None:
        warnings.warn(
            "holiday_detection_voltage(wall_thickness_mm=...) is deprecated; "
            "use coating_thickness_mm (the value was always the coating thickness)",
            DeprecationWarning,
            stacklevel=2,
        )
        if coating_thickness_mm is not None:
            raise ValueError(
                "pass either coating_thickness_mm or wall_thickness_mm, not both"
            )
        coating_thickness_mm = wall_thickness_mm
    if coating_thickness_mm is None:
        raise ValueError("coating_thickness_mm is required")
    coating_thickness_mm = _v.positive("coating_thickness_mm", coating_thickness_mm)
    if not isinstance(coating_type, str):
        raise TypeError(f"coating_type must be a str, got {coating_type!r}")

    key = coating_type.strip().replace("-", "_").replace(" ", "_").upper()
    if key in _FBE_ALIASES:
        return _SP0490_FBE_VOLTAGE_PER_SQRT_MM * math.sqrt(coating_thickness_mm)
    return dnv_rp_f106.holiday_detection_voltage(coating_type, coating_thickness_mm)


# ═══════════════════════════════════════════════════════════════════════
# Extended pipeline CP design — API RP 1169 / ISO 15589-1 additions
# ═══════════════════════════════════════════════════════════════════════

OVERPROTECTION_THRESHOLD_V: float = -1.200  # V vs CSE — hydrogen embrittlement risk


class CriteriaResult(BaseModel):
    """Result of protection potential criteria check."""

    reference_electrode: ReferenceElectrode = ReferenceElectrode.CSE

    measured_potential_V: float = Field(
        ..., description="Measured pipe-to-soil potential [V vs reference_electrode]"
    )
    criterion_V: float = Field(
        ..., description="Protection criterion [V vs reference_electrode]"
    )
    is_protected: bool = Field(
        ..., description="Whether measured potential meets criterion"
    )
    is_overprotected: bool = Field(
        default=False,
        description="Whether overprotection risk exists (< -1.2 V CSE)",
    )
    environment: str = Field(
        ..., description="Environment type (aerobic/anaerobic)"
    )


class PipelineDesignResult(BaseModel):
    """End-to-end pipeline CP design result."""

    current_demand_A: float = Field(
        ..., description="Total current demand [A]"
    )
    total_surface_area_m2: float = Field(
        ..., description="Pipeline external surface area [m²]"
    )
    effective_bare_area_m2: float = Field(
        ..., description="Effective bare area after coating breakdown [m²]"
    )
    number_of_anodes: int = Field(
        ...,
        description=(
            "Number of anodes required by current output and spacing only; "
            "alloy charge for the design life is not checked"
        ),
    )
    anode_spacing_m: float = Field(
        ..., description="Anode spacing along pipeline [m]"
    )
    soil_resistivity_correction_factor: float = Field(
        ..., description="Soil resistivity correction factor applied"
    )
    protection_criteria: CriteriaResult = Field(
        ..., description="Protection criteria assessment"
    )
    design_life_years: Optional[float] = Field(
        default=None, description="Design life of the input [years]"
    )
    required_charge_Ah: Optional[float] = Field(
        default=None,
        description=(
            "Charge to deliver the current demand over the design life, "
            "I * 8760 * T [A·h]"
        ),
    )
    design_life_charge_check: str = Field(
        default="NOT_EVALUATED",
        description=(
            "Anode charge adequacy for the design life. NOT_EVALUATED: anode "
            "mass, electrochemical capacity and utilisation are not inputs"
        ),
    )


def calculate_pipeline_current_demand(
    input_params: PipelineCPInput,
) -> float:
    """Calculate pipeline current demand [A] with soil correction.

    I = pi * D * L * f_c * i_c * k_soil / 1000

    Parameters
    ----------
    input_params : PipelineCPInput
        Pipeline parameters.

    Returns
    -------
    float
        Current demand [A].
    """
    bare_density, _ = CURRENT_DENSITY_TABLE[input_params.environment]
    total_area = math.pi * input_params.outer_diameter_m * input_params.length_m
    k_soil = soil_resistivity_correction(input_params.soil_resistivity_ohm_m)
    return kernel.current_demand(
        total_area, bare_density * k_soil / _MA_PER_A, input_params.coating_breakdown_factor
    )


def calculate_anode_spacing(
    pipeline_length_m: float,
    total_current_demand_A: float,
    anode_output_A: float,
    max_spacing_m: float = 5000.0,
) -> tuple[float, int]:
    """Calculate uniform anode spacing and count for a pipeline.

    Each anode covers one segment of length L / n, with half a pitch from
    each pipeline end to the nearest anode. The count is the larger of the
    current-demand and spacing-cap ceilings, with at least one anode.
    Both ceilings use exact fractions of the shortest round-trip decimal
    representation after conversion to a Python float: Fraction(repr(float(x))).
    Thus 19 / 3.8 and 964 / 192.8 each require five pitches, while a cap of
    192.79999999999998 on a 964 m line requires six.

    Parameters
    ----------
    pipeline_length_m : float
        Finite, positive total pipeline length [m].
    total_current_demand_A : float
        Finite, non-negative total current demand [A]. Zero demand still
        requires enough anodes to meet the spacing cap.
    anode_output_A : float
        Finite, positive current output per anode [A].
    max_spacing_m : float
        Finite, positive maximum allowable spacing [m] (default 5000 m).

    Returns
    -------
    tuple[float, int]
        (anode_spacing_m, number_of_anodes), with pitch rounded to a float.

    Raises
    ------
    ValueError
        If length, cap or anode output is non-finite or non-positive, or
        current demand is non-finite or negative.
    """
    def decimal_fraction(value: float, name: str, *, allow_zero: bool = False) -> Fraction:
        number = float(value)
        invalid_sign = number < 0 if allow_zero else number <= 0
        if not math.isfinite(number) or invalid_sign:
            requirement = "non-negative" if allow_zero else "positive"
            raise ValueError(f"{name} must be finite and {requirement}")
        return Fraction(repr(number))

    length = decimal_fraction(pipeline_length_m, "pipeline_length_m")
    cap = decimal_fraction(max_spacing_m, "max_spacing_m")
    demand = decimal_fraction(total_current_demand_A, "total_current_demand_A", allow_zero=True)
    output = decimal_fraction(anode_output_A, "anode_output_A")
    n_anodes = max(1, math.ceil(demand / output), math.ceil(length / cap))

    # The exact pitch tiles L and is at most the cap; no clamp is needed.
    return (float(length / n_anodes), n_anodes)


def soil_resistivity_correction(
    resistivity_ohm_m: float,
    reference_ohm_m: float = 50.0,
) -> float:
    """Soil resistivity correction factor per ISO 15589-1 guidance.

    Low resistivity (< reference) → higher corrosion activity → higher demand.
    High resistivity (> reference) → lower corrosion activity → lower demand.

    Uses a logarithmic correction model:
        k = (reference / resistivity) ^ 0.3

    Parameters
    ----------
    resistivity_ohm_m : float
        Measured soil resistivity [ohm-m].
    reference_ohm_m : float
        Reference resistivity for correction factor = 1.0 (default 50 ohm-m).

    Returns
    -------
    float
        Correction factor (>1 for low resistivity, <1 for high).
    """
    _v.positive("resistivity_ohm_m", resistivity_ohm_m)
    if resistivity_ohm_m <= 0:
        return 1.0
    return float((reference_ohm_m / resistivity_ohm_m) ** 0.3)


def check_potential_criteria(
    measured_potential_V_CSE: float,
    environment: str = "aerobic",
    *,
    reference_electrode: ReferenceElectrode | str = "CSE",
    zinc_potential_she_V: float | None = None,
) -> CriteriaResult:
    """Check if measured potential meets protection criteria per NACE SP0169 §6.2.

    Criteria:
        - Aerobic soil: -0.850 V vs Cu/CuSO4 (CSE)
        - Anaerobic (SRB): -0.950 V vs CSE

    Parameters
    ----------
    measured_potential_V_CSE : float
        Measured pipe-to-soil potential [V]. The legacy parameter name is
        retained; reference_electrode specifies its actual basis.
    environment : str
        "aerobic" or "anaerobic" (SRB environments). Case and surrounding
        whitespace are ignored; any other value raises ``ValueError``.

    Returns
    -------
    CriteriaResult
        Protection status including overprotection check.
    """
    normalized = environment.strip().lower() if isinstance(environment, str) else None
    if normalized == "anaerobic":
        criterion = PROTECTION_POTENTIAL_CSE_ANAEROBIC
    elif normalized == "aerobic":
        criterion = PROTECTION_POTENTIAL_CSE
    else:
        raise ValueError(
            f"environment must be 'aerobic' or 'anaerobic', got {environment!r}"
        )

    options = {"zinc_potential_she_V": zinc_potential_she_V}
    criterion = convert_potential(criterion, "CSE", reference_electrode, **options)
    overprotection_limit = convert_potential(
        OVERPROTECTION_THRESHOLD_V, "CSE", reference_electrode, **options,
    )
    # Validate the measurement in the same shared conversion path.
    convert_potential(measured_potential_V_CSE, reference_electrode, reference_electrode, **options)
    # Protection: measured must be more negative than (or equal to) criterion
    is_protected = within_limit(measured_potential_V_CSE, criterion)

    # Overprotection: very negative potentials risk hydrogen embrittlement
    is_overprotected = not within_limit(overprotection_limit, measured_potential_V_CSE)

    return CriteriaResult(
        reference_electrode=reference_electrode,
        measured_potential_V=measured_potential_V_CSE,
        criterion_V=criterion,
        is_protected=is_protected,
        is_overprotected=is_overprotected,
        environment=normalized,
    )


def design_pipeline_cp(
    input_params: PipelineCPInput,
    anode_output_A: float = 0.5,
    assumed_potential_V_CSE: float = -0.900,
) -> PipelineDesignResult:
    """End-to-end pipeline CP design per API RP 1169 / ISO 15589-1.

    Combines current demand, anode spacing, soil correction, and
    protection criteria into a single design result.

    The anode count meets current output and spacing only. It does not
    depend on ``design_life_years``: anode mass, capacity and utilisation
    are not inputs, so the result reports the charge ``I * 8760 * T`` and
    marks the design-life charge check ``NOT_EVALUATED``.

    Parameters
    ----------
    input_params : PipelineCPInput
        Pipeline design parameters.
    anode_output_A : float
        Current output per anode [A] (default 0.5 A).
    assumed_potential_V_CSE : float
        Assumed/measured protection potential [V vs CSE].

    Returns
    -------
    PipelineDesignResult
        Complete pipeline CP design result.
    """
    # Current demand
    i_demand = calculate_pipeline_current_demand(input_params)

    # Surface area
    total_area = math.pi * input_params.outer_diameter_m * input_params.length_m
    effective_bare = total_area * input_params.coating_breakdown_factor

    # Soil correction
    k_soil = soil_resistivity_correction(input_params.soil_resistivity_ohm_m)

    # Anode spacing
    spacing, n_anodes = calculate_anode_spacing(
        pipeline_length_m=input_params.length_m,
        total_current_demand_A=i_demand,
        anode_output_A=anode_output_A,
    )

    # Determine environment type for criteria check
    env_str = "aerobic"  # default
    if input_params.environment in (
        PipelineEnvironment.BURIED_CLAY,
        PipelineEnvironment.HDD_CROSSING,
    ):
        env_str = "anaerobic"

    criteria = check_potential_criteria(
        measured_potential_V_CSE=assumed_potential_V_CSE,
        environment=env_str,
    )

    return PipelineDesignResult(
        current_demand_A=round(i_demand, 4),
        total_surface_area_m2=round(total_area, 2),
        effective_bare_area_m2=round(effective_bare, 4),
        number_of_anodes=n_anodes,
        anode_spacing_m=round(spacing, 2),
        soil_resistivity_correction_factor=round(k_soil, 4),
        protection_criteria=criteria,
        design_life_years=input_params.design_life_years,
        required_charge_Ah=(
            i_demand * kernel.HOURS_PER_YEAR * input_params.design_life_years
        ),
        design_life_charge_check="NOT_EVALUATED",
    )
