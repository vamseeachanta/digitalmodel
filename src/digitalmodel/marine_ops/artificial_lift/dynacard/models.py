# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Pydantic data models for dynacard analysis.
# ABOUTME: Includes surface card, rod string, pump, and analysis result structures.

from functools import partial
from typing import Annotated, Any, ClassVar, Dict, List, Literal, Optional

import numpy as np
from pydantic import (
    BaseModel, BeforeValidator, Field, SerializerFunctionWrapHandler, model_serializer,
)

from digitalmodel.common import validate
from .constants import (
    STEEL_YOUNGS_MODULUS_PSI,
    STEEL_DENSITY_LB_PER_FT3,
    WAVE_SPEED_FT_PER_S,
    DEFAULT_FLUID_DENSITY_LB_PER_FT3,
    DEFAULT_MINIMUM_TENSILE_STRENGTH_PSI,
    GRAVITATIONAL_ACCELERATION_SI,
    DENSITY_OF_WATER_SI_KG_PER_M3,
    DENSITY_OF_STEEL_SI_KG_PER_M3,
    DEFAULT_PRIME_MOVER_EFFICIENCY,
    DEFAULT_PUMPING_UNIT_EFFICIENCY,
    DEFAULT_PUMP_EFFICIENCY,
    DEFAULT_FD_NUM_NODES,
    SQUARE_FEET_TO_SQUARE_INCHES,
)


class CardData(BaseModel):
    """Raw position and load data for a dynamometer card."""
    position: List[float]
    load: List[float]
    timestamp: Optional[str] = None

    class Config:
        """Pydantic configuration for CardData."""
        arbitrary_types_allowed = True


class RodSection(BaseModel):
    """Properties for a single section of the sucker rod string.

    Wave speed is independently prescribed; consistency with modulus and mass
    density is not enforced. The default bare-material density and wave speed
    do not imply the same dynamic mass. Both solver adapters use supplied
    weight_per_foot to derive coupling-inclusive density for static weight;
    the coupled transfer still uses the prescribed speed for dynamic response.

    Weight is derived only during construction when weight_per_foot is zero.
    Assignment and model_copy(update=...) retain the stored dry line weight;
    changing diameter or density does not recalculate it. To request bare-body
    derivation again, pass updated values with weight_per_foot=0 to RodSection
    or model_validate. Supply a new measured weight to retain coupling mass.
    """
    diameter: float  # inches
    length: float  # feet
    count: int = 1
    modulus_of_elasticity: float = STEEL_YOUNGS_MODULUS_PSI
    density: float = STEEL_DENSITY_LB_PER_FT3
    speed_of_sound: float = WAVE_SPEED_FT_PER_S
    damping_factor: float = 0.0
    weight_per_foot: float = 0.0  # lbs/ft - calculated if not provided
    minimum_tensile: float = DEFAULT_MINIMUM_TENSILE_STRENGTH_PSI
    grade: str = "KD"
    manufacturer: str = "Generic"

    def model_post_init(self, __context: Any) -> None:
        """Derive bare-body dry line weight once, when zero is supplied."""
        if self.weight_per_foot == 0.0:
            # Steel weight: pi * r^2 * density / 144 (convert sq in to sq ft)
            r_in = self.diameter / 2.0
            self.weight_per_foot = np.pi * (r_in ** 2) * self.density / SQUARE_FEET_TO_SQUARE_INCHES


def effective_density_lb_ft3(section: RodSection) -> float:
    """Return dry line weight divided by nominal rod-body area, in lb/ft³.

    With A=pi*d²/4 in², density=weight_per_foot*144/A. Supplied coupling
    weight is included in this effective density; coupling displaced volume
    is not represented. See gibbs-transfer.md, Equations and source.
    Non-finite or nonpositive weight and diameter are rejected.
    """
    values = [section.weight_per_foot, section.diameter]
    if not np.all(np.isfinite(values)) or min(values) <= 0:
        raise ValueError("density conversion requires finite positive weight and diameter")
    try:
        density = section.weight_per_foot * 576.0 / (np.pi * section.diameter ** 2)
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("density conversion requires finite positive effective density") from exc
    if not np.isfinite(density) or density <= 0:
        raise ValueError("density conversion requires finite positive effective density")
    return density


# Validate before float conversion loses the distinction between booleans and numbers.
_Finite = Annotated[float, BeforeValidator(partial(validate.finite, "measurement"))]
_Rate = Annotated[float, BeforeValidator(partial(validate.non_negative, "rate"))]
_Hours = Annotated[float, BeforeValidator(partial(validate.in_range, "runtime", low=0, high=24))]


class PumpProperties(BaseModel):
    """Downhole pump specifications."""
    diameter: _Finite  # inches
    depth: float  # feet (pump setting depth)
    efficiency: _Finite = DEFAULT_PUMP_EFFICIENCY


class SurfaceUnit(BaseModel):
    """Pumping unit surface equipment specifications."""
    manufacturer: str = "Generic"
    unit_type: str = "Conventional"
    stroke_length: float = 0.0  # inches
    gear_box_rating: float = 0.0  # in-lbs
    structural_imbalance: float = 0.0
    counterbalance_moment: float = 0.0
    geometry: str = "C. Clockwise"  # Clockwise or C. Clockwise
    dimensional_a: float = 0.0
    dimensional_c: float = 0.0
    dimensional_i: float = 0.0
    dimensional_k: float = 0.0
    dimensional_p: float = 0.0
    radius: float = 0.0
    phase_angle: float = 0.0  # tau - degrees
    beam_rating: float = 0.0  # structure rating in lbs
    max_stroke_length: float = 0.0  # inches


class _MeasurementRecord(BaseModel):
    """Keep numeric defaults available in memory without reporting them as measurements."""

    _measurements: ClassVar[frozenset[str]]

    @model_serializer(mode="wrap")
    def _serialize_measurements(self, handler: SerializerFunctionWrapHandler):
        """Omit only unset measurements from the Pydantic dict or JSON payload."""
        data = handler(self)
        for name in self._measurements - self.model_fields_set:
            data.pop(name, None)
        return data


class WellTestData(_MeasurementRecord):
    """Well test production data."""
    _measurements = frozenset({"oil_rate", "water_rate", "gas_rate", "water_cut", "runtime"})
    oil_rate: _Rate = 0.0  # BPD
    water_rate: _Rate = 0.0  # BPD
    gas_rate: _Rate = 0.0  # MCF/D
    water_cut: Annotated[
        float, BeforeValidator(partial(validate.in_range, "water_cut", low=0, high=100))
    ] = 0.0  # percent
    runtime: _Hours = 24.0  # hours
    test_date: Optional[str] = None


class SurveyData(BaseModel):
    """Well survey/trajectory data."""
    measured_depth: List[float] = []
    inclination: List[float] = []
    azimuth: List[float] = []


class MotorProperties(BaseModel):
    """
    Rod pump prime mover specifications.

    ``prime_mover_type`` states what actually drives the unit. NEMA design
    codes classify ELECTRIC INDUCTION MOTORS only; slip (and therefore the API
    RP 11L cyclic load factor) is undefined for an engine-driven unit, so the
    driver type must be known before an F_CL is applied. Leave it empty when
    the driver is unknown - the power calculation will then decline to apply an
    electric-motor factor rather than assume one.
    """
    model: str = ""  # Motor model (e.g., "NEMA B", "NEMA D")
    prime_mover_type: str = ""  # "electric" | "gas_engine" | "" (unknown)
    horsepower: float = 0.0  # Rated horsepower
    voltage: float = 0.0  # Operating voltage
    manufacturer: str = ""


class CalculationParameters(BaseModel):
    """Solver configuration parameters."""
    acceleration_due_to_gravity: float = GRAVITATIONAL_ACCELERATION_SI  # m/s^2 (SI) or 32.174 ft/s^2
    density_of_water: float = DENSITY_OF_WATER_SI_KG_PER_M3  # kg/m^3 or 62.4 lbs/ft^3
    density_of_steel: float = DENSITY_OF_STEEL_SI_KG_PER_M3  # kg/m^3 or 490 lbs/ft^3
    coulomb_friction_coefficient: float = 0.0
    num_finite_difference_nodes: int = DEFAULT_FD_NUM_NODES
    # One cycle for the single undamped finite-difference rod only.
    fd_sampling: Literal["endpoint_exclusive", "endpoint_inclusive"] = "endpoint_exclusive"
    remove_jump_value: bool = True
    use_si_units: bool = False  # False = oilfield units
    efficiency_prime_mover: float = DEFAULT_PRIME_MOVER_EFFICIENCY
    efficiency_pumping_unit: float = DEFAULT_PUMPING_UNIT_EFFICIENCY


class InputParameters(_MeasurementRecord):
    """Well operating parameters."""
    _measurements = frozenset({"tubing_pressure", "runtime"})
    strokes_per_minute: _Finite
    tubing_pressure: _Finite = 0.0  # psi
    runtime: _Hours = 24.0  # hours
    load_max_sp: Optional[float] = None
    load_min_sp: Optional[float] = None
    fluid_density: Optional[float] = None  # lbs/ft^3
    casing_pressure: Optional[float] = None  # psi
    # Load analysis parameters
    stroke_load_peak: Optional[float] = None  # actual peak load (lbs)
    normal_peak_load: Optional[float] = None  # expected peak load (lbs)
    stroke_load_min: Optional[float] = None  # actual min load (lbs)
    normal_min_load: Optional[float] = None  # expected min load (lbs)
    # Lift capacity parameters
    spm_24hr_avg: Optional[float] = None  # 24-hour average SPM
    assumed_pump_efficiency: float = DEFAULT_PUMP_EFFICIENCY  # for lift capacity calc


class DynacardAnalysisContext(_MeasurementRecord):
    """Complete context for a single well analysis."""
    _measurements = frozenset({"fluid_density", "runtime"})
    api14: str
    surface_card: CardData
    rod_string: List[RodSection]
    pump: PumpProperties
    surface_unit: SurfaceUnit = Field(default_factory=SurfaceUnit)
    motor: MotorProperties = Field(default_factory=MotorProperties)
    spm: _Finite  # strokes per minute
    fluid_density: _Finite = DEFAULT_FLUID_DENSITY_LB_PER_FT3  # lbs/ft^3
    runtime: _Hours = 24.0  # hours per day
    well_test: Optional[WellTestData] = None
    survey: Optional[SurveyData] = None
    input_params: Optional[InputParameters] = None
    calc_params: CalculationParameters = Field(default_factory=CalculationParameters)

    class Config:
        """Pydantic configuration for DynacardAnalysisContext."""
        arbitrary_types_allowed = True

    @property
    def rod_length(self) -> float:
        """Total rod string length in feet."""
        return sum(s.length for s in self.rod_string)

    @property
    def rod_weight(self) -> float:
        """Total rod string weight in lbs."""
        return sum(s.weight_per_foot * s.length for s in self.rod_string)

    @property
    def pump_area(self) -> float:
        """Pump cross-sectional area in square inches."""
        return np.pi * (self.pump.diameter ** 2) / 4.0


class FluidLoadAnalysis(BaseModel):
    """Results from fluid load calculation."""
    fluid_load: float = 0.0  # lbs
    upstroke_load: float = 0.0  # lbs
    downstroke_load: float = 0.0  # lbs


class CPIPAnalysis(BaseModel):
    """Calculated pressures; status does not establish field qualification.

    Negative intake values are retained for diagnosis, without asserting an
    absolute-pressure basis. Density source records the selected calculation
    input, not whether it was measured. Older/manual results are unestablished.
    """
    pump_intake_pressure: float = 0.0  # psi
    pump_discharge_pressure: float = 0.0  # psi
    fluid_density: float = 0.0  # lbs/ft^3
    tubing_gradient: float = 0.0  # psi/ft
    density_source: Literal[
        "unestablished", "context", "well_test_mixture", "assumed_50pct_mixture"
    ] = "unestablished"
    pressure_status: Literal[
        "unestablished", "calculated", "negative_calculated_pressure"
    ] = "unestablished"
    warnings: List[str] = Field(default_factory=list)


class PumpFillageAnalysis(BaseModel):
    """Results from pump fillage analysis."""
    gross_stroke: _Finite = 0.0  # inches (max plunger travel)
    net_stroke: float = 0.0  # inches (effective plunger travel)
    fillage: _Finite = 0.0  # percent
    corners: List[int] = []  # corner indices


class ProductionAnalysis(BaseModel):
    """Results from theoretical production calculation."""
    gross_displacement: float = 0.0  # BPD
    net_displacement: float = 0.0  # BPD
    theoretical_production: float = 0.0  # BPD
    pump_efficiency: float = 0.0  # percent

    #: Runtime used, and where it came from: ``"card"`` (recorded with the
    #: card, preferred), ``"well_test"`` (may predate the card by months), or
    #: ``"assumed_24h"``.
    #:
    #: Production scales linearly with this, so which source was used matters
    #: as much as the value. A stale well-test runtime silently outranking the
    #: card's own was the largest single error term measured against public
    #: production records (dm#1899). The assumption is now reported rather
    #: than inferred by the reader: ``"assumed_24h"`` overstates any cycling
    #: well by exactly its duty factor.
    runtime_hours: float = 24.0
    runtime_source: str = "assumed_24h"


class TorqueStatistics(BaseModel):
    """Min/max torque statistics in M-in-lbs (thousands of inch-pounds)."""
    max_torque: float = 0.0
    min_torque: float = 0.0
    abs_max_torque: float = 0.0


class GearBoxLoadingAnalysis(BaseModel):
    """Results from gear box torque analysis per API 11E."""
    actual_torque: TorqueStatistics = Field(default_factory=TorqueStatistics)
    balanced_torque: TorqueStatistics = Field(default_factory=TorqueStatistics)
    actual_to_rated_percent: TorqueStatistics = Field(default_factory=TorqueStatistics)
    balanced_to_rated_percent: TorqueStatistics = Field(default_factory=TorqueStatistics)
    gear_box_rating: float = 0.0  # M-in-lbs
    actual_counterbalance_moment: float = 0.0  # M-in-lbs
    optimal_counterbalance_moment: float = 0.0  # M-in-lbs
    counterbalance_status: str = "not_calculated"  # converged/unconverged/not_calculated
    crank_angle: List[float] = []  # degrees
    actual_torque_curve: List[float] = []  # M-in-lbs at each sample
    balanced_torque_curve: List[float] = []  # M-in-lbs at each sample
    torque_factor: List[float] = []  # dimensionless


class PowerConsumptionAnalysis(BaseModel):
    """Power results; None means no calculation completed, not zero power."""
    card_area: Optional[float] = None  # ft-lbs (work per stroke)
    polished_rod_horsepower: Optional[float] = None  # HP
    prime_mover_horsepower: Optional[float] = None  # HP
    power_consumption_kw: Optional[float] = None  # kW
    daily_energy_consumption: Optional[float] = None  # kWh
    motor_design: str = "Others"  # "Mark II" or "Others" (pumping unit class)
    # Prime mover provenance. "electric" | "gas_engine" | "unspecified" | ...
    prime_mover_type: str = "unspecified"
    nema_code: str = ""  # "NEMA B"/"NEMA D"; "" when the driver is not electric
    # F_CL is None whenever it was NOT applied (non-electric or unknown driver).
    # It is never 0.0 - a zero factor would read as a real, applied value.
    cyclic_load_factor: Optional[float] = None  # F_CL
    cyclic_load_factor_applied: bool = False
    # Runtime provenance for daily_energy_consumption.
    runtime_hours: float = 0.0  # hours/day actually used
    runtime_source: str = ""  # "context" | "well_test" | "assumed_default_24h"
    # Assumptions the caller must see before trusting the numbers above.
    # NOT named `warning_message`: BaseCalculator._set_error dispatches on that
    # name and would hijack this result's legacy error channel (motor_design).
    warnings: List[str] = []


class LiftCapacityAnalysis(BaseModel):
    """Results from lift capacity calculation."""
    lift_capacity: float = 0.0  # BPD - maximum fluid lifting capability
    plunger_diameter: float = 0.0  # inches
    stroke_length: float = 0.0  # inches - downhole effective stroke
    spm_24hr_avg: float = 0.0  # strokes per minute (24-hour average)
    assumed_efficiency: float = 1.0  # pump efficiency factor


class LoadRatioAnalysis(BaseModel):
    """Results from load ratio analysis."""
    peak_load_ratio: float = 0.0  # actual peak / normal peak
    low_load_ratio: float = 0.0  # actual min / normal min
    actual_peak_load: float = 0.0  # lbs
    normal_peak_load: float = 0.0  # lbs
    actual_min_load: float = 0.0  # lbs
    normal_min_load: float = 0.0  # lbs


class CardGeometryAnalysis(BaseModel):
    """Results from card geometry analysis."""
    area: float = 0.0  # in-lbs (position*load units)
    # Null compatibility field: mixing inches and pounds cannot define a
    # physical length and must not be interpreted as one. Use
    # position_path_length / load_path_length (dimensionally meaningful) or
    # normalized_perimeter (dimensionless shape complexity) instead.
    perimeter: None = Field(
        default=None,
        deprecated=(
            "perimeter mixes inches and pounds and is not a physical length; "
            "use position_path_length, load_path_length or normalized_perimeter"
        ),
    )
    # Frozen arbitrary feature for the existing classifier; never a length.
    # Excluded from serialized engineering results. See issue #1864.
    legacy_perimeter_feature: Optional[float] = Field(
        default=None, exclude=True, repr=False
    )
    # Dimensionally meaningful replacements for `perimeter`
    position_path_length: float = 0.0  # inches - total polished-rod travel per cycle
    load_path_length: float = 0.0  # lbs - total load excursion per cycle
    # Dimensionless shape complexity: perimeter of the card after each axis is
    # scaled by its own range. Equals 4.0 for any rectangle, larger for
    # wigglier cards. Scale- and unit-free.
    normalized_perimeter: float = 0.0
    position_range: float = 0.0  # inches (max - min position)
    load_range: float = 0.0  # lbs (max - min load)
    # Area-weighted polygon centroid. None when the card encloses no area
    # (degenerate/collinear points), where the centroid is undefined.
    centroid_position: Optional[float] = None  # inches
    centroid_load: Optional[float] = None  # lbs
    # Zoned area analysis (quadrant distribution). True sub-areas of the card
    # polygon clipped to each quadrant - empty when the card encloses no area.
    zone_areas: List[float] = []  # [bottom_left, bottom_right, top_left, top_right]
    zone_area_fractions: List[float] = []  # normalized to total area


class RodBucklingAnalysis(BaseModel):
    """Results from rod buckling analysis.

    Every field defaults to None meaning "not computed". A populated value is
    always a genuinely evaluated result; 0.0 means "evaluated and zero".
    """
    # Buckling detection flags. None when the critical-load thresholds could
    # not be computed (see sinusoidal_critical_load), so no verdict is possible.
    sinusoidal_buckling_detected: Optional[bool] = None
    helical_buckling_detected: Optional[bool] = None
    # Neutral point (transition from tension to compression).
    # Always None from card-based analysis: a dynamometer card is indexed by
    # stroke phase, not by measured depth, so no neutral-point DEPTH can be
    # derived from it. Requires a depth-resolved axial load profile
    # (wave-equation solution or downhole gauge survey).
    neutral_point_depth: Optional[float] = None  # feet from surface
    neutral_point_fraction: Optional[float] = None  # fraction of rod string length
    # Buckling severity metrics
    max_compressive_load: Optional[float] = None  # lbs (magnitude, >= 0)
    # Depth-resolved quantities: None for the same reason as neutral_point_depth.
    compression_depth_start: Optional[float] = None  # feet where compression begins
    compression_length: Optional[float] = None  # feet of rod in compression
    # Critical buckling loads (Paslay-Dawson). None unless hole inclination and
    # rod/tubing radial clearance are supplied - the formula requires both.
    sinusoidal_critical_load: Optional[float] = None  # lbs
    helical_critical_load: Optional[float] = None  # lbs
    # Buckling tendency (effective axial load considering buoyancy)
    min_buckling_tendency: Optional[float] = None  # lbs (most compressive)
    max_buckling_tendency: Optional[float] = None  # lbs (most tensile)
    # Analysis metadata - explicitly assigned by the calculator, never a default
    analysis_method: Optional[str] = None
    warning_message: str = ""


class TorqueBalanceAnalysis(BaseModel):
    """Results from torque balance optimization analysis."""
    # Analytical counterbalance estimate
    estimated_optimal_moment: float = 0.0  # M-in-lbs (analytical estimate)
    actual_counterbalance_moment: float = 0.0  # M-in-lbs (current setting)
    # Objective function values
    objective_at_actual: float = 0.0  # |max_up - max_down| at actual M
    objective_at_optimal: float = 0.0  # |max_up - max_down| at optimal M
    # Peak torque values
    upstroke_peak_torque: float = 0.0  # M-in-lbs (max torque on upstroke)
    downstroke_peak_torque: float = 0.0  # M-in-lbs (max torque on downstroke)
    peak_torque_difference: float = 0.0  # |upstroke - downstroke|
    # Geometry parameters computed
    stroke_transition_index: int = 0  # index where upstroke ends
    rotation_direction: int = 1  # +1 CW, -1 CCW
    # Analysis metadata
    analysis_method: str = "analytical"  # "analytical" or "iterative"
    warning_message: str = ""


class IdealCardAnalysis(BaseModel):
    """Results from ideal/reference card generation."""
    # Ideal surface card
    ideal_surface_position: List[float] = []  # inches
    ideal_surface_load: List[float] = []  # lbs
    # Ideal pump/downhole card
    ideal_pump_position: List[float] = []  # inches
    ideal_pump_load: List[float] = []  # lbs
    # Card metrics - PUMP (downhole) domain. Fluid load only; no rod weight.
    # NOT comparable to a measured polished-rod load: see the surface-domain
    # scalars below for that.
    ideal_peak_load: float = 0.0  # lbs (pump card peak)
    ideal_min_load: float = 0.0  # lbs (pump card minimum)
    ideal_card_area: float = 0.0  # in-lbs (pump card work per cycle)
    # Card metrics - SURFACE (polished rod) domain. Buoyant rod weight + fluid
    # load; this is what a measured PPRL/MPRL should be compared against.
    ideal_surface_peak_load: float = 0.0  # lbs (polished rod peak)
    ideal_surface_min_load: float = 0.0  # lbs (polished rod minimum)
    ideal_surface_card_area: float = 0.0  # in-lbs (surface card work per cycle)
    # Domain-independent
    ideal_stroke_length: float = 0.0  # inches
    ideal_fluid_load: float = 0.0  # lbs
    # Deviation from measured card (surface domain). None = not computable.
    load_deviation_rms: Optional[float] = None  # lbs (branch-wise RMS difference)
    stroke_length_difference: Optional[float] = None  # inches (|measured - ideal| stroke)
    shape_similarity: Optional[float] = None  # [-1, 1], signed centered cosine
    # Frozen distance score for the existing classifier, excluded from reports.
    legacy_shape_feature: Optional[float] = Field(
        default=None, exclude=True, repr=False
    )
    # Simulation parameters
    fillage_assumed: float = 1.0  # 0-1 (pump fillage)
    num_time_points: int = 0  # number of simulation points
    # Analysis metadata
    generation_method: str = "simplified"  # "simplified" or "full_simulation"
    warning_message: str = ""


class DiagnosticResult(BaseModel):
    """Result from ML-based dynacard diagnostic classification."""
    classification: str = "NORMAL"
    confidence: float = 0.0
    differential: List[Dict[str, Any]] = []
    feature_importances: Optional[Dict[str, float]] = None
    model_version: str = "1.0"


class DownholeLoadBasis(BaseModel):
    """Executed Gibbs load basis; provenance does not establish field accuracy."""

    method: Literal["affine_surface_load", "coupled_frequency_domain"] = (
        "affine_surface_load"  # Preserve omitted defaults in older saved bases.
    )
    validation_status: Literal["NOT_EVALUATED"] = "NOT_EVALUATED"
    buoyant_rod_weight_lbf: float
    attenuation_factor: Optional[float] = None
    harmonic_count: Optional[int] = None
    closing_sample_dropped: bool = False
    limitations: str = (
        "Comparison only: load and displacement are propagated through the damped "
        "wave equation for a vertical rod string; deviation, Coulomb friction and "
        "damping calibration are not modelled; field diagnostic accuracy is not "
        "established."
    )

    def model_post_init(self, __context: Any) -> None:
        """Keep omitted legacy limitations from claiming coupled propagation."""
        if self.method == "affine_surface_load" and "limitations" not in self.model_fields_set:
            self.limitations = (
                "Comparison only: load is not propagated through the wave equation. "
                "Legacy buoyancy, attenuation, damping and stroke factors are unqualified; "
                "absolute load and load morphology are not validated. Derived fillage, "
                "pressure, production, buckling and diagnoses inherit this limitation."
            )


class AnalysisResults(BaseModel):
    """Output results from the dynacard analysis."""
    ctx: Optional[DynacardAnalysisContext] = None
    downhole_card: Optional[CardData] = None
    # Unsmoothed solver strain card for the raw-card-trained classifier.
    # downhole_card remains the existing smoothed calculation input.
    diagnostic_card: Optional[CardData] = None
    # None means provenance was not recorded, including older saved results.
    downhole_load_basis: Optional[DownholeLoadBasis] = None
    peak_polished_rod_load: float = 0.0
    minimum_polished_rod_load: float = 0.0

    # P1 Analysis Results
    fluid_load: Optional[FluidLoadAnalysis] = None
    cpip: Optional[CPIPAnalysis] = None
    fillage: Optional[PumpFillageAnalysis] = None
    production: Optional[ProductionAnalysis] = None

    # P2 Analysis Results
    gear_box: Optional[GearBoxLoadingAnalysis] = None
    power_consumption: Optional[PowerConsumptionAnalysis] = None

    # P3 Analysis Results
    lift_capacity: Optional[LiftCapacityAnalysis] = None
    load_ratios: Optional[LoadRatioAnalysis] = None

    # P4 Analysis Results
    card_geometry: Optional[CardGeometryAnalysis] = None

    # P5 Analysis Results
    rod_buckling: Optional[RodBucklingAnalysis] = None

    # P6 Analysis Results
    ideal_card: Optional[IdealCardAnalysis] = None

    # P7 Analysis Results
    torque_balance: Optional[TorqueBalanceAnalysis] = None

    # Legacy compatibility
    pump_fillage: float = 0.0

    #: Theoretical pump displacement in BPD, NOT a production estimate.
    #:
    #: It is gross displacement x fillage x runtime/24 at 100% volumetric
    #: efficiency: no slippage past the plunger, no valve leakage, and no
    #: formation volume factor -- and card-derived barrels are downhole
    #: barrels, while a sales or regulatory figure is stock-tank.
    #:
    #: Scored against public New Mexico OCD filings this reads +65% to +82%
    #: high, on a well whose runtime was unambiguous, implying real volumetric
    #: efficiency near 55% (dm#1899). The name is retained for compatibility
    #: with the field-health CSV schema; read it as displacement.
    inferred_production: float = 0.0
    buckling_detected: bool = False
    diagnostic_message: str = "Analysis not yet performed"

    # Result restrictions are serialized independently of diagnostic prose.
    solver_flags: List[str] = Field(default_factory=list)
    max_inclination_deg: Optional[float] = None

    # Solver metadata
    # Reporting metadata only -- set by the solver that ran
    # (solver_guards.annotate_results). One of "everitt_jennings", "gibbs",
    # "finite_difference"; "not_run" until a solver has run (#1870).
    solver_method: str = "not_run"

    class Config:
        """Pydantic configuration for AnalysisResults."""
        arbitrary_types_allowed = True
