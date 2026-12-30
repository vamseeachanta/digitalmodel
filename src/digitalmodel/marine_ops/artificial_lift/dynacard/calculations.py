# ABOUTME: Core dynacard calculations: CPIP, Pump Fillage, and Theoretical Production.
# ABOUTME: Ported from an operator's well-management system, with Pydantic models.

import numpy as np
from digitalmodel.common import validate
from digitalmodel.marine_ops._checks import finite, non_negative, positive
from typing import Optional, Tuple
from .models import (
    DynacardAnalysisContext, CardData, AnalysisResults,
    FluidLoadAnalysis, CPIPAnalysis, PumpFillageAnalysis, ProductionAnalysis
)
from .comparison import canonicalize_card_direction
from .corners import calculate_corners, get_corner_loads


# =============================================================================
# FLUID LOAD CALCULATION
# =============================================================================

def _cyclic_phase(load: np.ndarray, start: int, stop: int) -> np.ndarray:
    """Return load samples in forward traversal, excluding the stop corner."""
    count = (stop - start) % len(load)
    if count == 0:
        raise ValueError("fluid load requires distinct corner phases")
    indices = (start + np.arange(count)) % len(load)
    return load[indices]


def _card_arrays(card: CardData):
    position = np.asarray(card.position, dtype=float)
    load = np.asarray(card.load, dtype=float)
    if (not position.size or position.shape != load.shape
            or not np.isfinite(position).all() or not np.isfinite(load).all()):
        raise ValueError("card requires equal nonempty finite position and load traces")
    return position, load


def calculate_fluid_load(
    downhole_card: CardData,
    method: str = 'avg'
) -> FluidLoadAnalysis:
    """
    Calculate the fluid load (F_0) from downhole card.

    Fluid load is the difference between upstroke load and downstroke load
    after the traveling valve opens.

    Args:
        downhole_card: Downhole dynamometer card data
        method: Calculation method - 'avg', 'med', or '2pt'

    Returns:
        FluidLoadAnalysis with upstroke, downstroke, and fluid load
    """
    position, load = _card_arrays(downhole_card)
    position, load, _ = canonicalize_card_direction(
        position, load, clockwise=True
    )

    canonical_card = CardData(position=position.tolist(), load=load.tolist())
    corners, _ = calculate_corners(canonical_card)
    if len(set(corners)) < 4:
        raise ValueError("fluid load requires distinct corner phases")

    if method == '2pt':
        # Use corner loads directly
        upstroke_load = load[corners[2]]  # Top right
        downstroke_load = load[corners[0]]  # Bottom left
    elif method == 'avg':
        # Average loads in each region
        upstroke_load = np.mean(_cyclic_phase(load, corners[1], corners[2]))
        downstroke_load = np.mean(_cyclic_phase(load, corners[3], corners[0]))
    elif method == 'med':
        # Median loads in each region
        upstroke_load = np.median(_cyclic_phase(load, corners[1], corners[2]))
        downstroke_load = np.median(_cyclic_phase(load, corners[3], corners[0]))
    else:
        raise ValueError(f"Unknown method: {method}")

    fluid_load = upstroke_load - downstroke_load

    return FluidLoadAnalysis(
        fluid_load=float(fluid_load),
        upstroke_load=float(upstroke_load),
        downstroke_load=float(downstroke_load)
    )


# =============================================================================
# PUMP FILLAGE CALCULATION
# =============================================================================

def calculate_max_plunger_travel(downhole_card: CardData) -> float:
    """
    Calculate gross downhole stroke (maximum plunger travel).

    Args:
        downhole_card: Downhole dynamometer card data

    Returns:
        Gross stroke in inches
    """
    position, _ = _card_arrays(downhole_card)
    return float(np.max(position) - np.min(position))


def calculate_effective_plunger_travel(downhole_card: CardData) -> Tuple[float, int]:
    """
    Calculate effective (net) plunger travel.

    The net stroke is determined by the bottom right corner,
    which represents where the traveling valve opens.

    Args:
        downhole_card: Downhole dynamometer card data

    Returns:
        (net_stroke, br_corner_idx): Net stroke in inches and corner index
    """
    position, load = _card_arrays(downhole_card)
    if np.ptp(load) == 0:
        raise ValueError("fillage requires a nonzero load span")
    corners, _ = calculate_corners(downhole_card)
    if np.ptp(position) > 0 and len(set(corners)) < 4:
        raise ValueError("fillage requires distinct corner phases")
    br_idx = corners[3]  # Bottom right corner

    # Net stroke is position at BR corner relative to minimum
    min_pos = np.min(position)
    net_stroke = position[br_idx] - min_pos

    return float(net_stroke), br_idx


def calculate_pump_fillage(
    downhole_card: CardData
) -> PumpFillageAnalysis:
    """
    Calculate pump fillage percentage.

    Fillage = (Net Stroke / Gross Stroke) * 100

    This represents the percentage of the pump barrel that fills with fluid
    each stroke. Low fillage indicates fluid pound or gas interference.

    Args:
        downhole_card: Downhole dynamometer card data

    Returns:
        PumpFillageAnalysis with gross, net stroke and fillage percentage
    """
    gross_stroke = calculate_max_plunger_travel(downhole_card)
    net_stroke, br_idx = calculate_effective_plunger_travel(downhole_card)

    # Calculate fillage percentage
    if gross_stroke > 0:
        fillage = (net_stroke / gross_stroke) * 100.0
    else:
        fillage = 0.0

    # Clamp to valid range
    fillage = max(0.0, min(100.0, fillage))

    corners, _ = calculate_corners(downhole_card)

    return PumpFillageAnalysis(
        gross_stroke=float(gross_stroke),
        net_stroke=float(net_stroke),
        fillage=float(fillage),
        corners=corners
    )


# =============================================================================
# CPIP (CALCULATED PUMP INTAKE PRESSURE)
# =============================================================================

def calculate_tubing_gradient(
    oil_api: float = 35.0,
    water_sg: float = 1.03,
    water_cut: float = 50.0
) -> Tuple[float, float]:
    """
    Calculate tubing gradient and fluid density.

    TG = 0.433 * SG_w * WC + 0.433 * SG_o * (1 - WC)

    Args:
        oil_api: Oil API gravity
        water_sg: Water specific gravity
        water_cut: Water cut percentage

    Returns:
        (tubing_gradient, fluid_density): psi/ft and lbs/ft^3
    """
    # Calculate oil specific gravity from API
    finite(oil_api=oil_api)
    if oil_api <= -131.5:
        raise ValueError(f"oil_api must be > -131.5, got {oil_api}")
    positive(water_sg=water_sg)
    non_negative(water_cut=water_cut)
    if water_cut > 100.0:
        raise ValueError(f"water_cut must be in [0, 100] percent, got {water_cut}")
    oil_sg = 141.5 / (oil_api + 131.5)

    # Water cut as fraction
    wc = water_cut / 100.0

    # Mixed fluid specific gravity
    mixed_sg = water_sg * wc + oil_sg * (1.0 - wc)

    # Tubing gradient (psi/ft) = 0.433 * SG
    tubing_gradient = 0.433 * mixed_sg

    # Fluid density (lbs/ft^3) = SG * 62.4
    fluid_density = mixed_sg * 62.4

    return tubing_gradient, fluid_density


def _cpip_density_basis(ctx: DynacardAnalysisContext) -> Tuple[float, float, str]:
    """Select calculation input provenance, not measurement provenance."""
    if "fluid_density" in ctx.model_fields_set:
        density = ctx.fluid_density
        if not np.isfinite(density) or density <= 0:
            raise ValueError("fluid_density must be finite and positive for CPIP")
        return density, density / 144.0, "context"
    test = ctx.well_test
    water_cut, source = 50.0, "assumed_50pct_mixture"
    if test is not None:
        if "water_cut" in test.model_fields_set:
            water_cut, source = test.water_cut, "well_test_mixture"
        elif {"oil_rate", "water_rate"} <= test.model_fields_set:
            non_negative(oil_rate=test.oil_rate, water_rate=test.water_rate)
            total = test.oil_rate + test.water_rate
            if total > 0:
                water_cut, source = 100 * test.water_rate / total, "well_test_mixture"
    gradient, density = calculate_tubing_gradient(water_cut=water_cut)
    return density, gradient, source


def calculate_cpip(
    ctx: DynacardAnalysisContext,
    downhole_card: CardData,
    base_load_ref: float = 0.0
) -> CPIPAnalysis:
    """
    Calculate Pump Intake Pressure (PIP) and Pump Discharge Pressure (PDP).

    PDP = Tubing Pressure + Fluid Density * g * Pump Depth
    PIP = PDP - Fluid Load / Pump Area

    Args:
        ctx: Analysis context with well parameters
        downhole_card: Downhole dynamometer card data
        base_load_ref: Reference base load for calibration

    Returns:
        CPIPAnalysis with signed PIP, PDP, density basis and pressure status
    """
    fluid_density, tubing_gradient, density_source = _cpip_density_basis(ctx)
    # Get tubing pressure from input parameters
    if ctx.input_params is not None and "tubing_pressure" in ctx.input_params.model_fields_set:
        tubing_pressure = ctx.input_params.tubing_pressure
    else:
        tubing_pressure = 100.0  # Default psi

    # Get pump depth and area
    pump_depth = ctx.pump.depth  # feet
    positive(diameter=ctx.pump.diameter)
    non_negative(pump_depth=pump_depth)
    finite(tubing_pressure=tubing_pressure)
    pump_area = ctx.pump_area  # sq inches

    # Calculate fluid load from downhole card
    fluid_load_analysis = calculate_fluid_load(downhole_card, method='avg')
    fluid_load = fluid_load_analysis.fluid_load

    # Calculate Pump Discharge Pressure
    # PDP = THP + TG * h_pump (tubing head pressure + gradient * depth)
    pdp = tubing_pressure + tubing_gradient * pump_depth

    # Calculate Pump Intake Pressure
    # PIP = PDP - F_0 / A_pump
    pip = pdp - (fluid_load / pump_area)
    if not np.isfinite(pdp) or not np.isfinite(pip):
        raise ValueError("Pump discharge and intake pressures must be finite")
    pressure_status = "negative_calculated_pressure" if pip < 0 else "calculated"
    warnings = []
    if pip < 0:
        warnings.append(
            "Negative calculated pressure: physical intake pressure is not established."
        )

    return CPIPAnalysis(
        pump_intake_pressure=float(pip),
        pump_discharge_pressure=float(pdp),
        fluid_density=float(fluid_density),
        tubing_gradient=float(tubing_gradient),
        density_source=density_source,
        pressure_status=pressure_status,
        warnings=warnings,
    )


# =============================================================================
# THEORETICAL PRODUCTION
# =============================================================================

def calculate_theoretical_production(
    ctx: DynacardAnalysisContext,
    fillage_analysis: PumpFillageAnalysis
) -> ProductionAnalysis:
    """
    Calculate theoretical production from pump displacement.

    Gross Displacement (BPD) = π/4 * D² * Stroke * SPM * 1440 / 9702
    Net Displacement = Gross * Fillage
    Theoretical Production = Net * Runtime / 24

    Args:
        ctx: Finite real measurements with positive pump diameter (in) and
            speed (strokes/min), nonnegative liquid rates (BPD), efficiency
            in [0, 1] and recorded runtime in [0, 24] hours.
        fillage_analysis: Finite nonnegative stroke (in) and fillage in [0, 100] %.

    Returns:
        ProductionAnalysis with gross, net displacement and production
    """
    d_pump = validate.positive("diameter", ctx.pump.diameter)
    spm = validate.positive("spm", ctx.spm)
    stroke = validate.non_negative("gross_stroke", fillage_analysis.gross_stroke)
    fillage = validate.in_range("fillage", fillage_analysis.fillage, 0, 100)
    efficiency = validate.in_range("efficiency", ctx.pump.efficiency, 0, 1)

    # Conversion factor: 1 barrel = 9702 cubic inches
    # Minutes per day = 1440

    # Gross pump displacement (BPD)
    pump_area = np.pi * (d_pump ** 2) / 4.0
    gross_displacement = pump_area * stroke * spm * 1440.0 / 9702.0

    # Net displacement accounting for fillage
    fillage_fraction = fillage / 100.0
    net_displacement = gross_displacement * fillage_fraction

    # Runtime (hours) -- prefer the value recorded WITH the card.
    #
    # This priority used to be reversed, and it was the largest single error
    # term measured against public production records (dm#1899). A well test's
    # runtime can predate the card by months: one well used 9.12 h from a
    # January test for an April card whose own runtime was 5.28 h, which alone
    # inflated production by ~68%. Correcting the order took that card from
    # +65.5% to -4.2% against the state's filed volumes.
    #
    # A well that cycles but is assumed to run 24 h is overstated by exactly
    # its duty factor. That assumption is reported on the result rather than
    # made silently -- see ProductionAnalysis.runtime_source.
    runtime, runtime_source = 24.0, "assumed_24h"
    for record, source in ((ctx.input_params, "card"), (ctx.well_test, "well_test")):
        if record is not None and "runtime" in record.model_fields_set:
            hours = validate.in_range("runtime", record.runtime, 0, 24)
            if hours:
                runtime, runtime_source = hours, source
                break

    # Theoretical production (BPD) adjusted for runtime
    runtime_fraction = runtime / 24.0
    theoretical_production = net_displacement * runtime_fraction

    # Pump efficiency (compare to well test if available)
    test = ctx.well_test
    if test is not None and {"oil_rate", "water_rate"} & test.model_fields_set:
        oil = validate.non_negative("oil_rate", test.oil_rate)
        water = validate.non_negative("water_rate", test.water_rate)
        efficiency = (oil + water) / theoretical_production if theoretical_production > 0 else 0.0

    return ProductionAnalysis(
        gross_displacement=float(gross_displacement),
        net_displacement=float(net_displacement),
        theoretical_production=float(theoretical_production),
        pump_efficiency=efficiency * 100.0,
        runtime_hours=float(runtime),
        runtime_source=runtime_source,
    )


# =============================================================================
# COMBINED ANALYSIS
# =============================================================================

def run_p1_calculations(
    ctx: DynacardAnalysisContext,
    downhole_card: CardData
) -> dict:
    """
    Run all P1 (priority 1) calculations.

    Returns dict with:
        - fluid_load: FluidLoadAnalysis
        - fillage: PumpFillageAnalysis
        - cpip: CPIPAnalysis
        - production: ProductionAnalysis
    """
    # Calculate fluid load
    fluid_load = calculate_fluid_load(downhole_card, method='avg')

    # Calculate pump fillage
    fillage = calculate_pump_fillage(downhole_card)

    # Calculate CPIP
    cpip = calculate_cpip(ctx, downhole_card)

    # Calculate theoretical production
    production = calculate_theoretical_production(ctx, fillage)

    return {
        'fluid_load': fluid_load,
        'fillage': fillage,
        'cpip': cpip,
        'production': production
    }
