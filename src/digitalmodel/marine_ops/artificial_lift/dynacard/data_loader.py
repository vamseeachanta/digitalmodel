# ABOUTME: Data loader for converting legacy JSON well card data to Pydantic models.
# ABOUTME: Supports loading from files and parsing raw JSON dictionaries.

import json
from pathlib import Path
from typing import Dict, Any, Optional, Union

from digitalmodel.common import validate

from .models import (
    DynacardAnalysisContext,
    CardData,
    RodSection,
    PumpProperties,
    SurfaceUnit,
    MotorProperties,
    SurveyData,
    WellTestData,
    InputParameters,
)


def _finite(value: Any) -> Optional[float]:
    """Return ``value`` as a finite float, or None if it is unusable."""
    if value is None or isinstance(value, bool):
        return None
    try:
        number = float(value)
    except (TypeError, ValueError):
        return None
    if number != number or number in (float("inf"), float("-inf")):
        return None
    return number


def parse_survey(survey_raw: Any) -> Optional[SurveyData]:
    """Build the wellbore trajectory from legacy ``surveyData`` stations.

    Measured depth and inclination place a station on the rod string; a
    station missing either cannot be used and is dropped rather than guessed
    at. Azimuth only enters the solver through its gradient, so an unknown
    azimuth holds the last known value: that contributes no turn instead of
    inventing one.

    Returns None -- leaving the caller on its documented vertical fallback --
    when the record carries no survey, when fewer than two stations survive,
    or when measured depth does not strictly increase. A repeated depth makes
    the inclination gradient divide by zero, so a non-monotonic record is not
    trustworthy enough to partially salvage.

    Args:
        survey_raw: The raw ``surveyData`` value, normally a list of station
            dictionaries. None, a non-list, or an empty list all abstain.

    Returns:
        A :class:`SurveyData`, or None when no usable trajectory exists.
    """
    if not isinstance(survey_raw, list) or not survey_raw:
        return None

    measured_depth = []
    inclination = []
    azimuth = []
    last_azimuth = 0.0

    for station in survey_raw:
        if not isinstance(station, dict):
            continue
        depth = _finite(station.get('MD'))
        angle = _finite(station.get('Inclination'))
        if depth is None or angle is None:
            continue
        heading = _finite(station.get('Azimuth'))
        if heading is None:
            heading = last_azimuth
        last_azimuth = heading

        measured_depth.append(depth)
        inclination.append(angle)
        azimuth.append(heading)

    if len(measured_depth) < 2:
        return None
    if any(
        measured_depth[i] >= measured_depth[i + 1]
        for i in range(len(measured_depth) - 1)
    ):
        return None

    return SurveyData(
        measured_depth=measured_depth,
        inclination=inclination,
        azimuth=azimuth,
    )


def load_from_json_file(filepath: Union[str, Path]) -> DynacardAnalysisContext:
    """
    Load dynacard context from a legacy JSON file.

    Args:
        filepath: Path to JSON file

    Returns:
        DynacardAnalysisContext ready for analysis
    """
    with open(filepath, 'r') as f:
        data = json.load(f)
    return parse_legacy_json(data)


def parse_legacy_json(data: Dict[str, Any]) -> DynacardAnalysisContext:
    """
    Parse the legacy JSON format of an operator's well-management system to Pydantic models.

    Args:
        data: Legacy well dictionary with optional paired finite position and
            load traces. Speed (strokes/min) and pump diameter (in) are positive.
            Depth (ft) and rates are nonnegative. Water cut is 0–100 percent
            and runtime is 0–24 hours. Other measurements must be finite
            real numbers. Legacy nulls for RunTime, optional setpoints,
            density, rod weight and unit geometry denote absent data.
            Omit unmeasured rates. An explicit zero is a measurement.
            The optional calc_params dictionary accepts only the sampling
            convention fd_sampling ("endpoint_exclusive" by default or
            "endpoint_inclusive"). Other solver settings are ignored.

    Returns:
        DynacardAnalysisContext
    """
    if not isinstance(data, dict):
        raise ValueError("legacy well data must be a dictionary")
    for section in ("CardDetails", "InputParameters", "cardData", "equipmentData",
                    "WellTestData", "calc_params"):
        if not isinstance(data.get(section, {}), dict):
            raise ValueError(f"{section} must be a dictionary")
    # Extract card details
    card_details = data.get('CardDetails', {})
    api14 = card_details.get('Api14', 'UNKNOWN')

    # Extract input parameters
    input_params_raw = data.get('InputParameters', {})
    spm = validate.positive("StrokesPerMinute", input_params_raw.get("StrokesPerMinute", 6.0))
    runtime_raw = input_params_raw.get('RunTime')
    # Leave the numeric default unset so it cannot outrank recorded test hours.
    hours = {}
    if runtime_raw is not None:
        hours["runtime"] = validate.in_range("RunTime", runtime_raw, 0, 24)
    for key in ("LoadMaxSP", "LoadMinSP", "FluidDensity"):
        if input_params_raw.get(key) is not None:
            validate.finite(key, input_params_raw[key])

    input_params = InputParameters(
        strokes_per_minute=spm,
        tubing_pressure=validate.finite("TubingPressure", input_params_raw.get("TubingPressure", 100.0)),
        load_max_sp=input_params_raw.get('LoadMaxSP'),
        load_min_sp=input_params_raw.get('LoadMinSP'),
        fluid_density=input_params_raw.get('FluidDensity'),
        **hours,
    )

    # Extract surface card data
    card_data_raw = data.get('cardData', {})
    position = validate.finite_values("Position", card_data_raw.get("Position", []))
    load = validate.finite_values("Load", card_data_raw.get("Load", []))
    if position.ndim != 1 or position.shape != load.shape:
        raise ValueError("cardData requires paired Position and Load samples")
    surface_card = CardData(
        position=position,
        load=load,
        timestamp=card_details.get('CardTimeStamp')
    )

    # Extract equipment data
    equipment = data.get('equipmentData', {})

    # Parse rod string
    rod_string = []
    for rod in equipment.get('Rods', []):
        diameter = validate.positive("Diameter", rod.get("Diameter", 0.875))
        for key in ("TotalLength", "Count", "ModulusOfElasticity", "SpeedOfSound", "MinimumTensile"):
            if key in rod:
                validate.finite(key, rod[key])
        weight = rod.get('Weight')
        if weight is None:
            weight = 2.904 * (diameter ** 2)  # Approximate lbs/ft
        else:
            weight = validate.non_negative("Weight", weight)

        rod_section = RodSection(
            diameter=diameter,
            length=rod.get('TotalLength', 0.0),
            count=rod.get('Count', 1),
            modulus_of_elasticity=rod.get('ModulusOfElasticity', 30500000.0),
            speed_of_sound=rod.get('SpeedOfSound', 16300.0),
            weight_per_foot=weight,
            minimum_tensile=rod.get('MinimumTensile', 115000.0),
            grade=rod.get('Grade', 'KD'),
            manufacturer=rod.get('Manufacturer', 'Generic'),
        )
        rod_string.append(rod_section)

    # Parse pump
    pump_raw = equipment.get('Pump', {})
    pump = PumpProperties(
        diameter=validate.positive("Diameter", pump_raw.get("Diameter", 1.75)),
        depth=validate.non_negative("Depth", pump_raw.get("Depth", 5000.0)),
    )

    # Parse surface unit
    unit_raw = equipment.get('SurfaceUnit', {})
    for key in ("GearBoxRating", "StructuralImbalance", "CounterbalanceMoment",
                "DimensionalA", "DimensionalC", "DimensionalI", "DimensionalK",
                "DimensionalP", "Radius", "PhaseAngle", "BeamRating", "MaxStrokeLength"):
        if unit_raw.get(key) is not None:
            validate.finite(key, unit_raw[key])
    surface_unit = SurfaceUnit(
        manufacturer=unit_raw.get('PumpingUnitManufacturer') or 'Generic',
        unit_type=unit_raw.get('Description') or 'Conventional',
        stroke_length=validate.non_negative("StrokeLengthSetting", unit_raw.get("StrokeLengthSetting", 0.0)),
        gear_box_rating=unit_raw.get('GearBoxRating') or 0.0,
        structural_imbalance=unit_raw.get('StructuralImbalance') or 0.0,
        counterbalance_moment=unit_raw.get('CounterbalanceMoment') or 0.0,
        geometry=unit_raw.get('Rotation', 'C. Clockwise') or 'C. Clockwise',
        dimensional_a=unit_raw.get('DimensionalA') or 0.0,
        dimensional_c=unit_raw.get('DimensionalC') or 0.0,
        dimensional_i=unit_raw.get('DimensionalI') or 0.0,
        dimensional_k=unit_raw.get('DimensionalK') or 0.0,
        dimensional_p=unit_raw.get('DimensionalP') or 0.0,
        radius=unit_raw.get('Radius') or 0.0,
        phase_angle=unit_raw.get('PhaseAngle') or 0.0,
        beam_rating=unit_raw.get('BeamRating') or 0.0,
        max_stroke_length=unit_raw.get('MaxStrokeLength') or 0.0,
    )

    # Parse motor data
    motor_raw = equipment.get('RodPumpMotorData', {})
    motor = MotorProperties(
        model=motor_raw.get('Model') or '',
        horsepower=validate.non_negative("Horsepower", motor_raw.get("Horsepower", 0.0)),
        voltage=validate.non_negative("Voltage", motor_raw.get("Voltage", 0.0)),
        manufacturer=motor_raw.get('Manufacturer') or '',
    )

    # Parse well test data
    well_test_raw = data.get('WellTestData', {})
    well_test = None
    if well_test_raw:
        # Only supplied keys belong in model_fields_set. The model provides
        # defaults for consumers that need a numeric value for an absent rate.
        fields: Dict[str, Any] = {
            name: validate.non_negative(key, well_test_raw[key])
            for key, name in (("OilRate", "oil_rate"), ("WaterRate", "water_rate"),
                              ("GasRate", "gas_rate"))
            if key in well_test_raw
        }
        if "WaterCut" in well_test_raw:
            fields["water_cut"] = validate.in_range("WaterCut", well_test_raw["WaterCut"], 0, 100)
        if "WellTestRuntime" in well_test_raw:
            fields["runtime"] = validate.in_range("WellTestRuntime", well_test_raw["WellTestRuntime"], 0, 24)
        if "WellTestDate" in well_test_raw:
            fields["test_date"] = well_test_raw["WellTestDate"]
        well_test = WellTestData(**fields)

    # Calculate fluid density from wellbore data if available
    wellbore = equipment.get('WellBore', {})
    fluid_density = 62.4  # Default water density
    if wellbore:
        water_sg = validate.positive("WaterGravity", wellbore.get("WaterGravity", 1.0))
        oil_api = validate.finite("OilApi", wellbore.get("OilApi", 35.0))
        oil_sg = 141.5 / (oil_api + 131.5)
        water_cut = well_test.water_cut / 100.0 if well_test else 0.5
        mixed_sg = water_sg * water_cut + oil_sg * (1.0 - water_cut)
        fluid_density = mixed_sg * 62.4

    # Wellbore trajectory. Absent in many records, in which case the solver
    # keeps its documented vertical fallback.
    survey = parse_survey(data.get('surveyData'))

    # Let CalculationParameters validate the convention and supply its default.
    params = data.get("calc_params", {})
    context = DynacardAnalysisContext(
        api14=api14,
        calc_params={"fd_sampling": params["fd_sampling"]} if "fd_sampling" in params else {},
        surface_card=surface_card,
        rod_string=rod_string,
        pump=pump,
        surface_unit=surface_unit,
        motor=motor,
        spm=spm,
        fluid_density=fluid_density,
        well_test=well_test,
        survey=survey,
        input_params=input_params,
        **hours,
    )

    return context


def get_expected_results(data: Dict[str, Any]) -> Dict[str, Any]:
    """
    Extract expected analysis results from legacy JSON for validation.

    Args:
        data: Raw JSON dictionary

    Returns:
        Dictionary of expected results
    """
    dh_analysis = data.get('downholeCardAnalysis', {})

    # Parse percentage strings
    def parse_pct(s):  
        """Parse a percentage string or number to float.

        Args:
            s: Value to parse — may be a string like ``'95%'``, a number,
                or None.

        Returns:
            The numeric value as a float, or None if input is None.
        """
        if s is None:
            return None
        if isinstance(s, (int, float)):
            return float(s)
        return float(s.replace('%', ''))

    return {
        'fluid_load': float(dh_analysis.get('Fluid Load', 0)),
        'fluid_density': float(dh_analysis.get('Fluid Density', 0)),
        'theoretical_production': float(dh_analysis.get('Theoretical Production', 0)),
        'lift_capacity': float(dh_analysis.get('Lift Capacity', 0)),
        'pump_efficiency': parse_pct(dh_analysis.get('Pump Efficiency')),
        'pump_fillage': parse_pct(dh_analysis.get('Pump Fillage')),
        'pump_intake_pressure': float(dh_analysis.get('Pump Intake Pressure', 0)),
        'pump_discharge_pressure': float(dh_analysis.get('Pump Discharge Pressure', 0)),
        'spm': float(dh_analysis.get('SPM', 0)),
    }


def get_expected_downhole_card(data: Dict[str, Any]) -> Optional[CardData]:
    """
    Extract expected downhole card from legacy JSON for validation.

    Args:
        data: Raw JSON dictionary

    Returns:
        CardData with expected downhole values, or None
    """
    dh_card = data.get('downholeCard', {})
    if not dh_card:
        return None

    return CardData(
        position=dh_card.get('Position', []),
        load=dh_card.get('Load', [])
    )
