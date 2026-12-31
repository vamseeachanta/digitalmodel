"""Field inputs, catalogue evidence and hand balances for a rectangular load card."""

from math import pi

import numpy as np
import pytest

from digitalmodel.marine_ops.artificial_lift import (
    _reference_catalog_transform as transform,
    field_health as field,
    reference_catalog as catalog,
)
from digitalmodel.marine_ops.artificial_lift.dynacard import calculations as calc
from digitalmodel.marine_ops.artificial_lift.dynacard.alarm_evidence import AlarmEvidence
from digitalmodel.marine_ops.artificial_lift.dynacard.data_loader import parse_legacy_json
from digitalmodel.marine_ops.artificial_lift.dynacard.exceptions import ConfigurationError, ValidationError
from digitalmodel.marine_ops.artificial_lift.dynacard.models import (
    CardData, DynacardAnalysisContext, PumpFillageAnalysis, WellTestData,
)
from tests.marine_ops.artificial_lift.dynacard.test_alarm_evidence import capture
from tests.marine_ops.artificial_lift.dynacard.test_base import ConcreteCalculator


def well():
    return dict(api14="synthetic", spm=10, pump=dict(diameter=1.75, depth=5000),
                rod=dict(diameter=.75, length=5000),
                surface_card=dict(position=[0, 0, 50, 100, 100, 50],
                                  load=[1000, 8000, 8000, 8000, 1000, 1000]))


def test_failure_screen(tmp_path):
    rows = [dict(health_status=field._health_status("GAS_LOCK"), pump_fillage=0)]
    args = rows, tmp_path / "wells.csv", tmp_path / "summary.json"
    assert field._field_summary(*args, {"fail_health_states": "failure"})["screening_status"] == "fail"
    with pytest.raises(ValueError):
        field._field_summary(*args, {"fail_health_states": ["failur"]})


def test_s88_weight_quarantined():
    # S88 specification p. 2, 72.5 lbf / 25 ft with full-size coupling.
    with pytest.raises(catalog.QuarantinedCatalogRowError, match="424"):
        catalog.rod_properties("S88", 1)


def production(ctx):
    return calc.calculate_theoretical_production(ctx, PumpFillageAnalysis(gross_stroke=100, fillage=80))


@pytest.mark.parametrize("key", ["input_params", "well_test"])
def test_mapped_runtime(key):
    ctx = field.load_and_map_well({**well(), key: {"runtime": 12}})
    expected = pi * 1.75**2 / 4 * 100 * 10 * 1440 / 9702 * .8 * .5
    assert production(ctx).theoretical_production == pytest.approx(expected)


@pytest.mark.parametrize("nested", [False, True])
def test_only_well_test_supplies_hours(nested):
    data = well()
    data["well_test"] = {"runtime": np.int32(12)}
    data["spm"] = np.int32(6)
    if nested:
        data["input_params"] = {"strokes_per_minute": data.pop("spm")}
    else:
        data["input_params"] = {"tubing_pressure": 150}
    ctx = field.load_and_map_well(data)
    expected = pi * (1.75 / 2)**2 * 80 * 6 * 60 * 12 / 9702
    for record in (ctx, DynacardAnalysisContext(**ctx.model_dump())):
        result = production(record)
        assert result.theoretical_production == pytest.approx(expected)
        assert (result.runtime_hours, result.runtime_source) == (12, "well_test")


def test_runtime_default_and_recorded_full_day_are_distinct():
    for params, test, source in (({}, {}, "assumed_24h"),
                                 ({}, {"runtime": 24}, "well_test"),
                                 ({"runtime": 24}, {}, "card")):
        ctx = field.load_and_map_well({**well(), "input_params": params, "well_test": test})
        result = production(DynacardAnalysisContext.model_validate_json(ctx.model_dump_json()))
        assert (result.runtime_hours, result.runtime_source) == (24, source)


def test_nested_speed_drives_displacement_and_overrides_field_default():
    data = well()
    data.pop("spm")
    data["input_params"] = {"strokes_per_minute": np.int32(6), "runtime": 12}
    # Area times filled stroke times strokes in the operating period, in bbl.
    expected = pi * (1.75 / 2)**2 * 80 * (6 * 60 * 12) / 9702
    for defaults in ({}, {"spm": 10}):
        ctx = field.load_and_map_well(data, defaults)
        assert production(ctx).theoretical_production == pytest.approx(expected)
        assert ctx.spm == ctx.input_params.strokes_per_minute == 6


def test_explicit_speeds_must_agree():
    data = well()
    data["input_params"] = {"strokes_per_minute": 6}
    with pytest.raises(ValueError, match="spm.*strokes_per_minute"):
        field.load_and_map_well(data)
    data["input_params"]["strokes_per_minute"] = np.int32(10)
    ctx = field.load_and_map_well(data)
    assert ctx.spm == ctx.input_params.strokes_per_minute == 10


def test_speed_defaults_and_top_level_override():
    data = well()
    defaults = {"input_params": {"strokes_per_minute": 6, "runtime": 12}}
    ctx = field.load_and_map_well(data, defaults)
    assert ctx.spm == ctx.input_params.strokes_per_minute == 10
    assert ctx.input_params.runtime == 12
    data.pop("spm")
    ctx = field.load_and_map_well(data, defaults)
    assert ctx.spm == ctx.input_params.strokes_per_minute == 6
    data["input_params"] = {"runtime": 12}
    ctx = field.load_and_map_well(data)
    assert ctx.spm == ctx.input_params.strokes_per_minute == 10


INVALID_MEASUREMENTS = (
    np.nan, np.inf, True, np.bool_(False), np.ma.masked, None, np.timedelta64(1, "D"),
    np.datetime64("2026-01-01"), 1 + 2j, "bad", "6",
)


@pytest.mark.parametrize("section,key", [
    ("WellTestData", "OilRate"), ("WellTestData", "WaterRate"),
    ("WellTestData", "GasRate"), ("WellTestData", "WaterCut"),
    ("WellTestData", "WellTestRuntime"), ("InputParameters", "StrokesPerMinute"),
])
def test_legacy_measurements_before_coercion(section, key):
    for value in (*INVALID_MEASUREMENTS, -1):
        with pytest.raises((TypeError, ValueError)):
            parse_legacy_json({section: {key: value}})


def test_legacy_equipment_and_operating_measurements():
    for record in (
        {"InputParameters": {"LoadMaxSP": True}},
        {"equipmentData": {"Rods": [{"Diameter": np.bool_(True)}]}},
        {"equipmentData": {"SurfaceUnit": {"StrokeLengthSetting": np.nan}}},
        {"equipmentData": {"RodPumpMotorData": {"Horsepower": False}}},
        {"equipmentData": {"WellBore": {"WaterGravity": np.ma.masked}}},
    ):
        with pytest.raises((TypeError, ValueError)):
            parse_legacy_json(record)


@pytest.mark.parametrize("section,key", [
    ("", "spm"), ("input_params", "strokes_per_minute"), ("input_params", "runtime"),
    ("pump", "diameter"), ("pump", "depth"), ("well_test", "oil_rate"),
    ("well_test", "water_rate"), ("well_test", "water_cut"), ("well_test", "runtime"),
    ("rod", "diameter"), ("rod", "length"), ("surface_unit", "stroke_length"),
])
def test_field_measurements_before_coercion(section, key):
    data = well()
    data.pop("spm")
    target = data.setdefault(section, {}) if section else data
    for value in (*INVALID_MEASUREMENTS, -1):
        target[key] = value
        with pytest.raises(ValueError, match=key):
            field.load_and_map_well(data)


def test_missing_or_masked_load_column():
    data = well()
    position = data["surface_card"]["position"]
    data["surface_card"].pop("load")
    with pytest.raises(ValueError):
        field.load_and_map_well(data)
    with pytest.raises(ValueError):
        parse_legacy_json({"cardData": {"Position": position}})
    for load in (np.ma.masked_all(6), [None] * 6, [1000, True, 8000, 8000, 1000, 1000]):
        data["surface_card"]["load"] = load
        with pytest.raises((TypeError, ValueError)):
            field.load_and_map_well(data)
        with pytest.raises((TypeError, ValueError)):
            parse_legacy_json({"cardData": {"Position": position, "Load": load}})


def test_invalid_synthetic_seed():
    data = well()
    data.pop("surface_card")
    data["synthetic_card"] = {"mode": "NORMAL", "seed": 1.5}
    with pytest.raises(ValueError, match="seed"):
        field.load_and_map_well(data)


def test_explicit_rod_geometry():
    ctx = field.load_and_map_well(well(), {"rod_string": [dict(diameter=1, length=5000)]})
    assert ctx.rod_weight == pytest.approx(pi * .75**2 / 4 * 490 * 5000 / 144)


def test_mixed_connection_fraction(monkeypatch):
    record = {"Rod OD": .75, "Rod Connection Size": "1 3/8", "Coupling OD": "1 3/8"}
    monkeypatch.setattr(transform, "read_rows", lambda *a, **kw: ([(2, record)], (2, 3)))
    couplings = [dict(rod_diameter_in="0.75", coupling_diameter_in="1.625")]
    for extract in (transform.connection_rows, transform.connection_lookup_rows):
        rows, _ = extract(None, couplings)
        assert rows[0]["disposition"] == "quarantined"  # 1 + 3/8 = 1.375
    assert transform._fraction_decimal("1 3/8") == "1.375"


def rod(label="97 - 0.875", strength=140000):
    return {"Rod Grade": label, "Rod Area": .601, "Unit Weight": 2.22,
            "Modulus of Elast": 30.5, "Spd of Sound": 16, "Tensil Strength": strength}


def test_normalized_strength_conflict(monkeypatch):
    records = [(2, rod("W - T66/XD - 0.875", 100000)), (3, rod("W -T66/XD - 0.875"))]
    monkeypatch.setattr(transform, "read_rows", lambda *a: (records, (3, 6)))
    admitted, rejected, _ = transform.rod_detail_rows(None)
    assert admitted == []
    assert [r["source_row"] for r in rejected] == [2, 3]


@pytest.mark.parametrize("override", [dict(spm=True), dict(pump=dict(diameter=True, depth=5000))])
def test_field_boolean(override):
    with pytest.raises(ValueError):
        field.load_and_map_well({**well(), **override})


@pytest.mark.parametrize("name,value", [("Unit Weight", 0), ("Unit Weight", None),
                                         ("Modulus of Elast", 0), ("Spd of Sound", -1)])
def test_rod_properties_before_velocity(monkeypatch, name, value):
    records = [(2, {**rod(), name: value})]
    monkeypatch.setattr(transform, "read_rows", lambda *a: (records, (2, 6)))
    admitted, rejected, _ = transform.rod_detail_rows(None)
    assert admitted == []
    assert rejected[0]["source_row"] == 2


def context(**kwargs):
    data = well()
    data["rod_string"] = [data.pop("rod")]
    data["pump"]["diameter"] = 2
    return DynacardAnalysisContext(**data, **kwargs)


def test_round_trip_preserves_missing_and_measured_zeros():
    ctx = context(fluid_density=62.4, input_params={"strokes_per_minute": 10, "runtime": 12},
                  well_test={"runtime": 12})
    ctx.pump.efficiency = .75
    for measured in (False, True):
        if measured:
            ctx.input_params.tubing_pressure = 0
            ctx.well_test.oil_rate = ctx.well_test.water_rate = 0
        expected = (0 if measured else 100) + 62.4 * 5000 / 144 - 7000 / pi
        for record in (DynacardAnalysisContext(**ctx.model_dump()),
                       DynacardAnalysisContext.model_validate_json(ctx.model_dump_json())):
            assert production(record).pump_efficiency == (0 if measured else 75)
            result = calc.calculate_cpip(record, record.surface_card)
            assert result.pump_intake_pressure == pytest.approx(expected)
            assert bool(result.warnings) == measured


def test_round_trip_keeps_density_and_water_cut_omitted():
    ctx = context(input_params={"strokes_per_minute": 10, "tubing_pressure": 150},
                  well_test={"oil_rate": 10, "water_rate": 90})
    restored = DynacardAnalysisContext(**ctx.model_dump())
    result = calc.calculate_cpip(restored, restored.surface_card)
    assert result.density_source == "well_test_mixture"
    assert result == calc.calculate_cpip(ctx, ctx.surface_card)
    ctx.well_test.water_cut = 0
    restored = DynacardAnalysisContext.model_validate_json(ctx.model_dump_json())
    assert calc.calculate_cpip(restored, restored.surface_card).tubing_gradient == pytest.approx(
        .433 * 141.5 / 166.5)


def test_legacy_runtime_only_in_well_test():
    ctx = parse_legacy_json({"InputParameters": {"StrokesPerMinute": 6},
                             "WellTestData": {"WellTestRuntime": 12}})
    assert production(ctx).runtime_source == "well_test"
    assert production(DynacardAnalysisContext(**ctx.model_dump())).runtime_hours == 12


def test_legacy_null_card_runtime_defers_to_well_test_then_24h():
    """Null card runtime uses positive well-test hours, then the 24 h assumption."""
    def run(well_test):
        return production(parse_legacy_json({
            "InputParameters": {"StrokesPerMinute": 6, "RunTime": None},
            "WellTestData": well_test}))

    tested = run({"WellTestRuntime": 20.15})
    assert (tested.runtime_hours, tested.runtime_source) == (20.15, "well_test")
    for well_test in ({}, {"WellTestRuntime": 0}):
        assumed = run(well_test)
        assert (assumed.runtime_hours, assumed.runtime_source) == (24, "assumed_24h")
    assert tested.theoretical_production == pytest.approx(
        assumed.theoretical_production * 20.15 / 24)


@pytest.mark.parametrize("section,key", [
    ("input_params", "runtime"), ("input_params", "tubing_pressure"),
    ("well_test", "runtime"), ("well_test", "oil_rate"), ("well_test", "water_rate"),
    ("well_test", "water_cut"), ("well_test", "gas_rate"),
    ("", "fluid_density"), ("", "runtime"), ("", "spm"),
    ("input_params", "strokes_per_minute"), ("pump", "diameter"), ("pump", "efficiency"),
])
def test_reconstructed_measurements_reject_coercion(section, key):
    payload = context(input_params={"strokes_per_minute": 10}, well_test={}).model_dump()
    for value in INVALID_MEASUREMENTS:
        (payload[section] if section else payload)[key] = value
        with pytest.raises((ValueError, TypeError)):
            DynacardAnalysisContext(**payload)


@pytest.mark.parametrize("field", ["diameter", "spm", "efficiency", "gross_stroke", "fillage",
                                   "oil_rate", "water_rate", "runtime"])
def test_production_rechecks_mutable_measurements(field):
    ctx = context(well_test={"runtime": 12})
    fill = PumpFillageAnalysis(gross_stroke=100, fillage=80)
    record = next(obj for obj in (ctx.pump, fill, ctx.well_test, ctx) if hasattr(obj, field))
    for value in INVALID_MEASUREMENTS:
        setattr(record, field, value)
        with pytest.raises((ValueError, TypeError)):
            calc.calculate_theoretical_production(ctx, fill)


def test_fill_measurements_before_coercion():
    for key in ("gross_stroke", "fillage"):
        for value in INVALID_MEASUREMENTS:
            with pytest.raises((ValueError, TypeError)):
                PumpFillageAnalysis(**{key: value})


def test_explicit_zero_pressure():
    ctx = context(fluid_density=62.4, input_params={"strokes_per_minute": 10, "tubing_pressure": 0})
    result = calc.calculate_cpip(ctx, ctx.surface_card)
    assert result.pump_discharge_pressure == pytest.approx(62.4 * 5000 / 144)
    assert result.pump_intake_pressure == pytest.approx(62.4 * 5000 / 144 - 7000 / pi)
    assert result.pressure_status == "negative_calculated_pressure"
    assert result.warnings


def test_rate_mixture():
    ctx = context(input_params={"strokes_per_minute": 10, "tubing_pressure": 150}, well_test={"oil_rate": 10, "water_rate": 90})
    gradient = .433 * (.9 * 1.03 + .1 * 141.5 / 166.5)
    assert calc.calculate_cpip(ctx, ctx.surface_card).pump_intake_pressure == pytest.approx(
        150 + 5000 * gradient - 7000 / pi)


def test_no_load_span():
    with pytest.raises(ValueError):
        calc.calculate_pump_fillage(CardData(position=[0, 50, 100, 50], load=[1000]*4))


@pytest.mark.parametrize("name", ["surface_card", "spm", "pump", "surface_unit_geometry"])
def test_nonfinite_base(name):
    ctx = context()
    ctx.surface_card.load[2] = ctx.spm = ctx.pump.diameter = np.nan
    ctx.surface_unit.dimensional_k = np.nan
    ctx.surface_unit.dimensional_i = ctx.surface_unit.dimensional_a = ctx.surface_unit.dimensional_c = 1
    calculator = ConcreteCalculator(ctx)
    with pytest.raises((ValidationError, ConfigurationError)):
        getattr(calculator, "validate_" + name)()
    if name != "surface_unit_geometry":
        assert getattr(calculator, "_validate_" + name)()


def test_nonfinite_trace():
    ctx = context()
    ctx.surface_card.load[2] = np.nan
    with pytest.raises(ValueError):
        calc.run_p1_calculations(ctx, ctx.surface_card)


def test_zero_diameter():
    ctx = context()
    ctx.pump.diameter = 0
    with pytest.raises(ValueError):
        calc.calculate_cpip(ctx, ctx.surface_card)


@pytest.mark.parametrize("diameter,spm,stroke,fill", [(-2, 10, 100, 80), (2, 0, 100, 80),
                                                      (2, 10, -1, 80), (2, 10, 100, 120)])
def test_displacement_domain(diameter, spm, stroke, fill):
    ctx = context()
    ctx.pump.diameter, ctx.spm = diameter, spm
    with pytest.raises(ValueError):
        calc.calculate_theoretical_production(ctx, PumpFillageAnalysis(gross_stroke=stroke, fillage=fill))


def test_measured_zero_efficiency():
    ctx = context(well_test=WellTestData(oil_rate=0, water_rate=0))
    assert production(ctx).pump_efficiency == 0
    assert production(context(well_test=WellTestData())).pump_efficiency == 100


def test_legacy_missing_rates_preserve_configured_efficiency():
    record = {
        "InputParameters": {"StrokesPerMinute": 10, "RunTime": 12},
        "WellTestData": {"WellTestRuntime": 12},
    }
    ctx = parse_legacy_json(record)
    assert production(ctx).pump_efficiency == 100
    ctx.pump.efficiency = 0.75
    assert production(ctx).pump_efficiency == 75
    assert ctx.well_test.model_dump(exclude_unset=True) == {"runtime": 12}

    record["WellTestData"]["OilRate"] = np.int32(5)
    oil_only = parse_legacy_json(record)
    assert oil_only.well_test.model_dump(exclude_unset=True) == {"runtime": 12, "oil_rate": 5}
    record["WellTestData"].update(OilRate=0, WaterRate=np.int32(0))
    assert production(parse_legacy_json(record)).pump_efficiency == 0


@pytest.mark.parametrize("rate", [-1, np.nan, np.inf])
def test_invalid_liquid_rate(rate):
    with pytest.raises(ValueError):
        production(context(well_test=WellTestData(oil_rate=rate, water_rate=10)))


@pytest.mark.parametrize("key", ["cards", "load"])
def test_duplicate_evidence(key):
    document = capture(retention_count=1).to_json()
    duplicate = document.replace(f'"{key}":', f'"{key}": [], "{key}":', 1)
    with pytest.raises(ValueError, match="duplicate"):
        AlarmEvidence.from_json(duplicate)


def test_index_rejects_conflicting_strength(monkeypatch):
    from dataclasses import replace
    from decimal import Decimal

    row = catalog.rod_properties("W - T66/XD", .875)
    other = replace(row, grade="W -T66/XD", tensile_strength_psi=Decimal("100000"))
    monkeypatch.setattr(catalog, "_load_rods", lambda root: (row, other))
    with pytest.raises(catalog.AmbiguousCatalogKeyError):
        catalog.load_catalog.__wrapped__()
