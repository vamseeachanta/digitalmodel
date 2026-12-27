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
