"""Batch tension-stress converters need an explicit table and refuse values off it (#6749)."""

from datetime import datetime, timedelta
from decimal import Decimal

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import integrated_processor as ip
from digitalmodel.structural.fatigue_apps import reference_seastate_processor as rsp
from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
    IntegratedFatigueProcessorWithNaming,
)

CONVERTERS = [ip.TensionToStressConverter, rsp.TensionToStressConverter]


def _table(tmp_path, tension=(100.0, 1000.0, 3000.0), stress=(20.0, 250.0, 750.0)):
    path = tmp_path / "table.csv"
    pd.DataFrame({"Tension Range (kN)": tension, "Stress Range (Mpa)": stress}).to_csv(
        path, index=False)
    return str(path)


@pytest.mark.parametrize("cls", CONVERTERS)
def test_no_table_or_missing_path_raises(cls, tmp_path):
    with pytest.raises(ValueError, match="table"):
        cls()
    with pytest.raises(FileNotFoundError):
        cls(str(tmp_path / "absent.csv"))


@pytest.mark.parametrize("cls", CONVERTERS)
def test_interpolates_inside_table(cls, tmp_path):
    conv = cls(_table(tmp_path))
    # 2000 kN lies halfway between the 1000 and 3000 kN knots: (250 + 750) / 2 = 500 MPa.
    assert conv.convert_to_stress(2000.0) == pytest.approx(500.0)
    assert conv.convert_to_stress(np.int32(3000)) == pytest.approx(750.0)
    np.testing.assert_allclose(conv.convert_to_stress([1000.0, 3000.0]), [250.0, 750.0])


@pytest.mark.parametrize("cls", CONVERTERS)
@pytest.mark.parametrize("value", [3000.5, 50.0, [1000.0, 3500.0]])
def test_value_off_table_is_refused_not_clamped(cls, tmp_path, value):
    with pytest.raises(ValueError, match="outside the table"):
        cls(_table(tmp_path)).convert_to_stress(value)


@pytest.mark.parametrize("cls", CONVERTERS)
@pytest.mark.parametrize("value", [
    float("nan"), -1.0, None, True, np.bool_(True), 1 + 2j, "1000", timedelta(1), datetime(2026, 1, 1),
    np.ma.masked_array([1000.0, 2000.0], mask=[False, True]), [1000.0, float("inf")],
])
def test_bad_tension_input_refused(cls, tmp_path, value):
    with pytest.raises((TypeError, ValueError)):
        cls(_table(tmp_path)).convert_to_stress(value)


@pytest.mark.parametrize("cls", CONVERTERS)
@pytest.mark.parametrize("tension,stress", [
    ((0.0, 1000.0), (0.0, float("nan"))),      # NaN stress
    ((1000.0, 0.0), (250.0, 0.0)),             # tension not increasing
    ((0.0, 1000.0), (0.0, -5.0)),              # negative stress
    ((1000.0,), (250.0,)),                      # one row cannot be interpolated
])
def test_bad_table_refused(cls, tmp_path, tension, stress):
    with pytest.raises(ValueError):
        cls(_table(tmp_path, tension, stress))


@pytest.mark.parametrize("cls", CONVERTERS)
def test_table_missing_column_refused(cls, tmp_path):
    path = tmp_path / "t.csv"
    pd.DataFrame({"Tension Range (kN)": [0.0, 1000.0]}).to_csv(path, index=False)
    with pytest.raises(ValueError, match="Stress Range"):
        cls(str(path))


def test_processors_without_table_refuse_to_convert(tmp_path):
    handler = ip.ProductionDataHandler(base_path=str(tmp_path))
    for proc in (rsp.ReferenceSeaStateProcessor(data_path=str(tmp_path)),
                 ip.IntegratedFatigueProcessor(handler),
                 IntegratedFatigueProcessorWithNaming(handler, str(tmp_path))):
        with pytest.raises(ValueError, match="stress_table_path"):
            proc.stress_converter.convert_to_stress(1000.0)


def test_processors_use_the_given_table(tmp_path):
    table = _table(tmp_path)
    handler = ip.ProductionDataHandler(base_path=str(tmp_path))
    for proc in (rsp.ReferenceSeaStateProcessor(data_path=str(tmp_path), stress_table_path=table),
                 ip.IntegratedFatigueProcessor(handler, stress_table_path=table),
                 IntegratedFatigueProcessorWithNaming(handler, str(tmp_path),
                                                      stress_table_path=table)):
        assert proc.stress_converter.convert_to_stress(3000.0) == pytest.approx(750.0)


@pytest.mark.parametrize("csv", [
    "Tension Range (kN),Stress Range (Mpa),Stress Range (Mpa)\n0,0,0\n1000,250,999\n",
    "Tension Range (kN),Stress Range (Mpa)\n0,0,0\n10,1000,250\n",
    "Tension Range (kN),Stress Range (Mpa)\n0,0\n10,-1e-400\n",
])
def test_ambiguous_or_negative_csv_refused(tmp_path, csv):
    path = tmp_path / "table.csv"
    path.write_text(csv)
    with pytest.raises(ValueError):
        rsp.TensionToStressConverter(path)


@pytest.mark.parametrize("high,stress", [(0.1, 1e308), (1e308, 1e-20)])
def test_extreme_finite_midpoint(tmp_path, high, stress):
    # A straight line through the origin has half its end stress at half the range.
    conv = rsp.TensionToStressConverter(_table(tmp_path, (0, high), (0, stress)))
    assert conv.convert_to_stress(high / 2) == pytest.approx(stress / 2, abs=0, rel=1e-12)


@pytest.mark.parametrize("off", [Decimal("-1e-400"), Decimal("3000.00000000000001")])
def test_off_table_value_cannot_be_rounded_onto_knot(tmp_path, off):
    conv = rsp.TensionToStressConverter(_table(tmp_path, (0, 3000), (0, 750)))
    with pytest.raises(ValueError):
        conv.convert_array([0, off])


def test_exact_knots_survive_csv_round_trip(tmp_path):
    high = 0.12345678901234567
    conv = rsp.TensionToStressConverter(_table(tmp_path, (0, high), (0, 1)))
    np.testing.assert_array_equal(conv.convert_array([0, high]), [0, 1])
    assert conv.convert_array([]).size == 0
    with pytest.raises(ValueError):
        conv.convert_to_stress(np.nextafter(high, np.inf))


@pytest.mark.parametrize("driver", ["integrated_processor", "integrated_processor_with_naming"])
def test_drivers_refuse_implicit_table(driver, tmp_path, monkeypatch):
    from importlib import import_module

    monkeypatch.chdir(tmp_path)
    (tmp_path / "input").mkdir()
    (tmp_path / "input/tension_range_to_stress_range_function.csv").write_text(
        "Tension Range (kN),Stress Range (Mpa)\n0,0\n2000,500\n")
    with pytest.raises(ValueError, match="stress_table_path"):
        import_module(f"digitalmodel.structural.fatigue_apps.{driver}").main(str(tmp_path))


def test_exact_csv_limit_above_binary64_integer_precision(tmp_path):
    high = 2**53 + 3
    conv = rsp.TensionToStressConverter(_table(tmp_path, (0, high), (0, 1)))
    assert conv.convert_to_stress(high) == 1
    with pytest.raises(ValueError, match="outside"):
        conv.convert_to_stress(high + 1)
