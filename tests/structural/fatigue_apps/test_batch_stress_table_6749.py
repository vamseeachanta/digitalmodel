"""Batch tension-stress converters need an explicit table and refuse values off it (#6749)."""

from datetime import datetime, timedelta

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
