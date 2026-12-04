"""Regression checks for the dated BS Class C in-air design curve."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
from digitalmodel.signal_processing.signal_analysis.fatigue.damage import FatigueDamageCalculator
from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves, get_bs_curve


def test_class_c_design_source():
    record = get_library_curve("BS7608:C:air")
    assert record.standard_edition == "2014+A1:2015"
    assert "clause 16.2, Table 18" in record.note


@pytest.mark.parametrize("selector", ["structural", "signal"])
def test_class_c_design_life_and_inverse(selector):
    record = get_library_curve("BS7608:C:air")
    curve = (
        get_bs_curve("C") if selector == "structural"
        else SNCurve("standard", standard="BS", **{"class": "C"})
    )
    # The library switches at the stated (rounded) endurance stress.
    switch = record.switch_stress
    stresses = np.array([40.0, np.nextafter(switch, 0), switch, 120.0])
    np.testing.assert_allclose(curve.get_allowable_cycles(stresses), record.cycles(stresses),
                               rtol=1e-12)
    np.testing.assert_allclose(curve.get_stress_range(record.cycles([40, 120])), [40, 120])
    assert curve.get_allowable_cycles(120) == pytest.approx(record.cycles(120), rel=1e-12)


def test_signal_damage_uses_design_curve_at_branch_switch():
    record = get_library_curve("BS7608:C:air")
    curve = SNCurve("standard", standard="BS", **{"class": "C"})
    stresses = [40.0, record.switch_stress, 120.0]
    cycles = pd.DataFrame({"range": stresses, "count": 1.0})
    damage = FatigueDamageCalculator().calculate_damage(cycles, curve.get_curve_parameters())
    assert damage["total_damage"] == pytest.approx(sum(1 / record.cycles(stresses)), rel=1e-12)


def test_legacy_yaml_cannot_restore_undated_class_c(monkeypatch, tmp_path):
    data = tmp_path / "sn_curves.yaml"
    data.write_text("standards: {BS: {curves: {C: {A: 1.0e12, m: 3, fatigue_limit: 63}}}}")
    monkeypatch.setattr(StandardSNCurves, "_find_sn_data_file", lambda: data)
    monkeypatch.setattr(StandardSNCurves, "_loaded_from_yaml", False)
    monkeypatch.setattr(StandardSNCurves, "BS_CURVES", StandardSNCurves.BS_CURVES.copy())
    actual = get_bs_curve("C").get_allowable_cycles(40.0)
    assert actual == pytest.approx(get_library_curve("BS7608:C:air").cycles(40.0))
