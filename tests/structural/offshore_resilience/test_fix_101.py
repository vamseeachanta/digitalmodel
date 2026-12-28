"""Boundary cases for platform installation and asset monitoring."""
import math

import pytest

from digitalmodel.structural.offshore_resilience.installation_checklist import (
    ChecklistStatus, FoundationType, build_wind_foundation_checklist,
)
from digitalmodel.structural.offshore_resilience.lifecycle_planning import (
    DecomFlagSeverity, decom_flags_for_design_choices,
)
from digitalmodel.structural.offshore_resilience.minimum_facility import (
    InstallationMethod, MinimumFacilityPlatform,
)
from digitalmodel.structural.offshore_resilience.structural_health import (
    AssetType, MeasurementType, SensorConfig, build_alert_thresholds,
)


def test_us_pile_depth():
    flag, = decom_flags_for_design_choices(False, "leave_in_situ", 2, False)
    # 30 CFR 250.1728, 15 ft x 0.3048 m/ft
    for term in ("250.1728", "15 ft", "4.572 m", "below", "approval"):
        assert term in flag.mitigation


def test_connector_flag():
    with pytest.raises(ValueError, match="connector"):
        decom_flags_for_design_choices(True, "cut", 2, "false")
    flag, = decom_flags_for_design_choices(True, "cut", 2, False)
    assert flag.severity == DecomFlagSeverity.HIGH


@pytest.mark.parametrize("weight", [-100, math.nan, math.inf])
def test_invalid_weight(weight):
    with pytest.raises(ValueError, match="jacket_weight"):
        MinimumFacilityPlatform("wellhead", 400, weight, (50, 300), InstallationMethod.CRANE_BARGE,
                                300, 4, 20, True)


@pytest.mark.parametrize("bad", [None, False, math.nan, "0.04"])
def test_stale_checklist(bad):
    checklist = build_wind_foundation_checklist(FoundationType.JACKET)
    for item, value in zip(checklist.items, [1000, 1.5, 1000, .04], strict=True):
        item.set_value(value)
    assert checklist.is_complete and checklist.pass_count == 4
    damage = checklist.items[-1]
    with pytest.raises((TypeError, ValueError)):
        damage.set_value(bad)
    assert damage.status == ChecklistStatus.PENDING and damage.actual_value is None
    assert not checklist.is_complete


@pytest.mark.parametrize("years,budget", [(0, .8), (20, 80), (20, math.nan), (20, 0)])
def test_invalid_budget(years, budget):
    with pytest.raises(ValueError):
        build_alert_thresholds(AssetType.FIXED_PLATFORM, years, budget)


def test_budget_pace():
    rates = build_alert_thresholds(AssetType.FIXED_PLATFORM, 20, .8)
    assert rates.fatigue_rate_warning == pytest.approx(.8 / 20)
    assert rates.fatigue_rate_critical == pytest.approx(.064)


def test_sensor_threshold():
    with pytest.raises(ValueError, match="critical_threshold"):
        SensorConfig("A", MeasurementType.ACCELERATION, "deck", 100, .2, math.nan)
