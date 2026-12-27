"""Synthetic logs and wells, with half-foot samples and piecewise linear rates."""
from datetime import datetime, timedelta

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.reservoir.analysis import LogAnalysis, LogCurve, PerformanceAnalysis
from digitalmodel.marine_ops.reservoir.legacy_migration import create_migration_report, extract_legacy_data_patterns
from digitalmodel.marine_ops.reservoir.modeling import ProductionData


def logs(phi=(.2, .2, .2), units="fraction", step=.5, rt=2.5):
    log = LogAnalysis("A")
    depths = 1000 + np.arange(3) * step
    log.add_curve(LogCurve("NPHI", depths, np.array(phi), units))
    log.add_curve(LogCurve("RHOB", depths, 2.65 - 1.65 * np.array(phi) * (.01 if units == "%" else 1), "g/cm3"))
    log.add_curve(LogCurve("RT", 1000 + np.arange(3) * .5, np.full(3, rt), "ohm-m"))
    return log


@pytest.mark.parametrize("count", [2, 3])
def test_shifted_resistivity(count):
    log = logs((.12, .04, .04))
    log.add_curve(LogCurve("RT", 1000.25 + np.arange(count) * .5, np.full(count, 100), "ohm-m"))
    pay = log.calculate_net_pay()
    assert pay["net_thickness"] == 0  # First overlapping porosity = (.12 + .04)/2.
    assert pay["gross_thickness"] == 1


def test_neutron_percent():
    log = logs((20, 20, 20), "%")
    assert log.calculate_porosity_from_logs() == pytest.approx([.2] * 3)
    assert log.calculate_net_pay()["net_thickness"] == 0
    with pytest.raises(ValueError):
        logs(units="m").calculate_porosity_from_logs()


def test_no_pay_beyond_logs():
    log = logs(step=.4)
    assert log.calculate_net_pay()["net_thickness"] == 0
    assert log.petrophysical_results["porosity"]["depth"].tolist() == [1000, 1000.5]


def test_replaced_rt():
    log = logs(rt=40)
    assert log.calculate_net_pay()["net_thickness"] == 1.5
    log.add_curve(LogCurve("RT", np.array([1000., 1001.]), np.array([2.5, 2.5]), "ohm-m"))
    assert log.calculate_net_pay()["net_thickness"] == 0


@pytest.mark.parametrize("rw", [0, False, np.nan])
def test_invalid_water(rw):
    with pytest.raises((ValueError, TypeError)):
        logs().calculate_water_saturation(rw)


def rate(well, day, value):
    return ProductionData(well, datetime(2026, 1, 1) + timedelta(days=day), value)


def test_irregular_analog():
    perf = PerformanceAnalysis()
    perf.add_production_data("A", [rate("A", 10, 0), rate("A", 0, 100), rate("A", 1, 90)])
    assert perf.calculate_eur_by_analogy("B", ["A"])["mean_eur"] == 95 + 45 * 9


def test_requested_well():
    report = create_migration_report(["A"], pd.DataFrame(dict(UWI=["A", "B"], Depth=[1, 2])),
                                     pd.DataFrame(dict(UWI=["A", "B"], TOP=[1000, 2000], BASE=[1010, 2100])))
    assert "Total Wells: 1" in report and "Average Thickness: 10.0 ft" in report


@pytest.mark.parametrize("base", [990, np.inf])
def test_invalid_base(base):
    with pytest.raises(ValueError):
        extract_legacy_data_patterns(pd.DataFrame(), pd.DataFrame(dict(TOP=[1000], BASE=[base])))
