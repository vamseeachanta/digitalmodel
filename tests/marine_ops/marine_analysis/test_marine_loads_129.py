"""Repeated 10 s histories and vessel-specific environmental loads."""

from io import StringIO
from types import SimpleNamespace

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_engineering import calm_buoy_fatigue as fatigue
from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    EnvironmentalForces, OCIMFDatabase,
)


CURVE = "DNVGL-OS-E301:studless_chain"
HISTORY = [560, 620, 560, 500, 560]
COLUMN = "A Effective Tension (kN)"


def test_peak_across_boundary():
    csv = StringIO(f"Time (s),{COLUMN}\n" + "".join(
        f"{2.5*i},{value}\n" for i, value in enumerate(HISTORY)))
    result = fatigue.compute_fatigue_life(
        csv, CURVE, nominal_diameter_mm=84, design_life_years=20,
        inspection_interval_safety_factor=3,
    )["A"]
    # One 120 kN cycle per 10 seconds on two circular bars.
    damage = 63115200 * (120000 / (np.pi * 84**2 / 2))**3 / 6e10
    assert result.damage == pytest.approx(damage)
    assert result.fatigue_life_years == pytest.approx(14.981, abs=0.001)


def scatter(probabilities, second):
    return fatigue.ScatterDiagramFatigue(CURVE).compute(
        pd.DataFrame({"Hs": [1, 2], "Tp": [5, 6], "probability": probabilities}),
        {(1, 5): {"A": [500, 600, 500]}, (2, 6): second},
        history_duration_s=10, design_life_years=20, nominal_diameter_mm=84,
    )


def test_scatter_cycle():
    assert scatter([0.5, 0.5], {"A": HISTORY})["A"] == pytest.approx(1.053809)


@pytest.mark.parametrize("p", [[1.01, -0.01], [1, np.nan]])
def test_probability(p):
    with pytest.raises(ValueError):
        scatter(p, {"A": HISTORY})


@pytest.mark.parametrize("second", [{"B": HISTORY}, {"A": []}, {"A": [np.nan]}, {}])
def test_line_coverage(second):
    with pytest.raises(ValueError):
        scatter([0.5, 0.5], second)


@pytest.mark.parametrize("history", [
    np.ma.array([0, 0, 0], mask=True),
    np.ma.array([500, 620, 500], mask=True),
    np.ma.array([500, 620, 500], mask=[False, True, False]),
])
def test_masked_history_cannot_determine_fatigue_life(history):
    with pytest.raises(ValueError, match="tension"):
        fatigue.compute_fatigue_life(
            None, CURVE, design_life_years=20, nominal_diameter_mm=84,
            inspection_interval_safety_factor=3,
            scatter_diagram=pd.DataFrame({"Hs": [1], "Tp": [5], "probability": [1.0]}),
            tension_per_seastate_kN={(1, 5): {"A": history}}, history_duration_s=10,
        )


def test_repeated_history_sample_domain():
    count = fatigue.RainflowFatigue().repeated_cycles
    ranges, counts = count(np.array([500, 620, 500], dtype=np.int32))
    assert ranges.tolist() == [620 - 500]
    assert counts.tolist() == [1]
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1+0j, "bad", "620"):
        with pytest.raises(ValueError, match="tension"):
            count([500, bad, 500])


def test_duplicate_line():
    csv = StringIO(f"Time (s),{COLUMN},{COLUMN}\n0,500,500\n5,620,600\n10,500,500\n")
    with pytest.raises(ValueError, match="uplicate"):
        fatigue.OrcaFlexTensionReader().read_csv_with_time(csv)


def test_curve_variable():
    with pytest.raises(ValueError, match="tension-ratio"):
        fatigue.history_damage(fatigue.MOORING_CURVES["API-RP-2SK:studless_chain"],
                               11083.54, [200], [1])


@pytest.fixture
def database():
    return OCIMFDatabase(StringIO(
        "vessel_type,displacement,heading,CXw,CYw,CMw,CXc,CYc,CMc\n"
        "tanker,50000,60,1,0.8,0.1,1,0.8,0.1\n"
        "bulker,50000,60,1,0.4,0.1,1,0.4,0.1\n"
    ))


def test_vessel_type(database):
    assert database.get_coefficients(60, 50000, "tanker").CYw * 490 == pytest.approx(392)
    assert database.get_coefficients(60, 50000, "bulker").CYw == 0.4
    with pytest.raises(ValueError):
        database.get_coefficients(60, 50000)


def test_coefficient_grid_clips_finite_pairs():
    db = OCIMFDatabase(StringIO(
        "heading,displacement,CXw,CYw,CMw,CXc,CYc,CMc\n"
        "0,100,1,0,0,0,0,0\n90,100,2,0,0,0,0,0\n"
        "0,200,3,0,0,0,0,0\n90,200,4,0,0,0,0,0\n"
    ))
    lookup = db.interpolators["CXw"]
    points = np.array([[-10, 50], [45, 150], [100, 300]], dtype=np.int32)
    # Clipped corners and the mean of all four corners at the centre.
    np.testing.assert_allclose(lookup(points), [1, (1 + 2 + 3 + 4) / 4, 4])
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1+0j, "bad"):
        for pair in ([bad, 150], [45, bad]):
            with pytest.raises(ValueError):
                lookup(pair)
    with pytest.raises(ValueError):
        lookup(points[:, :1])


def test_validation_units(database, monkeypatch):
    monkeypatch.setattr(plt, "show", lambda: None)
    values = dict(wind_fy=392000, wind_mz=9800000, current_mz=20500000)
    EnvironmentalForces(database).plot_validation_chart(values, SimpleNamespace(**values))
    fig = plt.gcf()
    wind, current = fig.axes[:2]
    plt.close(fig)
    assert [p.get_height() for p in wind.patches] == pytest.approx([0, 392, 9.8]*2)
    assert [p.get_height() for p in current.patches] == pytest.approx([0, 0, 20.5]*2)


@pytest.mark.parametrize("method", ["read_csv", "read_csv_with_time"])
def test_bare_tension_headers(method):
    read = getattr(fatigue.OrcaFlexTensionReader(), method)
    with pytest.raises(ValueError, match="Duplicate"):
        read(StringIO("Time (s),A (kN),A (kN)\n0,500,500\n5,600,620\n10,500,500\n"))
    for sample in ("", "NaN", "True", "inf", "1j", "bad"):
        with pytest.raises(ValueError):
            read(StringIO(f"Time (s),A (kN)\n0,{sample}\n5,{sample}\n"))


def test_missing_tension_column():
    reader = fatigue.OrcaFlexTensionReader()
    with pytest.raises(ValueError, match="tension"):
        reader.read_csv_with_time(StringIO("Time (s)\n0\n5\n"))
