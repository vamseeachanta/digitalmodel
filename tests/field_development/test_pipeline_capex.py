# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Pipeline CAPEX against hand sums. Every rate is a round test number.

Case: L = 1000 m, 100 m joints (9 welds), OD 1 m, wall 0.1 m, density 1000 kg/m3.
Steel area pi*0.1*0.9 = 0.09 pi m2, mass 90 pi te, at 10/te: 900 pi.
Coating area 1000 pi m2 at 2/m2: 2000 pi.
Concrete 0.05 m on a 1.02 m coated pipe: pi*0.05*1.07*1000 = 53.5 pi m3 at 4: 214 pi.
Weld 100 + 1 * pi * 100 mm = 100 + 100 pi each, nine: 900 + 900 pi.
Days 1000/250/(1 - 0.2) + 3 = 8; 8 * 500 + 700 = 4700.
Survey 50 + 20 * 1 km = 70. One HDD landfall 600. Two ends at 80: 160.
Total = 4014 pi + 6430.
"""

import importlib.util
from math import pi
from pathlib import Path

import pytest
from pydantic import ValidationError

from digitalmodel.economics.pipeline_capex import (
    CATEGORIES, PipeCandidate, PipelineRates, PipelineRoute,
    compare_candidates, estimate_capex, sensitivity,
)

EXAMPLE = Path(__file__).resolve().parents[2] / "examples/field_development/pipeline_capex.py"
RATES = PipelineRates(
    currency="USD", basis="illustrative", provenance="round test numbers",
    steel_per_te={"A": 10.0, "B": 20.0}, corrosion_coating_per_m2=2.0, concrete_per_m3=4.0,
    weld_ndt_fixed=100.0, weld_ndt_per_m_mm=1.0,
    vessels={"v": {"day_rate": 500.0, "mobilisation_days": 3.0, "mobilisation_cost": 700.0}},
    survey_fixed=50.0, survey_per_km=20.0, shore_approach={"hdd": 600.0}, tie_in_per_end=80.0,
)
ROUTE = PipelineRoute(length_m=1000.0, joint_length_m=100.0, weather_downtime=0.2,
                      shore_approaches=("hdd",), tie_in_ends=2)
PIPE = PipeCandidate(name="p", grade="A", outer_diameter_m=1.0, wall_thickness_m=0.1,
                     steel_density_kg_m3=1000.0, corrosion_coating_thickness_m=0.01,
                     concrete_thickness_m=0.05, vessel="v", lay_rate_m_per_day=250.0)


def pipe(**changes):
    return PipeCandidate(**{**PIPE.model_dump(), **changes})


def test_breakdown_matches_hand_sums():
    result = estimate_capex(PIPE, ROUTE, RATES)
    assert tuple(result.costs) == CATEGORIES
    assert result.costs == pytest.approx({
        "linepipe": 900 * pi, "corrosion_coating": 2000 * pi, "concrete_coating": 214 * pi,
        "weld_ndt": 900 + 900 * pi, "installation": 4700.0, "survey": 70.0,
        "shore_approach": 600.0, "tie_in": 160.0,
    })
    assert result.total == pytest.approx(4014 * pi + 6430)
    assert result.cost_per_km == pytest.approx(result.total)
    assert (result.weld_count, result.vessel_days) == (9, pytest.approx(8.0))
    assert result.steel_mass_te == pytest.approx(90 * pi)
    assert (result.basis, result.provenance) == ("illustrative", "round test numbers")
    assert "contingency" in result.not_included


def test_no_concrete_no_landfall_no_tie_in():
    route = ROUTE.model_copy(update={"shore_approaches": (), "tie_in_ends": 0})
    costs = estimate_capex(pipe(concrete_thickness_m=0.0), route, RATES).costs
    assert costs["concrete_coating"] == costs["shore_approach"] == costs["tie_in"] == 0.0


def test_candidates_are_ranked_by_total_then_name():
    results = compare_candidates(
        [pipe(name="dear", grade="B"), pipe(name="b"), pipe(name="a")], ROUTE, RATES)
    assert [r.name for r in results] == ["a", "b", "dear"]
    # Grade B costs 10 more per tonne on 90 pi tonnes.
    assert results[2].total - results[0].total == pytest.approx(900 * pi)


@pytest.mark.parametrize("names", [[], ["a", "a"]])
def test_candidate_names_must_be_unique(names):
    with pytest.raises(ValueError, match="unique names"):
        compare_candidates([pipe(name=name) for name in names], ROUTE, RATES)


def test_sensitivity_changes_one_field_only():
    rows = sensitivity(PIPE, ROUTE, RATES, "lay_rate_m_per_day", [250.0, 500.0])
    # Doubling the lay rate saves 2.5 days at 500 per day.
    assert [value for value, _ in rows] == [250.0, 500.0]
    assert rows[0][1].total - rows[1][1].total == pytest.approx(1250.0)
    assert rows[0][1].costs["linepipe"] == rows[1][1].costs["linepipe"]
    # 2 km: 19 welds and twice the pipelay days; end costs are unchanged.
    (_, longer), = sensitivity(PIPE, ROUTE, RATES, "length_m", [2000.0])
    assert (longer.weld_count, longer.vessel_days) == (19, pytest.approx(13.0))
    assert longer.costs["tie_in"] == 160.0
    assert longer.cost_per_km == pytest.approx(longer.total / 2)


@pytest.mark.parametrize("field,values,message", [
    ("name", ["x"], "not a candidate or route field"), ("price", [1], "not a candidate"),
    ("length_m", [], "must not be empty"), ("length_m", [-1.0], "greater than 0"),
    ("wall_thickness_m", [0.5], "half"), ("vessel", ["none"], "no vessel rate for 'none'"),
])
def test_bad_sensitivity_is_refused(field, values, message):
    with pytest.raises(ValueError, match=message):
        sensitivity(PIPE, ROUTE, RATES, field, values)


def test_missing_rates_are_named():
    with pytest.raises(ValueError, match="no steel rate for 'X'; the file has A, B"):
        estimate_capex(pipe(grade="X"), ROUTE, RATES)
    route = ROUTE.model_copy(update={"shore_approaches": ("tunnel",)})
    with pytest.raises(ValueError, match="no shore approach rate for 'tunnel'"):
        estimate_capex(PIPE, route, RATES)


@pytest.mark.parametrize("change", [
    {"weather_downtime": 1.0}, {"weather_downtime": -0.1}, {"tie_in_ends": 3},
    {"length_m": float("nan")}, {"length_m": True}, {"shore_approaches": ("hdd",) * 3},
])
def test_invalid_route_is_refused(change):
    with pytest.raises(ValidationError):
        PipelineRoute(**{**ROUTE.model_dump(), **change})


@pytest.mark.parametrize("change", [
    {"basis": "market"}, {"provenance": " "}, {"currency": ""}, {"survey_per_km": -1.0},
    {"steel_per_te": {}}, {"vessels": {}}, {"escalation": 1.1},
])
def test_invalid_rates_are_refused(change):
    with pytest.raises(ValidationError):
        PipelineRates(**{**RATES.model_dump(), **change})


def test_no_rate_has_a_default():
    optional = {name for name, info in PipelineRates.model_fields.items() if not info.is_required()}
    assert optional == {"shore_approach"}  # Only needed where the route has a landfall.


def test_example_runs_on_its_own_illustrative_rates(capsys, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    spec = importlib.util.spec_from_file_location("pipeline_capex_example", EXAMPLE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    module.main([])
    output = capsys.readouterr().out
    assert output.startswith("Rates: illustrative.")
    # 10 inch: 50 km / 3 km per day / 0.8 + 10 = 30.83 days * 0.2 + 1 = 7.17 million.
    line = next(row for row in output.splitlines() if row.startswith("installation"))
    assert line.split()[1] == "7.17"
    assert list(tmp_path.iterdir()) == []
