"""Report revision H, floating_wind.tradespace, worked by hand (#7105)."""

import statistics

import pytest

from digitalmodel.floating_wind import tradespace as ts
from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
from digitalmodel.floating_wind.screening import LoadCase, ScreeningCriteria, screen_concept
from digitalmodel.orcaflex.batch_parametric import ParameterSweep

BASE = {"diameter": 15.0, "draft": 120.0, "steel_mass_t": 3000.0}
OBJ = [("steel_mass_t", "min"), ("governing_margin", "max")]


@pytest.fixture(scope="module")
def results():
    return screen_concept(
        "spar", BASE,
        [ParameterSweep(name="steel_mass_t", values=[2500.0, 3000.0, 3500.0]),
         ParameterSweep(name="draft", values=[110.0, 130.0])],
        IEA_15MW_RNA,
        [LoadCase(name="operational", hs_m=3.0, tp_s=10.0, steady_load_kN=1500.0)],
        ScreeningCriteria(mooring_stiffness_kN_per_m=100.0, max_offset_m=30.0))


def brute_front(records, objectives):
    """Independent non-dominated filter (second implementation)."""
    def better_or_equal(a, b):
        return all((a[k] <= b[k]) if d == "min" else (a[k] >= b[k]) for k, d in objectives)

    def strictly(a, b):
        return any((a[k] < b[k]) if d == "min" else (a[k] > b[k]) for k, d in objectives)

    return [r["case_id"] for r in records
            if not any(better_or_equal(o, r) and strictly(o, r) for o in records if o is not r)]


def test_pareto_front_matches_independent_filter(results):
    records = ts.metric_records(results)
    front = [r["case_id"] for r in ts.pareto_front(results, OBJ)]
    assert front == brute_front(records, OBJ)
    # At each steel mass the 130 m draft has the larger margin, so the 110 m
    # variants are dominated; the 130 m variants trade mass against margin.
    assert front == ["case_0001", "case_0003", "case_0005"]
    assert all(r["param_draft"] == 130.0 for r in ts.pareto_front(results, OBJ))


def test_correlation_matches_statistics_module(results):
    cols = ["param_steel_mass_t", "param_draft", "governing_margin", "GM_m"]
    cmap = ts.correlation_map(results, columns=cols)
    records = ts.metric_records(results)
    for a in cols:
        for b in cols:
            ref = statistics.correlation([r[a] for r in records], [r[b] for r in records])
            assert cmap[a][b] == pytest.approx(ref, abs=1e-12)
    # Full factorial: the two swept parameters are uncorrelated by construction.
    assert cmap["param_steel_mass_t"]["param_draft"] == pytest.approx(0.0, abs=1e-15)


def test_f20_unknown_objective_key_is_refused(results):
    with pytest.raises(ValueError, match="steel_mas"):
        ts.pareto_front(results, [("steel_mas", "min")])


def test_f21_unknown_correlation_column_is_refused(results):
    with pytest.raises(ValueError, match="nope"):
        ts.correlation_map(results, columns=["param_draft", "nope"])
