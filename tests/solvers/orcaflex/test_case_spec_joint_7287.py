"""Joint and correlated sampling for the solver-neutral case spec (#7287, slice 5).

The scatter table below is synthetic (a test fixture, not a site record). The
values asserted are arithmetic on that table and the sampling properties stated
in McKay, Beckman and Conover (1979) and Iman and Conover (1982).
"""
import copy

import numpy as np
import pytest

from digitalmodel.parametrics.case_spec import (
    CaseSpecError,
    correlated_latin_hypercube,
    joint_table_cases,
    joint_table_sample,
    validate_case_spec,
)

BASE = {
    "case_id": "scr-base",
    "basis": {"status": "synthetic", "statement": "generic example, not a project"},
    "structure": {"type": "steel_catenary_riser", "water_depth_m": 1000.0},
    "line_types": [{"name": "riser-pipe", "outer_diameter_m": 0.3239}],
    "environment": {"wave": {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 0.0}},
    "soil": {"type": "clay", "status": "synthetic"},
    "load_case": {"name": "fatigue", "type": "dynamic"},
    "analysis": {"solver": "neutral", "duration_s": 10800.0},
}
HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
# Synthetic Hs-Tp table as occurrence counts (sum 200); one empty cell.
TABLE = {
    "paths": [HS, TP],
    "cells": [
        {"values": [1.0, 6.0], "weight": 80},
        {"values": [1.0, 8.0], "weight": 40},
        {"values": [3.0, 8.0], "weight": 50},
        {"values": [3.0, 10.0], "weight": 20},
        {"values": [5.0, 10.0], "weight": 10},
        {"values": [5.0, 12.0], "weight": 0},
    ],
}


def test_joint_table_cases_one_per_occupied_cell_with_probability():
    cases = joint_table_cases(BASE, TABLE)
    assert len(cases) == 5  # the zero-weight cell gives no case
    probs = [c["parameters"]["probability"] for c in cases]
    assert probs == pytest.approx([0.40, 0.20, 0.25, 0.10, 0.05])
    assert sum(probs) == pytest.approx(1.0)
    assert cases[2]["environment"]["wave"] == {"hs_m": 3.0, "tp_s": 8.0, "heading_deg": 0.0}
    assert cases[2]["parameters"][HS] == 3.0 and cases[2]["parameters"][TP] == 8.0
    assert len({c["case_id"] for c in cases}) == 5
    for case in cases:
        validate_case_spec(case)
    assert BASE["environment"]["wave"]["hs_m"] == 2.0  # base unchanged


def test_joint_table_sample_is_seeded_and_follows_the_table():
    cases = joint_table_sample(BASE, TABLE, n_samples=4000, seed=3)
    assert len(cases) == 4000
    assert joint_table_sample(BASE, TABLE, n_samples=4000, seed=3) == cases
    assert joint_table_sample(BASE, TABLE, n_samples=4000, seed=4) != cases
    pairs = [(c["parameters"][HS], c["parameters"][TP]) for c in cases]
    assert (5.0, 12.0) not in pairs  # zero weight is never drawn
    share = pairs.count((1.0, 6.0)) / len(pairs)
    # binomial standard error at p = 0.4, n = 4000 is 0.0077; 4 sigma band
    assert share == pytest.approx(0.40, abs=0.031)
    assert {c["parameters"]["seed"] for c in cases} == {3}
    assert [c["parameters"]["sample"] for c in cases[:3]] == [0, 1, 2]
    assert len({c["case_id"] for c in cases}) == 4000


@pytest.mark.parametrize("table", [
    {"paths": [HS], "cells": [{"values": [1.0, 6.0], "weight": 1}]},  # arity
    {"paths": [HS, TP], "cells": [{"values": [1.0, 6.0], "weight": -1}]},
    {"paths": [HS, TP], "cells": [{"values": [1.0, 6.0], "weight": 0}]},  # all zero
    {"paths": [HS, TP], "cells": [{"values": [1.0, 6.0], "weight": float("nan")}]},
    {"paths": [HS, TP], "cells": [{"values": [1.0, 6.0], "weight": 1},
                                  {"values": [1.0, 6.0], "weight": 2}]},  # repeated cell
    {"paths": ["case_id"], "cells": [{"values": ["x"], "weight": 1}]},
    {"paths": [HS, TP], "cells": []},
])
def test_joint_table_rejects_bad_tables(table):
    with pytest.raises(CaseSpecError):
        joint_table_cases(BASE, table)


def _spearman(x, y):
    rx, ry = np.argsort(np.argsort(x)), np.argsort(np.argsort(y))
    return float(np.corrcoef(rx, ry)[0, 1])


def test_correlated_latin_hypercube_keeps_strata_and_induces_rank_correlation():
    ranges = {HS: (1.0, 9.0), TP: (6.0, 16.0)}
    n = 200
    cases = correlated_latin_hypercube(BASE, ranges, correlation=[[1.0, 0.7], [0.7, 1.0]],
                                       n_samples=n, seed=11)
    assert len(cases) == n
    for path, (low, high) in ranges.items():
        strata = sorted(int((c["parameters"][path] - low) / (high - low) * n) for c in cases)
        assert strata == list(range(n))  # one sample per stratum, as without correlation
    hs = [c["parameters"][HS] for c in cases]
    tp = [c["parameters"][TP] for c in cases]
    assert _spearman(hs, tp) == pytest.approx(0.7, abs=0.05)
    again = correlated_latin_hypercube(BASE, ranges, correlation=[[1.0, 0.7], [0.7, 1.0]],
                                       n_samples=n, seed=11)
    assert again == cases
    assert cases[0]["parameters"]["correlation"] == [[1.0, 0.7], [0.7, 1.0]]


def test_correlated_latin_hypercube_negative_and_identity():
    ranges = {HS: (1.0, 9.0), TP: (6.0, 16.0)}
    neg = correlated_latin_hypercube(BASE, ranges, correlation=[[1.0, -0.5], [-0.5, 1.0]],
                                     n_samples=300, seed=2)
    assert _spearman([c["parameters"][HS] for c in neg],
                     [c["parameters"][TP] for c in neg]) == pytest.approx(-0.5, abs=0.06)
    ident = correlated_latin_hypercube(BASE, ranges, correlation=[[1.0, 0.0], [0.0, 1.0]],
                                       n_samples=300, seed=2)
    assert abs(_spearman([c["parameters"][HS] for c in ident],
                         [c["parameters"][TP] for c in ident])) < 0.06


@pytest.mark.parametrize("matrix", [
    [[1.0, 0.7], [0.6, 1.0]],          # not symmetric
    [[1.0, 1.2], [1.2, 1.0]],          # outside [-1, 1]
    [[2.0, 0.0], [0.0, 1.0]],          # diagonal not 1
    [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],  # wrong size
])
def test_correlated_latin_hypercube_rejects_bad_matrices(matrix):
    with pytest.raises(CaseSpecError):
        correlated_latin_hypercube(BASE, {HS: (1.0, 9.0), TP: (6.0, 16.0)},
                                   correlation=matrix, n_samples=20, seed=1)


def test_correlated_latin_hypercube_rejects_non_positive_definite():
    three = {HS: (1.0, 9.0), TP: (6.0, 16.0), "environment.wave.heading_deg": (0.0, 360.0)}
    matrix = [[1.0, 0.9, -0.9], [0.9, 1.0, 0.9], [-0.9, 0.9, 1.0]]
    with pytest.raises(CaseSpecError, match="positive definite"):
        correlated_latin_hypercube(BASE, three, correlation=matrix, n_samples=20, seed=1)
    base = copy.deepcopy(BASE)
    assert base == BASE


def test_repeated_draws_have_independent_parameter_records():
    path = "environment.wave"
    table = {"paths": [path], "cells": [{"values": [{"hs_m": 4, "tp_s": 8}], "weight": 1}]}
    first, second = joint_table_sample(BASE, table, n_samples=2, seed=1)
    first["parameters"][path]["hs_m"] = 1
    assert second["parameters"][path]["hs_m"] == 4
    assert second["environment"]["wave"]["hs_m"] == 4


def test_repeated_target_rows_are_singular():
    ranges = {HS: (1, 9), TP: (6, 16), "environment.wave.heading_deg": (0, 360)}
    matrix = [[1, .3, .3], [.3, 1, 1], [.3, 1, 1]]
    with pytest.raises(CaseSpecError, match="positive definite"):
        correlated_latin_hypercube(BASE, ranges, correlation=matrix, n_samples=20, seed=1)


@pytest.mark.parametrize("n, seed", [(3, 3), (4, 24)])
def test_redraw_singular_scores_preserves_seed_and_strata(n, seed):
    ranges = {HS: (1, 9), TP: (6, 16)}
    options = dict(correlation=[[1, -.5], [-.5, 1]], n_samples=n, seed=seed)
    cases = correlated_latin_hypercube(BASE, ranges, **options)
    assert cases == correlated_latin_hypercube(BASE, ranges, **options)
    for path, (lo, hi) in ranges.items():
        strata = [int(n * (c["parameters"][path] - lo) / (hi - lo)) for c in cases]
        assert sorted(strata) == list(range(n))
