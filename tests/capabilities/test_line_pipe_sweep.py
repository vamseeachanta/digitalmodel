"""Regression checks for the API 5L static comparison."""

import json
from itertools import product

import pytest

from scripts.capabilities import build_line_pipe_sweep as sweep


@pytest.fixture(scope="module")
def table():
    return json.loads(json.dumps(sweep.sweep(), allow_nan=False))


def test_complete_grid_and_schedule_aliases(table):
    sizes = [4, 5, 6, 8, 10, 12, *range(14, 37, 2)]
    profiles = [
        "B",
        "X42",
        "X46",
        "X52",
        "X56",
        "X60",
        "X65",
        "X70",
        "X80",
        "X65 (worked)",
    ]
    expected = list(product(sizes, profiles, [5, 15, 30], [10, 500, 1500]))
    assert [
        (r["nps"], r["grade"], r["pressure_mpa"], r["depth_m"]) for r in table["rows"]
    ] == expected
    assert table["grades"]["X65"] == {"smys_mpa": 450, "smts_mpa": 535}
    assert table["grades"]["X65 (worked)"] == {"smys_mpa": 448.16, "smts_mpa": 530.9}
    for nps in sizes:
        walls = table["pipes"][str(nps)]["walls"]
        assert [w["mm"] for w in walls] == sorted(set(w["mm"] for w in walls))
        assert {s for w in walls for s in w["labels"]} == set(
            sweep.catalog.available_schedules(nps)
        )


def test_all_passing_decisions_and_governing_checks(table):
    assert [i for i, c in enumerate(table["checks"]) if c["api_proxy"]] == [
        7,
        8,
        10,
        11,
    ]
    assert table["combined_loading"]["API-RP-1111"].startswith("not covered")
    assert table["combined_loading"]["DNV-ST-F101"].startswith("excluded")
    for row in table["rows"]:
        assert not row["errors"]
        walls = table["pipes"][str(row["nps"])]["walls"]
        required = row["required_mm"]
        assert len(required) == len(row["utilisation"]) == 12
        for i, check in enumerate(table["checks"]):
            assert len(row["utilisation"][i]) == len(walls)
            for j, wall in enumerate(walls):
                assert (row["utilisation"][i][j] <= 1) == (wall["mm"] >= required[i])
            indices = row["governing_by_code"][check["code"]]
            assert all(
                table["checks"][k]["code"] == check["code"]
                and required[k] >= required[i]
                for k in indices
            )
        assert row["governing"] == [
            i
            for i, t in enumerate(required)
            if t == max(required) and not table["checks"][i]["api_proxy"]
        ]
        assert row["passing"] == [wall["mm"] >= max(required) for wall in walls]


def test_worked_pipe_matches_all_twelve_original_checks(table):
    row = next(
        r
        for r in table["rows"]
        if r["grade"] == "X65 (worked)"
        and r["nps"] == 12
        and r["pressure_mpa"] == 30
        and r["depth_m"] == 1500
    )
    walls = table["pipes"]["12"]["walls"]
    assert walls[4]["mm"] == 12.7
    assert [round(t, 3) for t in row["required_mm"]] == [
        14.622,
        11.963,
        23.009,
        15.417,
        11.907,
        22.401,
        *([15.055, 11.963, 23.009] * 2),
    ]
    assert [round(u[4], 3) for u in row["utilisation"]] == [
        1.159,
        0.872,
        4.163,
        1.223,
        0.847,
        4.132,
        *([1.185, 0.872, 4.163] * 2),
    ]
    assert walls[row["passing"].index(True)] == {
        "labels": ["SCH 120", "XXS"],
        "mm": 25.4,
    }


def test_asme_tie_and_no_passing_schedule(table):
    row = next(
        r
        for r in table["rows"]
        if r["grade"] == "B"
        and r["nps"] == 36
        and r["pressure_mpa"] == 30
        and r["depth_m"] == 10
    )
    assert row["governing"] == [6, 9]
    assert not any(row["passing"])


def test_failed_solver_and_wall_are_recorded(monkeypatch):
    original = sweep.WallThicknessAnalyzer.perform_analysis

    def failing(self):
        if self.code == sweep.DesignCode.DNV_ST_F101 and self.loads.internal_pressure:
            if self.geometry.wall_thickness in (0.0001, 0.0127):
                raise ArithmeticError("example failure")
        return original(self)

    monkeypatch.setattr(sweep.WallThicknessAnalyzer, "perform_analysis", failing)
    monkeypatch.setattr(sweep, "SIZES", [12])
    monkeypatch.setattr(sweep, "GRADES", ())
    row = sweep.sweep()["rows"][0]
    assert row["governing"] is None
    assert row["governing_by_code"]["DNV-ST-F101"] is None
    assert row["required_mm"][3] is None
    assert row["utilisation"][3][4] is row["passing"][4] is None
    assert row["utilisation"][3][5] > 0
    assert row["errors"] == [
        {"wall_mm": mm, "check": 3, "error": "ArithmeticError: example failure"}
        for mm in (None, 12.7)
    ]


@pytest.mark.parametrize("value", [0.7, 1.2])
def test_no_unbracketed_answer(value):
    with pytest.raises(ValueError, match="bracket"):
        sweep.required_wall(lambda mm: value, 323.85)
