"""Regression checks for the API 5L static comparison."""

import json
import math
from itertools import product

import pytest

from scripts.capabilities import build_line_pipe_sweep as sweep

# The module fixture solves the full 1,620-row sweep: 43 s on an idle core,
# and past the 60 s gate limit with four busy workers.
pytestmark = pytest.mark.timeout(300)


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
    independent = [i for i, c in enumerate(table["checks"]) if not c["api_proxy"]]
    for row in table["rows"]:
        assert not row["errors"]
        # Only the DNV propagation equation has a stated range here.
        assert {u["check"] for u in row["unsupported"]} <= {5}
        walls = table["pipes"][str(row["nps"])]["walls"]
        required = row["required_mm"]
        assert len(required) == len(row["utilisation"]) == 12
        for i, check in enumerate(table["checks"]):
            assert len(row["utilisation"][i]) == len(walls)
            for j, wall in enumerate(walls):
                u = row["utilisation"][i][j]
                if u is not None and required[i] is not None:
                    assert (u <= 1) == (wall["mm"] >= required[i])
            indices = row["governing_by_code"][check["code"]]
            assert indices is None or all(
                table["checks"][k]["code"] == check["code"]
                and required[k] >= (required[i] or 0)
                for k in indices
            )
        known = [i for i in independent if required[i] is not None]
        largest = max(required[i] for i in known)
        assert row["governing_supported"] == [
            i for i in known if required[i] == largest
        ]
        assert row["governing"] == (
            row["governing_supported"] if len(known) == len(independent) else None
        )
        for j, wall in enumerate(walls):
            values = [u[j] for u in row["utilisation"]]
            if any(u is not None and u > 1 for u in values):
                assert row["passing"][j] is False
            elif None in values:
                assert row["passing"][j] is None
            else:
                assert row["passing"][j] is True
        first = next((j for j, p in enumerate(row["passing"]) if p is not False), None)
        expected = first if first is not None and row["passing"][first] else None
        assert row["lightest"] == expected


def _row(table, nps, grade, pressure, depth):
    return next(
        r
        for r in table["rows"]
        if (r["nps"], r["grade"], r["pressure_mpa"], r["depth_m"])
        == (nps, grade, pressure, depth)
    )


# Independent equations use gamma_SC=1.14 for other limit states. Assumed
# DNV-OS-F101 (October 2013) locations are Sec. 5 D401/D501, Eqs. 5.10-5.16
# and Table 5-3. The exact numbering remains unverified.
# SI, MPa and mm. See docs/domains/line-pipe-sweep-basis.md for hand checks.
def _api_collapse(D, t, smys, p_e, E=207e3, nu=0.3, f_o=0.70):
    p_el = 2 * E * (t / D) ** 3 / (1 - nu**2)
    p_y = 2 * smys * t / D
    return p_e / (f_o * p_el * p_y / math.hypot(p_el, p_y))


def _dnv_collapse(D, t, smys, p_e, E=207e3, nu=0.3, f_0=0.005):
    t1 = 0.875 * t
    f_y = 0.96 * smys
    p_el = 2 * E * (t1 / D) ** 3 / (1 - nu**2)
    p_p = f_y * 2 * t1 / D
    lo, hi = 0.0, min(p_el, p_p)
    for _ in range(200):
        mid = (lo + hi) / 2
        g = (mid - p_el) * (mid**2 - p_p**2) - mid * p_el * p_p * f_0 * D / t1
        lo, hi = (mid, hi) if g > 0 else (lo, mid)
    return p_e * 1.14 * 1.15 / lo


def _dnv_propagation(D, t, smys, p_e):
    return p_e * 1.14 * 1.15 / (35 * 0.96 * smys * (t / D) ** 2.5)


def test_worked_pipe_matches_all_twelve_checks(table):
    row = _row(table, 12, "X65 (worked)", 30, 1500)
    walls = table["pipes"]["12"]["walls"]
    assert walls[4]["mm"] == 12.7
    assert [None if t is None else round(t, 3) for t in row["required_mm"]] == [
        14.622,
        12.679,
        23.009,
        15.417,
        13.670,
        None,  # D/t2 = 14.2 at the solved wall, outside 15 < D/t2 < 45
        *([15.055, 12.679, 23.009] * 2),
    ]
    assert [round(u[4], 3) for u in row["utilisation"]] == [
        1.159,
        0.996,
        4.163,
        1.223,
        1.216,
        4.312,
        *([1.185, 0.996, 4.163] * 2),
    ]
    p_e = 1025 * 9.81 * 1500 / 1e6
    D, smys = 323.85, 448.16
    assert row["utilisation"][1][4] == pytest.approx(_api_collapse(D, 12.7, smys, p_e))
    assert row["utilisation"][4][4] == pytest.approx(
        _dnv_collapse(D, 12.7, smys, p_e), rel=1e-6
    )
    assert row["utilisation"][5][4] == pytest.approx(
        _dnv_propagation(D, 12.7, smys, p_e)
    )
    # Every wall from 25.4 mm up has D/t2 < 15: no recommendation is made.
    assert row["passing"] == [False] * 8 + [None] * 3
    assert row["lightest"] is None and row["governing"] is None
    assert row["governing_supported"] == [2]
    assert {u["wall_mm"] for u in row["unsupported"]} == {None, 6.35, 25.4, 28.575, 33.3248}


def test_regressions_for_previous_false_passes(table):
    p_e = 1025 * 9.81 * 500 / 1e6
    # DNV propagation without alpha_U passed NPS 10 X60 SCH 60 at 0.971.
    row = _row(table, 10, "X60", 30, 500)
    j = [w["mm"] for w in table["pipes"]["10"]["walls"]].index(12.7)
    assert row["utilisation"][5][j] == pytest.approx(
        _dnv_propagation(273.05, 12.7, 415, p_e)
    )
    assert round(row["utilisation"][5][j], 3) == 1.013
    assert row["passing"][j] is False
    # API collapse at f_o = 0.80 instead of 0.70 understated utilisation.
    row = _row(table, 12, "X65 (worked)", 30, 1500)
    assert row["utilisation"][1][4] / _api_collapse(
        323.85, 12.7, 448.16, 1025 * 9.81 * 1500 / 1e6, f_o=0.80
    ) == pytest.approx(0.80 / 0.70)
    # DNV collapse on t2 and SMYS gave 0.847 at 12.7 mm; the t1 basis fails.
    assert row["utilisation"][4][4] > 1


def test_worked_pipe_at_500_m_selects_sch_80(table):
    row = _row(table, 12, "X65 (worked)", 30, 500)
    walls = table["pipes"]["12"]["walls"]
    assert row["governing"] == [3]
    assert round(row["required_mm"][3], 3) == 15.417
    assert walls[row["lightest"]] == {"labels": ["SCH 80"], "mm": 17.4752}


def test_asme_tie_and_no_passing_schedule(table):
    row = _row(table, 36, "B", 30, 10)
    assert row["governing"] is None
    assert row["governing_supported"] == [6, 9]
    assert row["passing"] == [False] * 5
    assert row["lightest"] is None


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
    assert row["lightest"] is None
    assert row["utilisation"][3][5] > 0
    assert row["errors"] == [
        {"wall_mm": mm, "check": 3, "error": "ArithmeticError: example failure"}
        for mm in (None, 12.7)
    ]


@pytest.mark.parametrize("value", [0.7, 1.2])
def test_no_unbracketed_answer(value):
    with pytest.raises(ValueError, match="bracket"):
        sweep.required_wall(lambda mm: value, 323.85)
