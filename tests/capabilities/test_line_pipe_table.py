"""The compact line pipe table against the 1,620-row sweep and the direct calculation."""

import copy as copy_module
import math
import random
import shlex
from datetime import datetime, timedelta

import numpy as np

import pytest

from digitalmodel.structural.analysis import line_pipe_table as lpt
from scripts.capabilities import build_line_pipe_sweep as sweep
from scripts.capabilities import build_line_pipe_table as build


@pytest.fixture(scope="module")
def table():
    return lpt.load_table()


@pytest.fixture(scope="module")
def old_rows():
    return sweep.sweep()["rows"]


def test_table_extent_size_and_grid_test(table):
    sizes = [s["nps"] for s in table["sizes"]]
    assert sizes == [2, 2.5, 3, 3.5, 4, 5, 6, 8, *range(10, 49, 2)]
    assert sum(len(s["walls"]) for s in table["sizes"]) == 300
    assert [s["nps"] for s in table["sizes"] if not s["walls"]] == [38, 40, 44, 46]
    assert len(table["grades"]) == 10
    assert {5, 15, 30} <= set(table["pressures_mpa"])
    assert {10, 500, 1500} <= set(table["depths_m"])
    assert lpt.TABLE_PATH.stat().st_size < 1_000_000
    report = table["grid_test"]
    assert report["largest"]["error"] < 0.01
    assert report["answered_where_direct_has_none"] == 0


def _unit9(value):
    """One unit in the 9th significant figure, with float slack."""
    return 1.000001 * 10 ** (math.floor(math.log10(abs(value))) - 8) if value else 0


# The old_rows fixture solves the full 1,620-row sweep (43 s idle).
@pytest.mark.timeout(300)
def test_listed_points_equal_the_1620_sweep_rows(table, old_rows):
    assert len(old_rows) == 1620
    for row in old_rows:
        got = lpt.lookup(
            row["grade"],
            row["pressure_mpa"],
            row["depth_m"],
            nps=row["nps"],
            named_only=True,
            table=table,
        )
        assert got["status"] == "listed"
        assert got["required_mm"] == row["required_mm"]
        for new, old in zip(got["utilisation"], row["utilisation"], strict=True):
            assert [u is None for u in new] == [u is None for u in old]
            # The sweep keeps 9 significant figures; load * k may land one
            # unit away in the 9th figure (18 of 137,430 values).
            assert all(
                abs(float(f"{a:.9g}") - b) <= _unit9(b)
                for a, b in zip(new, old)
                if b is not None
            )
        for key in (
            "passing",
            "lightest",
            "governing",
            "governing_supported",
            "governing_by_code",
        ):
            assert got[key] == row[key], key
        assert {
            (u["check"], u["wall_mm"]) for u in row["unsupported"] if u["wall_mm"]
        } == {
            (c, w["mm"])
            for c, values in enumerate(got["utilisation"])
            for w, u in zip(got["walls"], values)
            if u is None
        }


def test_200_random_in_between_points_match_the_direct_calculation(table):
    rng = random.Random(20261231)
    ods = [s["od_mm"] for s in table["sizes"]]
    p, d = table["pressures_mpa"], table["depths_m"]
    answered = largest = 0
    for _ in range(200):
        k = rng.randrange(len(ods) - 1)
        od = ods[k] + rng.uniform(0.02, 0.98) * (ods[k + 1] - ods[k])
        grade = rng.choice(list(table["grades"]))
        pressure = math.exp(rng.uniform(math.log(p[0]), math.log(p[-1])))
        depth = math.exp(rng.uniform(math.log(d[0]), math.log(d[-1])))
        got = lpt.lookup(grade, pressure, depth, od_mm=od, table=table)
        assert got["status"] == "interpolated" and "diameter" in got["interpolated"]
        assert got["direct"].startswith(
            "python scripts/capabilities/build_line_pipe_table.py --direct"
        )
        assert "walls" not in got
        exact = build.direct(od, grade, pressure, depth)
        for t, reason, ref in zip(
            got["required_mm"], got["reasons"], exact, strict=True
        ):
            if t is None:
                assert reason
                continue
            assert ref["required_mm"] is not None, (od, grade, pressure, depth, ref)
            answered += 1
            largest = max(largest, abs(t / ref["required_mm"] - 1))
    assert largest < 0.01
    assert answered > 0.85 * 200 * 12


def _series_pair(table, check, test):
    """First size, grade and node pair of a stored series that satisfies ``test``."""
    nodes = table[
        "pressures_mpa"
        if table["checks"][check]["load"] == "pressure_mpa"
        else "depths_m"
    ]
    for k, size in enumerate(table["sizes"]):
        for g, grade in enumerate(table["grades"]):
            codes = table["required"][check][k][g]
            for i in range(len(nodes) - 1):
                if test(size["od_mm"], codes[i], codes[i + 1]):
                    return size, grade, math.sqrt(nodes[i] * nodes[i + 1])
    raise AssertionError("no such series")


def _ratio(od, code):
    return od / (code / 1e7)


@pytest.mark.parametrize("check, boundary", [(5, 45.0), (5, 15.0), (0, 15.0)])
def test_no_answer_across_a_switch_or_validity_limit(table, check, boundary):
    def straddles(od, a, b):
        if a < 0 or b < 0:
            return (
                a != b
                and (a < 0) != (b < 0)
                and check == 5
                and (
                    _ratio(od, max(a, b)) > 30
                    if boundary == 45.0
                    else _ratio(od, max(a, b)) < 30
                )
            )
        return (_ratio(od, a) <= boundary) != (_ratio(od, b) <= boundary)

    size, grade, mid = _series_pair(table, check, straddles)
    load = (
        {"pressure_mpa": mid, "depth_m": 500}
        if check == 0
        else {"pressure_mpa": 15, "depth_m": mid}
    )
    got = lpt.lookup(
        grade, load["pressure_mpa"], load["depth_m"], nps=size["nps"], table=table
    )
    assert got["status"] == "interpolated"
    assert got["required_mm"][check] is None
    assert got["reasons"][check] in (
        "no result at a neighbouring grid point",
        f"crosses D/t = {boundary:g} between grid points",
    )
    assert "direct" in got


def test_no_answer_across_a_limit_between_table_sizes(table):
    # t/D does not depend on scale, so neighbouring sizes rarely straddle a
    # limit at one load. Move one stored NPS 2.5 wall to D/t = 16 while NPS 2
    # stays at D/t <= 15 (API RP 1111 burst branch).
    copy = copy_module.deepcopy(table)
    i, g = copy["pressures_mpa"].index(42.17), list(copy["grades"]).index("X52")
    nps2, nps25 = copy["sizes"][0]["od_mm"], copy["sizes"][1]["od_mm"]
    assert nps2 / (copy["required"][0][0][g][i] / 1e7) <= 15
    copy["required"][0][1][g][i] = round(nps25 / 16 * 1e7)
    got = lpt.lookup("X52", 42.17, 500, od_mm=66.0, table=copy)
    assert got["required_mm"][0] is None
    assert got["reasons"][0] == "crosses D/t = 15 between table sizes"
    assert lpt.lookup("X52", 42.17, 500, od_mm=66.0, table=table)["required_mm"][0] > 0


@pytest.mark.parametrize(
    "kwargs, reason",
    [
        ({"od_mm": 50.0}, "od_mm 50 outside"),
        ({"od_mm": 1300.0}, "od_mm 1300 outside"),
        ({"nps": 1}, "NPS 1 is not a table size"),
        ({"nps": 12, "pressure_mpa": 60}, "pressure_mpa 60 outside"),
        ({"nps": 12, "depth_m": 5}, "depth_m 5 outside"),
        ({"nps": 12, "grade": "X90"}, "grade 'X90' is not in the table"),
    ],
)
def test_no_answer_outside_the_table(table, kwargs, reason):
    args = {"grade": "X65", "pressure_mpa": 15, "depth_m": 500, **kwargs}
    got = lpt.lookup(
        args.pop("grade"),
        args.pop("pressure_mpa"),
        args.pop("depth_m"),
        table=table,
        **args,
    )
    assert got["status"] == "outside the table"
    assert got["reason"].startswith(reason)
    assert "required_mm" not in got


def test_listed_size_between_grid_loads_has_exact_wall_utilisations(table):
    got = lpt.lookup("X60", 17.3, 812.0, nps=10, table=table)
    assert got["status"] == "interpolated"
    assert got["interpolated"] == ["depth_m", "pressure_mpa"]
    pipe = {"od_mm": 273.05, "walls": got["walls"]}
    steel = build._steel("X60", table["grades"]["X60"])
    for check, values in zip(sweep.CHECKS, got["utilisation"], strict=True):
        load = 17.3 if check["state"] == "pressure" else 812.0
        _, direct, _, _ = sweep.evaluate(pipe, steel, check, load)
        for actual, expected in zip(values, direct, strict=True):
            if expected is None:
                assert actual is None
            else:
                assert actual == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("load", [5, 3001, math.nan, math.inf, -math.inf])
def test_interpolation_rejects_invalid_load_before_indexing(table, load):
    with pytest.raises(ValueError, match="load"):
        lpt.interpolate_load(
            table["depths_m"], table["required"][1][9][6], load, 1e7, 323.85, []
        )


INVALID = (
    True,
    np.bool_(True),
    np.ma.masked,
    np.ma.array(1, mask=True),
    None,
    math.nan,
    math.inf,
    timedelta(days=1),
    datetime(2020, 1, 1),
    np.timedelta64(1, "D"),
    np.datetime64("2020-01-01"),
    1 + 0j,
    "1",
    "bad",
)


@pytest.mark.parametrize(
    "field", ["nodes", "codes", "load", "scale", "od_mm", "boundaries"]
)
def test_interpolation_checks_every_input(field):
    args = dict(nodes=[1, 2], codes=[1, 2], load=1, scale=1, od_mm=30, boundaries=[])
    for bad in INVALID:
        args[field] = [bad, 2] if field in ("nodes", "codes", "boundaries") else bad
        with pytest.raises((TypeError, ValueError)):
            lpt.interpolate_load(**args)


@pytest.mark.parametrize(
    "nodes,codes",
    [
        ([], []),
        ([1, 1], [1, 2]),
        ([2, 1], [1, 2]),
        ([0, 2], [1, 2]),
        ([1, 2], []),
        ([1, 2], [None, None]),
        ([1, 2], [1, 0]),
        ([1, 2], [1, -3]),
    ],
)
def test_interpolation_refuses_invalid_series(nodes, codes):
    with pytest.raises(ValueError):
        lpt.interpolate_load(nodes, codes, 1, 1, 30, [])


@pytest.mark.parametrize("field", ["pressure_mpa", "depth_m", "od_mm", "nps"])
def test_measurements_are_checked_before_formatting_or_solving(field):
    args = dict(grade="X65", pressure_mpa=15, depth_m=500)
    if field != "nps":
        args["od_mm"] = 300
    for bad in INVALID:
        args[field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            lpt.lookup(**args)
        if field != "nps":
            with pytest.raises((TypeError, ValueError), match=field):
                build.direct(**args)


def test_numpy_integer_inputs_and_grid_endpoints():
    nodes = np.array([10, 20], dtype=np.int32)
    for load in nodes:
        assert lpt.interpolate_load(
            nodes, nodes, load, np.int32(2), np.int32(300), []
        ) == (load / 2, None, False)
    got = lpt.lookup("X65", np.int32(15), np.int32(500), nps=np.int32(12))
    assert got["status"] == "listed"
    rows = build.direct(np.int32(300), "X65", np.int32(15), np.int32(500))
    assert rows[2]["required_mm"] == pytest.approx(13.462996, abs=1e-6)


def test_workers_without_load_average(monkeypatch):
    monkeypatch.delattr(build.os, "getloadavg", raising=False)
    assert build.workers_default() == 1


def test_worker_without_nice(monkeypatch):
    monkeypatch.delattr(build.os, "nice", raising=False)
    build._nice()


@pytest.mark.parametrize("grade", ["X65", sweep.EXAMPLE])
def test_direct_command_quotes_grade_for_both_shells(grade, capsys):
    command = lpt.lookup(grade, 15, 500, od_mm=300)["direct"]
    assert f'--grade "{grade}"' in command
    assert build.main(shlex.split(command)[2:]) == 0
    assert len(capsys.readouterr().out.splitlines()) == len(sweep.CHECKS)


def test_direct_marks_api_proxies():
    rows = build.direct(300, "X65", 15, 500)
    assert [i for i, row in enumerate(rows) if row["api_proxy"]] == [7, 8, 10, 11]
    # Invert the API strategy's design pressure for propagation at 500 m.
    wall = 300 * (1025 * 9.81 * 500 / 1e6 / (0.8 * 24 * 450)) ** (1 / 2.4)
    for i in (2, 8, 11):
        assert rows[i]["required_mm"] == pytest.approx(wall, abs=1e-7)


def test_governing_api_proxies_are_identified():
    got = lpt.lookup("X65", 15, 500, od_mm=300)
    assert got["governing_api_proxies"] == {"ASME-B31.4": [8], "ASME-B31.8": [11]}
    assert got["governing"] == [5]
    assert lpt.lookup("X65", 30, 10, nps=12)["governing_api_proxies"] == {}


def test_invalid_grade_and_options():
    for bad in (*INVALID, "", "   "):
        if not isinstance(bad, str) or not bad.strip():
            with pytest.raises((TypeError, ValueError), match="grade"):
                lpt.lookup(bad, 15, 500, nps=12)
        with pytest.raises((TypeError, ValueError), match="grade"):
            build.direct(300, bad, 15, 500)
    with pytest.raises(TypeError, match="named_only"):
        lpt.lookup("X65", 15, 500, nps=12, named_only="false")
    with pytest.raises(TypeError, match="table"):
        lpt.lookup("X65", 15, 500, nps=12, table=False)
    with pytest.raises(TypeError, match="config"):
        build.direct(300, "X65", 15, 500, config=False)


def test_every_answer_states_the_seamless_scope(table):
    # The table is built for seamless pipe with no corrosion allowance; a
    # welded-pipe user must see that in the answer itself.
    answers = [
        lpt.lookup("X65", 15, 500, nps=12, table=table),
        lpt.lookup("X65", 15, 500, od_mm=300, table=table),
        lpt.lookup("X65", 60, 500, nps=12, table=table),
    ]
    assert [a["status"] for a in answers] == ["listed", "interpolated", "outside the table"]
    for answer in answers:
        assert "seamless pipe only" in answer["scope"]
        assert "no corrosion allowance" in answer["scope"]
    assert table["basis"]["api_collapse_factor"] == 0.70
    steel = build._steel("X65", table["grades"]["X65"])
    assert steel.fabrication_type.value == "seamless"
    assert sweep.PipeGeometry(0.3, 0.01).corrosion_allowance == 0
