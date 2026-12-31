"""Tank-table comparator (issue #6133) on synthetic box-barge tanks.

Every expected value is closed form for a rectangular tank of length l (along the ship),
breadth b (across) and height h with its centre at (x, y, z): volume l*b*h, centroid at the
centre, free-surface moment mu*rho*l*b**3/12 (permeability mu scales volume and FSM).
Model B measures LCG from midship (x = 50 m in model A's frame) and TCG positive to
starboard; model A measures LCG from the aft perpendicular and TCG positive to port.
"""

from __future__ import annotations

import math
import os
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.naval_architecture.tank_table_compare import (
    MatchTolerances,
    TableFrame,
    compare_tank_tables,
    load_tank_table,
    main,
)

MID = 50.0
FRAME_B = TableFrame(origin_m=(MID, 0.0, 0.0), signs=(1, -1, 1))


def box(name, length, b, h, x, y, z, perm=0.985, spgr=1.025, frame="A"):
    """A tank-table row of a box tank; frame B converts to midship / starboard positive."""
    gross = length * b * h
    net = gross * perm
    lcg, tcg = (x, y) if frame == "A" else (x - MID, -y)
    return {"name": name, "volume_m3": net, "permeability": perm, "spgr": spgr,
            "weight_t": net * spgr, "lcg_m": lcg, "tcg_m": tcg, "vcg_m": z,
            "fsm_tm": perm * spgr * length * b ** 3 / 12}


def table_a():
    return [
        box("WB1P", 10, 5, 3, 20, 7.5, 1.5),
        box("WB1S", 10, 5, 3, 20, -7.5, 1.5),
        box("FO.C", 12, 10, 4, 40, 0.0, 2.0, spgr=0.95),
        box("FW", 8, 5, 3, 60, 0.0, 1.5, spgr=1.0),
        box("DB2", 10, 20, 1.5, 75, 0.0, 0.75),
        box("SLOP", 4, 4, 4, 90, 0.0, 6.0, spgr=0.9),
    ]


def table_b():
    return [
        # same tanks, other names, permeability 0.95 instead of 0.985
        box("Water Ballast No.1 Port", 10, 5, 3, 20, 7.5, 1.5, perm=0.95, frame="B"),
        box("Water Ballast No.1 Stbd", 10, 5, 3, 20, -7.5, 1.5, perm=0.95, frame="B"),
        # FO.C split by a centre-line bulkhead into two halves
        box("FO 3P", 12, 5, 4, 40, 2.5, 2.0, spgr=0.95, frame="B"),
        box("FO 3S", 12, 5, 4, 40, -2.5, 2.0, spgr=0.95, frame="B"),
        # FW defined on its port half only (partial definition)
        box("FW tank", 8, 2.5, 3, 60, 1.25, 1.5, spgr=1.0, frame="B"),
        # DB2 extended 0.8 m forward over a void that was not deducted
        box("DB 2", 10.8, 20, 1.5, 75.4, 0.0, 0.75, frame="B"),
        box("Chain locker", 3, 3, 3, 98, 0.0, 8.0, frame="B"),
    ]


@pytest.fixture(scope="module")
def result():
    return compare_tank_tables(table_a(), table_b(), frame_b=FRAME_B)


def by_a(result, name):
    (m,) = [m for m in result.matches if name in m.a.names]
    return m


def test_frames_normalise_origin_and_signs():
    rows, rejected = load_tank_table(table_b(), FRAME_B)
    assert not rejected
    port = next(c for c in rows if c.name == "Water Ballast No.1 Port")
    assert port.centroid_m == pytest.approx((20.0, 7.5, 1.5))


def test_one_to_one_permeability_convention(result):
    m = by_a(result, "WB1P")
    assert m.method == "one-to-one"
    assert m.b.names == ("Water Ballast No.1 Port",)
    # 0.95 / 0.985 - 1 = -3.553 %; equal basis removes it
    assert m.pct("volume") == pytest.approx(100 * (0.95 / 0.985 - 1))
    assert m.pct("volume") == pytest.approx(-3.553, abs=1e-3)
    assert m.pct("volume_equal_basis") == pytest.approx(0.0, abs=1e-12)
    assert m.pct("weight") == pytest.approx(-3.553, abs=1e-3)
    assert m.pct("weight_equal_basis") == pytest.approx(0.0, abs=1e-12)
    assert m.pct("fsm") == pytest.approx(-3.553, abs=1e-3)
    assert m.pct("fsm_equal_basis") == pytest.approx(0.0, abs=1e-12)
    assert [m.delta_m(i) for i in range(3)] == pytest.approx([0.0, 0.0, 0.0], abs=1e-12)
    assert any(f.startswith("permeability or SpGr convention") for f in m.flags)
    assert not any("partial" in f or "void" in f for f in m.flags)


def test_group_of_two_halves(result):
    m = by_a(result, "FO.C")
    assert m.method == "group"
    assert sorted(m.b.names) == ["FO 3P", "FO 3S"]
    assert m.b.gross_volume_m3 == pytest.approx(12 * 10 * 4)
    assert m.b.centroid_m == pytest.approx((40.0, 0.0, 2.0))
    assert m.pct("volume") == pytest.approx(0.0, abs=1e-12)
    assert m.pct("weight") == pytest.approx(0.0, abs=1e-12)
    # FSM: two tanks of breadth b/2 hold 2 * (1/8) = 1/4 of the undivided tank
    assert m.a.fsm_tm == pytest.approx(0.985 * 0.95 * 12 * 10 ** 3 / 12)
    assert m.b.fsm_tm == pytest.approx(2 * 0.985 * 0.95 * 12 * 5 ** 3 / 12)
    assert m.pct("fsm") == pytest.approx(-75.0)
    assert m.flags == ()


def test_group_on_side_a_against_one_tank_in_b():
    a = [box("P", 12, 5, 4, 40, 2.5, 2.0), box("S", 12, 5, 4, 40, -2.5, 2.0)]
    b = [box("C", 12, 10, 4, 40, 0.0, 2.0, frame="B")]
    res = compare_tank_tables(a, b, frame_b=FRAME_B)
    (m,) = res.matches
    assert m.method == "group" and sorted(m.a.names) == ["P", "S"] and m.b.names == ("C",)
    assert m.pct("fsm") == pytest.approx(300.0)
    assert not res.unmatched_a and not res.unmatched_b


def test_partial_definition_flag(result):
    m = by_a(result, "FW")
    assert m.method == "centroid only"
    assert m.pct("volume_equal_basis") == pytest.approx(-50.0)
    assert m.delta_m(1) == pytest.approx(1.25)
    (flag,) = [f for f in m.flags if "partial" in f]
    assert flag.startswith("partial definition in B: gross volume 50.0 % below")


def test_undeducted_void_flag(result):
    m = by_a(result, "DB2")
    assert m.method == "one-to-one"
    assert m.pct("volume_equal_basis") == pytest.approx(8.0)
    assert m.delta_m(0) == pytest.approx(0.4)
    (flag,) = [f for f in m.flags if "void" in f]
    assert flag.startswith("un-deducted void in B: gross volume 8.0 % higher")


def test_unmatched_listed(result):
    assert [c.name for c in result.unmatched_a] == ["SLOP"]
    assert [c.name for c in result.unmatched_b] == ["Chain locker"]
    assert not result.rejected


def test_row_order_does_not_change_matches():
    a, b = table_a(), table_b()
    first = compare_tank_tables(a, b, frame_b=FRAME_B)
    second = compare_tank_tables(a[::-1], b[::-1], frame_b=FRAME_B)
    pairs = lambda r: sorted((m.a.name, m.b.name, m.method) for m in r.matches)  # noqa: E731
    assert pairs(first) == pairs(second)


def test_names_are_not_used_for_matching():
    a = [box("T1", 10, 5, 3, 20, 7.5, 1.5), box("T2", 10, 5, 3, 40, 7.5, 1.5)]
    b = [box("T2", 10, 5, 3, 20, 7.5, 1.5, frame="B"), box("T1", 10, 5, 3, 40, 7.5, 1.5, frame="B")]
    res = compare_tank_tables(a, b, frame_b=FRAME_B)
    assert sorted((m.a.name, m.b.name) for m in res.matches) == [("T1", "T2"), ("T2", "T1")]


def test_gross_basis_table():
    a = [box("T", 10, 5, 3, 20, 7.5, 1.5)]
    row = box("T", 10, 5, 3, 20, 7.5, 1.5, perm=0.95, frame="B")
    row["volume_m3"] = 150.0            # gross moulded volume
    res = compare_tank_tables(a, [row], frame_b=TableFrame((MID, 0, 0), (1, -1, 1), "gross"))
    (m,) = res.matches
    assert m.pct("volume_equal_basis") == pytest.approx(0.0, abs=1e-12)
    assert m.pct("volume") == pytest.approx(100 * (150 / (150 * 0.985) - 1))


def test_weight_inconsistent_with_volume_flagged():
    a = [box("T", 10, 5, 3, 20, 7.5, 1.5)]
    b = [box("T", 10, 5, 3, 20, 7.5, 1.5, frame="B")]
    b[0]["weight_t"] = b[0]["volume_m3"] * 1.0     # weight on SpGr 1.000, spgr says 1.025
    (m,) = compare_tank_tables(a, b, frame_b=FRAME_B).matches
    assert "weight differs from volume x SpGr in B `T`" in m.flags


def test_centroid_pct_of_reference_length():
    res = compare_tank_tables(table_a(), table_b(), frame_b=FRAME_B,
                              reference_lengths_m=(100.0, 20.0, 10.0))
    m = by_a(res, "DB2")
    assert res.centroid_pct(m, 0) == pytest.approx(0.4)
    no_ref = compare_tank_tables(table_a(), table_b(), frame_b=FRAME_B)
    m = by_a(no_ref, "FO.C")
    assert no_ref.centroid_pct(m, 1) is None          # A's TCG is zero


# ------------------------------------------------------------------ unusual inputs


def test_nan_centroid_and_volume_rows_rejected_with_reason():
    a = table_a()
    a[0]["lcg_m"] = float("nan")
    a[1]["volume_m3"] = np.nan
    res = compare_tank_tables(a, table_b(), frame_b=FRAME_B)
    reasons = {r.name: r.reason for r in res.rejected}
    assert reasons["WB1P"] == "lcg_m not a finite number"
    assert "volume_m3" in reasons["WB1S"]
    assert {c.name for c in res.unmatched_b} >= {"Water Ballast No.1 Port",
                                                 "Water Ballast No.1 Stbd"}


def test_nan_optional_values_are_not_established():
    a = table_a()
    a[2]["fsm_tm"] = float("nan")
    a[2]["weight_t"] = None
    res = compare_tank_tables(a, table_b(), frame_b=FRAME_B)
    m = by_a(res, "FO.C")
    assert m.pct("fsm") is None and m.pct("weight") is None
    assert m.pct("volume") == pytest.approx(0.0, abs=1e-12)
    row = next(r for r in res.rows() if r["a"] == "FO.C")
    assert row["fsm_pct"] is None
    assert "n/e" in res.to_markdown()


def test_missing_column_named():
    a = [{k: v for k, v in r.items() if k != "vcg_m"} for r in table_a()]
    with pytest.raises(ValueError, match=r"lacks required column\(s\) \['vcg_m'\]"):
        compare_tank_tables(a, table_b(), frame_b=FRAME_B)


def test_column_map_renames_source_columns():
    a = [{("LCG" if k == "lcg_m" else k): v for k, v in r.items()} for r in table_a()]
    res = compare_tank_tables(a, table_b(), frame_b=FRAME_B, column_map_a={"LCG": "lcg_m"})
    assert len(res.matches) == 5


def test_numpy_integer_and_dataframe_inputs():
    a = [{"name": "T", "volume_m3": np.int64(150), "permeability": np.float32(1.0),
          "spgr": np.int32(1), "weight_t": np.int64(150), "lcg_m": np.int64(20),
          "tcg_m": np.int16(5), "vcg_m": np.int8(2), "fsm_tm": np.int64(100)}]
    b = pd.DataFrame(a)
    res = compare_tank_tables(a, b)
    (m,) = res.matches
    assert m.pct("volume") == 0.0 and m.method == "one-to-one"
    assert isinstance(m.a.volume_m3, float) and isinstance(m.b.centroid_m[0], float)
    cols = {k: [r[k] for r in a] for k in a[0]}
    assert len(compare_tank_tables(cols, b).matches) == 1


def test_invalid_inputs_raise():
    bad = table_a()
    bad[0]["permeability"] = 1.2
    with pytest.raises(ValueError, match="permeability 1.2 outside"):
        load_tank_table(bad)
    dup = table_a() + [box("FW", 1, 1, 1, 0, 0, 0)]
    with pytest.raises(ValueError, match="repeats compartment name 'FW'"):
        load_tank_table(dup)
    with pytest.raises(ValueError, match="signs"):
        TableFrame(signs=(1, 0, 1))
    with pytest.raises(ValueError, match="volume_basis"):
        TableFrame(volume_basis="moulded")
    with pytest.raises(ValueError, match="tolerance_m"):
        MatchTolerances(tolerance_m=(1.0, math.nan, 0.5))
    with pytest.raises(ValueError, match="max_group"):
        MatchTolerances(max_group=True)
    with pytest.raises(ValueError, match="no rows"):
        load_tank_table([])


def test_missing_permeability_on_net_basis_rejected():
    a = table_a()
    a[0]["permeability"] = ""
    _, rejected = load_tank_table(a)
    assert rejected[0].name == "WB1P" and "permeability missing" in rejected[0].reason


# ------------------------------------------------------------------ files and CLI


def test_cli_writes_csv_and_markdown(tmp_path, capsys):
    pa, pb = tmp_path / "a.csv", tmp_path / "b.csv"
    pd.DataFrame(table_a()).to_csv(pa, index=False)
    pd.DataFrame(table_b()).to_csv(pb, index=False)
    out_csv, out_md = tmp_path / "out.csv", tmp_path / "out.md"
    code = main([str(pa), str(pb), "--b-origin", "50", "0", "0", "--b-signs", "1", "-1", "1",
                 "--csv", str(out_csv), "--markdown", str(out_md), "--labels", "Model1", "Model2"])
    assert code == 0
    report = pd.read_csv(out_csv)
    assert len(report) == 5
    fo = report[report["a"] == "FO.C"].iloc[0]
    assert fo["method"] == "group" and fo["fsm_pct"] == pytest.approx(-75.0)
    text = out_md.read_text(encoding="utf-8")
    assert "Unmatched in Model1: SLOP." in text and "Unmatched in Model2: Chain locker." in text
    assert "Table 1: matched compartments." in text
    assert "# Tank-table comparison" in capsys.readouterr().out


def test_cli_reports_bad_input(tmp_path, capsys):
    pa = tmp_path / "a.csv"
    pd.DataFrame(table_a()).drop(columns=["tcg_m"]).to_csv(pa, index=False)
    assert main([str(pa), str(pa)]) == 2
    assert "tcg_m" in capsys.readouterr().out


# ------------------------------------------------------------------ after-merge read (#6190)
# Unit tanks: permeability 1, so gross = net and the equal-basis values are W / SpGr and
# FSM / SpGr. Every expected number is worked in the comment beside it.


def unit(name, v, y=0.0, s=1.0, f=100.0, w=None, x=0.0):
    return dict(name=name, volume_m3=v, permeability=1, spgr=s,
                weight_t=v * s if w is None else w, fsm_tm=f, lcg_m=x, tcg_m=y, vcg_m=1)


ONE = [unit("A", 100)]


def test_group_fsm_equal_basis_sums_each_member():
    # FSM at unit SpGr: 8 / 0.8 + 82 / 1 = 10 + 82 = 92 m4 against 100: -8 %.
    # A volume-weighted SpGr (0.9) would give 90 / 0.9 = 100, a false 0 %.
    (m,) = compare_tank_tables(ONE, [unit("P", 50, -1, .8, 8), unit("S", 50, 1, 1, 82)]).matches
    assert m.method == "group"
    assert m.pct("fsm") == pytest.approx(-10.0)          # (8 + 82 - 100) / 100
    assert m.pct("fsm_equal_basis") == pytest.approx(-8.0)
    assert not any("convention: fsm" in f for f in m.flags)
    # weights 40 and 50 are each V x SpGr: 40 / 0.8 + 50 = 100, so the -10 % is convention
    assert m.pct("weight_equal_basis") == pytest.approx(0.0, abs=1e-12)
    assert any(f.startswith("permeability or SpGr convention: weight -10.00 %") for f in m.flags)


def test_group_weight_equal_basis_sums_each_member():
    # 48 / 0.8 + 42 / 1 = 60 + 42 = 102 t against 100 t: +2 %; raw 90 t is -10 %
    b = [unit("P", 50, -1, .8, 8, w=48), unit("S", 50, 1, 1, 82, w=42)]
    (m,) = compare_tank_tables(ONE, b).matches
    assert m.pct("weight") == pytest.approx(-10.0)
    assert m.pct("weight_equal_basis") == pytest.approx(2.0)
    assert not any("convention: weight" in f for f in m.flags)


def test_group_members_weight_checked_one_by_one():
    # each member should weigh 50 x 1 = 50 t; 40 t is -20 %, 60 t is +20 %, sum 100 t is 0 %
    (m,) = compare_tank_tables(ONE, [unit("P", 50, -1, f=50, w=40),
                                     unit("S", 50, 1, f=50, w=60)]).matches
    assert m.method == "group" and m.pct("weight") == pytest.approx(0.0, abs=1e-12)
    assert m.flags == ("weight differs from volume x SpGr in B `P`",
                       "weight differs from volume x SpGr in B `S`")
    # the same group on side A
    (m,) = compare_tank_tables([unit("P", 50, -1, f=50, w=40), unit("S", 50, 1, f=50, w=60)],
                               ONE).matches
    assert "weight differs from volume x SpGr in A `S`" in m.flags


def test_group_member_with_missing_values_not_established():
    # NaN weight in one member, and a table with no fsm_tm column at all
    b = [unit("P", 50, -1, w=float("nan")), unit("S", 50, 1)]
    for row in b:
        row.pop("fsm_tm")
    (m,) = compare_tank_tables(ONE, b).matches
    assert m.method == "group"
    assert m.pct("weight") is None and m.pct("weight_equal_basis") is None
    assert m.pct("fsm") is None and m.pct("fsm_equal_basis") is None
    assert m.flags == ()


def test_group_numpy_integer_inputs():
    # NumPy integers: 40 / 0.8 + 50 = 100 t; FSM 8 / 0.8 + 82 = 92: -8 %
    b = [dict(unit("P", np.int64(50), np.int32(-1), .8, np.int16(8)), weight_t=np.int64(40)),
         dict(unit("S", np.int64(50), np.int8(1), np.int64(1), np.int64(82)),
              weight_t=np.int64(50))]
    (m,) = compare_tank_tables(ONE, b).matches
    assert m.pct("fsm_equal_basis") == pytest.approx(-8.0)
    assert m.pct("weight_equal_basis") == pytest.approx(0.0, abs=1e-12)


def test_reverse_group_uses_a_relative_volume_test():
    # A group 45 + 45 = 90 against B 100: (100 - 90) / 90 = +11.111 %, over 10 %
    res = compare_tank_tables([unit("P", 45, -1), unit("S", 45, 1)], [unit("B", 100)])
    assert not any(m.method == "group" for m in res.matches)
    # A group 55.5 + 55.5 = 111 against B 100: (100 - 111) / 111 = -9.9099 %, within 10 %
    res = compare_tank_tables([unit("P", 55.5, -1), unit("S", 55.5, 1)], [unit("B", 100)])
    (m,) = res.matches
    assert m.method == "group" and sorted(m.a.names) == ["P", "S"]
    assert m.pct("volume") == pytest.approx(100 * (100 / 111 - 1))
    assert m.pct("volume") == pytest.approx(-9.9099, abs=1e-4)
    assert not res.unmatched_a and not res.unmatched_b


def test_reverse_group_candidate_filter():
    # A member may be larger than B (1 + 10 %) and still belong to a valid A group:
    # 110.5 + 0.5 = 111 against B 100 is (100 - 111) / 111 = -9.9099 %. The filter keeps
    # members up to B / (1 - 0.10) = 111.11, not B x 1.10 = 110. P alone sits 0.6 m off
    # B in TCG (over the 0.5 m tolerance); the group centroid is
    # (110.5 x -0.6 + 0.5 x 132.6) / 111 = (-66.3 + 66.3) / 111 = 0.
    res = compare_tank_tables([unit("P", 110.5, -0.6), unit("S", 0.5, 132.6)],
                              [unit("B", 100)])
    (m,) = res.matches
    assert m.method == "group" and sorted(m.a.names) == ["P", "S"]
    assert m.pct("volume") == pytest.approx(-9.9099, abs=1e-4)


def test_flag_thresholds_inclusive_at_the_limit():
    # B exactly 20 % smaller ((100 - 80) / 100 = 0.2) and exactly 0.10 m further
    # outboard: partial definition in B
    (m,) = compare_tank_tables(ONE, [unit("B", 80, .1)]).matches
    assert m.flags[0].startswith("partial definition in B: gross volume 20.0 % below, "
                                 "TCG 0.100 m further outboard")
    # +3 % and 0.05 m (40.05 - 40 is 0.04999999999999716): un-deducted void in B
    (m,) = compare_tank_tables([unit("A", 100, x=40)], [unit("B", 103, x=40.05)]).matches
    assert m.flags[0].startswith("un-deducted void in B: gross volume 3.0 % higher, "
                                 "centroid moved 0.050 m")


def test_flag_thresholds_not_met_just_below_the_limit():
    # 80.01 is 19.99 % below; 0.0999 m outboard: neither the volume nor the TCG test alone
    (m,) = compare_tank_tables(ONE, [unit("B", 80.01, .1)]).matches
    assert not any("partial" in f for f in m.flags)
    (m,) = compare_tank_tables(ONE, [unit("B", 80, .0999)]).matches
    assert not any("partial" in f for f in m.flags)
    # 102.99 is +2.99 %; 0.0499 m shift
    (m,) = compare_tank_tables([unit("A", 100, x=40)], [unit("B", 102.99, x=40.05)]).matches
    assert m.flags == ()
    (m,) = compare_tank_tables([unit("A", 100, x=40)], [unit("B", 103, x=40.0499)]).matches
    assert m.flags == ()


def test_weight_check_exactly_at_the_limit_is_not_more_than():
    # 100.5 t on 100 m3 at SpGr 1 is +0.5 %, not more than 0.5 %; 100.51 t is
    (m,) = compare_tank_tables(ONE, [unit("B", 100, w=100.5)]).matches
    assert not any("weight differs" in f for f in m.flags)
    (m,) = compare_tank_tables(ONE, [unit("B", 100, w=100.51)]).matches
    assert "weight differs from volume x SpGr in B `B`" in m.flags


@pytest.mark.parametrize("outputs", [
    ["--csv", "a.csv"], ["--markdown", "b.csv"], ["--csv", "./b.csv"],
    ["--csv", "same.out", "--markdown", "same.out"], ["--csv", "link.csv"],
])
def test_cli_refuses_to_overwrite_inputs(tmp_path, monkeypatch, capsys, outputs):
    monkeypatch.chdir(tmp_path)
    pd.DataFrame(table_a()).to_csv("a.csv", index=False)
    pd.DataFrame(table_b()).to_csv("b.csv", index=False)
    (tmp_path / "link.csv").symlink_to(tmp_path / "a.csv")
    before = {p: (tmp_path / p).read_bytes() for p in ("a.csv", "b.csv")}
    assert main(["a.csv", "b.csv", *outputs]) == 2
    assert "error:" in capsys.readouterr().out
    assert {p: (tmp_path / p).read_bytes() for p in before} == before
    assert not (tmp_path / "same.out").exists()


def test_group_pool_drops_members_whose_lightest_pair_is_too_large():
    # Seven D tanks of 88 m3 rank ahead of P and S by distance but each D plus the smallest
    # partner (40 m3) is 128 m3, (128 - 80) / 80 = +60 % against A, over the 10 % limit.
    # Without the pair test they fill seven of the eight candidate slots, only one of the
    # exact P + S pair (40 + 40 = 80 m3, TCG (-40 + 40) / 80 = 0 m) survives, and A falls
    # to a centroid-only match with D0 and a spurious void (88 / 80 - 1 = +10 %, 0.600 m).
    a = [unit("A", 80)]
    b = [unit(f"D{i}", 88, .60 + .03 * i) for i in range(7)]
    b += [unit("P", 40, -1), unit("S", 40, 1)]
    res = compare_tank_tables(a, b)
    (m,) = res.matches
    assert m.method == "group" and sorted(m.b.names) == ["P", "S"]
    assert m.flags == ()
    assert m.pct("volume") == pytest.approx(0.0)
    assert sorted(c.name for c in res.unmatched_b) == [f"D{i}" for i in range(7)]


def test_group_pool_pair_test_reverse_side_and_numpy_volumes():
    # Group on side A against B = 100 m3: the pair limit is |B - A| / A <= 10 %, so
    # A <= 100 / 0.9 = 111.11 m3. D (105) + smallest partner (5) = 110 m3 passes
    # ((110 - 100) / 110 = 9.09 %); E (107) + 5 = 112 m3 fails ((112 - 100) / 112 = 10.71 %).
    # D sits 0.6 m off B in TCG (misses pass 1); D + P centroid (105 x -0.6 + 5 x 12.6) / 110
    # = (-63 + 63) / 110 = 0. NumPy int32 volumes take the same path as floats.
    from digitalmodel.naval_architecture.tank_table_compare import _group_too_large
    assert not _group_too_large(np.int32(100), np.int32(110), False, 0.10)
    assert _group_too_large(np.int32(100), np.int32(112), False, 0.10)
    assert not _group_too_large(100.0, 100 / 0.9, False, 0.10)    # at the limit: kept
    assert not _group_too_large(80.0, 88.0, True, 0.10)           # +10 % at the limit
    assert _group_too_large(80.0, 88.01, True, 0.10)
    assert not _group_too_large(80.0, 40.0, True, 0.10)           # smaller: not too large
    a = [unit("D", np.int32(105), -0.6), unit("P", np.int32(5), 12.6),
         unit("E", np.int32(107), 0.6)]
    res = compare_tank_tables(a, [unit("B", np.int32(100))])
    m = next(x for x in res.matches if x.method == "group")
    assert sorted(m.a.names) == ["D", "P"]
    assert m.pct("volume") == pytest.approx(100 * (100 - 110) / 110)
    assert "E" not in m.a.names


def test_group_pool_with_nan_and_missing_optional_columns():
    # A NaN volume row is rejected before matching; a fully missing FSM column leaves
    # FSM not established; the pair test still finds the 40 + 40 group.
    b = [unit("P", 40, -1), unit("S", 40, 1), unit("N", float("nan"), 0.0)]
    b = [{k: v for k, v in r.items() if k != "fsm_tm"} for r in b]
    res = compare_tank_tables([unit("A", 80)], b)
    (m,) = res.matches
    assert m.method == "group" and sorted(m.b.names) == ["P", "S"]
    assert m.pct("fsm") is None
    assert [(r.table, r.name) for r in res.rejected] == [("B", "N")]


def test_convention_check_compares_fractions_like_the_member_check():
    # Raw net volume +0.5 % plus 5e-10 (as a fraction), equal basis 0 %. The allowance is
    # an absolute 1e-9 on the fraction, so +0.0050000005 is within 0.005 + 1e-9: no flag.
    # Comparing in percentage points (0.50000005 against 0.5 + 1e-9) flagged it.
    p = 0.99 * 1.0050000005
    a = [dict(unit("A", 99), permeability=0.99)]
    b = [dict(unit("B", 100 * p), permeability=p, weight_t=None)]
    (m,) = compare_tank_tables(a, b).matches
    assert m.pct("volume") == pytest.approx(0.50000005, abs=1e-9)
    assert m.pct("volume_equal_basis") == pytest.approx(0.0, abs=1e-9)
    assert not any("convention: volume" in f for f in m.flags)


@pytest.mark.parametrize("outputs", [
    ["--csv", "same.out", "--markdown", "same.out."],
    ["--csv", "same.out", "--markdown", "same.out "],
    ["--csv", "same.out", "--markdown", "SAME.OUT"],
    ["--csv", "out./r.csv"],
    ["--csv", "A.CSV"],
    ["--csv", "same.out", "--markdown", "same.out::$DATA"],
    ["--csv", "same.out", "--markdown", "same.out:report"],
    ["--csv", "same.out", "--markdown", "\\\\?\\{cwd}\\same.out"],
    ["--csv", "same.out", "--markdown", "//?/{cwd}/same.out"],
    ["--csv", "same.out", "--markdown", "\\\\.\\{cwd}\\same.out"],
    ["--csv", "C:same.out:x", "--markdown", "r.md"],
])
def test_cli_refuses_windows_ambiguous_outputs(tmp_path, monkeypatch, capsys, outputs):
    # Windows drops a trailing dot or space and ignores case, so these name one file there.
    import digitalmodel.naval_architecture.tank_table_compare as ttc
    monkeypatch.setattr(ttc, "_WINDOWS", True)
    monkeypatch.chdir(tmp_path)
    pd.DataFrame(table_a()).to_csv("a.csv", index=False)
    pd.DataFrame(table_b()).to_csv("b.csv", index=False)
    before = {p.name: p.read_bytes() for p in tmp_path.iterdir()}
    outputs = [o.replace("{cwd}", str(tmp_path)) for o in outputs]
    assert main(["a.csv", "b.csv", *outputs]) == 2
    assert "error:" in capsys.readouterr().out
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == before


@pytest.mark.skipif(os.name == "nt", reason="on Windows same.out. is same.out, so main "
                    "rightly refuses the pair (the backstop sees one file)")
def test_cli_trailing_dot_name_allowed_off_windows(tmp_path, monkeypatch):
    import digitalmodel.naval_architecture.tank_table_compare as ttc
    monkeypatch.setattr(ttc, "_WINDOWS", False)
    monkeypatch.chdir(tmp_path)
    pd.DataFrame(table_a()).to_csv("a.csv", index=False)
    pd.DataFrame(table_b()).to_csv("b.csv", index=False)
    assert main(["a.csv", "b.csv", "--csv", "same.out", "--markdown", "same.out."]) == 0
    assert (tmp_path / "same.out").read_text().splitlines()[0].count(",") > 0
    assert (tmp_path / "same.out.").read_text().startswith("# Tank-table comparison")


@pytest.mark.parametrize("path, refused", [
    ("same.out::$DATA", True),
    ("\\\\?\\C:\\w\\same.out", True),
    ("\\\\.\\C:\\w\\same.out", True),
    ("//?/C:/w/same.out", True),
    ("C:\\w\\same.out", False),
    ("C:same.out", False),
    ("\\\\<host>\\<share>\\same.out", False),
    ("sub/same.out", False),
])
def test_windows_unsupported_forms(path, refused):
    from digitalmodel.naval_architecture.tank_table_compare import _windows_unsupported
    assert (_windows_unsupported(Path(path)) is not None) is refused


def test_cli_stops_before_markdown_overwrites_the_csv(tmp_path, monkeypatch, capsys):
    # Backstop for an alias the name checks cannot see before the CSV exists (on Windows,
    # an 8.3 short name). With the name checks bypassed, the CSV survives and main is 2.
    import digitalmodel.naval_architecture.tank_table_compare as ttc
    monkeypatch.setattr(ttc, "_output_clash", lambda *a, **k: None)
    monkeypatch.chdir(tmp_path)
    pd.DataFrame(table_a()).to_csv("a.csv", index=False)
    pd.DataFrame(table_b()).to_csv("b.csv", index=False)
    assert main(["a.csv", "b.csv", "--csv", "same.out", "--markdown", "same.out"]) == 2
    assert "Markdown report was not written" in capsys.readouterr().out
    assert not (tmp_path / "same.out").read_text().startswith("# Tank-table comparison")


# ------------------------------------------------------------------ round 4: NaN and overflow
# Every comparison with NaN is false, so an inclusive test written as "not more than" passes
# NaN. The limits are now written "value <= limit + allowance", which NaN fails.


def _net(name, v, p):
    return dict(name=name, volume_m3=v, permeability=p, spgr=1.0, weight_t=100.0,
                fsm_tm=100.0, lcg_m=0.0, tcg_m=0.0, vcg_m=1)


def test_overflowing_gross_volume_is_a_rejected_row_not_a_match():
    # 1e308 / 0.5 = 2e308 and 1.7e308 / 0.6 = 2.83e308 both exceed the float maximum
    # (1.798e308), so each gross volume overflows to inf. The true volumes differ by 42 %.
    r = compare_tank_tables([_net("A", 1e308, 0.5)], [_net("B", 1.7e308, 0.6)])
    assert not r.matches
    assert [(x.name, "gross volume" in x.reason) for x in r.rejected] == [("A", True),
                                                                           ("B", True)]


def test_overflowing_gross_volume_against_a_finite_one_is_rejected():
    # main's older case: an inf gross A against B = 100 m3 matched one-to-one
    # (abs(inf) <= 0.1 * inf). A is now rejected, B stays unmatched.
    r = compare_tank_tables([_net("A", 1e308, 0.5)], [_net("B", 100, 1.0)])
    assert not r.matches
    assert [x.name for x in r.rejected] == ["A"]


@pytest.mark.parametrize("a, b, fraction", [
    (100.0, math.nan, 0.1),       # NaN volume error
    (100.0, 100.0, math.nan),     # NaN limit
    (math.inf, 100.0, 0.1),       # inf / inf = NaN
    (math.inf, math.inf, 0.1),    # (inf - inf) / inf = NaN
])
def test_volume_close_fails_on_nan(a, b, fraction):
    from digitalmodel.naval_architecture.tank_table_compare import Compartment, _volume_close

    def c(v):
        return Compartment(names=("x",), volume_m3=v, gross_volume_m3=v, permeability=1.0,
                           spgr=1.0, weight_t=None, centroid_m=(0.0, 0.0, 0.0), fsm_tm=None)
    assert _volume_close(c(a), c(b), fraction) is False


def test_volume_close_keeps_the_inclusive_limit():
    from digitalmodel.naval_architecture.tank_table_compare import Compartment, _volume_close

    def c(v):
        return Compartment(names=("x",), volume_m3=v, gross_volume_m3=v, permeability=1.0,
                           spgr=1.0, weight_t=None, centroid_m=(0.0, 0.0, 0.0), fsm_tm=None)
    # A 100 -> B 110: |110 - 100| / 100 = 0.1, at the limit. A 100 / 0.9 -> B 100:
    # (100 / 0.9 - 100) / (100 / 0.9) is 0.10000000000000002 in floating point, inside the
    # 1e-9 allowance. A 100 -> B 110.0000002: 0.100000002 > 0.1 + 1e-9, outside.
    assert _volume_close(c(100), c(110), 0.1)
    assert _volume_close(c(100 / 0.9), c(100), 0.1)
    assert not _volume_close(c(100), c(110.0000002), 0.1)


def test_nan_equal_basis_does_not_raise_a_convention_flag():
    # weight +10 % as reported (110 against 100) and NaN at equal basis must not read as
    # "agrees within 0.5 %". A NaN SpGr cannot reach this from a table (it is read as
    # missing), so the rows are built directly.
    from digitalmodel.naval_architecture.tank_table_compare import Compartment, _flags

    def c(name, w, s):
        return Compartment(names=(name,), volume_m3=100.0, gross_volume_m3=100.0,
                           permeability=1.0, spgr=s, weight_t=w, centroid_m=(0.0, 0.0, 0.0),
                           fsm_tm=None)
    flags = _flags(c("A", 100.0, 1.0), c("B", 110.0, math.nan), MatchTolerances())
    assert not any(f.startswith("permeability or SpGr convention: weight") for f in flags)


@pytest.mark.parametrize("v", [np.int32(100), np.float32(100.0), np.int64(100)])
def test_numpy_scalar_volumes_load(v):
    r = compare_tank_tables([_net("A", v, 1.0)], [_net("B", v, 1.0)])
    assert [m.method for m in r.matches] == ["one-to-one"] and not r.rejected


def test_fully_missing_volume_column_names_it():
    rows = [{k: x for k, x in _net("A", 100, 1.0).items() if k != "volume_m3"}]
    with pytest.raises(ValueError, match="volume_m3"):
        compare_tank_tables(rows, [_net("B", 100, 1.0)])


def test_negative_fsm_cannot_cancel():
    row = dict(table_a()[0], fsm_tm=-100)
    with pytest.raises(ValueError, match="fsm_tm"):
        load_tank_table([row])


def test_group_centroid_uses_equal_gross_volumes():
    a = [box("one", 10, 5, 2, 11.25, 0, 1, perm=1)]
    b = [box("left", 5, 5, 2, 5, 0, 1, perm=.6), box("right", 5, 5, 2, 15, 0, 1, perm=1)]
    # Geometric centre = (5 + 15)/2 = 10, outside the 1 m tolerance.
    assert not compare_tank_tables(a, b).matches


def test_duplicate_mapped_measurement():
    row = {"capacity": 120, **table_a()[0]}
    with pytest.raises(ValueError, match="volume_m3"):
        load_tank_table([row], column_map={"capacity": "volume_m3"})


def test_transverse_origin_must_identify_centreline():
    with pytest.raises(ValueError, match="centreline"):
        TableFrame(origin_m=(0, 10, 0))


@pytest.mark.parametrize("column", ["95", b"95"])
def test_scalar_column_cannot_supply_two_rows(column):
    rows = table_a()[:2]
    columns = {k: [r[k] for r in rows] for k in rows[0]}
    columns["volume_m3"] = column
    with pytest.raises(ValueError, match="volume_m3"):
        load_tank_table(columns)
