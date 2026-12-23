"""Tank-table comparator (issue #6133) on synthetic box-barge tanks.

Every expected value is closed form for a rectangular tank of length l (along the ship),
breadth b (across) and height h with its centre at (x, y, z): volume l*b*h, centroid at the
centre, free-surface moment mu*rho*l*b**3/12 (permeability mu scales volume and FSM).
Model B measures LCG from midship (x = 50 m in model A's frame) and TCG positive to
starboard; model A measures LCG from the aft perpendicular and TCG positive to port.
"""

from __future__ import annotations

import math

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
