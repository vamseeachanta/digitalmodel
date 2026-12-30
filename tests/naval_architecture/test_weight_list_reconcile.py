"""Tests for the weight-list reconciler (synthetic public examples only)."""

from __future__ import annotations

import math
import re

import numpy as np
import pytest

from digitalmodel.naval_architecture.weight_list_reconcile import (
    FT_M,
    G_N,
    LB_KG,
    Datum,
    Tolerances,
    WeightEntry,
    WeightList,
    length_factor_m,
    main,
    read_weight_csv,
    read_weight_lines,
    reconcile_weight_lists,
    weight_factor_t,
    weight_list_from_rows,
)

# Synthetic lightship, long tons and feet, LCG forward of the aft perpendicular.
SOURCE_ROWS = [
    {"name": "Hull structure", "weight": 1200, "lcg": 140.0, "tcg": 0.0, "vcg": 18.0},
    {"name": "Machinery", "weight": 300, "lcg": 90.0, "tcg": 0.0, "vcg": 12.0},
    {
        "name": "Deck machinery",
        "weight": 80,
        "lcg": 60.0,
        "tcg": 0.0,
        "vcg": 40.0,
        "includes": "Crane",
    },
    {"name": "Outfit", "weight": 120, "lcg": 150.0, "tcg": 0.0, "vcg": 30.0},
    {
        "name": "Temporary staging removed",
        "weight": -20,
        "lcg": 100.0,
        "tcg": 0.0,
        "vcg": 60.0,
    },
]

# The same lightship as entered in a stability program: the crane is entered again on its
# own (it is inside "Deck machinery"), and the deduction is entered with a plus sign.
ENTERED = """\
! synthetic example
WEIGHT 1200, 140.0, 0.0, 18.0, Hull structure
WEIGHT 300, 90.0, 0, 12.0, Machinery
WEIGHT 80, 60.0f, 0, 40.0, Deck machinery
WEIGHT 25, 55.0f, 3.0, 70.0, Crane
WEIGHT 120, 150, 0, 30, "Outfit"
weight 20, 100, 0, 60, Temporary staging removed
"""


def lesson_lists():
    a = weight_list_from_rows(
        SOURCE_ROWS, weight_unit="LT", length_unit="ft", label="source"
    )
    b = read_weight_lines(
        ENTERED,
        longitudinal_positive="fwd",
        weight_unit="LT",
        length_unit="ft",
        label="entered",
    )
    return a, b


def assert_effects_add_up(result, rel=1e-12):
    dw, sums = result.effect_sums()
    assert dw == pytest.approx(result.delta_weight, rel=rel, abs=1e-9)
    for got, want in zip(sums, result.delta_centres):
        assert got == pytest.approx(want, rel=rel, abs=1e-12)


# -- the lesson case -------------------------------------------------------------------------


def test_double_count_and_sign_error_add_up_to_vcg_difference():
    a, b = lesson_lists()
    r = reconcile_weight_lists(a, b, weight_unit="LT", length_unit="ft")

    assert r.a.weight == pytest.approx(1680.0)
    assert r.b.weight == pytest.approx(1745.0)
    vcg_a = 30800.0 / 1680.0
    vcg_b = 34950.0 / 1745.0
    assert r.a.vcg == pytest.approx(vcg_a, rel=1e-14)
    assert r.b.vcg == pytest.approx(vcg_b, rel=1e-14)

    twice = r.by_kind("counted_twice")
    sign = r.by_kind("sign_error")
    assert [i.name for i in twice] == ["Crane"]
    assert "Deck machinery" in twice[0].findings[0]
    assert [i.name for i in sign] == ["Temporary staging removed"]
    assert sign[0].findings == ("weight sign reversed",)
    assert {i.kind for i in r.items} == {"matched", "counted_twice", "sign_error"}

    # effects by moments, worked by hand
    crane = (25.0 * 70.0 - 25.0 * vcg_a) / 1745.0
    staging = (40.0 * 60.0 - 40.0 * vcg_a) / 1745.0
    assert twice[0].effects[2] == pytest.approx(crane, rel=1e-13)
    assert sign[0].effects[2] == pytest.approx(staging, rel=1e-13)
    assert twice[0].delta_weight == pytest.approx(25.0)
    assert sign[0].delta_weight == pytest.approx(40.0)
    # the two discrepancies are the whole difference, exactly
    assert crane + staging == pytest.approx(vcg_b - vcg_a, rel=1e-13)
    assert_effects_add_up(r)
    for item in r.by_kind("matched"):
        assert item.delta_weight == 0.0
        assert item.effects == (0.0, 0.0, 0.0)


def test_effects_add_up_on_every_axis_including_tcg():
    a, b = lesson_lists()
    r = reconcile_weight_lists(a, b, weight_unit="t", length_unit="m")
    long_ton_t = 2240 * LB_KG / 1000
    assert r.delta_centres[1] == pytest.approx(
        25.0 * long_ton_t * 3.0 * FT_M / r.b.weight, rel=1e-13
    )
    assert r.delta_centres[1] == pytest.approx(25.0 * 3.0 * FT_M / 1745.0, rel=1e-13)
    assert_effects_add_up(r)


def test_report_units_do_not_change_the_findings():
    a, b = lesson_lists()
    r1 = reconcile_weight_lists(a, b, weight_unit="LT", length_unit="ft")
    r2 = reconcile_weight_lists(a, b, weight_unit="t", length_unit="m")
    assert [(i.kind, i.name) for i in r1.items] == [(i.kind, i.name) for i in r2.items]
    assert r2.delta_centres[2] == pytest.approx(r1.delta_centres[2] * FT_M, rel=1e-12)
    assert r2.delta_weight == pytest.approx(
        r1.delta_weight * 2240 * LB_KG / 1000, rel=1e-12
    )


def test_markdown_and_rows():
    a, b = lesson_lists()
    r = reconcile_weight_lists(a, b, weight_unit="LT", length_unit="ft")
    md = r.to_markdown()
    assert "counted_twice | Crane" in md
    assert "sign_error | Temporary staging removed" in md
    assert "sum of item effects" in md
    assert "Hull structure" not in md
    assert "Hull structure" in r.to_markdown(all_items=True)
    rows = r.rows()
    assert len(rows) == len(r.items) == 6
    assert {"effect_lcg", "effect_tcg", "effect_vcg", "delta_weight"} <= set(rows[0])


def test_groups_argument_and_member_counted_twice_in_both_lists():
    a = WeightList((WeightEntry("Group", 10, 0, 0, 5), WeightEntry("Pump", 2, 0, 0, 1)))
    b = WeightList((WeightEntry("group", 10, 0, 0, 5), WeightEntry("PUMP", 2, 0, 0, 1)))
    r = reconcile_weight_lists(a, b, groups={"Group": ["pump"]})
    twice = r.by_kind("counted_twice")
    assert len(twice) == 2
    assert {i.name_a for i in twice} == {"Pump", None}
    # the same double count on both sides has no net effect
    assert math.fsum(i.delta_weight for i in twice) == 0.0
    assert r.delta_weight == 0.0


def test_repeated_name_is_counted_twice():
    a = WeightList((WeightEntry("Winch", 5, 10, 0, 8),))
    b = WeightList(
        (WeightEntry("Winch", 5, 10, 0, 8), WeightEntry("Winch", 5, 10, 0, 8))
    )
    r = reconcile_weight_lists(a, b)
    assert [i.kind for i in r.items] == ["matched", "counted_twice"]
    assert r.by_kind("counted_twice")[0].delta_weight == 5.0
    assert_effects_add_up(r)


def test_one_list_items_aliases_and_value_match():
    a = WeightList(
        (
            WeightEntry("Anchor", 4, 190, 0, 25),
            WeightEntry("Lifeboat", 3, 40, 6, 35),
            WeightEntry("Spare gear", 1, 50, 0, 10),
        )
    )
    b = WeightList(
        (
            WeightEntry("ANCH-1", 4, 190, 0, 25),
            WeightEntry("Item 7", 3, 40, 6, 35),
            WeightEntry("Radar", 0.5, 60, 0, 45),
        )
    )
    r = reconcile_weight_lists(a, b, aliases={"ANCH-1": "anchor"})
    kinds = {i.name: i.kind for i in r.items}
    assert kinds == {
        "ANCH-1": "matched",
        "Item 7": "matched",
        "Spare gear": "only_in_a",
        "Radar": "only_in_b",
    }
    item7 = next(i for i in r.items if i.name == "Item 7")
    assert item7.findings[0].startswith("name differs")
    assert r.by_kind("only_in_a")[0].delta_weight == -1.0
    assert_effects_add_up(r)


# -- units ----------------------------------------------------------------------------------


def test_unit_factors():
    assert weight_factor_t("LT") == pytest.approx(1.0160469088, rel=1e-15)
    assert weight_factor_t("long tons") == weight_factor_t("LT")
    assert weight_factor_t("ST") == pytest.approx(0.90718474, rel=1e-15)
    assert weight_factor_t("tonnes") == 1.0
    assert weight_factor_t("kN") == pytest.approx(1.0 / 9.80665, rel=1e-15)
    assert weight_factor_t("kN", gravity=9.81) == pytest.approx(1.0 / 9.81, rel=1e-15)
    assert length_factor_m("ft") == 0.3048
    assert G_N == 9.80665
    with pytest.raises(ValueError, match="weight unit"):
        weight_factor_t("kg")


@pytest.mark.parametrize(
    ("unit", "value"),
    [
        ("LT", 1000.0 / 1.0160469088),
        ("ST", 1000.0 / 0.90718474),
        ("kN", 1000.0 * 9.80665),
        ("t", 1000.0),
    ],
)
def test_same_weight_in_other_units_matches(unit, value):
    a = WeightList((WeightEntry("Block", 1000.0, 50, 0, 10),), weight_unit="t")
    b = WeightList((WeightEntry("Block", value, 50, 0, 10),), weight_unit=unit)
    r = reconcile_weight_lists(a, b)
    assert [i.kind for i in r.items] == ["matched"]
    assert r.delta_weight == pytest.approx(0.0, abs=1e-9)


def test_feet_list_matches_metre_list():
    a = WeightList((WeightEntry("Block", 10, 30.48, 0, 3.048),), length_unit="m")
    b = WeightList((WeightEntry("Block", 10, 100, 0, 10),), length_unit="ft")
    r = reconcile_weight_lists(a, b)
    assert r.items[0].kind == "matched"


@pytest.mark.parametrize(
    ("entered_as", "read_as"),
    [("LT", "t"), ("t", "LT"), ("ST", "t"), ("LT", "ST"), ("kN", "t"), ("t", "kN")],
)
def test_unit_mismatch_is_recognised(entered_as, read_as):
    true_t = 250.0
    number = true_t / weight_factor_t(entered_as)
    a = WeightList(
        (WeightEntry("Hull", 2000, 80, 0, 9), WeightEntry("Tank top", true_t, 70, 0, 2))
    )
    b = WeightList(
        (
            WeightEntry("Hull", 2000, 80, 0, 9),
            WeightEntry("Tank top", number, 70, 0, 2, weight_unit=read_as),
        )
    )
    r = reconcile_weight_lists(a, b)
    bad = r.by_kind("unit_mismatch")
    assert len(bad) == 1
    assert f"{entered_as} read as {read_as}" in bad[0].findings[0]
    assert_effects_add_up(r)


def test_feet_metres_slip_on_a_coordinate():
    a = WeightList((WeightEntry("Mast", 5, 120, 0, 30),), length_unit="m")
    b = WeightList((WeightEntry("Mast", 5, 120, 0, 30 * FT_M),), length_unit="m")
    r = reconcile_weight_lists(a, b)
    assert r.items[0].kind == "unit_mismatch"
    assert "VCG" in r.items[0].findings[0]


def test_per_row_units_override_the_list():
    a = WeightList(
        (WeightEntry("A", 1, 0, 0, 1), WeightEntry("B", 2, 0, 0, 2)), weight_unit="t"
    )
    b = weight_list_from_rows(
        [
            {"name": "A", "weight": "1", "lcg": "0", "tcg": "0", "vcg": "1"},
            {
                "name": "B",
                "weight": 2000,
                "lcg": 0,
                "tcg": 0,
                "vcg": 2000,
                "weight_unit": "t",
                "length_unit": "m",
            },
        ],
        weight_unit="t",
        length_unit="m",
    )
    # row B states kg-like numbers in tonnes: not a unit we know, so it differs
    r = reconcile_weight_lists(a, b)
    assert r.by_kind("matched")[0].name == "A"
    assert r.by_kind("differs")[0].name == "B"


# -- datum ----------------------------------------------------------------------------------


def _hull_items(lcgs, shift=0.0, sign=1, vcgs=None):
    vcgs = vcgs or [5.0 + i for i in range(len(lcgs))]
    return tuple(
        WeightEntry(f"item {i}", 10 + i, shift + sign * x, 0, z)
        for i, (x, z) in enumerate(zip(lcgs, vcgs))
    )


def test_datum_offset_is_found_and_effects_still_add_up():
    lcgs = [10.0, 35.0, 60.0, 85.0, 110.0]
    a = WeightList(_hull_items(lcgs))
    b = WeightList(_hull_items(lcgs, shift=-60.0))  # B measured from midships
    r = reconcile_weight_lists(a, b)
    (finding,) = r.datum_findings
    assert finding.axis == "lcg" and finding.kind == "offset"
    assert finding.value == pytest.approx(-60.0)
    assert finding.count == finding.of == 5
    assert {i.kind for i in r.items} == {"datum"}
    assert r.delta_centres[0] == pytest.approx(-60.0)
    assert_effects_add_up(r)
    # the suggested datum removes it
    fixed = WeightList(b.entries, datum=Datum((-finding.value, 0, 0)))
    assert {i.kind for i in reconcile_weight_lists(a, fixed).items} == {"matched"}


def test_reversed_axis_is_a_datum_not_a_sign_error():
    lcgs = [10.0, 35.0, 60.0, 85.0]
    a = WeightList(_hull_items(lcgs))
    b = WeightList(
        _hull_items(lcgs, shift=120.0, sign=-1)
    )  # B aft-positive from x = 120
    r = reconcile_weight_lists(a, b)
    (finding,) = r.datum_findings
    assert finding.kind == "reversed" and finding.value == pytest.approx(120.0)
    assert r.by_kind("sign_error") == ()
    fixed = WeightList(
        b.entries, datum=Datum((finding.origin, 0, 0), (finding.sign, 1, 1))
    )
    assert {i.kind for i in reconcile_weight_lists(a, fixed).items} == {"matched"}


def test_one_coordinate_sign_error_is_not_a_datum():
    a = WeightList(
        (
            WeightEntry("P", 3, 50, -4, 6),
            WeightEntry("S", 3, 50, 4, 6),
            WeightEntry("C", 9, 40, 0, 8),
        )
    )
    b = WeightList(
        (
            WeightEntry("P", 3, 50, 4, 6),
            WeightEntry("S", 3, 50, 4, 6),
            WeightEntry("C", 9, 40, 0, 8),
        )
    )
    r = reconcile_weight_lists(a, b)
    (bad,) = r.by_kind("sign_error")
    assert bad.name == "P" and bad.findings == ("TCG sign reversed",)
    assert r.datum_findings == ()
    assert bad.effects[1] == pytest.approx(r.delta_centres[1])
    assert_effects_add_up(r)


def test_datum_on_input_places_lists_in_one_frame():
    a = WeightList((WeightEntry("X", 1, 20, 0, 1),))
    b = WeightList(
        (WeightEntry("X", 1, 30, 0, 1),), datum=Datum((50, 0, 0), (-1, 1, 1))
    )
    assert reconcile_weight_lists(a, b).items[0].kind == "matched"


def test_named_datum_per_row():
    a = WeightList((WeightEntry("X", 1, 20, 0, 1),))
    b = WeightList(
        (WeightEntry("X", 1, 10, 0, 1, datum="mid"),), datums={"mid": Datum((10, 0, 0))}
    )
    assert reconcile_weight_lists(a, b).items[0].kind == "matched"
    with pytest.raises(ValueError, match="datum 'aft'"):
        WeightList((WeightEntry("X", 1, 10, 0, 1, datum="aft"),))


# -- empty, zero, NaN, NumPy -----------------------------------------------------------------


def test_both_lists_empty():
    r = reconcile_weight_lists(WeightList(), WeightList())
    assert r.items == ()
    assert r.a.weight == r.b.weight == 0.0
    assert r.delta_centres == (None, None, None)
    assert r.effect_sums() == (0.0, (None, None, None))
    assert "(none)" in r.to_markdown()


def test_one_list_empty():
    a = WeightList((WeightEntry("X", 5, 1, 2, 3), WeightEntry("Y", 5, 3, 2, 1)))
    r = reconcile_weight_lists(a, WeightList())
    assert [i.kind for i in r.items] == ["only_in_a", "only_in_a"]
    assert r.delta_weight == -10.0
    assert r.b.vcg is None and r.delta_centres == (None, None, None)
    assert all(i.effects == (None, None, None) for i in r.items)
    r2 = reconcile_weight_lists(WeightList(), a)
    assert [i.kind for i in r2.items] == ["only_in_b", "only_in_b"]
    assert r2.effect_sums()[1] == (None, None, None)


def test_deductions_that_cancel_leave_centre_undefined():
    a = WeightList((WeightEntry("Add", 5, 1, 0, 3), WeightEntry("Remove", -5, 1, 0, 3)))
    r = reconcile_weight_lists(a, a)
    assert r.a.vcg is None and r.a.weight == 0.0
    assert {i.kind for i in r.items} == {"matched"}


def test_zero_weight_item_moves_nothing():
    a = WeightList(
        (WeightEntry("Hull", 100, 50, 0, 5), WeightEntry("Tag", 0, 10, 0, 1))
    )
    b = WeightList(
        (WeightEntry("Hull", 100, 50, 0, 5), WeightEntry("Tag", 0, 90, 0, 9))
    )
    r = reconcile_weight_lists(a, b)
    tag = next(i for i in r.items if i.name == "Tag")
    assert tag.kind == "differs"
    assert tag.delta_weight == 0.0 and tag.effects == (0.0, 0.0, 0.0)
    assert r.delta_centres == (0.0, 0.0, 0.0)


@pytest.mark.parametrize(
    "bad", [float("nan"), float("inf"), -float("inf"), np.nan, np.float32("nan")]
)
@pytest.mark.parametrize("attr", ["weight", "lcg", "tcg", "vcg"])
def test_non_finite_values_are_refused(bad, attr):
    values = {"weight": 1.0, "lcg": 2.0, "tcg": 0.0, "vcg": 3.0, attr: bad}
    with pytest.raises(ValueError, match=f"'Item': {attr} must be finite"):
        WeightEntry("Item", **values)


def test_nan_and_text_in_rows_are_refused():
    with pytest.raises(ValueError, match="missing"):
        weight_list_from_rows(
            [{"name": "X", "weight": float("nan"), "lcg": 0, "tcg": 0, "vcg": 0}]
        )
    with pytest.raises(ValueError, match="finite"):
        weight_list_from_rows(
            [{"name": "X", "weight": "nan", "lcg": 0, "tcg": 0, "vcg": 0}]
        )
    with pytest.raises(ValueError, match="not a number"):
        weight_list_from_rows(
            [{"name": "X", "weight": "1,5", "lcg": 0, "tcg": 0, "vcg": 0}]
        )
    with pytest.raises(ValueError, match="finite"):
        read_weight_lines("WEIGHT nan, 1, 0, 2", longitudinal_positive="fwd")


@pytest.mark.parametrize("bad", [True, None, "1.0", [1.0]])
def test_non_numbers_are_refused(bad):
    with pytest.raises(ValueError, match="real number"):
        WeightEntry("Item", bad, 0, 0, 0)


def test_numpy_number_types_give_the_same_result():
    plain = WeightList((WeightEntry("A", 12, 40, 0, 7), WeightEntry("B", 3, 10, 1, 2)))
    numpy = WeightList(
        (
            WeightEntry("A", np.int64(12), np.int32(40), np.int8(0), np.uint16(7)),
            WeightEntry(
                "B", np.float32(3.0), np.float64(10.0), np.int64(1), np.float16(2.0)
            ),
        )
    )
    other = WeightList(
        (WeightEntry("A", 12, 40, 0, 7.5), WeightEntry("B", -3, 10, 1, 2))
    )
    r1 = reconcile_weight_lists(plain, other)
    r2 = reconcile_weight_lists(numpy, other)
    assert r1 == r2
    assert all(
        type(v) is float for v in (numpy.entries[0].weight, numpy.entries[1].vcg)
    )
    r3 = reconcile_weight_lists(
        plain,
        plain,
        gravity=np.float64(9.80665),
        tolerances=Tolerances(datum_min_items=np.int64(4)),
    )
    assert {i.kind for i in r3.items} == {"matched"}


def test_numpy_rows_and_dataframe_like_input():
    class Frame:
        def to_dict(self, orient):
            assert orient == "records"
            return [
                {
                    "name": "X",
                    "weight": np.float64(2.0),
                    "lcg": np.int64(3),
                    "tcg": 0,
                    "vcg": 1,
                }
            ]

    wl = weight_list_from_rows(Frame())
    assert wl.entries[0].weight == 2.0 and wl.entries[0].lcg == 3.0


def test_bad_arguments():
    with pytest.raises(ValueError, match="gravity"):
        reconcile_weight_lists(WeightList(), WeightList(), gravity=0.0)
    with pytest.raises(ValueError, match="gravity"):
        reconcile_weight_lists(WeightList(), WeightList(), gravity=float("nan"))
    with pytest.raises(ValueError, match="datum sign"):
        Datum(signs=(1, 0, 1))
    with pytest.raises(ValueError, match="datum_min_items"):
        Tolerances(datum_min_items=1)
    with pytest.raises(ValueError, match=">= 0"):
        Tolerances(length_abs=-1.0)
    with pytest.raises(ValueError, match="not a string"):
        reconcile_weight_lists(WeightList(), WeightList(), groups={"G": "pump"})
    with pytest.raises(ValueError, match="kind"):
        reconcile_weight_lists(WeightList(), WeightList()).by_kind("missing")


# -- WEIGHT line reader ----------------------------------------------------------------------


def test_weight_line_suffixes():
    text = "WEIGHT 10, 5a, 0, 2, Aft item\nWEIGHT 10, 5f, 0, 2\nWEIGHT 10, -5, 0, 2\n"
    fwd = read_weight_lines(text, longitudinal_positive="fwd")
    aft = read_weight_lines(text, longitudinal_positive="aft")
    assert [e.lcg for e in fwd.entries] == [-5.0, 5.0, -5.0]
    assert [e.lcg for e in aft.entries] == [5.0, -5.0, -5.0]
    assert [e.name for e in fwd.entries] == [
        "Aft item",
        "WEIGHT line 2",
        "WEIGHT line 3",
    ]


def test_weight_line_transverse_suffix_needs_a_convention():
    with pytest.raises(ValueError, match="positive direction"):
        read_weight_lines("WEIGHT 1, 0, 2s, 3", longitudinal_positive="fwd")
    wl = read_weight_lines(
        "WEIGHT 1, 0, 2s, 3\nWEIGHT 1, 0, 2p, 3",
        longitudinal_positive="fwd",
        transverse_positive="stbd",
    )
    assert [e.tcg for e in wl.entries] == [2.0, -2.0]


@pytest.mark.parametrize(
    ("line", "match"),
    [
        ("WEIGHT 1, 2, 3", "needs w, lcg, tcg, vcg"),
        ("WEIGHT 1, 2x, 0, 3", "suffix"),
        ("WEIGHT 1, abc, 0, 3", "not a number"),
        ("WEIGHT 1t, 2, 0, 3", "plain numbers"),
        ("WEIGHT 1, 2, 0, ", "needs w, lcg, tcg, vcg"),
    ],
)
def test_weight_line_errors(line, match):
    with pytest.raises(ValueError, match=match):
        read_weight_lines(line, longitudinal_positive="fwd")


def test_weight_lines_without_weights_and_bad_convention():
    assert (
        read_weight_lines(
            "! nothing here\nWEIGHTS are below\n", longitudinal_positive="aft"
        ).entries
        == ()
    )
    with pytest.raises(ValueError, match="longitudinal_positive"):
        read_weight_lines("", longitudinal_positive="up")


# -- command line ----------------------------------------------------------------------------


def test_command_line(tmp_path, capsys):
    src = tmp_path / "source.csv"
    src.write_text(
        "name,weight,lcg,tcg,vcg,includes\n"
        + "\n".join(
            f"{r['name']},{r['weight']},{r['lcg']},{r['tcg']},{r['vcg']},{r.get('includes', '')}"
            for r in SOURCE_ROWS
        )
        + "\n",
        encoding="utf-8",
    )
    ent = tmp_path / "entered.txt"
    ent.write_text(ENTERED, encoding="utf-8")
    md, out_csv = tmp_path / "out.md", tmp_path / "out.csv"
    args = [
        str(src),
        str(ent),
        "--a-weight-unit",
        "LT",
        "--a-length-unit",
        "ft",
        "--b-weight-unit",
        "LT",
        "--b-length-unit",
        "ft",
        "--b-longitudinal-positive",
        "fwd",
        "--weight-unit",
        "LT",
        "--length-unit",
        "ft",
        "--markdown",
        str(md),
        "--csv",
        str(out_csv),
    ]
    assert main(args) == 0
    assert "counted_twice | Crane" in md.read_text(encoding="utf-8")
    assert out_csv.read_text(encoding="utf-8").count("\n") == 7
    assert "sign_error" in capsys.readouterr().out
    with pytest.raises(SystemExit):
        main([str(src), str(ent)])


# -- second-reader review, round 2 -----------------------------------------------------------


@pytest.mark.parametrize("weight_type", [float, int, np.int32, np.float64])
def test_alias_in_includes_still_finds_the_double_count(weight_type):
    # B includes "P1" in Deck and adds P1 again; P1 is B's name for A's Pump.
    w = weight_type
    a = WeightList(
        (WeightEntry("Deck", w(10), 0, 0, 5), WeightEntry("Pump", w(2), 0, 0, 1))
    )
    b = WeightList(
        (
            WeightEntry("Deck", w(10), 0, 0, 5, includes=("P1",)),
            WeightEntry("P1", w(2), 0, 0, 1),
        )
    )
    r = reconcile_weight_lists(a, b, aliases={"P1": "Pump"})
    twice = r.by_kind("counted_twice")
    assert sorted(i.delta_weight for i in twice) == [-2.0, 2.0]
    assert {i.name for i in twice} == {"Pump", "P1"}
    assert [i.name for i in r.by_kind("matched")] == ["Deck"]
    assert_effects_add_up(r)


def test_alias_in_groups_argument_is_resolved_for_b():
    a = WeightList((WeightEntry("Deck", 10, 0, 0, 5),))
    b = WeightList((WeightEntry("Deck", 10, 0, 0, 5), WeightEntry("P1", 2, 0, 0, 1)))
    r = reconcile_weight_lists(a, b, groups={"Deck": ["P1"]}, aliases={"P1": "Pump"})
    (twice,) = r.by_kind("counted_twice")
    assert twice.name == "P1" and twice.delta_weight == 2.0


def _cli_files(tmp_path):
    src = tmp_path / "source.csv"
    src.write_text(
        "name,weight,lcg,tcg,vcg,includes\nHull,10,1,0,2,\n", encoding="utf-8"
    )
    ent = tmp_path / "entered.txt"
    ent.write_text("WEIGHT 10, 1, 0, 2, Hull\n", encoding="utf-8")
    return src, ent


@pytest.mark.parametrize(
    "outputs",
    [
        ("--csv", "{src}"),
        ("--markdown", "{src}"),
        ("--csv", "{ent}"),
        ("--markdown", "{ent_other_spelling}"),
        ("--csv", "{out}", "--markdown", "{out}"),
    ],
)
def test_command_line_refuses_to_overwrite_an_input_or_itself(tmp_path, outputs):
    src, ent = _cli_files(tmp_path)
    before = (src.read_bytes(), ent.read_bytes())
    names = {
        "src": str(src),
        "ent": str(ent),
        "ent_other_spelling": str(tmp_path / "." / "entered.txt"),
        "out": str(tmp_path / "out.txt"),
    }
    args = [str(src), str(ent), "--b-longitudinal-positive", "fwd"]
    args += [o.format(**names) for o in outputs]
    with pytest.raises(SystemExit) as exc:
        main(args)
    assert exc.value.code != 0
    assert (src.read_bytes(), ent.read_bytes()) == before
    assert not (tmp_path / "out.txt").exists()


def test_command_line_refuses_a_symlink_to_an_input(tmp_path):
    src, ent = _cli_files(tmp_path)
    link = tmp_path / "link.csv"
    link.symlink_to(src)
    before = src.read_bytes()
    with pytest.raises(SystemExit):
        main(
            [str(src), str(ent), "--b-longitudinal-positive", "fwd", "--csv", str(link)]
        )
    assert src.read_bytes() == before


def test_unnamed_weight_lines_are_matched_by_value_not_by_line_number():
    lines = ["WEIGHT 1,1,0,1", "WEIGHT 2,2,0,1"]
    a = read_weight_lines("\n".join(lines), longitudinal_positive="fwd")
    b = read_weight_lines("\n".join(reversed(lines)), longitudinal_positive="fwd")
    assert [e.name for e in a.entries] == ["WEIGHT line 1", "WEIGHT line 2"]
    r = reconcile_weight_lists(a, b)
    assert r.a.weight == r.b.weight == 3.0
    assert r.a.lcg == pytest.approx(5.0 / 3.0)
    assert r.discrepancies == ()
    assert all(i.findings == () for i in r.items)
    assert {(i.weight_a, i.weight_b) for i in r.items} == {(1.0, 1.0), (2.0, 2.0)}
    assert_effects_add_up(r)


def test_unnamed_weight_lines_are_not_repeated_names():
    text = "WEIGHT 1,1,0,1\nWEIGHT 1,1,0,1\n"
    a = read_weight_lines(text, longitudinal_positive="fwd")
    b = read_weight_lines(text, longitudinal_positive="fwd")
    r = reconcile_weight_lists(a, b)
    assert [i.kind for i in r.items] == ["matched", "matched"]


def test_unnamed_weight_line_without_a_value_match_is_a_one_list_item():
    a = read_weight_lines("WEIGHT 1,1,0,1\n", longitudinal_positive="fwd")
    b = read_weight_lines("WEIGHT 1.5,1,0,1\n", longitudinal_positive="fwd")
    r = reconcile_weight_lists(a, b)
    assert sorted(i.kind for i in r.items) == ["only_in_a", "only_in_b"]
    assert r.delta_weight == pytest.approx(0.5)
    assert_effects_add_up(r)


def test_datum_correction_fits_every_row_it_counts():
    lcg_a = [0.0, 10.0, 20.0, 30.0]
    lcg_b = [1.0, 11.0009, 21.0009, 30.9991]
    a = WeightList(tuple(WeightEntry(f"i{k}", 1, x, 0, 1) for k, x in enumerate(lcg_a)))
    b = WeightList(tuple(WeightEntry(f"i{k}", 1, x, 0, 1) for k, x in enumerate(lcg_b)))
    r = reconcile_weight_lists(a, b)
    (finding,) = r.datum_findings
    assert finding.count == finding.of == 4
    # the midpoint of the counted offsets 0.9991 .. 1.0009 is 1.0000
    assert finding.value == pytest.approx(1.0, abs=1e-12)
    assert [i.kind for i in r.items] == ["datum"] * 4
    fixed = WeightList(b.entries, datum=Datum((finding.origin, 0, 0)))
    after = reconcile_weight_lists(a, fixed)
    assert after.discrepancies == ()
    for ia, ib in zip(a.entries, fixed.entries):
        assert abs((finding.origin + ib.lcg) - ia.lcg) <= 1e-3


def test_weight_unit_finding_prints_the_measured_ratio():
    a = WeightList((WeightEntry("Block", 1, 0, 0, 1),))
    b = WeightList((WeightEntry("Block", 1.0165, 0, 0, 1),))
    r = reconcile_weight_lists(a, b)
    (bad,) = r.by_kind("unit_mismatch")
    text = bad.findings[0]
    assert "B/A = 1.0165" in text and "1.01605" not in text
    assert "t read as LT" in text and "1.016047" in text


def test_lt_read_as_tonnes_has_ratio_below_one():
    a = WeightList((WeightEntry("Block", 1000, 0, 0, 1),))  # 1000 t
    b = WeightList((WeightEntry("Block", 1000 / _LT, 0, 0, 1),))  # 984.2 entered
    (bad,) = reconcile_weight_lists(a, b).by_kind("unit_mismatch")
    assert "LT read as t" in bad.findings[0]
    assert "B/A = 0.984207" in bad.findings[0]


_LT = 2240 * LB_KG / 1000


def test_row_units_override_the_list_units():
    a = WeightList((WeightEntry("Block", 2240 * LB_KG / 1000, 3.048, 0, 3.048),))
    b = WeightList(
        (WeightEntry("Block", 1, 10, 0, 10, weight_unit="LT", length_unit="ft"),),
        weight_unit="t",
        length_unit="m",
    )
    r = reconcile_weight_lists(a, b)
    assert [i.kind for i in r.items] == ["matched"]


def test_reversal_on_the_reflection_plane_is_a_documented_limit():
    # B = 40 - A on all three, but the middle pair sits on the plane x = 20 and does not
    # differ, so only two pairs show the reversal: below the default three.
    a = WeightList(
        tuple(WeightEntry(f"i{k}", 1, x, 0, 1) for k, x in enumerate([10, 20, 30]))
    )
    b = WeightList(
        tuple(WeightEntry(f"i{k}", 1, x, 0, 1) for k, x in enumerate([30, 20, 10]))
    )
    r = reconcile_weight_lists(a, b)
    assert r.datum_findings == ()
    assert [i.kind for i in r.items] == ["matched", "differs", "differs"]


def test_fully_missing_column_and_nan_cells_are_refused():
    with pytest.raises(ValueError, match="missing"):
        weight_list_from_rows([{"name": "A", "weight": 1, "lcg": 0, "tcg": 0}])
    with pytest.raises(ValueError, match="missing"):
        weight_list_from_rows(
            [{"name": "A", "weight": math.nan, "lcg": 0, "tcg": 0, "vcg": 1}]
        )
    with pytest.raises(ValueError):
        WeightEntry("A", np.float32("nan"), 0, 0, 1)


# -- review round 3 --------------------------------------------------------------------


def _unnamed(xs):
    return read_weight_lines(
        "\n".join(f"WEIGHT 1,{x},0,1" for x in xs), longitudinal_positive="fwd"
    )


def _named(xs, origin=0.0):
    return WeightList(
        tuple(WeightEntry(str(i), 1, x, 0, 1) for i, x in enumerate(xs)),
        datum=Datum((origin, 0, 0)),
    )


R3_A = _named([0, 10, 20])


def test_r3_permutation_of_unnamed_rows_has_no_discrepancy():
    # same three rows in another order: 3 t, LCG 0.0027/3 = 0.0009 m in both lists
    r = reconcile_weight_lists(
        _unnamed([0, 0.0009, 0.0018]), _unnamed([0.0009, 0.0018, 0])
    )
    assert r.discrepancies == ()
    assert len(r.by_kind("matched")) == 3
    # pairing prefers exact matches: every pair has zero LCG difference
    for it in r.items:
        assert it.centre_a == it.centre_b


def test_r3_value_matching_keeps_a_maximum_set_of_pairs():
    # first fit pairs A 0.0005 with B 0 and leaves A 0 against B 0.0014 (0.0014 > 0.001);
    # A 0.0005 -> B 0.0014 (0.0009) and A 0 -> B 0 (exact) pair both
    r = reconcile_weight_lists(_unnamed([0.0005, 0]), _unnamed([0, 0.0014]))
    assert not r.by_kind("only_in_a") and not r.by_kind("only_in_b")
    assert len(r.by_kind("matched")) == 2


def test_r3_printed_origin_removes_the_offset_when_copied():
    xs = [0.9995, 11.0004, 21.0013]  # offsets 0.9995, 1.0004, 1.0013; midpoint 1.0004
    r = reconcile_weight_lists(R3_A, _named(xs))
    (d,) = r.datum_findings
    assert (d.count, d.of) == (3, 3)
    assert d.origin == pytest.approx(-1.0004, abs=1e-12)
    text = r.to_markdown()
    printed = re.search(r"origin (-?[0-9.,e+-]+) m", text).group(1)
    assert printed == "-1.0004"
    fixed = reconcile_weight_lists(R3_A, _named(xs, float(printed)))
    assert fixed.discrepancies == ()  # residuals -0.0009, 0, +0.0009 m


def test_r3_cli_origin_round_trip(tmp_path, capsys):
    xs = [0.9995, 11.0004, 21.0013]
    pa, pb = tmp_path / "a.csv", tmp_path / "b.csv"
    head = "name,weight,lcg,tcg,vcg\n"
    pa.write_text(head + "".join(f"{i},1,{x},0,1\n" for i, x in enumerate([0, 10, 20])))
    pb.write_text(head + "".join(f"{i},1,{x},0,1\n" for i, x in enumerate(xs)))
    assert main([str(pa), str(pb)]) == 0
    printed = re.search(r"origin (-?[0-9.]+) m", capsys.readouterr().out).group(1)
    assert main([str(pa), str(pb), "--b-origin", printed, "0", "0"]) == 0
    out = capsys.readouterr().out
    assert "Datum:" not in out
    assert "| differs" not in out and "| datum" not in out


def test_r3_window_search_finds_three_row_offset():
    # offsets 1, 1, 1.0018 span 0.0018 <= 2 x 0.001; midpoint 1.0009 fits all three
    r = reconcile_weight_lists(R3_A, _named([1, 11, 21.0018]))
    (d,) = r.datum_findings
    assert (d.kind, d.count, d.of) == ("offset", 3, 3)
    assert d.value == pytest.approx(1.0009, abs=1e-12)
    assert len(r.by_kind("datum")) == 3 and not r.by_kind("differs")
    assert (
        reconcile_weight_lists(R3_A, _named([1, 11, 21.0018], d.origin)).discrepancies
        == ()
    )


def test_r3_counted_pair_is_classed_datum_even_within_tolerance_of_zero():
    # offsets 0.0008, 0.0016, 0.0016: midpoint 0.0012 fits all three to 0.0004 m
    r = reconcile_weight_lists(R3_A, _named([0.0008, 10.0016, 20.0016]))
    (d,) = r.datum_findings
    assert (d.count, d.of) == (3, 3)
    assert d.value == pytest.approx(0.0012, abs=1e-12)
    assert len(r.by_kind("datum")) == d.count == 3


@pytest.mark.parametrize("make", [np.int32, np.int64, float])
def test_r3_numpy_integer_coordinates(make):
    a = WeightList(
        tuple(
            WeightEntry(str(i), make(1), make(x), make(0), make(1))
            for i, x in enumerate([0, 10, 20])
        )
    )
    b = WeightList(
        tuple(
            WeightEntry(str(i), make(1), make(x), make(0), make(1))
            for i, x in enumerate([2, 12, 22])
        )
    )
    (d,) = reconcile_weight_lists(a, b).datum_findings
    assert (d.value, d.origin, d.count) == (2.0, -2.0, 3)


def test_r3_nan_coordinate_is_refused():
    with pytest.raises(ValueError):
        WeightEntry("x", 1, float("nan"), 0, 1)
    with pytest.raises(ValueError):
        Datum((float("nan"), 0, 0))


def test_r3_missing_column_is_refused():
    with pytest.raises(ValueError):
        weight_list_from_rows([{"name": "x", "weight": 1, "lcg": 0, "tcg": 0}])


# -- review round 4: the printed origin is B's own datum, in B's length unit --------


def _cli_lists(tmp_path):
    # A in m: LCG 0, 10, 20; B in ft, each row 1 m further forward (x_B = x_A + 1 m)
    pa, pb = tmp_path / "a.csv", tmp_path / "b.txt"
    head = "name,weight,lcg,tcg,vcg\n"
    pa.write_text(
        head + "".join(f"x{i},1,{x},0,1\n" for i, x in enumerate([0, 10, 20]))
    )
    pb.write_text(
        "".join(
            f"WEIGHT 1,{(x + 1) / FT_M!r},0,{1 / FT_M!r},x{i}\n"
            for i, x in enumerate([0, 10, 20])
        )
    )
    return pa, pb


def test_r4_cli_mixed_units_printed_origin_removes_the_offset(tmp_path, capsys):
    pa, pb = _cli_lists(tmp_path)
    flags = ["--b-length-unit", "ft", "--b-longitudinal-positive", "fwd"]
    assert main([str(pa), str(pb), *flags]) == 0
    out = capsys.readouterr().out
    # the shift is 1 m = 1 / 0.3048 ft = 3.2808398950131235 ft, printed in B's unit
    printed = re.search(r"B datum origin (-?[0-9.e+-]+) ft", out).group(1)
    # rounded to no coarser than (0.001 m / 0.3048) / 1000 = 3.3e-6 ft
    assert float(printed) == pytest.approx(-1 / FT_M, abs=3.3e-6)
    assert float(printed) != pytest.approx(-1.0, abs=0.1)  # not the metre value
    assert main([str(pa), str(pb), *flags, "--b-origin", printed, "0", "0"]) == 0
    out = capsys.readouterr().out
    assert "Datum:" not in out and "| (none)" in out


def test_r4_printed_origin_includes_b_present_origin_and_sign():
    a = _named([0, 10, 20])
    # B has origin 5 m: common = 5 + v; rows v = -3.5, 6.5, 16.5 give 1.5, 11.5, 21.5
    b = _named([-3.5, 6.5, 16.5], origin=5.0)
    (d,) = reconcile_weight_lists(a, b).datum_findings
    assert (d.value, d.origin, d.sign) == (1.5, 3.5, 1)  # 5 - 1.5
    fixed = WeightList(b.entries, datum=Datum((d.origin, 0, 0), (d.sign, 1, 1)))
    assert reconcile_weight_lists(a, fixed).discrepancies == ()


def test_r4_reversal_in_feet_with_b_sign_minus_one():
    a = _named([10.0, 35.0, 60.0, 85.0])
    # B in ft with datum origin 40 ft, sign -1: common = (40 - v) ft;
    # B's common is 120 m - x_A, so v = 40 - (120 - x_A) / 0.3048 ft
    b = WeightList(
        tuple(
            WeightEntry(str(i), 1, 40 - (120 - x) / FT_M, 0, 1 / FT_M)
            for i, x in enumerate([10.0, 35.0, 60.0, 85.0])
        ),
        length_unit="ft",
        datum=Datum((40.0, 0, 0), (-1, 1, 1)),
    )
    (d,) = reconcile_weight_lists(a, b).datum_findings
    assert d.kind == "reversed" and d.value == pytest.approx(120.0)
    # whole datum: origin 120 / 0.3048 - 40 = 353.7007874 ft, sign +1
    assert (d.origin, d.sign) == (pytest.approx(120 / FT_M - 40, abs=3.3e-6), 1)
    fixed = WeightList(
        b.entries, length_unit="ft", datum=Datum((d.origin, 0, 0), (d.sign, 1, 1))
    )
    assert reconcile_weight_lists(a, fixed).discrepancies == ()


def test_r4_cluster_tries_shorter_windows():
    from digitalmodel.naval_architecture.weight_list_reconcile import _cluster

    # the farthest window 0.9985 .. 1.0005 has midpoint 0.9995, and both 0.9985 ends
    # fall 1.0000000000000009e-3 away; 0.9985 .. 0.9998 has midpoint 0.99915 and fits
    # 0.9985, 0.9985, 0.999, 0.9998
    values = [0.999, 0.9998, 1.0005, 1.0029, 0.0002, 0.9985, 0.9985]
    value, n = _cluster(values, 1e-3)
    assert n == 4
    assert sum(abs(v - value) <= 1e-3 for v in values) == 4


@pytest.mark.parametrize("extra", ["", ",weight"])
def test_weight_csv_ambiguous_columns(tmp_path, extra):
    path = tmp_path / "list.csv"
    path.write_text(f"name,weight,lcg,tcg,vcg{extra}\nTank,1,200,10,0,4\n")
    with pytest.raises(ValueError):
        read_weight_csv(path)


def test_weight_bom_keeps_first_moment():
    rows = read_weight_lines(
        "\ufeffWEIGHT 100,10,0,4,Tank\nWEIGHT 10,5,0,1,Pump", longitudinal_positive="fwd"
    )
    total = reconcile_weight_lists(rows, rows).a
    assert total.weight == 110
    assert total.lcg == pytest.approx(1050 / 110)


def test_repeated_names_do_not_reverse_datum():
    rows = tuple(WeightEntry("Pump", 10, x, 0, 1) for x in (10, 20, 30, 40))
    result = reconcile_weight_lists(WeightList(rows), WeightList(rows[::-1]))
    assert not result.datum_findings
    assert all(i.effects == (0, 0, 0) for i in result.items)


@pytest.mark.parametrize("gravity", [True, 0, -9.81, math.nan, math.inf])
def test_force_conversion_needs_gravity(gravity):
    with pytest.raises(ValueError, match="gravity"):
        weight_factor_t("kN", gravity)
