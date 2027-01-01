"""First-pass review of explicit P&ID connections."""

import numpy as np
import pytest

from digitalmodel.process_diagrams.check import Connection, Item, check_sheet


LINE = '3"-PG-1001-A1A'


def found(lines=None, items=None, connections=(), index=()):
    findings = check_sheet(lines or {}, items or {}, connections, index)
    assert all(f.message.strip() for f in findings)
    return sorted((f.rule_id, f.item) for f in findings)


@pytest.mark.parametrize("kind", ["valve", "inline"])
@pytest.mark.parametrize("size,reducer,mismatch", [(3, False, False), (4, True, False), (4, False, True)])
def test_size_at_each_connected_item(kind, size, reducer, mismatch):
    items = {"a": Item(kind, "FE-101", size), "b": Item(kind, "FE-102", 6)}
    assert found({"L": LINE}, items,
                 [Connection("L", "b", reducer=True), Connection("a", "L", reducer=reducer)],
                 ["FE-101", "FE-102"]) == ([("size-mismatch", "a")] if mismatch else [])


@pytest.mark.parametrize("kind", ["instrument", "inline", "valve"])
@pytest.mark.parametrize("tag,rule", [("PT-101", None), (" ", "missing-tag"), (None, "missing-tag"),
                                      ("P#T-101", "invalid-tag")])
def test_tag_on_item(kind, tag, rule):
    index = [tag] if rule is None else []
    assert found(items={"a": Item(kind, tag, 3)}, index=index) == ([(rule, "a")] if rule else [])


@pytest.mark.parametrize("number,invalid", [(LINE, False), ("PG-1001", True), ('3/0"-PG-1001-A1A', True)])
def test_line_number(number, invalid):
    assert found({"L": number}, {"v": Item("valve", "HV-12", 3)},
                 [Connection("v", "L")], ["HV-12"]) == ([("invalid-line", "L")] if invalid else [])


@pytest.mark.parametrize("second,expected", [
    ("PT-102", []), (" pt-101 ", [("duplicate-tag", "b")]),
])
def test_duplicate_identifiers(second, expected):
    items = {"a": Item("instrument", "PT-101"), "b": Item("instrument", second)}
    assert found(items=items, index=["PT-101", second]) == expected


@pytest.mark.parametrize("index,expected", [
    ([" pt-101 "], []), ([], [("missing-from-index", "a")]),
    (["PT-101", "TI-999"], [("missing-from-sheet", "TI-999")]),
])
def test_index_reconciliation(index, expected):
    assert found(items={"a": Item("instrument", "PT-101")}, index=index) == expected


@pytest.mark.parametrize("tags,expected", [
    (["LIC-401", "LCV-401"], []), (["HS-401", "LV-401"], []), (["HK-401", "LV-401"], []),
    (["PT-401", "HV-401", "PSV-401"], []),
    (["LIC-401", "PT-401"], [("missing-final-element", "401")]),
    (["LCV-401", "HS-402"], [("missing-controller", "401")]),
])
def test_loop_roles(tags, expected):
    items = {t: Item("valve", t, 3) if "V-" in t else Item("instrument", t) for t in tags}
    assert found(items=items, index=tags) == expected


@pytest.mark.parametrize("service,spec,marked,changes", [
    ("PG", "A1A", False, False), ("FG", "B2B", True, False),
    ("PG", "B2B", False, True), ("FG", "A1A", False, True),
])
@pytest.mark.parametrize("via_valve", [False, True])
def test_spec_break(service, spec, marked, changes, via_valve):
    lines = {"L1": LINE, "L2": f'3"-{service}-1002-{spec}-IH'}
    if via_valve:
        items = {"v": Item("valve", "HV-11", 3)}
        edges = [Connection("L1", "v"), Connection("v", "L2", spec_break=marked)]
        actual = found(lines, items, edges, ["HV-11"])
    else:
        actual = found(lines, connections=[Connection("L1", "L2", spec_break=marked)])
    assert actual == ([("unmarked-spec-break", "L1 / L2")] if changes else [])


def test_example_feed_control():
    lines = {"feed": LINE, "outlet": '3"-PG-1002-B2B'}
    items = {"controller": Item("instrument", "FIC-101"),
             "control valve": Item("valve", "FV-101", 3),
             "strainer": Item("inline", "FE-102", 4)}
    edges = [Connection("feed", "control valve"), Connection("control valve", "outlet"),
             Connection("outlet", "strainer")]
    assert found(lines, items, edges, ["FIC-101", "FV-101"]) == [
        ("missing-from-index", "strainer"), ("size-mismatch", "strainer"),
        ("unmarked-spec-break", "feed / outlet"),
    ]


def test_project_legend_can_identify_a_final_element():
    items = {"drive": Item("inline", "FY-201", 3, loop_role="final")}
    assert found(items=items, index=["FY-201"]) == [("missing-controller", "201")]


def test_unknown_endpoint_identifies_the_bad_reference():
    with pytest.raises(ValueError, match="unknown"):
        check_sheet({"L": LINE}, {}, [Connection("L", "unknown")], [])


@pytest.mark.parametrize("value", [float("nan"), b"PT-101", 101,
                                   # falsy non-text tags were missing-tag before #8459
                                   0, False, b"", np.int32(0), np.float64("nan")])
def test_non_text_tag_is_an_invalid_tag_finding(value):
    assert found(items={"a": Item("instrument", value, 3)}, index=[]) == [("invalid-tag", "a")]
    assert found(items={}, index=[value]) == [("invalid-tag", value)]


@pytest.mark.parametrize("value", [None, "", "   ", np.str_("")])
def test_none_or_blank_tag_stays_a_missing_tag_finding(value):
    assert found(items={"a": Item("instrument", value, 3)}, index=[]) == [("missing-tag", "a")]


@pytest.mark.parametrize("bad", [float("nan"), 101, b"PT-101"], ids=repr)
def test_non_text_tag_is_reported_invalid_not_a_crash(bad):
    # #8459: a NaN item tag raised AttributeError and a NaN index entry
    # escaped the TagError handler; both are now invalid-tag findings.
    assert found(items={"a": Item("instrument", bad)}) == [("invalid-tag", "a")]
    assert found(index=[bad]) == [("invalid-tag", bad)]
