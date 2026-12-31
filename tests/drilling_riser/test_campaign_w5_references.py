"""Source-only checks of the drilling W5 point, range-graph and event inventory.

Expected field sets are transcribed from w5_channels.py; the producer is parsed
as text and never imported or executed. No engineering value is evaluated.
"""

import ast
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
INVENTORY = ROOT / "docs/domains/risers/campaign-interface-references.json"


def surface():
    data = json.loads(INVENTORY.read_text(encoding="utf-8"))
    return data["nested_interfaces"]["w5_drilling"]


def tree():
    return ast.parse((ROOT / surface()["source"]).read_text(encoding="utf-8"))


def function(name):
    return next(
        n for n in tree().body if isinstance(n, ast.FunctionDef) and n.name == name
    )


def constant(name):
    node = next(
        n
        for n in tree().body
        if isinstance(n, ast.Assign)
        and any(isinstance(t, ast.Name) and t.id == name for t in n.targets)
    )
    return node.value


def keys(mapping):
    return {k.value for k in mapping.keys if isinstance(k, ast.Constant)}


def dicts(node):
    return [n for n in ast.walk(node) if isinstance(n, ast.Dict)]


def test_point_record_and_variable_fields():
    s = surface()
    node = function("extract")
    static = next(n for n in dicts(node) if "static" in keys(n) and "line" in keys(n))
    dynamic = next(n for n in dicts(node) if "extremes" in keys(n))
    assert keys(static) == set(s["point_fields"]["static"])
    assert keys(dynamic) == set(s["point_fields"]["dynamic"])
    assert "tm_hull" in ast.unparse(node)
    assert s["point_fields"]["dynamic_conditional"] == ["tm_hull"]
    load = set(ast.literal_eval(constant("LOAD_VARS")))
    above = {
        t.elts[0].value
        for t in ast.walk(node)
        if isinstance(t, ast.Tuple)
        and len(t.elts) == 2
        and isinstance(t.elts[0], ast.Constant)
        and str(t.elts[0].value).endswith("_above")
    }
    assert load | {"ez_angle_deg"} | above == set(s["point_variable_units"])


def test_statistics_and_row_fields():
    s = surface()
    stats = next(
        n.value for n in ast.walk(function("stats")) if isinstance(n, ast.Return)
    )
    row = next(n.value for n in ast.walk(function("_row")) if isinstance(n, ast.Return))
    extreme = next(n for n in dicts(function("extreme_rows")) if "driver" in keys(n))
    assert keys(stats) == set(s["stats_units"])
    assert keys(row) | keys(extreme) == set(s["extreme_row_fields"])


def test_range_graph_fields():
    s = surface()
    rows = ast.literal_eval(constant("RANGE"))
    assert {k for spec in rows.values() for k, _, _ in spec} == set(
        s["range_variable_units"]
    )
    assert {kind for spec in rows.values() for _, _, kind in spec} == set(
        s["range_suffixes"]["dynamics"]
    )
    out = next(n for n in dicts(function("_range_graph")) if "axis_of" in keys(n))
    assert keys(out) == set(s["range_graph_fields"])


def test_event_series_and_recoil_fields():
    s = surface()
    node = function("event_series")
    ch = next(n for n in dicts(node) if "vessel_x" in keys(n))
    out = next(n for n in dicts(node) if "dt_s" in keys(n))
    added = {
        t.slice.value
        for a in ast.walk(node)
        if isinstance(a, ast.Assign)
        for t in a.targets
        if isinstance(t, ast.Subscript) and ast.unparse(t.value) == "ch"
    }
    assert keys(ch) | added | keys(out) == set(s["event_series_units"])
    recoil = next(
        n.value
        for n in ast.walk(function("recoil_summary"))
        if isinstance(n, ast.Return)
    )
    assert keys(recoil) == set(s["recoil_units"])


def test_units_match_declaration_or_are_marked_undeclared():
    s = surface()
    declared = ast.literal_eval(constant("UNITS"))
    maps = ("point_variable_units", "range_variable_units")
    # Check each map on its own: te, tw and m are in both, and a merged dict
    # would compare only the range unit of those keys.
    undeclared = sorted(set().union(*(s[m] for m in maps)) - set(declared))
    assert undeclared == s["undeclared_in_UNITS"]
    for m in maps:
        for key, unit in s[m].items():
            if key in declared:
                assert unit == declared[key], (m, key)
            else:
                assert "not declared in UNITS" in unit, (m, key)
    assert s["consumer_evidence_ref"] is None
    assert s["status"] == "NOT_EVALUATED"
    assert s["conditions"] and s["limitations"] and s["source_revision"]
