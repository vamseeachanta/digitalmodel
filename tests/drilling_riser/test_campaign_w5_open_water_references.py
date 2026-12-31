"""Source-only checks of the open-water W5 document inventory.

Expected field sets are transcribed from w5_channels.extract_open_water; the
producer is parsed as text and never imported or executed. No engineering value
is evaluated.
"""

import ast
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
INVENTORY = ROOT / "docs/domains/risers/campaign-interface-references.json"


def surface():
    data = json.loads(INVENTORY.read_text(encoding="utf-8"))
    return data["nested_interfaces"]["w5_open_water"]


def tree():
    return ast.parse((ROOT / surface()["source"]).read_text(encoding="utf-8"))


def top(name):
    for n in tree().body:
        if isinstance(n, ast.FunctionDef) and n.name == name:
            return n
        if isinstance(n, ast.Assign) and any(
            isinstance(t, ast.Name) and t.id == name for t in n.targets
        ):
            return n.value
    raise KeyError(name)


def keys(mapping):
    return {k.value for k in mapping.keys if isinstance(k, ast.Constant)}


def dicts(node):
    return [n for n in ast.walk(node) if isinstance(n, ast.Dict)]


def doc_assignments(node):
    """Return {key: [assigned value nodes]} for every doc["key"] = ... statement."""
    out = {}
    for a in ast.walk(node):
        if isinstance(a, ast.Assign):
            for t in a.targets:
                if isinstance(t, ast.Subscript) and ast.unparse(t.value) == "doc":
                    out.setdefault(t.slice.value, []).append(a.value)
    return out


def test_document_fields():
    s = surface()
    node = top("extract_open_water")
    base = next(n for n in dicts(node) if "riser_kind" in keys(n))
    assert keys(base) == set(s["document_fields"]["always"])
    added = set(doc_assignments(node))
    assert added == set(s["document_fields"]["added"]) | set(
        s["document_fields"]["dynamics_only"]
    )
    assert "time" in s["document_fields"]["dynamics_only"]


def test_point_record_fields():
    s = surface()
    node = top("extract_open_water")
    static = next(n for n in dicts(node) if "static" in keys(n) and "line" in keys(n))
    dynamic = next(n for n in dicts(node) if "extremes" in keys(n))
    assert keys(static) == set(s["point_fields"]["static"])
    assert keys(dynamic) == set(s["point_fields"]["dynamic"])
    assert "pt['tm_hull']" in ast.unparse(node)
    assert s["point_fields"]["dynamic_conditional"] == ["tm_hull"]
    above = {
        t.elts[0].value
        for t in ast.walk(node)
        if isinstance(t, ast.Tuple)
        and len(t.elts) == 2
        and isinstance(t.elts[0], ast.Constant)
        and str(t.elts[0].value).endswith("_above")
    }
    load = set(ast.literal_eval(top("LOAD_VARS")))
    assert load | {"ez_angle_deg"} | above == set(s["point_variable_units"])


def test_range_graph_variables():
    s = surface()
    rng = ast.literal_eval(top("RANGE"))
    variables = set()
    for value in top("OW_RANGE").values:
        if isinstance(value, ast.Subscript) and ast.unparse(value.value) == "RANGE":
            rows = rng[value.slice.value]
        else:
            rows = ast.literal_eval(value)
        variables |= {k for k, _, _ in rows}
    assert variables == set(s["range_variable_units"])


def test_frame_stroke_tension_vessel_and_time_fields():
    s = surface()
    node = top("extract_open_water")
    found = {}
    for key in ("frame", "vessel"):
        found[key] = set()
        for value in doc_assignments(node)[key]:
            inner = value.values[0]
            if isinstance(inner, ast.DictComp):
                found[key] |= {
                    e.elts[0].value
                    for e in ast.walk(inner.generators[0].iter)
                    if isinstance(e, ast.Tuple) and len(e.elts) == 2
                }
            else:
                found[key] |= keys(inner)
        assert found[key] == set(s["state_units"][key]), key
    for key in ("stroke", "top_tension"):
        wrappers = {keys(v).pop() for v in doc_assignments(node)[key]}
        assert wrappers == {"static", "stats"}, key
        assert key in s["state_units"]
    time = next(n for n in dicts(node) if "dt_s" in keys(n))
    contents = doc_assignments(node)["contents"][0]
    assert keys(time) == set(s["time_units"])
    assert keys(contents) == set(s["contents_units"])


def test_units_match_declaration_or_are_marked_assumed():
    s = surface()
    declared = ast.literal_eval(top("UNITS"))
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
    assert s["state_units"]["stroke"] == declared["stroke"]
    # Check each frame and vessel unit on its own: one marked value must not
    # cover an unmarked one. top_tension is a single unit string.
    state = s["state_units"]
    units = [
        (key, sub, unit)
        for key in ("frame", "vessel")
        for sub, unit in state[key].items()
    ]
    units.append(("top_tension", None, state["top_tension"]))
    for key, sub, unit in units:
        assert isinstance(unit, str), (key, sub)
        assert "assumed" in unit and "not declared in UNITS" in unit, (key, sub)
    assert s["consumer_evidence_ref"] is None
    assert s["status"] == "NOT_EVALUATED"
    assert s["conditions"] and s["limitations"] and s["source_revision"]
