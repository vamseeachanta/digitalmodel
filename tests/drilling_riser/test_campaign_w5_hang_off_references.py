"""Source-only checks of the hang-off W5 document inventory.

Expected field sets are transcribed from w5_channels.extract_hang_off; the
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
    return data["nested_interfaces"]["w5_hang_off"]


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
    node = top("extract_hang_off")
    base = next(n for n in dicts(node) if "riser_kind" in keys(n))
    assert keys(base) == set(s["document_fields"]["always"])
    added = set(doc_assignments(node))
    assert added == set(s["document_fields"]["added"]) | set(
        s["document_fields"]["dynamics_only"]
    )
    assert s["document_fields"]["dynamics_only"] == ["time"]
    assert "event_series" not in added and "recoil" not in added


def test_point_names_and_record_fields():
    s = surface()
    fixed = [
        (t.elts[0].value, t.elts[1].value)
        for t in ast.walk(top("_hang_off_points"))
        if isinstance(t, ast.Tuple)
        and len(t.elts) == 5
        and isinstance(t.elts[0], ast.Constant)
    ]
    assert dict(fixed) == s["fixed_points"]
    assert "spec.hang_off.with_lmrp" in ast.unparse(top("_hang_off_points"))
    node = top("extract_hang_off")
    static = next(n for n in dicts(node) if "static" in keys(n) and "line" in keys(n))
    dynamic = next(n for n in dicts(node) if "extremes" in keys(n))
    assert keys(static) == set(s["point_fields"]["static"])
    assert keys(dynamic) == set(s["point_fields"]["dynamic"])
    assert s["point_fields"]["dynamic_conditional"] == ["tm_hull"]
    text = ast.unparse(node)
    assert "pt['tm_hull']" in text
    assert "name.startswith('stack:') or name in ('ufj', 'riser_bottom')" in text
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


def test_range_graph_lines_and_variables():
    s = surface()
    node = top("extract_hang_off")
    loop = next(
        f for f in ast.walk(node)
        if isinstance(f, ast.For) and ast.unparse(f.target) == "ln"
    )
    always = [e.value for e in loop.iter.left.elts]
    lmrp = [e.value for e in loop.iter.right.body.elts]
    assert always == s["range_graph_lines"]["always"]
    assert lmrp == s["range_graph_lines"]["with_lmrp_only"]
    assert ast.unparse(loop.iter.right.test) == "ho.with_lmrp"
    rng = ast.literal_eval(top("RANGE"))
    variables = {k for ln in always + lmrp for k, _, _ in rng[ln]}
    assert variables == set(s["range_variable_units"])


def test_stroke_ring_load_vessel_and_time_fields():
    s = surface()
    node = top("extract_hang_off")
    for key in ("ring", "top_load", "vessel"):
        found = set()
        for value in doc_assignments(node)[key]:
            inner = value.values[0]
            if isinstance(inner, ast.DictComp):
                found |= {
                    e.elts[0].value
                    for e in ast.walk(inner.generators[0].iter)
                    if isinstance(e, ast.Tuple) and len(e.elts) == 2
                }
            else:
                found |= keys(inner)
        assert found == set(s["state_units"][key]), key
    for key in ("stroke", "ring", "top_load", "vessel"):
        wrappers = {keys(v).pop() for v in doc_assignments(node)[key]}
        assert wrappers == {"static", "stats"}, key
    assert "stroke" in s["state_units"]
    time = next(n for n in dicts(node) if "dt_s" in keys(n))
    contents = doc_assignments(node)["contents"][0]
    assert keys(time) == set(s["time_units"])
    assert keys(contents) == set(s["contents_units"])


def test_top_load_unit_basis_matches_summary_conversion():
    """hang_off_summary converts the same top-load sum to newtons by * 1000.0."""
    text = ast.unparse(top("hang_off_summary"))
    assert "(ufj + spring) * 1000.0" in text
    assert "max(tot) * 1000.0" in text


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
    for key in ("ring", "top_load", "vessel"):
        for unit in s["state_units"][key].values():
            assert "assumed" in unit and "not declared in UNITS" in unit, key
    assert s["consumer_evidence_ref"] is None
    assert s["status"] == "NOT_EVALUATED"
    assert s["conditions"] and s["limitations"] and s["source_revision"]
