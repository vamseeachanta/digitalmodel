# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic structural examples; all budgets are test inputs, not design limits.

Source: RFC 8259 (2017), sections 4, 6 and 9. Expected paths, counts and
boundary values below are enumerated by hand independently of the helper.
"""

import hashlib
import json

import numpy as np
import pytest

from digitalmodel.infrastructure.input_provenance import (
    bounded_leaves,
    check_closed_fields,
    check_module_closure,
    check_stable_closure,
    descendant_closure,
    load_bounded_json,
    load_bounded_yaml,
    verify_payload_inventory,
    verify_retained_package,
)


def test_paths_do_not_collide_and_empty_containers_survive():
    """Root + three scalars + empty list + empty dict + nested dict = 7 nodes."""
    value = {"a.b": 1, "a": {"b": 2}, "": 3, "list": [], "dict": {}}
    assert bounded_leaves(value, max_nodes=7, max_depth=2) == {
        ("a.b",): 1, ("a", "b"): 2, ("",): 3, ("list",): [], ("dict",): {},
    }
    with pytest.raises(ValueError, match="node budget"):
        bounded_leaves(value, max_nodes=6, max_depth=2)


def test_sequence_indices_differ_from_mapping_keys():
    """Array index 0 and the object key '0' have different typed paths."""
    assert bounded_leaves([{"0": None}, False], max_nodes=4, max_depth=2) == {
        (0, "0"): None, (1,): False,
    }


def test_shared_alias_is_charged_for_each_occurrence():
    """Root + two shared-list visits + two scalar visits = 5 occurrences."""
    shared = ["synthetic"]
    value = {"a": shared, "b": shared}
    assert bounded_leaves(value, max_nodes=5, max_depth=2) == {
        ("a", 0): "synthetic", ("b", 0): "synthetic",
    }
    with pytest.raises(ValueError, match="node budget"):
        bounded_leaves(value, max_nodes=4, max_depth=2)


def test_alias_expansion_refuses_before_exponential_work():
    """Three doublings give 1+2+4+8=15 visits, despite four unique objects."""
    value = "leaf"
    for _ in range(3):
        value = [value, value]
    assert len(bounded_leaves(value, max_nodes=15, max_depth=3)) == 8
    with pytest.raises(ValueError, match="node budget"):
        bounded_leaves(value, max_nodes=14, max_depth=3)


@pytest.mark.parametrize("kind", ["list", "dict"])
def test_cycles_refuse(kind):
    value = [] if kind == "list" else {}
    if kind == "list":
        value.append(value)
    else:
        value["self"] = value
    with pytest.raises(ValueError, match="cycle"):
        bounded_leaves(value, max_nodes=10, max_depth=10)


def test_depth_counts_edges_and_root_is_zero():
    """The scalar in [[0]] has depth 2; root scalar has depth 0."""
    assert bounded_leaves(0, max_nodes=1, max_depth=0) == {(): 0}
    assert bounded_leaves([[0]], max_nodes=3, max_depth=2) == {(0, 0): 0}
    with pytest.raises(ValueError, match="depth"):
        bounded_leaves([[0]], max_nodes=3, max_depth=1)


@pytest.mark.parametrize("value", [{1: "bad"}, (1,), b"bytes", {"bad": object()},
                                   float("nan"), float("inf"), float("-inf")])
def test_unsupported_values_refuse(value):
    with pytest.raises(ValueError):
        bounded_leaves(value, max_nodes=10, max_depth=10)


@pytest.mark.parametrize("name,value", [("max_nodes", 0), ("max_nodes", True),
                                      ("max_depth", -1), ("max_depth", 1.5)])
def test_invalid_traversal_budgets_refuse(name, value):
    limits = {"max_nodes": 1, "max_depth": 0, name: value}
    with pytest.raises(ValueError, match="limit"):
        bounded_leaves(None, **limits)


def test_deep_traversal_does_not_depend_on_python_recursion():
    """A synthetic chain of 1500 lists has 1501 visits and one leaf."""
    value = None
    for _ in range(1500):
        value = [value]
    leaves = bounded_leaves(value, max_nodes=1501, max_depth=1500)
    assert leaves == {(0,) * 1500: None}


def test_json_exact_boundaries_and_quotes():
    """Root + string + list + scalar = 4 visits; the last has depth 2."""
    raw = json.dumps({"text": '[{\\\"', "values": [0]}).encode()
    assert load_bounded_json(raw, max_bytes=len(raw), max_nodes=4, max_depth=2) == {
        "text": '[{\\\"', "values": [0],
    }
    with pytest.raises(ValueError, match="byte"):
        load_bounded_json(raw, max_bytes=len(raw) - 1, max_nodes=4, max_depth=2)
    with pytest.raises(ValueError, match="node budget"):
        load_bounded_json(raw, max_bytes=len(raw), max_nodes=3, max_depth=2)
    with pytest.raises(ValueError, match="depth"):
        load_bounded_json(raw, max_bytes=len(raw), max_nodes=4, max_depth=1)


@pytest.mark.parametrize("raw", [b'{"a":1,"a":2}', b'{"a":{"b":0,"b":1}}',
                               b'{"a":0,"\\u0061":1}', b'NaN', b'Infinity',
                               b'-Infinity', b'1e9999', b'\xff', b'{', b'[] []'])
def test_json_ambiguous_or_invalid_values_refuse(raw):
    with pytest.raises(ValueError):
        load_bounded_json(raw, max_bytes=len(raw), max_nodes=10, max_depth=10)


def test_json_depth_refuses_before_decoder(monkeypatch):
    """The child container is at depth 1, beyond the supplied root-only limit."""
    def forbidden(*args, **kwargs):
        pytest.fail("Decoder ran before nesting preflight")

    monkeypatch.setattr(json, "loads", forbidden)
    with pytest.raises(ValueError, match="depth"):
        load_bounded_json(b"[[]]", max_bytes=4, max_nodes=2, max_depth=0)


@pytest.mark.parametrize("raw", ["{}", bytearray(b"{}"), None])
def test_json_requires_bytes(raw):
    with pytest.raises(ValueError, match="bytes"):
        load_bounded_json(raw, max_bytes=2, max_nodes=1, max_depth=0)


@pytest.mark.parametrize("limit", [0, True, -1, 1.5])
def test_json_invalid_byte_budget_refuses(limit):
    with pytest.raises(ValueError, match="limit"):
        load_bounded_json(b"0", max_bytes=limit, max_nodes=1, max_depth=0)


def inventory():
    """Synthetic retained source, derivative, ledger and receipt; no solver data."""
    payloads = {"source": b"input", "derived": b"output", "ledger": b"transform",
                "receipt": b"checked"}
    pins = {key: hashlib.sha256(value).hexdigest() for key, value in payloads.items()}
    edges = {"source": [], "derived": ["source", "ledger", "receipt"],
             "ledger": ["source"], "receipt": ["derived"]}
    return payloads, pins, edges


def test_complete_inventory_resolves_receipt_and_preserves_trust_limits():
    """Four IDs and 3+1+1=5 declared references, all resolved by hand."""
    assert verify_payload_inventory(*inventory()) == {
        "integrity": "VERIFIED", "references": "VERIFIED",
        "artifact_count": 4, "reference_count": 5,
        "inventory_completeness": "NOT_EVALUATED",
        "source_rights": "NOT_EVALUATED", "retention": "NOT_EVALUATED",
        "engineering_qualification": "NOT_EVALUATED",
    }


@pytest.mark.parametrize("fault", ["omitted_source", "omitted_derived", "omitted_ledger",
                                 "omitted_receipt", "extra", "bytes", "digest", "unknown",
                                 "missing_edges", "extra_edges", "duplicate_edge",
                                 "bad_digest", "bad_id", "string_edges", "not_bytes"])
def test_inventory_mutations_refuse(fault):
    payloads, pins, edges = inventory()
    if fault.startswith("omitted_"):
        payloads.pop(fault.removeprefix("omitted_"))
    elif fault == "extra":
        payloads["other"] = b"unbound"
    elif fault == "bytes":
        payloads["derived"] += b"changed"
    elif fault == "digest":
        pins["derived"] = pins["source"]
    elif fault == "unknown":
        edges["receipt"] = ["unresolved"]
    elif fault == "missing_edges":
        edges.pop("ledger")
    elif fault == "extra_edges":
        edges["other"] = []
    elif fault == "duplicate_edge":
        edges["source"] = ["ledger", "ledger"]
    elif fault == "bad_digest":
        pins["source"] = "invalid"
    elif fault == "bad_id":
        payloads[""] = payloads.pop("source")
    elif fault == "string_edges":
        edges["source"] = "ledger"
    else:
        payloads["source"] = "input"
    with pytest.raises(ValueError):
        verify_payload_inventory(payloads, pins, edges)


def test_inventory_cannot_authenticate_a_consistently_replaced_package():
    """Self-consistent caller pins establish equality only, never permission."""
    payloads, _, edges = inventory()
    payloads["source"] = b"replacement"
    pins = {key: hashlib.sha256(value).hexdigest() for key, value in payloads.items()}
    result = verify_payload_inventory(payloads, pins, edges)
    assert result["integrity"] == "VERIFIED"
    assert result["source_rights"] == result["retention"] == "NOT_EVALUATED"


def test_empty_inventory_is_not_evidence():
    with pytest.raises(ValueError):
        verify_payload_inventory({}, {}, {})


def test_consistent_omission_is_outside_the_inventory_trust_boundary():
    """One isolated source has no edges: a caller can omit it consistently.

    This shows why an independent required-artifact set is a caller obligation;
    the helper cannot infer a derivative or a receipt from opaque source bytes.
    """
    payloads = {"source": b"synthetic"}
    pins = {"source": hashlib.sha256(payloads["source"]).hexdigest()}
    result = verify_payload_inventory(payloads, pins, {"source": []})
    assert result["artifact_count"] == 1
    assert result["inventory_completeness"] == "NOT_EVALUATED"
    assert result["engineering_qualification"] == "NOT_EVALUATED"


@pytest.mark.parametrize("term", ["revoked", "expires", "conditions", "scope_excludes"])
def test_digest_bound_rights_terms_never_become_permission(term):
    """Opaque rights records are integrity inputs only, regardless of their terms."""
    raw = json.dumps({"decision": "permitted", term: "limiting condition"}).encode()
    result = verify_payload_inventory(
        {"rights": raw}, {"rights": hashlib.sha256(raw).hexdigest()}, {"rights": []},
    )
    assert result["integrity"] == "VERIFIED"
    assert result["source_rights"] == "NOT_EVALUATED"


@pytest.mark.parametrize("raw,expected", [
    (b'""', ""), (b'null', None), (b'true', True),
    (b'{}', {}), (b'[]', []), (b'2.5', 2.5),
])
def test_json_root_values_are_not_silently_discarded(raw, expected):
    """Every listed JSON text has one root node and no child edges."""
    value = load_bounded_json(raw, max_bytes=len(raw), max_nodes=1, max_depth=0)
    assert bounded_leaves(value, max_nodes=1, max_depth=0) == {(): expected}


def test_decoder_recursion_error_is_a_controlled_refusal(monkeypatch):
    def exhausted(*args, **kwargs):
        raise RecursionError("synthetic decoder limit")

    monkeypatch.setattr(json, "loads", exhausted)
    with pytest.raises(ValueError, match="excessive JSON"):
        load_bounded_json(b"0", max_bytes=1, max_nodes=1, max_depth=0)


# YAML admission: one node per value occurrence, aliases charged on every use,
# keys not counted (as in bounded_leaves).

def _load_yaml(raw, nodes=10, depth=3, aliases=4):
    return load_bounded_yaml(raw, max_bytes=len(raw) if raw else 1,
                             max_nodes=nodes, max_depth=depth, max_aliases=aliases)


def test_plain_mapping_loads_within_exact_budget():
    """Root + a + list + two items = 5 nodes; the list items sit at depth 2."""
    raw = b"a: 1\nb: [x, 2.5]\n"
    assert _load_yaml(raw, nodes=5, depth=2) == {"a": 1, "b": ["x", 2.5]}
    with pytest.raises(ValueError, match="node budget"):
        _load_yaml(raw, nodes=4, depth=2)
    with pytest.raises(ValueError, match="depth"):
        _load_yaml(raw, nodes=5, depth=1)


def test_alias_expansion_is_charged_per_use():
    """Root + four occurrences of a 3-node list (list + two items) = 13 nodes."""
    raw = b"a: &x [1, 2]\nb: *x\nc: *x\nd: *x\n"
    assert _load_yaml(raw, nodes=13, aliases=3)["d"] == [1, 2]
    with pytest.raises(ValueError, match="node budget"):
        _load_yaml(raw, nodes=12, aliases=3)


def test_alias_count_is_limited_before_construction():
    """Three alias events exceed an alias budget of two."""
    raw = b"a: &x [1]\nb: *x\nc: *x\nd: *x\n"
    with pytest.raises(ValueError, match="alias"):
        _load_yaml(raw, nodes=100, aliases=2)


def test_nested_alias_bomb_refuses_on_node_budget():
    """Root + 3 + 7 + 15 + 31 + 63 = 120 expanded nodes, beyond a budget of 20."""
    raw = (b"l0: &a [x, x]\nl1: &b [*a, *a]\nl2: &c [*b, *b]\n"
           b"l3: &d [*c, *c]\nl4: [*d, *d]\n")
    with pytest.raises(ValueError, match="node budget"):
        _load_yaml(raw, nodes=20, depth=6, aliases=8)


def test_depth_is_checked_on_events_before_composition():
    """Depth 5 flow sequence refuses at max_depth=4 without recursion."""
    raw = b"[[[[[1]]]]]"
    with pytest.raises(ValueError, match="depth"):
        _load_yaml(raw, nodes=10, depth=4)
    deep = b"[" * 5000 + b"]" * 5000
    with pytest.raises(ValueError, match="depth"):
        load_bounded_yaml(deep, max_bytes=len(deep), max_nodes=10,
                          max_depth=10, max_aliases=0)


@pytest.mark.parametrize("raw,match", [
    (b"a: 1\na: 2\n", "Duplicate YAML key"),  # PyYAML alone keeps the last value
    (b"base: &b {k: 1}\nderived:\n  <<: *b\n  k: 2\n", "merge keys"),
    (b"a: !!python/object:builtins.dict {}\n", "Explicit YAML tags"),
    (b"a: !!binary aGk=\n", "Explicit YAML tags"),
    (b"a: !!str 1\n", "Explicit YAML tags"),
    (b"a: !custom 1\n", "Explicit YAML tags"),
    (b"a: 1\n---\nb: 2\n", "one YAML document"),
    (b"", "one YAML document"),
    (b"? [1]\n: x\n", "Invalid or excessive YAML|keys must be strings"),
    (b"a: .nan\n", "Non-finite"),
    (b"a: [.inf]\n", "Non-finite"),
    (b"a: 2026-01-01\n", "Unsupported source value type"),  # implicit datetime
    (b"a: [1\n", "Invalid or excessive YAML"),
    (b"a: \"\\x\"\n", "Invalid or excessive YAML"),
    (b"\xff\xfe", "Invalid or excessive YAML"),  # not UTF-8
])
def test_unsafe_or_ambiguous_yaml_refuses(raw, match):
    with pytest.raises(ValueError, match=match):
        load_bounded_yaml(raw, max_bytes=max(len(raw), 1), max_nodes=50,
                          max_depth=5, max_aliases=4)


def test_byte_budget_refuses_before_parsing():
    raw = b"a: 1\n"
    with pytest.raises(ValueError, match="bounded bytes"):
        load_bounded_yaml(raw, max_bytes=len(raw) - 1, max_nodes=5,
                          max_depth=1, max_aliases=0)


@pytest.mark.parametrize("raw", ["a: 1", bytearray(b"a: 1"), None, 1])
def test_non_bytes_input_refuses(raw):
    with pytest.raises(ValueError, match="bounded bytes"):
        load_bounded_yaml(raw, max_bytes=10, max_nodes=5, max_depth=1, max_aliases=0)


@pytest.mark.parametrize("name", ["max_bytes", "max_nodes", "max_depth", "max_aliases"])
@pytest.mark.parametrize("bad", [True, np.int32(5), 5.0, -1, None, float("nan"), "5"])
def test_limits_must_be_plain_non_negative_ints(name, bad):
    limits = {"max_bytes": 10, "max_nodes": 5, "max_depth": 1, "max_aliases": 0}
    limits[name] = bad
    with pytest.raises(ValueError, match="limit"):
        load_bounded_yaml(b"a: 1", **limits)


def test_zero_alias_budget_and_root_scalars():
    """A scalar root is one node at depth zero; explicit null is kept."""
    assert load_bounded_yaml(b"null", max_bytes=4, max_nodes=1, max_depth=0,
                             max_aliases=0) is None
    assert load_bounded_yaml(b"'yes'", max_bytes=5, max_nodes=1, max_depth=0,
                             max_aliases=0) == "yes"


RIGHTS_REQUIRED = {"decision", "source_id"}
RIGHTS_OPTIONAL = {"note"}


def _closed(record):
    return check_closed_fields(record, required=RIGHTS_REQUIRED,
                               optional=RIGHTS_OPTIONAL)


def test_closed_record_with_required_and_optional_fields_passes():
    """Two required plus one optional field: all three are declared."""
    result = _closed({"decision": "permitted", "source_id": "s1", "note": "x"})
    assert result == {"field_set": "CLOSED", "field_count": 3,
                      "terms": "NOT_EVALUATED"}
    assert _closed({"decision": "permitted", "source_id": "s1"})["field_count"] == 2


@pytest.mark.parametrize("term", ["revoked", "expires", "conditions", "scope_excludes"])
def test_unknown_limiting_rights_term_refuses(term):
    """An undeclared field is refused, never ignored as permission."""
    record = {"decision": "permitted", "source_id": "s1", term: "limiting"}
    with pytest.raises(ValueError, match=f"Undeclared fields: {term}"):
        _closed(record)


def test_missing_required_field_refuses():
    with pytest.raises(ValueError, match="Missing required fields: source_id"):
        _closed({"decision": "permitted"})


def test_field_names_are_listed_in_sorted_order():
    record = {"decision": "p", "source_id": "s", "zeta": 1, "alpha": 2}
    with pytest.raises(ValueError, match="Undeclared fields: alpha, zeta$"):
        _closed(record)


@pytest.mark.parametrize("record", [
    None, [], "decision", 1, np.int32(1), float("nan"), True,
    {"decision": "p", "source_id": "s", 1: "x"},
    {"decision": "p", "source_id": "s", np.str_("note"): "x"},
    {"decision": "p", "source_id": "s", None: "x"},
    {"decision": "p", "source_id": "s", True: "x"},
])
def test_non_object_or_non_string_keys_refuse(record):
    with pytest.raises(ValueError, match="Record must be an object with string keys"):
        _closed(record)


@pytest.mark.parametrize("required,optional", [
    (set(), set()),
    ({"a"}, {"a"}),
    (["a"], set()),
    ({"a"}, ["b"]),
    ({"a", 1}, set()),
    ({"a"}, {np.str_("b")}),
    ({"a"}, {""}),
    (None, set()),
])
def test_declared_field_sets_must_be_disjoint_nonempty_strings(required, optional):
    with pytest.raises(ValueError, match="Field declaration"):
        check_closed_fields({"a": 1}, required=required, optional=optional)


def test_frozenset_declarations_and_empty_optional_are_admitted():
    result = check_closed_fields({"a": None}, required=frozenset({"a"}),
                                 optional=frozenset())
    assert result["field_count"] == 1


# Process closure: synthetic parent maps (PID -> parent PID). Expected closures
# are enumerated by hand: seed 10 -> 11 -> 12 -> 13 is a multi-generation
# chain; bound controller 30 has an ordinary child 31 and grandchild 32;
# 20 and its child 21 are unrelated; 1 is the root with parent 0 (none).
TREE = {1: 0, 10: 1, 11: 10, 12: 11, 13: 12, 20: 1, 21: 20,
        30: 1, 31: 30, 32: 31}


def test_multi_generation_descendants_of_a_seed_are_included():
    """10 and its three descendant generations; 20, 21 and 30-32 excluded."""
    assert descendant_closure(TREE, seeds={10}) == frozenset({10, 11, 12, 13})


def test_children_of_a_bound_controller_are_included():
    """Bound 30 is a closure root, so its unpinned children 31 and 32 count.

    Adding 30 only after the seed closure would give {10, 11, 12, 13, 30}.
    """
    assert descendant_closure(TREE, seeds={10}, bound={30}) == frozenset(
        {10, 11, 12, 13, 30, 31, 32})


def test_bound_pid_inside_seed_closure_and_last_leaf_seed():
    """Bound 12 is already a descendant of 10; seed 32 is a leaf (last key)."""
    assert descendant_closure(TREE, seeds={10}, bound={12}) == frozenset(
        {10, 11, 12, 13})
    assert descendant_closure(TREE, seeds={32}) == frozenset({32})


def test_root_seed_covers_whole_map_and_edge_ids_are_admitted():
    """Seed 1 (smallest positive PID, parent 0) reaches all ten entries."""
    assert descendant_closure(TREE, seeds={1}) == frozenset(TREE)
    assert descendant_closure({1: 0}, seeds={1}) == frozenset({1})


def test_unobserved_parent_is_admitted_as_outside_population():
    """Parent 99 exited or is outside the map; 5 is still a closure root."""
    assert descendant_closure({5: 99, 6: 5}, seeds={5}) == frozenset({5, 6})


@pytest.mark.parametrize("parents", [
    {10: 11, 11: 10}, {10: 10}, {1: 0, 10: 12, 11: 10, 12: 11}])
def test_parent_cycles_refuse(parents):
    with pytest.raises(ValueError, match="cycle"):
        descendant_closure(parents, seeds={10})


@pytest.mark.parametrize("bad", [
    True, np.int32(5), np.int64(5), 5.0, float("nan"), None, "5", 0, -1,
    complex(5, 0)])
def test_invalid_pids_refuse_in_every_role(bad):
    with pytest.raises(ValueError, match="PID"):
        descendant_closure({bad: 0}, seeds={1})
    if not (type(bad) is int and bad == 0):  # parent 0 means no parent
        with pytest.raises(ValueError, match="PID"):
            descendant_closure({1: 0, 2: bad}, seeds={1})
    with pytest.raises(ValueError, match="PID"):
        descendant_closure({1: 0}, seeds={bad})
    with pytest.raises(ValueError, match="PID"):
        descendant_closure({1: 0}, seeds={1}, bound={bad})


@pytest.mark.parametrize("kwargs", [
    {"seeds": set()}, {"seeds": [1]}, {"seeds": 1}, {"seeds": {7}},
    {"seeds": {1}, "bound": {7}}, {"seeds": {1}, "bound": [1]}])
def test_seed_and_bound_sets_must_be_observed_sets(kwargs):
    with pytest.raises(ValueError):
        descendant_closure({1: 0}, **kwargs)


@pytest.mark.parametrize("parents", [{}, [(1, 0)], None])
def test_parent_map_must_be_nonempty_dict(parents):
    with pytest.raises(ValueError, match="parent map"):
        descendant_closure(parents, seeds={1})


def test_identical_initial_detail_and_final_samples_are_stable():
    """Three samples of TREE with seed 10 and bound 30: seven processes."""
    receipt = check_stable_closure([TREE, dict(TREE), dict(TREE)],
                                   seeds={10}, bound={30})
    assert receipt == {"closure": "STABLE", "process_count": 7,
                       "sample_count": 3,
                       "continuous_observation": "NOT_EVALUATED"}


@pytest.mark.parametrize("index", [0, 1, 2])
def test_descendant_present_in_one_sample_only_refuses(index):
    """New child 14 of 13 in the first, middle or last sample only."""
    samples = [dict(TREE), dict(TREE), dict(TREE)]
    samples[index][14] = 13
    with pytest.raises(ValueError, match="population changed"):
        check_stable_closure(samples, seeds={10})


def test_unrelated_process_churn_does_not_refuse():
    """21 exits and 22 starts under 20; neither is in the closure of 10."""
    final = {k: v for k, v in TREE.items() if k != 21} | {22: 20}
    assert check_stable_closure([TREE, final], seeds={10})["process_count"] == 4


def test_reused_pid_with_new_parent_refuses():
    """13 is re-parented to 10 in the final sample: same set, new lineage."""
    with pytest.raises(ValueError, match="population changed"):
        check_stable_closure([TREE, TREE | {13: 10}], seeds={10})


@pytest.mark.parametrize("samples", [[TREE], [], (TREE, TREE), None])
def test_stability_needs_a_list_of_two_or_more_samples(samples):
    with pytest.raises(ValueError, match="samples"):
        check_stable_closure(samples, seeds={10})


# Retained replay package: two committed sources, a derived case and the
# check receipt the replay generates. The derived case emits references to
# both source IDs and to the receipt ID; all four must resolve in the package.
SOURCES = {"src-a": b"alpha\n", "src-b": b"beta\n"}
PACKAGE = SOURCES | {"case": b"derived", "receipt-1": b"{}"}
SOURCE_PINS = {key: hashlib.sha256(raw).hexdigest()
               for key, raw in SOURCES.items()}
EMITTED = ["src-a", "src-b", "receipt-1"]


def test_retained_package_with_resolving_references_verifies():
    """Two pinned sources retained, three distinct emitted references."""
    assert verify_retained_package(dict(PACKAGE), dict(SOURCE_PINS),
                                   list(EMITTED)) == {
        "integrity": "VERIFIED", "retention": "VERIFIED",
        "references": "VERIFIED", "source_count": 2, "reference_count": 3,
        "reproducibility": "NOT_EVALUATED", "source_rights": "NOT_EVALUATED",
        "engineering_qualification": "NOT_EVALUATED"}


def test_pin_without_retained_bytes_refuses_as_not_retained():
    """A pin alone prevents substitution but keeps no evidence (first or last)."""
    for missing in ("src-a", "src-b"):
        package = {k: v for k, v in PACKAGE.items() if k != missing}
        with pytest.raises(ValueError, match="not retained"):
            verify_retained_package(package, SOURCE_PINS, ["case"])


def test_retained_byte_drift_refuses_as_digest_mismatch():
    with pytest.raises(ValueError, match="digest mismatch"):
        verify_retained_package(PACKAGE | {"src-b": b"beta"}, SOURCE_PINS,
                                EMITTED)


@pytest.mark.parametrize("emitted", [["receipt-2"], ["src-a", "src-c"],
                                     ("case", "receipt-1", "")])
def test_unresolved_emitted_reference_refuses(emitted):
    """An unresolved receipt ID, source ID or empty ID (last element)."""
    with pytest.raises(ValueError, match="Unresolved"):
        verify_retained_package(PACKAGE, SOURCE_PINS, emitted)


def test_repeated_reference_counts_once_and_empty_list_is_admitted():
    receipt = verify_retained_package(PACKAGE, SOURCE_PINS,
                                      ["src-a", "src-a"])
    assert receipt["reference_count"] == 1
    assert verify_retained_package(PACKAGE, SOURCE_PINS, [])[
        "reference_count"] == 0


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), None, float("nan"), np.int32(1), complex(1, 0),
    bytearray(b"alpha\n"), memoryview(b"alpha\n"), "alpha\n"])
def test_non_bytes_retained_payload_refuses(bad):
    with pytest.raises(ValueError, match="bytes"):
        verify_retained_package(PACKAGE | {"src-a": bad}, SOURCE_PINS, [])


@pytest.mark.parametrize("pin", [
    None, True, "A" * 64, SOURCE_PINS["src-a"].upper(),
    SOURCE_PINS["src-a"][:-1], SOURCE_PINS["src-a"] + "0", np.str_("0" * 64)])
def test_malformed_pin_refuses(pin):
    with pytest.raises(ValueError, match="pin"):
        verify_retained_package(PACKAGE, SOURCE_PINS | {"src-a": pin}, [])


@pytest.mark.parametrize("key", [np.str_("src-z"), 1, None, True, "", "  "])
def test_invalid_ids_refuse_in_package_pins_and_references(key):
    with pytest.raises(ValueError, match="ID"):
        verify_retained_package(PACKAGE | {key: b"x"}, SOURCE_PINS, [])
    with pytest.raises(ValueError, match="ID"):
        verify_retained_package(PACKAGE, SOURCE_PINS | {key: "0" * 64}, [])
    with pytest.raises(ValueError, match="ID|Unresolved"):
        verify_retained_package(PACKAGE, SOURCE_PINS, ["src-a", key])


@pytest.mark.parametrize("args", [
    ({}, SOURCE_PINS, []), (PACKAGE, {}, []), (list(PACKAGE), SOURCE_PINS, []),
    (PACKAGE, None, []), (PACKAGE, SOURCE_PINS, "src-a"),
    (PACKAGE, SOURCE_PINS, None), (PACKAGE, SOURCE_PINS, {"src-a"})])
def test_container_types_and_empty_inventories_refuse(args):
    with pytest.raises(ValueError):
        verify_retained_package(*args)


# Runtime module inventories: parent packages and executable entrypoints.
# Every expected count below is enumerated by hand from the literal sets.

_MODULES = frozenset({"solver", "solver.io", "solver.io.yaml_in", "solver.run"})


def test_inventory_with_parents_and_entrypoints_closes():
    """Four modules; entrypoints 'solver.run:main' and 'solver.io' = 2."""
    assert check_module_closure(
        _MODULES, entrypoints={"solver.run:main", "solver.io"}) == {
        "parent_modules": "CLOSED", "entrypoints": "RESOLVED",
        "module_count": 4, "entrypoint_count": 2,
        "attributes": "NOT_EVALUATED", "module_origins": "NOT_EVALUATED",
        "bytecode_identity": "NOT_EVALUATED"}


@pytest.mark.parametrize("missing", ["solver", "solver.io"])
def test_omitted_parent_module_refuses(missing):
    with pytest.raises(ValueError, match=f"Parent module not inventoried: {missing}$"):
        check_module_closure(_MODULES - {missing}, entrypoints={"solver.run:main"})


@pytest.mark.parametrize("entry", ["solver.cli:main", "solver.cli", "other",
                                   "solver.run.main:go"])
def test_entrypoint_outside_inventory_refuses(entry):
    with pytest.raises(ValueError, match="Entrypoint module not inventoried"):
        check_module_closure(_MODULES, entrypoints={entry})


def test_single_top_level_module_with_dotted_attribute_closes():
    """First and last element of a one-module inventory are the same module."""
    receipt = check_module_closure({"tool"}, entrypoints={"tool:App.main"})
    assert receipt["module_count"] == 1 and receipt["entrypoint_count"] == 1


@pytest.mark.parametrize("bad", [
    "", " ", "solver.", ".solver", "solver..io", "solver io", "1solver",
    "solver-io", "solver:", ":main", "solver:main:x", "solver:main.",
    "solver.run:1x", "solver\n", "\u00b2",
])
def test_malformed_names_refuse_as_entrypoints(bad):
    with pytest.raises(ValueError, match="Invalid"):
        check_module_closure(_MODULES, entrypoints={bad})


@pytest.mark.parametrize("bad", ["", "solver.", "a b", "solver:main", "1x"])
def test_malformed_module_names_refuse(bad):
    with pytest.raises(ValueError, match="Invalid module name"):
        check_module_closure(_MODULES | {bad}, entrypoints={"solver.run:main"})


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.int32(1), 1.0,
                                 float("nan"), None, 1j, b"solver"])
def test_non_text_names_refuse_in_both_roles(bad):
    with pytest.raises(ValueError, match="Invalid"):
        check_module_closure(_MODULES | {bad}, entrypoints={"solver.run:main"})
    with pytest.raises(ValueError, match="Invalid"):
        check_module_closure(_MODULES, entrypoints={bad})


@pytest.mark.parametrize("kwargs", [
    {"modules": ["solver"], "entrypoints": {"solver"}},
    {"modules": {"solver"}, "entrypoints": ["solver"]},
    {"modules": "solver", "entrypoints": {"solver"}},
    {"modules": {"solver": b""}, "entrypoints": {"solver"}},
    {"modules": frozenset(), "entrypoints": {"solver"}},
    {"modules": {"solver"}, "entrypoints": set()},
])
def test_containers_must_be_nonempty_sets(kwargs):
    modules = kwargs.pop("modules")
    with pytest.raises(ValueError, match="nonempty set"):
        check_module_closure(modules, **kwargs)


def test_malformed_name_refuses_before_any_missing_parent():
    """'a.b' lacks parent 'a', but the malformed '1x' is reported first."""
    with pytest.raises(ValueError, match="Invalid module name: '1x'"):
        check_module_closure({"a.b", "1x"}, entrypoints={"a.b"})
    with pytest.raises(ValueError, match="Invalid entrypoint attribute name"):
        check_module_closure({"a.b"}, entrypoints={"a.b", "x:"})


@pytest.mark.parametrize("bad", ["solver.class", "class", "solver.run:None"])
def test_keyword_segments_refuse(bad):
    with pytest.raises(ValueError, match="Invalid"):
        check_module_closure(_MODULES, entrypoints={bad})
