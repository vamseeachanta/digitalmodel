"""Counterexamples from the module-report code review (#8001)."""

import pytest

from digitalmodel.subsea.control_systems import ControlTopology, Link, Node


def one_letter_topology():
    """Host h feeds SCMs a and b; a controls tree x, b controls tree y."""
    return ControlTopology(
        nodes=(Node("h", "host"), Node("a", "scm"), Node("b", "scm"),
               Node("x", "tree"), Node("y", "tree")),
        links=(Link("ha", "h", "a"), Link("hb", "h", "b"),
               Link("ax", "a", "x"), Link("by", "b", "y")),
        host_id="h", control_mode="multiplex", architecture="all-electric",
    )


@pytest.mark.parametrize("field", ["disabled_nodes", "disabled_links"])
def test_bare_string_fault_set_is_refused(field):
    # F1: "ab" was iterated as {"a", "b"} and silently disabled both SCMs.
    value = "ab" if field == "disabled_nodes" else "ha"
    with pytest.raises(ValueError, match=f"{field} must be an iterable of IDs"):
        one_letter_topology().reachable_tree_ids(**{field: value})


def test_fault_sets_as_sequences_still_work():
    topology = one_letter_topology()
    assert topology.reachable_tree_ids(disabled_nodes=("a", "b")) == ()
    assert topology.reachable_tree_ids(disabled_nodes=["a"]) == ("y",)
    assert topology.reachable_tree_ids(disabled_links={"ha"}) == ("y",)
