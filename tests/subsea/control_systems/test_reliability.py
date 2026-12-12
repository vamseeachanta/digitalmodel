"""Behavioural checks for FMEA propagation, signal budget and availability."""

import math
import runpy
from pathlib import Path

import pytest

import digitalmodel.subsea.umbilicals as umbilicals
from digitalmodel.subsea.control_systems import (
    ControlTopology,
    FailureMode,
    Link,
    Node,
    availability_rollup,
    propagate_failure_modes,
    signal_budget,
)
from digitalmodel.subsea.control_systems.reliability import MAX_UNCERTAIN_COMPONENTS


def field():
    """Dual umbilical to a manifold; tree-a dual SCM, tree-b single SCM."""
    return ControlTopology(
        nodes=(
            Node("host", "host"),
            Node("man", "manifold"),
            Node("scm-a1", "scm"),
            Node("scm-a2", "scm"),
            Node("scm-b", "scm"),
            Node("tree-a", "tree"),
            Node("tree-b", "tree"),
        ),
        links=(
            Link("umb-1", "host", "man"),
            Link("umb-2", "host", "man"),
            Link("j-a1", "man", "scm-a1"),
            Link("j-a2", "man", "scm-a2"),
            Link("j-b", "man", "scm-b"),
            Link("a1", "scm-a1", "tree-a"),
            Link("a2", "scm-a2", "tree-a"),
            Link("b", "scm-b", "tree-b"),
        ),
        host_id="host",
        control_mode="multiplex",
        architecture="all-electric",
    )


LOSS = [
    FailureMode(c, "loss", True) for c in ("host", "manifold", "scm", "tree", "link")
]


def lost_by_component(rows):
    return {row.component_id: row.lost_tree_ids for row in rows}


def test_fmea_propagates_single_failures_through_topology():
    lost = lost_by_component(propagate_failure_modes(field(), LOSS))
    assert lost == {
        "host": ("tree-a", "tree-b"),
        "man": ("tree-a", "tree-b"),
        "scm-a1": (),
        "scm-a2": (),
        "scm-b": ("tree-b",),
        "tree-a": ("tree-a",),
        "tree-b": ("tree-b",),
        "umb-1": (),
        "umb-2": (),
        "j-a1": (),
        "j-a2": (),
        "j-b": ("tree-b",),
        "a1": (),
        "a2": (),
        "b": ("tree-b",),
    }


def test_fmea_rows_are_sorted_and_flag_single_points():
    rows = propagate_failure_modes(field(), reversed(LOSS))
    assert [r.component_class for r in rows][:2] == ["host", "manifold"]
    assert [r.component_id for r in rows if r.component_class == "scm"] == [
        "scm-a1",
        "scm-a2",
        "scm-b",
    ]
    single = sorted(r.component_id for r in rows if r.single_point)
    assert single == ["b", "host", "j-b", "man", "scm-b", "tree-a", "tree-b"]


def test_mode_without_connectivity_loss_has_no_propagated_effect():
    rows = propagate_failure_modes(
        field(), [FailureMode("manifold", "sensor drift", False)]
    )
    assert [(r.component_id, r.lost_tree_ids, r.single_point) for r in rows] == [
        ("man", (), False)
    ]


def test_fmea_lost_trees_exclude_trees_already_unreachable():
    model = field()
    cut = ControlTopology(
        model.nodes, model.links[:-1], "host", "multiplex", "all-electric"
    )
    lost = lost_by_component(propagate_failure_modes(cut, LOSS))
    assert lost["man"] == ("tree-a",)
    assert lost["scm-b"] == ()


def test_fmea_input_validation():
    with pytest.raises(ValueError, match="duplicate"):
        propagate_failure_modes(field(), [FailureMode("scm", "x", True)] * 2)
    with pytest.raises(ValueError, match="component_class"):
        FailureMode("valve", "x", True)
    with pytest.raises(ValueError, match="mode"):
        FailureMode("scm", " ", True)
    with pytest.raises(ValueError, match="loses_connectivity"):
        FailureMode("scm", "x", 1)


BUDGET = dict(
    launch_level_db=10.0,
    attenuation_db_per_km=0.6,
    length_km=30.0,
    fixed_loss_db=3.0,
    receiver_threshold_db=-20.0,
    required_margin_db=6.0,
)


def test_signal_budget_hand_values():
    # received = 10 - 0.6*30 - 3 = -11 dBm; margin = -11 - (-20) = 9 dB
    # reach = (10 - 3 + 20 - 6) / 0.6 = 35 km
    result = signal_budget(**BUDGET)
    assert result.received_level_db == pytest.approx(-11.0)
    assert result.margin_db == pytest.approx(9.0)
    assert result.passes is True
    assert result.max_length_km == pytest.approx(35.0)


def test_signal_budget_fails_beyond_reach_and_loss_is_linear_in_length():
    at_reach = signal_budget(**{**BUDGET, "length_km": 35.0})
    beyond = signal_budget(**{**BUDGET, "length_km": 40.0})
    assert at_reach.margin_db == pytest.approx(6.0) and at_reach.passes
    assert beyond.margin_db == pytest.approx(3.0) and not beyond.passes
    assert at_reach.received_level_db - beyond.received_level_db == pytest.approx(
        0.6 * 5
    )


def test_signal_budget_passes_at_its_own_reported_reach():
    # reach = (15.1 - 7.6 + 59.9 - 4.5) / 1.33 = 47.293 km; at that length the
    # floating-point margin is 4.499999999999993 dB against 4.5 dB required.
    case = {
        **BUDGET,
        "launch_level_db": 15.1,
        "attenuation_db_per_km": 1.33,
        "fixed_loss_db": 7.6,
        "receiver_threshold_db": -59.9,
        "required_margin_db": 4.5,
    }
    reach = signal_budget(**case).max_length_km
    assert reach == pytest.approx(62.9 / 1.33)
    at_reach = signal_budget(**{**case, "length_km": reach})
    assert at_reach.margin_db == pytest.approx(4.5)
    assert at_reach.passes is True
    assert signal_budget(**{**case, "length_km": reach + 0.01}).passes is False


def test_signal_budget_reach_floors_at_zero():
    result = signal_budget(**{**BUDGET, "fixed_loss_db": 40.0, "length_km": 0.0})
    assert result.max_length_km == 0.0 and not result.passes


@pytest.mark.parametrize(
    "field_name, value",
    [
        ("attenuation_db_per_km", 0.0),
        ("length_km", -1.0),
        ("fixed_loss_db", -1.0),
        ("required_margin_db", -1.0),
        ("launch_level_db", math.nan),
        ("receiver_threshold_db", True),
        ("length_km", "30"),
    ],
)
def test_signal_budget_rejects_invalid_inputs(field_name, value):
    with pytest.raises(ValueError, match=field_name):
        signal_budget(**{**BUDGET, field_name: value})


def availabilities(model, umb=0.99, man=0.999, scm=0.98):
    nodes = {n.id: 1.0 for n in model.nodes}
    nodes["man"] = man
    nodes.update({n.id: scm for n in model.nodes if n.kind == "scm"})
    links = {k.id: 1.0 for k in model.links}
    links.update({"umb-1": umb, "umb-2": umb})
    return nodes, links


def test_availability_matches_series_parallel_closed_form():
    model = field()
    result = availability_rollup(model, *availabilities(model))
    umb, man = 1 - 0.01**2, 0.999
    tree_a, tree_b = umb * man * (1 - 0.02**2), umb * man * 0.98
    values = dict(result.tree_availability)
    assert values["tree-a"] == pytest.approx(tree_a, rel=1e-12)
    assert values["tree-b"] == pytest.approx(tree_b, rel=1e-12)
    assert result.expected_trees_controlled == pytest.approx(tree_a + tree_b, rel=1e-12)
    both = umb * man * (1 - 0.02**2) * 0.98
    assert result.all_trees_availability == pytest.approx(both, rel=1e-12)
    # Shared umbilicals and manifold make the trees dependent.
    assert result.all_trees_availability > tree_a * tree_b
    assert result.enumerated_states == 2**6


def test_availability_fixed_states_and_certain_components():
    model = field()
    nodes, links = availabilities(model)
    links["umb-1"] = 0.0
    nodes["scm-b"] = 1.0
    values = dict(availability_rollup(model, nodes, links).tree_availability)
    assert values["tree-b"] == pytest.approx(0.99 * 0.999, rel=1e-12)
    nodes["man"] = 0.0
    result = availability_rollup(model, nodes, links)
    assert dict(result.tree_availability) == {"tree-a": 0.0, "tree-b": 0.0}
    assert result.all_trees_availability == 0.0


def test_availability_input_validation():
    model = field()
    nodes, links = availabilities(model)
    with pytest.raises(ValueError, match="node_availability.*missing"):
        availability_rollup(
            model, {k: v for k, v in nodes.items() if k != "host"}, links
        )
    with pytest.raises(ValueError, match="link_availability.*unknown"):
        availability_rollup(model, nodes, {**links, "ghost": 1.0})
    with pytest.raises(ValueError, match=r"\[0, 1\]"):
        availability_rollup(model, {**nodes, "man": 1.5}, links)
    with pytest.raises(ValueError, match="tree"):
        no_tree = ControlTopology(
            (Node("h", "host"),), (), "h", "multiplex", "all-electric"
        )
        availability_rollup(no_tree, {"h": 1.0}, {})


def test_availability_enumeration_limit():
    count = MAX_UNCERTAIN_COMPONENTS + 1
    nodes = (Node("h", "host"), Node("t", "tree"))
    links = tuple(Link(f"l{i}", "h", "t") for i in range(count))
    model = ControlTopology(nodes, links, "h", "multiplex", "all-electric")
    with pytest.raises(ValueError, match="uncertain"):
        availability_rollup(model, {"h": 1.0, "t": 1.0}, {k.id: 0.5 for k in links})


def test_worked_multiwell_example_matches_closed_form(capsys):
    example = (
        Path(__file__).resolve().parents[3]
        / "examples/subsea/control_multiwell_reliability.py"
    )
    runpy.run_path(str(example), run_name="__main__")
    umb, man, dual, single = 1 - 0.01**2, 0.999, 1 - 0.02**2, 0.98
    dual_well, single_well = umb * man * dual, umb * man * single
    assert capsys.readouterr().out.splitlines() == [
        "single point: uta loss-of-function -> ('well-1', 'well-2', 'well-3', 'well-4')",
        "single point: scm-4 loss-of-function -> ('well-4',)",
        "single point: lead-scm-4 loss-of-function -> ('well-4',)",
        "single point: scm-4-well-4 loss-of-function -> ('well-4',)",
        "received level: -11.0 dBm",
        "margin: 9.0 dB, passes: True",
        "maximum length: 35.0 km",
        f"well-1 availability: {dual_well:.6f}",
        f"well-2 availability: {dual_well:.6f}",
        f"well-3 availability: {dual_well:.6f}",
        f"well-4 availability: {single_well:.6f}",
        f"expected wells controlled: {3 * dual_well + single_well:.6f} of 4",
        f"all wells controlled: {umb * man * dual**3 * single:.6f}",
    ]


def test_umbilicals_docstring_no_longer_defers_control_systems():
    doc = umbilicals.__doc__
    assert "Deferred" not in doc
    assert "control_systems" in doc
