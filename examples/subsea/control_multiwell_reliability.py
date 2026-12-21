# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Worked four-well control example: FMEA propagation, signal loss, availability.

Run with repository source on the import path. A host feeds one umbilical
termination assembly (UTA, a manifold node) through dual umbilical links.
Wells 1 to 3 each have dual SCMs; well 4 has a single SCM. Host, tree and
flying-lead availabilities are set to 1 so that the roll-up isolates the
umbilical, UTA and SCM contributions.

Every availability, signal level, attenuation and margin below is an
illustrative input chosen for hand arithmetic. None is component data, none is
prescribed by API 17F or ISO 13628-6, and none establishes qualification.
"""

from digitalmodel.subsea.control_systems import (
    ControlTopology,
    FailureMode,
    Link,
    Node,
    availability_rollup,
    propagate_failure_modes,
    signal_budget,
)

WELLS = ("well-1", "well-2", "well-3", "well-4")
SCMS = {
    "well-1": ("scm-1a", "scm-1b"),
    "well-2": ("scm-2a", "scm-2b"),
    "well-3": ("scm-3a", "scm-3b"),
    "well-4": ("scm-4",),
}


def build_topology() -> ControlTopology:
    """Return the four-well multiplex electro-hydraulic topology."""
    nodes = [Node("host", "host"), Node("uta", "manifold")]
    links = [Link("umb-a", "host", "uta"), Link("umb-b", "host", "uta")]
    for well, scms in SCMS.items():
        nodes.append(Node(well, "tree"))
        for scm in scms:
            nodes.append(Node(scm, "scm"))
            links += [Link(f"lead-{scm}", "uta", scm), Link(f"{scm}-{well}", scm, well)]
    return ControlTopology(nodes, links, "host", "multiplex", "electro-hydraulic")


def main() -> None:
    """Print single-point failures, a signal budget and availability roll-up."""
    model = build_topology()
    modes = (
        FailureMode("manifold", "loss-of-function", True),
        FailureMode("scm", "loss-of-function", True),
        FailureMode("scm", "single-sensor-fault", False),
        FailureMode("link", "loss-of-function", True),
    )
    for row in propagate_failure_modes(model, modes):
        if row.single_point:
            print(f"single point: {row.component_id} {row.mode} -> {row.lost_tree_ids}")

    # Illustrative levels in dBm, losses and margin in dB, length in km.
    budget = signal_budget(
        launch_level_db=10.0,
        attenuation_db_per_km=0.6,
        length_km=30.0,
        fixed_loss_db=3.0,
        receiver_threshold_db=-20.0,
        required_margin_db=6.0,
    )
    print(f"received level: {budget.received_level_db:.1f} dBm")
    print(f"margin: {budget.margin_db:.1f} dB, passes: {budget.passes}")
    print(f"maximum length: {budget.max_length_km:.1f} km")

    # Illustrative steady-state availabilities (dimensionless).
    nodes = {node.id: 1.0 for node in model.nodes}
    nodes["uta"] = 0.999
    nodes.update({scm: 0.98 for scms in SCMS.values() for scm in scms})
    links = {link.id: 1.0 for link in model.links}
    links.update({"umb-a": 0.99, "umb-b": 0.99})
    result = availability_rollup(model, nodes, links)
    for tree, value in result.tree_availability:
        print(f"{tree} availability: {value:.6f}")
    print(
        f"expected wells controlled: {result.expected_trees_controlled:.6f} of {len(WELLS)}"
    )
    print(f"all wells controlled: {result.all_trees_availability:.6f}")


if __name__ == "__main__":
    main()
