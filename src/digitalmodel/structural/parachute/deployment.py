# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Equivalent-static parachute opening loads on the reference 3D frame.

Run as a module for the complete JSON calculation. See docs/deployment.md
for the assumed inputs, local axes, load path and qualification limits.
"""

import json
import math
from dataclasses import asdict, dataclass, replace

from digitalmodel.common.limits import within_limit

from . import deployment_checks as checks
from .chute_assessment import DUAL_CHUTE_DEFAULT_DIAMETER_FT, assess_all_load_cases
from .frame_geometry_3d import FrameGeometry3D, build_gt1r_frame_3d
from .frame_solver_3d import FrameResult3D, solve_frame_3d
from .stroud_sizing import DUAL_CHUTE_SPEED_THRESHOLD_MPH

GLOBAL = ("fx_lbf", "fy_lbf", "fz_lbf", "mx_lbf_in", "my_lbf_in", "mz_lbf_in")
LOCAL = (
    "axial_lbf",
    "shear_y_lbf",
    "shear_z_lbf",
    "torsion_lbf_in",
    "bending_y_lbf_in",
    "bending_z_lbf_in",
)


@dataclass(frozen=True)
class DeploymentInputs:
    """Trial values for the existing single and simultaneous dual cases."""

    weight_lbf: float = 3600
    single_diameter_ft: float = 12
    dual_diameter_ft: float = DUAL_CHUTE_DEFAULT_DIAMETER_FT
    cd: float = 1.4
    cx: float = 1.5
    rho_slug_ft3: float = 0.002378
    tube_od_in: float = 1.75
    tube_wall_in: float = 0.120
    intensity_allowable_psi: float = 37_800

    def __post_init__(self):
        checks.require_positive(**asdict(self))
        if self.cx < 1:
            raise ValueError("Opening multiplier cx must be at least one")


def _members(frame: FrameGeometry3D, result: FrameResult3D, intensity_limit: float):
    members = {}
    for m in frame.members:
        ends = []
        for node, action in zip((m.start_node, m.end_node), result.ends[m.id]):
            stresses = checks.tube_end(
                action, m.section, frame.material["fy_psi"], intensity_limit
            )
            ends.append(
                {
                    "node": node,
                    **dict(zip(LOCAL, action.tolist())),
                    "checks": stresses,
                }
            )
        unity = max(c["unity"] for end in ends for c in end["checks"].values())
        members[m.id] = dict(label=m.label, ends=ends, unity=unity, passes=within_limit(unity, 1))
    return members


def _connections(frame: FrameGeometry3D, result: FrameResult3D, spec: checks.Hardware):
    # Keep the individual end actions. Summing them at a free joint would
    # cancel the load transferred through that connection.
    attached = {node: {} for node in frame.nodes}
    sections = {member.label: member.section for member in frame.members}
    for member in frame.members:
        a, b = result.ends[member.id]
        attached[member.start_node][member.label] = a
        attached[member.end_node][member.label] = b

    joints = {}
    for connection in frame.connections:
        node, kind = connection.node_id, connection.conn_type
        ends = attached[node]
        if kind in ("bracket", "coupler_pin"):
            # Axial load in the arm is transverse to the removable pin.
            pin = spec
            if kind == "coupler_pin":
                bearing = min(
                    2 * sections["parachute_arm"]["wall"], spec.plate_thickness_in
                )
                pin = replace(spec, plate_thickness_in=bearing)
            modes = checks.clevis(math.hypot(*ends["parachute_arm"][:3]), pin)
        elif kind == "C1":
            # Two cross fasteners share the spine load and form a moment couple.
            spine = ends["center_spine_upper"]
            force = (
                math.hypot(*spine[:3]) / 2 + math.hypot(*spine[3:]) / spec.c1_spacing_in
            )
            modes = checks.clevis(force, spec)
        else:
            modes = {
                f"weld_{label}": checks.ring_weld(action, sections[label]["OD"], spec)
                for label, action in ends.items()
            }
            if node in result.reactions:
                reaction = result.reactions[node]
                if kind == "C3":
                    # Rail plate axes X, Z, -Y. Underbody plates use X, Y, Z.
                    fx, fy, fz, mx, my, mz = reaction
                    reaction = (fx, fz, -fy, mx, mz, -my)
                modes.update(checks.bolt_group(reaction, spec))
        unity = max(c["unity"] for c in modes.values())
        joints[node] = dict(type=kind, checks=modes, unity=unity, passes=within_limit(unity, 1))
    return joints


def assess_deployment(
    inputs: DeploymentInputs = DeploymentInputs(),
    hardware: checks.Hardware = checks.Hardware(),
) -> dict:
    """Return a serializable calculation for an assumed frame and hardware."""
    frame = build_gt1r_frame_3d(inputs.tube_od_in, inputs.tube_wall_in)
    # Applying the force at the bracket includes the arm upstream of the pin.
    (bracket,) = (c.node_id for c in frame.connections if c.conn_type == "bracket")
    loads = assess_all_load_cases(
        inputs.weight_lbf,
        inputs.single_diameter_ft,
        inputs.cd,
        inputs.cx,
        inputs.rho_slug_ft3,
        dual_chute_diameter_ft=inputs.dual_diameter_ft,
        cd_dual=inputs.cd,
    )
    cases = []
    for load in loads:
        peak = load.drag_force_lbs
        result = solve_frame_3d(frame, bracket, (0, -peak, 0, 0, 0, 0))
        members = _members(frame, result, inputs.intensity_allowable_psi)
        connections = _connections(frame, result, hardware)
        scope = "single canopy"
        if load.config == "dual":
            scope = "hypothetical combined load only, incompatible with a single mount"
        elif load.speed_mph >= DUAL_CHUTE_SPEED_THRESHOLD_MPH:
            scope = "single-canopy comparison at or above the dual threshold"
        cases.append(
            {
                "speed_mph": load.speed_mph,
                "config": load.config,
                "scope": scope,
                "steady_lbf": peak / inputs.cx,
                "opening_lbf": peak,
                "opening_g": peak / inputs.weight_lbf,
                "members": members,
                "governing_member": max(members, key=lambda i: members[i]["unity"]),
                "connections": connections,
                "governing_connection": max(
                    connections, key=lambda i: connections[i]["unity"]
                ),
                "passes": all(
                    item["passes"]
                    for item in (*members.values(), *connections.values())
                ),
                "reactions": {
                    n: dict(zip(GLOBAL, vector.tolist()))
                    for n, vector in result.reactions.items()
                },
            }
        )
    return {
        "basis": "Equivalent-static opening screen with assumed dimensions and limits. "
        "Installed hardware and operational use are unverified.",
        "inputs": asdict(inputs),
        "hardware": asdict(hardware),
        "material": frame.material,
        "load_node": bracket,
        "cases": cases,
    }


if __name__ == "__main__":
    print(json.dumps(assess_deployment(), indent=2, allow_nan=False))
