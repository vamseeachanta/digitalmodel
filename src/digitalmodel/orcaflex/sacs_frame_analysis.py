"""Linear static frame analysis of a sacinp model in PyNite (optional).

Needs no OrcaFlex licence. PyNiteFEA (MIT, PyPI) is an optional dependency;
``build_frame`` raises ImportError without it.

Model
-----
* One node per SACS joint. A joint with fixity ``111111`` is fully fixed.
* One 3D beam per MEMBER, between its offset ends. An offset end is tied to
  its joint by a stiff massless link (section scaled by ``RIGID_FACTOR``).
* Self-weight (case ``SW``): a uniform global -Z line load of
  mass per metre x g on each member, and each plate's weight shared equally
  between its corner joints.
* Each sacinp LOADCN becomes one case of the same name: joint loads as nodal
  forces, UNIF member loads as global line loads along the offset member.

Units: kN, m, kN/m2. Reactions are summed over the fixed joints and the
overturning moment is taken about the global origin.
"""

from __future__ import annotations

import argparse
import json
import math
from pathlib import Path

from digitalmodel.orcaflex.sacs_input import GRAVITY, SacsModel, parse_sacinp

RIGID_FACTOR = 1.0e3
SELF_WEIGHT_CASE = "SW"


def build_frame(model: SacsModel):
    """Return a PyNite FEModel3D with one load combination per case."""
    from Pynite import FEModel3D

    frame = FEModel3D()
    for jid, (x, y, z) in model.joints.items():
        frame.add_node(jid, x, y, z)
        if model.fixity.get(jid) == "111111":
            frame.def_support(jid, True, True, True, True, True, True)
    for gid, g in model.groups.items():
        nu = g.young_kpa / (2.0 * g.shear_kpa) - 1.0
        frame.add_material(gid, g.young_kpa, g.shear_kpa, nu, 0.0)
        s = g.section
        frame.add_section(gid, s["A"], s["I"], s["I"], s["J"])
        frame.add_section(gid + "_rigid", s["A"] * RIGID_FACTOR, s["I"] * RIGID_FACTOR,
                          s["I"] * RIGID_FACTOR, s["J"] * RIGID_FACTOR)

    for m in model.members:
        end_a, end_b = model.member_ends(m)
        node_a, node_b = m.joint_a, m.joint_b
        if any(m.offset_a_m):
            node_a = f"{m.name}_A"
            frame.add_node(node_a, *end_a)
            frame.add_member(f"{m.name}_linkA", m.joint_a, node_a, m.group, m.group + "_rigid")
        if any(m.offset_b_m):
            node_b = f"{m.name}_B"
            frame.add_node(node_b, *end_b)
            frame.add_member(f"{m.name}_linkB", node_b, m.joint_b, m.group, m.group + "_rigid")
        frame.add_member(m.name, node_a, node_b, m.group, m.group)
        w = -model.groups[m.group].mass_per_m_t * GRAVITY
        frame.add_member_dist_load(m.name, "FZ", w, w, case=SELF_WEIGHT_CASE)

    for p in model.plates:
        share = -model.plate_mass_t(p) * GRAVITY / len(p.joints)
        for j in p.joints:
            frame.add_node_load(j, "FZ", share, case=SELF_WEIGHT_CASE)

    cases = [SELF_WEIGHT_CASE]
    for load in model.loads:
        if load.case not in cases:
            cases.append(load.case)
        if load.kind == "JOIN":
            for axis, value in zip("XYZ", load.force_kn):
                if value:
                    frame.add_node_load(load.joints[0], "F" + axis, value, case=load.case)
            continue
        member = model.find_member(*load.joints)
        length = model.member_length(member)
        start = load.d1_m or 0.0
        end = load.d2_m if load.d2_m else length
        w1, w2 = load.w1_kn_m, load.w2_kn_m
        if (member.joint_a, member.joint_b) != load.joints:  # load given from the other end
            start, end, w1, w2 = length - end, length - start, w2, w1
        frame.add_member_dist_load(member.name, "F" + load.direction, w1, w2, start, end, case=load.case)

    for case in cases:
        frame.add_load_combo(case, {case: 1.0})
    return frame


def run_analysis(model: SacsModel) -> dict:
    """Analyse every case; return base reactions and checks per case."""
    frame = build_frame(model)
    frame.analyze_linear(check_statics=False)
    supports = [j for j, fix in model.fixity.items() if fix == "111111"]
    results = {}
    for combo in frame.load_combos:
        force = [0.0, 0.0, 0.0]
        moment = [0.0, 0.0, 0.0]
        for j in supports:
            node = frame.nodes[j]
            r = [node.RxnFX[combo], node.RxnFY[combo], node.RxnFZ[combo]]
            mr = [node.RxnMX[combo], node.RxnMY[combo], node.RxnMZ[combo]]
            x = model.joints[j]
            cross = (x[1] * r[2] - x[2] * r[1], x[2] * r[0] - x[0] * r[2], x[0] * r[1] - x[1] * r[0])
            force = [force[i] + r[i] for i in range(3)]
            moment = [moment[i] + mr[i] + cross[i] for i in range(3)]
        top = max(math.hypot(frame.nodes[j].DX[combo], frame.nodes[j].DY[combo])
                  for j in model.joints if j not in supports)
        results[combo] = {
            "label": "self-weight (members and plates)" if combo == SELF_WEIGHT_CASE
            else model.case_labels.get(combo, ""),
            "base_reaction_kn": [round(v, 4) for v in force],
            "base_moment_about_origin_knm": [round(v, 3) for v in moment],
            "max_horizontal_displacement_free_joint_m": round(top, 6),
        }
    return results


def summary(sacinp: str | Path) -> dict:
    """Mass, applied resultants and PyNite reactions for one sacinp."""
    model = parse_sacinp(sacinp)
    sw = model.self_weight()
    applied = {SELF_WEIGHT_CASE: [0.0, 0.0, -sw["mass_t"] * GRAVITY]}
    for case in dict.fromkeys(ld.case for ld in model.loads):
        applied[case] = list(model.load_resultant(case)[0])
    from importlib.metadata import version

    return {
        "solver": f"PyNiteFEA {version('PyNiteFEA')}",
        "gravity_m_s2": GRAVITY,
        "mass_t": round(sw["mass_t"], 4),
        "cog_m": [round(c, 4) for c in sw["cog_m"]],
        "applied_resultant_kn": {k: [round(v, 4) for v in f] for k, f in applied.items()},
        "cases": run_analysis(model),
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("sacinp")
    parser.add_argument("--output", help="write the summary as JSON here")
    args = parser.parse_args(argv)
    text = json.dumps(summary(args.sacinp), indent=2) + "\n"
    if args.output:
        Path(args.output).write_text(text, encoding="utf-8")
    print(text, end="")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
