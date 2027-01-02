"""Linear static frame analysis of a sacinp model in PyNite (optional).

Needs no OrcaFlex licence. PyNiteFEA (MIT, PyPI) is an optional dependency;
``build_frame`` raises ImportError without it.

Model
-----
* One node per SACS joint. Each 1 in a joint's six-digit fixity code
  (``FIXED`` = ``111111``, ``PINNED`` = ``111000``) restrains that degree
  of freedom; the reader refuses other codes and member releases.
* One 3D beam per MEMBER, between its offset ends. An offset end is tied to
  its joint by a stiff massless link (section scaled by ``RIGID_FACTOR``).
* Self-weight (case ``SW``): a uniform global -Z line load of
  mass per metre x g on each member, and each plate's weight lumped at its
  corners by area (one third of each fan triangle per corner), which keeps
  the plate's resultant at its area centroid.
* Each sacinp LOADCN becomes one case of the same name (a sacinp case
  named ``SW`` is refused, so it cannot merge with the self-weight): joint forces and
  moments as nodal loads, UNIF member loads as global line loads along the
  offset member, using the reader's own span (``SacsModel.unif_span``),
  and CONC member loads as global point loads on the offset member
  (``SacsModel.conc_point``).

Units: kN, m, kN/m2. Reactions are summed over the supported joints and the
overturning moment is taken about the global origin.
"""

from __future__ import annotations

import argparse
import json
import math
from pathlib import Path

from digitalmodel.orcaflex.sacs_input import GRAVITY, SacsInputError, SacsModel, parse_sacinp

RIGID_FACTOR = 1.0e3
SELF_WEIGHT_CASE = "SW"


def _refuse_case_collision(model: SacsModel) -> None:
    """A sacinp case named like the self-weight case would merge with it."""
    if SELF_WEIGHT_CASE in model.cases():
        raise SacsInputError(f"load case {SELF_WEIGHT_CASE!r} is reserved for the computed self-weight; "
                             "rename the sacinp LOADCN")


def build_frame(model: SacsModel):
    """Return a PyNite FEModel3D with one load combination per case."""
    _refuse_case_collision(model)
    from Pynite import FEModel3D

    frame = FEModel3D()
    for jid, (x, y, z) in model.joints.items():
        frame.add_node(jid, x, y, z)
        code = model.fixity.get(jid, "")
        if code:
            frame.def_support(jid, *(c == "1" for c in code))
    for gid, g in model.groups.items():
        if g.named_section is not None:
            raise SacsInputError(f"GRUP {gid}: frame analysis requires tubes, WF bending axes are unsupported")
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
        for j, weight in model.plate_corner_weights_kn(p).items():
            frame.add_node_load(j, "FZ", -weight, case=SELF_WEIGHT_CASE)

    cases = [SELF_WEIGHT_CASE]
    for load in model.loads:
        if load.case not in cases:
            cases.append(load.case)
        if load.kind == "JOIN":
            for kind, values in (("F", load.force_kn), ("M", load.moment_knm)):
                for axis, value in zip("XYZ", values):
                    if value:
                        frame.add_node_load(load.joints[0], kind + axis, value, case=load.case)
            continue
        if load.kind == "CONC":
            member, distance, _ = model.conc_point(load)
            if load.p_kn:
                frame.add_member_pt_load(member.name, "F" + load.direction, load.p_kn, distance, case=load.case)
            continue
        span = model.unif_span(load)
        frame.add_member_dist_load(span.member.name, "F" + load.direction, span.w_start, span.w_end,
                                   span.start_m, span.end_m, case=load.case)

    for case in cases:
        frame.add_load_combo(case, {case: 1.0})
    # PyNiteFEA 2.0.2 connects every intervening node, even when the
    # MEMBER card names only the two ends. Check its actual subdivision.
    for member in frame.members.values():
        member.descritize()
        if len(member.sub_members) > 1:
            raise SacsInputError(f"member {member.name}: PyNite would connect an intermediate node")
    return frame


def run_analysis(model: SacsModel) -> dict:
    """Analyse every case; return base reactions and checks per case."""
    frame = build_frame(model)
    frame.analyze_linear(check_statics=False)
    supports = model.supports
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
        top = max((math.hypot(frame.nodes[j].DX[combo], frame.nodes[j].DY[combo])
                   for j in model.joints if j not in supports), default=None)
        results[combo] = {
            "label": "self-weight (members and plates)" if combo == SELF_WEIGHT_CASE
            else model.case_labels.get(combo, ""),
            "base_reaction_kn": [round(v, 4) for v in force],
            "base_moment_about_origin_knm": [round(v, 3) for v in moment],
            "max_horizontal_displacement_free_joint_m": None if top is None else round(top, 6),
        }
    return results


def summary(sacinp: str | Path) -> dict:
    """Mass, applied resultants and PyNite reactions for one sacinp."""
    model = parse_sacinp(sacinp)
    _refuse_case_collision(model)
    sw = model.self_weight()
    weight = sw["mass_t"] * GRAVITY
    cog = sw["cog_m"]
    applied = {SELF_WEIGHT_CASE: [0.0, 0.0, -weight]}
    # weight -W at the centre of gravity: r x (0, 0, -W) = (-y W, x W, 0)
    applied_moment = {SELF_WEIGHT_CASE: [-cog[1] * weight, cog[0] * weight, 0.0]}
    for case in model.cases():
        force, moment = model.load_resultant(case)
        applied[case], applied_moment[case] = list(force), list(moment)
    from importlib.metadata import version

    return {
        "solver": f"PyNiteFEA {version('PyNiteFEA')}",
        "gravity_m_s2": GRAVITY,
        "mass_t": round(sw["mass_t"], 4),
        "cog_m": [round(c, 4) for c in sw["cog_m"]],
        "applied_resultant_kn": {k: [round(v, 4) for v in f] for k, f in applied.items()},
        "applied_moment_about_origin_knm": {k: [round(v, 3) for v in m] for k, m in applied_moment.items()},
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
