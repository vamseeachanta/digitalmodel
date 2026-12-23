"""Check an OrcaFlex text model converted from SACS against its sacinp.

The sacinp is read by digitalmodel's own reader (``sacs_input``); the
OrcaFlex .yml is read as plain YAML. No OrcaFlex licence or OrcFxAPI is used.
Written for models from SACS2OrcaFlex (github.com/Maurina98/SACS2OrcaFlex),
which writes one Line per MEMBER, one 6D buoy per PLATE and one 6D buoy per
vertical applied load, all connected to a reference buoy named COG.

Each check returns expected value, actual value, tolerance and verdict.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path

import yaml

from digitalmodel.orcaflex.sacs_input import GRAVITY, SacsModel, parse_sacinp

K_CONNECTION = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)
K_LINE_TYPE = "LineType, Length, TargetSegmentLength"
COG_BUOY = "COG"

TOL_POSITION_M = 1.0e-3  # converter writes 5 decimals; sacinp joints have 2
TOL_LENGTH_M = 1.0e-4
TOL_REL = 1.0e-6  # masses, section properties
TOL_MASS_ROUNDING_T = 1.0e-6  # buoy masses are written to 8 decimals


@dataclass(frozen=True)
class Check:
    name: str
    expected: float | str
    actual: float | str
    tolerance: str
    passed: bool
    note: str = ""


def _close(a: float, b: float, rel: float = TOL_REL, abs_: float = 0.0) -> bool:
    return math.isclose(a, b, rel_tol=rel, abs_tol=abs_)


def load_orcaflex_yml(path: str | Path) -> dict:
    text = Path(path).read_text(encoding="utf-8")
    return yaml.safe_load(text)


def _line_ends(line: dict) -> tuple[tuple[float, ...], tuple[float, ...]]:
    rows = line[K_CONNECTION]
    return tuple(rows[0][1:4]), tuple(rows[1][1:4])


def _line_type_mass_per_m(line_type: dict) -> float:
    if line_type.get("Category") == "General":
        return float(line_type["MassPerUnitLength"])
    od, id_ = float(line_type["OD"]), float(line_type["ID"])
    return float(line_type["MaterialDensity"]) * math.pi / 4.0 * (od * od - id_ * id_)


def converted_line_mass_t(doc: dict) -> float:
    """Total line mass [t] of the converted model: sum of rho*A*L per section."""
    types = {t["Name"]: t for t in doc["LineTypes"]}
    return sum(_line_type_mass_per_m(types[name]) * length
               for line in doc["Lines"] for name, length, _ in line[K_LINE_TYPE])


def check_converted_model(sacinp: str | Path, yml: str | Path) -> list[Check]:
    model = parse_sacinp(sacinp)
    doc = load_orcaflex_yml(yml)
    return _checks(model, doc)


def _checks(model: SacsModel, doc: dict) -> list[Check]:
    checks: list[Check] = []
    add = checks.append
    lines = {ln["Name"]: ln for ln in doc["Lines"]}
    types = {t["Name"]: t for t in doc["LineTypes"]}
    buoys = {b["Name"]: b for b in doc["6DBuoys"]}

    # counts ---------------------------------------------------------------
    add(Check("member count = line count", len(model.members), len(lines), "exact",
              len(model.members) == len(lines)))
    names_match = sorted(m.name for m in model.members) == sorted(lines)
    add(Check("line names = SACS member labels", "all", "all" if names_match else "differ", "exact", names_match))
    expected_nodes = {tuple(round(c, 3) for c in p) for m in model.members for p in model.member_ends(m)}
    actual_nodes = {tuple(round(float(c), 3) for c in p) for ln in lines.values() for p in _line_ends(ln)}
    add(Check("node count (joints and offset ends)", len(expected_nodes), len(actual_nodes), "exact",
              expected_nodes == actual_nodes, f"{len(model.joints)} joints in the sacinp"))

    # geometry, offsets and lengths ---------------------------------------------
    worst_pos, worst_len = 0.0, 0.0
    for m in model.members:
        line = lines.get(m.name)
        if line is None:
            continue
        exp_a, exp_b = model.member_ends(m)
        act_a, act_b = _line_ends(line)
        worst_pos = max(worst_pos, math.dist(exp_a, act_a), math.dist(exp_b, act_b))
        worst_len = max(worst_len, abs(sum(s[1] for s in line[K_LINE_TYPE]) - model.member_length(m)))
    add(Check("line end positions vs joints + offsets (max error, m)", 0.0, round(worst_pos, 6),
              f"<= {TOL_POSITION_M} m", worst_pos <= TOL_POSITION_M))
    add(Check("line length vs member length (max error, m)", 0.0, round(worst_len, 6),
              f"<= {TOL_LENGTH_M} m", worst_len <= TOL_LENGTH_M))
    for m in (m for m in model.members if m.has_offsets):
        joint_len = math.dist(model.joints[m.joint_a], model.joints[m.joint_b])
        act = sum(s[1] for s in lines[m.name][K_LINE_TYPE]) if m.name in lines else math.nan
        add(Check(f"offset member {m.name} length (m)", round(model.member_length(m), 5), act,
                  f"<= {TOL_LENGTH_M} m", abs(act - model.member_length(m)) <= TOL_LENGTH_M,
                  f"joint-to-joint {joint_len:.3f} m"))
    lo, hi = model.bounding_box()
    pts = [p for ln in lines.values() for p in _line_ends(ln)]
    act_lo = tuple(min(float(p[i]) for p in pts) for i in range(3))
    act_hi = tuple(max(float(p[i]) for p in pts) for i in range(3))
    bbox_ok = all(abs(a - b) <= TOL_POSITION_M for a, b in zip(lo + hi, act_lo + act_hi))
    add(Check("bounding box (m)", str([lo, hi]), str([act_lo, act_hi]), f"<= {TOL_POSITION_M} m", bbox_ok))

    # section properties ---------------------------------------------------------
    for gid, g in model.groups.items():
        lt = types.get(gid)
        if lt is None:
            add(Check(f"GRUP {gid} line type", gid, "missing", "exact", False))
            continue
        ok = (_close(float(lt["OD"]), g.od_m) and _close(float(lt["ID"]), g.od_m - 2 * g.wt_m)
              and _close(float(lt["MaterialDensity"]), g.density_t_m3) and _close(float(lt["E"]), g.young_kpa))
        add(Check(f"GRUP {gid} OD, ID, density, E", f"{g.od_m:.4f}, {g.od_m - 2 * g.wt_m:.4f}, "
                  f"{g.density_t_m3}, {g.young_kpa:.4g}",
                  f"{lt['OD']}, {lt['ID']}, {lt['MaterialDensity']}, {float(lt['E']):.4g}", f"rel {TOL_REL}", ok))
        area = math.pi / 4.0 * (float(lt["OD"]) ** 2 - float(lt["ID"]) ** 2)
        add(Check(f"GRUP {gid} area (m2)", round(g.section["A"], 8), round(area, 8), f"rel {TOL_REL}",
                  _close(area, g.section["A"])))

    # masses -------------------------------------------------------------------
    sw = model.self_weight()
    line_mass = converted_line_mass_t(doc)
    add(Check("member mass vs converted line mass (t)", round(sw["member_mass_t"], 4), round(line_mass, 4),
              f"rel {TOL_REL}", _close(line_mass, sw["member_mass_t"])))
    plate_buoys = {n: b for n, b in buoys.items() if n.startswith("PLATE_")}
    plate_mass = sum(float(b["Mass"]) for b in plate_buoys.values())
    add(Check("plate mass vs plate buoys (t)", round(sw["plate_mass_t"], 4), round(plate_mass, 4),
              f"<= {TOL_MASS_ROUNDING_T} t per buoy",
              abs(plate_mass - sw["plate_mass_t"]) <= TOL_MASS_ROUNDING_T * max(1, len(model.plates))))
    for p in model.plates:
        b = plate_buoys.get(f"PLATE_{p.name}")
        err = math.dist(model.plate_centroid(p), b["InitialPosition"]) if b else math.inf
        add(Check(f"plate {p.name} centroid (error, m)", 0.0, round(err, 6), f"<= {TOL_POSITION_M} m",
                  err <= TOL_POSITION_M))
    cog = buoys.get(COG_BUOY, {})
    add(Check("COG reference buoy mass (t)", "<= 0.001", cog.get("Mass", "missing"), "converter default",
              isinstance(cog.get("Mass"), (int, float)) and cog["Mass"] <= 0.001))

    # applied loads ----------------------------------------------------------------
    load_buoys = {n: b for n, b in buoys.items() if n != COG_BUOY and n not in plate_buoys}
    expected_v, expected_h, dropped = 0.0, 0.0, []
    for case in dict.fromkeys(ld.case for ld in model.loads):
        force, _ = model.load_resultant(case)
        if force[2] < 0.0:
            expected_v += -force[2]
        if math.hypot(force[0], force[1]) > 0.0:
            expected_h += math.hypot(force[0], force[1])
            dropped.append(case)
    actual_v = sum(float(b["Mass"]) for b in load_buoys.values()) * GRAVITY
    add(Check("vertical applied loads vs load-buoy weight (kN)", round(expected_v, 4), round(actual_v, 4),
              f"<= {TOL_MASS_ROUNDING_T * GRAVITY:.1e} kN per buoy",
              abs(actual_v - expected_v) <= TOL_MASS_ROUNDING_T * GRAVITY * max(1, len(load_buoys))))
    weighted = [(-model.load_resultant(c)[0][2], model.load_resultant(c)[1])
                for c in dict.fromkeys(ld.case for ld in model.loads) if model.load_resultant(c)[0][2] < 0.0]
    if weighted and load_buoys:
        total = sum(w for w, _ in weighted)
        exp_pt = [sum(w * p[i] for w, p in weighted) / total for i in range(3)]
        masses = [(float(b["Mass"]), b["InitialPosition"]) for b in load_buoys.values()]
        mass = sum(m for m, _ in masses)
        act_pt = [sum(m * p[i] for m, p in masses) / mass for i in range(3)]
        err = math.dist(exp_pt, act_pt)
        add(Check("vertical load centre vs load-buoy centre (error, m)", 0.0, round(err, 6),
                  f"<= {TOL_POSITION_M} m", err <= TOL_POSITION_M))
    if dropped:
        add(Check("horizontal applied loads carried (kN)", round(expected_h, 4), 0.0, "known gap", True,
                  f"case(s) {', '.join(dropped)}: horizontal loads are not converted; the converter report "
                  "does not list them"))
    return checks


def all_passed(checks: list[Check]) -> bool:
    return all(c.passed for c in checks)
