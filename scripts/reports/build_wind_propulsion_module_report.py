# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the wind_propulsion module report (#7994) from committed code.

Revision A covers ``aero`` (apparent wind, height correction, sail and rotor
forces, heel) and ``sources``; revision B adds fix F4 (the wind side multiplies
the resolved side force); revision C works ``performance`` by hand (speed
estimate, route saving, Circ.896 para 2.3.1 available power) and adds fix F5;
revision D re-reads the Appendix 2 matrix and the F2 and F3 locators in the
IMO-hosted copy of the circular; revision E hand-checks the Appendix 2 matrix
run [H10] and records the q-boundary tie F6. Revision F defines the module's
order for equal forces and works a three-cell tie [H11]. Revision H settles F3
in ITTC 7.5-04-01-01.1 Revision 06 (2021), Annex E.2, Eq. (E-8).
Revision J records the F1 follow-up on rig settings and NumPy inputs.
Revision K adds hand checks of the wing area and reference wind and shows
properties as attributes in the API table.
Both --scratch (outside the checkout) and --output-dir must be explicit.
"""
import ast
import html
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/wind_propulsion"
SPEC = kit.ReportSpec(
    slug="wind_propulsion",
    title="Wind-assisted propulsion module analysis",
    subtitle="Apparent wind, Circ.896 height correction, sail and rotor forces, steady heel, speed and route saving",
    package=PACKAGE,
    reviewed_revision="9672c40405ee5e77b71dabb3201a9daa5d0423c7",
    builder="scripts/reports/build_wind_propulsion_module_report.py",
    report_test="tests/reporting/test_wind_propulsion_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "aero", "performance", "sources")]
            + [f"{PACKAGE}/data/README.md",
               f"{PACKAGE}/data/imo_circ896_global_wind_matrix.csv",
               "tests/naval_architecture/test_wind_propulsion_finite_inputs_7994.py",
               "tests/naval_architecture/test_wind_propulsion_side_sign_7994.py",
               "tests/naval_architecture/test_wind_propulsion_performance_inputs_7994.py",
               f"{PACKAGE}/data/circ896_matrix_reread.json",
               "scripts/wind_propulsion/reread_circ896_matrix.py",
               "tests/naval_architecture/test_wind_propulsion_matrix_reread_7994.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7994, covering aero and sources: API inventory, the "
              "Circ.896 power-law height correction, the apparent-wind triangle, wing-sail and rotor "
              "forces, the CFx route and the steady heel angle worked by hand on synthetic polars; "
              "fix F1 (NaN and infinite inputs passed the sign checks), open findings F2 to F4. "
              "performance is inventoried and left to revision B."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Fix F4: sail_forces and sail_forces_true_wind gave the same side force and heel "
              "moment for a port and a starboard wind. Both now use a wind-side multiplier, as do the "
              "side columns of performance.unit_coefficient_table. The worked "
              "example (TWA 90 deg) is unchanged. performance moves to a later revision."},
             {"revision": "C", "date": "2026-12-26", "change":
              "performance worked by hand on synthetic inputs: speed estimate against a caller "
              "resistance curve [H7], route saving with a beam and a head wind bin [H8], and the "
              "Circ.896 para 2.3.1 available effective power on three cells [H9]; the Appendix 2 "
              "wind matrix run is reported as computed. Fix F5: NaN and infinite inputs passed "
              "WindBin, HullResistance, route_saving hours and SFOC, and available_effective_power "
              "reference speed and efficiency. Revision C rejects these inputs and zero efficiency."},
             {"revision": "D", "date": "2026-12-26", "change":
              "Source re-read in the IMO-hosted copy of MEPC.1/Circ.896 (SHA-256 recorded): the "
              "Appendix 2 Table 1 CSV matches the circular in all 1872 cells (independent parse, "
              "record bound to the CSV by SHA-256); F2 is settled: para 2.4.4.2 leaves the "
              "operational domain to the validated operations manual and does not state apparent "
              "or true wind, so the apparent-wind stowage limit is the module's own basis; the "
              "open top bin centre is recorded as to verify, with no effect on weighted power. "
              "F3 stays open for the ITTC clauses. No computed value changes."},
             {"revision": "E", "date": "2026-12-26", "change":
              "Hand check of the Appendix 2 matrix run [H10]: an independent closed-form recomputation "
              "from the CSV reproduces f_eff P_eff 554.537 kW, q 1049 and sum W 0.5014 at relative "
              "1e-12, with the resistance cap R(6.1728 m/s) = 384.192 kN and the boundary cell worked "
              "by hand. Open finding F6: the 135 and 225 deg mirror cells at TWS10 5.5 m/s tie at "
              "the q boundary (equal forces; the stable sort keeps the CSV column order); the other "
              "order gives 554.696 kW. "
              "No computed value changes."},
             {"revision": "F", "date": "2026-12-26", "change":
              "F6 resolved by an assumed module order for equal forces. Reversing the Appendix 2 "
              "matrix now preserves 554.537 kW [H10]. All six permutations of the synthetic "
              "tie give 100.880 kW [H11]. The matrix total and the half-weight "
              "cutoff allow n u ΣW for caller rounding of the probabilities at both "
              "limits (n cells, u = 2^-53)."},
             {"revision": "G", "date": "2026-12-27", "change":
              "Correct the folded angle and wind-side multiplier in the force equations. "
              "Check the H3 wing at 270 degrees true and 135 degrees apparent."},
             {"revision": "H", "date": "2026-12-29", "change":
              "F3 settled at the source: ITTC 7.5-04-01-01.1 Revision 06 (2021), Annex E, E.2, "
              "Eq. (E-8), page 38 of 77, corrects the anemometer wind to the reference height by "
              "the exponent 1/9 (Z_ref normally 10 m). The 300 m cap is Circ.896's own. The 2017 "
              "edition named in Circ.896 footnote 5 is not read. No computed value changes."},
             {"revision": "J", "date": "2026-12-29", "change":
              "F1 follow-up. Rig rejects non-finite max_aws_mps and spin_ratio settings. "
              "The force calculations accept finite NumPy real scalars and Rig accepts "
              "positive NumPy integer counts. Both reject NumPy durations."},
             {"revision": "K", "date": "2027-01-01", "change":
              "After-merge read of the F1 follow-up. The hand checks now cover the wing area "
              "(2 x 500 = 1000 m2) and the reference-height wind (10 x 3^(1/9) m/s), and the "
              "negative controls publish the wrong values 500 m2 and 10 m/s. The API table shows "
              "SailForces.cfx, SailForces.thrust_per_m2 and SpeedEstimate.speed_kn as properties, "
              "without parentheses. No computed value changes."}],
    readme_intro=("inventories the public API of `src/digitalmodel/wind_propulsion`,\n"
                  "checks the apparent-wind, height-correction, sail-force, rotor and heel functions of\n"
                  "`aero` and `performance` (speed, route saving, Circ.896 available power) against hand\n"
                  "calculations on synthetic polars and a synthetic resistance curve, and records fixes\n"
                  "F1, F4, F5 and F6. F2 and F3 are settled at the source. The Appendix 2\n"
                  "matrix gives 554.537 kW in either input order. For equal forces the assumed module order is\n"
                  "ascending wind speed, angle, probability and drive power. Real rig polars and physical validation are `NOT_EVALUATED`."),
)

# Revision K: ``kit.inventory`` prints every class member as a call, so a
# property such as ``SailForces.cfx`` appeared as ``SailForces.cfx()``, which
# raises TypeError on the returned float. This table prints a property as
# ``Class.name (property)``; ``property``, ``cached_property`` and
# ``functools.cached_property`` count, and their setters and deleters are not
# listed again. It lives here, pinned by the generator digest, because the
# kit's digest is bound by every other report manifest.
PROPERTY_DECORATORS = frozenset({"property", "cached_property"})
ACCESSOR_DECORATORS = frozenset({"setter", "deleter"})


def _check_inputs(root, package, modules):
    if type(package) is not str:
        raise TypeError(f"package must be text, got {type(package).__name__}")
    if not package.strip() or Path(package).is_absolute() or ".." in Path(package).parts:
        raise ValueError(f"package must be a folder below the checkout, got {package!r}")
    if not (root / package).is_dir():
        raise ValueError(f"package folder {package!r} does not exist")
    if type(modules) not in (list, tuple):
        raise TypeError(f"modules must be a list or tuple of (name, units) pairs, got {type(modules).__name__}")
    if not modules:
        raise ValueError("modules must name at least one module")
    for pair in modules:
        if type(pair) not in (list, tuple) or len(pair) != 2:
            raise TypeError(f"each module entry must be a (name, units) pair, got {pair!r}")
        name, units = pair
        if type(name) is not str or type(units) is not str:
            raise TypeError(f"module name and units must be text, got {pair!r}")
        if not name.isidentifier() or not units.strip():
            raise ValueError(f"malformed module entry {pair!r}")
        if not (root / package / f"{name}.py").is_file():
            raise ValueError(f"module {package}/{name}.py does not exist")


def _decorator_names(function):
    names = set()
    for decorator in function.decorator_list:
        if isinstance(decorator, ast.Name):
            names.add(decorator.id)
        elif isinstance(decorator, ast.Attribute):
            names.add(decorator.attr)
    return names


def api_inventory(package, modules):
    """HTML table of the public functions, classes, methods and properties.

    Accepted input domain: ``package`` is a non-empty ``str`` naming a folder
    below the checkout, with no absolute path or ``..`` part. ``modules`` is a
    non-empty list or tuple of ``(name, units)`` pairs. ``name`` is a ``str``
    Python identifier whose ``<package>/<name>.py`` file exists, and ``units``
    is a non-empty ``str``. A value of any other type, such as None, a bool, a
    number, a date, a duration or bytes, raises ``TypeError``. Malformed text
    raises ``ValueError``. No input is numeric, so ``digitalmodel.common.validate``
    does not apply.
    """
    root = kit.ROOT
    _check_inputs(root, package, modules)
    rows = []
    for name, units in modules:
        path = f"{package}/{name}.py"
        tree = ast.parse((root / path).read_text(encoding="utf-8"))
        items = []
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                args = ", ".join(a.arg for a in [*node.args.args, *node.args.kwonlyargs])
                items.append(f"{node.name}({args}) [line {node.lineno}]")
            elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
                items.append(f"{node.name} [line {node.lineno}]")
                for member in node.body:
                    if not isinstance(member, ast.FunctionDef) or member.name.startswith("_"):
                        continue
                    decorators = _decorator_names(member)
                    if decorators & ACCESSOR_DECORATORS:
                        continue
                    if decorators & PROPERTY_DECORATORS:
                        items.append(f"{node.name}.{member.name} (property) [line {member.lineno}]")
                        continue
                    args = ", ".join(a.arg for a in member.args.args if a.arg not in {"self", "cls"})
                    items.append(f"{node.name}.{member.name}({args}) [line {member.lineno}]")
        entries = "<br>".join(html.escape(item) for item in items)
        rows.append(f"<tr><td>{kit.source_link(path, name)}</td><td><code>{entries}</code></td>"
                    f"<td>{html.escape(units)}</td></tr>")
    return ("<table><thead><tr><th>Source</th><th>Public functions and classes (parameters)</th>"
            "<th>Inputs → outputs and units</th></tr></thead><tbody>" + "".join(rows) + "</tbody></table>")


INPUTS = {
    "ship_speed_mps": 6.0, "tws10_mps": 10.0, "twa_deg": 90.0,
    "heights_m": [10.0, 30.0, 400.0],
    "wing": {"area_m2": 500.0, "count": 2, "z_ref_m": 30.0, "heel_lever_m": 25.0,
             "cl": 1.5, "cd": 0.3, "max_aws_mps": 25.0},
    "stow_aws_mps": 26.0,
    "rotor": {"height_m": 30.0, "diameter_m": 5.0, "z_ref_m": 20.0, "heel_lever_m": 20.0,
              "spin_ratio": 2.0, "table_spin_ratio": [0.0, 4.0], "table_cl": [0.0, 10.0],
              "table_cd": [0.5, 0.9], "table_cp": [0.0, 0.2], "aws_mps": 10.0, "awa_deg": 90.0},
    "heel": {"displacement_t": 20000.0, "gm_m": 1.5},
    "hull": {"speed_mps": [2.0, 4.0, 6.0, 8.0], "resistance_kn": [40.0, 160.0, 360.0, 640.0]},
    "route": {"ship_speed_mps": 6.0, "eta_d": 0.7, "hours": 1000.0, "sfoc_g_per_kwh": 180.0,
              "bins": [[10.0, 90.0, 0.5], [10.0, 0.0, 0.2]]},
    "aep": {"v_ref_kn": 12.0, "eta_d": 0.7,
            "cells": [[100.0, 0.0, 0.3], [50.0, 5.0, 0.3], [10.0, 0.0, 0.4]]},
    "tie": {"v_ref_kn": 10.0, "eta_d": 0.8,
            "cells": [[5.5, 225, 0.5, 10, 0], [5.5, 135, 0.2, 10, 5], [8, 90, 0.3, 20, 0]]},
    "refused": [["sail_forces aws", "nan"], ["sail_forces rho", "inf"],
                ["heel_angle_deg displacement", "nan"], ["Rig area", "nan"]],
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    import math
    from digitalmodel.wind_propulsion.aero import (
        AngleCoefficients, Rig, RotorCoefficients, apparent_wind, force_from_coefficient,
        heel_angle_deg, sail_forces, sail_forces_true_wind, wind_at_height,
    )
    from digitalmodel.wind_propulsion.performance import (
        ForceCell, HullResistance, WindBin, available_effective_power, force_matrix,
        load_circ896_wind_matrix, route_saving, speed_estimate,
    )
    from digitalmodel.wind_propulsion.sources import REFERENCES, Source

    src = Source("synthetic polar of this report", "section 3, Table 3.1", "confirmed")
    w = INPUTS["wing"]
    polar = AngleCoefficients((0.0, 180.0), (w["cl"], w["cl"]), (w["cd"], w["cd"]), src)
    wing = Rig("wing_sail", w["area_m2"], polar, w["z_ref_m"], w["heel_lever_m"], count=w["count"],
               max_aws_mps=w["max_aws_mps"])
    tws = wind_at_height(INPUTS["tws10_mps"], w["z_ref_m"])
    aw = apparent_wind(INPUTS["ship_speed_mps"], tws, INPUTS["twa_deg"])
    f = sail_forces_true_wind(wing, INPUTS["ship_speed_mps"], INPUTS["tws10_mps"], INPUTS["twa_deg"])
    stowed = sail_forces(wing, INPUTS["stow_aws_mps"], 90.0)
    r = INPUTS["rotor"]
    rotor = Rig("rotor_sail", r["height_m"] * r["diameter_m"],
                RotorCoefficients(tuple(r["table_spin_ratio"]), tuple(r["table_cl"]),
                                  tuple(r["table_cd"]), src, tuple(r["table_cp"])),
                r["z_ref_m"], r["heel_lever_m"], spin_ratio=r["spin_ratio"])
    rf = sail_forces(rotor, r["aws_mps"], r["awa_deg"])
    h = INPUTS["heel"]
    heel = heel_angle_deg(f.heel_moment_nm, h["displacement_t"], h["gm_m"])
    refused = []
    for label, call in (("sail_forces aws = nan", lambda: sail_forces(wing, math.nan, 90.0)),
                        ("sail_forces rho = inf", lambda: sail_forces(wing, 10.0, 90.0, math.inf)),
                        ("heel_angle_deg displacement = nan", lambda: heel_angle_deg(1.0, math.nan, 1.0)),
                        ("Rig area = nan", lambda: Rig("wing_sail", math.nan, polar, 30.0, 25.0))):
        try:
            call()
        except ValueError:
            refused.append(label)
    hull_in = INPUTS["hull"]
    hull = HullResistance(tuple(hull_in["speed_mps"]), tuple(hull_in["resistance_kn"]),
                          Source("synthetic resistance curve of this report", "section 3, Table 3.1",
                                 "confirmed"))
    se = speed_estimate(wing, hull, INPUTS["tws10_mps"], INPUTS["twa_deg"])
    ro = INPUTS["route"]
    rs = route_saving(wing, [WindBin(*b) for b in ro["bins"]], ro["ship_speed_mps"], hull,
                      ro["eta_d"], hours=ro["hours"], sfoc_g_per_kwh=ro["sfoc_g_per_kwh"])
    ae_in = INPUTS["aep"]
    aep = available_effective_power([ForceCell(10.5, 90.0, p, fk, pk) for fk, pk, p in ae_in["cells"]],
                                    ae_in["v_ref_kn"], ae_in["eta_d"])
    matrix = load_circ896_wind_matrix()
    cap_kn = hull.at(ae_in["v_ref_kn"] * 0.5144)
    forces = force_matrix(wing, ae_in["v_ref_kn"], matrix, resistance_kn=cap_kn)
    aep_matrix = available_effective_power(forces, ae_in["v_ref_kn"], ae_in["eta_d"])
    reversed_matrix = available_effective_power(forces[::-1], ae_in["v_ref_kn"], ae_in["eta_d"])
    if aep_matrix != reversed_matrix:
        raise ValueError("Appendix 2 result depends on input order")
    ordered = sorted(forces, key=ForceCell._order_key)
    boundary, after = ordered[aep_matrix.q - 1], ordered[aep_matrix.q]
    if (boundary.force_kn != after.force_kn or
            (boundary.twa_deg, after.twa_deg) != (135, 225)):
        raise ValueError("Expected the 135 and 225 degree tie at the Appendix 2 boundary")
    # Sensitivity only. Exclude the selected cell to force its mirror into q.
    swapped = available_effective_power(ordered[:aep_matrix.q - 1] + [after], ae_in["v_ref_kn"],
                                        ae_in["eta_d"])

    tie = INPUTS["tie"]
    tied = available_effective_power([ForceCell(*c) for c in tie["cells"]], tie["v_ref_kn"], tie["eta_d"])
    if (tied.q != 2 or tied.probability_used != 0.5 or
            not math.isclose(tied.feff_peff_kw, 100.88, rel_tol=1e-12)):
        raise ValueError("H11 differs from the hand calculation")

    def cell(c):
        return {"tws10_mps": c.tws10_mps, "twa_deg": c.twa_deg, "probability": c.probability,
                "force_kn": c.force_kn}
    f5_refused = []
    for label, call in (("WindBin tws10 = nan", lambda: WindBin(math.nan, 90.0, 0.5)),
                        ("HullResistance resistance = nan",
                         lambda: HullResistance((2.0, 4.0), (math.nan, 1.0), hull.source)),
                        ("available_effective_power eta_d = 0",
                         lambda: available_effective_power([ForceCell(10.5, 90.0, 0.6, 1.0, 0.0)], 12.0, 0.0))):
        try:
            call()
        except ValueError:
            f5_refused.append(label)
    return kit.canonical({
        "inputs": INPUTS,
        "speed_estimate": {"speed_mps": se.speed_mps, "sail_thrust_kn": se.sail_thrust_kn,
                           "resistance_kn": se.resistance_kn, "converged": se.converged},
        "route_saving": {"required_shaft_power_kw": rs.required_shaft_power_kw,
                         "expected_power_saving_kw": rs.expected_power_saving_kw,
                         "saving_fraction": rs.saving_fraction, "drag_penalty_kw": rs.drag_penalty_kw,
                         "fuel_saved_t": rs.fuel_saved_t, "max_heel_moment_knm": rs.max_heel_moment_knm,
                         "bins": [{"thrust_kn": b.thrust_kn, "power_saving_kw": b.power_saving_kw}
                                  for b in rs.bins]},
        "available_effective_power": {"feff_peff_kw": aep.feff_peff_kw, "q": aep.q,
                                      "probability_used": aep.probability_used},
        "tie": {"feff_peff_kw": tied.feff_peff_kw, "q": tied.q, "probability_used": tied.probability_used},
        "circ896_matrix": {"cells": len(matrix), "probability_total": sum(c.probability for c in matrix),
                           "feff_peff_kw": aep_matrix.feff_peff_kw, "q": aep_matrix.q,
                           "probability_used": aep_matrix.probability_used,
                           "resistance_cap_kn": cap_kn,
                           "sum_force_probability_kn": sum(c.force_kn * c.probability
                                                           for c in ordered[:aep_matrix.q]),
                           "boundary_cell": cell(boundary), "next_cell": cell(after),
                           "reversed_feff_peff_kw": reversed_matrix.feff_peff_kw,
                           "tie_swapped_probability": swapped.probability_used,
                           "tie_swapped_feff_peff_kw": swapped.feff_peff_kw},
        "wind_at_height_mps": {f"{z:g}": wind_at_height(INPUTS["tws10_mps"], z) for z in INPUTS["heights_m"]},
        "apparent_wind": {"tws_at_zref_mps": tws, "aws_mps": aw.speed_mps, "awa_deg": aw.angle_deg},
        "wing": {"lift_n": f.lift_n, "drag_n": f.drag_n, "thrust_n": f.thrust_n,
                 "side_force_n": f.side_force_n, "heel_moment_nm": f.heel_moment_nm,
                 "cfx": f.cfx, "thrust_per_m2": f.thrust_per_m2, "total_area_m2": f.total_area_m2,
                 "thrust_from_cfx_n": force_from_coefficient(f.cfx, f.aws_mps, f.total_area_m2)},
        "stowed": {"operating": stowed.operating, "thrust_n": stowed.thrust_n, "notes": list(stowed.notes)},
        "rotor": {"cl": rf.cl, "cd": rf.cd, "thrust_n": rf.thrust_n, "side_force_n": rf.side_force_n,
                  "drive_power_w": rf.drive_power_w, "area_m2": rf.total_area_m2},
        "heel_deg": heel,
        "reference_keys": sorted(REFERENCES),
        "to_verify": sorted(k for k, v in REFERENCES.items() if v.status == "to verify"),
        "f1_refused": refused,
        "f5_refused": f5_refused,
    })


def sections(data):
    """The ten section bodies."""
    wz, aw, w, r = data["wind_at_height_mps"], data["apparent_wind"], data["wing"], data["rotor"]
    se, rs, ae, mx = (data["speed_estimate"], data["route_saving"], data["available_effective_power"],
                      data["circ896_matrix"])
    tie = data["tie"]
    bc, nc = mx["boundary_cell"], mx["next_cell"]
    numbers = kit.number_rows([
        ("True wind at 30 m from 10 m/s at 10 m", f'{wz["30"]:.6f}', "m/s", "[A, H1]"),
        ("True wind at 400 m (held at 300 m)", f'{wz["400"]:.6f}', "m/s", "[A, H1]"),
        ("Apparent wind speed", f'{aw["aws_mps"]:.6f}', "m/s", "[A, H2]"),
        ("Apparent wind angle", f'{aw["awa_deg"]:.6f}', "deg", "[A, H2]"),
        ("Wing lift, two units", f'{w["lift_n"]:.3f}', "N", "[A, H3]"),
        ("Wing drag, two units", f'{w["drag_n"]:.3f}', "N", "[A, H3]"),
        ("Wing thrust X", f'{w["thrust_n"]:.3f}', "N", "[A, H3]"),
        ("Wing side force Y", f'{w["side_force_n"]:.3f}', "N", "[A, H3]"),
        ("Heel moment Y × 25 m", f'{w["heel_moment_nm"]:.1f}', "N m", "[A, H3]"),
        ("CFx", f'{w["cfx"]:.6f}', "dimensionless", "[A, H4]"),
        ("Thrust per m² of sail", f'{w["thrust_per_m2"]:.4f}', "N/m²", "[A, H4]"),
        ("Rotor CL, CD at spin ratio 2", f'{r["cl"]:.3f}, {r["cd"]:.3f}', "dimensionless", "[A, H5]"),
        ("Rotor thrust at AWA 90°", f'{r["thrust_n"]:.3f}', "N", "[A, H5]"),
        ("Rotor drive power", f'{r["drive_power_w"]:.3f}', "W", "[A, H5]"),
        ("Steady heel, Δ 20 000 t, GM 1.5 m", f'{data["heel_deg"]:.6f}', "deg", "[A, H6]"),
        ("Sail-only speed, beam wind, R = 10 V² kN curve", f'{se["speed_mps"]:.6f}', "m/s", "[P, H7]"),
        ("Sail thrust at that speed", f'{se["sail_thrust_kn"]:.3f}', "kN", "[P, H7]"),
        ("Required shaft power at 6 m/s", f'{rs["required_shaft_power_kw"]:.3f}', "kW", "[P, H8]"),
        ("Expected shaft-power saving", f'{rs["expected_power_saving_kw"]:.3f}', "kW", "[P, H8]"),
        ("Saving fraction", f'{rs["saving_fraction"]:.6f}', "dimensionless", "[P, H8]"),
        ("Head-wind drag penalty (not subtracted)", f'{rs["drag_penalty_kw"]:.3f}', "kW", "[P, H8]"),
        ("Fuel saved, 1000 h at 180 g/kWh", f'{rs["fuel_saved_t"]:.3f}', "t", "[P, H8]"),
        ("f_eff P_eff, three synthetic cells", f'{ae["feff_peff_kw"]:.3f}', "kW", "[P, H9]"),
        ("f_eff P_eff, Appendix 2 matrix", f'{mx["feff_peff_kw"]:.3f}', "kW", "[P, D, H10]"),
        ("f_eff P_eff, Appendix 2 in reverse input order", f'{mx["reversed_feff_peff_kw"]:.3f}', "kW", "[P, D, H10]"),
        ("f_eff P_eff, synthetic tie", f'{tie["feff_peff_kw"]:.3f}', "kW", "[P, H11]"),
        ("Sensitivity with the 135° cell excluded", f'{mx["tie_swapped_feff_peff_kw"]:.3f}', "kW", "[P, D, F6]"),
    ])
    inventory = api_inventory(PACKAGE, [
        ("aero", "ship speed m/s, true wind m/s at 10 m, angle deg, rig area m², caller CL/CD polar → apparent wind m/s and deg, lift, drag, thrust, side force N, heel moment N m, rotor power W, heel deg"),
        ("performance", "rig forces, caller hull resistance curve kN, wind bins → speed m/s, shaft-power saving kW, fuel t, Circ.896 f_eff P_eff kW"),
        ("sources", "document and locator text → Source records; REFERENCES of the Circ.896 values"),
    ])
    to_verify = ", ".join(f"<code>{k}</code>" for k in data["to_verify"]) or "none"
    return [
        f"<p>The <code>aero</code> functions of <code>wind_propulsion</code> reproduce independent hand values for a synthetic two-unit wing sail and a synthetic rotor. The 10 m/s true wind becomes {wz['30']:.6f} m/s at 30 m by the 1/9 power law [H1]. The apparent wind is {aw['aws_mps']:.6f} m/s at {aw['awa_deg']:.6f}° [H2]. The wing gives thrust {w['thrust_n']:.3f} N and side force {w['side_force_n']:.3f} N [H3], and the CFx route returns the same thrust [H4]. The rotor results are in [H5] and the steady heel of {data['heel_deg']:.6f}° in [H6]. Fix F1: NaN and infinite inputs passed the sign checks of <code>sail_forces</code>, <code>force_from_coefficient</code>, <code>heel_angle_deg</code> and <code>Rig</code> and gave NaN forces and angles; they now raise <code>ValueError</code>. The polars are synthetic, so no rig is assessed. In <code>performance</code> the sail-only speed against a synthetic 10 V² kN resistance curve is {se['speed_mps']:.6f} m/s [H7]. At 6 m/s the route saving is {rs['expected_power_saving_kw']:.3f} kW of {rs['required_shaft_power_kw']:.3f} kW [H8]. The Circ.896 para 2.3.1 value on three synthetic cells is {ae['feff_peff_kw']:.3f} kW [H9]. Fix F5: NaN and infinite inputs passed <code>WindBin</code>, <code>HullResistance</code>, the route hours and SFOC and <code>available_effective_power</code> reference speed and efficiency. Revision C rejects these inputs with <code>ValueError</code>. F5 did not validate individual force cells. The assumed tie order gives {mx['feff_peff_kw']:.3f} kW for the Appendix 2 matrix in both input orders [H10, F6]. Real rig polars and physical validation are NOT_EVALUATED. Screening result. Verify with a qualified engineer before use.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the F6 changes to the matrix calculation, source note and tests [P, R, T], the revision G correction to the force equations [A] and the F1 follow-up on rig inputs [A, T]. The package is a concept-design screen of wind-assisted propulsion after IMO MEPC.1/Circ.896 [S]. Every lift and drag polar is a caller input carrying a <code>Source</code>; the package holds only the Circ.896 values listed in <code>REFERENCES</code>. This revision covers <code>aero</code>, <code>performance</code> and <code>sources</code>; the data files [D] are inventoried, and the Appendix 2 matrix is re-read from the circular in revision D [M].</p>{inventory}",
        "<p>All rig inputs are synthetic; the constant polars are not a published rig.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Ship speed; true wind at 10 m; true wind angle", "6 m/s; 10 m/s; 90° (beam)", "Synthetic"),
            ("Wing sail", "2 units × 500 m², z_ref 30 m, heel lever 25 m, CL 1.5 and CD 0.3 at every angle, stowed above 25 m/s", "Synthetic polar"),
            ("Rotor", "30 m × 5 m (150 m²), z_ref 20 m, lever 20 m, spin ratio 2; table SR 0 and 4: CL 0 and 10, CD 0.5 and 0.9, CP 0 and 0.2; AWS 10 m/s at 90°", "Synthetic polar"),
            ("Heel", "Δ 20 000 t, GM 1.5 m, g 9.80665 m/s²", "Synthetic"),
            ("Hull resistance", "2, 4, 6, 8 m/s: 40, 160, 360, 640 kN (10 V², linear between points)", "Synthetic curve"),
            ("Route", "6 m/s, η_D 0.7; bins TWS10 10 m/s at TWA 90° (p 0.5) and 0° (p 0.2), calm 0.3; 1000 h, SFOC 180 g/kWh", "Synthetic"),
            ("Circ.896 cells", "F 100, 50, 10 kN; P 0, 5, 0 kW; W 0.3, 0.3, 0.4; V_ref 12 kn, η_D 0.7", "Synthetic"),
            ("Equal forces [H11]", "V_ref 10 kn, η_D 0.8. Each tuple gives m/s, degrees, W, kN, kW. "
             "(5.5, 225, 0.5, 10, 0), (5.5, 135, 0.2, 10, 5), (8, 90, 0.3, 20, 0)", "Synthetic"),
            ("Air density; height exponent; cap", "1.225 kg/m³; 1/9; 300 m", "[S] paras 2.4.3.1.6.2 and 2.4.3.1.3"),
        ], "Table 3.1. Synthetic inputs and the Circ.896 values used."),
        "<p>[A] U(z) = U10 (min(z, 300)/10)^(1/9). With heading along +x and angles from the bow: u = V + U cos TWA, v = U sin TWA, AWS = √(u² + v²), AWA = atan2(|v|, u). For TWA modulo 360°, use s = +1 from 0° through 180° and s = −1 above 180°. With q = ½ ρ AWS²: L = q A CL, D = q A CD, X = L sin AWA − D cos AWA, Y = s (L cos AWA + D sin AWA), M = Y z_lever. CFx = CL sin AWA − CD cos AWA and F = CFx q A [S para 2.4.3.1.6]. Rotor: A = height × diameter, P = CP q AWS A. Steady heel φ = asin(M/(Δ g GM)), valid while GZ is linear in heel.</p>"
        "<p>[P] Speed: bisection on X(V)/1000 + T_prop − R(V) = 0 over [0, top of the curve]. Route: per bin, credit min(max(X, 0), R); saving credit V/η_D − P_drive; expected saving Σ p saving; required power R V/η_D; head-wind drag penalty Σ p (−X) V/η_D, reported and not subtracted; fuel = saving × hours × SFOC/10⁶. Circ.896 para 2.3.1: elements sorted by F, descending; q the smallest count with Σ W ≥ 1/2; f_eff P_eff = (0.5144 V_ref/η_D Σ_q F W − Σ_q P W)/Σ_q W [S]. The assumed module order for exactly equal forces follows Appendix 2 rows then columns, by increasing wind speed and then angle. At duplicate coordinates the lower probability comes first, then the lower drive power. The module sums the supplied probabilities exactly. Each comparison, at 1/2 and at 1, allows n × u × ΣW for the rounding a caller makes when computing the weights, with u = 2⁻⁵³ and n the number of cells, because the error of a computed total reaches every weight. This covers, to first order, a left-to-right or NumPy sum of the weights, a remainder such as 0.5 − Σ or 1 − Σ, and a division by a computed total. Three weights of 1/6 therefore reach 1/2, and weights 0.1, 0.2, 0.15, 0.5 − (0.1 + 0.2 + 0.15) and 0.5 stop at q = 4.</p>",
        "<p>[H1] 3^(1/9) = 1.129831; U(30) = 11.298310 m/s. At 400 m the 300 m cap applies: 30^(1/9) = 1.459233, U = 14.592328 m/s.</p>"
        "<p>[H2] u = 6 m/s (cos 90° = 0), v = 11.298310 m/s; AWS = √(36 + 127.651801) = 12.792646 m/s; AWA = atan2(11.298310, 6) = 62.029334°.</p>"
        "<p>[H3] q = 0.6125 × 12.792646² = 100.237 Pa; A = 1000 m²; L = 1.5 q A and D = 0.3 q A. sin AWA = 11.298310/12.792646 and cos AWA = 6/12.792646, so X = q A (1.5 × 11.298310 − 0.3 × 6)/12.792646 = 118 687.896 N and Y = q A (1.5 × 6 + 0.3 × 11.298310)/12.792646 = 97 077.821 N; M = 25 Y.</p>"
        "<p>At TWA 270° the folded AWA is unchanged and s = −1, giving X = 118.688 kN and Y = -97.078 kN. "
        "At AWS 10 m/s and AWA 135°, s = +1 but the lift term is negative. "
        "The wing gives 61.25 × (−1.5 + 0.3)/√2 kN, or Y = -51.972 kN.</p>"
        "<p>[H4] CFx = (1.5 × 11.298310 − 0.3 × 6)/12.792646; CFx q A must equal X; X/A gives the thrust per m².</p>"
        "<p>[H5] Spin ratio 2 is the mid-point of the table: CL 5, CD 0.7, CP 0.1. q = 0.6125 × 100 = 61.25 Pa, A = 150 m². At AWA 90° X = L = 61.25 × 150 × 5 = 45 937.5 N, Y = D = 6431.25 N, P = 0.1 × 61.25 × 10 × 150 = 9187.5 W.</p>"
        "<p>[H6] φ = asin(25 Y/(20 000 000 × 9.80665 × 1.5)) = 0.472657°.</p>"
        "<p>Above 25 m/s the wing is stowed: thrust 0 and <code>operating</code> false [S para 2.4.4.2].</p>"
        f"<p>[H7] With U = 11.298310 m/s at 30 m and beam wind, X(V) = q A (1.5 U − 0.3 V)/AWS. At 3 m/s, X = 114.900 kN against R = 100 kN (linear between 2 and 4 m/s), and the sail drives the ship faster. At 4 m/s, X = 115.604 kN against R = 160 kN, and it slows. The root is at {se['speed_mps']:.6f} m/s, where R = 40 + 60 (V − 2) = {se['resistance_kn']:.3f} kN and the closed-form X is {se['sail_thrust_kn']:.3f} kN.</p>"
        "<p>[H8] R(6) = 360 kN, so the required power is 360 × 6/0.7 = 3085.714 kW. The beam bin's X is the 118.688 kN of H3 (below R), and its saving is 118.688 × 6/0.7 = 1017.325 kW. In the head bin u = 6 + 11.298310 = 17.298310 m/s and AWA = 0, so X = −D = −0.6125 × 17.298310² × 1000 × 0.3 = −54.984 kN. That bin gets no credit, and its penalty is 0.2 × 54.984 × 6/0.7 = 94.258 kW. The expected saving is 0.5 × 1017.325 = 508.662 kW, which is 0.164844 of the required power. The fuel saved is 508.662 × 1000 × 180/10⁶ = 91.559 t.</p>"
        "<p>[H9] Sorted by F: 100 and 50 kN reach Σ W = 0.6 ≥ 0.5, so q = 2. f_eff P_eff = (0.5144 × 12/0.7 × (100 × 0.3 + 50 × 0.3) − 5 × 0.3)/0.6 = (396.823 − 1.5)/0.6 = 658.871 kW.</p>"
        f"<p>[H10] Appendix 2 matrix run, recomputed in the report test from the CSV, independent of <code>performance</code>. V = 0.5144 × 12 = 6.1728 m/s; the force cap is R(6.1728) = 360 + 140 × 0.1728 = {mx['resistance_cap_kn']:.3f} kN. Each cell takes its bin centre (lower edge + 0.5 m/s) and U = U10 × 1.129831 at 30 m. With u = V + U cos TWA and v = U |sin TWA|, X = 0.6125 × 1000 × AWS (1.5 v − 0.3 u)/1000 kN, zero above AWS 25 m/s and capped at R. The boundary cell, TWS10 {bc['tws10_mps']:g} m/s at {bc['twa_deg']:g}° (W {bc['probability']:.4f}): U = 6.214070 m/s, u = 6.1728 − 6.214070 × 0.707107 = 1.778789 m/s, v = 4.394011 m/s, AWS = 4.740403 m/s and X = 612.5 × 4.740403 × (6.591017 − 0.533637)/1000 = {bc['force_kn']:.6f} kN. Sorted by X, the first {mx['q']} cells reach Σ W = {mx['probability_used']:.4f} ≥ 0.5 ({mx['probability_used'] - bc['probability']:.4f} before the boundary cell), with Σ X W = {mx['sum_force_probability_kn']:.6f} kN and Σ P W = 0 (no rotor). f_eff P_eff = 0.5144 × 12/0.7 × {mx['sum_force_probability_kn']:.6f}/{mx['probability_used']:.4f} = 8.818286 × {mx['sum_force_probability_kn'] / mx['probability_used']:.6f} = {mx['feff_peff_kw']:.3f} kW.</p>"
        f"<p>[H11] The 20 kN cell contributes W = 0.3. Both 10 kN cells have wind speed 5.5 m/s. "
        f"The assumed order takes 135° before 225°, so q = {tie['q']} and Σ W = 0.3 + 0.2 = {tie['probability_used']:.1f}. "
        f"Σ F W = 20 × 0.3 + 10 × 0.2 = 8 kN and Σ P W = 5 × 0.2 = 1 kW. "
        f"At 10 kn and η_D = 0.8, (0.5144 × 10/0.8 × 8 − 1)/0.5 = {tie['feff_peff_kw']:.3f} kW.</p>",
        "<p>The report test [Q] checks the delivered results and a fresh run against H1 to H11 at relative 1e-12, except the speed root. The residual of the closed-form thrust against the hand-interpolated resistance tests that root within the bisection tolerance. The hand checks include the wing area of 2 × 500 = 1000 m² and the reference-height wind of 10 × 3^(1/9) = 11.298310 m/s. Negative controls regenerate the report with a wrong thrust, with the single-unit area of 500 m², with the 10 m/s wind at 10 m in place of the 30 m value, and with either of the last two fields removed; each must fail the hand checks. Two clean builds must give identical bytes, and every manifest digest is read back. Tests [T] reverse the Appendix 2 inputs and check all six permutations of H11.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). The sign checks <code>aws_mps &lt; 0</code>, <code>rho &lt;= 0</code>, <code>area_m2 &lt;= 0</code> and <code>displacement_t &lt;= 0</code> are false for NaN, so <code>sail_forces</code> returned NaN forces for a NaN wind or angle, <code>force_from_coefficient</code> a NaN force, <code>heel_angle_deg</code> a NaN or zero heel for a NaN or infinite displacement, and <code>Rig</code> held a NaN area or heel lever. Each now raises <code>ValueError</code>; <code>Rig.count</code> refuses <code>True</code>. The F1 follow-up checks <code>max_aws_mps</code> and <code>spin_ratio</code> when supplied. Non-finite settings raise <code>ValueError</code>. Finite NumPy real scalars and integral counts are converted before arithmetic. The rig, force and heel checks reject NumPy durations even when their nanosecond counts can convert to numbers [T].</p>"
        "<p>F2 (settled at the source, revision D). <code>sail_forces</code> applies the stowage limit to the apparent wind at <code>z_ref</code>. Circ.896 para 2.4.4.2 (Annex page 16) sets F(V_ref)_k to zero for any (wind direction; wind force) pair outside the operational domain validated in the operations manual, and paras 2.4.4.1 and 2.4.4.4 tie that domain to the system and the ship. The circular does not state whether the domain is on apparent or true wind. The apparent-wind limit is therefore the module's own basis, recorded as <code>operational_domain_basis</code> in [R]; a caller whose operations manual states the limit on true wind at 10 m must convert it. No code change.</p>"
        f"<p>F3 (settled at the source, revision H). Circ.896 para 2.4.3.1.3 [S] sets the exponent 1/9, and its footnote 5 (Annex page 15) names ITTC 7.5-04-01-01.1 (2017) without a clause. In ITTC 7.5-04-01-01.1 Revision 06 (2021) [I], Annex E, E.2, Eq. (E-8) (page 38 of 77) corrects the true wind at the anemometer height Z_a to the reference height Z_ref: V_WTref = V_WT (Z_ref / Z_a)^(1/9), with Z_ref normally 10 m. This is the exponent of <code>ALPHA_CIRC896</code>. The 300 m cap is Circ.896's own and is not part of Eq. (E-8). The 2017 edition named in the footnote is not read; whether its equation number differs is not established. <code>REFERENCES</code> entries still marked <code>to verify</code>: {to_verify}. The other Circ.896 locators of [R] were read again in the same copy and match.</p>"
        "<p>F4 (corrected, revision B). <code>apparent_wind</code> and <code>sail_forces</code> fold the wind angle to [0, 180] for the polar, so a port wind gave the same side force and heel moment as the starboard wind. For a mirror-symmetric rig, <code>side_sign</code> multiplies the resolved side force and hence the heel moment. Their signs also depend on lift, drag and the folded angle. Circ.896 states no side convention; this one is the module's own. <code>performance.unit_coefficient_table</code> uses the same multiplier in its side columns. Thrust and the folded angle are unchanged.</p>"
        "<p>F5 (corrected, revision C). The sign checks of <code>performance</code> are false for NaN. <code>WindBin</code> held a NaN wind speed or angle, and <code>HullResistance</code> a NaN or infinite speed or resistance; a negative resistance was also accepted. <code>route_saving</code> returned a NaN fuel mass for NaN hours or SFOC. <code>available_effective_power</code> returned NaN for a NaN reference speed or η_D, and raised ZeroDivisionError for η_D = 0. Each now raises <code>ValueError</code>.</p>"
        f"<p>The Appendix 2 matrix [D] holds {mx['cells']} cells with a total probability of {mx['probability_total']:.4f} (the printed rounding). Over it, the synthetic wing at V_ref 12 kn gives f_eff P_eff {mx['feff_peff_kw']:.3f} kW with q = {mx['q']}, and the independent recomputation [H10] reproduces it at relative 1e-12. Revision D re-reads the matrix [M]: an independent block-wise parse of Appendix 2 Table 1 (Annex page 23) in the IMO-hosted copy (SHA-256 bed74335…72754f6b6) matches the CSV in all 1872 cells, with a printed sum of 0.9960. Every entry of the open top bin (≥ 25 m/s) is 0.0000, so weighted power is unchanged if the assumed centre moves from 25.5 to 26 m/s. Zero-weight cells still enter the sorted count, so q changes from 1049 to 1047 [T].</p>"
        f"<p>F6 (resolved by module convention, revision F). An IMO tie rule for [S] para 2.3.1 is not established. "
        f"The assumed order [P] puts {bc['twa_deg']:g}° (W {bc['probability']:.4f}) before {nc['twa_deg']:g}° "
        f"(W {nc['probability']:.4f}) at {bc['tws10_mps']:g} m/s [S, Appendix 2 Table 1, M]. Both give "
        f"{bc['force_kn']:.6f} kN. Reversing the input still gives {mx['reversed_feff_peff_kw']:.3f} kW. "
        f"As a sensitivity check, excluding the {bc['twa_deg']:g}° cell forces its mirror into the sum. "
        f"Σ W then reaches {mx['tie_swapped_probability']:.4f}, giving {mx['tie_swapped_feff_peff_kw']:.3f} kW, "
        f"{mx['tie_swapped_feff_peff_kw'] - mx['feff_peff_kw']:.3f} kW higher.</p>"
        "<p>NOT_EVALUATED: real rig polars (none is built in), rig-rig and hull-rig interaction, wind gradient across the rig height, added resistance from leeway, heel and rudder (not modelled), and physical validation.</p>",
        "<p>Confirm the assumed tie order with the reviewer before regulatory use.</p>",
        f"<ul><li>[A] {kit.source_link(PACKAGE + '/aero.py')}: apparent wind, height correction, forces and heel.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/performance.py')}: speed, route saving and available power.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/sources.py')}: Source records and REFERENCES.</li>"
        f"<li>[D] {kit.source_link(PACKAGE + '/data/README.md')}: data files and their sources.</li>"
        "<li>[S] IMO MEPC.1/Circ.896 (14 December 2021), Annex part 2: paras 2.3.1, 2.4.2, 2.4.3.1.2, 2.4.3.1.3, 2.4.3.1.6, 2.4.4.1 to 2.4.4.4 and Appendix 2 Table 1, as recorded in [R]; values only.</li>"
        "<li>[I] ITTC Recommended Procedures and Guidelines 7.5-04-01-01.1, Preparation, Conduct and Analysis of Speed/Power Trials, Revision 06 (approved by the 29th ITTC, June 2021), free copy from ittc.info: Annex E, E.2, Eq. (E-8), page 38 of 77; values only.</li>"
        f"<li>[M] {kit.source_link(PACKAGE + '/data/circ896_matrix_reread.json')}: re-read record, written by {kit.source_link('scripts/wind_propulsion/reread_circ896_matrix.py')} and checked by {kit.source_link('tests/naval_architecture/test_wind_propulsion_matrix_reread_7994.py')}.</li>"
        f"<li>[T] {kit.source_link('tests/naval_architecture/test_wind_propulsion_finite_inputs_7994.py')}: tests of fix F1; {kit.source_link('tests/naval_architecture/test_wind_propulsion_side_sign_7994.py')}: tests of fix F4; {kit.source_link('tests/naval_architecture/test_wind_propulsion_performance_inputs_7994.py')}: tests of F5 and F6.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H11]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
