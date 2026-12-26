# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the wind_propulsion module report (#7994) from committed code.

Revision A covers ``aero`` (apparent wind, height correction, sail and rotor
forces, heel) and ``sources``; revision B adds fix F4 (the side force keeps
the side of the wind). ``performance`` is inventoried only.
Both --scratch (outside the checkout) and --output-dir must be explicit.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/wind_propulsion"
SPEC = kit.ReportSpec(
    slug="wind_propulsion",
    title="Wind-assisted propulsion module analysis",
    subtitle="Apparent wind, Circ.896 height correction, sail and rotor forces and steady heel",
    package=PACKAGE,
    reviewed_revision="401dbf07ca1da1278faf33780155c673a8ab124d",
    builder="scripts/reports/build_wind_propulsion_module_report.py",
    report_test="tests/reporting/test_wind_propulsion_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "aero", "performance", "sources")]
            + [f"{PACKAGE}/data/README.md",
               "tests/naval_architecture/test_wind_propulsion_finite_inputs_7994.py",
               "tests/naval_architecture/test_wind_propulsion_side_sign_7994.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7994, covering aero and sources: API inventory, the "
              "Circ.896 power-law height correction, the apparent-wind triangle, wing-sail and rotor "
              "forces, the CFx route and the steady heel angle worked by hand on synthetic polars; "
              "fix F1 (NaN and infinite inputs passed the sign checks), open findings F2 to F4. "
              "performance is inventoried and left to revision B."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Fix F4: sail_forces and sail_forces_true_wind gave the same side force and heel "
              "moment for a port and a starboard wind; both now carry the side of the wind angle "
              "(positive for 0 to 180 deg, negative for 180 to 360 deg or below 0 deg), and so do the "
              "side columns of performance.unit_coefficient_table. The worked "
              "example (TWA 90 deg) is unchanged. performance moves to a later revision."}],
    readme_intro=("inventories the public API of `src/digitalmodel/wind_propulsion`,\n"
                  "checks the apparent-wind, height-correction, sail-force, rotor and heel functions of\n"
                  "`aero` against hand calculations on synthetic polars and records fixes F1 and F4\n"
                  "and open findings F2 and F3. `performance` (speed, route saving, Circ.896 available power)\n"
                  "is inventoried only. Real rig polars and physical validation are `NOT_EVALUATED`."),
)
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
    return kit.canonical({
        "inputs": INPUTS,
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
    })


def sections(data):
    """The ten section bodies."""
    wz, aw, w, r = data["wind_at_height_mps"], data["apparent_wind"], data["wing"], data["rotor"]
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
    ])
    inventory = kit.inventory(PACKAGE, [
        ("aero", "ship speed m/s, true wind m/s at 10 m, angle deg, rig area m², caller CL/CD polar → apparent wind m/s and deg, lift, drag, thrust, side force N, heel moment N m, rotor power W, heel deg"),
        ("performance", "rig forces, caller hull resistance curve, wind bins → speed estimate, route saving, Circ.896 available effective power (revision B)"),
        ("sources", "document and locator text → Source records; REFERENCES of the Circ.896 values"),
    ])
    to_verify = ", ".join(f"<code>{k}</code>" for k in data["to_verify"]) or "none"
    return [
        f"<p>The <code>aero</code> functions of <code>wind_propulsion</code> reproduce independent hand values for a synthetic two-unit wing sail and a synthetic rotor. The 10 m/s true wind becomes {wz['30']:.6f} m/s at 30 m by the 1/9 power law [H1]. The apparent wind is {aw['aws_mps']:.6f} m/s at {aw['awa_deg']:.6f}° [H2]. The wing gives thrust {w['thrust_n']:.3f} N and side force {w['side_force_n']:.3f} N [H3], and the CFx route returns the same thrust [H4]. The rotor results are in [H5] and the steady heel of {data['heel_deg']:.6f}° in [H6]. Fix F1: NaN and infinite inputs passed the sign checks of <code>sail_forces</code>, <code>force_from_coefficient</code>, <code>heel_angle_deg</code> and <code>Rig</code> and gave NaN forces and angles; they now raise <code>ValueError</code>. The polars are synthetic, so no rig is assessed. <code>performance</code> is left to revision B; real rig polars and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the correction F4 of this report (F1 is on the reviewed revision). The package is a concept-design screen of wind-assisted propulsion after IMO MEPC.1/Circ.896 [S]. Every lift and drag polar is a caller input carrying a <code>Source</code>; the package holds only the Circ.896 values listed in <code>REFERENCES</code>. This revision covers <code>aero</code> and <code>sources</code>; <code>performance</code> and the data files [D] are inventoried.</p>{inventory}",
        "<p>All rig inputs are synthetic; the constant polars are not a published rig.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Ship speed; true wind at 10 m; true wind angle", "6 m/s; 10 m/s; 90° (beam)", "Synthetic"),
            ("Wing sail", "2 units × 500 m², z_ref 30 m, heel lever 25 m, CL 1.5 and CD 0.3 at every angle, stowed above 25 m/s", "Synthetic polar"),
            ("Rotor", "30 m × 5 m (150 m²), z_ref 20 m, lever 20 m, spin ratio 2; table SR 0 and 4: CL 0 and 10, CD 0.5 and 0.9, CP 0 and 0.2; AWS 10 m/s at 90°", "Synthetic polar"),
            ("Heel", "Δ 20 000 t, GM 1.5 m, g 9.80665 m/s²", "Synthetic"),
            ("Air density; height exponent; cap", "1.225 kg/m³; 1/9; 300 m", "[S] paras 2.4.3.1.6.2 and 2.4.3.1.3"),
        ], "Table 3.1. Synthetic inputs and the Circ.896 values used."),
        "<p>[A] U(z) = U10 (min(z, 300)/10)^(1/9). With heading along +x and angles from the bow: u = V + U cos TWA, v = U sin TWA, AWS = √(u² + v²), AWA = atan2(v, u). With q = ½ ρ AWS²: L = q A CL, D = q A CD, X = L sin AWA − D cos AWA, Y = L cos AWA + D sin AWA, M = Y z_lever. CFx = CL sin AWA − CD cos AWA and F = CFx q A [S para 2.4.3.1.6]. Rotor: A = height × diameter, P = CP q AWS A. Steady heel φ = asin(M/(Δ g GM)), valid while GZ is linear in heel.</p>",
        "<p>[H1] 3^(1/9) = 1.129831; U(30) = 11.298310 m/s. At 400 m the 300 m cap applies: 30^(1/9) = 1.459233, U = 14.592328 m/s.</p>"
        "<p>[H2] u = 6 m/s (cos 90° = 0), v = 11.298310 m/s; AWS = √(36 + 127.651801) = 12.792646 m/s; AWA = atan2(11.298310, 6) = 62.029334°.</p>"
        "<p>[H3] q = 0.6125 × 12.792646² = 100.237 Pa; A = 1000 m²; L = 1.5 q A and D = 0.3 q A. sin AWA = 11.298310/12.792646 and cos AWA = 6/12.792646, so X = q A (1.5 × 11.298310 − 0.3 × 6)/12.792646 = 118 687.896 N and Y = q A (1.5 × 6 + 0.3 × 11.298310)/12.792646 = 97 077.821 N; M = 25 Y.</p>"
        "<p>[H4] CFx = (1.5 × 11.298310 − 0.3 × 6)/12.792646; CFx q A must equal X; X/A gives the thrust per m².</p>"
        "<p>[H5] Spin ratio 2 is the mid-point of the table: CL 5, CD 0.7, CP 0.1. q = 0.6125 × 100 = 61.25 Pa, A = 150 m². At AWA 90° X = L = 61.25 × 150 × 5 = 45 937.5 N, Y = D = 6431.25 N, P = 0.1 × 61.25 × 10 × 150 = 9187.5 W.</p>"
        "<p>[H6] φ = asin(25 Y/(20 000 000 × 9.80665 × 1.5)) = 0.472657°.</p>"
        "<p>Above 25 m/s the wing is stowed: thrust 0 and <code>operating</code> false [S para 2.4.4.2].</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H6 at relative 1e-12. A negative control regenerates a consistent report with a wrong thrust and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Fix F1 has its own tests [T], which fail on the reviewed revision (21 failed, 1 passed).</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). The sign checks <code>aws_mps &lt; 0</code>, <code>rho &lt;= 0</code>, <code>area_m2 &lt;= 0</code> and <code>displacement_t &lt;= 0</code> are false for NaN, so <code>sail_forces</code> returned NaN forces for a NaN wind or angle, <code>force_from_coefficient</code> a NaN force, <code>heel_angle_deg</code> a NaN or zero heel for a NaN or infinite displacement, and <code>Rig</code> held a NaN area or heel lever. Each now raises <code>ValueError</code>; <code>Rig.count</code> refuses <code>True</code>. Tests [T] fail on the reviewed revision.</p>"
        "<p>F2 (open). <code>sail_forces</code> applies the stowage limit to the apparent wind at <code>z_ref</code>; Circ.896 para 2.4.4.2 is cited for it, but whether the limit is stated on apparent or true wind is not established here.</p>"
        f"<p>F3 (open). <code>REFERENCES</code> entries still marked <code>to verify</code>: {to_verify}. The ITTC 7.5-04-01-01.1 clause behind the 1/9 exponent is also noted as to verify.</p>"
        "<p>F4 (corrected, revision B). <code>apparent_wind</code> and <code>sail_forces</code> fold the wind angle to [0, 180] for the polar, so a port wind gave the same side force and heel moment as the starboard wind. <code>side_force_n</code> and <code>heel_moment_nm</code> now carry <code>side_sign</code> of the input angle: positive for 0 to 180 deg, negative for 180 to 360 deg or below 0 deg, with the rig taken as mirror-symmetric. Circ.896 states no side convention; this one is the module's own. <code>performance.unit_coefficient_table</code> carries the same sign in its side columns. Thrust and the folded angle are unchanged. Tests [T] fail on the reviewed revision.</p>"
        "<p>NOT_EVALUATED: real rig polars (none is built in), rig-rig and hull-rig interaction, wind gradient across the rig height, the <code>performance</code> module (a later revision), and physical validation.</p>",
        "<p>A later revision should work <code>performance</code> by hand: the speed estimate against a caller resistance curve, the route saving and the Circ.896 para 2.3.1 available effective power with the Appendix 2 wind matrix [D]. The F3 locators should be read in their documents.</p>",
        f"<ul><li>[A] {kit.source_link(PACKAGE + '/aero.py')}: apparent wind, height correction, forces and heel.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/performance.py')}: speed, route saving and available power (inventoried).</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/sources.py')}: Source records and REFERENCES.</li>"
        f"<li>[D] {kit.source_link(PACKAGE + '/data/README.md')}: data files and their sources.</li>"
        "<li>[S] IMO MEPC.1/Circ.896 (14 December 2021), Annex part 2: paras 2.3.1, 2.4.2, 2.4.3.1.3, 2.4.3.1.6, 2.4.4.2, as recorded in [R]; values only.</li>"
        f"<li>[T] {kit.source_link('tests/naval_architecture/test_wind_propulsion_finite_inputs_7994.py')}: tests of fix F1; {kit.source_link('tests/naval_architecture/test_wind_propulsion_side_sign_7994.py')}: tests of fix F4.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H6]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
