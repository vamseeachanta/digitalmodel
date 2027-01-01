# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the technical_safety module report (#7117) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run on synthetic inputs and a synthetic
``project`` criteria set; no bundled standard value is used as a result.
"""
import html
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/technical_safety"
MODULES = ("__init__", "criteria", "accidental_loads", "move_off", "fire_heat_load",
           "blowdown_screen", "impact_absorption")
SPEC = kit.ReportSpec(
    slug="technical_safety",
    title="Technical safety module analysis",
    subtitle="Ship impact energy, emergency move-off, fire heat load, blowdown need, "
             "wall heat-up to rupture, tubular denting and fender energy",
    package=PACKAGE,
    reviewed_revision="0eb09a54e4bf1487f5ed4da506405fb387fe5e71",
    builder="scripts/reports/build_technical_safety_module_report.py",
    report_test="tests/reporting/test_technical_safety_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in MODULES]
            + [f"{PACKAGE}/data/technical_safety_criteria.yml"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7117: public API inventory, a synthetic worked "
              "example of every screen checked against hand calculations, fender root "
              "fixes F1 (precision on a near-flat segment) and F2 (domain error at full "
              "capacity of a falling segment), NOT_EVALUATED limits."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit 20560854 (the merge "
              "of #7180), which holds the bound bytes. Revision A named branch commit "
              "033f3bfd, which the squash merge dropped, so the reviewed-revision test "
              "failed on main (#8540). No reported value changes."},
             {"revision": "C", "date": "2026-12-26", "change":
              "The criteria register now links to the public-source audit (#6208). "
              "The source digest changed. All calculation results are unchanged."},
             {"revision": "D", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit 188dc6de (the merge "
              "of #6208), which holds the bound bytes. Revision C named branch commit "
              "b558a764, which the squash merge dropped, so the reviewed-revision tests "
              "failed on main (#8783). No reported value changes."},
             {"revision": "E", "date": "2026-12-29", "change":
              "Resolve strength knots on the integrated temperature curve and check "
              "for rupture between samples. The linear example still gives 144.244 s."},
             {"revision": "F", "date": "2026-12-31", "change":
              "Accept full fender and dent energies at floating-point precision. State the "
              "unmanned volume exemption and the scope of edition checks."}],
    readme_intro=("inventories the public screening API of\n"
                  "`src/digitalmodel/technical_safety`, works one synthetic example of each\n"
                  "screen against independent hand calculations and records fixes F1 and F2.\n"
                  "All inputs and criteria are synthetic; standard values and physical\n"
                  "validation are `NOT_EVALUATED`."),
)
BASIS = {"standard": "Synthetic report basis", "edition": "R0", "clause": "report Table 3.2"}
CRITERIA = {
    "supply_vessel_collision_energy": (20.0, "MJ"),
    "move_off_distance": (200.0, "m"),
    "move_off_time": (600.0, "s"),
    "jet_peak": (300.0, "kW/m2"),
    "pool_ventilation_controlled_peak": (200.0, "kW/m2"),
    "blowdown_inventory_threshold": (1.0, "t"),
    "unmanned_exemption_volume": (5.0, "m3"),
    "manual_blowdown_start_delay": (180.0, "s"),
}
INPUTS = {
    "ship_impact": {"mass_t": 5000.0, "speed_m_s": 2.0, "added_mass_coefficient": 0.1},
    "move_off": {"release_time_s": 120.0, "transit_speed_m_s": 0.5},
    "fire": {"inventory_kg": 2000.0, "release_rate_kg_s": 5.0, "phase": "two_phase",
             "pressurised_release": True, "liquid_pool_possible": True,
             "enclosure": "enclosed", "ventilation": "ventilation_controlled"},
    "blowdown": {"hydrocarbon_inventory_t": 2.0, "hydrocarbon_volume_m3": 8.0,
                 "normally_unmanned": False, "initiation": "manual"},
    "wall": {"wall_thickness_m": 0.01, "outside_diameter_m": 0.5, "density_kg_m3": 7850.0,
             "specific_heat_j_kg_k": 500.0, "thermal_conductivity_w_m_k": 45.0,
             "absorptivity": 1.0, "emissivity": 0.0, "convection_coefficient_w_m2_k": 0.0,
             "initial_temperature_c": 20.0, "sink_temperature_c": 20.0},
    "rupture": {"initial_pressure_mpa": 10.0, "depressuring_curve": [[0.0, 10.0]],
                "strength_curve": [[0.0, 400.0], [1000.0, 0.0]], "incident_flux_kw_m2": 100.0,
                "start_delay_s": 900.0, "duration_s": 600.0, "time_step_s": 1.0},
    "dent": {"diameter_m": 1.0, "wall_thickness_m": 0.025, "yield_strength_pa": 355.0e6,
             "contact_width_m": 0.0, "dent_depth_m": 0.1},
    "fender_linear": {"deflection_m": [0.0, 1.0], "force_n": [0.0, 20.0e6], "energy_j": 0.5e6},
    "fender_flat_f1": {"deflection_m": [0.0, 0.001, 1.0], "force_n": [0.0, 1.0e6, 1.0e6 + 1.0e-3],
                       "energy_j": 501.0},
    "fender_falling_f2": {"deflection_m": [0.0, 0.14302060167127723, 0.9919800012391375],
                          "force_n": [0.0, 763774.855201995, 0.0]},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.foam_system.sizing import Citation
    from digitalmodel.technical_safety import (
        BlowdownNeedInputs, CitedValue, EditionCriteria, FireScenario, MoveOffInputs,
        RuptureInputs, ShipImpactInputs, TubularDentInput, WallThermalInputs, dent_depth_for_energy,
        dent_energy_j, dent_resistance_n, fender_response, screen_blowdown_need,
        screen_fire_heat_load, screen_move_off, screen_ship_impact, screen_time_to_rupture,
    )

    cite = Citation(**BASIS)
    criteria = EditionCriteria(
        standard=BASIS["standard"], edition=BASIS["edition"], status="project",
        values={k: CitedValue(value=v, unit=u, citation=cite) for k, (v, u) in CRITERIA.items()})
    s = INPUTS["ship_impact"]
    ship = screen_ship_impact(ShipImpactInputs.from_units(
        mass=s["mass_t"], mass_unit="tonne", speed=s["speed_m_s"], speed_unit="m/s",
        added_mass_coefficient=s["added_mass_coefficient"], added_mass_citation=cite), criteria)
    m = INPUTS["move_off"]
    move = screen_move_off(MoveOffInputs(**m, speed_citation=cite), criteria)
    fires = screen_fire_heat_load(FireScenario(**INPUTS["fire"]), criteria)
    need = screen_blowdown_need(BlowdownNeedInputs(**INPUTS["blowdown"]), criteria)
    r = INPUTS["rupture"]
    rupture = screen_time_to_rupture(
        WallThermalInputs(**INPUTS["wall"], property_citation=cite),
        RuptureInputs(initial_pressure_mpa=r["initial_pressure_mpa"],
                      depressuring_curve=r["depressuring_curve"], pressure_citation=cite,
                      strength_curve=r["strength_curve"], strength_citation=cite),
        CitedValue(value=r["incident_flux_kw_m2"], unit="kW/m2", citation=cite),
        start_delay_s=r["start_delay_s"], duration_s=r["duration_s"], time_step_s=r["time_step_s"])
    d = INPUTS["dent"]
    tube = TubularDentInput(d["diameter_m"], d["wall_thickness_m"], d["yield_strength_pa"],
                            d["contact_width_m"])
    dent_e = dent_energy_j(tube, d["dent_depth_m"])
    inverse = dent_depth_for_energy(tube, dent_e)
    lin = INPUTS["fender_linear"]
    linear = fender_response(lin["deflection_m"], lin["force_n"], lin["energy_j"])
    flat = INPUTS["fender_flat_f1"]
    f1 = fender_response(flat["deflection_m"], flat["force_n"], flat["energy_j"])
    fall = INPUTS["fender_falling_f2"]
    x, f = fall["deflection_m"], fall["force_n"]
    f2_energy = 0.5 * f[1] * x[1] + 0.5 * f[1] * (x[2] - x[1])
    f2 = fender_response(x, f, f2_energy)
    return kit.canonical({
        "inputs": INPUTS,
        "criteria": {k: v for k, (v, _) in CRITERIA.items()},
        "ship_impact": {"energy_MJ": ship.energy_mj, "margin_MJ": ship.margin_mj,
                        "within_comparator": ship.within_design_energy},
        "move_off": {"time_to_reach_s": move.time_to_reach_s,
                     "distance_at_required_time_m": move.distance_at_required_time_m,
                     "time_margin_s": move.time_margin_s,
                     "required_average_speed_m_s": move.required_average_speed_m_s,
                     "within_required_time": move.within_required_time},
        "fire": [{"fire_type": c.fire_type, "flux_kW_m2": c.heat_flux_kw_m2,
                  "water_credit": c.fire_water_credit_used} for c in fires],
        "blowdown": {"required": need.depressuring_required, "basis": need.basis,
                     "start_delay_s": need.start_delay_s},
        "rupture": {"status": rupture.status, "time_to_rupture_s": rupture.time_to_rupture_s,
                    "hoop_stress_MPa": rupture.hoop_stress_mpa[0],
                    "heating_rate_K_s": (rupture.wall_temperature_c[1] - rupture.wall_temperature_c[0])
                    / (rupture.times_s[1] - rupture.times_s[0]),
                    "biot_number": rupture.biot_number},
        "dent": {"c1": tube.c1, "c2": tube.c2, "R_c_N": tube.characteristic_resistance_n,
                 "resistance_N": dent_resistance_n(tube, d["dent_depth_m"]), "energy_J": dent_e,
                 "inverse_dent_depth_m": inverse.dent_depth_m},
        "fender": {"linear_deflection_m": linear.deflection_m, "linear_reaction_N": linear.reaction_n,
                   "linear_capacity_J": linear.capacity_j,
                   "f1_second_segment_deflection_m": f1.deflection_m - flat["deflection_m"][1],
                   "f2_energy_J": f2_energy, "f2_deflection_m": f2.deflection_m,
                   "f2_reaction_N": f2.reaction_n},
    })


def sections(data):
    """The ten section bodies."""
    ship, move, bd, rup, dent, fen = (data[k] for k in
                                      ("ship_impact", "move_off", "blowdown", "rupture", "dent", "fender"))
    fire = {c["fire_type"]: c["flux_kW_m2"] for c in data["fire"]}
    numbers = kit.number_rows([
        ("Ship impact energy E", ship["energy_MJ"], "MJ", "[A, H1]"),
        ("Margin to synthetic 20 MJ comparator", ship["margin_MJ"], "MJ", "[A, H1]"),
        ("Move-off time to reach 200 m", move["time_to_reach_s"], "s", "[M, H2]"),
        ("Distance at 600 s", move["distance_at_required_time_m"], "m", "[M, H2]"),
        ("Required average speed after release", move["required_average_speed_m_s"], "m/s", "[M, H2]"),
        ("Jet peak flux (selected)", fire["jet"], "kW/m²", "[F, H3]"),
        ("Ventilation-controlled pool peak flux (selected)", fire["pool_ventilation_controlled"], "kW/m²", "[F, H3]"),
        ("Blowdown start delay (manual)", bd["start_delay_s"], "s", "[B, H4]"),
        ("Hoop stress p (D − t)/(2t)", rup["hoop_stress_MPa"], "MPa", "[B, H5]"),
        ("Wall heating rate", rup["heating_rate_K_s"], "K/s", "[B, H5]"),
        ("Time to rupture", rup["time_to_rupture_s"], "s", "[B, H5]"),
        ("Dent R_c", dent["R_c_N"], "N", "[D, H6]"),
        ("Dent resistance at w_d/D = 0.1", dent["resistance_N"], "N", "[D, H6]"),
        ("Dent energy at w_d/D = 0.1", dent["energy_J"], "J", "[D, H6]"),
        ("Linear fender deflection", fen["linear_deflection_m"], "m", "[D, H7]"),
        ("Linear fender reaction", fen["linear_reaction_N"], "N", "[D, H7]"),
        ("F1 deflection on the near-flat segment", f'{fen["f1_second_segment_deflection_m"]:.6e}', "m", "[D, H8]"),
        ("F2 deflection at full capacity", fen["f2_deflection_m"], "m", "[D, H8]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("criteria", "edition-keyed cited values: MJ, kW/m², m, s, t, m³"),
        ("accidental_loads", "mass kg, speed m/s, C_a → kinetic energy MJ against a cited comparator"),
        ("move_off", "release time s, transit speed m/s → time to reach s, distance at the required time m"),
        ("fire_heat_load", "release scenario → credible fire types and cited incident flux kW/m²"),
        ("blowdown_screen", "inventory t, volume m³ → need and start delay s; wall, pressure MPa and strength curve → rupture time s"),
        ("impact_absorption", "tube D, t m, f_y Pa, B m, dent w_d m → resistance N, energy J; fender curve m, N → deflection m, reaction N"),
    ])
    return [
        f"<p>The public screens of <code>technical_safety</code> reproduce independent hand values for every number in this report: ship-impact kinetic energy {ship['energy_MJ']:.3f} MJ [H1], move-off time {move['time_to_reach_s']:.3f} s [H2], fire-type selection [H3], blowdown need [H4], a lumped wall heat-up to rupture at {rup['time_to_rupture_s']:.3f} s [H5], DNV-RP-C204 (2010) Eq. (3.6) denting [H6] and fender energy [H7]. The code review found two defects in <code>fender_response</code>, both fixed here (section 8): F1, a 7 % deflection error on a near-flat force segment from cancellation in the quadratic root; F2, a raw <code>math domain error</code> when the energy equals the capacity of a segment that falls to zero force. Every criterion in this report is synthetic; standard values and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed baseline <code>{SPEC.reviewed_revision}</code>. <code>impact_absorption.py</code> changed since that review. The manifest records both the reviewed and current source digests. The package screens accidental loads for offshore installations: vessel kinetic energy, emergency move-off kinematics, credible fire types with cited fluxes, blowdown need and the time to rupture of a heated wall, and the energy absorbed by tubular denting or a fender. Screens using <code>EditionCriteria.require()</code> need an explicit test opt-in for superseded criteria. Standalone heat flux inputs carry no edition check, even when taken directly from a criteria set. The worked page in <code>docs/domains/fire_safety/technical-safety-screens.html</code> is not repeated here.</p>{inventory}",
        "<p>All inputs and criteria are synthetic and chosen so every result is a short closed form. The criteria set has status <code>project</code> and the citation “Synthetic report basis, R0”; the bundled NORSOK S-DP-001 Rev. 2 (1996) set is not used.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Vessel", "5000 t, 2.0 m/s, C_a = 0.1", "Synthetic"),
            ("Move-off", "release 120 s, transit 0.5 m/s", "Synthetic"),
            ("Fire scenario", "two-phase, pressurised, liquid pool possible, enclosed, ventilation-controlled", "Synthetic"),
            ("Blowdown segment", "2.0 t, 8.0 m³, manned, manual initiation", "Synthetic"),
            ("Wall", "t = 10 mm, D = 0.5 m, ρ = 7850 kg/m³, c = 500 J/(kg K), k = 45 W/(m K), α = 1, ε = 0, h = 0, 20 °C", "Synthetic"),
            ("Pressure and strength", "10 MPa held (blowdown starts after the run); strength 400 − 0.4 T MPa from 0 to 1000 °C; flux 100 kW/m²; 600 s at 1 s", "Synthetic"),
            ("Tube", "D = 1.0 m, t = 25 mm, f_y = 355 MPa, B = 0, w_d = 0.1 m, N_Sd/N_Rd = 0", "Synthetic"),
            ("Fenders", "linear 20 MN/m at 0.5 MJ; F1 and F2 probe curves of section 8", "Synthetic"),
        ], "Table 3.1. Synthetic inputs.")
        + kit.table(["Criterion key", "Value", "Unit"],
                    [(html_code(k), f"{v:.3f}", u) for k, (v, u) in CRITERIA.items()],
                    "Table 3.2. Synthetic criteria set (status project)."),
        "<p>[A] E = (m + C_a m) v²/2 (RISP JIP report v2, 2023, ST-16725-2 section 3.4). [M] t_reach = t_release + d/v; d(T) = max(0, T − t_release) v. [F] A pressurised release selects a jet fire; a credible liquid pool adds the pool case for the stated ventilation (Fire and Explosion Guidance issue 2, 2018, 2.10.1–2.10.2). [B] For Table 3.2, the segment is exempt if normally unmanned and volume ≤ 5 m³. Otherwise an inventory of at least 1 t requires depressuring. Manual initiation adds the cited delay. Wall: ρ c t dT/dt = α q − ε σ (T⁴ − T_s⁴) − h (T − T_s) (Incropera et al., 6th ed., 2007, 5.3), RK4; hoop stress p (D − t)/(2t) (Roark 7th ed., Table 13.1); rupture at the first time the stress reaches the strength. [D] R = k c1 R_c (w_d/D)^c2, R_c = f_y t²/4 √(D/t), c1 = 22 + 1.2 B/D, c2 = 1.925/(3.5 + B/D) (DNV-RP-C204, October 2010, Sec. 3.6, Eq. (3.6)); dent energy is its integral. Fender: trapezoidal energy of a piecewise-linear curve; on the segment holding the energy the deflection u solves (f0 + s u/2) u = e.</p>",
        "<p>[H1] E = 0.5 × 5 × 10⁶ × 1.1 × 2.0² / 10⁶ = 11.000 MJ; margin 20 − 11 = 9.000 MJ.</p>"
        "<p>[H2] t_reach = 120 + 200/0.5 = 520.000 s; d(600) = (600 − 120) × 0.5 = 240.000 m; margin 80.000 s; required speed 200/480 = 0.417 m/s.</p>"
        "<p>[H3] Pressurised: jet, 300 kW/m². Pool possible, enclosed, ventilation-controlled: pool_ventilation_controlled, 200 kW/m². No water credit is claimed.</p>"
        "<p>[H4] 2.0 t ≥ 1.0 t and the segment is manned: depressuring required; manual start delay 180 s.</p>"
        "<p>[H5] With ε = 0 and h = 0 the wall heats linearly: dT/dt = 10⁵/(7850 × 500 × 0.01) = 2.548 K/s, which RK4 reproduces exactly. Hoop stress 10 × 0.49/0.02 = 245.000 MPa. Strength reaches 245 MPa at T = (400 − 245)/0.4 = 387.5 °C, so t = 367.5 × 39 250/10⁵ = 144.244 s. Both sides are linear in time, so the interpolated crossing is exact.</p>"
        "<p>[H6] B = 0: c1 = 22, c2 = 0.55. R_c = 355 × 10⁶ × 0.025²/4 × √40 = 350 815.2 N. R(0.1) = 22 R_c 0.1^0.55; E = 22 R_c × 1.0 × 0.1^1.55/1.55. The inverse returns w_d = 0.1 m.</p>"
        "<p>[H7] k = 20 MN/m, E = 0.5 MJ: u = √(2E/k) = 0.224 m, reaction √(2Ek) = 4.472 MN, capacity 10 MJ.</p>"
        "<p>[H8] F1 curve: second segment f0 = 1 MN, s = 10⁻³/0.999 N/m, remaining energy 1 J; u = 2e/(f0 + √(f0² + 2se)) = 1.000 × 10⁻⁶ m. F2 curve: the energy equals the area of the triangle, so the deflection is the last abscissa, 0.992 m, and the reaction is zero.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H8 at relative tolerance 1e-9 (1e-6 for the F1 and F2 probes, which are rounding-limited). A negative control regenerates a consistent report with a wrong ship-impact energy and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. The module tests in <code>tests/technical_safety</code> pin the F1 and F2 regressions.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). <code>fender_response</code> solved the segment quadratic as (−f0 + √(f0² + 2se))/s. On a near-flat segment s e/f0² is small and the subtraction cancels: on the F1 curve with 1 J left the deflection was 9.304 × 10⁻⁷ m, 7 % short of 1.000 × 10⁻⁶ m; with 1 mJ it was zero. The root is now 2e/(f0 + √(f0² + 2se)), which also covers s = 0.</p>"
        "<p>F2 (fixed). On a segment falling to zero force the discriminant equals f1² = 0 at full capacity, and rounding made it negative: 6 115 of 20 000 random triangle curves loaded to their capacity raised <code>ValueError: math domain error</code>. The discriminant is now clipped at zero and the deflection at the segment length.</p>"
        "<p>NOT_EVALUATED: every criterion value of a current edition (NORSOK S-001, S-DP-001 successors, API RP 521); the bundled NORSOK S-DP-001 Rev. 2 (1996) values, which are issue-supplied and unverified; the added-mass coefficient for a real collision; energy sharing between vessel and installation; transient blowdown hydraulics; wall heat-up against a fire test or a CFD case; physical validation of the dent curve beyond Figure 3-8.</p>",
        "<p>Current-edition criteria should be supplied by the project with edition and clause before any design use. A follow-up should compare the rupture screen with one published depressuring case, citing its locator.</p>",
        f"<ul><li>[A] {kit.source_link(PACKAGE + '/accidental_loads.py')}: RISP JIP report version 2 (October 2023), ST-16725-2, section 3.4.</li>"
        f"<li>[M] {kit.source_link(PACKAGE + '/move_off.py')}: move-off kinematics.</li>"
        f"<li>[F] {kit.source_link(PACKAGE + '/fire_heat_load.py')}: Fire and Explosion Guidance, issue 2 (March 2018), 2.10.1–2.10.2, 3.4.2.2, 8.7.4.</li>"
        f"<li>[B] {kit.source_link(PACKAGE + '/blowdown_screen.py')}: Incropera, DeWitt, Bergman and Lavine, Fundamentals of Heat and Mass Transfer, 6th ed. (2007), 5.2–5.3; Young and Budynas, Roark's Formulas for Stress and Strain, 7th ed. (2002), Table 13.1.</li>"
        f"<li>[D] {kit.source_link(PACKAGE + '/impact_absorption.py')}: DNV-RP-C204, Design against accidental loads (October 2010), Sec. 3.6, Eq. (3.6), Figure 3-8.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/criteria.py')} and {kit.source_link(PACKAGE + '/data/technical_safety_criteria.yml')}: edition-keyed criteria.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H8]: hand calculations in section 5.</li></ul>",
    ]


def html_code(text):
    """Inline code cell."""
    return f"<code>{html.escape(text)}</code>"


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)

    # Keep the reviewed main baseline separate from the current source digests.
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    reviewed = {p: manifest["sources"][p] for p in SPEC.sources}
    reviewed[f"{PACKAGE}/impact_absorption.py"] = (
        "5e561e7cf00b55f8b7b6d0dec5723b70d3424f80fff0d220af5de0668ac2adc7"
    )
    manifest["reviewed_sources"] = reviewed
    manifest["changed_since_review"] = sorted(
        p for p in reviewed if reviewed[p] != manifest["sources"][p]
    )
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
