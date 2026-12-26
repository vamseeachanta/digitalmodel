# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well/drilling module report (#7856) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import html
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/well/drilling"
SPEC = kit.ReportSpec(
    slug="drilling",
    title="Drilling module analysis",
    subtitle="Casing seats, static kick tolerance and maximum anticipated surface pressure (MASP)",
    package=PACKAGE,
    reviewed_revision="85e91a9e60fe5bb43db9c55d25181bdd530e357e",
    builder="scripts/reports/build_drilling_module_report.py",
    report_test="tests/reporting/test_drilling_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "masp", "casing_seats", "dual_gradient")]
            + ["src/digitalmodel/common/limits.py", "src/digitalmodel/common/validate.py",
               "tests/well/drilling/test_casing_seats.py", "examples/well/casing_seats.py",
               "tests/well/drilling/test_masp.py",
               "tests/well/drilling/test_masp_revision_b_7856.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7856: API inventory of the static MASP screens in "
              "masp; a synthetic deepwater well worked by hand through pore pressure, shut-in "
              "and mudline pressures, the evacuation and shoe cases and the annular volumes; "
              "open findings F1 (shoe case below the mud weight returned unflagged), F2 "
              "(overbalance above the mud weight gives a negative pore pressure) and F3 (the "
              "other eleven modules outside the report)."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Fix F1: MaspScreen.shoe_broken_down flags a shoe-limited case below zero (mud "
              "weight above FG + dFG); the signed value is kept. Fix F2: bottom_hole_pressure, "
              "and every case that uses it, refuses an overbalance dMW_ob of MW or more with "
              "ValueError. F3 stays open."},
             {"revision": "C", "date": "2026-12-26", "change":
              "F3 adds casing_seats. Compare bottom-up and top-down seats and check kick "
              "tolerance against public issue #3842. Fix F4 (invalid or unmet fracture requirement) "
              "and F5 (numeric wraparound and unrepresentable inputs). Ten modules remain."}],
    readme_intro=("compares bottom-up casing seats with the conventional top-down grid "
                  "and checks static kick tolerance against [#3842](https://github.com/"
                  "vamseeachanta/digitalmodel/issues/3842). The deeper section has no "
                  "tolerance for the assumed design kick. A separate example checks the "
                  "static MASP cases. Revision C covers `casing_seats` and `masp`. Ten "
                  "modules remain under F3. Well-control approval is `NOT_EVALUATED`.\n\n"
                  "Screening result. Verify with a qualified engineer before use."),
)
INPUTS = {"WD": 5000.0, "TD": 20000.0, "D_shoe": 15000.0, "MW": 14.0, "FG": 16.0,
          "h_i": 500.0, "D_h": 8.5, "D_p": 5.0, "rho_i": 2.0, "rho_sw": 8.6,
          "dMW_ob": 0.5, "dFG": 0.0, "f_hc": 0.33, "P_app": 0.0}


def _casing_case():
    """Use the part of the public #3842 profile at and below the assumed mudline."""
    from dataclasses import asdict

    from digitalmodel.well.drilling.casing_seats import (
        CasingPressureProfile, compare_seat_methods, kick_tolerance, select_casing_seats,
    )
    from digitalmodel.well.drilling.dual_gradient import DrillingWindow, DualGradientScreen

    basis = "assumed, synthetic #3842 profile from the mudline"
    profile = CasingPressureProfile(
        (1000, 6000, 12000), (9, 9, 15), (11.6, 14.6, 17.6), basis,
    )
    selection = select_casing_seats(
        profile, td_ft=profile.depths_ft[-1], trip_margin_ppg=0.5, kick_margin_ppg=0.5,
        trip_margin_basis=basis, kick_margin_basis=basis,
    )
    window = DrillingWindow(
        depths_ft=list(profile.depths_ft), pore_emw_ppg=list(profile.pore_ppg),
        fracture_emw_ppg=list(profile.fracture_ppg),
    )
    screen = DualGradientScreen(
        window=window, water_depth_ft=925, air_gap_ft=75,
        kick_margin_ppg=selection.trip_margin_ppg, fracture_margin_ppg=selection.kick_margin_ppg,
    )
    comparison = compare_seat_methods(selection, screen, step_ft=250)
    deep = selection.sections[0]

    def kick(intensity, minimum):
        return kick_tolerance(
            deep, influx_density_ppg=2, hole_diameter_in=8.5, pipe_diameter_in=5,
            design_kick_intensity_ppg=intensity, minimum_volume_bbl=minimum,
            influx_density_basis=basis, kick_intensity_basis=basis,
            minimum_volume_basis="assumed volume screen",
        )

    swab = kick(0, 10)
    return {
        "profile": asdict(profile),
        "water_depth_ft": screen.water_depth_ft,
        "air_gap_ft": screen.air_gap_ft,
        "trip_margin_ppg": selection.trip_margin_ppg,
        "kick_margin_ppg": selection.kick_margin_ppg,
        "bottom_up": [asdict(section) for section in selection.sections],
        "step_ft": comparison.step_ft,
        "top_down": [asdict(row) for row in comparison.top_down],
        "shoe_margin_psi": swab.shoe_margin_psi,
        "ki0_ppg": swab.zero_volume_kick_intensity_ppg,
        "capacity_bbl_ft": swab.annular_capacity_bbl_ft,
        "influx_density_ppg": swab.influx_density_ppg,
        "hole_diameter_in": swab.hole_diameter_in,
        "pipe_diameter_in": swab.pipe_diameter_in,
        "kicks": [{
            "intensity_ppg": result.design_kick_intensity_ppg,
            "minimum_bbl": result.minimum_volume_bbl,
            "height_ft": result.influx_height_ft,
            "volume_bbl": result.volume_bbl,
            "margin_bbl": result.volume_bbl - result.minimum_volume_bbl,
            "status": result.status,
            "passes": result.passes,
        } for result in (swab, kick(0, 15), kick(0.5, 10))],
    }


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from dataclasses import asdict

    from digitalmodel.well.drilling.masp import bottom_hole_pressure, masp_screen, masp_shoe

    def refusal(call):
        try:
            call()
        except ValueError as exc:
            return f"ValueError: {exc}"
        return "accepted"

    screen = asdict(masp_screen(**INPUTS))
    screen.pop("basis")
    return kit.canonical({
        "inputs": INPUTS,
        "casing_seats": _casing_case(),
        **screen,
        "f1_shoe_fg_below_mw_psi": masp_shoe(INPUTS["D_shoe"], 13.0, INPUTS["MW"]),
        "f1_shoe_broken_down": masp_screen(**{**INPUTS, "FG": 13.0}).shoe_broken_down,
        "f2_overbalance_refusal": refusal(
            lambda: bottom_hole_pressure(10.0, 10000.0, dMW_ob=12.0)),
    })


def _f(value, digits=3):
    return f"{value:,.{digits}f}".replace(",", " ").replace("-", "−")


def sections(data):
    """The ten section bodies."""
    case = data["casing_seats"]
    deep, shallow, terminal = case["bottom_up"]
    swab, tight, design = case["kicks"]
    kick_table = kit.table(
        ["KI (ppg)", "Minimum (bbl)", "Height (ft)", "Volume (bbl)", "Margin (bbl)", "Decision"],
        [(*(_f(k[key]) for key in ("intensity_ppg", "minimum_bbl", "height_ft",
                                    "volume_bbl", "margin_bbl")), html.escape(k["status"]))
         for k in case["kicks"]],
        "Table 7.2. Deep section only [K, H6]. Margin is available volume less the assumed minimum.",
    )
    numbers = kit.number_rows([
        ("Deep shoe", deep["shoe_ft"], "ft TVD", "[K, H5]"),
        ("Shallow shoe", shallow["shoe_ft"], "ft TVD", "[K, H5]"),
        ("Deep section MW", deep["mud_weight_ppg"], "ppg", "[K, H5]"),
        ("Deep shoe fracture requirement", deep["required_fracture_ppg"], "ppg", "[K, H5]"),
        ("Deep shoe pressure margin", case["shoe_margin_psi"], "psi", "[K, H6]"),
        ("Zero-volume kick intensity", case["ki0_ppg"], "ppg", "[K, H6]"),
        ("Annular capacity", _f(case["capacity_bbl_ft"], 7), "bbl/ft", "[K, H6, U]"),
        *(("Top-down section bottom", row["seat_ft"], "ft TVD", "[D, H7]")
          for row in case["top_down"]),
        ("Pore pressure at TD", data["bottom_hole_psi"], "psi", "[M, H1]"),
        ("Shut-in surface pressure (signed)", data["shut_in_surface_psi"], "psi", "[M, H1]"),
        ("Mudline differential, riser in sea water", data["mudline_differential_psi"], "psi", "[M, H2]"),
        ("Partial evacuation, f_hc 0.33", data["masp_partial_psi"], "psi", "[M, H3]"),
        ("Full evacuation", data["masp_full_psi"], "psi", "[M, H3]"),
        ("Shoe-limited", data["masp_shoe_psi"], "psi", "[M, H3]"),
        ("Governing MASP", data["masp_psi"], "psi", "[M, H3]"),
        ("Influx volume, 500 ft", data["influx_volume_bbl"], "bbl", "[M, H4]"),
        ("Annulus below mudline", data["annulus_below_mudline_bbl"], "bbl", "[M, H4]"),
        ("F1: shoe case at FG 13 ppg", data["f1_shoe_fg_below_mw_psi"], "psi", "[M, section 8]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("casing_seats", "TVD in ft and equivalent mud weights in ppg → shoes in ft. "
         "Diameters in inches and kick intensity in ppg → pressure margin in psi, volume in bbl "
         "and a minimum-volume decision. Compare conventional grid seats on the same profile."),
        ("masp", "TVD ft, densities ppg, diameters in → static MASP cases in psi and annular volumes in bbl; MaspScreen names the governing case"),
    ])
    vol = data["influx_volume_bbl"]
    return [
        f"<p><strong>Revisit the {_f(deep['shoe_ft'], 0)} ft shoe before relying on it for the "
        f"assumed {_f(design['intensity_ppg'])} ppg kick.</strong> Both seats meet the fracture "
        f"requirement [H5], yet the deep section has {design['status']}. The kick exceeds the "
        f"{_f(case['ki0_ppg'])} ppg zero-volume limit. Available volume is {_f(design['volume_bbl'])} "
        f"bbl against {_f(design['minimum_bbl'])} bbl required, a margin of "
        f"{_f(design['margin_bbl'])} bbl [H6]. Screening result. Verify with a qualified engineer before use.</p>"
        f"<p>In the separate MASP example the full-evacuation case governs at {_f(data['masp_psi'])} "
        f"psi. The shoe-limited case gives {_f(data['masp_shoe_psi'])} psi [H3]. The largest surface "
        "pressure is a load case. Well-control approval is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision <code>{SPEC.reviewed_revision}</code>. The two synthetic vertical "
        "wells exercise <code>masp</code> and <code>casing_seats</code>. The conventional grid in "
        "<code>dual_gradient</code> provides a comparison only [D].</p>" + inventory,
        "<p>All inputs are assumed. The seating example [K] starts the public #3842 profile at a "
        "1 000 ft mudline (925 ft water and 75 ft air gap). At 1 000, 6 000 and 12 000 ft TVD the "
        "pore equivalent mud weights are 9, 9 and 15 ppg and fracture gradients (FG) are 11.6, "
        "14.6 and 17.6 ppg. Trip and kick margins are each 0.5 ppg. The grid step is 250 ft [D]. "
        "Use 2 ppg influx, 8.500 in hole and 5.000 in pipe in the deep section. The 10 and 15 bbl "
        "minimums are assumed for sensitivity. The separate MASP inputs follow.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Depths (TVD from one datum)", "water depth 5000 ft, TD 20 000 ft, shoe 15 000 ft", "Synthetic"),
            ("Mud and formation", "MW 14.0 ppg, overbalance 0.5 ppg, FG 16.0 ppg, FG margin 0 ppg", "Synthetic"),
            ("Influx", "height 500 ft at the bit, 2.0 ppg; evacuated fraction 0.33", "Synthetic"),
            ("Sea water", "8.6 ppg", "Synthetic"),
            ("Geometry", "hole 8.500 in, pipe 5.000 in", "Synthetic"),
            ("Applied surface pressure", "0 psi", "Synthetic"),
        ], "Table 3.1. Assumed MASP inputs [M]."),
        "<p>[K] Interpolate linearly between common knots. Working upward, add trip margin to "
        "bottom pore weight for MW, then kick margin for required FG. Choose the shallowest shoe "
        "whose entire interval holds that FG. Check that no intervening pore peak consumes the trip "
        "margin. The profile top ends the search. Kick intensity (KI) is excess formation weight "
        "over MW. A single bubble displaces mud at the bit. At zero or negative calculated height "
        "there is no tolerance. At or above the shoe the model refuses a volume limit. The comparison "
        "uses 1e−9 relative rounding tolerance [K].</p>"
        "<p>[M] Static hydrostatics for a vertical well, g = 0.052 psi/ft/ppg. Pore pressure P_bh = g(MW − dMW_ob)TD. Shut-in with influx height h_i at the bit: P_s = P_bh − g ρ_i h_i − g MW (TD − h_i) + P_app. Mudline differential with the riser displaced to sea water: P_ml = P_bh − g ρ_i h_i − g MW (TD − h_i − WD) − g ρ_sw WD + P_app. Partial evacuation: P_bh − g TD (f_hc ρ_i + (1 − f_hc) MW). Full evacuation: P_bh − g ρ_i TD. Shoe-limited: g D_shoe (FG + dFG − MW). Annular volume: (π/4)(D_h² − D_p²)/144 × L/5.615 bbl. The governing MASP is the largest of the four surface cases, uncapped by the shoe. There is no gas expansion, temperature or circulation term.</p>",
        "<h3>Maximum anticipated surface pressure</h3>"
        f"<p>[H1] P_bh = 0.052 × 13.5 × 20 000 = 14 040.000 psi. P_s = 14 040 − 0.052 × 2.0 × 500 − 0.052 × 14.0 × 19 500 = 14 040 − 52 − 14 196 = {_f(data['shut_in_surface_psi'])} psi.</p>"
        f"<p>[H2] P_ml = 14 040 − 52 − 0.052 × 14.0 × 14 500 − 0.052 × 8.6 × 5000 = 14 040 − 52 − 10 556 − 2236 = {_f(data['mudline_differential_psi'])} psi.</p>"
        f"<p>[H3] Partial: 14 040 − 0.052 × 20 000 × (0.33 × 2.0 + 0.67 × 14.0) = 14 040 − 1040 × 10.04 = {_f(data['masp_partial_psi'])} psi. Full: 14 040 − 0.052 × 2.0 × 20 000 = {_f(data['masp_full_psi'])} psi. Shoe: 0.052 × 15 000 × (16.0 − 14.0) = {_f(data['masp_shoe_psi'])} psi. The full-evacuation case governs.</p>"
        f"<p>[H4] (π/4)(8.5² − 5.0²)/144 = 0.785398 × 47.25/144 = 0.257709 ft²; × 500/5.615 = {_f(vol)} bbl; over the 15 000 ft below the mudline, {_f(data['annulus_below_mudline_bbl'])} bbl.</p>"
        "<h3>Casing seats and static kick tolerance</h3>"
        f"<p>[H5] At TD, MW = 15 + 0.5 = 15.5 ppg. FG must reach 16 ppg at "
        f"6 000 + (16 − 14.6) / 0.0005 = {_f(deep['shoe_ft'], 0)} ft. Pore there is "
        "9 + 2 800 / 1 000 = 11.8 ppg. The next MW is 12.3 ppg, so FG must reach 12.8 ppg at "
        f"1 000 + (12.8 − 11.6) / 0.0006 = {_f(shallow['shoe_ft'], 0)} ft. Above that depth "
        f"the requirement is {_f(terminal['required_fracture_ppg'])} ppg, below 11.6 ppg at "
        "the mudline. The mudline is excluded from the seat count [K].</p>"
        f"<p>[H6] Deep shoe margin = 0.052 × 8 800 × (16 − 15.5) = {_f(case['shoe_margin_psi'])} psi. "
        f"KI at zero volume = 4 400 / 12 000 = {_f(case['ki0_ppg'], 6)} ppg. With KI zero, "
        f"height = 4 400 / (15.5 − 2) = {_f(swab['height_ft'])} ft, below the 3 200 ft open length. "
        f"Volume = (4 400 / 13.5) × (8.5² − 5²) / 1 029.4 = {_f(swab['volume_bbl'])} bbl. "
        f"The published 15.0 bbl [K] is rounded. At a 15 bbl minimum the actual margin is "
        f"{_f(tight['margin_bbl'])} bbl. At KI 0.5 ppg, 4 400 − 12 000 × 0.5 = −1 600 ft·ppg. "
        f"The result is {design['status']} even before a bubble enters.</p>"
        "<p>[H7] Top-down [D], the first grid depth is 1 250 ft. Its FG less margin limits MW "
        "to 11.75 − 0.5 = 11.25 ppg. Pore plus trip margin reaches that at 6 000 + 1 750 = "
        "7 750 ft. From 8 000 ft the limit is 15.6 − 0.5 = 15.1 ppg, reached at 11 600 ft. "
        "The last grid point below it is 11 500 ft. The final section reaches TD. Extending each "
        "section downward gives different seats from working upward through the continuous profile.</p>",
        "<p>The rebuild test [Q] checks H1–H7 at 1e−12 relative or 1e−9 absolute tolerance. "
        "It compares H5 and H6 with the public worked values [K] at their stated precision. "
        "The annular capacity also agrees within 5e−5 relative with the cylinder volume using "
        "12 in/ft, 231 in³/US gal and 42 US gal/bbl [U]. Negative controls corrupt the MASP "
        "or kick result. Both builds must match the published bytes and manifest digests.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Calculated values and sources (section 10).") + kick_table,
        f"<p>F1 (fixed, revision B). <code>masp_shoe</code> returns g D_shoe (FG + dFG − MW) signed: with FG 13 ppg below MW 14 ppg it returns {_f(data['f1_shoe_fg_below_mw_psi'])} psi. A mud weight above the fracture gradient means the static column alone already breaks down the shoe. Revision A had no flag for this case. <code>MaspScreen.shoe_broken_down</code> now flags it, as <code>mud_column_holds_well</code> does for the shut-in case: {data['f1_shoe_broken_down']} for this well [T]. The signed value is kept, not clamped.</p>"
        f"<p>F2 (fixed, revision B). <code>bottom_hole_pressure</code> checked MW and dMW_ob separately, so dMW_ob 12 ppg with MW 10 ppg returned a pore pressure of −1 040.000 psi in revision A. The function, and every case that uses it, now refuses dMW_ob ≥ MW: <code>{html.escape(data['f2_overbalance_refusal'])}</code> [T].</p>"
        "<p>F3 (open). Results for cementing, dual gradient, dysfunction detection, hydraulics, "
        "pore pressure, rig calculations, ROP models, swab and surge, well-bore design and wellbore "
        "stability are not established by this report.</p>"
        "<p>F4 (fixed, revision C). A manual section requires a finite fracture EMW requirement "
        "at least equal to MW. If shoe FG falls below the requirement, the section fails even "
        "when the calculated volume meets the minimum. At zero or negative shoe margin there "
        "is no tolerance [K].</p>"
        "<p>F5 (fixed, revision C). Unsigned arithmetic could reverse a falling gradient or wrap "
        "kick demand below the available margin. The screen uses validated floats and refuses "
        "unrepresentable capacities and grid steps that cannot advance reliably [K].</p>"
        "<p>NOT_EVALUATED — gas expansion, migration, temperature, deviation, circulation, "
        "field calibration, regulatory compliance and well-control approval. Standard editions "
        "and clauses for acceptance are not established. All criteria here are assumed.</p>",
        "<p>Check the proposed seats against project pore and fracture data and a transient "
        "well-control model before selecting a programme. F3 continues with cementing.</p>",
        f"<ul><li>[M] {kit.source_link(PACKAGE + '/masp.py')} supplies the static equations and "
        "rounded conversions. No standard acceptance limit is inferred.</li>"
        f"<li>[K] {kit.source_link(PACKAGE + '/casing_seats.py')}, "
        f"{kit.source_link('tests/well/drilling/test_casing_seats.py')} and "
        f"{kit.source_link('src/digitalmodel/common/limits.py')}. "
        '<a href="https://github.com/vamseeachanta/digitalmodel/issues/3842">Public #3842</a>, '
        "Scope items 1–3 and first worked case (2026). Truncating the shallow profile leaves "
        "both crossings unchanged. This is a published synthetic example. Independent field "
        "validation is not established.</li>"
        f"<li>[D] {kit.source_link('examples/well/casing_seats.py')} supplies the mudline variant "
        f"and {kit.source_link(PACKAGE + '/dual_gradient.py')} the conventional grid.</li>"
        '<li>[U] <a href="https://nvlpubs.nist.gov/nistpubs/Legacy/SP/nistspecialpublication811e2008.pdf">'
        "NIST SP 811 (2008), Appendix B.8</a>, inch, foot, US gallon and petroleum barrel. "
        "The field factors 0.052 and 1 029.4 are rounded in [K].</li>"
        f"<li>[T] {kit.source_link('tests/well/drilling/test_masp.py')}: static pressure and input tests, including {kit.source_link('tests/well/drilling/test_masp_revision_b_7856.py')}: the F1 flag and F2 refusals.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H7] are hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
