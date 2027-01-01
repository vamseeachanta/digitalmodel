# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/pipe_capacity module report (#3323) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver or standard table is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/pipe_capacity"
GEOMETRY_EXAMPLE = "docs/reports/modules/pipe_capacity/build_worked_example.py"
SPEC = kit.ReportSpec(
    slug="pipe_capacity",
    title="Pipe capacity module analysis",
    subtitle="Regime-aware burst pressure and required wall, and the collapse-wall inverse",
    package=PACKAGE,
    reviewed_revision="73baf2d8f1b39183e9d14e9a9a35770139d5b745",
    builder="scripts/reports/build_pipe_capacity_module_report.py",
    report_test="tests/reporting/test_pipe_capacity_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("burst_regime", "api_std_2rd", "api_tr_5c3", "pipe_capacity", "PipeSizing",
              "common/PipeCapacity", "custom/PipeCapacity", "_pressure_results")]
            + [GEOMETRY_EXAMPLE, "tests/structural/pipe_capacity/test_pipe_capacity_common.py",
               "tests/structural/pipe_capacity/test_pipe_capacity_custom.py",
               "tests/structural/pipe_capacity/test_required_wall_regime_5381.py",
               "tests/structural/pipe_capacity/test_review_fixes_3323.py"],
    changes=[{"revision": "A", "date": "2026-12-22", "change":
              "Initial module report for #3323: API inventory, API RP 1111 and modified Barlow "
              "burst and required-wall values and the collapse-wall inverse checked by hand, fix F1 "
              "(burst functions refuse a wall outside 0 < t < OD/2), open findings F2 and F3."},
             {"revision": "B", "date": "2026-12-23", "change":
              "Label the RP 1111 outputs f_d × P_b, not the minimum burst pressure P_b of "
              "Eqs. (4) and (5); 30 and 60 MPa are synthetic targets for that product. Values unchanged."},
             {"revision": "C", "date": "2026-12-27", "change":
              "Document the strict Barlow transition and cited collapse results. Check diameter and transition and resolve fluid columns."},
             {"revision": "D", "date": "2026-12-28", "change":
              "Initialize null result mappings and refresh indexed loads for the selected pipe on every sweep."},
             {"revision": "E", "date": "2026-12-28", "change":
              "Recheck the governing wall when a single pressure case is recalculated."},
             {"revision": "F", "date": "2026-12-28", "change":
              "Restore integer case indices after JSON reload. Size burst only for net internal pressure in API STD 2RD."},
             {"revision": "G", "date": "2026-12-28", "change":
              "Share the 30 CFR Part 250 burst calculation and retain zero-demand cases in mixed pressure sweeps."},
             {"revision": "H", "date": "2026-12-28", "change":
              "Retain signed gauge limits for external pressure and collapse propagation."},
             {"revision": "I", "date": "2026-12-29", "change":
              "Retain signed burst limits, document zero-wall collapse and qualify the RP 1111 attribution."},
             {"revision": "J", "date": "2027-01-01", "change":
              "Refresh wall, load case and strength calculations. Preserve the pressure and required wall envelope across each sweep."}],
    readme_intro=("inventories the public pressure-capacity API of\n"
                  "`src/digitalmodel/structural/pipe_capacity`, works a synthetic pipe through the\n"
                  "API RP 1111 and modified Barlow burst routes and the collapse-wall inverse\n"
                  "against hand calculations and records fix F1 and open findings F2 and F3.\n"
                  "All inputs are synthetic; standard conformance is `NOT_EVALUATED`.\n\n"
                  "The earlier geometry example, `build_worked_example.py` in this folder,\n"
                  "writes `worked_example.html` (section area and moments of a 4 m by 2 m\n"
                  "probe) to a caller-selected directory and is tested by\n"
                  "`tests/structural/pipe_capacity/test_worked_example.py`. From the repository root:\n\n"
                  "```sh\n"
                  "PYTHONPATH=src python docs/reports/modules/pipe_capacity/build_worked_example.py --output-dir <external-dir>\n"
                  "```"),
    extra_files=("build_worked_example.py",),
)
OD = 300.0
INPUTS = {
    "od_mm": OD,
    "rp1111": {"f_d": 0.9, "smys_MPa": 450.0, "smus_MPa": 535.0, "transition_D_over_t": 15.0,
               "walls_mm": [15.0, 25.0], "net_pressures_MPa": [30.0, 60.0]},
    "barlow": {"hoop_stress_MPa": 324.0, "transition_D_over_t": 20.0, "wall_mm": 10.0,
               "external_MPa": 0.0, "net_pressure_MPa": 20.0},
    "collapse_probe": {"E_MPa": 200000.0, "poisson": 0.3, "Fd": 0.7, "demand_MPa": 10.0,
                       "forward_model": "synthetic elastic ring Fd 2E/(1-nu^2) (t/D)^3"},
}


class _CollapseProbe:
    """Minimal host of the public collapse-wall inverse with a closed-form forward model.

    The forward allowance is the elastic ring buckling pressure 2E/(1 - nu^2) (t/D)^3
    times Fd, so the inverse has the closed form t = D (P / k)^(1/3). This checks the
    bisection, not the API STD 2RD collapse formula.
    """

    def __init__(self):
        c = INPUTS["collapse_probe"]
        self.cfg = {
            "Outer_Pipe": {"Geometry": {"Nominal_OD": OD}, "Material": {"Material": "Steel", "SMYS": 450.0}},
            "Material": {"Steel": {"E": c["E_MPa"], "Poissionsratio": c["poisson"]}},
            "Design": [{"ExternalPressure": {"Outer_Pipe": c["demand_MPa"]},
                        "Load Condition": {"Outer_Pipe": "probe"}}],
            "DesignFactors": {"probe-code": {"probe": {"Fd": c["Fd"]}}},
        }

    def evaluate_collapse_pressure_API_STD_2RD(self, pipe_flag, code, index, wall):
        c = INPUTS["collapse_probe"]
        k = c["Fd"] * 2 * c["E_MPa"] / (1 - c["poisson"] ** 2)
        return k * (wall / OD) ** 3


def calculate(scratch):
    """Run the public burst and inverse functions on the synthetic pipe."""
    kit.check_scratch(scratch)
    from digitalmodel.structural.pipe_capacity.api_std_2rd import APIStd2RDCollapseInverse
    from digitalmodel.structural.pipe_capacity.burst_regime import (
        barlow_burst_pressure, barlow_required_wall, rp1111_burst_pressure, rp1111_required_wall,
    )

    r, b = INPUTS["rp1111"], INPUTS["barlow"]
    strength = r["f_d"] * (r["smys_MPa"] + r["smus_MPa"])
    walls = {f"{p:g}": rp1111_required_wall(OD, strength, r["transition_D_over_t"], p)
             for p in r["net_pressures_MPa"]}
    barlow_wall = barlow_required_wall(OD, b["hoop_stress_MPa"], b["transition_D_over_t"], b["net_pressure_MPa"])
    probe = type("Probe", (_CollapseProbe, APIStd2RDCollapseInverse), {})()
    collapse_wall = probe.evaluate_collapse_minimum_thickness_API_STD_2RD("Outer_Pipe", "probe-code", 0)
    refused = []
    for wall in (-10.0, OD / 2):
        try:
            rp1111_burst_pressure(OD, strength, r["transition_D_over_t"], wall)
        except ValueError:
            refused.append(wall)
    return kit.canonical({
        "inputs": INPUTS,
        "rp1111_strength_MPa": strength,
        "rp1111_burst_MPa": {f"{t:g}": rp1111_burst_pressure(OD, strength, r["transition_D_over_t"], t)
                             for t in r["walls_mm"]},
        "rp1111_required_wall_mm": walls,
        "rp1111_round_trip_MPa": {p: rp1111_burst_pressure(OD, strength, r["transition_D_over_t"], t)
                                  for p, t in walls.items()},
        "barlow_burst_MPa": barlow_burst_pressure(OD, b["hoop_stress_MPa"], b["transition_D_over_t"],
                                                  b["wall_mm"], b["external_MPa"]),
        "barlow_required_wall_mm": barlow_wall,
        "collapse_inverse_wall_mm": collapse_wall,
        "collapse_round_trip_MPa": probe.evaluate_collapse_pressure_API_STD_2RD("Outer_Pipe", "probe-code", 0, collapse_wall),
        "f1_refused_walls_mm": refused,
    })


def sections(data):
    """Render the ten sections from the finite worked results returned by calculate."""
    from digitalmodel.common.validate import finite

    burst, walls, trip = data["rp1111_burst_MPa"], data["rp1111_required_wall_mm"], data["rp1111_round_trip_MPa"]
    values = [
        ("f_d (SMYS + SMUS)", data["rp1111_strength_MPa"], "MPa", "[B, H1]"),
        ("RP 1111 f_d × P_b, t = 15 mm (D/t 20, thin form)", burst["15"], "MPa", "[B, H1]"),
        ("RP 1111 f_d × P_b, t = 25 mm (D/t 12, ln form)", burst["25"], "MPa", "[B, H1]"),
        ("RP 1111 required wall for f_d × P_b = 30 MPa", walls["30"], "mm", "[B, H2]"),
        ("RP 1111 f_d × P_b of that wall", trip["30"], "MPa", "[B, H2]"),
        ("RP 1111 required wall for f_d × P_b = 60 MPa", walls["60"], "mm", "[B, H2]"),
        ("RP 1111 f_d × P_b of that wall", trip["60"], "MPa", "[B, H2]"),
        ("Modified Barlow burst, t = 10 mm", data["barlow_burst_MPa"], "MPa", "[B, H3]"),
        ("Modified Barlow required wall for 20 MPa", data["barlow_required_wall_mm"], "mm", "[B, H3]"),
        ("Collapse inverse wall, probe model, 10 MPa", data["collapse_inverse_wall_mm"], "mm", "[I, H4]"),
        ("Probe allowance at that wall", data["collapse_round_trip_MPa"], "MPa", "[I, H4]"),
    ]
    numbers = kit.number_rows((label, finite(label, value), unit, source)
                              for label, value, unit, source in values)
    inventory = kit.inventory(PACKAGE, [
        ("burst_regime", "OD and wall mm, strength MPa, transition D/t, pressure MPa → burst MPa or wall mm"),
        ("api_std_2rd", "OD, material properties, factors and pressures in consistent units → burst or collapse wall in OD units"),
        ("api_tr_5c3", "cited collapse pressure [psi] and minimum wall [in]"),
        ("pipe_capacity", "workflow configuration → configuration with capacity results and unused inputs"),
    ])
    return [
        f"<p>The regime-aware burst functions of <code>structural/pipe_capacity</code> reproduce independent hand values for a synthetic 300 mm pipe: the factored API RP 1111 product f_d × P_b, {burst['15']:.3f} MPa at 15 mm (thin form) and {burst['25']:.3f} MPa at 25 mm (ln form), which is 0.9 times the unfactored minimum burst pressure P_b in the draft comparison [R2, H1]; the required walls for the synthetic targets f_d × P_b = 30 MPa and 60 MPa, {walls['30']:.3f} mm and {walls['60']:.3f} mm, return their target [H2]; modified Barlow gives {data['barlow_burst_MPa']:.3f} MPa and a {data['barlow_required_wall_mm']:.3f} mm wall [H3]. The collapse-wall inverse recovers the closed-form wall {data['collapse_inverse_wall_mm']:.3f} mm of a probe model [H4]. Fix F1: both burst functions now refuse a wall outside 0 < t < OD/2. The API STD 2RD collapse formula itself, ASME and DNV routes and standard conformance are NOT_EVALUATED.</p>",
        f"<p>The reviewed baseline is <code>{SPEC.reviewed_revision}</code>. The manifest records the current source digests. "
        "The common and custom structural engines share the burst calculations in [B] and the inverses in [I]. "
        "The asset integrity engine shares the regime selector and collapse inverse (F2). "
        "<code>tests/structural/test_duplicate_engines_pipe_pressure.py</code> compares the implementations.</p>"
        "<p>Clause equivalence is assumed for API RP 16Q, STD 2RD and TR 5C3, ASME B31.4 and B31.8 "
        "and DNV F101 and F201. The 16Q model uses the assumed mean bending radius (OD − t)/2. "
        "The 5C3 route labelled 2018 uses the module’s 2008 basis. Licensed conformity is not established.</p>"
        "<p>Both structural engines accept null result placeholders. For each pipe, condition and code, "
        "<code>by_load_index</code> holds the current design rows. On recalculation the writer converts "
        "canonical decimal keys from JSON back to integers and rejects duplicate indices. It selects "
        "the largest required wall for each corrosion tag in <code>governing_load_index</code>. "
        "The highest index wins a tie. A new sweep clears both indices for that pipe, including removed "
        "codes and empty designs. The sweep summary gives the largest required wall and lowest pressure limit per tag. A single recalculation reports that case.</p>"
        "<p>For API STD 2RD and the shared 30 CFR Part 250 model [W], both engines record zero burst "
        "wall before corrosion allowance when internal pressure is at or below external pressure. "
        "The sweep continues to the next case. External collapse requires a separate load case.</p>"
        "<p>The custom DNV burst calculation adds external pressure to differential capacity. "
        "Collapse and propagation add minimum internal pressure. The writer accepts finite signed "
        "limits and requires finite nonnegative walls. For an evaluable positive residual wall, "
        "adding the same reference pressure to all three inputs shifts the limit by that amount "
        "without changing the required walls or the governing index. At zero residual wall, "
        "collapse reports zero on either pressure basis because the model returns no collapse "
        "solution. Burst reports the external pressure and propagation reports the minimum internal "
        "pressure. The synthetic tests assume the model defaults. DNV conformity is not established.</p>"
        "<p>The 30 CFR model uses the pressure difference. "
        '<a href="https://www.govinfo.gov/content/pkg/CFR-2019-title30-vol2/pdf/CFR-2019-title30-vol2-sec250-1002.pdf">'
        "30 CFR §250.1002(a) (2019)</a> defines P as internal design pressure. Subtracting external "
        "pressure is a model assumption under review in #9072. The regression tests use synthetic inputs. "
        "Regulatory conformance is not established.</p>"
        f"<p>The earlier section example remains in {kit.source_link(GEOMETRY_EXAMPLE, 'build_worked_example.py')}.</p>{inventory}",
        "<p>All inputs are synthetic round numbers; no grade from a product specification is claimed.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Outside diameter D", "300 mm", "Synthetic"),
            ("API RP 1111 terms", "f_d 0.9, SMYS 450 MPa, SMUS 535 MPa, transition D/t 15; walls 15 and 25 mm; synthetic targets 30 and 60 MPa for f_d × P_b", "Synthetic; [B] takes the transition D/t as an argument and this example supplies 15"),
            ("Modified Barlow terms", "hoop stress 324 MPa (0.72 × 450), transition D/t 20, wall 10 mm, external 0 MPa, net pressure 20 MPa", "Synthetic"),
            ("Collapse probe", "E 200 000 MPa, ν 0.3, Fd 0.7, demand 10 MPa; forward model Fd 2E/(1 − ν²) (t/D)³", "Synthetic probe, not API STD 2RD"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[B] The attribution to API RP 1111 (4th edition, 2009), Sec. 4.3.1, Eqs. (4) and (5) is assumed pending licensed verification. "
        "The third-edition draft comparison [R2] gives the two expressions under clause 2.3.1. "
        "The minimum burst pressure excludes the design factor. P_b = 0.45 (SMYS + SMUS) ln(D/(D − 2t)) and P_b = 0.90 (SMYS + SMUS) t/(D − t). The design factor f_d multiplies P_b in a separate pressure check ([R2]). Package convention: [B] takes the argument strength = f_d (SMYS + SMUS), so <code>rp1111_burst_pressure</code> returns f_d × P_b (equal to the check limit f_d f_e f_t P_b only when f_e = f_t = 1), using the ln form for D/t ≤ the transition ratio (an argument of [B]; 15 in this example), else the thin form. <code>rp1111_required_wall</code> solves f_d × P_b = target; the 30 and 60 MPa of this example are synthetic targets for that product, not design pressures. Modified Barlow: 2tS/D for D/t ≥ transition, else 2tS/(D − t), plus external pressure. The inverse checks each root in its own regime (#5376, #5381). When a pressure jump spans the target, select the first wall in the stronger regime and round upward. For Barlow at 33 MPa, D/t = 20 belongs to the thin branch. Exactly 15.000 mm carries 32.4 MPa. The thick branch starts strictly above 15.000 mm at a limiting 34.105 MPa. [I] The collapse inverse bisects the forward allowance between one OD ulp and OD/2 until the allowance is within relative 1e-10 above the demand.</p>",
        "<p>[H1] SMYS + SMUS = 985 MPa; unfactored P_b: t = 15 mm, D/t = 20 > 15, thin form 0.90 × 985 × 15/285 = 46.658 MPa; t = 25 mm, D/t = 12, ln form 0.45 × 985 × ln(300/250) = 80.814 MPa. Package strength f_d (SMYS + SMUS) = 0.9 × 985 = 886.5 MPa gives f_d × P_b: thin form 0.9 × 886.5 × 15/285 = 41.992 MPa; ln form 0.45 × 886.5 × ln(300/250) = 72.733 MPa.</p>"
        "<p>[H2] 30 MPa: thin solution t = rD/(1 + r) with r = 30/(0.9 × 886.5) = 30/797.85 = 0.0376011, t = 10.872 mm, D/t = 27.6 > 15, so the thin form holds and returns f_d × P_b = 30 MPa. 60 MPa: thin solution 20.98 mm has D/t = 14.3 ≤ 15 and is outside the thin regime; the ln form gives t = (D/2)(1 − exp(−60/(0.45 × 886.5))) = 20.946 mm, D/t = 14.32 ≤ 15, returning f_d × P_b = 60 MPa.</p>"
        "<p>[H3] Barlow t = 10 mm: D/t = 30 ≥ 20, 2 × 10 × 324/300 = 21.6 MPa. Required wall for 20 MPa: 20 × 300/(2 × 324) = 9.259 mm, D/t = 32.4 ≥ 20.</p>"
        "<p>[H4] k = 0.7 × 2 × 200 000/(1 − 0.09) = 307 692.3 MPa; t = D (P/k)^(1/3) = 300 × (3.25 × 10⁻⁵)^(1/3) = 9.574 mm.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H4: relative 1e-12 for closed forms and 1e-9 for the bisection, whose pressure tolerance of 1e-10 maps to a wall tolerance of 3.3e-11 through the cube. A negative control regenerates a consistent report with a wrong wall and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Fix F1 has its own tests [F], which fail on the reviewed revision.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>rp1111_burst_pressure</code> and <code>barlow_burst_pressure</code> accepted any wall. A negative wall returned a negative burst pressure. A zero wall raised <code>ZeroDivisionError</code> in both (D/t = 300/0). A wall of OD/2 raised <code>ZeroDivisionError</code> in the RP 1111 ln form but returned 2 × 150 × 324/(300 − 150) = 648 MPa from the Barlow thick form. Both now raise <code>ValueError</code> for a wall outside 0 &lt; t &lt; OD/2 or a non-finite value. The API RP 1111 configuration wrapper returns 0 for a consumed wall before calling [B]. The structural ASME B31 evaluators require a positive assessed wall before dispatch. A design wall equal to the corrosion allowance on that route therefore now raises <code>ValueError</code> instead of <code>ZeroDivisionError</code>, and an OD/2 wall raises instead of returning 648 MPa. No valid wall changes its result.</p>"
        "<p>F2 (open). Three copies of the capacity class remain (<code>structural/pipe_capacity/common</code>, <code>structural/pipe_capacity/custom</code> and <code>asset_integrity/custom</code>). The two <code>structural/pipe_capacity</code> copies call the burst and required-wall functions of [B], so fix F1 reaches them. <code>asset_integrity/custom</code> implements its own forward burst equations and imports only the regime selector <code>required_wall_in_its_regime</code> from [B] and the collapse inverse [I], so fix F1 does not reach it. Other routes are duplicated too; the agreement test guards them, and consolidation is a separate change.</p>"
        "<p>F3 (open). The collapse-wall inverse depends on the forward API STD 2RD allowance of each copy; this report checks the bisection with a probe model only. A worked example of the 2RD collapse formula against a published value is required before the inverse carries a design wall.</p>"
        "<p>NOT_EVALUATED: API STD 2RD collapse and combined loading, ASME B31.4/B31.8 and DNV-ST-F101 routes against published worked examples; temperature de-rating (the configuration accepts supplied factors and applies the gas temperature curve for B31.8); material grades.</p>",
        "<p>A published 2RD collapse example should be added as the next value check (F3), followed by consolidation of the three copies (F2).</p>",
        f"<ul><li>[B] {kit.source_link(PACKAGE + '/burst_regime.py')}: regime-aware burst and required wall. The pressure function returns f_d × P_b with P_b from [R2].</li>"
        f"<li>[I] {kit.source_link(PACKAGE + '/api_std_2rd.py')}: burst and collapse wall inverses.</li>"
        f"<li>[W] {kit.source_link(PACKAGE + '/common/PipeCapacity.py')}: configuration routes that call [B] and [I].</li>"
        f"<li>[G] {kit.source_link(GEOMETRY_EXAMPLE)}: section-geometry worked example.</li>"
        f"<li>[F] {kit.source_link('tests/structural/pipe_capacity/test_review_fixes_3323.py')}: tests of fix F1.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[R1] <a href=\"https://dmr.ms.gov/wp-content/uploads/2022/08/FCC22-000023_Consis-for-notices.pdf#page=101\">Mississippi DMR permit FCC22-000023, Appendix III</a> (source unconfirmed). With the assumed example inputs, 0.45 × (65 300 + 77 600) × ln(6.625/(6.625 − 2 × 1.01)) = 23 388 psi minimum burst pressure, with design factors applied separately.</li><li>[R2] <a href=\"https://www.bsee.gov/sites/bsee.gov/files/smithpaper.pdf#page=7\">BSEE-hosted burst-criteria comparison, pp. 7-8</a> (third-edition draft): both burst expressions stated without the factor, which multiplies P_b afterwards.</li><li>[H1] to [H4]: hand calculations in section 5.</li></ul>"
        "<h3>Continual improvement</h3><p>Check the collapse model against a published example "
        "and keep the three engines under comparison as their shared calculations evolve.</p>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
