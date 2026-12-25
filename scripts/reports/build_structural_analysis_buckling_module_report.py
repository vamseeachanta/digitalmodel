# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/structural_analysis module report (#3311) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from numbers import Integral
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/structural_analysis"
ISSUES = "https://github.com/vamseeachanta/digitalmodel/issues/"


def kit_issue(number):
    """Link a repository issue or pull request by its positive integer number."""
    if isinstance(number, bool) or type(number).__name__ == "bool_" or not isinstance(number, Integral) or number <= 0:
        raise ValueError(f"issue number must be a positive integer, got {number!r}")
    number = int(number)
    return f'<a href="{ISSUES}{number}">#{number}</a>'


SPEC = kit.ReportSpec(
    slug="structural_analysis_buckling",
    title="Structural analysis buckling and capacity module analysis",
    subtitle="Von Mises stress, plate and column buckling, tension and combined member checks",
    package=PACKAGE,
    reviewed_revision="7b434eb4ded08a52c121bd37975f2119a723cb2c",
    builder="scripts/reports/build_structural_analysis_buckling_module_report.py",
    report_test="tests/reporting/test_structural_analysis_buckling_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "models", "buckling", "capacity", "girder_web_frame", "stress_calculator")]
            + [f"{PACKAGE}/README.md",
               "tests/structural/structural_analysis/test_review_fixes_3311.py"],
    changes=[{"revision": "A", "date": "2026-12-22", "change":
              "Initial module report for #3311: API inventory, a synthetic S355 stress point, plate, "
              "column, tension member and combined check worked by hand, fixes F1 (unknown EC3 "
              "curve refused) and F2 (hogging moment no longer reduces utilization), open F3 and F4."},
             {"revision": "B", "date": "2026-12-24", "change":
              "Open findings F3 and F4 filed as issues #6739 and #6740. F3 records that a nonzero σ_y is "
              "reported as not evaluated (#6815, carried into metal-loss, panel and grillage by #6885, "
              "#6923 and #6943) while the utilization still ignores it. Section 10 states which clause "
              "numbers and coefficients were checked and against what; the DNV-RP-C201 (October 2010) edition and "
              "γ_M = 1.15 are checked against the DNV PDF; the EN 1993-1-1 clause numbers remain "
              "assumed. No computed value changed."}],
    readme_intro=("inventories the stress, buckling and capacity API of\n"
                  "`src/digitalmodel/structural/structural_analysis` (the `structural/analysis`\n"
                  "wall-thickness report is in `../structural_analysis/`), works a synthetic S355\n"
                  "plate, column and member against hand calculations and records fixes F1 and F2\n"
                  "and open findings F3 (#6739) and F4 (#6740). Clause conformance is `NOT_EVALUATED`."),
)
INPUTS = {
    "material": "S355 (fy 355 MPa, fu 510 MPa, E 210 000 MPa, nu 0.3)",
    "stress_point_MPa": {"sigma_x": 100.0, "sigma_y": -50.0, "tau_xy": 30.0},
    "plate_mm": {"a": 2400.0, "b": 800.0, "t": 12.0},
    "plate_load_MPa": {"sigma_x": 100.0, "tau": 30.0, "gamma_m": 1.15},
    "column": {"N_N": 1.0e6, "area_mm2": 6000.0, "I_min_mm4": 2.0e7, "L_eff_mm": 5000.0, "curve": "b"},
    "tension": {"N_N": 1.5e6, "A_gross_mm2": 6000.0, "A_net_mm2": 5000.0},
    "combined": {"N_N": 5.0e5, "M_y_Nmm": -1.0e8, "M_z_Nmm": 0.0, "area_mm2": 6000.0,
                 "W_pl_y_mm3": 5.0e5, "W_pl_z_mm3": 2.0e5, "N_cr_y_N": 5.0e6, "N_cr_z_N": 4.0e6},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.structural.structural_analysis import (
        STEEL_S355, ColumnBucklingAnalyzer, MemberCapacityChecker, PlateBucklingAnalyzer,
        PlateGeometry, StressState,
    )

    s = INPUTS["stress_point_MPa"]
    point = StressState(sigma_x=s["sigma_x"], sigma_y=s["sigma_y"], tau_xy=s["tau_xy"])
    pg, pl = INPUTS["plate_mm"], INPUTS["plate_load_MPa"]
    plate = PlateGeometry(length=pg["a"], width=pg["b"], thickness=pg["t"])
    analyzer = PlateBucklingAnalyzer(STEEL_S355)
    plate_result = analyzer.check_plate_buckling(plate, pl["sigma_x"], tau=pl["tau"], gamma_m=pl["gamma_m"])
    c = INPUTS["column"]
    column = ColumnBucklingAnalyzer(STEEL_S355).check_column_buckling(
        c["N_N"], c["area_mm2"], c["I_min_mm4"], c["L_eff_mm"], c["curve"])
    t = INPUTS["tension"]
    checker = MemberCapacityChecker(STEEL_S355)
    tension = checker.check_tension_member(t["N_N"], t["A_gross_mm2"], t["A_net_mm2"])
    m = INPUTS["combined"]
    combined = checker.check_combined_loading(m["N_N"], m["M_y_Nmm"], m["M_z_Nmm"], m["area_mm2"],
                                              m["W_pl_y_mm3"], m["W_pl_z_mm3"], m["N_cr_y_N"], m["N_cr_z_N"])
    refused = []
    try:
        ColumnBucklingAnalyzer(STEEL_S355).reduction_factor(1.0, "e")
    except ValueError:
        refused.append("curve e")
    return kit.canonical({
        "inputs": INPUTS,
        "von_mises_MPa": point.von_mises(),
        "max_shear_MPa": point.max_shear(),
        "plate_elastic_MPa": analyzer.elastic_buckling_stress(plate),
        "plate_critical_MPa": plate_result.critical_stress,
        "plate_utilization": plate_result.utilization,
        "column_utilization": column.utilization,
        "column_design_stress_MPa": column.critical_stress,
        "tension_capacity_N": tension.capacity,
        "tension_governing": tension.governing_mode,
        "tension_utilization": tension.utilization,
        "combined_utilization": combined.utilization,
        "combined_passes": bool(combined.passes),
        "f1_refused": refused,
    })


def sections(data):
    """The ten section bodies."""
    numbers = kit.number_rows([
        ("Von Mises stress", data["von_mises_MPa"], "MPa", "[M, H1]"),
        ("Maximum shear stress", data["max_shear_MPa"], "MPa", "[M, H1]"),
        ("Plate elastic buckling stress σ_e", data["plate_elastic_MPa"], "MPa", "[B, H2]"),
        ("Plate critical stress σ_cr", data["plate_critical_MPa"], "MPa", "[B, H2]"),
        ("Plate utilization (σ_x and τ)", data["plate_utilization"], "dimensionless", "[B, H2]"),
        ("Column design stress χ f_y", data["column_design_stress_MPa"], "MPa", "[B, H3]"),
        ("Column utilization", data["column_utilization"], "dimensionless", "[B, H3]"),
        ("Tension capacity N_Rd", data["tension_capacity_N"] / 1000, "kN", "[C, H4]"),
        ("Tension governing mode", data["tension_governing"], "—", "[C, H4]"),
        ("Tension utilization", data["tension_utilization"], "dimensionless", "[C, H4]"),
        ("Combined utilization, hogging M_y", data["combined_utilization"], "dimensionless", "[C, H5]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("models", "stresses MPa → von Mises, principal and maximum shear MPa; material and plate data"),
        ("buckling", "plate mm and stresses MPa → σ_e, σ_cr MPa and utilization; column N, mm², mm⁴, mm → χ and utilization"),
        ("capacity", "forces N, moments N·mm, areas mm², moduli mm³ → capacity N and utilization"),
    ])
    return [
        f"<p>The stress, buckling and capacity functions of <code>structural/structural_analysis</code> reproduce independent hand values for a synthetic S355 case: von Mises {data['von_mises_MPa']:.3f} MPa [H1], plate utilization {data['plate_utilization']:.4f} [H2], column utilization {data['column_utilization']:.4f} on EC3 curve b [H3], tension utilization {data['tension_utilization']:.4f} governed by the net section [H4] and combined utilization {data['combined_utilization']:.4f} under a hogging moment [H5]. Fix F1: an unknown EC3 buckling curve used curve b; it is now refused. Fix F2: a negative moment reduced the combined utilization, so a member at 1.36 reported −0.89 and passed. Open findings F3 (σ_y ignored by the plate check, issue {kit_issue(6739)}) and F4 (combined check is a linear screening sum labelled EN 1993-1-1, issue {kit_issue(6740)}) are in section 8. Clause conformance is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the corrections of this report. The package supplies point stress, plate buckling to a DNV-RP-C201 style Johnson-Ostenfeld form, EN 1993-1-1 column buckling and member checks, and the panel, grillage, girder and bulkhead routes built on them. This report checks the three base modules below; the other routes have their own tests. The <code>structural/analysis</code> wall-thickness report is a different package (<a href=\"../structural_analysis/index.html\">wall-thickness report</a>).</p>{inventory}",
        "<p>All inputs are synthetic; S355 is the package material constant.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Material", "S355: f_y 355 MPa, f_u 510 MPa, E 210 000 MPa, ν 0.3", "[M] package constant"),
            ("Stress point", "σ_x 100, σ_y −50, τ_xy 30 MPa", "Synthetic"),
            ("Plate", "a 2400 mm, b 800 mm, t 12 mm; σ_x 100 MPa, τ 30 MPa, γ_M 1.15", "Synthetic"),
            ("Column", "N 1000 kN, A 6000 mm², I_min 2 × 10⁷ mm⁴, L_eff 5000 mm, curve b", "Synthetic"),
            ("Tension member", "N 1500 kN, A_gross 6000 mm², A_net 5000 mm², γ_M0 1.0, γ_M2 1.25", "Synthetic"),
            ("Combined member", "N 500 kN, M_y −100 kN·m, W_pl,y 5 × 10⁵ mm³, W_pl,z 2 × 10⁵ mm³, N_cr 5000 and 4000 kN", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[M] von Mises √(½[(σx − σy)² + (σy − σz)² + (σz − σx)²] + 3τ²); maximum shear (σ1 − σ3)/2. [B] Plate: σ_e = k π² E/(12(1 − ν²)) (t/b)², k = 4 for a/b ≥ 1; Johnson-Ostenfeld σ_cr = σ_e for σ_e ≤ f_y/2, else f_y(1 − f_y/(4σ_e)); shear k_τ = 5.34 + 4(b/a)² against τ_y = f_y/√3; utilization σ_x/(σ_cr/γ_M) + (τ/(τ_cr/γ_M))². Column: EN 1993-1-1 6.3.1.2, λ̄ = (L/i)/(π√(E/f_y)), Φ = ½[1 + α(λ̄ − 0.2) + λ̄²], χ = 1/(Φ + √(Φ² − λ̄²)), α = 0.34 for curve b. [C] Tension: min(A f_y/γ_M0, 0.9 A_net f_u/γ_M2); combined: N/(χ N_Rk) + |M_y|/M_y,Rk + |M_z|/M_z,Rk, a linear screening sum.</p>",
        "<p>[H1] √(½(150² + 50² + 100²) + 3 × 30²) = √20 200 = 142.127 MPa. Principal stresses in the x-y plane: 25 ± √(75² + 30²) = 105.777 and −55.777 MPa, σ3 = −55.777, so maximum shear 80.777 MPa.</p>"
        "<p>[H2] σ_e = 4π² × 210 000/(12 × 0.91) × (12/800)² = 170.820 MPa ≤ 177.5 MPa, so σ_cr = σ_e. k_τ = 5.34 + 4/9; τ_e = (k_τ/4) σ_e = 247.025 MPa; τ_y = 204.959 MPa; τ_cr = τ_y(1 − τ_y/(4τ_e)) = 162.445 MPa. Utilization 100 × 1.15/170.820 + (30 × 1.15/162.445)² = 0.673223 + 0.045105 = 0.718328.</p>"
        "<p>[H3] i = √(2 × 10⁷/6000) = 57.735 mm; λ̄ = 86.603/76.409 = 1.13341; Φ = ½[1 + 0.34(λ̄ − 0.2) + λ̄²] = 1.30098; χ = 0.51555; χ f_y = 183.019 MPa; utilization 10⁶/(6000 × 355 × χ) = 0.91065.</p>"
        "<p>[H4] N_pl = 2130 kN, N_u = 0.9 × 5000 × 510/1.25 = 1836 kN, so the net section governs; 1500/1836 = 0.81699.</p>"
        "<p>[H5] χ = 1 (both N_cr above N_Rk = 2130 kN); 500/2130 + 100/177.5 = 0.23474 + 0.56338 = 0.79812. Before F2 the moment term entered as −0.56338.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H5 at relative tolerance 1e-12 (1e-9 for the eigenvalue-based maximum shear). A negative control regenerates a consistent report with a wrong utilization and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Fixes F1 and F2 have their own tests [F], which fail on the reviewed revision.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>ColumnBucklingAnalyzer.reduction_factor</code> looked up the imperfection factor with a default of 0.34, so any unknown curve name, including a typo or the upper-case <code>\"B\"</code>, ran as curve b. It now raises <code>ValueError</code>; every caller in the repository passes a valid curve.</p>"
        "<p>F2 (corrected). <code>MemberCapacityChecker.check_combined_loading</code> added M/M_Rk with its sign, so a hogging moment subtracted from the axial ratio. With M_y = −200 kN·m the member above reported −0.89 and passed against the 1.0 limit; the magnitude gives 1.36 and a fail. No repository caller passes a negative moment, so no published value changes.</p>"
        f"<p>F3 (open). <code>PlateBucklingAnalyzer.check_plate_buckling</code> accepts <code>sigma_y</code> but has no biaxial interaction, so transverse stress does not enter the utilization: with σ_y = 0 and σ_y = 150 MPa the plate above gives the same utilization, 0.718328. Since {kit_issue(6815)} a nonzero σ_y is listed in <code>BucklingResult.not_evaluated</code> as <code>(\"sigma_y\",)</code>; the method documentation reads “Transverse stress (MPa); real and finite; not evaluated”, the CLI option <code>--sigma-y</code> reads “a nonzero value gives status NOT ESTABLISHED”, and the module README example marks <code>sigma_y=50</code> as “Transverse: not evaluated, see result.not_evaluated”. {kit_issue(6885)}, {kit_issue(6923)} and {kit_issue(6943)} carry the flag into the metal-loss, panel and grillage routes; the corrugated bulkhead route does not pass σ_y. Only the CLI reports such a plate as NOT ESTABLISHED. What each Python route does with a nonzero σ_y: (a) the plate result and the metal-loss plate results (<code>assess_plate_uniform_loss</code>, <code>assess_plate_local_loss</code>) set <code>passes</code> from σ_x and τ alone and list σ_y in <code>not_evaluated</code>; (b) in the panel result with <code>sigma_y_carried_by_girder=True</code> and in the grillage result, σ_y enters the stiffener-tripping mode and, for the grillage, the transverse-frame mode, but not the plate-field mode, so <code>passes</code> can be True while the plate field under σ_y is unchecked, and σ_y is listed in <code>not_evaluated</code>; (c) <code>check_panel</code> without the girder flag, and so <code>assess_panel_uniform_loss</code>, refuses a nonzero σ_y with <code>ValueError</code>. A caller that reads only <code>passes</code> must also read <code>not_evaluated</code>. The biaxial check itself is still missing; DNV-RP-C201 (October 2010) Sec. 6.5 Eq. (6.18) gives the interaction for σ_x, σ_y and τ. Tracked in issue {kit_issue(6739)}.</p>"
        f"<p>F4 (open). The combined check takes χ = min(N_cr/N_Rk, 1), not the EN 1993-1-1 curve, and sums ratios linearly without the k_yy and k_zz interaction factors of 6.3.3. It is a screening sum, not the code check. The result is labelled <code>EN 1993-1-1 (2005)</code>, and the module README lists “EC3 interaction checks”. For a pure axial 1500 kN on the same 6000 mm² S355 section with N_cr = 3000 kN, the check gives χ = 1 and utilization 0.704 (pass). The package's own 6.3.1.2 curve-b route gives λ̄ = 0.843, χ = 0.698 and utilization 1.009 (fail); curve b is assumed, because the curve depends on the section. Tracked in issue {kit_issue(6740)}.</p>"
        "<p>NOT_EVALUATED: DNV-RP-C201 clause conformance of the plate route (the coded form is a Johnson-Ostenfeld knockdown, not the RP's effective-width method), EN 1993-1-1 6.3.3 interaction, the legacy package and physical validation.</p>",
        "<p>F3 should be resolved first: the not-evaluated status for σ_y ≠ 0 that the code now reports should be replaced by the biaxial interaction of DNV-RP-C201 Sec. 6.5 Eq. (6.18), and the panel, grillage and metal-loss callers then use it. The combined check should then gain the 6.3.3 interaction factors (F4).</p>",
        f"<ul><li>[M] {kit.source_link(PACKAGE + '/models.py')}: stress state and materials.</li>"
        f"<li>[B] {kit.source_link(PACKAGE + '/buckling.py')}: plate and column buckling; EN 1993-1-1:2005, 6.3.1.2 and Table 6.1 (imperfection factors).</li>"
        f"<li>[W] {kit.source_link(PACKAGE + '/girder_web_frame.py')}: shear-buckling coefficient k_τ.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/capacity.py')}: tension and combined member checks; EN 1993-1-1:2005, 6.2.3.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/README.md')}: module overview.</li>"
        f"<li>[F] {kit.source_link('tests/structural/structural_analysis/test_review_fixes_3311.py')}: tests of fixes F1 and F2.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>"
        "<p>Clause and value check (revision B). EN 1993-1-1:2005: Table 6.1 imperfection factors 0.13, 0.21, 0.34, 0.49 and 0.76 for curves a0, a, b, c and d; 6.3.1.2 Eq. (6.49) for Φ and χ, with χ ≤ 1; 6.2.3 Eqs. (6.6) and (6.7) for N_pl,Rd = A f_y/γ_M0 and N_u,Rd = 0.9 A_net f_u/γ_M2; recommended γ_M0 = 1.00 and γ_M2 = 1.25 (6.1, Note 2B); interaction factors in 6.3.3, Eqs. (6.61) and (6.62). These agree with the code and with published secondary sources, but the official CEN text was not inspected, so each clause number and value is <em>assumed</em>. DNV-RP-C201 was checked against the official PDF (<a href=\"https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-C201.pdf\">DNV-RP-C201, October 2010</a>): the edition is dated October 2010, as labelled in <code>codes.py</code>, and Sec. 2 Safety format says “use a material factor γM = 1.15” when the RP is used with a working stress format. The 2022 edition of EN 1993-1-1 was not reviewed.</p>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
