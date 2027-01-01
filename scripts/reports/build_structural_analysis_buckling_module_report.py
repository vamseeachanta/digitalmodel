# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/structural_analysis module report (#3311) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
import json
from numbers import Integral
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/structural_analysis"
ISSUES = "https://github.com/vamseeachanta/digitalmodel/issues/"


def kit_issue(number):
    """Link a repository issue or pull request by its positive integer number."""
    if isinstance(number, bool) or not isinstance(number, Integral) or number <= 0:
        raise ValueError(f"issue number must be a positive integer, got {number!r}")
    number = int(number)
    return f'<a href="{ISSUES}{number}">#{number}</a>'


SPEC = kit.ReportSpec(
    slug="structural_analysis_buckling",
    title="Structural analysis buckling and capacity module analysis",
    subtitle="Von Mises stress, plate and column buckling, tension and combined member checks",
    package=PACKAGE,
    reviewed_revision="f111c88ff43854375d85d69f7d08af7db62451ee",
    builder="scripts/reports/build_structural_analysis_buckling_module_report.py",
    report_test="tests/reporting/test_structural_analysis_buckling_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "models", "buckling", "capacity", "girder_web_frame", "stress_calculator",
              "cli", "panel_buckling", "grillage_buckling", "plate_metal_loss_ffs", "corrugated_bulkhead")]
            + ["src/digitalmodel/codes.py", f"{PACKAGE}/README.md",
               "tests/structural/structural_analysis/test_review_fixes_3311.py"],
    changes=[{"revision": "A", "date": "2026-12-22", "change":
              "Initial module report for #3311: API inventory, a synthetic S355 stress point, plate, "
              "column, tension member and combined check worked by hand, fixes F1 (unknown EC3 "
              "curve refused) and F2 (hogging moment no longer reduces utilization), open F3 and F4."},
             {"revision": "B", "date": "2026-12-24", "change":
              "#6564: the combined check result is labelled a simplified screen, not EN 1993-1-1 "
              "6.3.1.2 and 6.3.3, and it refuses NaN, infinite and non-positive section and "
              "buckling inputs. Behaviour change since revision A (#6927, closes #6926): tension "
              "(N < 0) is refused with ValueError, where it used to drop the axial term and could "
              "pass; N = 0 is pure bending. No computed value changes for N ≥ 0."},
             {"revision": "C", "date": "2026-12-25", "change":
              "#6740: the combined check takes optional buckling_curve_y and buckling_curve_z. "
              "With both, χ = min(χ_y, χ_z) from the EN 1993-1-1 6.3.1.2 curves and the result "
              "carries COMBINED_CURVE_REFERENCE (chi per clause 6.3.1.2, linear sum, not the "
              "clause 6.3.3 interaction). Without them the Euler-ratio screen and its values are unchanged. "
              "F4 is partly closed: the linear sum and the 6.3.3 factors stay open."},
             {"revision": "D", "date": "2026-12-25", "change":
              "#6740: with both curves and interaction=\"annex_b\", the combined check applies "
              "EN 1993-1-1 6.3.3 Eqs. 6.61 and 6.62 with Annex B Table B.1 factors (class 1 and 2, "
              "chi_LT = 1), retains the axial buckling check even if an interaction term is negative, "
              "checks the 6.2.1(7) cross-section sum with gamma_m0 (default 1.0), "
              "and reports the highest utilization with COMBINED_INTERACTION_REFERENCE. The default and curve-only routes and "
              "their values are unchanged, and the annex_b options are refused on them. F4 is "
              "closed on the annex_b route for members not susceptible to torsional deformation; "
              "chi_LT stays open."},
             {"revision": "E", "date": "2026-12-26", "change":
              "F3 (#6739) identifies which modes use transverse stress and which leave it unchecked "
              "(#6815, #6885, #6923, #6943). F4 (#6740) compares the default and curve-based axial "
              "results after revision D. Section 10 records the source checks and their limits. "
              "The worked results are unchanged."},
             {"revision": "F", "date": "2026-12-27", "change":
              "The plate check refuses tension and solves for the proportional load factor. "
              "Panel, grillage, local loss and section checks now include governing limits "
              "and reject invalid loads and dimensions. Beta = 1 for a stiffener spacing that "
              "exceeds the plate span is marked assumed. The worked utilisations are unchanged."}],
    readme_intro=("inventories the stress, buckling and capacity API of\n"
                  "`src/digitalmodel/structural/structural_analysis` (the `structural/analysis`\n"
                  "wall-thickness report is in `../structural_analysis/`), works a synthetic S355\n"
                  "plate, column and member against hand calculations and records fixes F1 and F2\n"
                  "and the limits of F3 (#6739) and F4 (#6740), including the optional Annex B interaction. Clause conformance is `NOT_EVALUATED`.\n"
                  "The manifest records the reviewed baseline under `reviewed_sources`, the files used\n"
                  "for revision F under `sources` and their differences under `changed_since_review`."),
)

# Keep the reviewed bytes independent of the checkout used for revision F.
REVIEWED_SOURCES = {
    "src/digitalmodel/codes.py": "f490bcfa2da04acb09d78b32faab3193e1dde0aa02bb41cc0d2e5cb0fa062391",
    "src/digitalmodel/structural/structural_analysis/README.md": "176f0c812b3dc6b2446ebfa12c4528ae421a3d371b0cf9ab00787f205c524f79",
    "src/digitalmodel/structural/structural_analysis/__init__.py": "ef3283fb44c2309252a92df3d7c935804d38eb1d0134b1bf16e9382b14b209c5",
    "src/digitalmodel/structural/structural_analysis/buckling.py": "b429109ed11db6e258c70cf896bff7ed5a81b01aa91d2b754a71a7ec81a957af",
    "src/digitalmodel/structural/structural_analysis/capacity.py": "4b8a83b1c97612678454b9bc9547d1bfd28dd0651890852cdac055cf21f020bf",
    "src/digitalmodel/structural/structural_analysis/cli.py": "6811e277115317ae3623550eec7d8523f050d9b4b0f73cbeb3198931509009e3",
    "src/digitalmodel/structural/structural_analysis/corrugated_bulkhead.py": "605a84864e02ebdf0c2fdffc56d41462e281ef0aa1182830093f849896f81a7a",
    "src/digitalmodel/structural/structural_analysis/girder_web_frame.py": "7bdbfdf5a0f16b535edfe76d02f61ed7486fd7b8be38bf525eb18a0f12df8384",
    "src/digitalmodel/structural/structural_analysis/grillage_buckling.py": "62280c3226cd8641aaf1ed61d5111d7594908b9db282b65680e5ac1386c0fbb1",
    "src/digitalmodel/structural/structural_analysis/models.py": "dfa3fa77d66a7e5bc6cbb0f560245cfc432a17b22458ce03413f79ebb4cae1c4",
    "src/digitalmodel/structural/structural_analysis/panel_buckling.py": "5d58f617c41658307fb3da50233932128bdae1f46e6826cea0e434f10514d5a2",
    "src/digitalmodel/structural/structural_analysis/plate_metal_loss_ffs.py": "20d3286c773ed735b955359295122f2ff18dfbf5cb1a58bcdaa435c322065062",
    "src/digitalmodel/structural/structural_analysis/stress_calculator.py": "cad9d53af1e983598fe4af8fde55819f1167a8b7829c11b100c8ce9d789b5fbb",
    "tests/structural/structural_analysis/test_review_fixes_3311.py": "fd2d08bcf9094f37d47dabc8cc9fc1d984eb87c696ff206408c7993e4514e37a"
}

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
    """Render a net-section result dict with finite positive worked magnitudes."""
    from digitalmodel.common.validate import positive

    if not isinstance(data, dict):
        raise ValueError("expected a dictionary of worked results")
    data = data.copy()
    for key in ("von_mises_MPa", "max_shear_MPa", "plate_elastic_MPa", "plate_critical_MPa",
                "plate_utilization", "column_design_stress_MPa", "column_utilization",
                "tension_capacity_N", "tension_utilization", "combined_utilization"):
        try:
            data[key] = positive(key, data.get(key))
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    mode = data.get("tension_governing")
    if not isinstance(mode, str) or mode != "net_section":
        raise ValueError("tension_governing must match the worked net section check")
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
        f"<p>The stress, buckling and capacity functions of <code>structural/structural_analysis</code> reproduce independent hand values for a synthetic S355 case: von Mises {data['von_mises_MPa']:.3f} MPa [H1], plate utilization {data['plate_utilization']:.4f} [H2], column utilization {data['column_utilization']:.4f} on EC3 curve b [H3], tension utilization {data['tension_utilization']:.4f} governed by the net section [H4] and combined utilization {data['combined_utilization']:.4f} under a hogging moment [H5]. Fix F1: an unknown EC3 buckling curve used curve b; it is now refused. Fix F2: a negative moment reduced the combined utilization, so a member at 1.36 reported −0.89 and passed. Section 8 covers F3 (transverse plate stress, {kit_issue(6739)}) and F4 (combined loading, {kit_issue(6740)}). Revision D adds the optional Annex B interaction for members with χ_LT = 1. The worked example uses the default screen. Clause conformance is NOT_EVALUATED.</p>",
        f"<p>Reviewed baseline for revision E is <code>{SPEC.reviewed_revision}</code>. Revision F uses the current files recorded in the manifest. The package supplies point stress, plate buckling to a DNV-RP-C201 style Johnson-Ostenfeld form, EN 1993-1-1 column buckling and member checks, and the panel, grillage, girder and bulkhead routes built on them. This report checks the three base modules below; the other routes have their own tests. The <code>structural/analysis</code> wall-thickness report is a different package (<a href=\"../structural_analysis/index.html\">wall-thickness report</a>).</p>{inventory}"
        "<p>Keyword-only arguments for <code>check_combined_loading</code> are "
        "<code>buckling_curve_y</code>, <code>buckling_curve_z</code>, <code>interaction</code>, "
        "<code>section</code>, <code>C_my</code>, <code>C_mz</code> and <code>gamma_m0</code>.</p>",
        "<p>All inputs are synthetic; S355 is the package material constant.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Material", "S355: f_y 355 MPa, f_u 510 MPa, E 210 000 MPa, ν 0.3", "[M] package constant"),
            ("Stress point", "σ_x 100, σ_y −50, τ_xy 30 MPa", "Synthetic"),
            ("Plate", "a 2400 mm, b 800 mm, t 12.000 mm; σ_x 100 MPa, τ 30 MPa, γ_M 1.15", "Synthetic"),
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
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H5 at relative tolerance 1e-12 (1e-9 for the eigenvalue-based maximum shear). A negative control regenerates a consistent report with a wrong utilization and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Fixes F1 and F2 have their own tests [F], which reproduce the original faults if the fixes are reverted.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>ColumnBucklingAnalyzer.reduction_factor</code> looked up the imperfection factor with a default of 0.34, so any unknown curve name, including a typo or the upper-case <code>\"B\"</code>, ran as curve b. It now raises <code>ValueError</code>; every caller in the repository passes a valid curve.</p>"
        "<p>F2 (corrected). <code>MemberCapacityChecker.check_combined_loading</code> added M/M_Rk with its sign, so a hogging moment subtracted from the axial ratio. With M_y = −200 kN·m the member above reported −0.89 and passed against the 1.0 limit; the magnitude gives 1.36 and a fail.</p>"
        f"<p>F3 (open). <code>PlateBucklingAnalyzer.check_plate_buckling</code> accepts "
        "<code>sigma_y</code> but omits the biaxial interaction. At σ_y = 0 and 150 MPa, "
        f"the plate above gives the same utilization, {data['plate_utilization']:.6f}. "
        f"Since {kit_issue(6815)} the result lists a nonzero σ_y in "
        '<code>BucklingResult.not_evaluated</code> as <code>("sigma_y",)</code>. '
        "The method documents it as “Transverse stress (MPa); real and finite; not evaluated”. "
        "The CLI option <code>--sigma-y</code> says “a nonzero value gives status NOT ESTABLISHED”. "
        "The README marks <code>sigma_y=50</code> as “Transverse: not evaluated, see result.not_evaluated”. "
        "Only the CLI reports such a plate as NOT ESTABLISHED. Callers should check both "
        "<code>passes</code> and <code>not_evaluated</code>.</p>"
        f"<p>The plate and metal-loss plate checks ({kit_issue(6885)}, <code>assess_plate_uniform_loss</code>, "
        "<code>assess_plate_local_loss</code>) set <code>passes</code> from σ_x and τ alone. "
        "They flag a nonzero σ_y. The corrugated bulkhead route supplies no σ_y.</p>"
        f"<p>In the panel with <code>sigma_y_carried_by_girder=True</code> ({kit_issue(6923)}) "
        f"and in the grillage ({kit_issue(6943)}), σ_y enters the stiffener-tripping mode. "
        "It also loads the grillage transverse-frame mode. The plate-field mode omits σ_y in both routes. "
        "A result can therefore have <code>passes=True</code> with σ_y in <code>not_evaluated</code>. "
        "Without the flag, <code>check_panel</code> and consequently <code>assess_panel_uniform_loss</code> "
        "raise <code>ValueError</code> for nonzero σ_y. DNV-RP-C201 (October 2010) Sec. 6.5 Eq. (6.18) "
        f"covers the missing interaction of σ_x, σ_y and τ ({kit_issue(6739)}).</p>"
        "<p>F4 (closed on the annex_b route; χ_LT open). By default the combined check takes χ = min(N_cr/N_Rk, 1), not the EN 1993-1-1 curve. With the linear screen, a caller who gives both <code>buckling_curve_y</code> and <code>buckling_curve_z</code> gets χ = min(χ_y, χ_z) from the 6.3.1.2 curves, with λ̄ = √(N_Rk/N_cr) per axis and the label \"Screen after EN 1993-1-1 (2005): chi per clause 6.3.1.2, linear sum, not the clause 6.3.3 interaction\"; giving only one curve, or an unknown one, is refused. The default route and the worked example above are unchanged. Without <code>interaction=\"annex_b\"</code> the check sums ratios linearly without the k_yy and k_zz interaction factors of 6.3.3. With it and both curves, the check evaluates 6.3.3 Eqs. 6.61 and 6.62 with the Annex B Table B.1 factors for class 1 and 2 members not susceptible to torsional deformation (χ_LT = 1), C_my and C_mz given by the caller in [0.4, 1.0], and the label \"EN 1993-1-1 (2005): chi per clause 6.3.1.2, clause 6.3.3 Eqs. 6.61 and 6.62 with Annex B Table B.1 factors (chi_LT = 1, class 1 and 2), and the clause 6.2.1(7) linear cross-section sum\". The cross-section sum N/N_pl,Rd + |M_y|/M_pl,y,Rd + |M_z|/M_pl,z,Rd, with resistances divided by γ_M0 (default 1.0), is in <code>details[\"cross_section_6_2\"]</code>. The highest utilization governs across the two equations, the cross-section sum and axial buckling. The <code>axial_buckling</code> mode prevents a negative interaction term from masking axial overload. With C_my = 0.4 and N = 0, Eq. 6.61 alone gives 0.96 for a moment of 2.4 M_pl,y, and the cross-section sum gives 2.4 and a fail. Shear is not an input. Outside annex_b, a section, C_my, C_mz or γ_M0 other than its default is refused. The published Metku implementation (revision 7a36ba04, en1993_1_1.py) agrees on the buckling curves and Table B.1 factors at γ_M1 = 1. Clause conformance is not established because the standard was unavailable for comparison. The default route is a screening sum, not the code check; since #6564 its result carries the label \"Simplified screen after EN 1993-1-1 (2005); not clauses 6.3.1.2 and 6.3.3\" in place of the bare EC3 label. It refuses a NaN or infinite N, M_y or M_z and a zero, negative, NaN or infinite area, W_pl, N_cr or γ_M1 with <code>ValueError</code>; before, a NaN axial force or section modulus dropped its term and passed. Since #6927 (closing #6926) it also refuses tension: N < 0 raises <code>ValueError</code>, where before N ≤ 0 set the axial term to zero and a tension load of any size could pass. N = 0 is pure bending. Tension members go to <code>check_tension_member</code>, which takes tension as a positive force.</p>"
        f"<p>F4 axial comparison ({kit_issue(6740)}). Apply 1500 kN in compression with zero moments "
        "to the same 6000 mm² S355 section. Take N_cr = 3000 kN on each axis and γ_M1 = 1. "
        "Against the limit of 1.0 the default screen gives χ = 1 and utilization 0.704 (pass). "
        "Assuming curve b on both axes gives λ̄ = 0.843, χ = 0.698 and utilization 1.009 (fail) "
        "for both the curve-only and Annex B routes. The section determines the actual curves.</p>"
        "<p>NOT_EVALUATED: DNV-RP-C201 clause conformance of the plate route (the coded form is a Johnson-Ostenfeld knockdown, not the RP's effective-width method), EN 1993-1-1 6.3.3 interaction on the default and curve-only routes, χ_LT (lateral-torsional buckling), the legacy package and physical validation.</p>",
        "<p>For F3, the plate, panel, grillage and metal-loss routes should retain the warning until "
        "the biaxial interaction of DNV-RP-C201 Sec. 6.5 Eq. (6.18) is implemented and verified. "
        "For F4, the optional Annex B route assumes χ_LT = 1. Lateral-torsional buckling remains open.</p>",
        f"<ul><li>[M] {kit.source_link(PACKAGE + '/models.py')}: stress state and materials.</li>"
        f"<li>[B] {kit.source_link(PACKAGE + '/buckling.py')}: plate and column buckling; EN 1993-1-1:2005, 6.3.1.2 and Table 6.1 (imperfection factors).</li>"
        f"<li>[W] {kit.source_link(PACKAGE + '/girder_web_frame.py')}: shear-buckling coefficient k_τ.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/capacity.py')}: tension check, EN 1993-1-1:2005, 6.2.3; combined check, a simplified screen: by default not 6.3.1.2 or 6.3.3; with buckling curves given (#6740), χ per 6.3.1.2 and still a linear sum, not 6.3.3; with interaction=\"annex_b\" as well, 6.3.3 Eqs. 6.61 and 6.62 with Annex B factors (χ_LT = 1) and the 6.2.1(7) cross-section sum.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/README.md')}: module overview.</li>"
        f"<li>[F] {kit.source_link('tests/structural/structural_analysis/test_review_fixes_3311.py')}: tests of fixes F1 and F2.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>"
        '<p>EN 1993-1-1:2005. The published <a href="https://github.com/kuisidu/metku/blob/7a36ba04b669e540aaf6b34ed7a60066db7ba38c/metku/eurocodes/en1993/en1993_1_1.py">Metku implementation</a> '
        "agrees on Table 6.1 factors 0.13, 0.21, 0.34, 0.49 and 0.76 for a0, a, b, c and d, "
        "the 6.3.1.2 reduction (6.49) with χ ≤ 1, the 6.2.3 resistances (6.6) and (6.7) in H4 "
        "and the Annex B factors for 6.3.3 (6.61) and (6.62). Its "
        '<a href="https://github.com/kuisidu/metku/blob/7a36ba04b669e540aaf6b34ed7a60066db7ba38c/metku/eurocodes/en1993/constants.py">constants</a> '
        "give γ_M0 = γ_M1 = 1.00 and γ_M2 = 1.25. Clause numbers and values including 6.1 Note 2B "
        "remain assumed. Conformance is not established because the CEN text was unavailable. "
        "The 2022 edition was outside this review.</p>"
        '<p>The original review of <a href="https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-C201.pdf">DNV-RP-C201, October 2010</a> '
        "identified γ_M = 1.15 in Sec. 2 for the working stress format. The published "
        '<a href="https://github.com/audunarn/ANYbuckling/blob/ee6982f5572b277759e9837d7aebe63fe77fda94/docs/review/checks/verify_c201_plates.py">ANYbuckling verification</a> '
        "uses this edition and factor. Its "
        '<a href="https://github.com/audunarn/ANYbuckling/blob/ee6982f5572b277759e9837d7aebe63fe77fda94/src/anybuckling/prescriptive/plates.py">plate implementation</a> '
        "includes both normal stresses and shear in Sec. 6.5 (6.18). Independent confirmation of "
        "the Sec. 2 conditions is not established because the PDF was unavailable for the second review.</p>",
    ]


def build(scratch, output_dir):
    """Build from directory paths for external scratch space and report output."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    manifest["reviewed_sources"] = REVIEWED_SOURCES
    manifest["changed_since_review"] = sorted(
        name for name, digest in REVIEWED_SOURCES.items() if manifest["sources"][name] != digest
    )
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
