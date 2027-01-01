# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hydrodynamics/capytaine module report (#3316) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions that need no BEM solve run here; Capytaine itself
is not imported, and native BEM results are NOT_EVALUATED.
"""
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/hydrodynamics/capytaine"
MODULES = ("__init__", "models", "mesh_adapter", "lid", "solver", "rao", "results",
           "mean_drift", "screening", "screening_io", "cylinder_benchmark",
           "cylinder_benchmark_report")
SPEC = kit.ReportSpec(
    slug="capytaine",
    title="Capytaine module analysis",
    subtitle="Open-source BEM wrapper: API inventory, coupled RAO solve, natural period, screening helpers",
    package=PACKAGE,
    reviewed_revision="ba85b4ddf9061487e6171899ac099076a17f5086",
    builder="scripts/reports/build_capytaine_module_report.py",
    report_test="tests/reporting/test_capytaine_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in MODULES]
            + [f"{PACKAGE}/manifest.yaml", f"{PACKAGE}/docs/agent-pack.md"],
    changes=[{"revision": "A", "date": "2026-12-24", "change":
              "Initial module report for #3316: API inventory, single-DOF and coupled "
              "surge-pitch RAO, rigid-body mass transfer, natural-period iteration and "
              "screening helpers checked by hand; documentation faults F1 to F3 filed as "
              "#6741, band-edge defect F4 filed as #6742; native BEM results NOT_EVALUATED."},
             {"revision": "B", "date": "2026-12-24", "change":
              "Rebuilt against main after #6702 changed screening.py (reviewed revision "
              "db144cf7); OpenStax eq. 10.20 and 15.10 confirmed; c = K/4π² unit and the "
              "coupled-case load wording corrected. No computed value changed."},
             {"revision": "C", "date": "2026-12-25", "change":
              "Rebuilt against main after #6845 fixed F4 in drag_band_flags (#6742 closed; "
              "reviewed revision d884cd63). The 6 s band edges 4.8 s and 7.2 s are now "
              "flagged; no other computed value changed."},
             {"revision": "D", "date": "2026-12-26", "change":
              "Distinguish four band edges from two centres and pair flags by natural period "
              "after JSON reload. Correct property access and check tolerances. Reject malformed "
              "synthetic inputs and invalid results. Computed values are unchanged."},
             {"revision": "E", "date": "2026-12-30", "change":
              "Reviewed revision rebound from the pre-squash branch commit 8d7cb738, which "
              "is not a commit of main, to its squash commit ba85b4dd on main (#9588). "
              "All 17 bound sources have the same bytes at both commits; no computed "
              "value changed."},
             {"revision": "F", "date": "2027-01-01", "change":
              "Correct the knowledge pack's mesh loader description and the checks cited "
              "for damping, lid elevation and table headings. Computed results are unchanged."},
             {"revision": "G", "date": "2027-01-01", "change":
              "Record source changes since review for motion units, "
              "coefficient ordering, lid area, wave inputs and screening checks. "
              "The worked cases retain their previous values."},
             {"revision": "H", "date": "2027-01-01", "change":
              "Wave validation checks for masked observations before converting "
              "periods, angular frequencies or headings. The worked results are unchanged."}],
    readme_intro=("inventories the public API of\n"
                  "`src/digitalmodel/hydrodynamics/capytaine`, checks the manual RAO solve,\n"
                  "rigid-body mass transfer, natural-period iteration and screening helpers\n"
                  "against hand calculations, and records findings F1 to F5. All inputs are\n"
                  "synthetic; native Capytaine BEM results are `NOT_EVALUATED`."),
)

HEAVE = {"mass_kg": 1.0e6, "added_mass_kg": 2.0e5, "damping_N_s_m": 5.0e4,
         "stiffness_N_m": 1.2e6, "excitation_N_m": 1.0e6, "omegas_rad_s": [0.5, 1.0]}
RIGID = {"mass_kg": 1.0e6, "cog_m": [0.0, 0.0, -2.0], "inertia_kg_m2": [1.0e8, 2.0e8, 2.0e8]}
COUPLED = {"omega_rad_s": 0.6, "added_mass": [1.0e5, 2.0e7], "damping": [1.0e4, 1.0e6],
           "stiffness": [1.0e5, 5.0e8], "excitation": [[1.0e5, 0.0], [0.0, 1.0e6]]}
NATURAL = {"periods_s": [4.0, 10.0, 13], "added_mass_kg": [1.0e5, 2.0e4],
           "mass_kg": 1.0e6, "stiffness_N_m": 1.2e6}
BAND = {"natural_s": [6.0, 10.0], "periods_s": [[4.8, 7.2, 6.0], [8.0, 12.0, 10.0]]}
INPUTS = {"heave": HEAVE, "rigid_body": RIGID, "coupled_surge_pitch": COUPLED,
          "natural_period": NATURAL, "drag_band": BAND,
          "period_range": {"t_min_s": 5.0, "t_max_s": 20.0}}


def _bem(omegas, added, damping, excitation, dofs):
    """A BEMResult carrying only the arrays compute_rao_manual reads."""
    import numpy as np
    from digitalmodel.common.validate import finite_values
    from digitalmodel.hydrodynamics.capytaine import BEMResult

    omegas = finite_values("omegas", omegas)
    if omegas.ndim != 1 or not omegas.size or np.any(omegas <= 0):
        raise ValueError("omegas must be a nonempty positive vector")
    with np.errstate(over="ignore", under="ignore"):
        periods = 2.0 * np.pi / omegas
        squared = omegas**2
        if not np.isfinite(periods).all() or not np.isfinite(squared).all() or np.any(squared == 0):
            raise ValueError("omegas give an unrepresentable period or squared frequency")
    if dofs not in (["Heave"], ["Surge", "Pitch"]):
        raise ValueError("Unexpected DOFs for the synthetic cases")
    n, d = omegas.size, len(dofs)
    added = finite_values("added mass", added)
    damping = finite_values("damping", damping)
    excitation = finite_values("real excitation", excitation)
    if added.shape != (n, d, d) or damping.shape != added.shape or excitation.shape != (n, 1, d):
        raise ValueError("Synthetic arrays must match the frequencies, single heading and DOFs")
    if np.any(np.diagonal(damping, axis1=1, axis2=2) < 0):
        raise ValueError("Diagonal radiation damping must be nonnegative")
    return BEMResult(omegas=omegas, periods=periods, headings=np.array([0.0]),
                     dof_names=dofs, added_mass=added, radiation_damping=damping,
                     excitation_force=excitation.astype(complex))


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    if scratch == "":
        raise ValueError("Specify a scratch directory")
    kit.check_scratch(scratch)
    import numpy as np
    from digitalmodel.hydrodynamics.capytaine import WaveConditions, compute_rao_manual
    from digitalmodel.hydrodynamics.capytaine.mean_drift import default_kochin_theta
    from digitalmodel.hydrodynamics.capytaine.screening import (
        drag_band_flags, natural_period, rigid_body_mass_matrix,
    )

    h = HEAVE
    n = len(h["omegas_rad_s"])
    heave = compute_rao_manual(
        _bem(h["omegas_rad_s"], np.full((n, 1, 1), h["added_mass_kg"]),
             np.full((n, 1, 1), h["damping_N_s_m"]), np.full((n, 1, 1), h["excitation_N_m"]),
             ["Heave"]),
        np.array([[h["mass_kg"]]]), np.array([[h["stiffness_N_m"]]]))
    refused = ""
    try:
        compute_rao_manual(_bem([1.0], [[[h["added_mass_kg"]]]], [[[0.0]]],
                                [[[h["excitation_N_m"]]]], ["Heave"]),
                           np.array([[h["mass_kg"]]]), np.array([[h["stiffness_N_m"]]]))
    except ValueError as exc:
        refused = str(exc).split(";")[0]

    rigid = rigid_body_mass_matrix(RIGID["mass_kg"], np.array(RIGID["cog_m"]),
                                   np.diag(RIGID["inertia_kg_m2"]))
    pick = [0, 4]  # surge, pitch
    mass2 = rigid[np.ix_(pick, pick)]
    c = COUPLED
    coupled = {}
    for label, excitation in zip(("surge_only", "pitch_only"), c["excitation"]):
        rao = compute_rao_manual(
            _bem([c["omega_rad_s"]], [np.diag(c["added_mass"])], [np.diag(c["damping"])],
                 [[excitation]], ["Surge", "Pitch"]),
            mass2, np.diag(c["stiffness"]))
        coupled[label] = {"surge_re": rao.rao[0, 0, 0].real, "surge_im": rao.rao[0, 0, 0].imag,
                          "pitch_re": rao.rao[0, 0, 1].real, "pitch_im": rao.rao[0, 0, 1].imag}
    # Diagonal-only division ignores the M15 coupling (the pre-#2147 shape of error).
    w = c["omega_rad_s"]
    z11 = -w**2 * (mass2[0, 0] + c["added_mass"][0]) - 1j * w * c["damping"][0] + c["stiffness"][0]
    diagonal_surge = abs(c["excitation"][0][0] / z11)

    nat = NATURAL
    periods = np.linspace(*nat["periods_s"])
    added = nat["added_mass_kg"][0] + nat["added_mass_kg"][1] * periods
    t_n = natural_period(periods, added, nat["mass_kg"], nat["stiffness_N_m"])

    bands = {f"{tn:g}": [bool(f) for f in drag_band_flags(np.array(ps), [tn])]
             for tn, ps in zip(BAND["natural_s"], BAND["periods_s"])}
    waves = WaveConditions.from_period_range(INPUTS["period_range"]["t_min_s"],
                                             INPUTS["period_range"]["t_max_s"])
    theta = default_kochin_theta()
    return kit.canonical({
        "inputs": INPUTS,
        "heave_rao": {f"{om:g}": {"amplitude_m_m": float(heave.rao_amplitude[i, 0, 0]),
                                  "phase_deg": float(heave.rao_phase[i, 0, 0])}
                      for i, om in enumerate(h["omegas_rad_s"])},
        "undamped_resonance_refused": refused,
        "rigid_mass": {"M11_kg": float(rigid[0, 0]), "M15_kg_m": float(rigid[0, 4]),
                       "M24_kg_m": float(rigid[1, 3]), "M44_kg_m2": float(rigid[3, 3]),
                       "M55_kg_m2": float(rigid[4, 4]), "M66_kg_m2": float(rigid[5, 5])},
        "coupled_rao": coupled,
        "coupled_surge_amplitude_m_m": float(np.hypot(coupled["surge_only"]["surge_re"],
                                                      coupled["surge_only"]["surge_im"])),
        "diagonal_only_surge_amplitude_m_m": float(diagonal_surge),
        "natural_period_s": t_n,
        "drag_band_flags": bands,
        "period_range": {"n": int(waves.periods.size), "omega_first_rad_s": float(waves.omega_array[0]),
                         "rho_kg_m3": float(waves.rho), "g_m_s2": float(waves.g)},
        "kochin_theta": {"n": int(theta.size), "first_rad": float(theta[0]), "last_rad": float(theta[-1])},
    })


def sections(data):
    """The ten section bodies."""
    from digitalmodel.common.validate import non_negative

    data = kit.canonical(data)
    hv, rm = data["heave_rao"], data["rigid_mass"]
    for result in hv.values():
        non_negative("heave amplitude", result["amplitude_m_m"])
    for field in ("coupled_surge_amplitude_m_m", "diagonal_only_surge_amplitude_m_m"):
        non_negative(field, data[field])

    band = data["inputs"]["drag_band"]
    band_rows = []
    for tn, periods in zip(band["natural_s"], band["periods_s"], strict=True):
        flags = data["drag_band_flags"][f"{tn:g}"]
        if len(flags) != len(periods) or not all(isinstance(flag, bool) for flag in flags):
            raise ValueError("Expected one boolean flag per period")
        band_rows.append((f"{tn:g}", ", ".join(f"{p:g}" for p in periods),
                          ", ".join("yes" if flag else "no" for flag in flags)))
    pr, kt = data["period_range"], data["kochin_theta"]
    numbers = kit.number_rows([
        ("Heave RAO amplitude, ω = 0.5 rad/s", f'{hv["0.5"]["amplitude_m_m"]:.6f}', "m/m", "[R, H1]"),
        ("Heave RAO phase, ω = 0.5 rad/s", f'{hv["0.5"]["phase_deg"]:.4f}', "deg", "[R, H1]"),
        ("Heave RAO amplitude at resonance, ω = 1.0 rad/s", f'{hv["1"]["amplitude_m_m"]:.6f}', "m/m", "[R, H1]"),
        ("Heave RAO phase at resonance", f'{hv["1"]["phase_deg"]:.4f}', "deg", "[R, H1]"),
        ("M15 (surge-pitch), z_G = −2 m", f'{rm["M15_kg_m"]:.4e}', "kg·m", "[S, H2]"),
        ("M24 (sway-roll)", f'{rm["M24_kg_m"]:.4e}', "kg·m", "[S, H2]"),
        ("M44 = I_xx + m z_G²", f'{rm["M44_kg_m2"]:.4e}', "kg·m²", "[S, H2]"),
        ("M55 = I_yy + m z_G²", f'{rm["M55_kg_m2"]:.4e}', "kg·m²", "[S, H2]"),
        ("Coupled surge RAO amplitude, ω = 0.6 rad/s", f'{data["coupled_surge_amplitude_m_m"]:.6f}', "m/m", "[R, H3]"),
        ("Surge amplitude if M15 is ignored", f'{data["diagonal_only_surge_amplitude_m_m"]:.6f}', "m/m", "[H3]"),
        ("Natural period, A(T) = 1e5 + 2e4 T", f'{data["natural_period_s"]:.6f}', "s", "[S, H4]"),
        ("from_period_range default sample count", pr["n"], "—", "[M, H5]"),
        ("First ω of 5–20 s grid", f'{pr["omega_first_rad_s"]:.6f}', "rad/s", "[M, H5]"),
        ("Default density ρ", f'{pr["rho_kg_m3"]:.1f}', "kg/m³", "[M]"),
        ("Default gravity g", f'{pr["g_m_s2"]:.2f}', "m/s²", "[M]"),
        ("default_kochin_theta count, first, last", f'{kt["n"]}, {kt["first_rad"]:.1f}, {kt["last_rad"]:.6f}', "—, rad, rad", "[D, H5]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("models", "configuration dataclasses: periods s or ω rad/s, headings rad (range constructors take degrees), depth m (inf deep), ρ kg/m³, g m/s²"),
        ("mesh_adapter", "BodyConfig → Capytaine FloatingBody (needs Capytaine ≥ 3)"),
        ("lid", "immersed mesh, lid z m, radius m → interior lid mesh"),
        ("solver", "body, waves, solver settings → BEMResult (A kg…, B N·s/m…, F N/m…), via Capytaine"),
        ("rao", "BEMResult [+ M, K, B_ext] → complex RAO, magnitude, phase deg"),
        ("results", "BEMResult → NetCDF, Markdown tables, Plotly figures"),
        ("mean_drift", "solved CapytaineSolver → mean drift N/m², N·m/m² (needs Capytaine ≥ 3.1)"),
        ("screening", "mass kg, CoG m, inertia kg·m² → 6×6 mass; periods s → natural period s, band flags"),
        ("screening_io", "held reference workbook data → SI arrays, DiffractionResults"),
        ("cylinder_benchmark", "recorded cylinder coefficients → PASS / FAIL / NOT_EVALUATED screening record"),
        ("cylinder_benchmark_report", "screening record → HTML and figures"),
    ])
    # The shared inventory formats every method as a call, including properties.
    for prop in ("BodyConfig.rotation_center_or_com", "WaveConditions.omega_array",
                 "WaveConditions.period_array", "CapytaineSolver.dataset",
                 "CapytaineSolver.bem_solver", "CapytaineSolver.body"):
        inventory = inventory.replace(f"{prop}()", f"{prop} (property)")
    return [
        "<p>The synthetic cases below for <code>hydrodynamics/capytaine</code> reproduce "
        f"independent hand values. The manual RAO gives {hv['1']['amplitude_m_m']:.3f} m/m at +90° at the "
        f"single-DOF heave resonance [H1]. The rigid-body mass transfer gives M15 = m z_G = {rm['M15_kg_m']:.3e} kg·m [H2]. "
        f"The coupled surge-pitch solve gives {data['coupled_surge_amplitude_m_m']:.4f} m/m against "
        f"{data['diagonal_only_surge_amplitude_m_m']:.4f} m/m when the coupling is dropped [H3]. The natural-period "
        f"iteration gives {data['natural_period_s']:.4f} s [H4]. Documentation faults F1 to F3 (manifest RAO "
        "sign, solver options, damping units) are filed as #6741. Defect F4 (#6742), the ±20 % drag band leaving out its "
        "own edges for a 6 s natural period, is fixed on main by #6845; the flags cover all four band edges and both centres. Native Capytaine coefficients, hydrostatics, mean drift, "
        "NetCDF export and physical validation are NOT_EVALUATED: Capytaine is not installed in the build "
        "environment and no solver output is used.</p>",
        f"<p>Reviewed baseline <code>{SPEC.reviewed_revision}</code>. The knowledge pack [A] and package code "
        "changed since review. The manifest records both versions by digest. The package wraps the "
        "open-source Capytaine BEM solver (Apache-2.0). It configures a floating body, solves radiation and "
        "diffraction problems through Capytaine, extracts added mass, radiation damping and excitation into "
        "<code>BEMResult</code>, and post-processes RAOs, tables, plots and mean drift. This report checks the "
        "synthetic cases in Table 3.1. The knowledge pack [A] and the module tests in "
        "<code>tests/hydrodynamics/capytaine/</code> cover the solver path; those tests skip when Capytaine "
        f"is absent.</p>{inventory}",
        "<p>All inputs are synthetic. Each one exercises the software and represents no vessel.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Heave, single DOF", "M = 1.0e6 kg, A = 2.0e5 kg, B = 5.0e4 N·s/m, K = 1.2e6 N/m, F = 1.0e6 N/m (real); ω = 0.5 and 1.0 rad/s", "Synthetic; ω_n = 1 rad/s"),
            ("Rigid body", "m = 1.0e6 kg; CoG (0, 0, −2) m; I = diag(1e8, 2e8, 2e8) kg·m² at CoG", "Synthetic"),
            ("Coupled surge-pitch", "ω = 0.6 rad/s; A = diag(1e5 kg, 2e7 kg·m²); B = diag(1e4 N·s/m, 1e6 N·m·s/rad); K = diag(1e5 N/m, 5e8 N·m/rad); excitation per unit wave amplitude: surge 1e5 N/m, then pitch 1e6 N·m/m", "Synthetic; M from the rigid-body row"),
            ("Natural period", "13 periods 4–10 s; A(T) = 1e5 + 2e4 T kg; M = 1e6 kg; K = 1.2e6 N/m", "Synthetic, linear in T"),
            ("Drag band", "T_n = 6 s: T = 4.8, 7.2, 6.0 s; T_n = 10 s: T = 8, 12, 10 s", "Exact ±20 % edges and centres"),
            ("Wave grid", "from_period_range(5, 20) with defaults", "Package defaults [M]"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[R] <code>compute_rao_manual</code> solves Z ξ = F per frequency and heading, with "
        "Z = −ω²(M + A) − iω(B + B_ext) + K in the exp(−iωt) convention of Capytaine's excitation force "
        "(rao.py, #2147). A condition number above 1/ε raises <code>ValueError</code>, so an undamped resonance "
        "is refused instead of returning a least-squares value. [S] <code>rigid_body_mass_matrix</code> forms "
        "Tᵀ diag(mI, I_G) T with T = [[I, −[r]×], [0, I]]. The result is [[mI, −m[r]×], [m[r]×, I_G − m[r]×[r]×]]. "
        "<code>natural_period</code> iterates T = 2π √((M + A(T))/K) on the linearly interpolated added-mass curve "
        "to a relative step of 1e-6. <code>drag_band_flags</code> flags |T − T_n| ≤ (0.2 + 16ε) T_n, ε = 2.220446e-16, "
        "so both edges are inside the band (#6845). The ±20 % "
        "band is stated in the code as a screening assumption, not a standard value. [M] <code>WaveConditions</code> "
        "converts ω = 2π/T; <code>from_period_range</code> spaces periods uniformly. [D] <code>default_kochin_theta</code> "
        "spans −0.1 to 2π + 0.1 rad.</p>",
        "<p>[H1] ω_n = √(1.2e6/1.2e6) = 1 rad/s. At ω = 1: Z = −1.2e6 − i·5e4 + 1.2e6 = −5e4 i, ξ = 1e6/(−5e4 i) = 20 i, "
        "|ξ| = 20 m/m, phase +90°. At ω = 0.5: Z = 9.0e5 − 2.5e4 i, |ξ| = 1e6/√(8.1e11 + 6.25e8) = 1.110683 m/m, "
        "phase = atan(2.5e4/9.0e5) = +1.5911°. With the opposite sign (+iωB, F1) the phases would be −90° and −1.5911°.</p>"
        "<p>[H2] With r = (0, 0, z_G): M15 = m z_G = −2.0e6 kg·m, M24 = −m z_G = +2.0e6 kg·m, "
        "M44 = I_xx + m z_G² = 1.04e8 kg·m², M55 = I_yy + m z_G² = 2.04e8 kg·m², M66 = I_zz = 2.0e8 kg·m².</p>"
        "<p>[H3] Z = [[Z11, Z15], [Z15, Z55]] with Z11 = −0.36(1e6 + 1e5) − 0.6e4 i + 1e5, "
        "Z15 = −0.36(−2e6) = 7.2e5, Z55 = −0.36(2.04e8 + 2e7) − 0.6e6 i + 5e8. Cramer's rule: "
        "ξ_surge = F1 Z55/det, ξ_pitch = −F1 Z15/det for surge excitation. Dropping Z15 gives |F1/Z11|.</p>"
        "<p>[H4] With A(T) = a + bT, the fixed point satisfies (K/4π²) T² − b T − (M + a) = 0, so "
        "T = [b + √(b² + 4c(M + a))]/(2c) with c = K/4π² = 30396.355 N/m (= kg·s⁻²): T = 6.353668 s.</p>"
        "<p>[H5] 30 samples by default; first ω = 2π/5 = 1.256637 rad/s. Kochin angles: 181 points, last 2π + 0.1 = 6.383185 rad.</p>",
        "<p>The report test [Q] compares a fresh run and the delivered results with H1 to H5. The tolerance is "
        "relative 1e-12 for the closed forms except the coupled responses (1e-10 relative, 1e-12 absolute). "
        "The natural-period check allows 1e-5 relative error and the iteration stops at 1e-6. "
        "A negative control regenerates a consistent report with a wrong resonance amplitude and requires the hand "
        "checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. "
        "The sign check of H1 pins the exp(−iωt) convention of the code, which F1 shows the manifest contradicts.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in "
        "<a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers,
                    "Table 7.1. Numbers in this report with their sources (section 10).")
        + kit.table(["T_n (s)", "Periods (s)", "Flags"],
                    band_rows,
                    "Table 7.2. drag_band_flags at the exact ±20 % edges and centres (finding F4, fixed by #6845)."),
        "<p>F1 (open, #6741). <code>manifest.yaml</code> states <code>compute_rao</code> as "
        "RAO = F_exc / (−ω²(M+A) + jωB + K). <code>rao.py</code> uses −jωB, the exp(−jωt) convention of "
        "Capytaine's excitation force. The manual solve agrees with the published Capytaine 3.1.0 "
        "transfer function [C]. The manifest uses the opposite damping sign.</p>"
        "<p>F2 (open, #6741). <code>SolverConfig</code> comments list Green function \"XieStokesChu\" and method "
        "\"direct\". <code>CapytaineSolver</code> refuses every value except Delhommeau and indirect.</p>"
        "<p>F3 (open, #6741). The <code>compute_rao_manual</code> docstring gives N·s/m for all of "
        "<code>damping_extra</code>. Rotational terms are N·m·s/rad.</p>"
        "<p>F4 (fixed, #6742, closed by #6845). The <code>drag_band_flags</code> docstring says \"within twenty percent\". "
        "History: the code at revision db144cf7 tested 0.8 T_n ≤ T ≤ 1.2 T_n. 0.8 × 6 = 4.800000000000001 and "
        "1.2 × 6 = 7.199999999999999 in binary floating point, so 4.8 s and 7.2 s were not flagged for T_n = 6 s. "
        "#6845 tests |T − T_n| ≤ (0.2 + 16ε) T_n: for T_n = 6 s, |4.8 − 6| = |7.2 − 6| = 1.2000000000000002 ≤ "
        "1.2000000000000215, so both edges are flagged, as are 8 s and 12 s for T_n = 10 s (Table 7.2).</p>"
        "<p>F5 (observation). Clause references in the package (DNV-RP-C205 §7.1, §7.1.2, §7.2.1, §7.2.5, "
        "Eq 7.2.1, §2.3.1 for ρ = 1025 kg/m³ and §3.3) and its 2021 edition are assumed. They are not confirmed "
        "against the DNV publication, which this review could not reach. No result in this report depends on them.</p>"
        "<p>NOT_EVALUATED: native Capytaine added mass, damping and excitation; mesh hydrostatics and inertia; "
        "<code>compute_rao</code> (it delegates to Capytaine); lid irregular-frequency removal; mean drift; NetCDF "
        "round trip; the cylinder and OC4 benchmarks; and physical validation. Capytaine is not installed in "
        "the build environment, so these were not run.</p>",
        "<p>F1 to F3 should be corrected in the documentation; the code needs no change for them. F4 needs no "
        "further change: #6845 compares the edges with a tolerance and tests the 6 s edges. The next evidence step is a Capytaine run of the "
        "cylinder case against the held reference (<code>cylinder_benchmark</code>), and the DNV clause "
        "references should be checked against the current edition.</p>",
        "<ul>"
        f"<li>[M] {kit.source_link(PACKAGE + '/models.py')}: configuration and result models, defaults.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/rao.py')}: RAO operators.</li>"
        f"<li>[S] {kit.source_link(PACKAGE + '/screening.py')}: mass transfer, natural period, drag band. Cites "
        "Moebs, Ling and Sanny (2016), University Physics Vol. 1, eq. 10.20 (parallel-axis theorem) and 15.10 (T = 2π√(m/k)), confirmed at openstax.org.</li>"
        f"<li>[D] {kit.source_link(PACKAGE + '/mean_drift.py')}: Kochin angles and mean drift.</li>"
        f"<li>[F] {kit.source_link(PACKAGE + '/manifest.yaml')}: CI and website traceability (F1, F5).</li>"
        f"<li>[A] {kit.source_link(PACKAGE + '/docs/agent-pack.md')}: module knowledge pack.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>DNV-RP-C205, Environmental conditions and environmental loads, edition 2021 as named in [F]; "
        "clauses assumed, not confirmed (F5).</li>"
        "<li>[C] Capytaine 3.1.0, capytaine/post_pro/impedance.py (rao_transfer_function) and "
        "capytaine/post_pro/rao.py, checked against the published PyPI distribution.</li>"
        "<li>Capytaine changelog, https://capytaine.org/stable/changelog.html, as cited in [D] and solver.py; "
        "not re-read in this review.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    if output_dir == "" or Path(output_dir).resolve() == kit.ROOT:
        raise ValueError("Specify an output directory other than the checkout root")
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)

    # Keep the main review reproducible after squash, as in the fatigue report.
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    # Bind the reviewed bytes even in shallow checkouts without the baseline commit.
    reviewed = {
        f"{PACKAGE}/__init__.py": "03901c2bc43967bb4e974e1c81bb316d1e1a64d91039a6cd1c683464be146266",
        f"{PACKAGE}/cylinder_benchmark.py": "1e463366c9f2f80c93df57a7f0a638692095bae01dc2b392657225aa851e3d67",
        f"{PACKAGE}/cylinder_benchmark_report.py": "570358ea53af303d854ce97a93c71d1dca9534cd000a19e4d9094f3ffdddfcea",
        f"{PACKAGE}/docs/agent-pack.md": "6aa1d8adf9a2c012d425357c1e14a6a9edcca8da3a5f77ddc5682e1028a44bea",
        f"{PACKAGE}/lid.py": "1f78851ce9724df8ca3b34a5ce2241e6ca449581644f8d40486fcc79c060bd26",
        f"{PACKAGE}/manifest.yaml": "ef88784b98c358f2f5bf73b6a867e7063da714d58a0005fb9f029ccda710ef32",
        f"{PACKAGE}/mean_drift.py": "c08cffd550e61ef5949dba47beb90bc8c50c9aa73f3e8d7359cfcb8f7ba67101",
        f"{PACKAGE}/mesh_adapter.py": "6ceaac973392ec0a971e4b01994d6ad913fc65db9fc2001c31c1c18cd9015c57",
        f"{PACKAGE}/models.py": "4c2aaf06f74f17fc24535c3bd901121d3200986a5c56fa378eea2ce660b3d329",
        f"{PACKAGE}/rao.py": "0b1c047b1d4ba4141b575e5fea98748b75159dd0ce2dc8360bb891bc1cbad664",
        f"{PACKAGE}/results.py": "31f2c2c9ec70b9058da541b5432cd1e929aecf9944d49280f4aa416479b92547",
        f"{PACKAGE}/screening.py": "83d15d785f610cbe3b17586077fdf955f62275a50d8cc5d1dc15e3177b870c2e",
        f"{PACKAGE}/screening_io.py": "f8492653967b42894093051d4e8b8481894e13e3edb43b1abf9e9d2f8a816316",
        f"{PACKAGE}/solver.py": "14e72dba3a6f20d34264b722c526e42eda5d7fa1488d3235d0ca2ea66b4994e3",
    }
    manifest["reviewed_sources"] = reviewed
    manifest["changed_since_review"] = sorted(
        p for p in reviewed if reviewed[p] != manifest["sources"][p]
    )
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
