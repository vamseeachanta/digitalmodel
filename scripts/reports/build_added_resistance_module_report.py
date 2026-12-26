# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hydrodynamics/added_resistance module report (#7868) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/hydrodynamics/added_resistance"
SPEC = kit.ReportSpec(
    slug="added_resistance",
    title="Added resistance module analysis",
    subtitle="STAWAVE-1 reflection screening, spectral mean, added shaft power and constant-power speed loss",
    package=PACKAGE,
    reviewed_revision="e2de61e15659026f49a440652630743030b40971",
    builder="scripts/reports/build_added_resistance_module_report.py",
    report_test="tests/reporting/test_added_resistance_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "models", "reflection", "spectra", "propulsion")]
            + [f"tests/unit/hydrodynamics/added_resistance/{name}.py" for name in
               ("test_models", "test_reflection", "test_spectra", "test_propulsion")],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7868: API inventory of models, reflection, spectra and "
              "propulsion; a synthetic 100 m ship worked by hand through STAWAVE-1, its spectral "
              "equivalent, added shaft power and speed loss; open findings F1 (booleans accepted "
              "as numbers) and F2 (radiated-energy route and example outside the report)."},
             {"revision": "B", "date": "2026-12-26", "change":
              "F1 fixed: models.finite and the OperatingPoint heading check convert through "
              "digitalmodel.common.validate.real, so a Python or NumPy boolean raises TypeError. "
              "added_shaft_power(True, True, propulsive_efficiency=True) now raises instead of "
              "returning 1.0 W. The boolean tests in test_models.py, test_reflection.py and "
              "test_propulsion.py fail on revision A. No reported value changes."}],
    readme_intro=("inventories the screening core of\n"
                  "`src/digitalmodel/hydrodynamics/added_resistance` (STAWAVE-1 reflection with its\n"
                  "gates, the spectral mean, added shaft power and constant-power speed loss), works a\n"
                  "synthetic ship against hand calculations and records finding F1 (booleans\n"
                  "accepted as numbers, fixed in revision B) and open finding F2. The\n"
                  "Gerritsma-Beukelman radiated-energy route is outside this revision. Physical\n"
                  "validation is `NOT_EVALUATED`."),
)
INPUTS = {
    "ship": {"length_pp_m": 100.0, "beam_m": 16.0, "bow_length_m": 20.0, "draft_m": 6.0,
             "density_kg_m3": 1025.0, "gravity_m_s2": 9.81},
    "operating_point": {"speed_m_s": 6.0, "heading_deg": 0.0},
    "evidence": {"hs_m": 1.5, "bow_acceleration_m_s2": 0.2, "height_basis": "measured",
                 "short_waves_confirmed": True},
    "spectrum": {"tp_s": 8.0, "omega_min": 0.4, "omega_max": 3.0, "n_points": 200},
    "regular_table": {"wavelength_m": [400.0, 5.0], "amplitude_m": [1.0, 1.0]},
    "propulsion": {"propulsive_efficiency": 0.7, "curve_speed_m_s": [0.0, 3.0, 6.0, 9.0],
                   "curve_resistance_n": [0.0, 50000.0, 200000.0, 450000.0],
                   "speed_tolerance_m_s": 1e-10, "max_iterations": 200},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.hydrodynamics.added_resistance import (
        CalmWaterCurve, OperatingPoint, ReflectionEvidence, RegularWaves, Ship,
        added_shaft_power, integrate_regular_table, pm_spectrum, speed_loss, stawave1,
        stawave1_equivalent_regular_table,
    )
    from digitalmodel.hydrodynamics.added_resistance.reflection import (
        applicability, reflection_coefficient,
    )

    ship = Ship(**INPUTS["ship"])
    point = OperatingPoint(**INPUTS["operating_point"])
    evidence = ReflectionEvidence(**INPUTS["evidence"])
    sp, rt, pr = INPUTS["spectrum"], INPUTS["regular_table"], INPUTS["propulsion"]
    result = stawave1(ship, point, evidence)
    beam_sea = stawave1(ship, OperatingPoint(6.0, 60.0), evidence)
    rough = stawave1(ship, point, ReflectionEvidence(2.3, 0.2, "measured", True))
    rows = stawave1_equivalent_regular_table(
        ship, point, RegularWaves(tuple(rt["wavelength_m"]), tuple(rt["amplitude_m"])), evidence)
    band = pm_spectrum(evidence.hs_m, sp["tp_s"], omega_min=sp["omega_min"],
                       omega_max=sp["omega_max"], n_points=sp["n_points"])
    mean = integrate_regular_table(rows, band.omega_rad_s, band.density_m2_s,
                                   omega_min=sp["omega_min"], omega_max=sp["omega_max"])
    ra = result.resistance_n
    loss = speed_loss(
        CalmWaterCurve(tuple(pr["curve_speed_m_s"]), tuple(pr["curve_resistance_n"])),
        point.speed_m_s, lambda speed: ra, propulsive_efficiency=pr["propulsive_efficiency"],
        speed_tolerance_m_s=pr["speed_tolerance_m_s"], max_iterations=pr["max_iterations"])
    return kit.canonical({
        "inputs": INPUTS,
        "stawave_coefficient_n_m2": reflection_coefficient(ship),
        "stawave_status": result.status.value,
        "stawave_resistance_n": ra,
        "gate_heading_60_status": beam_sea.status.value,
        "gate_heading_60_resistance_n": beam_sea.resistance_n,
        "gate_heading_60_reason": beam_sea.reason,
        "gate_hs_limit_m": 2.25 * (ship.length_pp_m / 100) ** 0.5,
        "gate_hs_2p3_status": rough.status.value,
        "gate_hs_2p3_reason": applicability(ship, point, ReflectionEvidence(2.3, 0.2, "measured", True)),
        "equivalent_k_n_m2": rows[0].resistance_n / rows[0].amplitude_m**2,
        "equivalent_transfer": rows[0].transfer,
        "equivalent_omega_rad_s": [row.omega_rad_s for row in rows],
        "pm_variance_m2": band.variance_m2,
        "pm_omitted_fraction": band.omitted_variance_fraction,
        "spectral_mean_n": mean,
        "added_shaft_power_w": added_shaft_power(
            ra, point.speed_m_s, propulsive_efficiency=pr["propulsive_efficiency"]),
        "speed_loss_status": loss.status.value,
        "reduced_speed_m_s": loss.speed_m_s,
        "speed_loss_m_s": loss.speed_loss_m_s,
        "speed_loss_iterations": loss.iterations,
        "f1_boolean_shaft_power_refused": _refuses_bool(),
    })


def _refuses_bool():
    """F1 check: True if added_shaft_power refuses boolean inputs with TypeError."""
    from digitalmodel.hydrodynamics.added_resistance import added_shaft_power

    try:
        added_shaft_power(True, True, propulsive_efficiency=True)
    except TypeError:
        return True
    return False


def sections(data):
    """The ten section bodies."""
    c = data["stawave_coefficient_n_m2"]
    ra = data["stawave_resistance_n"]
    numbers = kit.number_rows([
        ("STAWAVE-1 coefficient C", c, "N/m²", "[R, H1]"),
        ("STAWAVE-1 resistance, Hs 1.5 m", ra, "N", "[R, H1]"),
        ("Hs limit, measured, Lpp 100 m", data["gate_hs_limit_m"], "m", "[R, H1]"),
        ("Equivalent regular K = 8C", data["equivalent_k_n_m2"], "N/m²", "[R, H2]"),
        ("Equivalent transfer K/(ρgB²/Lpp)", data["equivalent_transfer"], "dimensionless", "[R, H2]"),
        ("Band variance m0", data["pm_variance_m2"], "m²", "[S, H3]"),
        ("Omitted PM variance fraction", data["pm_omitted_fraction"], "dimensionless", "[S, H3]"),
        ("Spectral mean of the equivalent table", data["spectral_mean_n"], "N", "[S, H3]"),
        ("Added shaft power at 6 m/s", data["added_shaft_power_w"], "W", "[P, H4]"),
        ("Reduced speed at constant power", data["reduced_speed_m_s"], "m/s", "[P, H4]"),
        ("Speed loss", data["speed_loss_m_s"], "m/s", "[P, H4]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("models", "Ship, OperatingPoint and RegularWaves in SI; ResistanceRow and Status; no default density or gravity"),
        ("reflection", "Ship, OperatingPoint, ReflectionEvidence → STAWAVE-1 R in N or NOT_EVALUATED with every violated gate"),
        ("spectra", "ω, S(ω), R/a² → 2∫S·R/a² dω in N; PM band with explicit cutoffs and omitted variance"),
        ("propulsion", "R, U, η → R·U/η in W; calm-water curve, callback and controls → constant-power speed loss"),
    ])
    root_disc = (ra - 100e3) ** 2 + 4 * 50e3 * 1.2e6
    return [
        f"<p>The screening core of <code>hydrodynamics/added_resistance</code> reproduces independent hand values for a synthetic 100 m ship at 6 m/s in head seas: the STAWAVE-1 coefficient C = {c:.3f} N/m² and resistance {ra:.3f} N at Hs 1.5 m [H1]; the constant equivalent regular response K = 8C [H2], whose spectral mean over a finite Pierson-Moskowitz band returns the G-1 value, {data['spectral_mean_n']:.3f} N, to 1e-12 [H3]; added shaft power {data['added_shaft_power_w']:.3f} W at η 0.7; and a constant-power speed loss of {data['speed_loss_m_s']:.6f} m/s on a supplied calm-water curve [H4]. The heading and wave-height gates return NOT_EVALUATED with their reasons. No defect changes a reported value. Finding F1 is fixed in revision B: booleans are refused, and <code>added_shaft_power(True, True, propulsive_efficiency=True)</code> raises TypeError (refused: {data['f1_boolean_shaft_power_refused']}). Open finding F2: the radiated-energy route and the bundled example are not covered. Physical validation is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds the input models, STAWAVE-1 reflection screening, spectral integration, propulsion, the Gerritsma-Beukelman radiated-energy route (<code>energy</code>) and a synthetic example (<code>example</code>). This revision covers the four modules below. <code>energy</code> and <code>example</code> are follow-ups (F2).</p>{inventory}",
        "<p>All inputs are synthetic. They describe no particular ship, and the bow acceleration is a supplied value, not one derived here.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Ship", "Lpp 100 m, B 16 m, bow length L_BWL 20 m, T 6 m, ρ 1025 kg/m³, g 9.81 m/s²", "Synthetic"),
            ("Operating point", "U 6 m/s, heading 0° (head seas)", "Synthetic"),
            ("Sea-state evidence", "Hs 1.5 m measured, bow acceleration 0.2 m/s², short waves confirmed", "Synthetic"),
            ("Gate cases", "heading 60°; Hs 2.3 m", "Synthetic"),
            ("Spectrum", "Pierson-Moskowitz, Tp 8 s, ω 0.4 to 3.0 rad/s, 200 points", "Synthetic"),
            ("Equivalent table", "λ 400 m and 5 m, amplitude 1 m", "Synthetic"),
            ("Propulsion", "η 0.7; R0 at U 0, 3, 6, 9 m/s = 0, 50 000, 200 000, 450 000 N; tolerance 1e-10 m/s, 200 iterations", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[R] STAWAVE-1 (ITTC 7.5-04-01-01.1, 2024 rev. 08, Appendix G.1, Eq. G-1): R = C·Hs² with C = ρ g B √(B/L_BWL)/16. It is evaluated only when |heading| ≤ 45°, the bow acceleration is below 0.05 g, Hs ≤ 2.25 √(Lpp/100) for a measured height (1.5 for an observed one, section 6.3) and short waves are confirmed externally. The equivalent regular table uses K = 8C, from Hs = 4√m0 and R̄ = 2K m0. [S] R̄ = 2∫S(ω)·R/a² dω (ITTC 7.5-02-07-02.2, 2024 rev. 07, Eq. 19), trapezoidal, with cutoffs equal to the grid ends; the PM band is normalised so that its trapezoidal m0 equals Hs²/16, and the omitted fraction is exp(−1.25(ωp/ω_min)⁴) + 1 − exp(−1.25(ωp/ω_max)⁴). [P] Added shaft power R·U/η; speed loss bisects (R0(U) + R_add(U))·U/η = R0(U0)·U0/η on [0, U0] (ITTC 7.5-02-07-02.8, 2024 rev. 02, section 2.5.4). No resistance factor or margin is applied.</p>",
        f"<p>[H1] C = 1025 × 9.81 × 16 × √(16/20)/16 = 1025 × 9.81 × 0.894427 = {c:.3f} N/m²; R = {c:.3f} × 1.5² = {ra:.3f} N. The Hs limit is 2.25 × √(100/100) = 2.25 m, so Hs 2.3 m returns NOT_EVALUATED; heading 60° lies outside the ±45° sector and also returns NOT_EVALUATED.</p>"
        f"<p>[H2] K = 8C = {8 * c:.3f} N/m²; ρgB²/Lpp = 1025 × 9.81 × 256/100 = {1025 * 9.81 * 2.56:.3f} N/m², so the transfer is {data['equivalent_transfer']:.6f}. The rows at λ 400 m and 5 m have ω = √(2πg/λ) = {data['equivalent_omega_rad_s'][0]:.6f} and {data['equivalent_omega_rad_s'][1]:.6f} rad/s, which bracket the band.</p>"
        f"<p>[H3] With a constant response K, R̄ = 2K·m0 = 16C·Hs²/16 = C·Hs² = {ra:.3f} N; the builder returns {data['spectral_mean_n']:.3f} N. ωp = 2π/8 = 0.785398 rad/s; the omitted fraction is {data['pm_omitted_fraction']:.6e}.</p>"
        f"<p>[H4] P_add = {ra:.3f} × 6/0.7 = {data['added_shaft_power_w']:.3f} W. On the curve segment 3 to 6 m/s, R0 = 50 000 U − 100 000 N, and R0(6)·6 = 1 200 000 W·η. The balance (50 000 U − 100 000 + R_add)·U = 1 200 000 gives U = [(100 000 − R_add) + √({root_disc:.6e})]/100 000 = {data['reduced_speed_m_s']:.6f} m/s, a loss of {data['speed_loss_m_s']:.6f} m/s after {data['speed_loss_iterations']} bisections.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H4 at relative tolerance 1e-12 (1e-9 m/s for the bisection). A negative control regenerates a consistent report with a doubled STAWAVE-1 force and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover input refusal, gate boundaries and the spectral and speed-loss controls.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed in revision B). In revision A the scalar check <code>models.finite</code> used <code>isfinite</code> and sign tests only, so <code>True</code> and <code>False</code> passed as 1 and 0 in <code>Ship</code>, <code>OperatingPoint</code>, <code>ReflectionEvidence</code> magnitudes and <code>added_shaft_power</code>; <code>added_shaft_power(True, True, propulsive_efficiency=True)</code> returned 1.0 W. Revision B converts each scalar through <code>digitalmodel.common.validate.real</code>, which raises TypeError for a Python or NumPy boolean and a 0-d boolean array, in <code>finite</code> and in the heading check [T]. NumPy integer and float scalars still pass.</p>"
        "<p>F2 (open). <code>energy</code> (Gerritsma-Beukelman radiated energy from supplied sectional damping and motions) and <code>example</code> are not reviewed here. Their results are not established by this report.</p>"
        "<p>NOT_EVALUATED: the short-wave applicability of STAWAVE-1 for a given ship (G.1 gives no numerical wavelength boundary); swell and multi-directional seas; the derivation of the bow acceleration; convergence of the spectral mean with band and resolution; the calm-water curve and efficiency of a real ship; physical validation against model tests or trials.</p>",
        "<p>The next revision should extend the report to <code>energy</code> against a published Gerritsma-Beukelman worked case (F2).</p>",
        f"<ul><li>[R] {kit.source_link(PACKAGE + '/reflection.py')}: STAWAVE-1 and gates; ITTC 7.5-04-01-01.1 (2024, rev. 08), Appendix G.1, Eq. G-1 and section 6.3, as cited in the module.</li>"
        f"<li>[S] {kit.source_link(PACKAGE + '/spectra.py')}: spectral mean; ITTC 7.5-02-07-02.2 (2024, rev. 07), Eq. 19, as cited in the module; PM shape from the repository <code>wave_spectra</code>.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/propulsion.py')}: shaft power and speed loss; ITTC 7.5-02-07-02.8 (2024, rev. 02), section 2.5.4 and Fig. 3, as cited in the module.</li>"
        f"<li>[M] {kit.source_link(PACKAGE + '/models.py')}: SI input models; bow length per ITTC 7.5-04-01-01.1, Appendix G.1.</li>"
        f"<li>[T] {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_reflection.py')}, {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_spectra.py')}, {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_propulsion.py')}, {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_models.py')}: module tests.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H4]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
