# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hydrodynamics/added_resistance module report (#7868) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from math import pi, sqrt
from pathlib import Path
import json
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/hydrodynamics/added_resistance"
ANALYSIS = "docs/domains/hydrodynamics/added-resistance-analysis.md"
M7_SOURCE = "https://github.com/Flori0815/SailSim/blob/0ecfde7b59cb6ad09e19d7da35025aa916db2c9c"
SPEC = kit.ReportSpec(
    slug="added_resistance",
    title="Added resistance module analysis",
    subtitle="Reflection, radiated energy in head seas, spectral mean and constant-power speed loss",
    package=PACKAGE,
    reviewed_revision="d450f24c235b0115c7bd493a2d5fe4e12f424e49",
    builder="scripts/reports/build_added_resistance_module_report.py",
    report_test="tests/reporting/test_added_resistance_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "models", "reflection", "spectra", "propulsion", "energy", "example")]
            + [f"tests/unit/hydrodynamics/added_resistance/{name}.py" for name in
               ("test_models", "test_reflection", "test_spectra", "test_propulsion",
                "test_energy", "test_example")] + [ANALYSIS],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7868: API inventory of models, reflection, spectra and "
              "propulsion; a synthetic 100 m ship worked by hand through STAWAVE-1, its spectral "
              "equivalent, added shaft power and speed loss; open findings F1 (booleans accepted "
              "as numbers) and F2 (radiated-energy route and example outside the report)."},
             {"revision": "B", "date": "2026-12-26", "change":
              "F1 fixed: models.finite and the OperatingPoint heading check refuse booleans, so "
              "added_shaft_power(True, True, propulsive_efficiency=True) raises ValueError instead "
              "of returning 1.0 W; module tests that fail on revision A cover Ship, OperatingPoint, "
              "RegularWaves and added_shaft_power. No reported value changes. F2 stays open."},
             {"revision": "C", "date": "2026-12-26", "change":
              "F2 covers energy and example. Added a hand calculation, a public SailSim M7 "
              "comparison and both example sea states. Reject invalid wave and spectral inputs, "
              "overflow and inconsistent example rows. H1 to H4 are unchanged."},
             {"revision": "D", "date": "2026-12-27", "change":
              "Rebinds the reviewed source revision to main commit d450f24c (the squash merge "
              "of #8675), which holds the bound source bytes. The earlier revision abb64db6 is "
              "not a commit of main (#9204). No reported value changes."}],

    readme_intro=("covers the screening API, including the Gerritsma-Beukelman\n"
                  "force calculation and the bundled example. Revision C compares the\n"
                  "head-sea result with the published SailSim M7 calculation and checks\n"
                  "both reflection examples by hand. Without sectional inputs the example\n"
                  "retains `NOT_EVALUATED` for radiated resistance. Physical\n"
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


# SailSim M7, tow_at, head seas, 12 m wavelength, 0.1 m amplitude.
# Diagnostics at the force sum, rounded to ten significant digits. Columns:
# The q column is assumed: it comes from the writer's own run of tow_at and
# has not been reproduced independently.
# x (m), interpolated b (N s/m²), m (kg/m), time mean of v_rel² (m²/s²).
# Section 10 gives the extraction procedure and immutable public source.
M7_STATIONS = [
    (-4.125, 651.1691644, 109.2861852, 0.01786972589),
    (-3.375, 2313.944157, 701.7192484, 0.01785358709),
    (-2.625, 2507.042213, 918.3580568, 0.01818924001),
    (-1.875, 5330.302066, 2240.059598, 0.01686017551),
    (-1.125, 4264.86456, 1992.716297, 0.01461066619),
    (-0.375, 4507.810932, 2214.034131, 0.01456820209),
    (0.375, 4505.862894, 2213.024131, 0.0212840826),
    (1.125, 4261.513818, 1990.747794, 0.03941851121),
    (1.875, 5325.372545, 2236.601284, 0.07237016714),
    (2.625, 2504.351282, 916.4778254, 0.1211579338),
    (3.375, 2314.120232, 699.3662598, 0.1838089944),
    (4.125, 647.4382903, 109.7595399, 0.2554088202),
]


def _published_case():
    from digitalmodel.hydrodynamics.added_resistance import radiated_energy_resistance

    x, damping, mass, square = zip(*M7_STATIONS)
    dx = x[1] - x[0]
    # Zero-work neighbours give all twelve centres full trapezoid weight
    # and implement M7's centred derivative with zero exterior added mass.
    wave = dict(wavelength_m=12, speed_m_s=5 * 0.5144, heading_deg=0, gravity_m_s2=9.81)
    force = radiated_energy_resistance(
        [x[0] - dx, *x, x[-1] + dx], [0, *damping, 0], [0, *mass, 0],
        [0, *(sqrt(2 * q) for q in square), 0], **wave,
    )
    return {
        **wave, "amplitude_m": 0.1, "section_x_m": x, "damping_n_s_m2": damping,
        "added_mass_kg_m": mass, "mean_square_velocity_m2_s2": square,
        "resistance_n": force, "published_n": 299, "difference_n": force - 299,
    }


def _hand_case():
    from digitalmodel.hydrodynamics.added_resistance import (
        OperatingPoint, Ship, radiated_energy_resistance, relative_vertical_velocity, sectional_energy,
    )
    from digitalmodel.hydrodynamics.added_resistance.energy import wave_frequencies

    ship = Ship(100, 20, 80, 6, 1000, 4)
    point = OperatingPoint(1, 0)
    wavelength = 2 * pi
    omega, encounter = wave_frequencies(ship, point, wavelength)
    x, b = [0, 2, 4], [2, 4, 2]
    velocity = relative_vertical_velocity(
        x, 1, encounter, 1, 0.5, [-1.5 + 3j, -0.5 + 4j, 0.5 + 9j], speed_m_s=point.speed_m_s)
    work = sectional_energy(x, b, velocity, encounter)

    def force(mass):
        return radiated_energy_resistance(
            x, b, mass, velocity, wavelength_m=wavelength, speed_m_s=point.speed_m_s,
            heading_deg=point.heading_deg, gravity_m_s2=ship.gravity_m_s2)

    return {
        "omega_rad_s": omega, "encounter_rad_s": encounter,
        "velocity_real_m_s": velocity.real.tolist(), "velocity_imag_m_s": velocity.imag.tolist(),
        "mean_power_w": work.mean_power_w, "energy_per_cycle_j": work.energy_per_cycle_j,
        "zero_mass_resistance_n": force([0, 0, 0]), "linear_mass_resistance_n": force([0, 1, 2]),
    }


def calculate(scratch):
    """Run the public functions on assumed and published cases."""
    kit.check_scratch(scratch)
    from digitalmodel.hydrodynamics.added_resistance import (
        CalmWaterCurve, OperatingPoint, ReflectionEvidence, RegularWaves, Ship,
        added_shaft_power, integrate_regular_table, pm_spectrum, speed_loss, stawave1,
        stawave1_equivalent_regular_table,
    )
    from digitalmodel.hydrodynamics.added_resistance.reflection import (
        applicability, reflection_coefficient,
    )
    from digitalmodel.hydrodynamics.added_resistance.example import (
        calculate as run_example,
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
        "sectional_hand_case": _hand_case(),
        "sailsim_m7": _published_case(),
        "example": run_example(),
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
        "f1_boolean_shaft_power_refusal": _refusal(
            lambda: added_shaft_power(True, True, propulsive_efficiency=True)),
    })


def _refusal(call):
    """The ValueError text of a call that must be refused (finding F1)."""
    try:
        call()
    except ValueError as error:
        return str(error)
    raise AssertionError("boolean inputs were accepted (finding F1)")


def sections(data):
    """The ten section bodies."""
    c = data["stawave_coefficient_n_m2"]
    ra = data["stawave_resistance_n"]
    hand, m7 = data["sectional_hand_case"], data["sailsim_m7"]
    first, second = data["example"]["sea_states"]
    if not abs(m7["resistance_n"] - m7["published_n"]) < 0.5:
        raise ValueError("M7 force outside the published whole-newton rounding interval")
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
        ("Wave frequency", hand["omega_rad_s"], "rad/s", "[E, H5]"),
        ("Encounter frequency", hand["encounter_rad_s"], "rad/s", "[E, H5]"),
        ("Mean sectional power, zero added mass", hand["mean_power_w"], "W", "[E, H5]"),
        ("Work per encounter, zero added mass", hand["energy_per_cycle_j"], "J", "[E, H5]"),
        ("Head-sea force, zero added mass", hand["zero_mass_resistance_n"], "N", "[E, H5]"),
        ("Head-sea force, linear added mass", hand["linear_mass_resistance_n"], "N", "[E, H5]"),
        ("M7 head-sea force", m7["resistance_n"], "N", "[E, M7, H6]; q assumed"),
        ("M7 published energy-method force", m7["published_n"], "N", "[M7]"),
        ("M7 computed minus published", m7["difference_n"], "N", "[M7, H6]; q assumed"),
    ])
    for label, state in (("A", first), ("B", second)):
        numbers.extend(kit.number_rows([
            (f"{label} direct reflection", state["reflection_n"], "N", "[X, R, H7]"),
            (f"{label} spectral reflection", state["spectral_reflection_n"], "N", "[X, S, H7]"),
            (f"{label} radiated resistance", state["radiated_energy_status"], "N", "[X, H7]"),
            (f"{label} added shaft power", state["added_shaft_power_w"], "W", "[X, P, H7]"),
            (f"{label} reduced speed", state["reduced_speed_m_s"], "m/s", "[X, P, H7]"),
            (f"{label} speed loss", state["speed_loss_m_s"], "m/s", "[X, P, H7]"),
        ]))
    inventory = kit.inventory(PACKAGE, [
        ("models", "Ship, OperatingPoint and RegularWaves in SI; ResistanceRow and Status; no default density or gravity"),
        ("reflection", "Ship, OperatingPoint, ReflectionEvidence → STAWAVE-1 R in N or NOT_EVALUATED with every violated gate"),
        ("spectra", "ω, S(ω), R/a² → 2∫S·R/a² dω in N; PM band with explicit cutoffs and omitted variance"),
        ("propulsion", "R, U, η → R·U/η in W; calm-water curve, callback and controls → constant-power speed loss"),
        ("energy", "Sections in m, damping in N·s/m², added mass in kg/m and relative velocity in m/s → W, J and N. Motion-only rows remain NOT_EVALUATED."),
        ("example", "Assumed sea states → conditional reflection in N, power in W and speed loss in m/s as JSON or Markdown"),
    ])
    root_disc = (ra - 100e3) ** 2 + 4 * 50e3 * 1.2e6
    return [
        f"<p>Use these calculations for screening only. The head-sea energy calculation gives "
        f"{m7['resistance_n']:.3f} N against {m7['published_n']} N published to the nearest newton [M7, H6]. "
        "Its mean-square velocities q are assumed (writer's own SailSim run, not reproduced independently). "
        "The bundled example lacks sectional inputs. Its reflection estimates exclude radiated resistance, "
        "so total added resistance and design margins remain NOT_EVALUATED. "
        "Screening result. Verify with a qualified engineer before use.</p>"
        f"<p>The screening core of <code>hydrodynamics/added_resistance</code> reproduces independent hand values for a synthetic 100 m ship at 6 m/s in head seas: the STAWAVE-1 coefficient C = {c:.3f} N/m² and resistance {ra:.3f} N at Hs 1.5 m [H1]; the constant equivalent regular response K = 8C [H2], whose spectral mean over a finite Pierson-Moskowitz band returns the G-1 value, {data['spectral_mean_n']:.3f} N, to 1e-12 [H3]; added shaft power {data['added_shaft_power_w']:.3f} W at η 0.7; and a constant-power speed loss of {data['speed_loss_m_s']:.6f} m/s on a supplied calm-water curve [H4]. The heading and wave-height gates return NOT_EVALUATED with their reasons.</p>",
        f"<p>Reviewed baseline <code>{SPEC.reviewed_revision}</code>. The current models, reflection and propulsion code checks heading and acceleration limits and converts integer inputs before arithmetic. The manifest records both sets of source digests. The package holds the input models, STAWAVE-1 reflection screening, spectral integration, propulsion, the Gerritsma-Beukelman radiated-energy route (<code>energy</code>) and a synthetic example (<code>example</code>).</p>{inventory}",
        "<p>H1–H5 and H7 use assumed inputs. H6 uses a separate public simulation [M7]. "
        "Each case has its own speed, wave and fluid properties.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Ship", "Lpp 100 m, B 16 m, bow length L_BWL 20 m, T 6 m, ρ 1025 kg/m³, g 9.81 m/s²", "Synthetic"),
            ("Operating point", "U 6 m/s, heading 0° (head seas)", "Synthetic"),
            ("Sea-state evidence", "Hs 1.5 m measured, bow acceleration 0.2 m/s², short waves confirmed", "Synthetic"),
            ("Gate cases", "heading 60°; Hs 2.3 m", "Synthetic"),
            ("Spectrum", "Pierson-Moskowitz, Tp 8 s, ω 0.4 to 3.0 rad/s, 200 points", "Synthetic"),
            ("Equivalent table", "λ 400 m and 5 m, amplitude 1 m", "Synthetic"),
            ("Propulsion", "η 0.7; R0 at U 0, 3, 6, 9 m/s = 0, 50 000, 200 000, 450 000 N; tolerance 1e-10 m/s, 200 iterations", "Synthetic"),
            ("H5 sections", "x = 0, 2, 4 m. b = 2, 4, 2 N·s/m². m = 0 throughout or 0, 1, 2 kg/m", "assumed [X]"),
            ("H5 wave and motion", "Head seas, λ = 2π m, a = 1 m, g = 4 m/s², U = 1 m/s. Heave 1 m/m, pitch 0.5 rad/m. Incident velocity per metre of amplitude = −1.5+3i, −0.5+4i, 0.5+9i s⁻¹", "assumed"),
            ("H6 head wave", "λ = 12 m, a = 0.1 m, U = 5 × 0.5144 = 2.572 m/s, g = 9.81 m/s². Station inputs in results.json under sailsim_m7", "[M7]; q assumed (writer's own run)"),
            ("H7 example", "Lpp 200 m, B = L_BWL = 32 m, ρ = 1000 kg/m³, g = 10 m/s², U = 10 m/s, η = 0.5, head seas. A and B have Hs = 1 and 2 m, Tp = 4 and 5 s, bow acceleration = 0.1 and 0.2 m/s²", "assumed [X]"),
        ], "Table 3.1. Inputs and sources."),
        "<p>[R] STAWAVE-1 (ITTC 7.5-04-01-01.1, 2024 rev. 08, Appendix G.1, Eq. G-1): R = C·Hs² with C = ρ g B √(B/L_BWL)/16. It is evaluated only when |heading| ≤ 45°, the bow acceleration is below 0.05 g, Hs ≤ 2.25 √(Lpp/100) for a measured height (1.5 for an observed one, section 6.3) and short waves are confirmed externally. The equivalent regular table uses K = 8C, from Hs = 4√m0 and R̄ = 2K m0. [S] R̄ = 2∫S(ω)·R/a² dω (ITTC 7.5-02-07-02.2, 2024 rev. 07, Eq. 19), trapezoidal, with cutoffs equal to the grid ends; the PM band is normalised so that its trapezoidal m0 equals Hs²/16, and the omitted fraction is exp(−1.25(ωp/ω_min)⁴) + 1 − exp(−1.25(ωp/ω_max)⁴). [P] Added shaft power R·U/η; speed loss bisects (R0(U) + R_add(U))·U/η = R0(U0)·U0/η on [0, U0] (ITTC 7.5-02-07-02.8, 2024 rev. 02, section 2.5.4). No resistance factor or margin is applied.</p>"
        "<p>[E] For head waves k = 2π/λ, ω = √(gk), ωₑ = ω + kU. With x forward, positive bow-up pitch "
        "and exp(iωₑt), relative velocity v = a[iωₑ(h + xp) − Up − w]. The corrected damping is "
        "d = b − U dm/dx. For I = ∫d|v|² dx, the encounter work is πI/ωₑ and R = kI/(2ωₑ). "
        "The code uses trapezoids and a numerical gradient. The force API excludes beam and following seas. "
        "The oblique extension inside ±90° is assumed. Negative corrected contributions retain their sign.</p>",
        f"<p>[H1] C = 1025 × 9.81 × 16 × √(16/20)/16 = 1025 × 9.81 × 0.894427 = {c:.3f} N/m²; R = {c:.3f} × 1.5² = {ra:.3f} N. The Hs limit is 2.25 × √(100/100) = 2.25 m, so Hs 2.3 m returns NOT_EVALUATED; heading 60° lies outside the ±45° sector and also returns NOT_EVALUATED.</p>"
        f"<p>[H2] K = 8C = {8 * c:.3f} N/m²; ρgB²/Lpp = 1025 × 9.81 × 256/100 = {1025 * 9.81 * 2.56:.3f} N/m², so the transfer is {data['equivalent_transfer']:.6f}. The rows at λ 400 m and 5 m have ω = √(2πg/λ) = {data['equivalent_omega_rad_s'][0]:.6f} and {data['equivalent_omega_rad_s'][1]:.6f} rad/s, which bracket the band.</p>"
        f"<p>[H3] With a constant response K, R̄ = 2K·m0 = 16C·Hs²/16 = C·Hs² = {ra:.3f} N; the builder returns {data['spectral_mean_n']:.3f} N. ωp = 2π/8 = 0.785398 rad/s; the omitted fraction is {data['pm_omitted_fraction']:.6e}.</p>"
        f"<p>[H4] P_add = {ra:.3f} × 6/0.7 = {data['added_shaft_power_w']:.3f} W. On the curve segment 3 to 6 m/s, R0 = 50 000 U − 100 000 N, and R0(6)·6 = 1 200 000 W·η. The balance (50 000 U − 100 000 + R_add)·U = 1 200 000 gives U = [(100 000 − R_add) + √({root_disc:.6e})]/100 000 = {data['reduced_speed_m_s']:.6f} m/s, a loss of {data['speed_loss_m_s']:.6f} m/s after {data['speed_loss_iterations']} bisections.</p>"
        "<p>[H5] k = 1 rad/m gives ω = 2 and ωₑ = 3 rad/s. Subtracting the incident velocity from "
        "−0.5 + i(3 + 1.5x) gives [1, 2i, −1] m/s. With zero added mass, b|v|² = [2, 16, 2] W/m. "
        "The two trapezoids give I = 18 + 18 = 36 W. Mean power is 18 W, hence work = 12π J "
        f"and R = 12π/(2π) = {hand['zero_mass_resistance_n']:.3f} N. With dm/dx = 0.5 kg/m², "
        f"I = 1.5 + 2 × 14 + 1.5 = 31 W, so R = 31/6 = {hand['linear_mass_resistance_n']:.6f} N.</p>"
        "<p>[H6] The public M7 calculation uses 12 strip centres at spacing Δx = 0.75 m. Set |v|² to twice "
        "each simulated mean square q to preserve mean power. The q values are assumed: they come from the writer's own run of tow_at and were not reproduced independently. Add a zero-work point one spacing beyond each "
        "end with zero mass. This gives every centre full trapezoid weight and a centred mass derivative. "
        "With k = π/6 and ωₑ = 3.613082 rad/s, summing 2Δx qᵢ[bᵢ − U(mᵢ₊₁ − mᵢ₋₁)/(2Δx)] "
        f"gives 4124.129 W. Multiplication by k/(2ωₑ) gives {m7['resistance_n']:.6f} N, "
        f"a difference of {m7['difference_n']:.3f} N from the energy column [M7].</p>"
        "<p>[H7] For the assumed short head waves, C = 1000 × 10 × 32/16 = 20 000 N/m². "
        "Both bow accelerations are below 0.5 m/s² and both heights below 2.25√2 m [R]. "
        "Direct and spectral forces are 20 and 80 kN. At 10 m/s these add 400 and 1600 kW. "
        "With R₀ = 1000U² N sampled every 2 m/s from rest to 10 m/s, interpolate linearly. "
        "For A on [8,10] solve (18 000U − 60 000)U = 10⁶. For B on [6,8] solve "
        f"(14 000U + 32 000)U = 10⁶. Positive roots give {first['reduced_speed_m_s']:.6f} "
        f"and {second['reduced_speed_m_s']:.6f} m/s.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1–H5 and H7 at relative tolerance 1e-12 (absolute 1e-9 m/s for H4 and 1e-8 m/s for H7). H6 checks the strip sum and requires an absolute difference below 0.5 N, the half-unit of published precision. This is a numerical comparison only. A negative control regenerates a consistent report with a doubled STAWAVE-1 force and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover input refusal, gate boundaries and the spectral and speed-loss controls.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed in revision B). In revision A the scalar check <code>models.finite</code> used <code>isfinite</code> and sign tests only, so <code>True</code> and <code>False</code> passed as 1 and 0 in <code>Ship</code>, <code>OperatingPoint</code>, <code>ReflectionEvidence</code> magnitudes, <code>RegularWaves</code> entries and <code>added_shaft_power</code>, which returned 1.0 W for <code>(True, True, propulsive_efficiency=True)</code>. <code>finite</code> and the <code>OperatingPoint</code> heading check now refuse booleans, as the integer controls already did; the module tests [T] fail on revision A and pass on revision B.</p>"
        "<p>F2 (revision C). The energy and example APIs now have worked checks. Direct frequency calls "
        "could admit invalid wavelengths, and overflow in the encounter calculation could give zero force. "
        "Invalid inputs and nonfinite outputs now raise. Spectral samples are checked before conversion. "
        "The example checks every deferred row and refuses inconsistent results before rendering. "
        "M7 supplies the relative-motion statistics. Their physical accuracy is not established.</p>"
        "<p>NOT_EVALUATED: the short-wave applicability of STAWAVE-1 for a given ship (G.1 gives no numerical wavelength boundary); swell and multi-directional seas; the derivation of the bow acceleration; convergence of the spectral mean with band and resolution; the calm-water curve and efficiency of a real ship; physical validation against model tests or trials.</p>",
        "<p>For design, obtain consistent sectional data and measured forces for the same hull, speed and sea state. "
        "Confirm oblique applicability and any overlap between mechanisms before combining forces.</p>",
        f"<ul><li>[R] {kit.source_link(PACKAGE + '/reflection.py')}: STAWAVE-1 and gates; ITTC 7.5-04-01-01.1 (2024, rev. 08), Appendix G.1, Eq. G-1 and section 6.3, as cited in the module.</li>"
        f"<li>[S] {kit.source_link(PACKAGE + '/spectra.py')}: spectral mean; ITTC 7.5-02-07-02.2 (2024, rev. 07), Eq. 19, as cited in the module; PM shape from the repository <code>wave_spectra</code>.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/propulsion.py')}: shaft power and speed loss; ITTC 7.5-02-07-02.8 (2024, rev. 02), section 2.5.4 and Fig. 3, as cited in the module.</li>"
        f"<li>[M] {kit.source_link(PACKAGE + '/models.py')}: SI input models; bow length per ITTC 7.5-04-01-01.1, Appendix G.1.</li>"
        f"<li>[E] {kit.source_link(PACKAGE + '/energy.py')}. Gerritsma and Beukelman (1972), via "
        '<a href="https://repository.tudelft.nl/file/File_43455de2-88b5-4246-934d-21210b33f5e0">Bordogna (2013)</a>, '
        "Appendix A.2, equations A.52–A.53 and A.55–A.57, as cited in [X]. Deep-water dispersion follows "
        "MIT Marine Hydrodynamics (2005), Lecture 20 §6.2.4 (6). The original 1972 text was not checked.</li>"
        f'<li>[M7] <a href="{M7_SOURCE}/docs/m7_bericht.md">SailSim M7, revision 0ecfde7</a>, '
        'section “Zusatzwiderstand gegen die Welle”, 12 m, 0.1 m, Energie column. '
        f'<a href="{M7_SOURCE}/crates/sim-cli/src/m7.rs">report and tow_at</a> use '
        f'<a href="{M7_SOURCE}/crates/sim-core/src/units.rs">REF_KNOT and G</a>. '
        "To reproduce the station inputs, run the head-sea tow at this revision. Record xs, "
        "at(x,3), mass(i) and square at the force sum after 12 settling and 8 averaging periods "
        "(174 steps per period at 0.01 s). Values retained to ten significant digits. "
        "The isolated tow used assumed zeros for disabled sail and drag tables. Replacing them with "
        "ones produced identical diagnostics (assumed: writer's own run, not reproduced independently). "
        "The report rebuild uses only these saved station inputs.</li>"
        f"<li>[X] {kit.source_link(PACKAGE + '/example.py')} and {kit.source_link(ANALYSIS)}, "
        "revision 2, Inputs, Methods and applicability, and Results.</li>"
        f"<li>[T] {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_reflection.py')}, {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_spectra.py')}, {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_propulsion.py')}, {kit.source_link('tests/unit/hydrodynamics/added_resistance/test_models.py')}: module tests.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H7] are worked calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Build from an external scratch directory and an output directory (paths or text)."""
    for directory in (scratch, output_dir):
        if not isinstance(directory, (str, Path)) or not str(directory).strip():
            raise ValueError("Expected nonempty scratch and output directory paths")
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)

    # As in the Capytaine report, keep the reviewed main commit reproducible
    # after squash and bind the files used by this build independently.
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    reviewed = {p: manifest["sources"][p] for p in SPEC.sources}
    reviewed[f"{PACKAGE}/models.py"] = (
        "7c2a533e9358a420e33e8119360107d7245d98994a4f02bfffae8e446575265f"
    )
    reviewed[f"{PACKAGE}/propulsion.py"] = (
        "4bdbe019d8dd019b1596ce0fde93e09ba228c059bbef86f2cebcc14c9d9e5e91"
    )
    reviewed[f"{PACKAGE}/reflection.py"] = (
        "c6de693408a1beb7bac8c21c3995e3cc0393d723d08853b5ab2cecb9cc4ffd75"
    )
    manifest["reviewed_sources"] = reviewed
    manifest["changed_since_review"] = sorted(
        p for p in reviewed if reviewed[p] != manifest["sources"][p]
    )
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
