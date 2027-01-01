# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/fatigue module report (#3321) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver or S-N table is used.
"""
import json
import math
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/fatigue"
REVIEWED_REVISION = "13233f892e8880f3adc4f145e8d87bb240929c11"
SPEC = kit.ReportSpec(
    slug="fatigue",
    title="Structural fatigue module analysis",
    subtitle="S-N curves, rainflow counting, Miner damage and narrow-band spectral damage",
    package=PACKAGE,
    reviewed_revision=REVIEWED_REVISION,
    builder="scripts/reports/build_fatigue_module_report.py",
    report_test="tests/reporting/test_fatigue_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "sn_curves", "rainflow", "damage_accumulation", "frequency_domain")]
            + [f"{PACKAGE}/docs/agent-pack.md"],
    changes=[{"revision": "A", "date": "2026-12-22", "change":
              "Initial module report for #3321: public API inventory, a synthetic S-N, rainflow, "
              "Miner and narrow-band worked example checked against hand calculations, open "
              "finding F1 on the single-slope cycle cap."},
             {"revision": "B", "date": "2026-12-23", "change":
              "Reviewed source revision moved to d7a3b44 (#5932), the commit whose "
              "sn_curves.py and damage_accumulation.py the manifest binds; revision A named "
              "7b434eb, which predates the refusal of zero, negative or NaN allowable cycles "
              "(#5921). No result changed."},
             {"revision": "C", "date": "2026-12-24", "change":
              "F1 fixed for issue #6738: cutoff_cycles stays a cycle cap and get_stress_range "
              "now inverts it, so the cap probe inverse at 10⁹ cycles changes from "
              "10.000 MPa to 0.000 MPa (the fatigue limit). The frequency-domain "
              "equivalent range clamps a life rounded one ulp past the cap also when "
              "the curve has a fatigue limit. Section 8 no longer says a fatigue "
              "limit removes the cap. Reviewed source revision moved to the fix "
              "commit 616f15e. No other result changed."},
             {"revision": "D", "date": "2026-12-25", "change":
              "Reviewed source revision moved to d967a4c (#6855), the merge commit on "
              "main; revision C named 616f15e, a branch commit the squash merge left "
              "out of main (#7529). Both commits hold the same bound source bytes. "
              "No result changed."},
             {"revision": "E", "date": "2026-12-26", "change":
              "Reviewed source revision moved to 8accf24 (#5433 D6): "
              "SNDataFitting.fit_power_law no longer sets a fatigue limit from the "
              "10th-percentile test stress and refuses bad entries; the inventory "
              "line numbers after it move by 11. No result changed."},
             {"revision": "F", "date": "2026-12-26", "change":
              "Reviewed source revision moved to 16d3b96 (#5433 D6). "
              "SNDataFitting.fit_power_law rejects ambiguous columns, flat or rising "
              "fits and unrepresentable lives. Later inventory entries move another "
              "17 lines. No report result changed."},
             {"revision": "G", "date": "2026-12-26", "change":
              "Reviewed source revision moved to 3dc40ba (#4275 item U3). "
              "Response PSD calculations interpolate array power gains from the input "
              "grid and reject duplicate input frequencies, invalid transfer function "
              "values and nonfinite results. No report result changed."},
             {"revision": "H", "date": "2026-12-26", "change":
              "The reviewed revision is 3767fce, the squash merge of #6818 on main. "
              "It holds the source files for revision G. All calculated results are unchanged."},
             {"revision": "I", "date": "2026-12-27", "change":
              "Reviewed source revision moved to c7f2f45 for audit 034. "
              "Damage calculations now separate repeated histogram labels, apply "
              "rate changes within blocks and check model inputs. "
              "The worked example results are unchanged."},
             {"revision": "J", "date": "2026-12-27", "change":
              "PowerLawSNCurve and BilinearSNCurve now reject non-finite, negative "
              "and non-numeric stress ranges (#6564 item 5). A NaN previously gave "
              "infinite life on two-slope power laws and zero cycles on single-slope "
              "and bilinear curves."},
             {"revision": "K", "date": "2026-12-27", "change":
              "Both curves reject byte buffers and nested masked ranges. Extreme "
              "stresses retain representable lives or raise ValueError. Bilinear "
              "curves return arrays for numeric sequences."},
             {"revision": "L", "date": "2026-12-27", "change":
              "The source review combined the response PSD changes from revision H "
              "with the stress range checks from revision K. The worked results "
              "were unchanged."},
             {"revision": "M", "date": "2026-12-27", "change":
              "S-N coefficients and slopes are converted to float before evaluation "
              "so that integer coefficients above int64 no longer produce object "
              "arrays (#6564). Reviewed source revision 9f02ab2d6b includes these "
              "changes and the damage corrections from audit 034. The worked "
              "results are unchanged."},
             {"revision": "N", "date": "2026-12-28", "change":
              "Reviewed source revision e4b68435e6 combines the stress range checks "
              "from revision M with audit 037. S-N curves preserve unsigned slopes, "
              "validate inputs and handle the Gerber and Walker limits. "
              "The worked results are unchanged."},
             {"revision": "O", "date": "2026-12-28", "change":
              "Reviewed source revision 6a3b62e635 retains revision N and adds "
              "the spectral checks from audit 035. Static spectra give zero "
              "cyclic range. Each mode needs a damping ratio and any supplied "
              "participation factors must be finite and real. "
              "The worked results are unchanged."},
             {"revision": "P", "date": "2026-12-28", "change":
              "Record main commit 108c064c81 for revision O after the squash merge of #8738. "
              "The bound package and worked results are unchanged."},
             {"revision": "Q", "date": "2026-12-29", "change":
              "Branch commit 00f7863b5f includes audit 036. It was merged at "
              f"https://github.com/vamseeachanta/digitalmodel/commit/{REVIEWED_REVISION}. Rainflow "
              "rejects masked samples and warns when omitting floating NaN or "
              "infinity, including in object histories. Histograms retain single "
              "ranges and clear prior counts. Mean stress extraction applies the "
              "gate. Batch totals preserve distinct ranges. The worked results "
              "are unchanged."},
             {"revision": "R", "date": "2026-12-30", "change":
              "Record main commit 13233f892e for revision Q after the squash merge of #8731. "
              "The bound sources and worked results are unchanged."},
             {"revision": "S", "date": "2026-12-30", "change":
              "Audit 594 updates damage_accumulation.py and sn_curves.py from baseline 13233f892e. "
              "Repeated stress levels now share a count in two nonlinear damage models, "
              "including a histogram indexed by stress range or held in a narrow "
              "integer column. DNV curves retain their class and environment for reports. "
              "Stress histories use floating-point arithmetic. The worked example is unchanged."}],
    readme_intro=("inventories the public S-N, rainflow, damage and spectral API of\n"
                  "`src/digitalmodel/structural/fatigue`, works one synthetic example against\n"
                  "independent hand calculations and records finding F1, fixed for issue #6738. All inputs are\n"
                  "synthetic; standard curve values and physical validation are `NOT_EVALUATED`.\n\n"
                  "The ninth revision updated damage accumulation. Revisions J through M cover\n"
                  "S-N stress range checks, numeric sequences and large integer coefficients.\n"
                  "Revision N covers slope and mean stress checks. Revision O checks spectral\n"
                  "bins and modal inputs and gives zero cyclic range for static spectra.\n"
                  "Revision Q covers rainflow gaps, masks, gates and range counts.\n"
                  "The worked example gives the same results."),
)
# Synthetic inputs, chosen so every hand value is a short closed form.
INPUTS = {
    "sn_curve": {"A_MPa_m": 1.0e12, "m": 3.0, "fatigue_limit_MPa": 0.0, "cutoff_cycles": "inf"},
    "stress_history_MPa": [0.0, 100.0, -100.0, 50.0, -50.0, 100.0, 0.0],
    "goodman": {"amplitude_MPa": 50.0, "mean_MPa": 100.0, "ultimate_MPa": 500.0},
    "psd": {"f_low_Hz": 0.1, "f_high_Hz": 0.2, "level_MPa2_per_Hz": 100.0, "points": 2001},
    "cap_probe": {"stress_range_MPa": 10.0, "default_cutoff_cycles": 1.0e7},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    import numpy as np
    from digitalmodel.structural.fatigue import (
        LinearDamageAccumulation, MeanStressCorrection, NarrowBandMethod, PowerLawSNCurve,
        rainflow_count,
    )

    s = INPUTS["sn_curve"]
    curve = PowerLawSNCurve("synthetic", A=s["A_MPa_m"], m=s["m"], cutoff_cycles=math.inf)
    cycles = rainflow_count(np.array(INPUTS["stress_history_MPa"]))
    miner = LinearDamageAccumulation().calculate_damage(cycles, curve)
    g = INPUTS["goodman"]
    p = INPUTS["psd"]
    freq = np.linspace(p["f_low_Hz"], p["f_high_Hz"], p["points"])
    spectral = NarrowBandMethod().calculate_damage_rate(freq, np.full_like(freq, p["level_MPa2_per_Hz"]), curve)
    capped = PowerLawSNCurve("synthetic-default-cap", A=s["A_MPa_m"], m=s["m"])
    probe = INPUTS["cap_probe"]["stress_range_MPa"]
    return kit.canonical({
        "inputs": INPUTS,
        "allowable_cycles_100_MPa": curve.get_allowable_cycles(100.0),
        "allowable_cycles_200_MPa": curve.get_allowable_cycles(200.0),
        "stress_range_at_1e6_cycles_MPa": curve.get_stress_range(1.0e6),
        "rainflow": {f"{float(r):g}": float(n) for r, n in zip(cycles["range"], cycles["count"])},
        "miner_damage": miner["total_damage"],
        "miner_cycles_processed": miner["cycles_processed"],
        "goodman_equivalent_amplitude_MPa": MeanStressCorrection.goodman(
            g["amplitude_MPa"], g["mean_MPa"], g["ultimate_MPa"]),
        "narrow_band": {"m0_MPa2": spectral.spectral_moments.m0,
                        "zero_crossing_rate_Hz": spectral.expected_cycles_per_second,
                        "damage_rate_per_s": spectral.damage_rate,
                        "life_s": spectral.fatigue_life},
        "cap_probe": {"forward_cycles": capped.get_allowable_cycles(probe),
                      "inverse_stress_at_A_over_S_m_MPa": capped.get_stress_range(
                          s["A_MPa_m"] * probe ** -s["m"])},
    })


def sections(data):
    """The ten section bodies."""
    nb, cap = data["narrow_band"], data["cap_probe"]
    numbers = kit.number_rows([
        ("N at 100 MPa", data["allowable_cycles_100_MPa"], "cycles", "[S, H1]"),
        ("N at 200 MPa", data["allowable_cycles_200_MPa"], "cycles", "[S, H1]"),
        ("S at 10⁶ cycles", data["stress_range_at_1e6_cycles_MPa"], "MPa", "[S, H1]"),
        ("Rainflow count at 100 MPa", data["rainflow"]["100"], "cycles", "[R, H2]"),
        ("Rainflow count at 200 MPa", data["rainflow"]["200"], "cycles", "[R, H2]"),
        ("Miner damage of the history", f'{data["miner_damage"]:.6e}', "dimensionless", "[D, H3]"),
        ("Goodman equivalent amplitude", data["goodman_equivalent_amplitude_MPa"], "MPa", "[S, H4]"),
        ("Spectral moment m0", nb["m0_MPa2"], "MPa²", "[F, H5]"),
        ("Zero up-crossing rate ν0", f'{nb["zero_crossing_rate_Hz"]:.6f}', "Hz", "[F, H5]"),
        ("Narrow-band damage rate", f'{nb["damage_rate_per_s"]:.6e}', "1/s", "[F, H5]"),
        ("Narrow-band life", f'{nb["life_s"] / (365.25 * 86400):.1f}', "years", "[F, H5]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("sn_curves", "stress range MPa ↔ allowable cycles; A in MPa^m; thickness mm"),
        ("rainflow", "stress or load history (any unit) → ranges, means and counts (half cycles 0.5)"),
        ("damage_accumulation", "cycle table (range MPa, count) and S-N curve → damage (dimensionless)"),
        ("frequency_domain", "frequency Hz and one-sided PSD MPa²/Hz → moments, rate Hz, damage 1/s, life s"),
    ])
    return [
        f"<p>The public functions of <code>structural/fatigue</code> reproduce independent hand values for every number in this report: a synthetic power-law S-N curve [H1], ASTM E1049 rainflow counting of a seven-point history [H2], Palmgren-Miner damage {data['miner_damage']:.6e} [H3], the Goodman mean-stress correction [H4] and the closed-form narrow-band (Rayleigh) damage rate {nb['damage_rate_per_s']:.6e} 1/s [H5]. Finding F1 (section 8), fixed for issue #6738: the single-slope inverse now honours the default cycle cap. Standard S-N tables, thickness rules and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed baseline <code>{SPEC.reviewed_revision}</code>. Audit 594 changes damage_accumulation.py and sn_curves.py. The manifest records both the baseline and the source used for this build. The package supplies S-N curve models and libraries, rainflow counting, linear and nonlinear damage accumulation and frequency-domain damage methods. Report scope is the four calculation modules below; the plotting, sweep, worked-example, reliability and report-writer modules are listed in the knowledge pack [A] and are not exercised here. Value checks of the rainflow and spectral methods against published examples are in the module test suite (#4813, #4970).</p>{inventory}",
        "<p>All inputs are synthetic and chosen so every result is a short closed form. No standard curve, no measured history and no licensed table is used.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("S-N curve N = A S^−m", "A = 10¹² MPa³, m = 3, no fatigue limit, cap removed (cutoff_cycles = ∞)", "Synthetic"),
            ("Stress history", "0, 100, −100, 50, −50, 100, 0 MPa", "Synthetic"),
            ("Goodman probe", "amplitude 50 MPa, mean 100 MPa, ultimate strength 500 MPa", "Synthetic"),
            ("Response PSD", "100 MPa²/Hz, flat from 0.1 Hz to 0.2 Hz, 2001 points", "Synthetic"),
            ("Cap probe (F1)", "same curve with the default cutoff_cycles = 10⁷; stress range 10 MPa", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[S] N = A S^−m. [R] Rainflow counting by the three-point rule of ASTM E1049-85, section 5.4.4, with residue half cycles counted 0.5. [D] Palmgren-Miner D = Σ nᵢ/Nᵢ. [S] Modified Goodman S_a,eq = S_a/(1 − S_m/S_u). [F] Spectral moments use circular frequency with a PSD per hertz: mₙ = ∫ (2πf)ⁿ G(f) df; ν0 = √(m2/m0)/(2π); the narrow-band rate takes Rayleigh-distributed ranges of scale 2√m0, giving D/T = ν0 (2√(2 m0))^m Γ(1 + m/2)/A (Bendat 1964; Wirsching and Light 1980).</p>",
        "<p>[H1] N(100) = 10¹²/10⁶ = 10⁶; N(200) = 10¹²/(8 × 10⁶) = 1.25 × 10⁵; S(10⁶) = (10¹²/10⁶)^(1/3) = 100 MPa.</p>"
        "<p>[H2] Reversals 0, 100, −100, 50, −50, 100, 0. The first triple gives range 200 ≥ 100 with the start inside, so 0→100 is a half cycle of 100. 50→−50 closes a full cycle of 100. Then 100, −100, 100 gives a half cycle of 200 including the start. The residue −100, 100, 0 gives half cycles of 200 and 100. Totals: 2 cycles of 100 MPa and 1 cycle of 200 MPa.</p>"
        "<p>[H3] D = 2/10⁶ + 1/(1.25 × 10⁵) = 2 × 10⁻⁶ + 8 × 10⁻⁶ = 10⁻⁵.</p>"
        "<p>[H4] 50/(1 − 100/500) = 62.5 MPa.</p>"
        "<p>[H5] m0 = 100 × 0.1 = 10 MPa²; m2/m0 = 4π² (0.2³ − 0.1³)/(3 × 0.1), so ν0 = √(0.007/0.3) = 0.152753 Hz. D/T = ν0 (2√20)³ Γ(2.5)/10¹² with Γ(2.5) = 3√π/4, giving 1.452980 × 10⁻¹⁰ 1/s and a life of 1/(D/T) s.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H5. Tolerance is relative 1e-12 for closed forms and 1e-6 for the spectral moments, which use trapezoidal quadrature of f² over 2001 points (relative error below 1e-7). A negative control regenerates a consistent report with a wrong damage value and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        f"<p>F1 (fixed for issue #6738). <code>PowerLawSNCurve</code> with one slope caps allowable cycles at <code>cutoff_cycles</code> (default 10⁷) above the fatigue limit: at 10 MPa the forward call returns {cap['forward_cycles']:.0f} cycles, not A S^−m = 10⁹. <code>cutoff_cycles</code> keeps this cycle-cap meaning, which the frequency-domain module also uses (<code>_capped_single_slope</code>), so no damage value changes. The inverse <code>get_stress_range(N)</code> returns the largest range whose allowable life reaches N; past the cap only ranges at or below the fatigue limit qualify, so <code>get_stress_range(10⁹)</code> returns {cap['inverse_stress_at_A_over_S_m_MPa']:.3f} MPa (the fatigue limit; 10.000 MPa before #6738). The cap still gives small ranges up to A S^−m / cutoff times the damage of the uncapped curve; callers wanting the uncapped line pass <code>cutoff_cycles=math.inf</code>, as this report does; a fatigue limit does not remove the cap.</p>"
        "<p>NOT_EVALUATED: standard S-N curve values (DNV-RP-C203, API RP 2A, BS 7608) against licensed tables; thickness and mean-stress rules against a standard; nonlinear damage methods; Dirlik and Tovo-Benasciutti against published examples (covered by #4813, not repeated here); physical validation against test data.</p>",
        "<p>Whether the standards behind the named single-slope curves intend a cycle cap or an infinite-life threshold at the cap stress is not established; DNV-RP-C203 and API RP 2A were not checked for this report. Standard-curve qualification should cite edition and table for each curve before a design use.</p>",
        f"<ul><li>[S] {kit.source_link(PACKAGE + '/sn_curves.py')}: S-N curves and mean-stress corrections.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/rainflow.py')}: rainflow counting; ASTM E1049-85 (reapproved 2017), Standard Practices for Cycle Counting in Fatigue Analysis, section 5.4.4.</li>"
        f"<li>[D] {kit.source_link(PACKAGE + '/damage_accumulation.py')}: Palmgren-Miner accumulation.</li>"
        f"<li>[F] {kit.source_link(PACKAGE + '/frequency_domain.py')}: spectral moments and narrow-band damage; Bendat (1964), NASA CR-33; Wirsching and Light (1980), J. Struct. Div. ASCE 106(7).</li>"
        f"<li>[A] {kit.source_link(PACKAGE + '/docs/agent-pack.md')}: module knowledge pack.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Build from an external scratch directory into the given output directory."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)

    # Keep the reviewed main baseline separate from the current source digests.
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    reviewed = {p: manifest["sources"][p] for p in SPEC.sources}
    reviewed[f"{PACKAGE}/damage_accumulation.py"] = (
        "5837b31490a296469c0bbccc86934eef44fa7e7fbe5406c0c4569839e55a7ac5"
    )
    reviewed[f"{PACKAGE}/sn_curves.py"] = (
        "56398df94cebcbe9d1611db48226eb6e12c46481d49fc683306b1557b20fdc37"
    )
    manifest["reviewed_sources"] = reviewed
    manifest["changed_since_review"] = sorted(
        p for p in reviewed if reviewed[p] != manifest["sources"][p]
    )
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
