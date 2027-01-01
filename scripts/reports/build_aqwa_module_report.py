# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the AQWA module report by calling the public module functions.

Run from the repository root with source imports available, for example:

    PYTHONPATH=src python scripts/reports/build_aqwa_module_report.py \
        --scratch <external-scratch> --output-dir docs/reports/modules/aqwa

Every number in the report is computed here from synthetic inputs defined in
this file, or is a hand calculation stated next to it. No AQWA run, licensed
listing, vendor example file or measured data is used. Issue #3314.
"""
import argparse
import hashlib
import html
import json
import math
import re
from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
DESTINATION = ROOT / "docs/reports/modules/aqwa"
PACKAGE = "src/digitalmodel/hydrodynamics/aqwa"
REBUILD = ("PYTHONPATH=src python scripts/reports/build_aqwa_module_report.py "
           "--scratch <external-scratch> --output-dir docs/reports/modules/aqwa")
CHANGES = [
    {"revision": "A", "date": "2026-12-23", "change":
     "First issue. The module inventory, code-review findings, five worked "
     "examples and their limits are presented for initial review (issue #3314). "
     "The LIS response transform now returns the data frame when a transform "
     "flag is off (finding F1). Before the fix, velocity on with acceleration off, "
     "or both off, passed None to the CSV writer; velocity off with acceleration "
     "on raised AttributeError before the writer."},
    {"revision": "B", "date": "2026-12-23", "change":
     "After-merge read. Finding F1 and the summary now separate the two failure "
     "paths: (on, off) and (off, off) returned None to the CSV writer, while "
     "(off, on) raised AttributeError in the acceleration step; the revision A "
     "entry is corrected to match. Table 1 credits the 1 m wave amplitude to the "
     "builder [G] and only the peak-amplitude convention to the damping basis [B], "
     "which states the motion X = 1 m, not the wave amplitude. The checks in [H] "
     "now cover every value in results.json, including all damping totals and "
     "the six natural periods and effective masses. F2 now states that the "
     "four-decimal rounding loss depends on frequency, with a worked case. "
     "No value in results.json changed."},
    {"revision": "C", "date": "2026-12-27", "change":
     "LIS velocity and acceleration retain small responses. Deck 6 and damping "
     "checks reject inconsistent grids. Complex harmonic responses use their magnitudes."},
    {"revision": "D", "date": "2026-12-28", "change":
     "Deck 7 stiffness, added mass and damping are selected by LIS structure "
     "for headers with a blank identifier or 07."},
    {"revision": "E", "date": "2026-12-29", "change":
     "Deck 7 now reads the structure keyword independently of the optional "
     "two-character identifier. A final data row marked END belongs to the "
     "block it closes. AQ-03 rejects missing restoring coefficients even "
     "when another structure supplies stiffness. Omitted LSTF rows default "
     "to zero and cannot inherit configured stiffness."},
    {"revision": "F", "date": "2026-12-31", "change":
     "AQ-03 adds the selected structure’s ASTF stiffness to LSTF before "
     "solving resonance. When inline frequencies exist, AQ-02 requires "
     "frequencies or a CPDB database import in the selected FDR block."},
    {"revision": "G", "date": "2027-01-01", "change":
     "AQ-03 takes restoring totals only from the LIS or the configuration "
     "and refuses missing or invalid totals. Deck 7 LSTF and ASTF no longer "
     "supply them, because an internal tank or a metacentric height card "
     "changes the solver's total; this supersedes the stiffness parts of "
     "revisions D to F. Deck 7 skips lines whose first nonblank character "
     "is *, ! or / and accepts NONE and FINI with an optional identifier."},
]
SOURCES = {
    "A": (f"{PACKAGE}/dat_frequency.py",
          "Deck-6 FDRn reader: HRTZ, FREQ and PERD cards to rad/s, DIRN in "
          "degrees, generated ranges, per-structure grids."),
    "B": (f"{PACKAGE}/docs/damping-basis.md",
          "Damping basis revision 3: equations E1-E5, their worked values and "
          "the DAT unit conventions with Ansys help-page locators."),
    "C": (f"{PACKAGE}/damping_physics.py",
          "RAO unit handling, heading quadrature, resonance root search and "
          "critical damping ratio (E4-E5)."),
    "D": (f"{PACKAGE}/aqwa_analysis_damping.py",
          "AqwaDamping: harmonic viscous damping (E1-E3), damping combination "
          "and critical damping ratios."),
    "E": (f"{PACKAGE}/aqwa_lis_files.py",
          "LIS block extraction and the velocity/acceleration response transform."),
    "F": (f"{PACKAGE}/docs/agent-pack.md",
          "Module knowledge pack: inputs, outputs, placeholders and the "
          "UNVERIFIED convention register U1."),
    "G": ("scripts/reports/build_aqwa_module_report.py",
          "This builder: synthetic inputs and hand calculations."),
    "H": ("tests/reporting/test_aqwa_module_report.py",
          "Rebuild test and independent checks of every value in results.json: "
          "results against hand arithmetic or the basis, inputs against restated "
          "literals, and a mutation check that each wrong value is refused."),
    "I": ("tests/hydrodynamics/aqwa/test_lis_transform_flags.py",
          "Regression test for finding F1, all four flag combinations."),
}

# --- Worked example 1: deck-6 frequency and direction grids [A, B] -----------
# Structure 1 uses PERD (s); structure 2 a generated FREQ range (rad/s) and a
# HRTZ card (Hz). Hand values: omega = 2 pi / T and omega = 2 pi f [B].
DECK6 = {
    1: [("PERD", 1, 3, [20.0, 10.0, 5.0]), ("DIRN", 1, 3, [-180.0, -90.0, 0.0])],
    2: [("FREQ", 0, 5, [0.2, 1.0]), ("HRTZ", 6, 6, [0.25]), ("DIRN", 1, 1, [45.0])],
}


def deck6_text():
    lines = ["*synthetic deck-6 records, two structures"]
    for structure, cards in DECK6.items():
        lines.append(f"FDR{structure}")
        for card, first, last, values in cards:
            lines.append(f"      {card}{first:5d}{last:5d}"
                         + "".join(f"{v:10.4f}" for v in values))
        lines.append(" END")
    return "\n".join(lines) + "\n"


# --- Worked example 2: harmonic viscous damping [B-D] -------------------------
# At omega = 0.5 rad/s the inputs reproduce the E2 and E3 examples of [B]:
# rho = 1025 kg/m3, Cd = 1, A = 10 m2, X = 1 m, two members at +/-10 m, theta = 0.1 rad.
OMEGA = [0.25, 0.5, 1.0]
WAVE_AMPLITUDE = {"value": 1.0, "unit": "m"}
HEAVE_RAO = [[0.6, 0.8], [1.0, 1.0], [0.2, 0.2]]  # m/m, two headings
ROLL_RAO_DEG = 0.1 * 180 / math.pi  # deg/m equal to 0.1 rad/m
DRAG = {"heave": [{"cd": 1.0, "area": 10.0}],
        "roll": [{"cd": 1.0, "area": 10.0, "lever_arm": 10.0},
                 {"cd": 1.0, "area": 10.0, "lever_arm": -10.0}]}
RHO = 1025.0

# --- Worked example 3: damping combination [D] --------------------------------
RADIATION = {"B33": [3000.0, 2000.0, 1000.0], "B44": [1.0e5] * 3, "B55": [5.0e5] * 3}
EXTERNAL = {"B44": [5.0e4] * 3}

# --- Worked example 4: resonance and critical damping ratio [B, C, D] --------
# Roll is the E5 example of [B]. Heave is chosen for omega_n = 0.5 rad/s.
# Pitch has A(omega) = 3e9 - 1e9 omega, exactly linear, for the frequency-dependent run.
GRID = [0.2, 0.4, 0.6, 0.8]
INERTIA = {"I33": 1.0e7, "I44": 1.0e9, "I55": 7.0e9}
RESTORING = {"C33": 3.75e6, "C44": 2.0e8, "C55": 2.4e9}
TOTAL_B = {"B33": [3.0e5] * 4, "B44": [1.0e7] * 4, "B55": [2.0e8] * 4}
A_INFINITE = {"A33": 5.0e6, "A44": 2.0e8, "A55": 2.5e9}
A_FREQUENCY = {"A33": [5.0e6] * 4, "A44": [2.0e8] * 4,
               "A55": [3.0e9 - 1.0e9 * w for w in GRID]}

# --- Worked example 5: LIS response transform [E] -----------------------------
LIS_FRAME = {"freq": [0.5, 2.0], "heave": [1.2, 0.25]}


def lis_config(velocity, acceleration):
    return {"output_transformation": {
        "flag": True,
        "input": {"columns": {"frequency": "freq", "transform": ["heave"]}},
        "output": {"rao_velocity": {"flag": velocity, "columns": ["heave_vel"]},
                   "rao_acceleration": {"flag": acceleration, "columns": ["heave_acc"]}},
    }}


def sig(value, digits=12):
    """Store floats at 12 significant digits so bytes do not depend on CPU roundoff."""
    value = float(value)
    if not math.isfinite(value):
        raise ValueError("Report output has a non-finite value")
    return float(f"{value:.{digits}g}")


def sigs(values):
    return [sig(v) for v in np.asarray(values, dtype=float).ravel()]


def calculate(scratch):
    from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_damping import AqwaDamping
    from digitalmodel.hydrodynamics.aqwa.aqwa_lis_files import AqwaLISFiles
    from digitalmodel.hydrodynamics.aqwa.dat_frequency import read_frequency_grid_file

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)

    dat = scratch / "synthetic_deck6.dat"
    dat.write_text(deck6_text(), encoding="utf-8")
    deck6 = []
    for structure in DECK6:
        frequencies, directions = read_frequency_grid_file(dat, structure=structure)
        deck6.append({"structure": structure, "omega_rad_s": sigs(frequencies),
                      "directions_deg": sigs(directions)})

    damping = AqwaDamping()
    raos = {"heave": {"amplitude": HEAVE_RAO, "unit": "m/m"},
            "roll": {"amplitude": [ROLL_RAO_DEG] * len(OMEGA), "unit": "deg/m"}}
    viscous = damping.derive_viscous_damping_statistical(
        OMEGA, raos, DRAG, RHO, wave_amplitude=WAVE_AMPLITUDE)
    heading_rms = damping.compute_heading_rms(np.asarray(HEAVE_RAO))
    viscous_rows = {"omega_rad_s": OMEGA, "heave_heading_rms_m_per_m": sigs(heading_rms),
                    "B33_N_s_per_m": sigs(viscous["B33"]),
                    "B44_N_m_s_per_rad": sigs(viscous["B44"]),
                    "B55_N_m_s_per_rad": sigs(viscous["B55"]),
                    "citation_code_id": viscous["citation_sidecar"]["citations"][0]["code_id"]}

    combined = damping.combine_damping(OMEGA, RADIATION,
                                       {k: viscous[k] for k in ("B33", "B44", "B55")},
                                       EXTERNAL)
    combination = {dof: {"total": sigs(combined["total"][dof]),
                         **{part: sigs(combined["percentages"][dof][part])
                            for part in ("radiation", "viscous", "external")}}
                   for dof in ("B33", "B44", "B55")}

    resonance = {}
    for label, dependent, source in (("infinite-frequency added mass", False, A_INFINITE),
                                     ("frequency-dependent added mass", True, A_FREQUENCY)):
        kwargs = ({"added_mass_frequency": source} if dependent
                  else {"added_mass_infinite": source})
        result = damping.compute_critical_damping_ratios(
            GRID, TOTAL_B, INERTIA, RESTORING, use_frequency_dependent=dependent, **kwargs)
        resonance[label] = {dof: {
            "natural_frequency_rad_s": sig(row["natural_frequency_rad_s"]),
            "natural_period_s": sig(row["natural_period_s"]),
            "zeta_at_natural_frequency": sig(row["zeta_at_natural_frequency"]),
            "effective_mass_at_resonance": sig(row["denominator"])}
            for dof, row in result.items()}

    reader = AqwaLISFiles()
    transform = []
    for velocity, acceleration in ((True, True), (True, False), (False, True), (False, False)):
        frame = reader.get_output_transformed_data(pd.DataFrame(LIS_FRAME),
                                                   lis_config(velocity, acceleration))
        transform.append({"velocity_flag": velocity, "acceleration_flag": acceleration,
                          "returns_frame": isinstance(frame, pd.DataFrame),
                          "columns": list(frame.columns),
                          "heave_vel": sigs(frame["heave_vel"]) if velocity else None,
                          "heave_acc": sigs(frame["heave_acc"]) if acceleration else None})

    return {
        "inputs": {"deck6": {str(k): v for k, v in DECK6.items()}, "omega_rad_s": OMEGA,
                   "wave_amplitude": WAVE_AMPLITUDE, "heave_rao_m_per_m": HEAVE_RAO,
                   "roll_rao_deg_per_m": sig(ROLL_RAO_DEG), "drag_members": DRAG,
                   "fluid_density_kg_m3": RHO, "radiation": RADIATION, "external": EXTERNAL,
                   "resonance_grid_rad_s": GRID, "inertia": INERTIA, "restoring": RESTORING,
                   "total_damping": TOTAL_B, "added_mass_infinite": A_INFINITE,
                   "added_mass_frequency": A_FREQUENCY, "lis_frame": LIS_FRAME},
        "deck6": deck6,
        "viscous": viscous_rows,
        "combination": combination,
        "resonance": resonance,
        "lis_transform": transform,
    }


def table(head, rows, caption):
    cells = "".join(f"<th>{html.escape(h)}</th>" for h in head)
    body = "".join("<tr>" + "".join(f"<td>{html.escape(str(c))}</td>" for c in row)
                   + "</tr>" for row in rows)
    return (f"<table><thead><tr>{cells}</tr></thead><tbody>{body}</tbody></table>"
            f'<p class="caption">{html.escape(caption)}</p>')


def fmt(values, spec):
    return ", ".join(format(v, spec) for v in values)


def render(data):
    deck = table(["Structure", "Cards", "Omega (rad/s)", "Directions (deg)"],
                 [[r["structure"],
                   "; ".join(f"{c} {fmt(v, 'g')}" for c, _, _, v in DECK6[r["structure"]]),
                   fmt(r["omega_rad_s"], ".6f"), fmt(r["directions_deg"], ".1f")]
                  for r in data["deck6"]],
                 "Table 2. Deck-6 grids read from a synthetic DAT file [A, G].")
    v = data["viscous"]
    visc = table(["Omega (rad/s)", "Heave RAO, heading quadrature (m/m)",
                  "B33 (N s/m)", "B44 (N m s/rad)", "B55 (N m s/rad)"],
                 [[f"{w:.2f}", f"{h:.6f}", f"{b3:.1f}", f"{b4:.1f}", f"{b5:.1f}"]
                  for w, h, b3, b4, b5 in zip(v["omega_rad_s"], v["heave_heading_rms_m_per_m"],
                                              v["B33_N_s_per_m"], v["B44_N_m_s_per_rad"],
                                              v["B55_N_m_s_per_rad"])],
                 "Table 3. Harmonic viscous damping; the 0.50 rad/s row is the E2/E3 "
                 "example of the damping basis [B, D, G].")
    comb_rows = []
    for dof, row in data["combination"].items():
        for i, w in enumerate(OMEGA):
            comb_rows.append([dof, f"{w:.2f}", f'{row["total"][i]:.1f}',
                              f'{row["radiation"][i]:.3f}', f'{row["viscous"][i]:.3f}',
                              f'{row["external"][i]:.3f}'])
    comb = table(["Term", "Omega (rad/s)", "Total", "Radiation (%)", "Viscous (%)",
                  "External (%)"], comb_rows,
                 "Table 4. Damping combination; totals in N s/m (B33) or N m s/rad "
                 "(B44, B55) [D, G].")
    res_rows = []
    for label, rows in data["resonance"].items():
        for dof, row in rows.items():
            res_rows.append([label, dof, f'{row["natural_frequency_rad_s"]:.8f}',
                             f'{row["natural_period_s"]:.8f}',
                             f'{row["zeta_at_natural_frequency"]:.10f}',
                             f'{row["effective_mass_at_resonance"]:.6e}'])
    res = table(["Added mass", "DOF", "omega_n (rad/s)", "T_n (s)", "zeta",
                 "I + A(omega_n)"], res_rows,
                "Table 5. Resonance and critical damping ratio at the solved natural "
                "frequency [B-D, G].")
    lis = table(["Velocity flag", "Acceleration flag", "Frame returned", "Columns",
                 "Velocity", "Acceleration"],
                [["on" if r["velocity_flag"] else "off",
                  "on" if r["acceleration_flag"] else "off",
                  "yes" if r["returns_frame"] else "no", ", ".join(r["columns"]),
                  fmt(r["heave_vel"], "g") if r["heave_vel"] else "-",
                  fmt(r["heave_acc"], "g") if r["heave_acc"] else "-"]
                 for r in data["lis_transform"]],
                "Table 6. LIS response transform after the F1 fix [E, I].")
    numbers = table(
        ["Quantity", "Value", "Source"],
        [["Fluid density (kg/m3)", f"{RHO:.1f}", "[B] E2 example; [D] default"],
         ["Drag coefficient, member area (m2)", "1.0, 10.0", "[B] E2 example"],
         ["Roll lever arms (m)", "+10.0, -10.0", "[B] E3 example"],
         ["Roll RAO (deg/m)", f'{data["inputs"]["roll_rao_deg_per_m"]:.6f}',
          "[G] 0.1 rad/m written in deg/m"],
         ["Wave amplitude (m)", "1.0",
          "[G] synthetic input; [B] peak-amplitude convention. E2 of [B] states "
          "the motion X = 1 m; here X = 1.0 m \u00d7 1.0 m/m at 0.5 rad/s"],
         ["Roll I, A, C, B (SI rotational)", "1e9, 2e8, 2e8, 1e7", "[B] E5 example"],
         ["Heave I (kg), A (kg), C (N/m), B (N s/m)", "1e7, 5e6, 3.75e6, 3e5",
          "[G] synthetic, omega_n = 0.5 rad/s by construction"],
         ["Pitch I, C, B; A(omega)", "7e9, 2.4e9, 2e8; 3e9 - 1e9 omega", "[G] synthetic"],
         ["Deck-6 conversion", "omega = 2 pi f; omega = 2 pi / T", "[A, B]"]],
        "Table 1. Numbers used in this report and their sources.")
    history = table(["Revision", "Date", "Change and cause"],
                    [[c["revision"], c["date"], c["change"]] for c in CHANGES],
                    "Table 7. Revision history.")
    refs = "".join(f"<li>[{key}] <code>{html.escape(path)}</code>: {html.escape(text)}</li>"
                   for key, (path, text) in SOURCES.items())
    s1, s2 = data["deck6"]
    b33, b44 = v["B33_N_s_per_m"][1], v["B44_N_m_s_per_rad"][1]
    roll = data["resonance"]["infinite-frequency added mass"]["roll"]
    pitch = data["resonance"]["frequency-dependent added mass"]["pitch"]
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(
        encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "",
                   (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"),
                   flags=re.S)
    payload = json.dumps(data, sort_keys=True, allow_nan=False).replace("<", "\\u003c")
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>AQWA module analysis</title><style>{brand}
{layout}
.caption{{font-size:0.9em;margin-top:0.25em}}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>AQWA module analysis</h1><p>Draft for review, revision {CHANGES[-1]["revision"]}</p>
<p>Readers and damping utilities in <code>digitalmodel.hydrodynamics.aqwa</code>.</p></header>

<h2 id="s1">1. Executive Summary</h2>
<ul>
<li>The deck-6 reader converts PERD 20, 10 and 5 s to {fmt(s1["omega_rad_s"], ".6f")} rad/s, equal to 2&pi;/T, and reads a generated FREQ range and a HRTZ 0.25 Hz card as {fmt(s2["omega_rad_s"], ".6f")} rad/s [A, B].</li>
<li>At 0.5 rad/s the harmonic viscous damping is B33 = {b33:.1f} N s/m and B44 = {b44:.1f} N m s/rad. These reproduce the E2 and E3 worked values of the damping basis, 2175.1 N s/m and 435023.5 N m s/rad, within their stated rounding [B, D].</li>
<li>The roll resonance of the E5 example is &omega;<sub>n</sub> = {roll["natural_frequency_rad_s"]:.8f} rad/s, T<sub>n</sub> = {roll["natural_period_s"]:.8f} s and &zeta; = {roll["zeta_at_natural_frequency"]:.10f}, matching the basis values 0.40824829 rad/s, 15.39059796 s and 0.0102062073 [B, C]. With an added mass linear in frequency the pitch root is {pitch["natural_frequency_rad_s"]:.8f} rad/s, the in-grid root of the cubic &omega;<sup>2</sup>(I + A(&omega;)) = C.</li>
<li>Finding F1 is fixed. Before the fix, the LIS response transform returned <code>None</code> to the CSV writer with velocity on and acceleration off, or with both off; with velocity off and acceleration on it raised <code>AttributeError</code> before the writer. All four flag combinations now return the frame [E, I].</li>
<li>Agreement of any parsed value with an AQWA run is not established: no licensed listing, PLT or DAT file from the solver is used. The worked examples exercise the code against hand arithmetic and the basis document only.</li>
</ul>

<h2 id="s2">2. Introduction</h2>
<p>This report reviews the readers and damping utilities of the module, states what the existing tests establish, and computes five worked examples from synthetic inputs. Scope follows issue #3314. The DAT deck writer, the external-force server, the message-file inspection, the QA gate records and the command-line interface are listed in the inventory only.</p>
<p>Public entry points reviewed: <code>dat_frequency.read_frequency_grid_file</code>, <code>parse_frequency_grids</code> and <code>parse_frequency_records</code>; <code>AqwaDamping.derive_viscous_damping_statistical</code>, <code>compute_heading_rms</code>, <code>combine_damping</code> and <code>compute_critical_damping_ratios</code>; <code>damping_physics.critical_dof</code>; <code>AqwaLISFiles.get_output_transformed_data</code> and <code>transform_by_data_key</code>. Also present and covered by existing tests: <code>read_plt</code> and <code>write_plt</code> (binary PLT curves), <code>AqwaReader</code>, <code>MesFiles</code>, <code>AqwaDATFiles</code> and the <code>qa_gates</code> validators [F].</p>

<h2 id="s3">3. Design Data and Basis</h2>
<p>All inputs are synthetic and defined in the builder [G]. The viscous and roll-resonance inputs are the worked examples of the damping basis [B], so the module output can be compared with values that the basis states independently of the code. The other inputs are chosen so that the hand result is exact: heave restoring is (I + A) &times; 0.5<sup>2</sup>, and the pitch added mass is exactly linear, so the piecewise-linear interpolation of [C] introduces no error. These inputs exercise the software; they do not represent a vessel.</p>
{numbers}

<h2 id="s4">4. Analysis Methodology</h2>
<p>Deck 6 [A, B]. Cards are read by column: card name in columns 7-10, first and last index in I5 fields, values in F10 fields. HRTZ is in Hz, FREQ in rad/s and PERD in s; all are converted to rad/s and must increase strictly. An index of zero generates evenly spaced values between two endpoints. DIRN is kept in degrees within &plusmn;180.</p>
<p>Viscous damping [B, D]. Equating the cycle-mean power of F = &frac12;&rho;C<sub>d</sub>A|u|u and Bu for u = U cos &omega;t gives B = (4/(3&pi;)) &rho; C<sub>d</sub> A U (E1). Translation uses U = &omega;X with X = a &times; RAO (E2). Rotation uses local velocity r&omega;&theta; and a further r<sup>2</sup>, so B44 = (4/(3&pi;)) &rho; C<sub>d</sub> A |r|<sup>3</sup> &omega; &theta; (E3). The RAO across headings is reduced to the root of the mean of squares; this is a representative harmonic amplitude, not a sea-state statistic.</p>
<p>Combination [D]. Radiation, viscous and optional external damping add; each share is its value over the total, and a zero total gives zero shares.</p>
<p>Resonance [B, C]. The undamped equation gives &omega;<sub>n</sub><sup>2</sup>(I + A(&omega;<sub>n</sub>)) = C, with A interpolated linearly in the grid and exactly one in-grid root required (E4). B<sub>critical</sub> = 2(I + A(&omega;<sub>n</sub>))&omega;<sub>n</sub> and &zeta; = B(&omega;<sub>n</sub>)/B<sub>critical</sub> (E5).</p>
<p>LIS transform [E]. Velocity is &omega;X and acceleration &omega;<sup>2</sup>X, both stored at full precision. The frequency column must hold angular frequency for this interpretation; the code does not check the column unit.</p>

<h2 id="s5">5. Detailed Results</h2>
<h3>5.1 Deck-6 grids</h3>
{deck}
<h3>5.2 Viscous damping</h3>
{visc}
<p>Pitch has no drag members and no pitch RAO, so B55 is zero by the module rule that a degree of freedom without members contributes nothing; a member without an RAO is refused [C, D].</p>
<h3>5.3 Damping combination</h3>
{comb}
<h3>5.4 Resonance and critical damping ratio</h3>
{res}
<p>Heave and roll do not change between the two runs because their added mass is the same constant in both. The pitch root moves from {data["resonance"]["infinite-frequency added mass"]["pitch"]["natural_frequency_rad_s"]:.8f} rad/s with A(&infin;) = 2.5e9 to {pitch["natural_frequency_rad_s"]:.8f} rad/s with A(&omega;); the run with frequency-dependent added mass uses the added mass at the root.</p>
<h3>5.5 LIS response transform</h3>
{lis}

<h2 id="s6">6. Key Findings</h2>
<ol>
<li>F1 (fixed). <code>transform_by_data_key</code> returned the data frame only from inside its flag branch, and <code>None</code> with its flag off. Two failure paths followed. With velocity on and acceleration off, or with both off, <code>get_output_transformed_data</code> returned <code>None</code> and <code>AqwaLISFiles.router</code> passed it to the CSV writer. With velocity off and acceleration on, the velocity step replaced the frame with <code>None</code> and the acceleration step then raised <code>AttributeError</code> on <code>None.apply</code>, before the writer was reached. The existing tests called the function only with the flag on. The return now follows the branch; [I] covers the four combinations.</li>
<li>F2. The transform retains 5e-6 and 2.5e-6 for X = 1e-5 at 0.5 rad/s. The frequency unit remains unchecked. A period column would give incorrect results.</li>
<li>F3 (open). <code>compute_heading_rms</code> ignores NaN headings through <code>nanmean</code>, while the damping path in [C] refuses non-finite RAOs. A caller using the first function directly gets a value from fewer headings without notice.</li>
<li>F4 (fixed). <code>combine_damping</code> requires a positive, strictly increasing frequency grid and checks supplied component grids before addition.</li>
<li>The deck-6 reader, the viscous damping and the resonance solution reproduce the hand values and the basis examples (Tables 2, 3 and 5). The basis equations E1-E5 are derived in [B]; their agreement with the solver's own drag linearisation is not established, as [B] states.</li>
<li>Existing tests in <code>tests/hydrodynamics/aqwa/</code> (before this change 241 passed and 10 command-line tests skipped without a solver) cover the PLT layout and round trip, DAT parsing, the QA gates, the fail-open audits and the damping basis examples. <code>run_raos</code> remains a manual-run placeholder and <code>AQWAValidator.validate_all</code> returns NOT_IMPLEMENTED [F].</li>
</ol>

<h2 id="s7">7. Limitations and Not Covered</h2>
<p>Agreement of the LIS, PLT and DAT readers with output from a licensed AQWA run is not established; the readers are tested on synthetic files whose layout follows the cited manuals and, for PLT, an observed layout [F]. The damping calculation is single-body, single-mode and harmonic; it does not reproduce the solver's stochastic drag linearisation [B]. Heading quadrature is not a sea-state response. The global origin, heading sense, phase sign and rotational RAO convention across all readers remain the UNVERIFIED item U1 of [F]. The external-force server, the QA gate signatures and the DAT writer are not examined here.</p>

<h2 id="s8">8. Recommendations</h2>
<ul>
<li>The LIS transform should require the frequency column unit (F2).</li>
<li><code>compute_heading_rms</code> should refuse non-finite amplitudes, as the damping path does (F3).</li>
<li>Include frequencies with each damping component so grid alignment can be checked (F4).</li>
<li>One listing from a licensed run, with its DAT and PLT, should be kept as a reader regression, so that parser agreement with the solver can be stated.</li>
</ul>

<h2 id="s9">9. References and Appendices</h2>
<ol type="A" style="list-style:none;padding-left:0">{refs}</ol>
<p>The Ansys AQWA Theory Manual 2024 R2 sections 6.1 and 6.4 and the AQWA Reference Manual 2025 R1 sections 10.3 and 10.4 are cited with their help-page locators in [B]; no text or value from them is reproduced here.</p>
<p>Scope of the checks. The rebuild check in [H] binds the page to the builder, so it cannot catch a wrong number that the module produces and the builder writes into both. The value checks in [H] bind every value in results.json, from which Tables 2-6 and the figures quoted in section 1 are rendered. The fixed text of Table 1 and the basis values quoted beside the results are bound by the rebuild check only.</p>
<p>Rebuild: <code>{html.escape(REBUILD)}</code>. The manifest records SHA-256 digests of the delivered files, the builder and sources A-F at build time.</p>
{history}
<details id="changes-panel"><summary>Engineering changes</summary><p>{html.escape(CHANGES[-1]["change"])}</p></details>

<h2 id="s10">10. Acronyms</h2>
<p>DAT: AQWA input deck. DIRN, FREQ, HRTZ, PERD: deck-6 direction, angular frequency, frequency and period cards. DOF: degree of freedom. FDRn: deck-6 block of structure n. LIS: AQWA listing file. PLT: AQWA binary plot file. RAO: response amplitude operator.</p>
</main><script id="calculation" type="application/json">{payload}</script></body></html>
'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# AQWA module analysis

[index.html](index.html) reviews the readers and damping utilities of
`digitalmodel.hydrodynamics.aqwa`: module inventory, code-review findings F1 to
F4 (F1 and F4 fixed), five worked examples from synthetic inputs and their limits
(issue #3314). Agreement of the readers with a licensed AQWA run is not
established; no solver output or measured data is used.

## Rebuild

From the repository root, with the package dependencies installed:

```sh
{REBUILD}
```

Scratch must be outside the checkout; the synthetic DAT file is written there.
[results.json](results.json) holds every reported number at 12 significant digits.
[changes.json](changes.json) matches the revision history.
[manifest.json](manifest.json) records SHA-256 digests of the delivered files, the
builder and the module sources at build time. A change to the module that alters a
reported number makes `tests/reporting/test_aqwa_module_report.py` fail until
the report is rebuilt.
"""


def write(output_dir, scratch):
    data = calculate(scratch)
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {
        "index.html": render(data),
        "results.json": json.dumps(data, indent=2, sort_keys=True, allow_nan=False) + "\n",
        "changes.json": json.dumps(CHANGES, indent=2) + "\n",
        "README.md": README,
    }
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings.",
        "generator": Path(__file__).resolve().relative_to(ROOT).as_posix(),
        "generator_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources_at_build": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest()
                             for key, (path, _) in SOURCES.items() if key not in "GHI"},
        "artifacts": {name: hashlib.sha256(text.encode("utf-8")).hexdigest()
                      for name, text in outputs.items()},
    }
    (output_dir / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n",
                                              encoding="utf-8", newline="\n")
    return data


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, default=DESTINATION)
    args = parser.parse_args()
    write(args.output_dir, args.scratch)


if __name__ == "__main__":
    main()
