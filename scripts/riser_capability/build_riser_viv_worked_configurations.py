"""Build the generic riser VIV screens (#3952) and check every generated file."""

import argparse
import csv
import json
import math
from pathlib import Path
import re
from tempfile import TemporaryDirectory

import yaml

if __package__:
    from .build_scr_slwr_worked_configurations import INPUTS, OUTPUT, ROOT, write_or_check
    from .worked_configuration_report import table
else:  # Direct script invocation
    from build_scr_slwr_worked_configurations import INPUTS, OUTPUT, ROOT, write_or_check
    from worked_configuration_report import table

CATALOG = Path("data/riser_database/config_catalog.csv")
STATIC = OUTPUT / "scr-slwr-results.json"
WORKFLOW = "src/digitalmodel/viv_screening/workflow.py"
BANDS = "src/digitalmodel/viv_lock_in_bands.py"  # shared lock-in bands (#5287)
# Assumed profile stations (fraction of span, speed in m/s) for this demonstration.
PROFILES = {
    "uniform": [(0, 0.22), (1, 0.22)],
    "linear": [(0, 0.30), (1, 0.05)],
    "slab": [(0, 0.36), (0.25, 0.36), (0.25, 0.12), (1, 0.12)],
}
STEPS = (0, -20, 20)  # %, assumed sensitivity requested in #3952
BENDING_LIMIT = 0.10  # 1, assumed stiffness ratio for the string approximation
REL_TOL = 1e-9  # 1, assumed allowance for the workflow CSV's 12 significant digits


def cases():
    """Use the public geometry catalogue and the selected zero-offset SCR."""
    with (ROOT / CATALOG).open(encoding="utf-8") as stream:
        catalog = {row["config_id"]: row for row in csv.DictReader(stream)}
    # Assumed mass including contents and added mass (kg/m), top tension (N) and modal coverage (count).
    for name, label, key, mass, tension, count in [
        ("drilling", "Drilling riser", "pipe_py_21OD_0875in_5000ft_upper_riser", 750, 6000000, 26),
        ("ttr", "Top-tensioned riser (TTR)", "riser_ttr", 250, 3000000, 40),
    ]:
        row = catalog[key]
        depth = int(row["water_depth_m"])
        yield dict(case_id=f"viv-{name}-{depth}m", label=label, depth_m=depth, length_m=depth,
                   od_m=float(row["od_mm"]) / 1000, wall_mm=float(row["wt_mm"]),
                   geometry_source=f"{CATALOG.as_posix()} row {key}", mass_per_length_kg_m=mass, top_tension_N=tension,
                   tension_source="assumed generic top load for #3952", n_modes=count)
    static = json.loads((ROOT / STATIC).read_text(encoding="utf-8"))
    scr = next(c for c in static["cases"] if c["case_id"] == "scr-1500m-10in")
    pipe = scr["inputs"]["pipe"]
    zero = scr["offset_results"][scr["zero_offset_index"]]
    yield dict(case_id="viv-scr-1500m", label="Steel catenary riser (SCR), straight upper section",
               depth_m=scr["inputs"]["water_depth_m"], length_m=300, od_m=pipe["outer_diameter_m"],
               wall_mm=1000 * pipe["wall_thickness_m"], geometry_source=f"{STATIC.as_posix()} case scr-1500m-10in",
               mass_per_length_kg_m=230, top_tension_N=zero["top_tension_n"],
               tension_source="computed, worked SCR case scr-1500m-10in, zero offset", n_modes=10)


def input_yaml(case, profile):
    """Keep provenance in comments so each document is a standalone router input."""
    length, od = case["length_m"], case["od_m"]
    mass_ratio = case["mass_per_length_kg_m"] / (1025 * math.pi * od**2 / 4)
    stations = "\n".join(f"        - {{depth_m: {z * length:g}, speed_m_s: {speed:.2f}}}"
                         for z, speed in PROFILES[profile])
    return f"""# {case['label']}, {profile} current. Generated for #3952.
# Geometry (cited, {case['depth_m']:g} m water depth, {case['wall_mm']:.3f} mm wall) from {case['geometry_source']}.
# Example values below are assumed from examples/workflows/riser-viv-screening/input.yml.
basename: viv_screening
viv_screening:
  design_life_years: 20  # yr, assumed example
  dff: 3  # 1, assumed example
  n_modes: {case['n_modes']}  # count, assumed for final Vr_hi < 1 at the lowest tension
  sn_curve:  # explicit selection required (#3283 V10)
    curve: F1  # assumed example detail category
    environment: seawater_cp  # assumed example, cathodic protection
  structure:
    length_m: {length}  # m, assumed straight span for #3952
    outer_diameter_m: {od:g}  # m, cited geometry
    inner_diameter_m: {od - 2 * case['wall_mm'] / 1000:.6f}  # m, cited geometry OD minus twice the wall
    youngs_modulus_Pa: 207000000000  # Pa, assumed example
    mass_per_length_kg_m: {case['mass_per_length_kg_m']}  # kg/m, assumed total including contents and added mass for #3952
    effective_tension_N: {case['top_tension_N']}  # N, {case['tension_source']}, assumed constant
    boundary: pinned_pinned
  environment:
    kinematic_viscosity_m2_s: 1.19e-6  # m^2/s, assumed example
    mass_ratio: {mass_ratio:.8f}  # 1, assumed total / displaced mass at 1025 kg/m^3 (scr-1500m-10in.yml)
    damping_ratio: 0.01  # 1, assumed example
    exposure_fraction: 0.05  # 1, assumed example
    current:
      profile:  # depth (m) and speed (m/s) both assumed for the #3952 {profile} profile
{stations}
default:
  log_level: INFO
  config:
    overwrite:
      output: true
"""


def reference_modes(settings):
    """Independent pinned-span dispersion and speed windows, using math only."""
    s, env = settings["structure"], settings["environment"]
    length, diameter = s["length_m"], s["outer_diameter_m"]
    tension, mass = s["effective_tension_N"], s["mass_per_length_kg_m"]
    ei = s["youngs_modulus_Pa"] * math.pi * (diameter**4 - s["inner_diameter_m"]**4) / 64
    speeds = [p["speed_m_s"] for p in env["current"]["profile"]]
    minimum, maximum = min(speeds), max(speeds)
    # DNV-RP-C205 (October 2010) Sec. 9.1.8 and 9.6.3.2, p. 94: Ks = pi^2 m* zeta, and
    # steady-current in-line lock-in for 1.0 <= Vr <= 4.5 only when Ks <= 1.8 (#5718).
    ks = math.pi**2 * env["mass_ratio"] * env["damping_ratio"]
    for n in range(1, settings["n_modes"] + 1):
        string = n / (2 * length) * math.sqrt(tension / mass)
        wave_number = n * math.pi / length
        ratio = ei * wave_number**2 / tension
        beam = math.hypot(string, wave_number**2 * math.sqrt(ei / mass) / (2 * math.pi))
        scale = beam * diameter
        cf = minimum <= 16 * scale and maximum >= 3 * scale
        il = minimum <= 4.5 * scale and maximum >= scale and ks <= 1.8
        yield {"mode": n, "string_Hz": string, "bending_ratio": ratio, "f_n_Hz": beam,
               "Vr_lo": minimum / scale, "Vr_hi": maximum / scale, "cf_lock_in": cf, "il_lock_in": il}


def compare_modes(settings, rows):
    """Match CSV rows to the independent frequencies, velocities and flags."""
    modes = []
    for row, ref in zip(rows, reference_modes(settings), strict=True):
        n, string, ratio = ref["mode"], ref["string_Hz"], ref["bending_ratio"]
        measured = {k: float(row[k]) for k in ("f_n_Hz", "Vr_lo", "Vr_hi")}
        if (any(row[k] != str(ref[k]) for k in ("mode", "cf_lock_in", "il_lock_in"))
                or any(not math.isclose(value, ref[k], rel_tol=REL_TOL) for k, value in measured.items())):
            raise ValueError(f"Independent pinned-beam or lock-in comparison failed at mode {n}")
        difference = 100 * (measured["f_n_Hz"] / string - 1)
        dominated = ratio <= BENDING_LIMIT
        if dominated and abs(difference) > 5:
            raise ValueError(f"String frequency differs by more than 5% at mode {n}")
        modes.append({"mode": n, **measured,
                      "governing_Vr": float(row["governing_Vr"]) if row["governing_Vr"] else None,
                      "A_over_D": float(row["A_over_D"]),
                      "cf_lock_in": row["cf_lock_in"] == "True", "il_lock_in": row["il_lock_in"] == "True",
                      "bending_ratio": round(ratio, 9), "string_dominated": dominated,
                      "string_Hz": round(string, 12), "difference_percent": round(difference, 7)})
    return modes


def screen(document, step):
    """Read the actual modal CSV. The returned mapping contains only flags per mode."""
    from digitalmodel.viv_screening.workflow import router

    settings = document["viv_screening"].copy()
    structure = settings["structure"]
    tension = structure["effective_tension_N"] * (100 + step) / 100
    settings["structure"] = dict(structure, effective_tension_N=tension)
    with TemporaryDirectory() as directory:
        settings["output_dir"] = directory
        result = router(dict(document, viv_screening=settings))["viv_screening"]
        with (ROOT / result["results_csv"]).open(encoding="utf-8", newline="") as stream:
            modes = compare_modes(settings, csv.DictReader(stream))
    excited = [m for m in modes if m["cf_lock_in"] or m["il_lock_in"]]
    if modes[-1]["Vr_hi"] >= 1:
        raise ValueError("Highest excited mode not established. Increase n_modes for modal coverage.")
    if result["lock_in_modes"] != [m["mode"] for m in excited]:
        raise ValueError("Workflow lock-in list disagrees with the independent mode comparison")
    return {"tension_change_percent": step, "effective_tension_N": tension,
            "excited_count": len(excited), "highest_excited_mode": excited[-1]["mode"] if excited else None,
            "highest_excited_Hz": excited[-1]["f_n_Hz"] if excited else None,
            "screening_status": result["screening_status"], "escalation": result["escalation"]["reason"],
            "il_lock_in_unassessed": result["il_lock_in_unassessed"],
            "screening_damage_rate_per_year": result["screening_damage_rate_per_year"], "modes": modes}


def change(value, base):
    """A missing frequency or zero baseline cannot define a percentage."""
    return None if not base or value is None else round(100 * (value / base - 1), 7)


def build_results():
    data = {"tier": "SCREEN", "criteria": {
        "lock_in": f"Vr envelope intersects CF [3, 16] or IL [1, 4.5] inclusive with Ks <= 1.8, {BANDS}:19,21,30, {WORKFLOW}:29,120-126,150-167",
        "escalation": f"{WORKFLOW}:232-270, per run, shared by all its modes",
        "pinned_beam": f"Frequencies and Vr agree within {REL_TOL:g} relative (assumed CSV allowance), flags exact",
        "string": f"Assumed EI(nπ/L)²/T ≤ {BENDING_LIMIT:.2f} and absolute frequency difference ≤ 5% relative to string",
        "sensitivity": "Assumed ±20% top tension (#3952), changes relative to the same profile at base tension",
    }, "cases": []}
    for case in cases():
        case["profiles"] = []
        for name in PROFILES:
            source = input_yaml(case, name)
            document = yaml.safe_load(source)
            runs = [screen(document, step) for step in STEPS]
            for run in runs:
                for key in ("excited_count", "highest_excited_Hz"):
                    run[key + "_change_percent"] = change(run[key], runs[0][key])
            case["profiles"].append({"name": name, "input": f"{case['case_id']}-{name}.yml", "runs": runs})
        data["cases"].append(case)
    return data


def render_svg(case):
    """Pair each current profile with the two extrema of its first CF shape."""
    title = f"{case['label']} · {case['depth_m']:g} m water depth"
    case_id = case["case_id"]
    lines = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1040 415" role="img" '
             f'aria-labelledby="{case_id}-title {case_id}-desc">',
             f'<title id="{case_id}-title">{title}</title>',
             f'<desc id="{case_id}-desc">Depth below the top increases downwards. Each current is beside the normalised '
             'envelope of the lowest cross-flow mode at base tension.</desc>',
             '<g fill="currentColor" font-family="sans-serif" font-size="16" text-anchor="middle">',
             f'<text x="520" y="26" font-size="21" font-weight="bold">{title}</text>',
             '<text x="46" y="90">Depth (m)</text>']
    for fraction in (0, 0.25, 0.5, 0.75, 1):
        y = 112 + 240 * fraction
        lines += [f'<text x="80" y="{y+5:g}" text-anchor="end">{fraction*case["length_m"]:g}</text>',
                  f'<path d="M90 {y:g}H1010" stroke="currentColor" opacity=".23"/>']
    for i, profile in enumerate(case["profiles"]):
        name = profile["name"]
        stations = PROFILES[name]
        n = next(m["mode"] for m in profile["runs"][0]["modes"] if m["cf_lock_in"])
        x = 115 + i * 310
        points = " ".join(f"{300*u:g},{240*z:g}" for z, u in stations)
        # Sample each half wave at the same resolution, including all nodes.
        samples = [(52 * abs(math.sin(math.pi * j / 24)), 240 * j / (24 * n)) for j in range(24 * n + 1)]
        envelope = samples + [(-u, z) for u, z in reversed(samples)]
        shape = " ".join(f"{u:.2f},{z:.2f}" for u, z in envelope)
        lines += [f'<g transform="translate({x} 112)">',
                  f'<text x="124" y="-52" font-size="18" font-weight="bold">{name.capitalize()}</text>',
                  '<text x="54" y="-21">Speed (m/s)</text>',
                  f'<text x="210" y="-21">CF mode {n}</text>',
                  '<g stroke="currentColor" fill="none">',
                  '<path d="M0 0V240H120 M158 240H262 M210 0V240" stroke-dasharray="4 3"/>',
                  f'<polyline stroke-width="3" points="{points}"/>',
                  f'<polygon transform="translate(210 0)" stroke-width="2" points="{shape}"/>',
                  '</g>', '<text x="-8" text-anchor="end" y="263">0</text>']
        for speed in sorted({u for _, u in stations}):
            lines.append(f'<text x="{300*speed:g}" y="263">{speed:.2f}</text>')
        lines += ['<text x="158" y="263">−1</text><text x="210" y="263">0</text><text x="262" y="263">1</text>',
                  '</g>']
    lines += ['<text x="520" y="403">Base tension · assumed current and normalised pinned mode envelope (1)</text>',
              '</g>', '</svg>']
    return "\n".join(lines) + "\n"


def flags(mode):
    labels = ("CF" if mode["cf_lock_in"] else "", "IL" if mode["il_lock_in"] else "")
    low, high = mode["Vr_lo"], mode["Vr_hi"]
    vr = f"{low:.3f}" if low == high else f"{low:.3f}–{high:.3f}"
    return vr + " " + ("+".join(filter(None, labels)) or "–")


def case_section(case, svg):
    name = case["case_id"]
    profiles = case["profiles"]
    text = f"## {case['label']} in {case['depth_m']:g} m\n\n"
    text += "Workflow inputs for " + ", ".join(
        f"[{p['name']}](../../../../{INPUTS.as_posix()}/{p['input']})" for p in profiles) + ".\n\n"
    text += svg + "\n"
    text += (f"[Figure {name}](figures/{name}.svg). Depth runs down the {case['length_m']} m span. "
             "Each envelope shows "
             "±|sin(nπz/L)| for the lowest cross-flow lock-in mode at base tension. These analytical "
             "shapes illustrate the pinned boundary assumption. The router does not predict spatial response.\n\n")
    rows = []
    for profile in profiles:
        for run in profile["runs"]:
            rows.append([profile["name"], f"{run['tension_change_percent']:+d}",
                         f"{run['effective_tension_N']/1000:.3f}", run["excited_count"],
                         f"{run['excited_count_change_percent']:+.2f}", run["highest_excited_mode"],
                         f"{run['highest_excited_Hz']:.6f}", f"{run['highest_excited_Hz_change_percent']:+.2f}",
                         f"{max(m['A_over_D'] for m in run['modes']):.4f}",
                         ", ".join(re.findall(r"T\d+", run["escalation"]))])
    text += table(["Profile", "ΔT (%)", "T (kN)", "Excited", "Δcount (%)", "Highest n", "Highest Hz",
                   "ΔHz (%)", "Peak A/D", "Escalation"], rows,
                  f"Table {name}-1. Unique locked modes and their highest frequency. Each percentage uses "
                  "100 × (value/base − 1) with the same profile. Escalation applies to the whole run.")
    rows = []
    for group in zip(*(p["runs"][0]["modes"] for p in profiles), strict=True):
        mode = group[0]
        rows.append([mode["mode"], f"{mode['f_n_Hz']:.6f}", f"{mode['string_Hz']:.6f}",
                     f"{mode['difference_percent']:.3f}", "yes" if mode["string_dominated"] else "no",
                     *(flags(m) for m in group)])
    return text + table(["n", "Beam (Hz)", "String (Hz)", "Δf (%)", "String dominated",
                         "Uniform Vr", "Linear Vr", "Slab Vr"], rows,
                        f"Table {name}-2. Base tension. The flags follow the full-precision Vr interval. "
                        "A dash means neither band intersects. Both sensitivity steps are in the JSON.")


def render_report(data, figures):
    cases = data["cases"]
    runs = [r for c in cases for p in c["profiles"] for r in p["runs"]]
    modes = [m for r in runs for m in r["modes"]]
    dominated = [m for m in modes if m["string_dominated"]]
    escalated = sum(r["screening_status"] == "escalate" for r in runs)
    counts = [r["excited_count"] for r in runs]
    bottom_rows = []
    by_id = {case["case_id"]: case for case in cases}
    vertical_cases = [by_id["viv-drilling-1524m"], by_id["viv-ttr-1500m"]]
    for case in vertical_cases:
        # Conditional illustration: C_A = 1, no buoyancy modules, vertical span.
        displaced = 1025 * math.pi * case["od_m"]**2 / 4
        weight = (case["mass_per_length_kg_m"] - 2 * displaced) * 9.81
        loss = weight * case["length_m"]
        bottom_rows.append([case["label"], f"{loss / 1e6:.1f}",
                            f"{(case['top_tension_N'] - loss) / 1e6:.1f}"])
    bottom_table = table(["Case", "Tension loss (MN)", "Estimated bottom tension (MN)"], bottom_rows,
                         "Table 1a. Conditional static estimates for the vertical cases, without buoyancy modules.")
    text = f"""# Riser VIV screening under three assumed currents

{escalated} of {len(runs)} runs escalate. Between {min(counts)} and {max(counts)} distinct modes lock in per run.
None of the inputs supplies a unit modal stress amplitude. The greatest final-mode Vr is
{max(r['modes'][-1]['Vr_hi'] for r in runs):.6f}, below the workflow coverage limit of 1.
The [JSON results](viv-results.json) give the modal records and the workflow's reasons for every tension and profile.

Changing tension can move a mode out of lock-in even as its frequency rises.
The highest excited frequency then moves to a different mode. Each table tracks the mode number as well as the frequency.
With lock-in and no modal stress supplied, escalation is certain. Escalation alone does not distinguish the cases; mode counts and frequencies do.

**Fatigue damage from VIV is not established.** Escalation leaves the damage rate null. Establishing a screening rate requires modal stress and a workflow calculation with a cited S-N curve. The default curve selection alone supplies no damage evidence. In-line fatigue remains unassessed.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-12-14 | Initial worked VIV screens and independent comparisons. |
| 1 | 2026-12-14 | Clarified mass convention, SCR scope and load provenance to make assumptions explicit. |
| 2 | 2026-12-14 | Extended the lower-span frequency limitation to the drilling riser because its effective tension also decreases with depth. |
| 3 | 2026-12-15 | Quantified the lower-span tension limitation with conditional static estimates and explicit added-mass assumptions. |
| 4 | 2026-12-15 | Clarified the added-mass assumption and modal-coverage limit; selected vertical estimates by case identity. |
| 5 | 2026-12-15 | Stated that decreasing tension raises locked-mode counts and required both vertical cases for the static estimates. |
| 6 | 2026-12-19 | The cross-flow band is 3 to 16, from DNV-RP-C205 (October 2010) Sec. 9.1.7; it was 4 to 8. The stability parameter follows Sec. 9.1.8. More modes lock in (#5193). |
| 7 | 2026-12-22 | The in-line band is 1 to 4.5 with Ks <= 1.8, the steady-current band of DNV-RP-C205 (October 2010) Sec. 9.6.3.2, p. 94; it was 1 to 3.5, the wave-induced band of Sec. 9.7.3.3 (#5718). |

## Inputs and scope

Each case uses one uniform pinned span. The assumed constant effective tension equals the top tension, including in the ±20 % sensitivity specified by #3952. This omits tension variation, joints and end flexibility. The 1500 m SCR uses only an assumed 300 m straight upper segment with the worked zero-offset top load. The curved span and touchdown are excluded.
For the drilling riser and the TTR, constant top-tension modes give an upper bound on frequency for the lower span when effective tension decreases under submerged weight. The uniform tension sensitivity does not represent that spatial variation.
Mode counts and the "last mode Vr below 1" coverage check hold for the constant-tension model only, because lower frequencies raise Vr.
The published locked-mode counts are low for the two vertical cases when tension decreases along the span; modal coverage must be reassessed.
The drilling-riser label is an interpretation of a catalogue pipe-section row; the catalogue does not classify that row as a drilling riser.

The mass ratio m* includes added mass because this example uses the same assumed total inertial mass as the frequency calculation; the conventional VIV mass ratio excludes added mass. This convention affects the A/D estimate and its escalation criterion, but not the frequencies or lock-in flags. Separate structural and contents masses are not established here.

For an illustrative static balance only, take added-mass coefficient C_A = 1.0 (assumed; the potential-flow value for a circular cylinder in unbounded fluid), seawater density 1025 kg/m³ and gravity 9.81 m/s². With no buoyancy modules and a vertical span, subtract added mass from total inertial mass before applying buoyancy: T_bottom = T_top − [m_total − (C_A + 1)ρπD²/4]gL, where D is OD and ρ is seawater density. The coefficient is not established by the workflow inputs; a different coefficient changes these estimates.
These conditional estimates are not additional workflow inputs or a variable-tension solution. They show why the uniform ±20 % tension sensitivity does not cover the spatial variation.

{bottom_table}
Current stations are fractions of each span: for the 300 m SCR segment, the linear profile reaches 0.05 m/s at 300 m along the span and the slab steps at 75 m. These stations differ from those of the 1500 m cases.
The full current speed is assumed normal to the straight pinned SCR segment; the hang-off inclination does not reduce normal velocity.

"""
    text += table(["Case", "Water depth (m)", "Span (m)", "OD (m)", "Wall (mm)", "Mass incl. contents and added mass (kg/m)",
                   "Base T (kN)", "Modes checked"],
                  [[c["label"], f"{c['depth_m']:g}", c["length_m"], f"{c['od_m']:g}", f"{c['wall_mm']:.3f}",
                    c["mass_per_length_kg_m"], f"{c['top_tension_N']/1000:.3f}", c["n_modes"]] for c in cases],
                  "Table 1. Depth and section dimensions come from the [catalogue](../../../../data/riser_database/config_catalog.csv) "
                  "and [worked SCR](scr-slwr-results.json). Mass includes contents and added mass. Masses, modal counts "
                  "and the drilling and TTR loads are assumed for this example. Each input lists units, status and source.")
    text += f"""The uniform profile holds {PROFILES['uniform'][0][1]:.2f} m/s throughout. The linearly sheared profile falls
from {PROFILES['linear'][0][1]:.2f} to {PROFILES['linear'][-1][1]:.2f} m/s. The slab steps from {PROFILES['slab'][0][1]:.2f}
to {PROFILES['slab'][-1][1]:.2f} m/s at {PROFILES['slab'][1][0]:.0%} of the span. All speeds and stations are assumed for #3952. No regional metocean claim is made. The router uses speed extrema only, so two profiles with the same extrema produce identical screening results.

## Criteria and independent comparisons

The dimensionless reduced-velocity bands come from [`{BANDS}:19-21`](../../../../{BANDS}#L19-L21), the definition shared by every VIV screening module. A mode locks in when its Vr = U/(fₙD) interval intersects **[3, 16] cross-flow (CF)** or **[1, 4.5] in-line (IL)**, endpoints included ([lines 150–167](../../../../{WORKFLOW}#L150-L167)). A mode flagged in both directions counts once. The cross-flow band is the one DNV-RP-C205 (October 2010) Sec. 9.1.7 gives for low mass ratios such as risers and pipelines. The in-line band is the steady-current band of Sec. 9.6.3.2, p. 94, which applies only for a stability parameter Ks <= 1.8; every case here has Ks below that limit.

The [workflow escalation tests](../../../../{WORKFLOW}#L232-L270) are T1 for lock-in without modal stress, T2 for cross-flow A/D > 0.8, T3 for at least three unique locked modes, T4 for last-mode Vr high ≥ 1, T5 for Reynolds number outside [300, 10⁷] and T7 for a cross-flow mode outside reduced velocities of 4 to 8, where the amplitude curve gives no response. The amplitude criterion uses the workflow's rounded A/D. The tests reconstruct it from the parabolic
[response curve](../../../../src/digitalmodel/orcaflex/viv_screening.py#L483-L532) and check the reasons against
the modal results. Physical response is not established because spatial forcing and modal stresses are absent.

The builder runs `digitalmodel.viv_screening.workflow.router` using the repository's Python code.
No licensed solver is required. The independent calculation uses only `math` and the inputs. With k = nπ/L and I = π(OD⁴ − ID⁴)/64, the tensioned string gives fₛ = (n / 2L) √(T / m). The pinned-beam comparator combines fₛ and k²√(EI/m)/(2π) in quadrature. Its frequency converts both bands to current-speed windows for an independent intersection check. All {len(modes)} beam frequencies and Vr endpoints agree within {REL_TOL:g} relative (assumed allowance for CSV rounding). All direction flags match exactly.

String dominance uses EI k²/T ≤ {BENDING_LIMIT:.2f} (assumed for this comparison). The frequency increase √(1 + {BENDING_LIMIT:.2f}) − 1 is below 5 %, the assumed comparison limit. The largest absolute difference among {len(dominated)} qualifying mode records is {max(abs(m['difference_percent']) for m in dominated):.3f} %. The tables show Δf = 100 × (beam/string − 1). Outside that range only the pinned-beam comparator applies.

"""
    return text + "".join(case_section(c, figures[c["case_id"]]) for c in cases) + """## Reproduce appendix

Run from the repository root with the Python workflow dependencies available. The builder generates nine standalone inputs and reads the router's temporary CSVs. The check compares all generated files byte for byte.

```bash
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_viv_worked_configurations.py
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_viv_worked_configurations.py --check
PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_riser_viv_worked_configurations.py -q
uv run python scripts/enforcement/check-engineering-register.py docs/domains/risers/worked-configurations/viv-worked-configurations.md
```

## Run-it-yourself prompt

> Regenerate the worked VIV screens with the commands above. For the TTR slab profile, reconstruct each lock-in interval from the beam frequency and diameter. Count the union of the two directions at all three tensions, check both percentage changes and explain which evidence is missing for fatigue damage.
"""


def build_outputs():
    data = build_results()
    # Keep each numeric modal record on one line for reviewable diffs.
    encoded = json.dumps(data, indent=2, allow_nan=False, ensure_ascii=False)
    encoded = re.sub(r'\{\s+"mode": \d+,[^{}]+\}', lambda m: " ".join(m[0].split()), encoded)
    figures = {case["case_id"]: render_svg(case) for case in data["cases"]}
    outputs = {OUTPUT / "viv-results.json": encoded + "\n",
               OUTPUT / "viv-worked-configurations.md": render_report(data, figures)}
    for case in data["cases"]:
        outputs[OUTPUT / "figures" / f"{case['case_id']}.svg"] = figures[case["case_id"]]
        for profile in case["profiles"]:
            outputs[INPUTS / profile["input"]] = input_yaml(case, profile["name"])
    return outputs


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    raise SystemExit(write_or_check(build_outputs(), check=args.check))
