"""Build the worked VIV screening slice of issue 3952; --check compares every byte.

This slice covers the generic 1524 m drilling case (three current profiles times
three tensions). Only the existing router digitalmodel.viv_screening.workflow.router
is executed; it is not modified. The comparator functions use math only:
pinned-pinned tensioned beam f_n = n/(2L)*sqrt(T/m + (n*pi/L)**2*EI/m) and
tensioned string f_n = n/(2L)*sqrt(T/m).
"""

import copy
import csv
import json
import math
from pathlib import Path
import re
import sys
import tempfile

import yaml

ROOT = Path(__file__).resolve().parents[2]
INPUT = Path("examples/workflows/riser-worked-configurations/viv-drilling-1524m.yml")
OUTPUT = Path("docs/domains/risers/worked-configurations")
CASE_ID = "viv-drilling-1524m"
WORKFLOW = "src/digitalmodel/viv_screening/workflow.py"
# Source lines quoted by the report; the tests check that they still match.
CITED_LINES = {"bands": (23, 24), "intersection": (69, 75), "mode_flags": (89, 90),
               "escalation": (119, 144), "damage_suppressed": (43, 43)}
RELATIVE_TOLERANCE = 1e-6
# Assumed classification only: bending-to-tension parameter (n*pi/L)**2*EI/T.
STRING_DOMINATED_LIMIT = 0.1


# Comparator section: math and supplied scalars only, no package imports.
def bending_stiffness(s):
    return s["youngs_modulus_Pa"] * math.pi / 64 * (s["outer_diameter_m"]**4 - s["inner_diameter_m"]**4)


def bending_parameter(n, s, tension):
    return (n * math.pi / s["length_m"])**2 * bending_stiffness(s) / tension


def string_frequency(n, s, tension):
    return n / (2 * s["length_m"]) * math.sqrt(tension / s["mass_per_length_kg_m"])


def beam_frequency(n, s, tension):
    return string_frequency(n, s, tension) * math.sqrt(1 + bending_parameter(n, s, tension))


def run_variant(cfg, profile, factor):
    """Run the unmodified router; read its per-mode CSV from a scratch folder."""
    from digitalmodel.viv_screening.workflow import router

    cfg = copy.deepcopy({k: cfg[k] for k in ("basename", "viv_screening", "default")})
    settings = cfg["viv_screening"]
    settings["structure"]["effective_tension_N"] *= factor
    settings["environment"]["current"] = {"profile": profile}
    with tempfile.TemporaryDirectory() as scratch:
        settings["output_dir"] = scratch
        result = router(cfg)["viv_screening"]
        with (Path(scratch) / "viv_screening_viv_screening.csv").open(encoding="utf-8") as stream:
            rows = list(csv.DictReader(stream))
    return result, rows


def variant(cfg, name, profile, factor):
    s = cfg["viv_screening"]["structure"]
    tension = s["effective_tension_N"] * factor
    result, rows = run_variant(cfg, profile, factor)
    modes = [int(r["mode"]) for r in rows]
    f_n = [float(r["f_n_Hz"]) for r in rows]
    cf = [m for m, r in zip(modes, rows) if r["cf_lock_in"] == "True"]
    il = [m for m, r in zip(modes, rows) if r["il_lock_in"] == "True"]
    excited = sorted(set(cf) | set(il))
    differences = [abs(f / beam_frequency(m, s, tension) - 1) for m, f in zip(modes, f_n)]
    string_modes = [m for m in modes if bending_parameter(m, s, tension) < STRING_DOMINATED_LIMIT]
    reasons = result["escalation"]["reason"]
    return {
        "profile": name, "tension_factor": factor, "effective_tension_N": tension,
        "current_envelope_m_s": [result["current_envelope_m_s"]["minimum"],
                                 result["current_envelope_m_s"]["maximum"]],
        "screening_status": result["screening_status"],
        # The T4 reason text itself contains "; ", so split only before a reason code.
        "escalation_reasons": re.split(r"; (?=T\d+:)", reasons) if reasons else [],
        "screening_damage_rate_per_year": result["screening_damage_rate_per_year"],
        "cf_lock_in_modes": cf, "il_lock_in_modes": il, "excited_mode_count": len(excited),
        "highest_excited_mode": excited[-1] if excited else None,
        "highest_excited_frequency_Hz": f_n[excited[-1] - 1] if excited else None,
        "beam_comparator": {"max_relative_difference": max(differences),
                            "relative_tolerance": RELATIVE_TOLERANCE,
                            "status": "pass" if max(differences) <= RELATIVE_TOLERANCE else "violation"},
        "string_comparator": {"string_dominated_modes": [string_modes[0], string_modes[-1]],
                              "beam_to_string_ratio_range": [
                                  min(f_n[m - 1] / string_frequency(m, s, tension) for m in string_modes),
                                  max(f_n[m - 1] / string_frequency(m, s, tension) for m in string_modes)]},
        "modes": {"f_n_Hz": f_n, "Vr_lo": [float(r["Vr_lo"]) for r in rows],
                  "Vr_hi": [float(r["Vr_hi"]) for r in rows]},
    }


def build_results(cfg):
    extra = cfg["worked_configuration"]
    variants = [variant(cfg, name, profile, factor)
                for name, profile in extra["current_profiles"].items()
                for factor in extra["tension_factors"]]
    for v in variants:
        base = next(b for b in variants if b["profile"] == v["profile"] and b["tension_factor"] == 1.0)
        v["change_percent"] = {
            key: 100 * (v[key] / base[key] - 1) if v[key] and base[key] else None
            for key in ("excited_mode_count", "highest_excited_frequency_Hz")}
    return {"case_id": CASE_ID, "tier": "SCREEN", "input": INPUT.as_posix(),
            "data_basis": "generic assumed values; synthetic, not an actual drilling riser",
            "lock_in_criterion": {"cf_band_Vr": [4.0, 8.0], "il_band_Vr": [1.0, 3.5], "inclusive": True,
                                  "source": f"{WORKFLOW}:{CITED_LINES['bands'][0]}-{CITED_LINES['bands'][1]}"},
            "comparator_criterion": "beam closed form relative difference <= 1e-6; string ratio reported without a limit",
            "string_dominated_limit": STRING_DOMINATED_LIMIT, "variants": variants}


def rounded(value):
    if isinstance(value, float):
        return float(format(value, ".6g")) if value else 0.0
    if isinstance(value, dict):
        return {k: rounded(v) for k, v in value.items()}
    if isinstance(value, list):
        return [rounded(v) for v in value]
    return value


def dump(value, indent=0):
    """JSON with scalar lists on one line so per-mode arrays stay compact."""
    pad = "  " * (indent + 1)
    if isinstance(value, dict):
        items = [f"{pad}{json.dumps(k)}: {dump(v, indent + 1)}" for k, v in sorted(value.items())]
        return "{\n" + ",\n".join(items) + "\n" + "  " * indent + "}"
    if isinstance(value, list) and any(isinstance(v, (dict, list)) for v in value):
        return "[\n" + ",\n".join(pad + dump(v, indent + 1) for v in value) + "\n" + "  " * indent + "]"
    return json.dumps(value, allow_nan=False)


def table(headers, rows, caption):
    lines = ["| " + " | ".join(headers) + " |", "|" + " --- |" * len(headers)]
    lines += ["| " + " | ".join(str(c) for c in row) + " |" for row in rows]
    return "\n".join(lines) + f"\n\n{caption}\n"


def modes_text(modes):
    """Compress consecutive mode numbers into ranges, e.g. 1-8, 10."""
    runs = []
    for mode in modes:
        if runs and mode == runs[-1][1] + 1:
            runs[-1][1] = mode
        else:
            runs.append([mode, mode])
    return ", ".join(f"{a}-{b}" if b > a else str(a) for a, b in runs) or "none"


def lines_ref(key):
    lo, hi = CITED_LINES[key]
    return f"`{WORKFLOW}:{lo}`" if lo == hi else f"`{WORKFLOW}:{lo}-{hi}`"


def render_report(data, cfg):
    v_all, s = data["variants"], cfg["viv_screening"]["structure"]
    env = cfg["viv_screening"]["environment"]
    inputs = [("Length", s["length_m"], "m", "assumed", "issue 3952 scope"),
              ("Outer diameter", s["outer_diameter_m"], "m", "assumed", "riser-viv-screening example"),
              ("Inner diameter", s["inner_diameter_m"], "m", "assumed", "riser-viv-screening example"),
              ("Young's modulus", f"{s['youngs_modulus_Pa']:g}", "Pa", "assumed", "riser-viv-screening example"),
              ("Mass per length incl. added mass", s["mass_per_length_kg_m"], "kg/m", "assumed", "riser-viv-screening example"),
              ("Base effective tension (uniform)", f"{s['effective_tension_N']:.0f}", "N", "assumed", "existing workflow test value"),
              ("Tension factors", "0.8, 1.0, 1.2", "1", "assumed", "issue 3952 sensitivity"),
              ("Boundary", s["boundary"], "-", "assumed", "riser-viv-screening example"),
              ("Kinematic viscosity", env["kinematic_viscosity_m2_s"], "m2/s", "assumed", "riser-viv-screening example"),
              ("Mass ratio; damping ratio", f"{env['mass_ratio']}; {env['damping_ratio']}", "1", "assumed", "riser-viv-screening example"),
              ("Modes checked", cfg["viv_screening"]["n_modes"], "count", "assumed", "sized so that check T4 closes"),
              ("Unit modal stress", "not supplied", "MPa", "-", "no basis for this case")]
    profiles = [(n, "; ".join(f"{p['depth_m']:g} m: {p['speed_m_s']:g} m/s" for p in prof), "assumed")
                for n, prof in cfg["worked_configuration"]["current_profiles"].items()]
    ceiling = env["current"]["profile"][0]["speed_m_s"] / s["outer_diameter_m"]
    results = [(v["profile"], f"{v['effective_tension_N']:.0f}", f"{v['current_envelope_m_s'][0]:g}-{v['current_envelope_m_s'][1]:g}",
                v["screening_status"], modes_text(v["cf_lock_in_modes"]), modes_text(v["il_lock_in_modes"]),
                v["excited_mode_count"], v["highest_excited_mode"], f"{v['highest_excited_frequency_Hz']:.4f}",
                "; ".join(r.split(":")[0] for r in v["escalation_reasons"]) or "none") for v in v_all]
    base = [v for v in v_all if v["tension_factor"] == 1.0]
    n_modes = cfg["viv_screening"]["n_modes"]
    last = max(max((i + 1 for i, x in enumerate(v["modes"]["Vr_hi"]) if x >= 1.0), default=0) for v in base) + 1
    covered = last <= n_modes
    last = min(last, n_modes)
    t4 = [f"{v['profile']} at factor {v['tension_factor']:g}" for v in v_all
          if any(r.startswith("T4") for r in v["escalation_reasons"])]
    coverage = ("Modal coverage check T4 is\nabsent in every variant because the last checked mode has `Vr_hi` below 1."
                if not t4 else "Modal coverage check T4 is\npresent for " + ", ".join(t4)
                + f"; the last checked mode has `Vr_hi` of at least 1, so modes above {n_modes} are not screened.")
    per_mode = []
    for i in range(last):
        n, f = i + 1, base[0]["modes"]["f_n_Hz"][i]
        row = [n, f"{f:.4f}", f"{string_frequency(n, s, s['effective_tension_N']):.4f}"]
        for v in base[:2]:
            flags = "/".join(k for k, key in (("CF", "cf_lock_in_modes"), ("IL", "il_lock_in_modes")) if n in v[key])
            row += [f"{v['modes']['Vr_lo'][i]:.3f}-{v['modes']['Vr_hi'][i]:.3f}", flags or "-"]
        per_mode.append(row)
    comparators = [(v["profile"], v["tension_factor"], f"{v['beam_comparator']['max_relative_difference']:.3g}",
                    v["beam_comparator"]["status"], "{}-{}".format(*v["string_comparator"]["string_dominated_modes"]),
                    "{:.5f}-{:.5f}".format(*v["string_comparator"]["beam_to_string_ratio_range"])) for v in v_all]
    pct = lambda x: "base" if x is None else f"{x:+.2f}"  # noqa: E731
    sensitivity = [(v["profile"], v["tension_factor"], v["excited_mode_count"], pct(v["change_percent"]["excited_mode_count"] if v["tension_factor"] != 1.0 else None),
                    f"{v['highest_excited_frequency_Hz']:.4f}", pct(v["change_percent"]["highest_excited_frequency_Hz"] if v["tension_factor"] != 1.0 else None)) for v in v_all]
    script = "scripts/riser_capability/build_riser_viv_worked_configurations.py"
    return f"""# Worked VIV screening: generic 1524 m drilling riser

Issue 3952, first slice. The existing router `digitalmodel.viv_screening.workflow.router` screens a
generic 1524 m line for three current profiles and three tensions. The case is synthetic and is not an
actual drilling riser. A uniform effective tension of {s['effective_tension_N']:.0f} N is applied over the full
{s['length_m']:g} m; the along-length change of effective tension by submerged weight is not modelled. The
submerged weight is not established: the {s['mass_per_length_kg_m']:g} kg/m input includes added mass, which carries no
weight, and steel, contents and buoyancy masses are not supplied. This idealisation therefore does not
represent a top-tensioned drilling riser stack-up; it illustrates the screening arithmetic only. The uniform effective tension
stands in for top tension in the issue's sensitivity. No regional metocean claim is made. The TTR and
straight SCR-section cases of issue 3952 are not part of this slice.

![Elevation, current profiles and mode-shape envelope](figures/{CASE_ID}.svg)

{table(["Input", "Value", "Unit", "Status", "Source"], inputs, "Table 1. Structural and environmental inputs; every value is copied into `" + INPUT.as_posix() + "`.")}
{table(["Profile", "Depth: speed pairs", "Status"], profiles, "Table 2. Generic current profiles.")}
## Lock-in criterion

Cross-flow (CF) lock-in is flagged when the reduced-velocity envelope `[Vr_lo, Vr_hi]`, with
`Vr = U/(f_n D)` evaluated at the profile minimum and maximum speeds, intersects the inclusive band
[4.0, 8.0]; in-line (IL) lock-in uses the inclusive band [1.0, 3.5]. These are the bands as implemented
(`CF_LOCK_IN_VR`, `IL_LOCK_IN_VR` at {lines_ref('bands')}; intersection at {lines_ref('intersection')}
and {lines_ref('mode_flags')}). The workflow associates them with DNV-RP-C205 (2019) Sec 9; they are
implemented screening criteria, not independently qualified clause limits. Escalation reasons T1 to T5
are at {lines_ref('escalation')}.

The router reduces each profile to its minimum and maximum speed. The linearly sheared and slab profiles
share the envelope 0.05-0.25 m/s and therefore give identical screening results; spatial forcing and
mode-shape weighting are not resolved by this workflow.

{table(["Profile", "Tension (N)", "Envelope (m/s)", "Status", "CF modes", "IL modes", "Excited count", "Highest excited mode", "Its f_n (Hz)", "Escalation"],
       results, "Table 3. Screening results per variant; excited means CF or IL lock-in.")}
Escalation reasons as returned: {'; '.join(base[0]['escalation_reasons'])}. Every variant escalates; the
workflow names a SHEAR7/VIVANA-class detailed analysis as the next step. {coverage}

{table(["Mode", "f_n beam (Hz)", "f_n string (Hz)", f"Vr {base[0]['profile']}", "Flags", f"Vr {base[1]['profile']} / slab", "Flags"],
       per_mode, f"Table 4. Per-mode results at base tension for modes 1-{last}; "
       + ("higher modes have Vr_hi below 1 for every profile. " if covered else "")
       + f"All {n_modes} modes are in the JSON.")}
## Comparators

The pinned-pinned tensioned-beam closed form `f_n = n/(2L) sqrt(T/m + (n pi/L)^2 EI/m)` is evaluated with
`math` only and compared with the workflow frequency for every mode; criterion: relative difference
<= 1e-6. The tensioned-string frequency `f_n = n/(2L) sqrt(T/m)` is compared for string-dominated modes,
defined here (assumed classification) as `(n pi/L)^2 EI/T < {STRING_DOMINATED_LIMIT}`; the beam-to-string
ratio is reported without a pass limit.

{table(["Profile", "Tension factor", "Max beam relative difference", "Status", "String-dominated modes", "Beam/string ratio"],
       comparators, "Table 5. Independent comparators per variant.")}
## Sensitivity

{table(["Profile", "Tension factor", "Excited count", "Change (%)", "Highest excited f_n (Hz)", "Change (%)"],
       sensitivity, "Table 6. Tension sensitivity against the base tension of the same profile.")}
The highest excited mode is always IL-locked near the lower edge of the IL band, `Vr = 1.0`, so its frequency is
bounded by `U_max/D` = {ceiling * s['outer_diameter_m']:g}/{s['outer_diameter_m']} = {ceiling:.4f} Hz for every tension; tension changes
move it only by the discrete mode spacing. The excited-mode count changes because the mode spacing scales
with `sqrt(T)`.

## Fatigue

Fatigue damage from VIV is not established. No unit modal stress basis exists for this case, so the
workflow escalates (T1) and suppresses damage and life ({lines_ref('damage_suppressed')}); the S-N
selection in the input is therefore not used and no S-N curve result is reported.

## Limitations

- Uniform beam, uniform effective tension and pinned ends; no riser stack-up, buoyancy or tensioner model.
- Envelope screening only; no response amplitude along the line and no in-line damage.
- Synthetic inputs; no corpus or measurement validation.

## Reproduce

```bash
PYTHONPATH=src uv run python {script}
PYTHONPATH=src uv run python {script} --check
PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_riser_viv_worked_configurations.py -q
```

## Run-it-yourself prompt

> Read `{INPUT.as_posix()}` and `{script}`. Change one assumed input (for example a current
> speed or `effective_tension_N`), rerun the builder, and explain from Tables 3 and 6 how the excited
> modes, highest excited frequency and escalation reasons move. State every result as a screening
> outcome bound to the reduced-velocity bands at {lines_ref('bands')}.
"""


def render_svg(data, cfg):
    s = cfg["viv_screening"]["structure"]
    length, top, bottom = s["length_m"], 40, 320
    y = lambda depth: top + (bottom - top) * depth / length  # noqa: E731
    parts = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 640 372" font-family="sans-serif" '
             'font-size="11" fill="none" stroke="currentColor">',
             f'<text x="20" y="20" fill="currentColor" stroke="none">{CASE_ID}: elevation, current, mode-shape envelope</text>',
             f'<line x1="30" y1="{top}" x2="170" y2="{top}" stroke-dasharray="4 2"/>',
             f'<line x1="30" y1="{bottom}" x2="170" y2="{bottom}"/>',
             f'<rect x="80" y="{top - 12}" width="40" height="10"/><rect x="90" y="{bottom - 12}" width="20" height="12"/>',
             f'<line x1="100" y1="{top - 2}" x2="100" y2="{bottom - 12}" stroke-width="2"/>',
             f'<text x="108" y="180" fill="currentColor" stroke="none">L = {length:g} m</text>',
             f'<text x="30" y="{bottom + 16}" fill="currentColor" stroke="none">pinned ends (idealised)</text>']
    styles = {"uniform": "", "linearly_sheared": ' stroke-dasharray="6 3"', "slab": ' stroke-dasharray="2 2"'}
    for i, (name, prof) in enumerate(cfg["worked_configuration"]["current_profiles"].items()):
        points = " ".join(f"{220 + 600 * p['speed_m_s']:.1f},{y(p['depth_m']):.1f}" for p in prof)
        parts.append(f'<polyline points="{points}"{styles[name]}/>')
        parts.append(f'<text x="220" y="{bottom + 16 + 12 * i}" fill="currentColor" stroke="none">{name}</text>')
    parts.append(f'<line x1="220" y1="{top}" x2="220" y2="{bottom}"/><text x="220" y="{top - 6}" fill="currentColor" stroke="none">U (m/s), 0-0.3</text>')
    base = [v for v in data["variants"] if v["tension_factor"] == 1.0]
    for v, style in ((base[0], ""), (base[1], ' stroke-dasharray="6 3"')):
        excited = sorted(set(v["cf_lock_in_modes"]) | set(v["il_lock_in_modes"]))
        points = " ".join(f"{470 + 140 * max(abs(math.sin(n * math.pi * k / 120)) for n in excited):.1f},{y(length * k / 120):.1f}"
                          for k in range(121))
        parts.append(f'<polyline points="{points}"{style}/>')
    parts.append(f'<line x1="470" y1="{top}" x2="470" y2="{bottom}"/><text x="470" y="{top - 6}" fill="currentColor" stroke="none">max |sin(n pi z/L)|, excited modes</text>')
    parts.append(f'<text x="470" y="{bottom + 16}" fill="currentColor" stroke="none">solid {base[0]["profile"]}, dashed {base[1]["profile"]}/slab</text>')
    return "\n".join(parts + ["</svg>"]) + "\n"


def build_outputs():
    cfg = yaml.safe_load((ROOT / INPUT).read_text(encoding="utf-8"))
    data = rounded(build_results(cfg))
    return {OUTPUT / "viv-drilling-results.json": dump(data) + "\n",
            OUTPUT / "viv-drilling-screening.md": render_report(data, cfg),
            OUTPUT / "figures" / f"{CASE_ID}.svg": render_svg(data, cfg)}


def write_or_check(outputs, root=ROOT, check=False):
    differences = []
    for relative, content in outputs.items():
        path = root / relative
        if check:
            if not path.is_file() or path.read_bytes() != content.encode("utf-8"):
                differences.append(relative.as_posix())
        else:
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(content.encode("utf-8"))
    if differences:
        print("DIFFER: " + ", ".join(differences))
        return 1
    print(f"{'CHECK PASS' if check else 'WROTE'}: {len(outputs)} files")
    return 0


if __name__ == "__main__":
    if sys.argv[1:] not in ([], ["--check"]):
        raise SystemExit("usage: build_riser_viv_worked_configurations.py [--check]")
    raise SystemExit(write_or_check(build_outputs(), check="--check" in sys.argv))
